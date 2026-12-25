//! Web Push: encrypted notifications for the browsers that asked for them,
//! through the push service of each browser's vendor (RFC 8030, 8291, 8292).
//!
//! The service sees when a notification is sent and to which browser, not what it says.

use crate::web;
use anyhow::{anyhow, bail, Context, Result};
use base64::{engine::general_purpose::URL_SAFE_NO_PAD as B64, Engine};
use ring::rand::{SecureRandom, SystemRandom};
use ring::signature::{EcdsaKeyPair, KeyPair, ECDSA_P256_SHA256_FIXED_SIGNING as ES256};
use ring::{aead, agreement, digest, hkdf};
use serde::{Deserialize, Serialize};
use serde_json::json;
use std::io::Write;
use std::sync::{Arc, Mutex, MutexGuard};
use std::time::Duration;

/// Hosts of the push services of Chrome, Firefox, Safari and Edge. The page
/// names the address to send to, so bud sends to no other host.
const SERVICES: [&str; 4] = ["fcm.googleapis.com", ".push.services.mozilla.com", ".push.apple.com", ".notify.windows.com"];
const MAX_DEVICES: usize = 20;
/// How long a service keeps a notification for a phone that is off.
const KEEP_SECS: u32 = 4 * 3600;

/// A browser that asked for notifications.
#[derive(Serialize, Deserialize, Clone)]
pub struct Device {
    endpoint: String,
    p256dh: String,
    auth: String,
    /// Also tell it when a session finishes.
    done: bool,
    /// Do not show what a session says, only that it said something.
    #[serde(default)]
    hide: bool,
}

#[derive(Serialize, Deserialize, Default)]
struct Saved {
    /// Digest of the token that the devices signed in with. A new token signs them out.
    token: String,
    /// Who sends, for the push service: the address of the server.
    #[serde(default)]
    subject: Option<String>,
    devices: Vec<Device>,
}

pub struct Push {
    key: EcdsaKeyPair,
    saved: Mutex<Saved>,
    /// Another service that is allowed, for tests.
    extra: Option<String>,
    http: ureq::Agent,
}

#[derive(Serialize, Clone, Copy, PartialEq)]
#[serde(rename_all = "lowercase")]
pub enum Kind {
    /// The session waits for the user.
    Waits,
    Done,
    /// The session says something: the body.
    Message,
}

#[derive(Serialize, Clone)]
pub struct Note {
    pub title: String,
    pub body: String,
    pub instance: String,
    pub kind: Kind,
}

enum Outcome {
    Sent,
    /// The browser unsubscribed.
    Gone,
    Failed(String),
}

fn key() -> Result<EcdsaKeyPair> {
    let path = web::dir().join("push-key");
    let rng = SystemRandom::new();
    if let Ok(key) = std::fs::read(&path) {
        if let Ok(key) = EcdsaKeyPair::from_pkcs8(&ES256, &key, &rng) {
            return Ok(key);
        }
    }
    // With another key, each page subscribes again when it next opens.
    let made = EcdsaKeyPair::generate_pkcs8(&ES256, &rng).map_err(|_| anyhow!("making a key"))?;
    let tmp = path.with_extension("tmp");
    web::private_file(&tmp)?.write_all(made.as_ref())?;
    std::fs::rename(&tmp, &path)?;
    EcdsaKeyPair::from_pkcs8(&ES256, made.as_ref(), &rng).map_err(|e| anyhow!("reading {}: {e}", path.display()))
}

fn save(saved: &Saved) -> Result<()> {
    let path = web::dir().join("push.json");
    let tmp = path.with_extension("tmp");
    web::private_file(&tmp)?.write_all(serde_json::to_string(saved)?.as_bytes())?;
    std::fs::rename(&tmp, &path).context("saving the devices")
}

impl Push {
    /// The server names its `origins`; any other caller leaves them as they are.
    pub fn load(token: &str, origins: &[String]) -> Result<Push> {
        let token = B64.encode(digest::digest(&digest::SHA256, token.as_bytes()));
        let saved = std::fs::read_to_string(web::dir().join("push.json")).ok();
        let saved = saved.and_then(|t| serde_json::from_str::<Saved>(&t).ok()).filter(|s| s.token == token);
        let mut saved = saved.unwrap_or(Saved { token, subject: None, devices: vec![] });
        let subject = origins.iter().find(|o| o.starts_with("https://"));
        if subject.is_some() && saved.subject.as_ref() != subject {
            saved.subject = subject.cloned();
            save(&saved)?;
        }
        // ureq panics on HTTPS without this. It fails only if one is installed.
        let _ = rustls::crypto::ring::default_provider().install_default();
        let http = ureq::Agent::config_builder()
            .timeout_global(Some(Duration::from_secs(15)))
            .http_status_as_error(false)
            .max_redirects(0)
            .max_redirects_will_error(false)
            .user_agent("bud")
            .build();
        Ok(Push {
            key: key()?,
            saved: Mutex::new(saved),
            extra: std::env::var("BUD_PUSH_SERVICE").ok(),
            http: http.into(),
        })
    }

    fn saved(&self) -> MutexGuard<'_, Saved> {
        self.saved.lock().unwrap_or_else(|e| e.into_inner())
    }

    /// The key that a browser subscribes with.
    pub fn public_key(&self) -> String {
        B64.encode(self.key.public_key())
    }

    pub fn idle(&self) -> bool {
        self.saved().devices.is_empty()
    }

    fn change(&self, f: impl FnOnce(&mut Vec<Device>)) -> Result<()> {
        let mut saved = self.saved();
        f(&mut saved.devices);
        save(&saved)
    }

    pub fn add(&self, endpoint: &str, p256dh: &str, auth: &str, done: bool, hide: bool) -> Result<()> {
        origin(endpoint, self.extra.as_deref()).context("bud does not know this browser's push service")?;
        let sizes = [p256dh, auth].map(|k| B64.decode(k).map_or(0, |k| k.len()));
        if sizes != [65, 16] {
            bail!("the browser's keys are not valid");
        }
        let device = Device { endpoint: endpoint.into(), p256dh: p256dh.into(), auth: auth.into(), done, hide };
        self.change(|all| {
            all.retain(|d| d.endpoint != endpoint);
            if all.len() >= MAX_DEVICES {
                all.remove(0);
            }
            all.push(device);
        })
    }

    pub fn remove(&self, endpoint: &str) -> Result<()> {
        self.change(|all| all.retain(|d| d.endpoint != endpoint))
    }

    /// Send a notification to this device now, and report what became of it.
    pub fn test(&self, endpoint: &str, app: &str) -> Result<()> {
        let device = self.saved().devices.iter().find(|d| d.endpoint == endpoint).cloned();
        let device = device.context("This browser is not subscribed. Turn notifications off and on.")?;
        let note = Note { title: "Notifications work".into(), body: app.into(), instance: String::new(), kind: Kind::Waits };
        match self.send(&device, &note) {
            Outcome::Sent => Ok(()),
            Outcome::Gone => {
                self.remove(endpoint)?;
                bail!("The subscription ended. Turn notifications off and on.")
            }
            Outcome::Failed(why) => bail!("The push service did not take it: {why}."),
        }
    }

    /// Send to every device now, and count those that it was sent to. It leaves
    /// ended subscriptions to the server, which owns the list.
    pub fn tell(&self, note: &Note) -> Result<usize> {
        let devices = self.saved().devices.clone();
        if devices.is_empty() {
            bail!("no device has notifications on; the user turns them on with Notify… on the `bud web` page");
        }
        let (mut sent, mut last) = (0, "the subscription ended".to_string());
        for device in &devices {
            match self.send(device, note) {
                Outcome::Sent => sent += 1,
                Outcome::Gone => {}
                Outcome::Failed(why) => last = why,
            }
        }
        if sent == 0 {
            bail!("the push service did not take the message: {last}");
        }
        Ok(sent)
    }

    /// Send to every device that wants it, without waiting for the result.
    pub fn announce(self: &Arc<Self>, note: Note) {
        let devices: Vec<Device> = self.saved().devices.iter().filter(|d| note.kind != Kind::Done || d.done).cloned().collect();
        let note = Arc::new(note);
        for device in devices {
            let (push, note) = (self.clone(), note.clone());
            std::thread::spawn(move || {
                let mut last = String::new();
                for pause in [0, 5, 30] {
                    std::thread::sleep(Duration::from_secs(pause));
                    match push.send(&device, &note) {
                        Outcome::Sent => return,
                        Outcome::Gone => return drop(push.remove(&device.endpoint)),
                        Outcome::Failed(why) => last = why,
                    }
                }
                // The address of the device is a credential, so it is not logged.
                eprintln!("bud web: could not send a notification: {last}");
            });
        }
    }

    fn send(&self, device: &Device, note: &Note) -> Outcome {
        let mut note = note.clone();
        if device.hide && note.kind == Kind::Message {
            note.body = "sent you a message".into();
        }
        let request = || -> Result<_> { Ok((self.authorization(&device.endpoint)?, encrypt(device, &serde_json::to_vec(&note)?)?)) };
        let (authorization, body) = match request() {
            Ok(r) => r,
            Err(e) => return Outcome::Failed(e.to_string()),
        };
        let mut post = self
            .http
            .post(&device.endpoint)
            .header("Authorization", authorization)
            .header("Content-Encoding", "aes128gcm")
            .header("Content-Type", "application/octet-stream")
            .header("TTL", KEEP_SECS.to_string())
            .header("Urgency", if note.kind == Kind::Done { "normal" } else { "high" });
        // A newer state of a session replaces one that is not delivered yet. Messages all arrive.
        if note.kind != Kind::Message {
            post = post.header("Topic", &B64.encode(digest::digest(&digest::SHA256, note.instance.as_bytes()))[..24]);
        }
        match post.send(&body[..]).map(|r| r.status().as_u16()) {
            Ok(200..=299) => Outcome::Sent,
            Ok(404 | 410) => Outcome::Gone,
            Ok(status) => Outcome::Failed(format!("HTTP {status}")),
            Err(ureq::Error::Timeout(_)) => Outcome::Failed("no answer in time".into()),
            Err(_) => Outcome::Failed("no connection".into()),
        }
    }

    /// Proof to the push service that the sender is the one the browser subscribed to.
    fn authorization(&self, endpoint: &str) -> Result<String> {
        let mut claims = json!({ "aud": origin(endpoint, self.extra.as_deref()).context("unknown push service")?, "exp": crate::record::now() + 12 * 3600 });
        if let Some(s) = &self.saved().subject {
            claims["sub"] = json!(s);
        }
        let text = format!("{}.{}", B64.encode(r#"{"typ":"JWT","alg":"ES256"}"#), B64.encode(claims.to_string()));
        let sign = self.key.sign(&SystemRandom::new(), text.as_bytes()).map_err(|_| anyhow!("signing"))?;
        Ok(format!("vapid t={text}.{}, k={}", B64.encode(sign), self.public_key()))
    }
}

/// The origin of a push address, if it belongs to a known service.
fn origin(endpoint: &str, extra: Option<&str>) -> Option<String> {
    if endpoint.len() > 2048 || !endpoint.bytes().all(|b| b.is_ascii_graphic()) {
        return None;
    }
    if let Some(e) = extra.filter(|e| endpoint.strip_prefix(*e).is_some_and(|rest| rest.starts_with('/'))) {
        return Some(e.into());
    }
    let (host, _) = endpoint.strip_prefix("https://")?.split_once('/')?;
    let plain = host.bytes().all(|b| b.is_ascii_alphanumeric() || matches!(b, b'.' | b'-'));
    let known = SERVICES.iter().any(|s| if s.starts_with('.') { host.ends_with(s) } else { host == *s });
    (plain && known).then(|| format!("https://{host}"))
}

struct Len(usize);

impl hkdf::KeyType for Len {
    fn len(&self) -> usize {
        self.0
    }
}

fn derive<const N: usize>(salt: &[u8], secret: &[u8], info: &[&[u8]]) -> Result<[u8; N]> {
    let mut out = [0; N];
    let prk = hkdf::Salt::new(hkdf::HKDF_SHA256, salt).extract(secret);
    prk.expand(info, Len(N)).and_then(|o| o.fill(&mut out)).map_err(|_| anyhow!("deriving a key"))?;
    Ok(out)
}

/// The body of a push message (RFC 8291), from the shared secret of the two keys.
fn seal(shared: &[u8], auth: &[u8], theirs: &[u8], ours: &[u8], salt: [u8; 16], text: &[u8]) -> Result<Vec<u8>> {
    let secret: [u8; 32] = derive(auth, shared, &[b"WebPush: info\0", theirs, ours])?;
    let key: [u8; 16] = derive(&salt, &secret, &[b"Content-Encoding: aes128gcm\0"])?;
    let nonce: [u8; 12] = derive(&salt, &secret, &[b"Content-Encoding: nonce\0"])?;
    let key = aead::LessSafeKey::new(aead::UnboundKey::new(&aead::AES_128_GCM, &key).map_err(|_| anyhow!("making a key"))?);
    // The delimiter marks the last record.
    let mut data = [text, &[2]].concat();
    key.seal_in_place_append_tag(aead::Nonce::assume_unique_for_key(nonce), aead::Aad::empty(), &mut data)
        .map_err(|_| anyhow!("encrypting"))?;
    let mut out = salt.to_vec();
    out.extend(4096u32.to_be_bytes());
    out.push(ours.len() as u8);
    out.extend(ours);
    out.extend(data);
    Ok(out)
}

fn encrypt(device: &Device, text: &[u8]) -> Result<Vec<u8>> {
    let rng = SystemRandom::new();
    let (theirs, auth) = (B64.decode(&device.p256dh)?, B64.decode(&device.auth)?);
    let mut salt = [0; 16];
    rng.fill(&mut salt).map_err(|_| anyhow!("no random numbers"))?;
    let private = agreement::EphemeralPrivateKey::generate(&agreement::ECDH_P256, &rng).map_err(|_| anyhow!("making a key"))?;
    let ours = private.compute_public_key().map_err(|_| anyhow!("making a key"))?;
    let peer = agreement::UnparsedPublicKey::new(&agreement::ECDH_P256, &theirs);
    agreement::agree_ephemeral(private, &peer, |shared| seal(shared, &auth, &theirs, ours.as_ref(), salt, text))
        .map_err(|_| anyhow!("the browser's key is not valid"))?
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn seals_the_example_of_rfc_8291() {
        let b = |s: &str| B64.decode(s).unwrap();
        let sealed = seal(
            &b("kyrL1jIIOHEzg3sM2ZWRHDRB62YACZhhSlknJ672kSs"),
            &b("BTBZMqHH6r4Tts7J_aSIgg"),
            &b("BCVxsr7N_eNgVRqvHtD0zTZsEc6-VV-JvLexhqUzORcxaOzi6-AYWXvTBHm4bjyPjs7Vd8pZGH6SRpkNtoIAiw4"),
            &b("BP4z9KsN6nGRTbVYI_c7VJSPQTBtkgcy27mlmlMoZIIgDll6e3vCYLocInmYWAmS6TlzAC8wEqKK6PBru3jl7A8"),
            b("DGv6ra1nlYgDCS1FRnbzlw").try_into().unwrap(),
            b"When I grow up, I want to be a watermelon",
        );
        let want = "DGv6ra1nlYgDCS1FRnbzlwAAEABBBP4z9KsN6nGRTbVYI_c7VJSPQTBtkgcy27mlmlMoZIIgDll6e3vCYLocInmYWAmS6TlzAC8wEqKK6PBru3jl7A_yl95bQpu6cVPTpK4Mqgkf1CXztLVBSt2Ks3oZwbuwXPXLWyouBWLVWGNWQexSgSxsj_Qulcy4a-fN";
        assert_eq!(B64.encode(sealed.unwrap()), want);
    }

    #[test]
    fn sends_only_to_push_services() {
        let to = |e: &str| origin(e, None);
        assert_eq!(to("https://fcm.googleapis.com/fcm/send/x:y").as_deref(), Some("https://fcm.googleapis.com"));
        assert_eq!(to("https://web.push.apple.com/x").as_deref(), Some("https://web.push.apple.com"));
        for bad in [
            "http://fcm.googleapis.com/x", "https://fcm.googleapis.com.evil.example/x", "https://evil.example/fcm.googleapis.com/",
            "https://a@fcm.googleapis.com/x", "https://evil.example#.push.apple.com/x", "https://evilfcm.googleapis.com/x",
            "https://127.0.0.1/x", "https://fcm.googleapis.com:22/x", "https://fcm.googleapis.com/a b", "https://fcm.googleapis.com",
        ] {
            // fmt: skip
            assert_eq!(to(bad), None, "{bad}");
        }
        assert_eq!(origin("http://127.0.0.1:99/x", Some("http://127.0.0.1:9")), None);
    }
}
