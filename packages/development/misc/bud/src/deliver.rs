//! Messages from the web page to an agent.
//!
//! A delivery has an ID that the page makes and keeps while it retries, and
//! a journal on disk, so a message is pasted at most once: a repeated request
//! gets the state of the first. The journal holds no message text.

use crate::agents::{self, Agent};
use crate::record::{self, now};
use crate::tmux;
use anyhow::{bail, Context, Result};
use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::hash::{DefaultHasher, Hash, Hasher};
use std::path::PathBuf;
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

pub const MAX_TEXT: usize = 32 << 10;
const KEEP: usize = 500;

#[derive(Serialize, Deserialize, Clone, Copy, PartialEq, Debug)]
#[serde(rename_all = "lowercase")]
pub enum Status {
    /// Someone types at the desktop; nothing is pasted yet.
    Waiting,
    Delivering,
    Submitted,
    /// Pasted, but Enter was not pressed.
    Unsubmitted,
    /// Enter was pressed, but the text still shows in the composer.
    Unconfirmed,
    /// Nothing was pasted.
    Refused,
    #[serde(alias = "cancelled")] // as journals had it at first
    Canceled,
    /// bud stopped in the middle of it.
    Unknown,
}

impl Status {
    fn pending(self) -> bool {
        matches!(self, Status::Waiting | Status::Delivering)
    }
}

#[derive(Serialize, Deserialize, Clone, Debug)]
pub struct Delivery {
    pub instance: String,
    pub status: Status,
    #[serde(default, skip_serializing_if = "String::is_empty")]
    pub detail: String,
    pub at: u64,
    /// Tells a retry from another message with the same ID.
    digest: u64,
}

#[derive(Default)]
pub struct Deliveries {
    entries: Mutex<HashMap<String, Delivery>>,
}

/// Why a request for a delivery is wrong, as opposed to one that failed.
pub enum Reject {
    Bad(&'static str),
    Conflict(&'static str),
    /// The journal could not be written, so nothing was started.
    Failed,
}

fn journal() -> PathBuf {
    crate::web::dir().join("deliveries.json")
}

/// The message as it will be pasted, or why it cannot be sent. An escape
/// character could end the bracketed paste, and what follows would be keys.
pub fn clean(text: &str) -> Result<String, &'static str> {
    let text = text.replace("\r\n", "\n").replace('\r', "\n");
    let text = text.trim();
    if text.is_empty() {
        return Err("The message is empty.");
    }
    if text.len() > MAX_TEXT {
        return Err("The message is too long (over 32 KiB).");
    }
    if text.chars().any(|c| c.is_control() && c != '\n' && c != '\t') {
        return Err("The message has control characters.");
    }
    if text.starts_with('!') {
        return Err("A message that starts with ! would run a shell command, so bud web does not send it.");
    }
    Ok(text.to_string())
}

impl Deliveries {
    pub fn load() -> Result<Deliveries> {
        let mut entries: HashMap<String, Delivery> = match std::fs::read_to_string(journal()) {
            Ok(t) => serde_json::from_str(&t).with_context(|| format!("reading {}", journal().display()))?,
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => HashMap::new(),
            Err(e) => bail!("reading {}: {e}", journal().display()),
        };
        for d in entries.values_mut() {
            let (status, detail) = match d.status {
                Status::Waiting => (Status::Refused, "bud web restarted before it pasted anything."),
                Status::Delivering => (Status::Unknown, "bud web restarted during delivery. Look at the session before you send it again."),
                _ => continue,
            };
            d.status = status;
            d.detail = detail.into();
        }
        Ok(Deliveries { entries: Mutex::new(entries) })
    }

    pub fn get(&self, id: &str) -> Option<Delivery> {
        self.entries.lock().unwrap().get(id).cloned()
    }

    /// Start a delivery, or return the one this ID already names.
    pub fn start(self: &Arc<Self>, id: &str, instance: &str, text: &str) -> Result<Delivery, Reject> {
        if !(16..=64).contains(&id.len()) || !id.chars().all(|c| c.is_ascii_alphanumeric() || c == '-') {
            return Err(Reject::Bad("The delivery ID is not valid."));
        }
        let text = clean(text).map_err(Reject::Bad)?;
        let mut hasher = DefaultHasher::new();
        (instance, &text).hash(&mut hasher);
        let digest = hasher.finish();
        let delivery = Delivery { instance: instance.into(), status: Status::Waiting, detail: String::new(), at: now(), digest };
        {
            let mut entries = self.entries.lock().unwrap();
            if let Some(d) = entries.get(id) {
                return if d.digest == digest { Ok(d.clone()) } else { Err(Reject::Conflict("This delivery ID belongs to another message.")) };
            }
            if entries.values().any(|d| d.instance == instance && d.status.pending()) {
                return Err(Reject::Conflict("Another message to this session is still being delivered."));
            }
            while entries.len() >= KEEP {
                let oldest = entries.iter().filter(|(_, d)| !d.status.pending()).min_by_key(|(_, d)| d.at).map(|(k, _)| k.clone());
                let Some(oldest) = oldest else { return Err(Reject::Conflict("Too many deliveries are pending.")) };
                entries.remove(&oldest);
            }
            entries.insert(id.into(), delivery.clone());
            if save(&entries).is_err() {
                entries.remove(id);
                return Err(Reject::Failed);
            }
        }
        let (all, id, instance) = (self.clone(), id.to_string(), instance.to_string());
        std::thread::spawn(move || {
            let (status, detail) = match all.deliver(&id, &instance, &text) {
                Ok(end) => end,
                Err(e) => {
                    // The text of an error can name what failed, never the message.
                    let delivering = all.get(&id).is_some_and(|d| d.status == Status::Delivering);
                    (if delivering { Status::Unknown } else { Status::Refused }, format!("{e:#}"))
                }
            };
            let _ = all.set(&id, status, &detail, None);
        });
        Ok(delivery)
    }

    /// Stop a delivery that has not pasted anything yet.
    pub fn cancel(&self, id: &str) -> Option<Delivery> {
        let _ = self.set(id, Status::Canceled, "", Some(Status::Waiting));
        self.get(id)
    }

    /// Change a delivery, only from status `from` if given; false if it has another.
    fn set(&self, id: &str, status: Status, detail: &str, from: Option<Status>) -> Result<bool> {
        let mut entries = self.entries.lock().unwrap();
        let Some(d) = entries.get_mut(id) else { return Ok(false) };
        if from.is_some_and(|f| f != d.status) {
            return Ok(false);
        }
        d.status = status;
        d.detail = detail.into();
        save(&entries)?;
        Ok(true)
    }

    fn deliver(&self, id: &str, instance: &str, text: &str) -> Result<(Status, String)> {
        let refused = |why: &str| Ok((Status::Refused, why.to_string()));
        let deadline = Instant::now() + Duration::from_secs_f64(crate::env_secs("BUD_IDLE_MAX", 120.0));
        // Taken after each wait, so that `bud send` can go first.
        let (agent, _lock) = loop {
            let lock = record::send_lock()?;
            let agent = match ready(instance) {
                Ready::Yes(a) => break (a, lock),
                Ready::No(why) => return refused(&why),
                Ready::Busy => None::<Agent>,
            };
            drop((lock, agent));
            if Instant::now() >= deadline {
                return refused("Someone kept typing at the desktop. Nothing was pasted.");
            }
            std::thread::sleep(Duration::from_millis(500));
            if self.get(id).is_none_or(|d| d.status != Status::Waiting) {
                return Ok((Status::Canceled, String::new()));
            }
        };

        // On disk before the paste: after a crash here, a retry must not paste again.
        if !self.set(id, Status::Delivering, "", Some(Status::Waiting))? {
            return Ok((Status::Canceled, String::new()));
        }
        let buffer = tmux::load_buffer(text)?;
        if !agent.guarded(&format!("paste-buffer -p -d -b {buffer} -t '{}'", agent.pane))? {
            let _ = tmux::run(&["delete-buffer", "-b", &buffer]);
            return refused("The session changed just before the paste. Nothing was pasted.");
        }

        let unsubmitted = |why: &str| Ok((Status::Unsubmitted, format!("Pasted, but not submitted: {why} Look at the session and press Enter there.")));
        // As in `bud send`: Codex reads an Enter inside a burst of input as a newline.
        std::thread::sleep(Duration::from_secs_f64(crate::env_secs("BUD_SEND_DELAY", 0.5)));
        let shown = Instant::now() + Duration::from_secs(3);
        while !agent.composer().is_some_and(|c| shows(&c, text)) {
            if Instant::now() >= shown {
                return unsubmitted("the desktop composer does not show exactly this message.");
            }
            std::thread::sleep(Duration::from_millis(100));
        }
        match agents::find(instance) {
            None => return unsubmitted("the agent exited or was replaced."),
            Some(a) => {
                if let Some(why) = a.refusal() {
                    return unsubmitted(why);
                }
            }
        }
        if tmux::dialog_open(&agent.pane) || !agent.guarded(&format!("send-keys -t '{}' Enter", agent.pane))? {
            return unsubmitted("a prompt opened or the pane changed.");
        }
        let gone = Instant::now() + Duration::from_secs(3);
        while agent.composer().is_some_and(|c| !c.is_empty() && shows(&c, text)) {
            if Instant::now() >= gone {
                return Ok((Status::Unconfirmed, "Enter was pressed, but the desktop composer still shows the message.".into()));
            }
            std::thread::sleep(Duration::from_millis(100));
        }
        Ok((Status::Submitted, String::new()))
    }
}

enum Ready {
    Yes(Agent),
    No(String),
    /// Someone uses the pane now.
    Busy,
}

/// Look at the instance afresh.
fn ready(instance: &str) -> Ready {
    let Some(agent) = agents::find(instance) else {
        return Ready::No("This session ended or restarted. Nothing was pasted.".into());
    };
    if let Some(why) = agent.refusal() {
        return Ready::No(why.into());
    }
    if tmux::dialog_open(&agent.pane) {
        return Ready::No("A dialog is open on the desktop. Answer it there.".into());
    }
    if agent.info.in_mode || crate::typing(&agent.name, &agent.pane) {
        return Ready::Busy;
    }
    match agent.composer() {
        Some(c) if c.is_empty() => Ready::Yes(agent),
        Some(_) => Ready::No("The desktop composer has an unsent draft. Send or clear it there first.".into()),
        None => Ready::No("bud cannot see this agent's composer, so something else may be on its screen.".into()),
    }
}

/// Whether a composer that was empty now holds `text` and nothing else, as
/// far as it shows: long text scrolls, or is folded into a "[Pasted …]" label.
fn shows(composer: &str, text: &str) -> bool {
    let squeeze = |s: &str| s.chars().filter(|c| !c.is_whitespace()).collect::<String>();
    let (composer, text) = (squeeze(composer), squeeze(text));
    let label = composer.starts_with("[Pasted") && composer.ends_with(']') && composer.matches('[').count() == 1;
    !composer.is_empty() && (text.contains(&composer) || label)
}

fn save(entries: &HashMap<String, Delivery>) -> Result<()> {
    let path = journal();
    let tmp = path.with_extension("tmp");
    let mut f = crate::web::private_file(&tmp)?;
    use std::io::Write;
    f.write_all(serde_json::to_string(entries)?.as_bytes())?;
    f.sync_all()?;
    std::fs::rename(&tmp, &path)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn cleans_and_refuses_text() {
        assert_eq!(clean(" a\r\nb\tc \n").as_deref(), Ok("a\nb\tc"));
        for bad in ["", " \n", "x\x1b[201~\r", "a\u{9b}31m", "!ls", "  !ls", &"x".repeat(MAX_TEXT + 1)] {
            assert!(clean(bad).is_err(), "{bad:?}");
        }
    }

    #[test]
    fn composer_must_show_the_message_alone() {
        assert!(shows("fix the\n  bug", "fix the bug"));
        assert!(shows("end of it", "a long text, and the end of it"));
        assert!(shows("[Pasted text #1 +12 lines]", "anything"));
        assert!(!shows("", "x"));
        assert!(!shows("fix the bug!", "fix the bug"));
        assert!(!shows("[Pasted text #1] and [Pasted text #2]", "x"));
    }
}
