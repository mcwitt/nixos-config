//! `bud web`, over HTTP, against stand-in agents (examples/fake-agent.rs).

use super::*;
use serde_json::{json, Value};
use std::io::{BufRead, BufReader, Read, Write};
use std::net::TcpStream;

struct Web {
    child: Child,
    port: u16,
    token: String,
}

impl Drop for Web {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

impl Env {
    /// An environment whose agents are the stand-ins.
    fn with_fakes() -> Env {
        let env = Env::new();
        let fake = Path::new(BUD).parent().unwrap().join("examples/fake-agent");
        for name in ["claude", "codex", "agy", "pi", "opencode"] {
            std::fs::copy(&fake, env.dir.join("bin").join(name)).unwrap();
        }
        env
    }

    fn web(&self, args: &[&str]) -> Web {
        let mut child = self.cmd(BUD).args(["web", "--port", "0"]).args(args).stdout(Stdio::piped()).spawn().unwrap();
        let mut out = BufReader::new(child.stdout.take().unwrap());
        let mut line = String::new();
        out.read_line(&mut line).unwrap();
        let port = line.split("127.0.0.1:").nth(1).unwrap().split(' ').next().unwrap().parse().unwrap();
        let mut rest = String::new();
        out.read_line(&mut rest).unwrap();
        let token = std::fs::read_to_string(self.dir.join("state/web/token")).unwrap();
        assert!(!line.contains(&token) && !rest.contains(&token), "the token is in the output of a service");
        Web { child, port, token }
    }

    /// A session with a stand-in agent that bud did not launch.
    fn fake(&self, name: &str, harness: &str, vars: &[&str]) {
        let program = self.dir.join("bin").join(harness).display().to_string();
        let mut args = vec!["new-session", "-d", "-s", name, "-x", "100", "-y", "40"];
        vars.iter().for_each(|v| args.extend(["-e", v]));
        args.extend([program.as_str(), "x"]);
        self.tmux(&args);
        self.wait_for(|| !self.state(name).is_empty());
    }

    fn set_state(&self, session: &str, state: &str) {
        self.tmux(&["set", "-p", "-t", &self.pane_of(session), "@agent_state", state]);
    }

    fn submitted(&self, session: &str) -> Vec<Value> {
        self.log(session, "submitted").lines().map(|l| serde_json::from_str(l).unwrap()).collect()
    }
}

impl Web {
    fn raw(&self, request: &str) -> (u16, String, String) {
        let mut s = TcpStream::connect(("127.0.0.1", self.port)).unwrap();
        s.write_all(request.as_bytes()).unwrap();
        let mut out = String::new();
        s.read_to_string(&mut out).unwrap();
        let (head, body) = out.split_once("\r\n\r\n").unwrap_or((&out, ""));
        let status = head.split(' ').nth(1).and_then(|s| s.parse().ok()).unwrap_or(0);
        (status, head.to_string(), body.to_string())
    }

    fn headers(&self) -> String {
        format!("Host: 127.0.0.1:{}\r\nAuthorization: Bearer {}\r\n", self.port, self.token)
    }

    fn get(&self, path: &str) -> (u16, Value) {
        let (status, _, body) = self.raw(&format!("GET /api/{path} HTTP/1.1\r\n{}\r\n", self.headers()));
        (status, serde_json::from_str(&body).unwrap())
    }

    fn post(&self, path: &str, body: Value) -> (u16, Value) {
        let body = body.to_string();
        let (status, _, body) = self.raw(&format!(
            "POST /api/{path} HTTP/1.1\r\n{}Origin: http://127.0.0.1:{}\r\nContent-Type: application/json\r\nContent-Length: {}\r\n\r\n{body}",
            self.headers(),
            self.port,
            body.len()
        ));
        (status, serde_json::from_str(&body).unwrap())
    }

    fn session(&self, name: &str) -> Value {
        let (_, v) = self.get("sessions");
        v["sessions"].as_array().unwrap().iter().find(|s| s["name"] == name).cloned().unwrap_or(Value::Null)
    }

    fn instance(&self, name: &str) -> String {
        self.session(name)["instance"].as_str().unwrap().to_string()
    }

    /// The end state of a delivery.
    fn finish(&self, id: &str) -> Value {
        let deadline = Instant::now() + Duration::from_secs(20);
        loop {
            let (_, d) = self.get(&format!("delivery?id={id}"));
            if d["status"] != "waiting" && d["status"] != "delivering" {
                return d;
            }
            assert!(Instant::now() < deadline, "{d}");
            std::thread::sleep(Duration::from_millis(50));
        }
    }

    fn send(&self, instance: &str, text: &str) -> Value {
        let id = new_id();
        let (status, body) = self.post("send", json!({"id": id, "instance": instance, "text": text}));
        assert_eq!(status, 202, "{body}");
        self.finish(&id)
    }
}

fn new_id() -> String {
    format!("test-delivery-{:08}", COUNTER.fetch_add(1, Ordering::SeqCst))
}

#[test]
fn web_refuses_strangers() {
    let env = Env::with_fakes();
    let web = env.web(&["--origin", "https://phone.example", "--label", "work", "--color", "blue"]);
    let host = format!("Host: 127.0.0.1:{}\r\n", web.port);
    let auth = format!("Authorization: Bearer {}\r\n", web.token);
    let status = |r: String| web.raw(&r).0;

    // The page itself needs no token and says nothing about sessions.
    let (code, head, body) = web.raw(&format!("GET / HTTP/1.1\r\n{host}\r\n"));
    assert_eq!(code, 200);
    assert!(head.contains("default-src 'none'") && !body.contains(&web.token), "{head}");
    assert!(body.contains("<title>bud work</title>") && body.contains("data-color=\"blue\"") && !body.contains("{{"), "{body}");
    let manifest: Value = serde_json::from_str(&web.raw(&format!("GET /manifest.webmanifest HTTP/1.1\r\n{host}\r\n")).2).unwrap();
    assert_eq!(manifest["short_name"], "bud work");
    assert!(err(&env.bud(&["web", "--label", "<b>"])).contains("letters"));
    let (code, head, _) = web.raw(&format!("GET /api/sessions HTTP/1.1\r\n{host}{auth}\r\n"));
    assert_eq!(code, 200);
    assert!(head.contains("Cache-Control: no-store"), "{head}");

    let get = |headers: &str| status(format!("GET /api/sessions HTTP/1.1\r\n{headers}\r\n"));
    assert_eq!(get(&host), 401);
    assert_eq!(get(&format!("{host}Authorization: Bearer {}\r\n", "0".repeat(64))), 401);
    assert_eq!(get(&format!("Host: evil.example\r\n{auth}")), 421);
    assert_eq!(get(&auth), 421);
    assert_eq!(get(&format!("{host}{auth}Origin: https://evil.example\r\n")), 403);
    assert_eq!(get(&format!("{host}{auth}Sec-Fetch-Site: cross-site\r\n")), 403);
    assert_eq!(get(&format!("{host}{host}{auth}")), 400);
    assert_eq!(get(&format!("Host: phone.example\r\n{auth}Origin: https://phone.example\r\n")), 200);

    let post = |headers: &str| status(format!("POST /api/send HTTP/1.1\r\n{host}{auth}{headers}Content-Length: 2\r\n\r\n{{}}"));
    let origin = format!("Origin: http://127.0.0.1:{}\r\n", web.port);
    assert_eq!(post("Content-Type: application/json\r\n"), 403);
    assert_eq!(post("Content-Type: application/json\r\nOrigin: null\r\n"), 403);
    assert_eq!(post(&format!("{origin}Content-Type: text/plain\r\n")), 400);
    assert_eq!(post(&format!("{origin}Content-Type: application/json\r\n")), 400);

    for path in ["/api/../token", "/token", "/etc/passwd", "/../state/web/token", "/api/keys", "/api/run"] {
        assert_eq!(status(format!("GET {path} HTTP/1.1\r\n{host}{auth}\r\n")), 404, "{path}");
    }
    assert_eq!(status(format!("POST / HTTP/1.1\r\n{host}Content-Length: 99999999\r\n\r\n")), 413);

    // Only this user can read the token, and one server runs for a state directory.
    use std::os::unix::fs::PermissionsExt;
    let mode = |p: &str| std::fs::metadata(env.dir.join(p)).unwrap().permissions().mode() & 0o777;
    assert_eq!((mode("state/web"), mode("state/web/token")), (0o700, 0o600));
    assert!(err(&env.bud(&["web", "--port", "0"])).contains("already runs"));
    assert!(ok(&env.bud(&["web", "--link", "--port", "7"])).contains(&format!("http://127.0.0.1:7/#token={}", web.token)));
    assert!(err(&env.bud(&["web", "--origin", "http://phone.example"])).contains("https://"));
}

#[test]
fn web_serves_a_proxy_on_a_socket() {
    use std::os::unix::fs::PermissionsExt;
    use std::os::unix::net::{UnixListener, UnixStream};
    let env = Env::with_fakes();
    env.fake("cl", "claude", &[]);
    let path = env.dir.join("web.sock");
    let arg = path.display().to_string();
    assert!(err(&env.bud(&["web", "--socket", &arg])).contains("--origin"));
    std::fs::write(&path, "a file").unwrap();
    assert!(err(&env.bud(&["web", "--socket", &arg, "--origin", "https://phone.example"])).contains("listening on"));
    assert_eq!(std::fs::read_to_string(&path).unwrap(), "a file");
    std::fs::remove_file(&path).unwrap();

    // A socket left by an earlier run is replaced.
    drop(UnixListener::bind(&path).unwrap());
    let args = ["web", "--socket", &arg, "--origin", "https://phone.example"];
    let mut child = env.cmd(BUD).args(args).stdout(Stdio::null()).spawn().unwrap();
    env.wait_for(|| UnixStream::connect(&path).is_ok());
    let token = std::fs::read_to_string(env.dir.join("state/web/token")).unwrap();
    let get = |host: &str, token: &str| {
        let mut s = UnixStream::connect(&path).unwrap();
        write!(s, "GET /api/sessions HTTP/1.1\r\nHost: {host}\r\nAuthorization: Bearer {token}\r\n\r\n").unwrap();
        let mut out = String::new();
        s.read_to_string(&mut out).unwrap();
        out
    };
    let good = get("phone.example", &token);
    let mode = std::fs::metadata(&path).unwrap().permissions().mode() & 0o777;
    let (stranger, local) = (get("phone.example", "x"), get("127.0.0.1:8788", &token));
    let links = ok(&env.bud(&["web", "--link", "--origin", "https://phone.example"]));
    child.kill().unwrap();
    child.wait().unwrap();
    assert!(good.starts_with("HTTP/1.1 200") && good.contains("\"name\":\"cl\""), "{good}");
    assert_eq!(mode, 0o660);
    assert!(stranger.starts_with("HTTP/1.1 401") && local.starts_with("HTTP/1.1 421"), "{stranger}{local}");
    assert_eq!(links, format!("sign in: https://phone.example/#token={token}\n"));
}

#[test]
fn web_lists_agents_and_nothing_else() {
    let env = Env::with_fakes();
    env.fake("main", "claude", &[]);
    ok(&env.bud_in("main", &["launch", "kid", "--brief", &env.brief("task"), "--harness", "codex"]));
    env.fake("alone", "agy", &["FAKE_STATE=input"]);
    env.fake("open", "opencode", &[]);
    let web = env.web(&[]);
    let (_, v) = web.get("sessions");
    let rows: Vec<String> = v["sessions"]
        .as_array()
        .unwrap()
        .iter()
        .map(|s| format!("{} {} {} {}", s["name"], s["depth"], s["harness"], s["state"]).replace('"', ""))
        .collect();
    // `keepalive` is a plain tmux session: no agent, so not shown.
    let mut sorted = rows.clone();
    sorted.sort();
    assert_eq!(sorted, ["alone 0 agy input", "kid 1 codex done", "main 0 claude done", "open 0 opencode done"]);
    let main = rows.iter().position(|r| r.starts_with("main")).unwrap();
    assert!(rows[main + 1].starts_with("kid"), "{rows:?}");
    assert_eq!(web.session("main")["refusal"], Value::Null);
    assert!(web.session("alone")["refusal"].as_str().unwrap().contains("Answer it at the desktop"));
    assert!(web.session("open")["refusal"].as_str().unwrap().contains("View only"));

    let (_, live) = web.get(&format!("live?instance={}", web.instance("kid")));
    assert!(live["lines"].to_string().contains("Ask Codex to do anything"), "{live}");
    let (_, again) = web.get(&format!("live?instance={}&rev={}", web.instance("kid"), live["rev"].as_str().unwrap()));
    assert_eq!(again["same"], true);
    assert_eq!(web.get("live?instance=keepalive").0, 404);
}

#[test]
fn web_sends_once_and_only_to_the_same_instance() {
    let env = Env::with_fakes();
    for (name, harness) in [("cl", "claude"), ("cx", "codex"), ("ag", "agy"), ("pi", "pi")] {
        env.fake(name, harness, &[]);
        let web = env.web(&[]);
        let text = "line one\nline two; $(touch x) `y` 'z' #{pid}";
        let instance = web.instance(name);
        let (id, body) = (new_id(), |id: &str, text: &str| json!({"id": id, "instance": instance, "text": text}));
        assert_eq!(web.post("send", body(&id, text)).0, 202);
        // A retry during delivery, and one after it.
        assert_eq!(web.post("send", body(&id, text)).0, 202);
        assert_eq!(web.finish(&id)["status"], "submitted", "{harness}: {}", web.finish(&id));
        assert_eq!(web.post("send", body(&id, text)).1["status"], "submitted");
        assert_eq!(web.post("send", body(&id, "another text")).0, 409);
        env.wait_for(|| env.submitted(name).len() == 1);
        // And one after a restart of the server.
        drop(web);
        let web = env.web(&[]);
        assert_eq!(web.post("send", body(&id, text)).1["status"], "submitted");
        std::thread::sleep(Duration::from_millis(300));
        assert_eq!(env.submitted(name), [json!({"text": text})]);
    }
    let journal = std::fs::read_to_string(env.dir.join("state/web/deliveries.json")).unwrap();
    assert!(!journal.contains("line one"), "message text in the journal");
    assert_eq!(env.tmux(&["list-buffers"]).trim(), "");

    // Another process under the same session name is another instance.
    let web = env.web(&[]);
    let old = web.instance("cl");
    env.tmux(&["kill-session", "-t", "=cl"]);
    env.fake("cl", "claude", &[]);
    assert_ne!(web.instance("cl"), old);
    let d = web.send(&old, "for the old one");
    assert_eq!(d["status"], "refused");
    assert!(d["detail"].as_str().unwrap().contains("Nothing was pasted"), "{d}");
    assert_eq!(web.get(&format!("live?instance={old}")).0, 404);
    assert!(env.submitted("cl").is_empty());
}

#[test]
fn web_recovers_a_delivery_cut_short() {
    let env = Env::with_fakes();
    env.fake("cl", "claude", &[]);
    let web = env.web(&[]);
    let instance = web.instance("cl");
    let id = new_id();
    web.post("send", json!({"id": id, "instance": instance, "text": "hello"}));
    web.finish(&id);
    drop(web);
    // As the journal is when the server dies between the paste and the end.
    let path = env.dir.join("state/web/deliveries.json");
    let journal = std::fs::read_to_string(&path).unwrap().replace("submitted", "delivering");
    std::fs::write(&path, journal).unwrap();
    let web = env.web(&[]);
    let (_, d) = web.post("send", json!({"id": id, "instance": instance, "text": "hello"}));
    assert_eq!(d["status"], "unknown", "{d}");
    std::thread::sleep(Duration::from_millis(300));
    assert_eq!(env.submitted("cl").len(), 1);
}

#[test]
fn web_never_types_over_a_draft_or_into_a_dialog() {
    let env = Env::with_fakes();
    env.fake("cl", "claude", &[]);
    let web = env.web(&[]);
    let instance = web.instance("cl");
    let refused = |text: &str, why: &str| {
        let d = web.send(&instance, text);
        assert_eq!(d["status"], "refused", "{d}");
        assert!(d["detail"].as_str().unwrap().contains(why), "{d}");
    };
    let screen = || env.tmux(&["capture-pane", "-p", "-t", "=cl:"]);

    env.tmux(&["send-keys", "-t", "=cl:", "-l", "half a thought"]);
    env.wait_for(|| screen().contains("half a thought"));
    refused("mine", "unsent draft");
    assert!(screen().contains("❯ half a thought\n"), "{}", screen());
    env.tmux(&["send-keys", "-t", "=cl:", "-N", "14", "BSpace"]);
    env.wait_for(|| screen().contains("Try \"fix"));

    assert_eq!(web.send(&instance, "/dialog")["status"], "submitted");
    env.wait_for(|| env.state("cl") == "input");
    refused("1", "Answer it at the desktop");
    // The same without a report from the harness.
    env.tmux(&["set", "-p", "-t", "=cl:", "@agent_state", "done"]);
    refused("1", "dialog");
    env.tmux(&["send-keys", "-t", "=cl:", "Enter"]);
    env.wait_for(|| env.submitted("cl").len() == 2);
    assert_eq!(env.submitted("cl")[1], json!({"answered": ""}));

    // When the composer does not show the message, Enter is not pressed.
    assert_eq!(web.send(&instance, "/deaf")["status"], "submitted");
    env.wait_for(|| env.state("cl") == "done");
    let d = web.send(&instance, "unseen");
    assert_eq!(d["status"], "unsubmitted", "{d}");
    std::thread::sleep(Duration::from_millis(300));
    assert_eq!(env.submitted("cl").len(), 3);

    let bad = |text: &str| web.post("send", json!({"id": new_id(), "instance": instance, "text": text})).0;
    assert_eq!((bad("!ls"), bad(" "), bad("a\u{1b}[201~\rb")), (400, 400, 400));
}

#[test]
fn web_does_not_send_to_a_shell() {
    let env = Env::with_fakes();
    env.tmux(&["new-session", "-d", "-s", "sh", "-x", "100", "-y", "40", "/bin/sh"]);
    let web = env.web(&[]);
    assert_eq!(web.session("sh"), Value::Null);
    let fake = env.dir.join("bin/claude").display().to_string();
    env.tmux(&["send-keys", "-t", "=sh:", &format!("{fake} x"), "Enter"]);
    env.wait_for(|| env.state("sh") == "done");
    let instance = web.instance("sh");
    assert_eq!(web.send(&instance, "/exit")["status"], "submitted");
    // The state that the agent left behind does not count.
    env.wait_for(|| web.session("sh") == Value::Null);
    assert_eq!(env.state("sh"), "done");
    assert_eq!(web.send(&instance, "touch owned")["status"], "refused");
    assert_eq!(web.get(&format!("live?instance={instance}")).0, 404);
}

#[test]
fn web_waits_for_the_desktop() {
    let mut env = Env::with_fakes();
    env.fake("cl", "claude", &[]);
    env.attach_client("cl");
    // The client is used all the time, for longer than BUD_IDLE_MAX.
    let web = env.web(&[]);
    let instance = web.instance("cl");
    let d = web.send(&instance, "later");
    assert_eq!(d["status"], "refused", "{d}");
    assert!(d["detail"].as_str().unwrap().contains("kept typing"), "{d}");
    drop(web);

    env.vars.retain(|(k, _)| k != "BUD_IDLE_MAX");
    let web = env.web(&[]);
    let id = new_id();
    web.post("send", json!({"id": id, "instance": instance, "text": "later"}));
    std::thread::sleep(Duration::from_millis(300));
    assert_eq!(web.get(&format!("delivery?id={id}")).1["status"], "waiting");
    let other = json!({"id": new_id(), "instance": instance, "text": "x"});
    assert_eq!(web.post("send", other).0, 409);
    assert_eq!(web.post("cancel", json!({"id": id})).1["status"], "canceled");
    std::thread::sleep(Duration::from_millis(800));
    assert_eq!(web.finish(&id)["status"], "canceled");
    assert!(env.submitted("cl").is_empty());
    let screen = env.tmux(&["capture-pane", "-p", "-t", "=cl:"]);
    assert!(!screen.contains("later"), "{screen}");
}

#[test]
fn web_pages_through_history() {
    let env = Env::with_fakes();
    for harness in ["claude", "codex"] {
        env.fake(harness, harness, &["FAKE_HISTORY=60"]);
        let web = env.web(&[]);
        let instance = web.instance(harness);
        let (mut texts, mut query) = (Vec::new(), String::new());
        loop {
            let (code, p) = web.get(&format!("history?instance={instance}{query}"));
            assert_eq!((code, &p["kind"]), (200, &json!("messages")), "{p}");
            assert_eq!(p["note"], Value::Null, "{p}");
            let page: Vec<String> = p["items"].as_array().unwrap().iter().map(|m| m["text"].as_str().unwrap().into()).collect();
            texts.splice(0..0, page);
            let Some(before) = p["before"].as_u64() else { break };
            assert_eq!(web.get(&format!("history?instance={instance}&before={before}&source=claude:other")).0, 409);
            query = format!("&before={before}&source={}", p["source"].as_str().unwrap());
        }
        let want: Vec<String> = (0..60).flat_map(|i| [format!("question {i}"), format!("answer {i}")]).collect();
        assert_eq!(texts, want, "{harness}");
    }

    env.fake("ag", "agy", &["FAKE_HISTORY=1"]);
    let web = env.web(&[]);
    let instance = web.instance("ag");
    assert_eq!(web.send(&instance, "/big")["status"], "submitted");
    env.wait_for(|| env.state("ag") == "done");
    let (_, p) = web.get(&format!("history?instance={instance}"));
    assert_eq!(p["kind"], "terminal", "{p}");
    let (_, older) = web.get(&format!("history?instance={instance}&before={}&source={}", p["before"], p["source"].as_str().unwrap()));
    let all = format!("{}{}", older["lines"], p["lines"]);
    for i in 0..400 {
        assert_eq!(all.matches(&format!("line {i}\"")).count(), 1, "line {i}");
    }

    // No transcript that is known to be the right one: say so, and do not guess.
    for f in std::fs::read_dir(env.dir.join("home/.claude/sessions")).unwrap() {
        std::fs::remove_file(f.unwrap().path()).unwrap();
    }
    let (_, p) = web.get(&format!("history?instance={}", web.instance("claude")));
    assert_eq!(p["kind"], "unavailable", "{p}");
    assert!(p["reason"].as_str().unwrap().contains("no session ID"), "{p}");
}

#[test]
fn web_answers_the_trust_question() {
    let env = Env::with_fakes();
    let web = env.web(&[]);
    let start = |name: &str, harness: &str, how: &str| {
        let program = env.dir.join("bin").join(harness).display().to_string();
        env.tmux(&["new-session", "-d", "-s", name, "-x", "100", "-y", "40", "-e", &format!("FAKE_TRUST={how}"), &program, "x"]);
        env.wait_for(|| !web.session(name)["trust"].is_null());
        web.session(name)
    };
    let answer = |s: &Value, choice: usize| web.post("trust", json!({"instance": s["instance"], "question": s["trust"]["id"], "choice": choice}));

    for (harness, choice, label) in [
        ("claude", 1, "Yes, I trust this folder"),
        ("codex", 0, "1. Trust and continue"),
        ("agy", 1, "No, exit"),
        ("pi", 2, "Do not trust"),
    ] {
        let s = start(harness, harness, "1");
        assert_eq!((&s["state"], &s["trust"]["choices"][choice]), (&json!("input"), &json!(label)));
        let (_, live) = web.get(&format!("live?instance={}", s["instance"].as_str().unwrap()));
        assert_eq!(live["session"]["trust"], s["trust"]);
        // It takes no message meanwhile.
        assert_eq!(web.send(s["instance"].as_str().unwrap(), "yes")["status"], "refused");
        let (code, body) = answer(&s, choice);
        assert_eq!(code, 200, "{harness}: {body}");
        assert_eq!(env.submitted(harness), [json!({"trust": label})]);
        // Asked again, as after a lost response, it presses nothing.
        assert_eq!(answer(&s, choice).0, 409);
        env.wait_for(|| web.session(harness)["state"] == "done");
        assert!(web.session(harness)["trust"].is_null());
        assert_eq!(env.submitted(harness).len(), 1);
    }

    // Nothing is chosen for another question or choice, or when the selection does not move.
    let s = start("deaf", "claude", "deaf");
    assert_eq!(web.post("trust", json!({"instance": s["instance"], "question": "0", "choice": 0})).0, 409);
    assert_eq!(answer(&s, 9).0, 409);
    let (code, body) = answer(&s, 1);
    assert!(code == 409 && body["error"].as_str().unwrap().contains("did not move"), "{body}");
    assert!(env.submitted("deaf").is_empty());

    // Another dialog is not offered.
    env.fake("perm", "claude", &[]);
    assert_eq!(web.send(&web.instance("perm"), "/dialog")["status"], "submitted");
    env.wait_for(|| web.session("perm")["state"] == "input");
    assert!(web.session("perm")["trust"].is_null());
}

#[test]
fn web_closes_and_resumes_a_session() {
    let env = Env::with_fakes();
    let web = env.web(&[]);
    let repo = env.dir.join("repo");
    std::fs::create_dir(&repo).unwrap();
    assert!(env.cmd("git").args(["init", "-q"]).current_dir(&repo).status().unwrap().success());
    let launch = |from: &str, name: &str, dir: &str| ok(&env.bud_in(from, &["launch", name, "--harness", "claude", "--dir", dir, "--share", "--brief", &env.brief("hi")]));
    env.fake("root", "claude", &[]);
    launch("root", "job", &repo.display().to_string());
    launch("job", "kid", &env.dir.join("work").display().to_string());
    let facts = |i: &str| web.get(&format!("closing?instance={i}"));
    let close = |i: &str, rev: &Value| web.post("close", json!({"instance": i, "rev": rev}));

    // Not one that bud did not launch, though it has a record as a parent.
    let root = web.session("root");
    assert_eq!(root["closable"], false);
    assert_eq!(facts(root["instance"].as_str().unwrap()).0, 409);
    assert_eq!(close(root["instance"].as_str().unwrap(), &json!("false.false.kid")).0, 409);

    let old = web.instance("job");
    let (_, seen) = facts(&old);
    assert_eq!(seen["facts"], json!({"working": false, "changes": 0, "children": ["kid"], "attached": false}));
    // What the user saw no longer holds.
    std::fs::write(repo.join("new"), "x").unwrap();
    assert_eq!(close(&old, &seen["rev"]).0, 409);
    assert!(!web.session("job").is_null());
    let (_, seen) = facts(&old);
    assert_eq!(seen["facts"]["changes"], 1);
    assert_eq!(web.post("resume", json!({"name": "job"})).0, 409, "it is live");
    assert_eq!(close(&old, &seen["rev"]), (200, json!({"leftover": 0})));
    assert!(web.session("job").is_null() && !web.session("kid").is_null() && !web.session("root").is_null());
    assert!(env.record("job")["closed_at"].is_u64());
    assert!(repo.join("new").exists());

    let (code, body) = web.post("resume", json!({"name": "job"}));
    assert_eq!((code, &body["warning"]), (200, &Value::Null), "{body}");
    let new = web.instance("job");
    assert_ne!(new, old);
    // The old page cannot close the new run.
    assert_eq!(close(&old, &seen["rev"]).0, 409);
    assert_eq!(web.instance("job"), new);
    for name in ["root", "none", "../sessions/job", "x; touch y", ""] {
        assert_eq!(web.post("resume", json!({"name": name})).0, 409, "{name}");
    }

    // A crashed agent leaves its pane, which can be closed too.
    env.tmux(&["send-keys", "-t", "job", "x"]);
    let pid = env.tmux(&["display-message", "-p", "-t", "job:", "#{pane_pid}"]);
    assert!(Command::new("kill").args(["-9", pid.trim()]).status().unwrap().success());
    env.wait_for(|| web.session("job")["state"].as_str().is_some_and(|s| s.starts_with("exited")));
    let dead = web.instance("job");
    let (_, seen) = facts(&dead);
    let start = Instant::now();
    assert_eq!(close(&dead, &seen["rev"]).0, 200);
    assert!(start.elapsed() < Duration::from_secs(3) && web.session("job").is_null());
}

type Requests = std::sync::Arc<std::sync::Mutex<Vec<(String, Vec<u8>)>>>;

/// A push service: it keeps each request, and answers with the status in `answer`.
struct Service {
    url: String,
    answer: std::sync::Arc<AtomicUsize>,
    got: Requests,
}

impl Service {
    fn start() -> Service {
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let url = format!("http://{}", listener.local_addr().unwrap());
        let (answer, got) = (std::sync::Arc::new(AtomicUsize::new(201)), std::sync::Arc::default());
        let service = Service { url, answer: answer.clone(), got };
        let got = service.got.clone();
        std::thread::spawn(move || {
            for stream in listener.incoming() {
                let mut r = BufReader::new(stream.unwrap());
                let mut head = String::new();
                while !head.ends_with("\r\n\r\n") && r.read_line(&mut head).unwrap() > 0 {}
                let length = head.to_ascii_lowercase().split("content-length: ").nth(1).and_then(|l| l.lines().next()?.parse().ok()).unwrap_or(0);
                let mut body = vec![0; length];
                r.read_exact(&mut body).unwrap();
                got.lock().unwrap().push((head, body));
                let status = answer.load(Ordering::SeqCst);
                write!(r.get_mut(), "HTTP/1.1 {status} X\r\nContent-Length: 0\r\nConnection: close\r\n\r\n").unwrap();
            }
        });
        service
    }

    fn count(&self) -> usize {
        self.got.lock().unwrap().len()
    }
}

/// What a browser does with the body of a push message (RFC 8291).
fn open_push(private: ring::agreement::EphemeralPrivateKey, public: &[u8], auth: &[u8], body: &[u8]) -> Value {
    use ring::{aead, agreement, hmac};
    let mac = |key: &[u8], data: &[u8]| hmac::sign(&hmac::Key::new(hmac::HMAC_SHA256, key), data).as_ref().to_vec();
    let (salt, sender, mut data) = (&body[..16], &body[21..86], body[86..].to_vec());
    let peer = agreement::UnparsedPublicKey::new(&agreement::ECDH_P256, sender);
    let shared = agreement::agree_ephemeral(private, &peer, |s| s.to_vec()).unwrap();
    let secret = mac(&mac(auth, &shared), &[b"WebPush: info\0", public, sender, &[1]].concat());
    let prk = mac(salt, &secret);
    let key = mac(&prk, b"Content-Encoding: aes128gcm\0\x01");
    let nonce = mac(&prk, b"Content-Encoding: nonce\0\x01");
    let key = aead::LessSafeKey::new(aead::UnboundKey::new(&aead::AES_128_GCM, &key[..16]).unwrap());
    let nonce = aead::Nonce::assume_unique_for_key(nonce[..12].try_into().unwrap());
    let text = key.open_in_place(nonce, aead::Aad::empty(), &mut data).unwrap();
    assert_eq!(text.last(), Some(&2));
    serde_json::from_slice(&text[..text.len() - 1]).unwrap()
}

#[test]
fn web_notifies_once_when_a_session_waits() {
    use base64::{engine::general_purpose::URL_SAFE_NO_PAD as B64, Engine};
    use ring::{agreement, rand::SystemRandom, signature};
    let mut env = Env::with_fakes();
    let service = Service::start();
    env.vars.push(("BUD_PUSH_SERVICE".into(), service.url.clone()));
    env.vars.push(("BUD_NOTIFY_SECS".into(), "0.5".into()));
    env.fake("before", "claude", &["FAKE_STATE=input"]);
    env.fake("cl", "claude", &[]);
    let args = ["--origin", "https://phone.example", "--label", "work"];
    let web = env.web(&args);

    let private = agreement::EphemeralPrivateKey::generate(&agreement::ECDH_P256, &SystemRandom::new()).unwrap();
    let public = private.compute_public_key().unwrap().as_ref().to_vec();
    let auth = [7u8; 16];
    let device = |path: &str, done: bool| {
        json!({"endpoint": format!("{}{path}", service.url), "keys": {"p256dh": B64.encode(&public), "auth": B64.encode(auth)}, "done": done})
    };
    let mut bad = device("/a", false);
    bad["endpoint"] = json!("https://evil.example/a");
    assert_eq!(web.post("push", bad).0, 409);
    let mut bad = device("/a", false);
    bad["keys"]["auth"] = json!("AAAA");
    assert_eq!(web.post("push", bad).0, 409);
    assert_eq!(web.post("push/test", device("/a", false)).0, 409);
    assert_eq!(web.post("push", device("/a", false)).0, 200);
    std::thread::sleep(Duration::from_millis(500));

    // One notification for the wait, and none for the one that was there before.
    env.set_state("cl", "working");
    std::thread::sleep(Duration::from_millis(300));
    env.set_state("cl", "input");
    env.wait_for(|| service.count() == 1);
    std::thread::sleep(Duration::from_millis(1200));
    assert_eq!(service.count(), 1);
    let (head, body) = service.got.lock().unwrap()[0].clone();
    let note = open_push(private, &public, &auth, &body);
    assert_eq!(note, json!({"title": "cl needs you", "body": "bud work", "instance": web.instance("cl"), "kind": "waits"}));
    assert!(head.starts_with("POST /a "), "{head}");
    let lower = head.to_ascii_lowercase();
    assert!(lower.contains("urgency: high") && lower.contains("content-encoding: aes128gcm"), "{head}");

    // The service can check who sent it, with the key that the browser subscribed with.
    let (jwt, sent_key) = head.split("vapid t=").nth(1).unwrap().lines().next().unwrap().split_once(", k=").unwrap();
    let key = web.get("push").1["key"].as_str().unwrap().to_string();
    assert_eq!(key, sent_key);
    let (signed, signature) = jwt.rsplit_once('.').unwrap();
    signature::UnparsedPublicKey::new(&signature::ECDSA_P256_SHA256_FIXED, B64.decode(&key).unwrap())
        .verify(signed.as_bytes(), &B64.decode(signature).unwrap())
        .unwrap();
    let claims: Value = serde_json::from_slice(&B64.decode(signed.split_once('.').unwrap().1).unwrap()).unwrap();
    assert!(claims["aud"] == json!(service.url) && claims["sub"] == "https://phone.example", "{claims}");

    // A finished turn is told only to a device that asked for it.
    let quiet = service.count();
    let turn = || {
        env.set_state("cl", "working");
        std::thread::sleep(Duration::from_millis(300));
        env.set_state("cl", "done");
    };
    turn();
    std::thread::sleep(Duration::from_millis(1200));
    assert_eq!(service.count(), quiet);
    assert_eq!(web.post("push", device("/a", true)).0, 200);
    turn();
    env.wait_for(|| service.count() == quiet + 1);

    // It survives a restart, and ends when the service says that the browser left.
    drop(web);
    let web = env.web(&args);
    assert_eq!(web.post("push/test", device("/a", true)), (200, json!({})));
    service.answer.store(500, Ordering::SeqCst);
    let (status, why) = web.post("push/test", device("/a", true));
    assert!(status == 409 && why["error"].as_str().unwrap().contains("500"), "{why}");
    service.answer.store(410, Ordering::SeqCst);
    assert_eq!(web.post("push/test", device("/a", true)).0, 409);
    let saved = || std::fs::read_to_string(env.dir.join("state/web/push.json")).unwrap();
    assert!(!saved().contains("/a"));

    // Off, and a new token, each forget a device.
    service.answer.store(201, Ordering::SeqCst);
    web.post("push", device("/b", false));
    assert!(saved().contains("/b"));
    web.post("push/off", device("/b", false));
    assert!(!saved().contains("/b"));
    web.post("push", device("/c", false));
    drop(web);
    let web = env.web(&[&args[..], &["--new-token"]].concat());
    assert_eq!(web.post("push/test", device("/c", false)).0, 409);
}

#[test]
fn a_session_can_message_the_user() {
    use base64::{engine::general_purpose::URL_SAFE_NO_PAD as B64, Engine};
    use ring::{agreement, rand::SystemRandom};
    let mut env = Env::with_fakes();
    let service = Service::start();
    env.vars.push(("BUD_PUSH_SERVICE".into(), service.url.clone()));
    env.fake("cl", "claude", &[]);
    let web = env.web(&["--origin", "https://phone.example"]);
    let send = |text: &str| {
        let out = env.bud_in("cl", &["send", "@user", text]);
        (out.status.success(), String::from_utf8_lossy(&[out.stdout, out.stderr].concat()).into_owned())
    };
    let (sent, why) = send("hello");
    assert!(!sent && why.contains("no device has notifications on"), "{why}");

    let auth = [7u8; 16];
    let mut keys = vec![];
    for (path, hide) in [("/shows", false), ("/hides", true)] {
        let private = agreement::EphemeralPrivateKey::generate(&agreement::ECDH_P256, &SystemRandom::new()).unwrap();
        let public = private.compute_public_key().unwrap().as_ref().to_vec();
        let device = json!({"p256dh": B64.encode(&public), "auth": B64.encode(auth)});
        assert_eq!(web.post("push", json!({"endpoint": format!("{}{path}", service.url), "keys": device, "hide": hide})).0, 200);
        keys.push((private, public));
    }
    let instance = web.instance("cl");
    // It needs only what the server saved.
    drop(web);
    let (sent, why) = send(&"x".repeat(501));
    assert!(!sent && why.contains("500 characters") && service.count() == 0, "{why}");
    let (sent, why) = send(&format!("Roll back? ghp_{}", "a".repeat(36)));
    assert!(sent && why.contains("2 device"), "{why}");
    let got = service.got.lock().unwrap().clone();
    assert_eq!(got.len(), 2);
    for (((private, public), (head, body)), (path, text)) in
        keys.into_iter().zip(got).zip([("/shows", "Roll back? ghp_[redacted]"), ("/hides", "sent you a message")])
    {
        assert!(head.starts_with(&format!("POST {path} ")) && !head.to_ascii_lowercase().contains("\ntopic:"), "{head}");
        let claims = head.split("vapid t=").nth(1).unwrap().split('.').nth(1).unwrap();
        let claims: Value = serde_json::from_slice(&B64.decode(claims).unwrap()).unwrap();
        assert_eq!(claims["sub"], "https://phone.example");
        let note = open_push(private, &public, &auth, &body);
        assert_eq!(note, json!({"title": "cl", "body": text, "instance": instance, "kind": "message"}));
    }

    service.answer.store(500, Ordering::SeqCst);
    let (sent, why) = send("hello");
    assert!(!sent && why.contains("500"), "{why}");
}
