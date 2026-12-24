//! A stand-in for an agent's terminal interface, for the tests of `bud web`
//! and for trying the page without a real agent. Copied to `claude`, `codex`,
//! `agy` or `pi`, it draws that harness's composer, writes that harness's
//! transcript under $HOME, and reports its state to tmux. It logs each
//! submitted message as a JSON line to `$STUB_LOG/<pane>.submitted`.
//!
//! With FAKE_TRUST set, it first asks whether to trust the folder and logs the
//! choice; "deaf" makes it ignore the arrow keys.
//!
//! Messages with an effect: `/dialog` opens a prompt, `/deaf` stops the
//! composer from showing what is typed, `/big` prints many lines, `/exit` ends it.

use serde_json::{json, Value};
use std::fs::File;
use std::io::{Read, Write};
use std::path::PathBuf;
use std::process::{Command, Stdio};
use std::time::{Duration, SystemTime, UNIX_EPOCH};

struct Fake {
    harness: String,
    pane: String,
    log: PathBuf,
    transcript: Option<File>,
    /// Held open, as Codex does for its approval reviews.
    _review: Option<File>,
    said: Vec<(bool, String)>,
    typed: String,
    dialog: bool,
    deaf: bool,
    /// The selected choice while it asks about the folder.
    trust: Option<usize>,
}

fn main() {
    let arg0 = std::env::args().next().unwrap();
    let harness = arg0.rsplit('/').next().unwrap().to_string();
    let pane = std::env::var("TMUX_PANE").unwrap();
    let log = PathBuf::from(std::env::var("STUB_LOG").unwrap()).join(format!("{}.submitted", pane.trim_start_matches('%')));
    Command::new("stty").args(["raw", "-echo"]).status().unwrap();
    let mut fake = Fake { harness, pane, log, transcript: None, _review: None, said: vec![], typed: String::new(), dialog: false, deaf: false, trust: None };
    fake.open_transcript();
    if fake.harness != "agy" {
        print!("\x1b[?1049h");
    }
    print!("\x1b[?2004h");
    let turns = std::env::var("FAKE_HISTORY").ok().and_then(|n| n.parse().ok()).unwrap_or(0);
    for i in 0..turns {
        fake.say(true, &format!("question {i}"));
        fake.say(false, &format!("answer {i}"));
    }
    if std::env::var("FAKE_TRUST").is_ok() {
        fake.trust = Some(0);
        fake.draw();
        return fake.read_keys();
    }
    fake.draw();
    fake.state(&std::env::var("FAKE_STATE").unwrap_or("done".into()));
    fake.read_keys();
}

impl Fake {
    fn state(&self, state: &str) {
        Command::new("tmux").args(["set", "-p", "-t", &self.pane, "@agent_state", state]).stdin(Stdio::null()).status().unwrap();
    }

    fn open_transcript(&mut self) {
        let home = PathBuf::from(std::env::var("HOME").unwrap());
        let pid = std::process::id();
        let id = format!("00000000-0000-4000-8000-{:012x}", (UNIX_EPOCH.elapsed().unwrap().as_nanos() as u64) & 0xffff_ffff_ffff);
        if self.harness == "claude" {
            let (sessions, project) = (home.join(".claude/sessions"), home.join(".claude/projects/fake"));
            std::fs::create_dir_all(&sessions).unwrap();
            std::fs::create_dir_all(&project).unwrap();
            let stat = std::fs::read_to_string("/proc/self/stat").unwrap_or_default();
            let start = stat.rsplit_once(')').and_then(|(_, r)| r.split_whitespace().nth(19)).unwrap_or("");
            let about = json!({"pid": pid, "sessionId": id, "procStart": start});
            std::fs::write(sessions.join(format!("{pid}.json")), about.to_string()).unwrap();
            // A newer transcript of another conversation in the same project.
            let other = json!({"type": "assistant", "message": {"content": [{"type": "text", "text": "WRONG CONVERSATION"}]}});
            std::fs::write(project.join("ffffffff-0000-4000-8000-000000000000.jsonl"), other.to_string() + "\n").unwrap();
            self.transcript = File::create(project.join(format!("{id}.jsonl"))).ok();
        } else if self.harness == "codex" {
            let day = home.join(".codex/sessions/2026/01/01");
            std::fs::create_dir_all(&day).unwrap();
            let open = |id: &str, source: Value, thread: &str| {
                let mut f = File::create(day.join(format!("rollout-2026-01-01T00-00-00-{id}.jsonl"))).unwrap();
                writeln!(f, "{}", json!({"type": "session_meta", "payload": {"id": id, "source": source, "thread_source": thread}})).unwrap();
                f
            };
            self.transcript = Some(open(&id, json!("cli"), "user"));
            self._review = Some(open(&id.replace("4000", "4001"), json!({"subagent": "x"}), "guardian_review"));
        }
    }

    fn say(&mut self, user: bool, text: &str) {
        self.said.push((user, text.to_string()));
        if self.harness == "agy" {
            print!("\x1b[J{}\r\n", text.replace('\n', "\r\n"));
        }
        let at = SystemTime::now().duration_since(UNIX_EPOCH).unwrap().as_secs();
        let at = format!("2026-01-01T{:02}:{:02}:{:02}Z", at / 3600 % 24, at / 60 % 60, at % 60);
        let Some(f) = &mut self.transcript else { return };
        let rows = if self.harness == "claude" {
            let role = if user { "user" } else { "assistant" };
            let mut rows = vec![json!({
                "type": role, "timestamp": at, "isSidechain": false, "origin": {"kind": "human"},
                "message": {"role": role, "content": [{"type": "text", "text": text}]},
            })];
            if user {
                let part = |p: Value| json!({"type": "assistant", "message": {"content": [p]}});
                rows.push(part(json!({"type": "thinking", "thinking": "SECRET REASONING"})));
                rows.push(part(json!({"type": "tool_use", "input": {"command": "SECRET COMMAND"}})));
                rows.push(json!({"type": "user", "toolUseResult": {}, "message": {"content": [{"type": "tool_result", "content": "SECRET OUTPUT"}]}}));
            }
            rows
        } else {
            let item = |i: Value| json!({"type": "event_msg", "timestamp": at, "payload": {"type": "item_completed", "item": i}});
            let kind = if user { "UserMessage" } else { "AgentMessage" };
            vec![
                item(json!({"type": "Reasoning", "summary_text": ["SECRET REASONING"]})),
                item(json!({"type": kind, "content": [{"type": "text", "text": text}]})),
            ]
        };
        for r in rows {
            writeln!(f, "{r}").unwrap();
        }
    }

    /// First line, sign, choices and key hints of this harness's question.
    fn trust_prompt(&self) -> (&str, &str, Vec<&str>, &str) {
        match self.harness.as_str() {
            "claude" => ("Trust this folder?", "❯", vec!["No, exit", "Yes, I trust this folder"], "enter to confirm · esc to cancel"),
            "codex" => ("Folder access", "›", vec!["1. Trust and continue", "2. Back to Agent Command Center"], "enter continue · esc back"),
            "agy" => ("Accessing workspace:", ">", vec!["Yes, I trust this folder", "No, exit"], "↑/↓ Navigate · enter Confirm"),
            _ => ("Trust project folder?", "→", vec!["Trust", "Trust (this session only)", "Do not trust"], "↑↓ navigate  enter select"),
        }
    }

    fn draw(&self) {
        if let Some(selected) = self.trust {
            let (first, sign, choices, hints) = self.trust_prompt();
            let dir = std::env::current_dir().unwrap();
            print!("\x1b[H\x1b[2J{first}\r\n{}\r\n\r\nFiles here can run code.\r\n\r\n", dir.display());
            for (i, c) in choices.iter().enumerate() {
                print!("{} {c}\r\n", if i == selected { sign } else { " " });
            }
            print!("\r\n{hints}\r\n");
            return std::io::stdout().flush().unwrap();
        }
        let rule = "─".repeat(60);
        let (sign, hint) = match self.harness.as_str() {
            "claude" => ("❯ ", "\x1b[2mTry \"fix lint errors\"\x1b[0m"),
            "codex" => ("\x1b[1m›\x1b[0m ", "\x1b[2mAsk Codex to do anything\x1b[0m"),
            "agy" => ("\x1b[94m>\x1b[39m ", ""),
            _ => ("", "\x1b[7m \x1b[0m"),
        };
        let mut out = String::new();
        if self.harness == "agy" {
            out += "\r\x1b[J";
        } else {
            out += "\x1b[H\x1b[2J";
            for (user, text) in self.said.iter().rev().take(5).rev() {
                let mark = if *user { "\x1b[38;5;248m> " } else { "\x1b[32m●\x1b[39m " };
                out += &format!("{mark}{}\x1b[0m\r\n\r\n", text.replace('\n', "\r\n  "));
            }
        }
        if self.dialog {
            out += "Do you want to run this command?\r\n❯ 1. Yes\r\n  2. No\r\n\r\nEnter to confirm · Esc to cancel";
        } else {
            let typed = if self.typed.is_empty() || self.deaf { hint.to_string() } else { self.typed.replace('\n', "\r\n  ") };
            out += &format!("\x1b[38;5;244m{rule}\r\n\x1b[39m{sign}{typed}\r\n\x1b[38;5;244m{rule}\x1b[39m\r\n  fake {} · main", self.harness);
            if self.harness == "agy" {
                // Back to the first rule, so the next message scrolls above it.
                out += &format!("\x1b[{}A", 3 + self.typed.matches('\n').count());
            }
        }
        print!("{out}");
        std::io::stdout().flush().unwrap();
    }

    fn read_keys(&mut self) {
        let mut input = std::io::stdin().lock();
        let (mut buf, mut escape, mut pasting) = ([0; 1], String::new(), false);
        let mut text = Vec::new();
        while input.read(&mut buf).is_ok_and(|n| n > 0) {
            let b = buf[0];
            if !escape.is_empty() || b == 0x1b {
                escape.push(b as char);
                match escape.as_str() {
                    "\x1b[200~" => pasting = true,
                    "\x1b[201~" => {
                        pasting = false;
                        self.draw();
                    }
                    "\x1b[A" | "\x1b[B" if self.trust.is_some() => {
                        if std::env::var("FAKE_TRUST").as_deref() != Ok("deaf") {
                            let (at, last) = (self.trust.unwrap(), self.trust_prompt().2.len() - 1);
                            self.trust = Some(if escape.ends_with('A') { at.saturating_sub(1) } else { last.min(at + 1) });
                            self.draw();
                        }
                    }
                    e if e.len() < 6 && !(e.len() > 2 && e.ends_with(|c: char| c.is_ascii_alphabetic())) => continue,
                    _ => {}
                }
                escape.clear();
                continue;
            }
            match b {
                b'\r' if !pasting => self.submit(),
                0x7f => drop(self.typed.pop()),
                b'\r' => self.typed.push('\n'),
                _ => {
                    text.push(b);
                    if let Ok(s) = std::str::from_utf8(&text) {
                        self.typed.push_str(s);
                        text.clear();
                    }
                }
            }
            if !pasting {
                self.draw();
            }
        }
    }

    fn submit(&mut self) {
        if let Some(i) = self.trust {
            let event = json!({"trust": self.trust_prompt().2[i]});
            let mut log = File::options().create(true).append(true).open(&self.log).unwrap();
            writeln!(log, "{event}").unwrap();
            self.trust = None;
            return self.state("done");
        }
        let text = std::mem::take(&mut self.typed);
        let event = if self.dialog { json!({"answered": text}) } else { json!({"text": text}) };
        let mut log = File::options().create(true).append(true).open(&self.log).unwrap();
        writeln!(log, "{event}").unwrap();
        if std::mem::take(&mut self.dialog) {
            return self.state("done");
        }
        if text.is_empty() {
            return;
        }
        match text.as_str() {
            "/dialog" => {
                self.dialog = true;
                return self.state("input");
            }
            "/exit" => {
                print!("\x1b[?2004l\x1b[?1049l");
                std::process::exit(0);
            }
            "/deaf" => self.deaf = true,
            _ => {}
        }
        self.state("working");
        self.say(true, &text);
        self.draw();
        std::thread::sleep(Duration::from_millis(300));
        let answer = match text.as_str() {
            "/big" => (0..400).map(|i| format!("line {i}")).collect::<Vec<_>>().join("\n"),
            _ => format!("You said: {text}"),
        };
        self.say(false, &answer);
        self.state("done");
    }
}
