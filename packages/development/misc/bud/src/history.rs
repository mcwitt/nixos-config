//! What an agent said before its current screen.
//!
//! Claude Code and Codex draw on the alternate screen, which has no tmux
//! history, so their history comes from the transcript they write. A
//! transcript is used only when the running process identifies it; the newest
//! file in a directory is never taken as a guess.

use crate::agents::Agent;
use crate::procs;
use crate::record;
use crate::redact::redact;
use crate::tmux::{self, SEP};
use serde_json::{json, Value};
use std::io::{BufRead, Read, Seek, SeekFrom};
use std::path::{Path, PathBuf};

const PAGE_MESSAGES: usize = 40;
const PAGE_LINES: u64 = 300;
/// How much of a transcript one request reads.
const SCAN_BYTES: u64 = 32 << 20;
const CHUNK: u64 = 256 << 10;
/// A longer line is a tool payload or an image; it is passed over.
const MAX_LINE: usize = 8 << 20;
const MAX_TEXT: usize = 64 << 10;

struct Transcript {
    path: PathBuf,
    /// Names the conversation, for the page to notice when it changes.
    source: String,
    note: Option<&'static str>,
    parse: fn(&Value) -> Option<Message>,
}

struct Message {
    role: &'static str,
    text: String,
}

pub enum Page {
    Ok(Value),
    /// `before` belongs to another conversation, or tmux dropped its lines.
    Stale,
}

pub fn page(agent: &Agent, source: Option<&str>, before: Option<u64>) -> Page {
    let missing = match transcript(agent) {
        Ok(t) => {
            if before.is_some() && source != Some(&t.source) {
                return Page::Stale;
            }
            match read_back(&t.path, before, t.parse) {
                Ok((items, before)) => {
                    return Page::Ok(json!({
                        "kind": "messages", "source": t.source, "note": t.note, "items": items, "before": before,
                    }))
                }
                Err(_) => "Its transcript cannot be read.",
            }
        }
        Err(why) => why,
    };
    if agent.info.alternate {
        return Page::Ok(json!({
            "kind": "unavailable",
            "reason": format!("{missing} It draws on the terminal's alternate screen, which keeps no scrollback, so only Live is available."),
        }));
    }
    terminal(agent, source, before, 5)
}

// ------------------------------------------------------------- transcripts

fn transcript(agent: &Agent) -> Result<Transcript, &'static str> {
    match agent.adapter.map(|a| a.name) {
        Some("claude") => claude(agent),
        Some("codex") => codex(agent),
        _ => Err("bud reads no transcript for this agent."),
    }
}

fn is_uuid(s: &str) -> bool {
    s.len() == 36 && s.chars().all(|c| c.is_ascii_hexdigit() || c == '-')
}

/// Claude Code keeps `sessions/<pid>.json` for each running process, with
/// the conversation it is in now; `/clear` and `/resume` change it. The start
/// time tells whether the file is about this process or an earlier one that had
/// its PID. Without such a file, the ID that bud launched it with.
fn claude(agent: &Agent) -> Result<Transcript, &'static str> {
    let process = agent.process.as_ref();
    let base = process
        .and_then(|p| procs::env_var(p.pid, "CLAUDE_CONFIG_DIR"))
        .map(PathBuf::from)
        .unwrap_or_else(|| record::home().join(".claude"));
    let running = process.and_then(|p| {
        let text = std::fs::read_to_string(base.join("sessions").join(format!("{}.json", p.pid))).ok()?;
        let v: Value = serde_json::from_str(&text).ok()?;
        let same = v["pid"].as_u64() == Some(p.pid.into()) && v["procStart"].as_str() == Some(&p.start.to_string());
        same.then(|| v["sessionId"].as_str().map(String::from)).flatten()
    });
    let (id, note) = match running {
        Some(id) => (id, None),
        None => {
            let id = agent.rec.as_ref().and_then(|r| r.session_id.clone());
            let id = id.ok_or("Claude Code does not report which conversation it is in, and bud has no session ID for it.")?;
            (id, Some("This is the conversation bud launched. If /clear or /resume was used since, it is not the current one."))
        }
    };
    if !is_uuid(&id) {
        return Err("Its session ID is not valid.");
    }
    let file = format!("{id}.jsonl");
    let projects = std::fs::read_dir(base.join("projects")).map_err(|_| "Claude Code has no transcripts here.")?;
    let mut paths = projects.flatten().map(|d| d.path().join(&file)).filter(|p| p.is_file());
    let path = paths.next().ok_or("Its conversation has no transcript yet.")?;
    if paths.next().is_some() {
        return Err("More than one transcript has its session ID.");
    }
    Ok(Transcript { path, source: format!("claude:{id}"), note, parse: claude_message })
}

/// Codex holds the rollout file of each open thread open. Its helper threads
/// (approval reviews, subagents, side chats) have files too; the first
/// line of a file tells whose thread it is.
fn codex(agent: &Agent) -> Result<Transcript, &'static str> {
    let process = agent.process.as_ref().ok_or("Codex is not running.")?;
    let mut found: Vec<(String, PathBuf)> = Vec::new();
    for pid in &process.tree {
        for path in procs::open_files(*pid) {
            let name = path.file_name().and_then(|n| n.to_str()).unwrap_or("");
            if !name.starts_with("rollout-") || !name.ends_with(".jsonl") || found.iter().any(|(_, p)| *p == path) {
                continue;
            }
            if let Some(id) = codex_user_thread(&path) {
                found.push((id, path));
            }
        }
    }
    match found.len() {
        1 => {
            let (id, path) = found.remove(0);
            Ok(Transcript { path, source: format!("codex:{id}"), note: None, parse: codex_message })
        }
        0 => Err("Codex has no transcript open in this pane. It has none before its first message, or when it runs through the shared daemon."),
        _ => Err("Codex has more than one conversation open in this pane, and bud cannot tell which one is on the screen."),
    }
}

fn codex_user_thread(path: &Path) -> Option<String> {
    let mut line = String::new();
    std::io::BufReader::new(std::fs::File::open(path).ok()?.take(MAX_LINE as u64)).read_line(&mut line).ok()?;
    let v: Value = serde_json::from_str(&line).ok()?;
    let meta = &v["payload"];
    let user = v["type"] == "session_meta" && meta["source"] == "cli" && matches!(meta["thread_source"].as_str(), None | Some("user"));
    user.then(|| meta["id"].as_str().map(String::from)).flatten()
}

/// The text a user saw in one line of a Claude Code transcript. Reasoning,
/// tool calls and results, subagents, and text the program inserted for the
/// model are left out: only what is known to be visible is let through.
fn claude_message(v: &Value) -> Option<Message> {
    if v["isSidechain"] == true || v["isMeta"] == true || v["isCompactSummary"] == true {
        return None;
    }
    let text = |c: &Value| match c {
        Value::String(s) => s.clone(),
        Value::Array(parts) => {
            let texts: Vec<&str> = parts.iter().filter(|p| p["type"] == "text").filter_map(|p| p["text"].as_str()).collect();
            texts.join("\n\n")
        }
        _ => String::new(),
    };
    match v["type"].as_str()? {
        "assistant" => Some(Message { role: "assistant", text: text(&v["message"]["content"]) }),
        "user" if v.get("toolUseResult").is_none() => {
            let text = text(&v["message"]["content"]);
            let human = v["origin"]["kind"] == "human";
            // Versions before `origin` marked inserted text only by its tag.
            let old = v.get("origin").is_none_or(Value::is_null) && !text.trim_start().starts_with('<');
            (human || old).then(|| Message { role: "user", text: typed_by_user(&text) })
        }
        // A message that the agent took in the middle of a turn.
        "attachment" => {
            let a = &v["attachment"];
            let human = a["type"] == "queued_command" && a["origin"]["kind"] == "human" && a["isMeta"] != true;
            human.then(|| Message { role: "user", text: typed_by_user(&text(&a["prompt"])) })
        }
        _ => None,
    }
}

/// A user message without the tags that Claude Code puts around it.
fn typed_by_user(text: &str) -> String {
    let between = |tag: &str| {
        let start = text.find(&format!("<{tag}>"))? + tag.len() + 2;
        Some(text[start..].split(&format!("</{tag}>")).next().unwrap_or("").trim())
    };
    if text.trim_start().starts_with("<command-") {
        if let Some(name) = between("command-name") {
            return format!("{name} {}", between("command-args").unwrap_or("")).trim().to_string();
        }
    }
    let tag = |l: &str| (l.starts_with("<pasted_content ") || l.starts_with("</pasted_content")) && l.ends_with('>');
    text.lines().filter(|l| !tag(l.trim())).collect::<Vec<_>>().join("\n")
}

fn codex_message(v: &Value) -> Option<Message> {
    let p = &v["payload"];
    if v["type"] != "event_msg" || p["type"] != "item_completed" {
        return None;
    }
    let item = &p["item"];
    let role = match item["type"].as_str()? {
        "UserMessage" => "user",
        "AgentMessage" => "assistant",
        _ => return None,
    };
    let parts = item["content"].as_array()?;
    let is_text = |p: &&Value| p["type"].as_str().is_some_and(|t| t.eq_ignore_ascii_case("text"));
    let texts: Vec<&str> = parts.iter().filter(is_text).filter_map(|p| p["text"].as_str()).collect();
    Some(Message { role, text: texts.join("\n\n") })
}

/// The messages before byte `before` (the end of the file if None), oldest
/// first, and the offset for the page before them, or None at the start. A
/// message's ID is the offset of its line. An offset inside a line is harmless:
/// a part of a line is not JSON.
fn read_back(path: &Path, before: Option<u64>, parse: fn(&Value) -> Option<Message>) -> std::io::Result<(Vec<Value>, Option<u64>)> {
    let mut file = std::fs::File::open(path)?;
    let end = file.metadata()?.len();
    let mut pos = before.unwrap_or(end).min(end);
    let floor = pos.saturating_sub(SCAN_BYTES);
    let mut items = Vec::new();
    // The end of a line whose start is not read yet, and whether that line
    // is too long to keep.
    let mut carry: Vec<u8> = Vec::new();
    let mut skip = false;
    while pos > floor {
        let start = pos.saturating_sub(CHUNK);
        let mut data = vec![0; (pos - start) as usize];
        file.seek(SeekFrom::Start(start))?;
        file.read_exact(&mut data)?;
        data.append(&mut carry);
        pos = start;
        let mut line_end = data.len();
        loop {
            let newline = data[..line_end].iter().rposition(|b| *b == b'\n');
            let line_start = match newline {
                Some(i) => i + 1,
                None if pos == 0 => 0,
                None => break,
            };
            let line = &data[line_start..line_end];
            let at = pos + line_start as u64;
            if !std::mem::take(&mut skip) && !line.is_empty() {
                if let Some(item) = serde_json::from_slice(line).ok().and_then(|v| item(&v, at, parse)) {
                    items.push(item);
                }
            }
            if items.len() >= PAGE_MESSAGES {
                items.reverse();
                return Ok((items, (at > 0).then_some(at)));
            }
            match newline {
                Some(i) => line_end = i,
                None => {
                    items.reverse();
                    return Ok((items, None));
                }
            }
        }
        data.truncate(line_end);
        carry = data;
        if carry.len() > MAX_LINE {
            carry = Vec::new();
            skip = true;
        }
    }
    items.reverse();
    Ok((items, (pos > 0).then_some(pos)))
}

fn item(v: &Value, at: u64, parse: fn(&Value) -> Option<Message>) -> Option<Value> {
    let m = parse(v)?;
    // tmux::plain also drops escapes that a user pasted.
    let mut text = redact(&tmux::plain(m.text.trim()));
    if text.is_empty() {
        return None;
    }
    let cut = text.len() > MAX_TEXT;
    if cut {
        let end = (0..=MAX_TEXT).rev().find(|i| text.is_char_boundary(*i)).unwrap_or(0);
        text.truncate(end);
    }
    Some(json!({"id": at, "role": m.role, "text": text, "cut": cut, "at": v["timestamp"].as_str()}))
}

// ------------------------------------------------------------- tmux history

/// Lines are counted from the oldest that tmux holds, so new output does not
/// move them. When tmux reaches its limit it drops the oldest lines, and the
/// page starts again.
fn terminal(agent: &Agent, source: Option<&str>, before: Option<u64>, retries: u32) -> Page {
    let fail = || Page::Ok(json!({"kind": "unavailable", "reason": "tmux gave no history for this session."}));
    let size = || {
        let s = tmux::display(&agent.pane, &format!("#{{history_size}}{SEP}#{{pane_height}}"))?;
        let (history, height) = s.split_once(SEP)?;
        Some((history.parse::<u64>().ok()?, height.parse::<u64>().ok()?))
    };
    let Some((history, height)) = size() else { return fail() };
    let total = history + height;
    // The page sends back the total it saw first; a smaller one now means dropped lines.
    let seen = source.and_then(|s| s.strip_prefix("tmux:")).and_then(|s| s.parse::<u64>().ok());
    if before.is_some_and(|b| b > total) || before.is_some() && seen.is_none_or(|s| s > total) {
        return Page::Stale;
    }
    let end = before.unwrap_or(total);
    let start = end.saturating_sub(PAGE_LINES);
    let row = |n: u64| (n as i64 - history as i64).to_string();
    if end == 0 {
        return Page::Ok(json!({"kind": "terminal", "source": format!("tmux:{total}"), "lines": [], "start": 0, "before": null}));
    }
    let Ok(text) = tmux::run(&["capture-pane", "-p", "-e", "-t", &agent.pane, "-S", &row(start), "-E", &row(end - 1)]) else {
        return fail();
    };
    // Output that arrived in between moved the lines: count again.
    if retries > 0 && size() != Some((history, height)) {
        return terminal(agent, source, before, retries - 1);
    }
    let mut lines: Vec<String> = redact(&text).lines().map(String::from).collect();
    if before.is_none() {
        while lines.last().is_some_and(|l| tmux::plain(l).trim().is_empty()) {
            lines.pop();
        }
    }
    Page::Ok(json!({
        "kind": "terminal", "source": format!("tmux:{total}"), "lines": lines, "start": start,
        "before": (start > 0).then_some(start),
    }))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn claude(v: Value) -> Option<(&'static str, String)> {
        claude_message(&v).map(|m| (m.role, m.text)).filter(|(_, t)| !t.is_empty())
    }

    #[test]
    fn claude_shows_only_visible_text() {
        let say = |c: Value| json!({"type": "assistant", "isSidechain": false, "message": {"content": c}});
        assert_eq!(claude(say(json!([{"type": "text", "text": "hi"}]))), Some(("assistant", "hi".into())));
        assert_eq!(claude(say(json!([{"type": "thinking", "thinking": "hmm"}]))), None);
        assert_eq!(claude(say(json!([{"type": "tool_use", "input": {"command": "x"}}]))), None);
        let user = |extra: Value| {
            let mut v = json!({"type": "user", "isSidechain": false, "origin": {"kind": "human"}, "message": {"content": "do it"}});
            v.as_object_mut().unwrap().extend(extra.as_object().unwrap().clone());
            claude(v)
        };
        assert_eq!(user(json!({})), Some(("user", "do it".into())));
        for hidden in [
            json!({"isMeta": true}),
            json!({"isSidechain": true}),
            json!({"isCompactSummary": true}),
            json!({"toolUseResult": {"stdout": "x"}}),
            json!({"origin": {"kind": "task-notification"}}),
            json!({"origin": null, "message": {"content": "<local-command-stdout>x"}}),
            json!({"origin": null, "message": {"content": [{"type": "tool_result", "content": "x"}]}}),
        ] {
            assert_eq!(user(hidden.clone()), None, "{hidden}");
        }
        let command = "<command-message>bud</command-message>\n<command-name>/bud</command-name>\n<command-args>a b</command-args>";
        assert_eq!(user(json!({"message": {"content": command}})), Some(("user", "/bud a b".into())));
        let pasted = "<pasted_content id=\"1\">\nline\n</pasted_content id=\"1\">";
        assert_eq!(user(json!({"message": {"content": pasted}})), Some(("user", "line".into())));
        let queued = |kind: &str| claude(json!({"type": "attachment", "attachment": {"type": "queued_command", "prompt": "also", "origin": {"kind": kind}}}));
        assert_eq!(queued("human"), Some(("user", "also".into())));
        assert_eq!(queued("task-notification"), None);
    }

    #[test]
    fn codex_shows_only_messages() {
        let item = |i: Value| codex_message(&json!({"type": "event_msg", "payload": {"type": "item_completed", "item": i}})).map(|m| (m.role, m.text));
        assert_eq!(item(json!({"type": "AgentMessage", "content": [{"type": "Text", "text": "hi"}]})), Some(("assistant", "hi".into())));
        assert_eq!(item(json!({"type": "UserMessage", "content": [{"type": "skill", "name": "s"}, {"type": "text", "text": "go"}]})), Some(("user", "go".into())));
        assert_eq!(item(json!({"type": "Reasoning", "summary_text": ["x"]})), None);
        assert_eq!(item(json!({"type": "CommandExecution", "aggregated_output": "x"})), None);
        let inserted = json!({"type": "response_item", "payload": {"type": "message", "role": "user", "content": [{"type": "input_text", "text": "x"}]}});
        assert!(codex_message(&inserted).is_none());
    }

    #[test]
    fn pages_join_without_gaps_across_long_lines() {
        let path = std::env::temp_dir().join(format!("bud-history-{}.jsonl", std::process::id()));
        let mut text = String::new();
        for i in 0..100 {
            text += &(json!({"type": "assistant", "message": {"content": [{"type": "text", "text": format!("m{i}")}]}}).to_string() + "\n");
            if i % 30 == 0 {
                // A tool result longer than a chunk, and one longer than is kept.
                let size = if i == 60 { MAX_LINE + 1000 } else { CHUNK as usize * 2 };
                text += &(json!({"type": "user", "toolUseResult": "x".repeat(size)}).to_string() + "\n");
            }
        }
        text += "{\"type\": \"assistant\", \"mess";
        std::fs::write(&path, text).unwrap();
        let mut all: Vec<String> = Vec::new();
        let mut before = None;
        loop {
            let (items, next) = read_back(&path, before, claude_message).unwrap();
            let page: Vec<String> = items.iter().map(|i| i["text"].as_str().unwrap().to_string()).collect();
            all.splice(0..0, page);
            match next {
                Some(n) => before = Some(n),
                None => break,
            }
        }
        std::fs::remove_file(&path).unwrap();
        assert_eq!(all, (0..100).map(|i| format!("m{i}")).collect::<Vec<_>>());
    }
}
