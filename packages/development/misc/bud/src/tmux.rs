//! A thin layer over the tmux CLI.

use anyhow::{bail, Context, Result};
use std::collections::HashMap;
use std::io::Write;
use std::process::{Command, Stdio};
use std::sync::atomic::{AtomicU32, Ordering};

pub fn run(args: &[&str]) -> Result<String> {
    let out = Command::new("tmux")
        .args(args)
        .stdin(Stdio::null())
        .output()
        .context("running tmux")?;
    if !out.status.success() {
        let err = String::from_utf8_lossy(&out.stderr);
        bail!("tmux {}: {}", args.first().unwrap_or(&""), err.trim());
    }
    Ok(String::from_utf8_lossy(&out.stdout).into_owned())
}

pub fn run_with_input(args: &[&str], input: &str) -> Result<()> {
    let mut child = Command::new("tmux")
        .args(args)
        .stdin(Stdio::piped())
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .spawn()
        .context("running tmux")?;
    child.stdin.take().unwrap().write_all(input.as_bytes())?;
    let out = child.wait_with_output()?;
    if !out.status.success() {
        bail!("tmux {}: {}", args[0], String::from_utf8_lossy(&out.stderr).trim());
    }
    Ok(())
}

/// Put `text` in a new paste buffer and return the buffer's name.
pub fn load_buffer(text: &str) -> Result<String> {
    static COUNT: AtomicU32 = AtomicU32::new(0);
    let name = format!("bud-{}-{}", std::process::id(), COUNT.fetch_add(1, Ordering::Relaxed));
    run_with_input(&["load-buffer", "-b", &name, "-"], text)?;
    Ok(name)
}

pub fn has_session(name: &str) -> bool {
    Command::new("tmux")
        .args(["has-session", "-t", &format!("={name}")])
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .status()
        .is_ok_and(|s| s.success())
}

/// `display-message -p` of `fmt` for `target`, or None if tmux fails.
pub fn display(target: &str, fmt: &str) -> Option<String> {
    run(&["display-message", "-p", "-t", target, fmt])
        .ok()
        .map(|s| s.trim_end_matches('\n').to_string())
}

/// The pane this process runs in, if it runs inside tmux.
pub fn current_pane() -> Option<String> {
    std::env::var("TMUX").ok()?;
    std::env::var("TMUX_PANE").ok().filter(|p| !p.is_empty())
}

/// Separates fields in tmux formats. Without a UTF-8 locale, tmux prints a
/// tab or any other control character as `_`.
pub const SEP: &str = "<|>";

pub struct Session {
    pub created: u64,
    pub attached: bool,
    pub activity: u64,
    /// The working directory of the session's active pane.
    pub path: String,
}

pub struct Pane {
    pub session: String,
    pub id: String,
    pub dead: bool,
    pub dead_status: i32,
    pub state: String,
    pub pid: u32,
}

/// All sessions and panes of the server, read once.
#[derive(Default)]
pub struct Snapshot {
    pub sessions: HashMap<String, Session>,
    pub panes: Vec<Pane>,
}

impl Snapshot {
    pub fn read() -> Snapshot {
        let mut snap = Snapshot::default();
        let fmt = ["#{session_name}", "#{session_created}", "#{session_attached}", "#{session_activity}", "#{pane_current_path}"].join(SEP);
        // No server running means no sessions.
        let Ok(out) = run(&["list-sessions", "-F", &fmt]) else { return snap };
        for line in out.lines() {
            let f: Vec<&str> = line.split(SEP).collect();
            if f.len() != 5 {
                continue;
            }
            snap.sessions.insert(
                f[0].to_string(),
                Session {
                    created: f[1].parse().unwrap_or(0),
                    attached: f[2].parse::<u32>().unwrap_or(0) > 0,
                    activity: f[3].parse().unwrap_or(0),
                    path: f[4].to_string(),
                },
            );
        }
        let fmt = ["#{session_name}", "#{pane_id}", "#{pane_dead}", "#{pane_dead_status}", "#{@agent_state}", "#{pane_pid}"].join(SEP);
        if let Ok(out) = run(&["list-panes", "-a", "-F", &fmt]) {
            for line in out.lines() {
                let f: Vec<&str> = line.split(SEP).collect();
                if f.len() != 6 {
                    continue;
                }
                snap.panes.push(Pane {
                    session: f[0].to_string(),
                    id: f[1].to_string(),
                    dead: f[2] == "1",
                    dead_status: f[3].parse().unwrap_or(0),
                    state: f[4].to_string(),
                    pid: f[5].parse().unwrap_or(0),
                });
            }
        }
        snap
    }

    pub fn pane(&self, session: &str, id: &str) -> Option<&Pane> {
        self.panes.iter().find(|p| p.session == session && p.id == id)
    }

    pub fn session_panes(&self, session: &str) -> Vec<&Pane> {
        self.panes.iter().filter(|p| p.session == session).collect()
    }

    pub fn session_of_pane(&self, id: &str) -> Option<&str> {
        self.panes.iter().find(|p| p.id == id).map(|p| p.session.as_str())
    }
}

/// The last `lines` nonblank lines of a pane's screen.
pub fn capture(pane: &str, lines: usize) -> Vec<String> {
    let start = format!("-{}", (lines * 4).max(200));
    let text = run(&["capture-pane", "-p", "-J", "-t", pane, "-S", &start]).unwrap_or_default();
    let all: Vec<String> = text
        .lines()
        .map(|l| l.trim_end().to_string())
        .filter(|l| !l.trim().is_empty())
        .collect();
    all[all.len().saturating_sub(lines)..].to_vec()
}

/// A pane's screen and the last `history` lines above it, with colours,
/// without the blank lines at the end. Reading only.
pub fn screen(pane: &str, history: usize) -> Vec<String> {
    let start = format!("-{history}");
    let text = run(&["capture-pane", "-p", "-e", "-t", pane, "-S", &start]).unwrap_or_default();
    let mut lines: Vec<String> = text.lines().map(String::from).collect();
    while lines.last().is_some_and(|l| plain(l).trim().is_empty()) {
        lines.pop();
    }
    lines
}

/// `s` without its escape sequences.
pub fn plain(s: &str) -> String {
    let mut out = String::new();
    let mut chars = s.chars().peekable();
    while let Some(c) = chars.next() {
        if c != '\x1b' {
            out.push(c);
            continue;
        }
        match chars.next() {
            // CSI: parameters, then one final byte.
            Some('[') => {
                for c in chars.by_ref() {
                    if ('\x40'..='\x7e').contains(&c) {
                        break;
                    }
                }
            }
            // OSC: to BEL or ST.
            Some(']') => {
                while let Some(c) = chars.next() {
                    if c == '\x07' || (c == '\x1b' && chars.next_if_eq(&'\\').is_some()) {
                        break;
                    }
                }
            }
            _ => {}
        }
    }
    out
}

/// SGR parameters of one `\x1b[…m` sequence, applied to the attributes
/// that placeholders (dim) and drawn cursors (inverse) have.
fn apply_sgr(params: &str, dim: &mut bool, inverse: &mut bool) {
    let mut codes = params.split([';', ':']);
    while let Some(code) = codes.next() {
        match code {
            "" | "0" => (*dim, *inverse) = (false, false),
            "2" => *dim = true,
            "22" => *dim = false,
            "7" => *inverse = true,
            "27" => *inverse = false,
            // A colour's own numbers are not attributes.
            "38" | "48" | "58" => match codes.next() {
                Some("5") => drop(codes.next()),
                Some("2") => drop(codes.nth(2)),
                _ => {}
            },
            _ => {}
        }
    }
}

/// The text of `lines` (with escapes) that is neither dim nor inverse. The
/// attributes carry from one line to the next, as in tmux's output.
fn typed_text(lines: &[String]) -> Vec<String> {
    let (mut dim, mut inverse) = (false, false);
    let mut out = Vec::new();
    for line in lines {
        let mut text = String::new();
        let mut rest = line.as_str();
        while let Some(i) = rest.find('\x1b') {
            if !dim && !inverse {
                text.push_str(&rest[..i]);
            }
            rest = &rest[i..];
            let end = match rest.as_bytes().get(1) {
                Some(b'[') => rest[2..].find(|c| ('\x40'..='\x7e').contains(&c)).map(|e| e + 3),
                Some(b']') => match (rest.find('\x07'), rest.find("\x1b\\")) {
                    (Some(a), Some(b)) => Some((a + 1).min(b + 2)),
                    (a, b) => a.map(|a| a + 1).or(b.map(|b| b + 2)),
                },
                Some(c) if c.is_ascii() => Some(2),
                _ => Some(1),
            };
            let end = end.unwrap_or(rest.len());
            if rest.starts_with("\x1b[") && rest[..end].ends_with('m') {
                apply_sgr(&rest[2..end - 1], &mut dim, &mut inverse);
            }
            rest = &rest[end..];
        }
        if !dim && !inverse {
            text.push_str(rest);
        }
        out.push(text);
    }
    out
}

/// What is typed in an agent's composer: the lines between the last two
/// horizontal rules on its screen, without the prompt sign and without dim
/// text, which is a placeholder or a suggestion. None if there is no such box, as
/// under a dialog, in a shell mode or in an editor. `prompt`
/// is None for a composer that has no prompt sign.
pub fn composer(screen: &[String], prompt: Option<&[char]>) -> Option<String> {
    let is_rule = |l: &String| plain(l).trim_start().starts_with("────────");
    let bottom = screen.iter().rposition(is_rule)?;
    let top = screen[..bottom].iter().rposition(is_rule)?;
    // From the top of the screen: attributes can carry over the rule.
    let mut typed = typed_text(&screen[..bottom]).split_off(top + 1);
    if let Some(signs) = prompt {
        let first = plain(screen.get(top + 1)?);
        if !signs.contains(&first.chars().next()?) || first.chars().nth(1).is_some_and(|c| !c.is_whitespace()) {
            return None;
        }
        // The sign itself can be dim.
        if let Some(rest) = typed[0].strip_prefix(signs) {
            typed[0] = rest.to_string();
        }
    } else if bottom == top + 1 {
        return None;
    }
    Some(typed.iter().map(|l| l.trim()).collect::<Vec<_>>().join("\n").trim().to_string())
}

/// Startup and confirmation screens seen in agent TUIs. Typed text or Enter
/// there picks a choice instead of reaching the agent. A miss only means
/// `send` cannot refuse on that screen.
const DIALOG_MARKERS: &[&str] = &[
    "Enter to confirm",
    "enter confirm",
    "Esc to cancel",
    "Trust this folder",
    "Trust project folder",
    "Do you trust",
    "Hooks need review",
    "Update Available",
];

pub fn dialog_open(pane: &str) -> bool {
    capture(pane, 15)
        .iter()
        .any(|l| DIALOG_MARKERS.iter().any(|m| l.contains(m)))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn composer_of(lines: &[&str], prompt: Option<&[char]>) -> Option<String> {
        composer(&lines.iter().map(|l| l.to_string()).collect::<Vec<_>>(), prompt)
    }

    const RULE: &str = "\x1b[38;5;244m────────────────────";
    const SIGNS: Option<&[char]> = Some(&['❯', '›', '>']);

    #[test]
    fn composer_reads_only_typed_text() {
        // As Claude Code, Codex and Antigravity draw it, through capture-pane -e.
        let claude = ["text", RULE, "\x1b[39m❯ \x1b[2mTry \"fix lint\"\x1b[0m", RULE, "\x1b[39m  ~/x · main"];
        assert_eq!(composer_of(&claude, SIGNS).as_deref(), Some(""));
        let codex = [RULE, "\x1b[1m\x1b[39m›\x1b[0m \x1b[2mAsk Codex\x1b[0m", RULE, "status"];
        assert_eq!(composer_of(&codex, SIGNS).as_deref(), Some(""));
        assert_eq!(composer_of(&[RULE, "\x1b[94m>\x1b[39m", RULE], SIGNS).as_deref(), Some(""));
        // A draft, over two lines; the 2 in a colour does not make it dim.
        let draft = [RULE, "\x1b[38;2;2;2;2m❯ half a", "  thought\x1b[39m", RULE, ""];
        assert_eq!(composer_of(&draft, SIGNS).as_deref(), Some("half a\nthought"));
        // The attributes of a line above carry over.
        let dimmed = ["\x1b[2mnote", RULE, "\x1b[0m❯ mine", RULE];
        assert_eq!(composer_of(&dimmed, SIGNS).as_deref(), Some("mine"));
    }

    #[test]
    fn composer_is_absent_under_other_screens() {
        assert_eq!(composer_of(&["$ ls", "file"], SIGNS), None);
        assert_eq!(composer_of(&[RULE, "Do you want to proceed?", "❯ 1. Yes", RULE], SIGNS), None);
        assert_eq!(composer_of(&[RULE, "! ls", RULE], SIGNS), None);
        assert_eq!(composer_of(&[RULE], SIGNS), None);
        // pi has no prompt sign and draws its cursor.
        assert_eq!(composer_of(&[RULE, "\x1b[7m\x1b[39m \x1b[0m", RULE, "~"], None).as_deref(), Some(""));
        assert_eq!(composer_of(&[RULE, "hey\x1b[7m \x1b[0m", RULE, "~"], None).as_deref(), Some("hey"));
    }
}
