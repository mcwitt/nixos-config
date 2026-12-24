//! Launch records: one JSON file per session, the source of truth for the tree.

use anyhow::{Context, Result};
use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::path::PathBuf;
use std::time::{SystemTime, UNIX_EPOCH};

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
pub struct Worktree {
    pub repo: String,
    pub branch: String,
}

#[derive(Serialize, Deserialize, Clone, Debug, Default)]
pub struct Record {
    pub name: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub parent: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub harness: Option<String>,
    /// The agent pane, such as `%3`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub pane: Option<String>,
    pub dir: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub worktree: Option<Worktree>,
    /// The first message as sent, skill line and footer included.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub brief: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub model: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub effort: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub args: Vec<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub session_id: Option<String>,
    /// The argv that `_run` executes in the pane.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub command: Vec<String>,
    #[serde(default)]
    pub launched_at: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub closed_at: Option<u64>,
    /// A session that bud did not launch, recorded when it launched a child.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub adopted: bool,
}

pub fn now() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|d| d.as_secs())
        .unwrap_or(0)
}

pub fn state_dir() -> PathBuf {
    if let Some(d) = std::env::var_os("BUD_STATE_DIR").filter(|d| !d.is_empty()) {
        return PathBuf::from(d);
    }
    let base = std::env::var_os("XDG_STATE_HOME")
        .filter(|d| !d.is_empty())
        .map(PathBuf::from)
        .unwrap_or_else(|| home().join(".local/state"));
    base.join("bud")
}

pub fn home() -> PathBuf {
    PathBuf::from(std::env::var_os("HOME").unwrap_or_default())
}

pub fn path(name: &str) -> PathBuf {
    state_dir().join("sessions").join(format!("{name}.json"))
}

pub fn load(name: &str) -> Option<Record> {
    let text = std::fs::read_to_string(path(name)).ok()?;
    serde_json::from_str(&text).ok()
}

pub fn save(rec: &Record) -> Result<()> {
    let _lock = lock(&rec.name)?;
    write(rec)
}

/// Load, change and save a record under its lock, so that no save lands
/// between the load and the save. `change` returns false to leave it as it is.
pub fn update(name: &str, change: impl FnOnce(&mut Record) -> bool) -> Result<()> {
    let _lock = lock(name)?;
    let Some(mut rec) = load(name) else { return Ok(()) };
    if change(&mut rec) { write(&rec) } else { Ok(()) }
}

/// Held until dropped.
fn lock(name: &str) -> Result<std::fs::File> {
    lock_file(path(name).with_extension("lock"))
}

/// Held while text is pasted and submitted, so that two senders cannot
/// mix their messages in one composer. Held until dropped.
pub fn send_lock() -> Result<std::fs::File> {
    lock_file(state_dir().join("send.lock"))
}

fn lock_file(p: PathBuf) -> Result<std::fs::File> {
    std::fs::create_dir_all(p.parent().unwrap())?;
    let f = std::fs::File::create(&p).with_context(|| format!("opening {}", p.display()))?;
    f.lock().with_context(|| format!("locking {}", p.display()))?;
    Ok(f)
}

fn write(rec: &Record) -> Result<()> {
    let p = path(&rec.name);
    // By process: the session-closed hook can save while `bud close` does.
    let tmp = p.with_extension(format!("tmp.{}", std::process::id()));
    std::fs::write(&tmp, serde_json::to_string_pretty(rec)? + "\n")
        .with_context(|| format!("writing {}", tmp.display()))?;
    std::fs::rename(&tmp, &p)?;
    Ok(())
}

pub fn all() -> HashMap<String, Record> {
    let mut out = HashMap::new();
    let Ok(entries) = std::fs::read_dir(state_dir().join("sessions")) else { return out };
    for e in entries.flatten() {
        let p = e.path();
        if p.extension().is_some_and(|x| x == "json") {
            if let Some(rec) = std::fs::read_to_string(&p).ok().and_then(|t| serde_json::from_str::<Record>(&t).ok()) {
                out.insert(rec.name.clone(), rec);
            }
        }
    }
    out
}

/// A random version-4 UUID, for harnesses that take a session ID at launch.
pub fn uuid() -> String {
    let mut b = [0u8; 16];
    if let Ok(mut f) = std::fs::File::open("/dev/urandom") {
        use std::io::Read;
        let _ = f.read_exact(&mut b);
    }
    b[6] = (b[6] & 0x0f) | 0x40;
    b[8] = (b[8] & 0x3f) | 0x80;
    let h: String = b.iter().map(|x| format!("{x:02x}")).collect();
    format!("{}-{}-{}-{}-{}", &h[0..8], &h[8..12], &h[12..16], &h[16..20], &h[20..32])
}
