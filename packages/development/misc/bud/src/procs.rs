//! Processes started from tmux panes. These checks read /proc, so they run
//! on Linux only; elsewhere they report that nothing was checked.

use std::collections::{HashMap, HashSet};
use std::path::Path;

pub const SUPPORTED: bool = cfg!(target_os = "linux");

pub struct Proc {
    pub pid: u32,
    pub pane: String,
    pub cwd: String,
    pub args: String,
}

/// One line of the process table.
pub struct Stat {
    pub ppid: u32,
    pub comm: String,
    pub pgrp: i64,
    /// The foreground process group of the process's terminal.
    pub tpgid: i64,
    /// In clock ticks since boot; with the PID it names one process.
    pub start: u64,
}

fn parse_stat(stat: &str) -> Option<Stat> {
    let (head, rest) = stat.rsplit_once(')')?;
    let f: Vec<&str> = rest.split_whitespace().collect();
    Some(Stat {
        ppid: f.get(1)?.parse().ok()?,
        comm: head.split_once('(')?.1.to_string(),
        pgrp: f.get(2)?.parse().ok()?,
        tpgid: f.get(5)?.parse().ok()?,
        start: f.get(19)?.parse().ok()?,
    })
}

pub fn table() -> HashMap<u32, Stat> {
    proc_dirs()
        .filter_map(|(pid, dir)| Some((pid, parse_stat(&std::fs::read_to_string(dir.join("stat")).ok()?)?)))
        .collect()
}

pub fn cmdline(pid: u32) -> Vec<String> {
    let raw = std::fs::read(format!("/proc/{pid}/cmdline")).unwrap_or_default();
    raw.split(|b| *b == 0).filter(|a| !a.is_empty()).map(|a| String::from_utf8_lossy(a).into_owned()).collect()
}

/// A variable of the environment that `pid` started with.
pub fn env_var(pid: u32, name: &str) -> Option<String> {
    let raw = std::fs::read(format!("/proc/{pid}/environ")).ok()?;
    let prefix = format!("{name}=");
    raw.split(|b| *b == 0)
        .find_map(|kv| kv.strip_prefix(prefix.as_bytes()))
        .map(|v| String::from_utf8_lossy(v).into_owned())
        .filter(|v| !v.is_empty())
}

/// The files that `pid` holds open.
pub fn open_files(pid: u32) -> Vec<std::path::PathBuf> {
    let Ok(fds) = std::fs::read_dir(format!("/proc/{pid}/fd")) else { return vec![] };
    fds.flatten().filter_map(|e| std::fs::read_link(e.path()).ok()).collect()
}

/// `pids` and every process below them.
pub fn descendants(pids: &[u32]) -> HashSet<u32> {
    let mut children: HashMap<u32, Vec<u32>> = HashMap::new();
    for (pid, stat) in table() {
        children.entry(stat.ppid).or_default().push(pid);
    }
    let mut out = HashSet::new();
    let mut todo: Vec<u32> = pids.to_vec();
    while let Some(p) = todo.pop() {
        if out.insert(p) {
            todo.extend(children.get(&p).into_iter().flatten());
        }
    }
    out
}

pub fn alive(pid: u32) -> bool {
    Path::new(&format!("/proc/{pid}")).exists()
}

fn proc_dirs() -> impl Iterator<Item = (u32, std::path::PathBuf)> {
    std::fs::read_dir("/proc")
        .into_iter()
        .flatten()
        .flatten()
        .filter_map(|e| Some((e.file_name().to_str()?.parse::<u32>().ok()?, e.path())))
}

/// Processes of this user that inherited TMUX_PANE from the tmux server at `socket`.
fn pane_processes(socket: &str) -> Vec<Proc> {
    let me = std::process::id();
    let mut out = Vec::new();
    for (pid, dir) in proc_dirs() {
        if pid == me {
            continue;
        }
        let Ok(environ) = std::fs::read(dir.join("environ")) else { continue };
        let mut pane = None;
        let mut sock = None;
        for kv in environ.split(|b| *b == 0) {
            if let Some(v) = kv.strip_prefix(b"TMUX_PANE=") {
                pane = Some(String::from_utf8_lossy(v).into_owned());
            } else if let Some(v) = kv.strip_prefix(b"TMUX=") {
                let v = String::from_utf8_lossy(v);
                sock = v.split(',').next().map(str::to_string);
            }
        }
        let (Some(pane), Some(sock)) = (pane, sock) else { continue };
        if pane.is_empty() || sock != socket {
            continue;
        }
        let args = std::fs::read(dir.join("cmdline"))
            .map(|c| String::from_utf8_lossy(&c).replace('\0', " ").trim().to_string())
            .unwrap_or_default();
        let cwd = std::fs::read_link(dir.join("cwd"))
            .map(|p| p.display().to_string())
            .unwrap_or_default();
        out.push(Proc { pid, pane, cwd, args });
    }
    out
}

/// Processes whose tmux pane is gone; only those from `panes` if given.
pub fn strays(socket: &str, live: &HashSet<String>, panes: Option<&HashSet<String>>) -> Vec<Proc> {
    pane_processes(socket)
        .into_iter()
        .filter(|p| !live.contains(&p.pane) && panes.is_none_or(|s| s.contains(&p.pane)))
        .collect()
}

pub fn print(procs: &[Proc]) {
    for p in procs {
        let args: String = p.args.chars().take(200).collect();
        println!("  pid {}  pane {}  cwd {}\n    {}", p.pid, p.pane, p.cwd, args);
    }
}
