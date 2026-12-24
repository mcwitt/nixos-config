//! Closing a session from the web page, and starting it again.
//!
//! The page first shows what closing would interrupt. The request to close
//! carries what it showed, so that nobody confirms something else.

use crate::agents::{self, Agent};
use crate::record;
use crate::tree::World;
use crate::{git, procs, tmux, valid_name};
use serde::Serialize;
use std::collections::HashSet;
use std::time::{Duration, Instant};

#[derive(Serialize, PartialEq, Debug)]
pub struct Facts {
    pub working: bool,
    /// Lines of `git status` in its directory.
    pub changes: usize,
    /// Sessions that then report to its parent, or to nobody.
    pub children: Vec<String>,
    /// Someone has it open at the desktop.
    pub attached: bool,
}

impl Facts {
    /// What the user agrees to. A count of changes can move at any time.
    pub fn rev(&self) -> String {
        format!("{}.{}.{}", self.working, self.changes > 0, self.children.join(","))
    }
}

/// Why the page cannot close this session.
pub fn refusal(a: &Agent) -> Option<&'static str> {
    // It could not be resumed, and it can be the user's own shell.
    let launched = a.rec.as_ref().is_some_and(|r| !r.adopted);
    (!launched).then_some("bud did not launch this session, so it could not start it again. Close it at the desktop.")
}

fn look(instance: &str) -> Result<(Agent, Facts), String> {
    let a = agents::find(instance).ok_or("This session ended or restarted.")?;
    if let Some(why) = refusal(&a) {
        return Err(why.into());
    }
    let facts = Facts {
        working: matches!(a.state.as_str(), "working" | "background"),
        changes: git::status(&a.rec.as_ref().unwrap().dir).map_or(0, |s| s.lines().count()),
        children: World::read().children(&a.name),
        attached: a.attached,
    };
    Ok((a, facts))
}

pub fn facts(instance: &str) -> Result<Facts, String> {
    Ok(look(instance)?.1)
}

/// Close the session and return how many of its processes still run. `rev` is
/// of the facts that the user saw.
pub fn close(instance: &str, rev: &str) -> Result<usize, String> {
    // No message is halfway into it.
    let _lock = record::send_lock().map_err(|e| format!("{e:#}"))?;
    let (a, facts) = look(instance)?;
    if facts.rev() != rev {
        return Err("Something changed since you looked. Nothing was closed.".into());
    }
    let tree = a.process.as_ref().map(|p| p.tree.clone()).unwrap_or_default();
    let panes: HashSet<String> = World::read().snap.session_panes(&a.name).iter().map(|p| p.id.clone()).collect();
    let socket = tmux::run(&["display-message", "-p", "#{socket_path}"]).unwrap_or_default();
    if !a.kill_session().map_err(|e| format!("{e:#}"))? {
        return Err("This session ended or restarted. Nothing was closed.".into());
    }
    // As in `bud close`: a resume must not run beside the old process.
    let deadline = Instant::now() + Duration::from_secs(8);
    while tree.iter().any(|p| procs::alive(*p)) && Instant::now() < deadline {
        std::thread::sleep(Duration::from_millis(100));
    }
    let _ = record::update(&a.name, |r| {
        r.closed_at.get_or_insert(record::now());
        true
    });
    Ok(procs::strays(socket.trim(), &HashSet::new(), Some(&panes)).len())
}

/// Start a closed session again, and return a warning if there is one.
pub fn resume(name: &str) -> Result<Option<String>, String> {
    // The name becomes a path and a part of a command.
    let rec = valid_name(name).then(|| record::load(name)).flatten();
    if !rec.is_some_and(|r| r.closed_at.is_some() && !r.adopted) {
        return Err("bud has no closed session of this name.".into());
    }
    let exe = std::env::current_exe().map_err(|e| e.to_string())?;
    let state = std::fs::canonicalize(record::state_dir()).map_err(|e| e.to_string())?;
    // Through the tmux server, so that the agent gets the environment of the
    // user's sessions and not that of a service.
    let command = format!("BUD_STATE_DIR='{}' '{}' resume --wait 5 -- {name} 2>&1", state.display(), exe.display());
    let out = tmux::run(&["run-shell", &command]);
    if World::read().is_live(name) {
        let out = out.unwrap_or_default();
        return Ok(out.lines().find_map(|l| l.strip_prefix("warning: ")).map(String::from));
    }
    Err("The session did not start. Run `bud resume` for it at the desktop to see why.".into())
}
