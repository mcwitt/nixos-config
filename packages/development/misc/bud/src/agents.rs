//! The agent sessions that `bud web` shows, and the exact running instance
//! behind each: a pane of one tmux server and the agent process in it.

use crate::adapter::{self, Adapter};
use crate::procs::{self, Stat};
use crate::record::Record;
use crate::tmux::{self, SEP};
use crate::tree::World;
use std::collections::{HashMap, HashSet, VecDeque};

/// What tmux knows about a pane beyond `tmux::Pane`.
#[derive(Default, Clone)]
pub struct PaneInfo {
    server: String,
    session_id: String,
    pub in_mode: bool,
    pub alternate: bool,
    pub cols: u32,
    pub title: String,
}

pub struct Agent {
    pub name: String,
    pub depth: usize,
    /// Names this instance. It changes when the pane, the tmux server or the
    /// agent process is another one, even under the same session name.
    pub instance: String,
    pub pane: String,
    pub pane_pid: u32,
    pub dead: bool,
    pub state: String,
    pub adapter: Option<&'static Adapter>,
    /// The agent process, if one runs in the pane.
    pub process: Option<Process>,
    pub info: PaneInfo,
    pub rec: Option<Record>,
    pub attached: bool,
    pub activity: u64,
    pub dir: String,
}

#[derive(Clone)]
pub struct Process {
    pub pid: u32,
    pub start: u64,
    /// It has the terminal: it is not suspended behind a shell or an editor.
    pub foreground: bool,
    /// It and the processes below it.
    pub tree: Vec<u32>,
}

fn pane_infos() -> HashMap<String, PaneInfo> {
    // The title is last: it is the only field that can contain SEP.
    let fmt = [
        "#{pane_id}", "#{pid}.#{start_time}", "#{session_id}", "#{pane_in_mode}", "#{alternate_on}", "#{pane_width}",
        // Not the host name, which tmux sets when the program sets no title.
        "#{?#{||:#{==:#{pane_title},#{host}},#{==:#{pane_title},#{host_short}}},,#{pane_title}}",
    ]
    .join(SEP); // fmt: skip
    let out = tmux::run(&["list-panes", "-a", "-F", &fmt]).unwrap_or_default();
    let mut infos = HashMap::new();
    for line in out.lines() {
        let f: Vec<&str> = line.splitn(7, SEP).collect();
        if f.len() != 7 {
            continue;
        }
        let info = PaneInfo {
            server: f[1].into(),
            session_id: f[2].into(),
            in_mode: f[3] != "0",
            alternate: f[4] == "1",
            cols: f[5].parse().unwrap_or(80),
            title: f[6].into(),
        };
        infos.insert(f[0].to_string(), info);
    }
    infos
}

/// The agent process nearest to the pane's own process.
fn find_process(
    pane_pid: u32,
    want: Option<&'static Adapter>,
    table: &HashMap<u32, Stat>,
    children: &HashMap<u32, Vec<u32>>,
) -> Option<(&'static Adapter, Process)> {
    let mut queue = VecDeque::from([pane_pid]);
    while let Some(pid) = queue.pop_front() {
        let Some(stat) = table.get(&pid) else { continue };
        let argv = procs::cmdline(pid);
        let found = adapter::ADAPTERS
            .iter()
            .find(|a| want.is_none_or(|w| w.name == a.name) && a.runs_as(&stat.comm, &argv));
        if let Some(ad) = found {
            let mut tree = vec![pid];
            let mut i = 0;
            while i < tree.len() {
                tree.extend(children.get(&tree[i]).into_iter().flatten());
                i += 1;
            }
            let process = Process { pid, start: stat.start, foreground: stat.pgrp == stat.tpgid, tree };
            return Some((ad, process));
        }
        queue.extend(children.get(&pid).into_iter().flatten());
    }
    None
}

/// Every session with an agent, in tree order: those bud has a record of,
/// and those in which an agent runs. Other tmux sessions are left out, so
/// the web page can neither show nor reach them.
pub fn scan() -> Vec<Agent> {
    let mut world = World::read();
    let infos = pane_infos();
    let table = procs::table();
    let mut children: HashMap<u32, Vec<u32>> = HashMap::new();
    for (pid, stat) in &table {
        children.entry(stat.ppid).or_default().push(*pid);
    }

    let mut found = HashMap::new();
    for name in world.snap.sessions.keys() {
        // Without a record, the first pane in which an agent runs.
        let rec = world.recs.get(name);
        // A session that bud adopted has the harness of its first child on record.
        let want = rec.filter(|r| !r.adopted).and_then(|r| adapter::get(r.harness.as_deref()?).ok());
        let panes = match rec {
            Some(_) => world.agent_pane(name).into_iter().collect(),
            None => world.snap.session_panes(name),
        };
        let agent = panes.iter().find_map(|p| Some((*p, find_process(p.pid, want, &table, &children)?)));
        match (agent, rec, panes.first()) {
            (Some((pane, (ad, process))), ..) => {
                found.insert(name.clone(), (pane.id.clone(), Some(ad), Some(process)));
            }
            (None, Some(_), Some(pane)) => {
                found.insert(name.clone(), (pane.id.clone(), want, None));
            }
            _ => {}
        }
    }

    let nodes: HashSet<String> = found.keys().cloned().collect();
    let mut out = Vec::new();
    for (name, depth) in world.layout(&nodes, None) {
        let (pane_id, adapter, process) = found.remove(&name).unwrap();
        let (Some(pane), Some(info)) = (world.snap.pane(&name, &pane_id), infos.get(&pane_id)) else { continue };
        let session = &world.snap.sessions[&name];
        let (pid, start) = process.as_ref().map_or((0, 0), |p| (p.pid, p.start));
        let state = match (pane.dead, pane.state.as_str()) {
            (true, _) => format!("exited({})", pane.dead_status),
            _ if process.is_none() => "no agent".into(),
            (_, "") => "-".into(),
            (_, s) => s.into(),
        };
        out.push(Agent {
            instance: format!(
                "{}.{}.{}.{}.{pid}.{start}",
                info.server,
                info.session_id.trim_start_matches('$'),
                pane_id.trim_start_matches('%'),
                pane.pid
            ),
            depth,
            pane_pid: pane.pid,
            dead: pane.dead,
            state,
            adapter,
            process,
            info: info.clone(),
            attached: session.attached,
            activity: session.activity,
            dir: session.path.clone(),
            pane: pane_id,
            rec: None,
            name,
        });
    }
    for a in &mut out {
        a.rec = world.recs.remove(&a.name);
    }
    out
}

pub fn find(instance: &str) -> Option<Agent> {
    scan().into_iter().find(|a| a.instance == instance)
}

fn all(checks: Vec<String>) -> String {
    checks.into_iter().reduce(|a, b| format!("#{{&&:{a},{b}}}")).unwrap_or_default()
}

impl Agent {
    /// Why this agent cannot take a message now, from what `scan` read.
    pub fn refusal(&self) -> Option<&'static str> {
        if self.dead || self.process.is_none() {
            return Some("No agent runs in this session.");
        }
        if !self.process.as_ref().unwrap().foreground {
            return Some("The agent is suspended or behind another program on the desktop.");
        }
        if self.adapter.and_then(|a| a.composer()).is_none() {
            return Some("View only: bud cannot tell whether this agent's desktop composer is empty.");
        }
        if self.state == "input" {
            return Some("The agent waits on a prompt or question. Answer it at the desktop.");
        }
        None
    }

    /// The text typed in the agent's composer, or None if none is visible.
    pub fn composer(&self) -> Option<String> {
        tmux::composer(&tmux::screen(&self.pane, 0), self.adapter?.composer()?)
    }

    /// tmux conditions that hold while this pane is the same instance.
    fn same(&self) -> Vec<String> {
        let mut server = self.info.server.split('.');
        vec![
            format!("#{{==:#{{pid}},{}}}", server.next().unwrap_or("")),
            format!("#{{==:#{{start_time}},{}}}", server.next().unwrap_or("")),
            format!("#{{==:#{{session_id}},{}}}", self.info.session_id),
            // tmux gives a dead pane no useful PID.
            if self.dead { "#{==:#{pane_dead},1}".into() } else { format!("#{{==:#{{pane_pid}},{}}}", self.pane_pid) },
        ]
    }

    /// End its tmux session; false if the pane is not the same instance.
    pub fn kill_session(&self) -> anyhow::Result<bool> {
        let then = format!("display-message -p yes ; kill-session -t '{}'", self.info.session_id);
        let out = tmux::run(&["if-shell", "-F", "-t", &self.pane, &all(self.same()), &then, "display-message -p no"])?;
        Ok(out.trim() == "yes")
    }

    /// A tmux format that is true while this pane is the same instance, takes
    /// keys, and meets `more`. tmux evaluates it together with the command it
    /// guards, so nothing can come between.
    fn guard(&self, more: &[String]) -> String {
        let takes_keys = ["#{==:#{pane_dead},0}", "#{==:#{pane_in_mode},0}", "#{==:#{pane_input_off},0}"];
        let mut checks = self.same();
        checks.extend(takes_keys.map(String::from));
        checks.extend_from_slice(more);
        all(checks)
    }

    /// Run a tmux command on the pane if it can take typed text; false if not.
    pub fn guarded(&self, command: &str) -> anyhow::Result<bool> {
        // Without bracketed paste a newline in the text would submit early.
        self.guarded_by(&["#{==:#{bracket_paste_flag},1}".into(), "#{!=:#{@agent_state},input}".into()], command)
    }

    /// Run a tmux command on the pane if its guard with `more` holds; false if not.
    pub fn guarded_by(&self, more: &[String], command: &str) -> anyhow::Result<bool> {
        let then = format!("{command} ; display-message -p yes");
        let out = tmux::run(&["if-shell", "-F", "-t", &self.pane, &self.guard(more), &then, "display-message -p no"])?;
        Ok(out.trim() == "yes")
    }
}
