//! Watches the sessions while a browser wants notifications, and decides when
//! one is due: once for each wait, and only if it lasts.

use crate::agents;
use crate::push::{self, Note, Push};
use crate::redact::redact;
use crate::web;
use std::collections::HashMap;
use std::sync::Arc;
use std::time::{Duration, Instant};

#[derive(Clone, Copy, PartialEq, Debug)]
enum Kind {
    Waits,
    Works,
    Done,
    Other,
}

struct Seen {
    kind: Kind,
    since: Instant,
    /// A notification is due once this has lasted.
    due: bool,
}

struct Watch {
    delay: Duration,
    /// None until the first look, which only learns what is already so.
    seen: Option<HashMap<String, Seen>>,
}

impl Watch {
    /// The instances to tell about now, of all those that exist.
    fn step(&mut self, now: Instant, all: &[(String, Kind)]) -> Vec<(String, Kind)> {
        let mut before = self.seen.take();
        let first = before.is_none();
        let mut seen = HashMap::new();
        let mut tell = vec![];
        for (instance, kind) in all {
            let old = before.as_mut().and_then(|b| b.remove(instance));
            let mut s = match old {
                Some(s) if s.kind == *kind => s,
                old => {
                    let due = match kind {
                        Kind::Waits => !first,
                        // Not when an agent has only started.
                        Kind::Done => old.is_some_and(|s| s.kind == Kind::Works),
                        _ => false,
                    };
                    Seen { kind: *kind, since: now, due }
                }
            };
            if s.due && now.duration_since(s.since) >= self.delay {
                s.due = false;
                tell.push((instance.clone(), *kind));
            }
            seen.insert(instance.clone(), s);
        }
        self.seen = Some(seen);
        tell
    }
}

/// Runs until the server ends. `app` is the server's name for itself.
pub fn run(push: Arc<Push>, app: String) {
    let delay = Duration::from_secs_f64(crate::env_secs("BUD_NOTIFY_SECS", 30.0));
    let pause = (delay / 5).clamp(Duration::from_millis(100), Duration::from_secs(3));
    let mut watch = Watch { delay, seen: None };
    loop {
        std::thread::sleep(pause);
        if push.idle() {
            watch.seen = None;
            continue;
        }
        let agents = agents::scan();
        // tmux may not have answered; do not take every session for a new one after that.
        if agents.is_empty() {
            continue;
        }
        let kind = |a: &agents::Agent| match a.state.as_str() {
            "input" => Kind::Waits,
            _ if web::question(a).is_some() => Kind::Waits,
            "working" | "background" => Kind::Works,
            "done" => Kind::Done,
            _ => Kind::Other,
        };
        let all: Vec<_> = agents.iter().map(|a| (a.instance.clone(), kind(a))).collect();
        for (instance, kind) in watch.step(Instant::now(), &all) {
            let Some(a) = agents.iter().find(|a| a.instance == instance) else { continue };
            let (says, kind) = if kind == Kind::Waits { ("needs you", push::Kind::Waits) } else { ("finished", push::Kind::Done) };
            push.announce(Note { title: format!("{} {says}", redact(&a.name)), body: app.clone(), instance, kind });
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use Kind::*;

    /// What it tells about one session that has these states, a second apart.
    fn told(kinds: &[Option<Kind>]) -> Vec<(usize, Kind)> {
        let mut watch = Watch { delay: Duration::from_secs(2), seen: None };
        let start = Instant::now();
        let mut out = vec![];
        for (i, kind) in kinds.iter().enumerate() {
            let mut all = vec![("other".to_string(), Other)];
            all.extend(kind.map(|k| ("a".to_string(), k)));
            out.extend(watch.step(start + Duration::from_secs(i as u64), &all).into_iter().map(|(_, k)| (i, k)));
        }
        out
    }

    #[test]
    fn tells_once_for_each_lasting_wait() {
        let (w, i, d, o) = (Some(Works), Some(Waits), Some(Done), Some(Other));
        assert_eq!(told(&[w, i, i, i, i, i]), [(3, Waits)]);
        assert_eq!(told(&[w, i, i, w, i, w]), []); // answered at once
        assert_eq!(told(&[w, i, i, i, w, i, i, i]), [(3, Waits), (7, Waits)]);
        assert_eq!(told(&[i, i, i, i]), []); // it waited before anyone asked for notifications
        assert_eq!(told(&[None, i, i, i]), [(3, Waits)]); // a new session that asks about its folder
        assert_eq!(told(&[w, d, d, d, d]), [(3, Done)]);
        assert_eq!(told(&[None, o, d, d, d]), []); // it only started
        assert_eq!(told(&[w, d, w, d, w]), []);
    }
}
