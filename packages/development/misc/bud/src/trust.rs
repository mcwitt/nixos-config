//! The question whether to trust a folder, which an agent asks when it starts
//! in a new one. It is the only dialog that the web page can answer.
//!
//! The page names a choice of the question it showed, never a key. bud moves
//! the selection to it, reads the screen after each step, and presses Enter
//! only while tmux itself finds that choice selected on the screen.

use crate::agents::{self, Agent};
use crate::record;
use crate::tmux;
use serde::Serialize;
use std::hash::{DefaultHasher, Hash, Hasher};
use std::time::{Duration, Instant};

/// How a harness draws the question.
struct Layout {
    harness: &'static str,
    first_line: &'static str,
    /// Before the selected choice.
    sign: char,
    /// How the line of key hints below the choices starts.
    hints: &'static str,
}

/// Seen in Claude Code 2.1.354, Codex 0.179.0, Antigravity 1.6.1 and pi 1.10.0.
const LAYOUTS: &[Layout] = &[
    Layout { harness: "claude", first_line: "Trust this folder?", sign: '❯', hints: "enter to confirm" },
    Layout { harness: "codex", first_line: "Folder access", sign: '›', hints: "enter continue" },
    Layout { harness: "agy", first_line: "Accessing workspace:", sign: '>', hints: "↑/↓ Navigate" },
    Layout { harness: "pi", first_line: "Trust project folder?", sign: '→', hints: "↑↓ navigate" },
];

#[derive(Serialize, Debug, PartialEq)]
pub struct Question {
    /// Names this question of this instance, whatever is selected.
    pub id: String,
    /// The harness's own words, with the folder.
    pub text: String,
    pub choices: Vec<String>,
    #[serde(skip)]
    selected: usize,
    /// The line of the selected choice, as a regular expression for tmux.
    #[serde(skip)]
    selected_line: String,
}

/// The question on an agent's screen, if that is what it shows.
pub fn question(a: &Agent) -> Option<Question> {
    if a.dead || a.info.in_mode || !a.process.as_ref()?.foreground {
        return None;
    }
    let screen: Vec<String> = tmux::screen(&a.pane, 0).iter().map(|l| tmux::plain(l)).collect();
    parse(a.adapter?.name, &a.instance, &screen)
}

fn parse(harness: &str, instance: &str, screen: &[String]) -> Option<Question> {
    let layout = LAYOUTS.iter().find(|l| l.harness == harness)?;
    let blank = |i: &usize| screen[*i].trim().is_empty();
    // At the end of the screen: an agent can also write such text in an answer.
    let hints = screen.iter().rposition(|l| l.trim().starts_with(layout.hints))?;
    if screen[hints + 1..].iter().filter(|l| !l.trim().is_empty()).count() > 2 {
        return None;
    }
    let last = (0..hints).rev().find(|i| !blank(i))?;
    let above = (0..last).rev().find(blank)?;
    let start = screen[..above].iter().rposition(|l| l.trim() == layout.first_line)?;

    let block = &screen[above + 1..=last];
    let marked: Vec<usize> = (0..block.len()).filter(|i| block[*i].trim_start().starts_with(layout.sign)).collect();
    let [marked] = marked[..] else { return None };
    let indent = |l: &str| l.chars().take_while(|c| c.is_whitespace()).count();
    let column = indent(&block[marked]) + 2;
    let (mut choices, mut selected, mut wrapped) = (Vec::<String>::new(), None, false);
    for (i, line) in block.iter().enumerate() {
        let text = line.trim();
        if i == marked {
            let label = text.strip_prefix(layout.sign)?.strip_prefix(' ')?;
            selected = Some(choices.len());
            choices.push(label.to_string());
            wrapped = false;
        } else if indent(line) == column {
            choices.push(text.to_string());
            wrapped = false;
        } else {
            // The rest of a long choice.
            let choice = choices.last_mut()?;
            if !std::mem::replace(&mut wrapped, true) {
                choice.push(' ');
            }
            choice.push_str(text);
        }
    }
    if !(2..=9).contains(&choices.len()) {
        return None;
    }
    let text: Vec<&str> = screen[start..above].iter().map(|l| l.trim().trim_start_matches("│ ")).collect();
    let text = text.join("\n");
    let mut hasher = DefaultHasher::new();
    (instance, &text, &choices).hash(&mut hasher);
    // Other signs could mean something in a tmux format or an expression.
    let line: String = block[marked].trim().chars().skip(1).map(|c| if c.is_ascii_alphanumeric() || c == ' ' { c } else { '.' }).collect();
    Some(Question {
        id: format!("{:016x}", hasher.finish()),
        text,
        choices,
        selected: selected?,
        selected_line: format!("^ *{}{line} *$", layout.sign),
    })
}

const CHANGED: &str = "The question changed or is gone. Nothing was chosen.";

/// Choose an answer, or say why not. Asking again is safe: once answered, the
/// question is gone.
pub fn answer(instance: &str, id: &str, choice: usize) -> Result<(), String> {
    let _lock = record::send_lock().map_err(|e| format!("{e:#}"))?;
    let agent = agents::find(instance).ok_or("This session ended or restarted. Nothing was chosen.")?;
    let read = || question(&agent).filter(|q| q.id == id);
    let mut now = read().ok_or(CHANGED)?;
    if choice >= now.choices.len() {
        return Err("The question has no such choice.".into());
    }
    if crate::typing(&agent.name, &agent.pane) {
        return Err("Someone is typing at the desktop. Nothing was chosen.".into());
    }
    let press = |key: &str, q: &Question| {
        // tmux evaluates this together with the key, so nothing can come between.
        let shown = format!("#{{!=:#{{C/r:{}}},0}}", q.selected_line);
        agent.guarded_by(&[shown], &format!("send-keys -t '{}' {key}", agent.pane)).map_err(|e| format!("{e:#}"))
    };
    while now.selected != choice {
        let (key, next) = if choice > now.selected { ("Down", now.selected + 1) } else { ("Up", now.selected - 1) };
        if !press(key, &now)? {
            return Err(CHANGED.into());
        }
        let deadline = Instant::now() + Duration::from_secs(2);
        now = loop {
            std::thread::sleep(Duration::from_millis(50));
            let q = read().ok_or(CHANGED)?;
            if q.selected == next {
                break q;
            }
            if q.selected != now.selected || Instant::now() >= deadline {
                return Err("The selection did not move as expected. Nothing was chosen; answer it at the desktop.".into());
            }
        };
    }
    if !press("Enter", &now)? {
        return Err(CHANGED.into());
    }
    let deadline = Instant::now() + Duration::from_secs(5);
    while read().is_some() {
        if Instant::now() >= deadline {
            return Err("Enter was pressed, but the question still shows. Look at the session.".into());
        }
        std::thread::sleep(Duration::from_millis(50));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn read(harness: &str, screen: &str) -> Option<Question> {
        parse(harness, "i", &screen.lines().map(String::from).collect::<Vec<_>>())
    }

    const CLAUDE: &str = "
────────────────────────────────────────────
 Trust this folder?

 │ /home/user/projects/a-long-name-that-wrap
 │ s/work

 Files here can run code without asking.
 Learn more

 ❯ No, exit
   Yes, I trust this folder

 enter to confirm · esc to cancel

";

    #[test]
    fn reads_each_harness() {
        let q = read("claude", CLAUDE).unwrap();
        assert_eq!(q.choices, ["No, exit", "Yes, I trust this folder"]);
        assert_eq!((q.selected, q.selected_line.as_str()), (0, "^ *❯ No. exit *$"));
        assert!(q.text.starts_with("Trust this folder?\n\n/home/user/projects/a-long-name-that-wrap\ns/work\n"), "{}", q.text);

        let q = read(
            "codex",
            "
  Folder access
  /home/user/work

  Trust this folder? Codex can read, edit,
  and run files here.

  1. Trust and continue
› 2. Back to Agent Command Center

  enter continue · esc back · ^c quit",
        );
        let q = q.unwrap();
        assert_eq!((q.choices.len(), q.selected, q.selected_line.as_str()), (2, 1, "^ *› 2. Back to Agent Command Center *$"));

        let q = read(
            "agy",
            "Accessing workspace:

/home/user/work

Do you trust the contents of this project?

> Yes, I trust this folder
  No, exit

  ↑/↓ Navigate · enter Confirm
                   auto · Gemini Neon · high",
        );
        let q = q.unwrap();
        assert_eq!((&*q.choices[0], q.selected), ("Yes, I trust this folder", 0));
        assert!(q.text.contains("/home/user/work"));

        let q = read(
            "pi",
            "────────────────────────────────────────────

 Trust project folder?
 /home/user/work

 This allows pi to load .pi settings.

   Trust
 → Trust parent folder
 (/home/user/a-long-name-that-wraps-over-th
 e/line)
   Trust (this session only)
   Do not trust

 ↑↓ navigate  enter select  escape/ctrl+c
 cancel

────────────────────────────────────────────",
        );
        let q = q.unwrap();
        assert_eq!(q.choices[1], "Trust parent folder (/home/user/a-long-name-that-wraps-over-the/line)");
        assert_eq!((q.choices.len(), q.selected), (4, 1));
    }

    #[test]
    fn the_id_is_of_the_question_and_not_of_the_selection() {
        let moved = CLAUDE.replace("❯ No,", "  No,").replace("  Yes,", "❯ Yes,");
        let (a, b) = (read("claude", CLAUDE).unwrap(), read("claude", &moved).unwrap());
        assert_eq!((&a.id, a.selected, b.selected), (&b.id, 0, 1));
        assert_ne!(a.id, read("claude", &CLAUDE.replace("s/work", "s/other")).unwrap().id);
    }

    #[test]
    fn other_screens_are_not_the_question() {
        let composer = format!("{CLAUDE}\n────────────\n❯ \n────────────\n  model · main");
        let permission = CLAUDE.replace("Trust this folder?", "Do you want to run this command?");
        for screen in [composer.as_str(), &permission, &CLAUDE.replace("❯", " "), &CLAUDE.replace("enter to", "press to"), ""] {
            assert_eq!(read("claude", screen), None, "{screen}");
        }
        assert_eq!(read("codex", CLAUDE), None);
        assert_eq!(read("opencode", CLAUDE), None);
    }
}
