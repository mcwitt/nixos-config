# bud

`bud` launches agent sessions in detached tmux sessions, as a tree, and
supervises them. `bud --help` lists the commands; the skill in
`modules/home-manager/harnesses/skills/bud` tells agents how to use them.

## `bud web`: the sessions on a phone or in a browser

```bash
bud web           # serves http://127.0.0.1:8788, until Ctrl-C
bud web --link    # prints the sign-in link again
```

In a terminal, `bud web` prints a sign-in link. Open it in a browser on the
same computer. Nothing starts `bud web` by itself, and it listens on
127.0.0.1 only, or on a Unix socket.

- **Sessions**: every tmux session in which an agent runs, whether or not bud
  launched it, as a tree with state, harness and time since the last activity.
  Sessions that wait for an answer are at the top. Plain tmux sessions are not shown.
- **Live**: the agent's screen, once a second. The page only reads it: it
  attaches no client, and changes no window's size or selection. *Wrap* breaks
  long lines or keeps the desktop's width.
- **History**: older text, loaded as you scroll up. *Latest* returns to the end.
- **Message**: pasted into the agent and submitted, as `bud send` does. Text
  that is not sent yet is kept for each session. Enter makes a new line;
  Ctrl-Enter or Cmd-Enter sends.

### Where history comes from

| Agent | Source |
|---|---|
| Claude Code | the transcript of the conversation that its process reports in `~/.claude/sessions/<pid>.json`; else the session ID that bud launched it with, with a note |
| Codex | the transcript that the process in the pane holds open; not with the shared daemon |
| Antigravity, and any agent off the alternate screen | tmux history |
| pi, OpenCode | none; the page says so |

Transcripts give only what you and the agent wrote: no reasoning, tool calls,
tool output or subagents. When the conversation is not known for certain, the
page says so and does not guess. After a rewind in Claude Code, the
abandoned messages still show.

### What sending does

A message goes to one instance: this pane, with this agent process. If the
session restarts, the message is refused, and an unsent draft is offered to the
new one. bud sends nothing when:

- the agent waits on a dialog, a permission prompt or a question. Answer those at the desktop, except the one below.
- the desktop composer has a draft, or bud cannot see the composer. So OpenCode is view-only.
- the agent exited, is suspended, or is behind an editor.
- the message starts with `!`, which agents run as a shell command, or has control characters.

While someone types in that pane, it waits for up to two minutes, and can be
canceled. The page shows what became of each message:

| Status | Meaning |
|---|---|
| Submitted | pasted, and Enter pressed |
| Pasted, but not submitted | something changed after the paste; the text is in the desktop composer |
| Refused or canceled | nothing was pasted; *Back to draft* returns the text |
| No answer from bud | the connection was lost; *Try again* cannot send it twice |

A slash command is sent like any message, and can change the agent's settings.

### Closing a session

*Close…* in a session that bud launched first says what it would interrupt: a
turn in progress, uncommitted changes, sessions it launched, someone at the
desktop. It then closes that one session, as `bud close` does: files stay, and
child sessions stay open. *Resume* on the same screen starts it again; later, use
`bud resume`. Sessions that bud did not launch can only be closed at the desktop.

### Trusting a folder

An agent that starts in a new folder asks whether you trust it. For Claude Code,
Codex, Antigravity and pi, the page shows that question and its choices in the
agent's own words, and you can answer there. Trust lets files in the folder run
code, and most agents remember the answer.

The page sends the number of the choice. bud moves the selection to it, and
presses Enter only while that choice is selected on the screen and the question
is the one that the page showed. It cannot answer any other prompt.

### Notifications

*Notify…* turns them on for one browser. It is then told when a session has
waited for you for half a minute, once for each wait, and, if you choose, when a
turn finishes. A tap opens the session. The notification names the session and
the server, and nothing else.

A session can also send you a message:

```bash
bud send @user "The deploy failed its check. Roll back?"
```

The notification shows the text, up to 500 characters, unless *Hide the text of
messages* is on. Success means that a push service took it, not that you saw it.
Your answer is an ordinary message to the session.

- They need HTTPS or 127.0.0.1. On iOS, first add the page to the home screen, and turn them on in the app.
- They come from the state that each harness reports to tmux as `@agent_state`, as in the status line, and from the folder question. pi reports no other wait. Without the harness hooks there is nothing else to tell.
- They go through the push service of the browser's vendor (Google, Mozilla, Apple or Microsoft). It sees when one is sent, to which browser, and the address of `--origin`; the text is encrypted for the browser. bud sends nothing while no browser has them on.
- While `bud web` is stopped only messages arrive. A phone that is off gets them for up to four hours.
- Signing out turns them off for that browser, and `--new-token` for all.

### Security

Whoever has the token can read these screens and transcripts and give the
agents instructions, which amounts to running commands as you. Keep the link private.

- `bud web --new-token` signs out every browser. Restart a running server for it to take effect.
- The token is in `~/.local/state/bud/web/token`, readable only by you. When standard output is not a terminal, `bud web` does not print it.
- Requests need the token in a header, a known `Host`, and the page's own origin. There is no endpoint for keys, commands or files, and none for approvals other than trust in a folder.
- The browsers that want notifications are in `push.json` next to the token, and bud sends only to the known push services.
- Requests are not logged. The browser caches only the page's own files. Drafts and messages in delivery are in its local storage until they are sent or you sign out.
- Common token formats are replaced with `[redacted]`. This does not find every secret.

### From a phone

The server stays on this computer, so a phone needs an HTTPS proxy on the same
computer that only you can reach. Name its address, and use the link that is
printed for it:

```bash
bud web --origin https://host.example
```

Print that link again with `bud web --link --origin https://host.example`.

Where other people or programs have accounts on the computer, use a socket and
not a port: while `bud web` is stopped, any account can take its port and
receive the token. The directory must let only you create files, and only the
proxy enter:

```bash
bud web --socket /run/bud-web/bud.sock --origin https://host.example
```

Each account has its own `bud web` and token. `--label NAME` and `--color` name
the page and color its icon, so that two of them are easy to tell apart.

Setting up such a proxy gives that network access to this service: decide on it
separately. HTTPS also lets the browser install the page as an app (*Add to
Home Screen*). On iOS the app does not share the sign-in of Safari: paste the
link once more in the app.

Sending needs Linux and tmux 3.8, the version in the Nix package.

### Development

`examples/fake-agent.rs` stands in for each harness: it draws its composer and
writes its transcript. `cargo test` runs `bud web` against it on tmux servers
of its own.
