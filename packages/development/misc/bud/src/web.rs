//! `bud web`: a page for a phone or a browser that shows the agent sessions
//! and sends them messages.
//!
//! It listens on the loopback address only, or on a Unix socket. Every request for data needs the
//! token, in a header that no other site can make a browser send. The files of
//! the page itself hold nothing private. There is no endpoint for keys,
//! commands, files or approvals, and nothing about requests is logged. It sends
//! nothing out by itself, except notifications to browsers that asked for them.

use crate::agents::{self, Agent};
use crate::closing;
use crate::deliver::{Deliveries, Reject};
use crate::history::{self, Page};
use crate::http::{self, Request, Response, Stream};
use crate::notify;
use crate::push::Push;
use crate::record::{self, now};
use crate::redact::redact;
use crate::tmux;
use crate::trust::{self, Question};
use anyhow::{bail, Context, Result};
use serde_json::{json, Value};
use std::hash::{DefaultHasher, Hash, Hasher};
use std::io::{IsTerminal, Read, Write};
use std::net::{Ipv4Addr, TcpListener};
use std::os::unix::fs::{DirBuilderExt, FileTypeExt, OpenOptionsExt, PermissionsExt};
use std::os::unix::net::UnixListener;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Arc;
use std::time::Duration;

const MAX_CONNECTIONS: usize = 64;

#[derive(clap::Args)]
pub struct WebArgs {
    /// The port on 127.0.0.1; 0 picks a free one
    #[arg(long, default_value_t = 8788)]
    port: u16,
    /// Listen on this Unix socket and on no port, for a proxy. Its group can connect if it can enter the directory
    #[arg(long, value_name = "PATH", conflicts_with = "port", requires = "origin")]
    socket: Option<PathBuf>,
    /// Also accept requests for this origin, as from an HTTPS proxy on this machine, such as https://host.example
    #[arg(long, value_name = "URL")]
    origin: Vec<String>,
    /// A name for this server, such as an account, to tell its page from another's
    #[arg(long, value_name = "NAME", value_parser = parse_label)]
    label: Option<String>,
    /// The color of the page and its icon
    #[arg(long, value_enum, default_value_t = Color::Green)]
    color: Color,
    /// Make a new token first, which signs out every browser
    #[arg(long)]
    new_token: bool,
    /// Print the sign-in link for a running or later `bud web`, and exit
    #[arg(long)]
    link: bool,
}

#[derive(clap::ValueEnum, Clone, Copy)]
enum Color {
    Green,
    Blue,
    Amber,
    Violet,
}

/// It goes into the page as it is, so it has no character that HTML or JSON treats specially.
fn parse_label(s: &str) -> Result<String, String> {
    let ok = (1..=24).contains(&s.len()) && s.chars().all(|c| c.is_ascii_alphanumeric() || matches!(c, '-' | '_' | '.' | ' '));
    ok.then(|| s.to_string()).ok_or("use 1 to 24 letters, digits, spaces, '-', '_' and '.'".into())
}

struct App {
    assets: Vec<Asset>,
    token: String,
    /// Allowed `Host` values, and the origins that go with them.
    hosts: Vec<String>,
    origins: Vec<String>,
    deliveries: Arc<Deliveries>,
    push: Arc<Push>,
    /// The server's name for itself.
    name: String,
}

/// Path, content type and body.
type Asset = (&'static str, &'static str, Vec<u8>);

fn app_name(label: &str) -> String {
    format!("bud {label}").trim_end().into()
}

fn assets(label: &str, color: Color) -> Vec<Asset> {
    macro_rules! icons {
        ($name:literal) => {
            ($name, include_bytes!(concat!("../web/icons/", $name, ".svg")).to_vec(), include_bytes!(concat!("../web/icons/", $name, "-192.png")).to_vec(), include_bytes!(concat!("../web/icons/", $name, "-512.png")).to_vec())
        };
    }
    let (color, svg, small, large) = match color {
        Color::Green => icons!("green"),
        Color::Blue => icons!("blue"),
        Color::Amber => icons!("amber"),
        Color::Violet => icons!("violet"),
    };
    let app = app_name(label);
    let fill = |text: &str| text.replace("{{app}}", &app).replace("{{label}}", label).replace("{{color}}", color).into_bytes();
    vec![
        ("/", "text/html; charset=utf-8", fill(include_str!("../web/index.html"))),
        ("/app.js", "text/javascript; charset=utf-8", include_bytes!("../web/app.js").to_vec()),
        ("/sw.js", "text/javascript; charset=utf-8", include_bytes!("../web/sw.js").to_vec()),
        ("/style.css", "text/css; charset=utf-8", include_bytes!("../web/style.css").to_vec()),
        ("/manifest.webmanifest", "application/manifest+json", fill(include_str!("../web/manifest.webmanifest"))),
        ("/icon.svg", "image/svg+xml", svg),
        ("/icon-192.png", "image/png", small),
        ("/icon-512.png", "image/png", large),
    ]
}

pub fn dir() -> PathBuf {
    record::state_dir().join("web")
}

/// A new or emptied file that only this user can read.
pub fn private_file(path: &Path) -> Result<std::fs::File> {
    let file = std::fs::OpenOptions::new()
        .write(true)
        .create(true)
        .truncate(true)
        .mode(0o600)
        .open(path)
        .with_context(|| format!("writing {}", path.display()))?;
    file.set_permissions(std::fs::Permissions::from_mode(0o600))?;
    Ok(file)
}

pub fn token(renew: bool) -> Result<String> {
    let path = dir().join("token");
    std::fs::DirBuilder::new().recursive(true).mode(0o700).create(dir())?;
    std::fs::set_permissions(dir(), std::fs::Permissions::from_mode(0o700))?;
    if !renew {
        match std::fs::read_to_string(&path) {
            Ok(t) if t.trim().len() == 64 => return Ok(t.trim().into()),
            Ok(_) => bail!("{} is not a token; `bud web --new-token` replaces it", path.display()),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
            Err(e) => bail!("reading {}: {e}", path.display()),
        }
    }
    let mut bytes = [0u8; 32];
    std::fs::File::open("/dev/urandom")?.read_exact(&mut bytes)?;
    let token: String = bytes.iter().map(|b| format!("{b:02x}")).collect();
    let tmp = path.with_extension("tmp");
    private_file(&tmp)?.write_all(token.as_bytes())?;
    std::fs::rename(&tmp, &path)?;
    Ok(token)
}

/// `https://host[:port]` of an origin argument, as a browser writes it.
fn parse_origin(origin: &str) -> Result<(String, String)> {
    let origin = origin.trim_end_matches('/').to_ascii_lowercase();
    let host = origin.strip_prefix("https://").unwrap_or("");
    if host.is_empty() || !host.chars().all(|c| c.is_ascii_alphanumeric() || matches!(c, '.' | '-' | ':')) {
        bail!("--origin takes https://host or https://host:port, not {origin:?}");
    }
    Ok((host.to_string(), origin))
}

pub fn web(args: WebArgs) -> Result<i32> {
    let extra = args.origin.iter().map(|o| parse_origin(o)).collect::<Result<Vec<_>>>()?;
    let link = |base: &str, token: &str| println!("sign in: {base}/#token={token}");
    if args.link {
        let token = token(args.new_token)?;
        if extra.is_empty() {
            link(&format!("http://127.0.0.1:{}", args.port), &token);
        }
        extra.iter().for_each(|(_, o)| link(o, &token));
        if args.new_token {
            println!("a `bud web` that is running keeps the old token until it restarts");
        }
        return Ok(0);
    }
    // One server for a state directory: two would not see each other's deliveries.
    std::fs::create_dir_all(record::state_dir())?;
    let lock = std::fs::File::create(record::state_dir().join("web.lock"))?;
    if lock.try_lock().is_err() {
        bail!("bud web already runs for {}", record::state_dir().display());
    }
    let token = token(args.new_token)?;
    let deliveries = Arc::new(Deliveries::load()?);
    let (mut hosts, mut origins) = (vec![], vec![]);
    let listener = match &args.socket {
        Some(path) => {
            println!("bud web: {}", path.display());
            Listener::Unix(bind_socket(path)?)
        }
        None => {
            let listener = TcpListener::bind((Ipv4Addr::LOCALHOST, args.port)).with_context(|| format!("listening on 127.0.0.1:{}", args.port))?;
            let port = listener.local_addr()?.port();
            println!("bud web: http://127.0.0.1:{port} (this machine only)");
            hosts.extend([format!("127.0.0.1:{port}"), format!("localhost:{port}")]);
            origins.extend(hosts.iter().map(|h| format!("http://{h}")));
            Listener::Tcp(listener)
        }
    };
    let local = origins.first().cloned();
    for (host, origin) in extra {
        hosts.push(host);
        origins.push(origin);
    }
    if std::io::stdout().is_terminal() {
        let named = origins.iter().filter(|o| !o.starts_with("http:"));
        local.iter().chain(named).for_each(|o| link(o, &token));
    } else {
        // Standard output can be a log, and the link is a credential.
        match &args.socket {
            Some(_) => println!("`bud web --link --origin {}` prints the sign-in link", origins[0]),
            None => println!("`bud web --link --port {}` prints the sign-in link", hosts[0].rsplit(':').next().unwrap_or("")),
        }
    }
    let push = Arc::new(Push::load(&token, &origins)?);
    let label = args.label.unwrap_or_default();
    let name = app_name(&label);
    let app = Arc::new(App { assets: assets(&label, args.color), token, hosts, origins, deliveries, push: push.clone(), name: name.clone() });
    std::thread::spawn(move || notify::run(push, name));
    let open = Arc::new(AtomicUsize::new(0));
    loop {
        let Ok(stream) = listener.accept() else {
            std::thread::sleep(Duration::from_millis(50));
            continue;
        };
        if open.fetch_add(1, Ordering::SeqCst) >= MAX_CONNECTIONS {
            open.fetch_sub(1, Ordering::SeqCst);
            continue;
        }
        let (app, slot) = (app.clone(), Slot(open.clone()));
        std::thread::spawn(move || {
            let _slot = slot;
            serve(&app, stream);
        });
    }
}

enum Listener {
    Tcp(TcpListener),
    Unix(UnixListener),
}

impl Listener {
    fn accept(&self) -> std::io::Result<Box<dyn Stream>> {
        Ok(match self {
            Listener::Tcp(l) => Box::new(l.accept()?.0),
            Listener::Unix(l) => Box::new(l.accept()?.0),
        })
    }
}

/// Replaces a socket that an earlier run left behind, and nothing else.
fn bind_socket(path: &Path) -> Result<UnixListener> {
    if std::fs::symlink_metadata(path).is_ok_and(|m| m.file_type().is_socket()) {
        std::fs::remove_file(path)?;
    }
    let listener = UnixListener::bind(path).with_context(|| format!("listening on {}", path.display()))?;
    std::fs::set_permissions(path, std::fs::Permissions::from_mode(0o660))?;
    Ok(listener)
}

/// Counts a connection until it is dropped, on a panic too.
struct Slot(Arc<AtomicUsize>);

impl Drop for Slot {
    fn drop(&mut self) {
        self.0.fetch_sub(1, Ordering::SeqCst);
    }
}

fn serve(app: &App, mut stream: Box<dyn Stream>) {
    let response = match http::read(&mut *stream) {
        Ok(request) => respond(app, &request),
        Err(Some(status)) => fail(status, "The request is not valid."),
        Err(None) => return,
    };
    http::write(&mut *stream, &response);
}

fn reply(status: u16, body: Value) -> Response {
    Response { status, kind: "application/json", body: body.to_string().into_bytes(), cache: false }
}

fn fail(status: u16, why: &str) -> Response {
    reply(status, json!({ "error": why }))
}

/// Compares in a time that does not depend on where they differ.
fn same(a: &str, b: &str) -> bool {
    a.len() == b.len() && a.bytes().zip(b.bytes()).fold(0, |d, (x, y)| d | (x ^ y)) == 0
}

fn respond(app: &App, r: &Request) -> Response {
    // A page on another site can point its own name at this address (DNS
    // rebinding); its requests then carry that name.
    if !r.header("host").is_some_and(|h| app.hosts.iter().any(|a| a.eq_ignore_ascii_case(h))) {
        return fail(421, "bud web does not serve this host name. See --origin.");
    }
    if !r.path.starts_with("/api/") {
        if r.method != "GET" {
            return fail(405, "Only GET is allowed here.");
        }
        return match app.assets.iter().find(|(path, ..)| *path == r.path) {
            Some((_, kind, body)) => Response { status: 200, kind, body: body.clone(), cache: true },
            None => fail(404, "There is no such page."),
        };
    }
    let own_origin = r.header("origin").map(|o| app.origins.iter().any(|a| a == o));
    let same_site = r.header("sec-fetch-site").is_none_or(|s| s == "same-origin");
    if own_origin == Some(false) || !same_site || r.method != "GET" && own_origin.is_none() {
        return fail(403, "The request comes from another site.");
    }
    if !r.header("authorization").and_then(|a| a.strip_prefix("Bearer ")).is_some_and(|t| same(t, &app.token)) {
        return fail(401, "Sign in with the link from `bud web --link`.");
    }
    match (r.method.as_str(), r.path.as_str()) {
        ("GET", "/api/sessions") => sessions(r),
        ("GET", "/api/live") => with_agent(r, live),
        ("GET", "/api/history") => with_agent(r, history),
        ("GET", "/api/delivery") => delivery(app, r.param("id").unwrap_or("")),
        ("POST", "/api/send") => send(app, r),
        ("POST", "/api/trust") => answer_trust(r),
        ("GET", "/api/closing") => match closing::facts(r.param("instance").unwrap_or("")) {
            Ok(f) => {
                let rev = f.rev();
                reply(200, json!({ "facts": f, "rev": rev }))
            }
            Err(why) => fail(409, &why),
        },
        ("POST", "/api/close") => close(r),
        ("POST", "/api/resume") => resume(r),
        ("GET", "/api/push") => reply(200, json!({ "key": app.push.public_key() })),
        ("POST", "/api/push" | "/api/push/off" | "/api/push/test") => push(app, r),
        ("POST", "/api/cancel") => match body(r).and_then(|b| app.deliveries.cancel(b["id"].as_str()?)) {
            Some(d) => reply(200, json!(d)),
            None => fail(404, "There is no such delivery."),
        },
        _ => fail(404, "There is no such request."),
    }
}

fn body(r: &Request) -> Option<Value> {
    let json = r.header("content-type").is_some_and(|c| c.split(';').next() == Some("application/json"));
    json.then(|| serde_json::from_slice(&r.body).ok()).flatten()
}

fn with_agent(r: &Request, f: fn(&Request, Agent) -> Response) -> Response {
    match r.param("instance").and_then(agents::find) {
        Some(a) => f(r, a),
        None => fail(404, "This session ended or restarted."),
    }
}

/// `body` with a `rev` that changes with it, or only `rev` if the page has it.
fn unless_seen(r: &Request, mut body: Value) -> Response {
    let mut hasher = DefaultHasher::new();
    body.to_string().hash(&mut hasher);
    let rev = format!("{:x}", hasher.finish());
    if r.param("rev") == Some(&rev) {
        return reply(200, json!({ "rev": rev, "same": true }));
    }
    body["rev"] = json!(rev);
    reply(200, body)
}

fn one_line(s: &str, max: usize) -> String {
    let line = s.lines().find(|l| !l.trim().is_empty()).unwrap_or("").trim();
    redact(&line.chars().filter(|c| !c.is_control()).take(max).collect::<String>())
}

/// What the agent asks about its folder. Before an agent runs its hooks it has no state.
pub fn question(a: &Agent) -> Option<Question> {
    matches!(a.state.as_str(), "-" | "input").then(|| trust::question(a)).flatten()
}

/// `question` is what the agent asks about its folder, if it does.
fn summary(a: &Agent, question: Option<Question>) -> Value {
    let (state, refusal) = match question {
        Some(_) => ("input", Some("The agent waits for an answer about its folder.")),
        None => (a.state.as_str(), a.refusal()),
    };
    let question = question.map(|q| json!({
        "id": q.id,
        "text": redact(&q.text),
        "choices": q.choices.iter().map(|c| redact(c)).collect::<Vec<_>>(),
    }));
    let rec = a.rec.as_ref();
    // Harnesses put a spinner or a status sign before the title.
    let title = a.info.title.trim_start_matches(|c: char| !c.is_alphanumeric() && c != '/' && c != '~');
    json!({
        "instance": a.instance,
        "name": a.name,
        "depth": a.depth,
        "harness": a.adapter.map(|x| x.name),
        "model": rec.and_then(|r| r.model.as_deref()),
        "state": state,
        "attached": a.attached,
        // In steps, so that an unchanged list keeps its `rev`.
        "idle": match now().saturating_sub(a.activity) { s if s < 60 => s / 15 * 15, s => s / 60 * 60 },
        "dir": crate::tilde(&a.dir),
        "branch": rec.and_then(|r| r.worktree.as_ref()).map(|w| w.branch.clone()),
        "title": one_line(title, 120),
        "brief": rec.filter(|r| !r.adopted).and_then(|r| r.brief.as_deref()).map(|b| one_line(b, 160)),
        "refusal": refusal,
        "closable": closing::refusal(a).is_none(),
        "trust": question,
    })
}

fn sessions(r: &Request) -> Response {
    let list: Vec<Value> = agents::scan()
        .iter()
        .map(|a| summary(a, question(a)))
        .collect();
    unless_seen(r, json!({ "sessions": list }))
}

fn live(r: &Request, a: Agent) -> Response {
    let screen = redact(&tmux::screen(&a.pane, 0).join("\n"));
    let lines: Vec<&str> = screen.split('\n').collect();
    unless_seen(r, json!({ "session": summary(&a, trust::question(&a)), "cols": a.info.cols, "lines": lines }))
}

fn history(r: &Request, a: Agent) -> Response {
    let before = match r.param("before").map(str::parse) {
        Some(Err(_)) => return fail(400, "The position is not valid."),
        Some(Ok(b)) => Some(b),
        None => None,
    };
    match history::page(&a, r.param("source"), before) {
        Page::Ok(v) => unless_seen(r, v),
        Page::Stale => fail(409, "The conversation changed."),
    }
}

fn delivery(app: &App, id: &str) -> Response {
    match app.deliveries.get(id) {
        Some(d) => reply(200, json!(d)),
        None => fail(404, "There is no such delivery."),
    }
}

fn close(r: &Request) -> Response {
    let Some(b) = body(r) else { return fail(400, "The request is not JSON.") };
    let (Some(instance), Some(rev)) = (b["instance"].as_str(), b["rev"].as_str()) else {
        return fail(400, "The request needs instance and rev.");
    };
    match closing::close(instance, rev) {
        Ok(leftover) => reply(200, json!({ "leftover": leftover })),
        Err(why) => fail(409, &why),
    }
}

fn resume(r: &Request) -> Response {
    let Some(b) = body(r) else { return fail(400, "The request is not JSON.") };
    match closing::resume(b["name"].as_str().unwrap_or("")) {
        Ok(warning) => reply(200, json!({ "warning": warning.map(|w| redact(&w)) })),
        Err(why) => fail(409, &why),
    }
}

fn answer_trust(r: &Request) -> Response {
    let Some(b) = body(r) else { return fail(400, "The request is not JSON.") };
    let (Some(instance), Some(id), Some(choice)) = (b["instance"].as_str(), b["question"].as_str(), b["choice"].as_u64()) else {
        return fail(400, "The request needs instance, question and choice.");
    };
    match trust::answer(instance, id, choice as usize) {
        Ok(()) => reply(200, json!({})),
        Err(why) => fail(409, &why),
    }
}

fn push(app: &App, r: &Request) -> Response {
    let Some(b) = body(r) else { return fail(400, "The request is not JSON.") };
    let Some(endpoint) = b["endpoint"].as_str() else { return fail(400, "The request needs endpoint.") };
    let done = match r.path.as_str() {
        "/api/push/off" => app.push.remove(endpoint),
        "/api/push/test" => app.push.test(endpoint, &app.name),
        _ => {
            let key = |k: &str| b["keys"][k].as_str().unwrap_or("");
            app.push.add(endpoint, key("p256dh"), key("auth"), b["done"] == true, b["hide"] == true)
        }
    };
    match done {
        Ok(()) => reply(200, json!({})),
        Err(why) => fail(409, &format!("{why}")),
    }
}

fn send(app: &App, r: &Request) -> Response {
    let Some(b) = body(r) else { return fail(400, "The request is not JSON.") };
    let (Some(id), Some(instance), Some(text)) = (b["id"].as_str(), b["instance"].as_str(), b["text"].as_str()) else {
        return fail(400, "The request needs id, instance and text.");
    };
    match app.deliveries.start(id, instance, text) {
        Ok(d) => reply(202, json!(d)),
        Err(Reject::Bad(why)) => fail(400, why),
        Err(Reject::Conflict(why)) => fail(409, why),
        Err(Reject::Failed) => fail(503, "bud could not write its delivery journal, so it sent nothing."),
    }
}
