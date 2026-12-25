"use strict";

// The server's name for itself (--label), to tell servers apart.
const { app: APP, label: LABEL } = document.documentElement.dataset;
const $ = (id) => document.getElementById(id);
const el = (tag, cls, text) => {
  const e = document.createElement(tag);
  if (cls) e.className = cls;
  if (text !== undefined) e.textContent = text;
  return e;
};

// ------------------------------------------------------------- storage

// Everything the page keeps is under "bud.", and signing out removes it.
const store = {
  get(key, or) {
    try {
      return JSON.parse(localStorage.getItem("bud." + key)) ?? or;
    } catch {
      return or;
    }
  },
  set(key, value) {
    try {
      if (value === null) localStorage.removeItem("bud." + key);
      else localStorage.setItem("bud." + key, JSON.stringify(value));
      return true;
    } catch {
      return false;
    }
  },
  clear() {
    for (const k of Object.keys(localStorage)) if (k.startsWith("bud.")) localStorage.removeItem(k);
  },
};

let token = store.get("token", null);
// By instance, so text written for one run of a session never goes to another.
const drafts = store.get("drafts", {}); // instance -> {name, text, at}
const outbox = store.get("outbox", {}); // instance -> {id, name, text, at, status, detail}
const MONTH = 30 * 24 * 3600e3;
for (const box of [drafts, outbox]) for (const k in box) if (!(Date.now() - box[k].at < MONTH)) delete box[k];
const saveDrafts = () => store.set("drafts", drafts);
const saveOutbox = () => store.set("outbox", outbox);

// ------------------------------------------------------------- requests

class HttpError extends Error {
  constructor(status, message) {
    super(message);
    this.status = status;
  }
}

async function api(path, params, body) {
  const url = "/api/" + path + (params ? "?" + new URLSearchParams(params) : "");
  const headers = { Authorization: "Bearer " + token };
  if (body) headers["Content-Type"] = "application/json";
  const r = await fetch(url, {
    method: body ? "POST" : "GET",
    headers,
    body: body && JSON.stringify(body),
    cache: "no-store",
    credentials: "omit",
    signal: AbortSignal.timeout(20000),
  });
  const data = await r.json().catch(() => ({}));
  // Without `error` it is an answer from something between, such as a proxy.
  if (!r.ok && !data.error) throw new Error("HTTP " + r.status);
  $("offline").hidden = true;
  if (r.status === 401) signOut("The token is not valid any more.");
  if (!r.ok) throw new HttpError(r.status, data.error);
  return data;
}

function failed(e) {
  if (!(e instanceof HttpError)) $("offline").hidden = false;
}

// Runs `f` again `ms` after it ends, while the page is visible.
function poll(ms, f) {
  let timer = 0;
  let running = false;
  let again = false;
  const tick = async () => {
    clearTimeout(timer);
    if (running) {
      again = true;
      return;
    }
    if (document.hidden || !token) return;
    running = true;
    try {
      await f();
    } catch (e) {
      failed(e);
    }
    running = false;
    timer = setTimeout(tick, again ? 0 : ms);
    again = false;
  };
  document.addEventListener("visibilitychange", tick);
  return tick;
}

// ------------------------------------------------------------- terminal text

const PALETTE = [0, 95, 135, 175, 215, 255];
function color256(n) {
  if (n < 16) return n;
  if (n >= 232) return `rgb(${[0, 0, 0].fill((n - 232) * 10 + 8)})`;
  n -= 16;
  return `rgb(${PALETTE[(n / 36) | 0]},${PALETTE[((n / 6) | 0) % 6]},${PALETTE[n % 6]})`;
}

function sgr(style, params) {
  const p = params.split(/[;:]/).map(Number);
  for (let i = 0; i < p.length; i++) {
    const c = p[i];
    if (c === 0) for (const k in style) delete style[k];
    else if (c === 1) style.b = 1;
    else if (c === 2) style.d = 1;
    else if (c === 3) style.i = 1;
    else if (c === 4) style.u = 1;
    else if (c === 7) style.inv = 1;
    else if (c === 9) style.x = 1;
    else if (c === 22) delete style.b, delete style.d;
    else if (c === 23) delete style.i;
    else if (c === 24) delete style.u;
    else if (c === 27) delete style.inv;
    else if (c === 29) delete style.x;
    else if (c >= 30 && c < 38) style.fg = c - 30;
    else if (c >= 90 && c < 98) style.fg = c - 82;
    else if (c >= 40 && c < 48) style.bg = c - 40;
    else if (c >= 100 && c < 108) style.bg = c - 92;
    else if (c === 39) delete style.fg;
    else if (c === 49) delete style.bg;
    else if (c === 38 || c === 48 || c === 58) {
      let color;
      if (p[i + 1] === 5) (color = color256(p[i + 2] | 0)), (i += 2);
      else if (p[i + 1] === 2) (color = `rgb(${p[i + 2] | 0},${p[i + 3] | 0},${p[i + 4] | 0})`), (i += 4);
      if (color !== undefined && c !== 58) style[c === 38 ? "fg" : "bg"] = color;
    }
  }
}

const BASE = ["#6c6d64", "#ec7b66", "#90c285", "#dcb765", "#85aeea", "#cc9bd8", "#7fc4c0", "#d9d8cf"];
const BRIGHT = ["#8f9085", "#ff9a86", "#abdc9f", "#f3d183", "#a5c6f7", "#e2b6ec", "#9cdcd8", "#ffffff"];
const css = (c) => (typeof c === "number" ? (c < 8 ? BASE[c] : BRIGHT[c - 8]) : c);

// CSI, OSC and other escapes. Only colors are used; the rest is dropped.
const ESCAPES = /\x1b\[([0-9;:?<>=]*)[ -/]*([@-~])|\x1b\][^\x07\x1b]*(?:\x07|\x1b\\)|\x1b[^\[\]]?/g;

function row(line, style) {
  const div = el("div", "row");
  let plain = "";
  const put = (text) => {
    if (!text) return;
    plain += text;
    let { fg, bg } = style;
    if (style.inv) [fg, bg] = [bg ?? "#161714", fg ?? "#d9d8cf"];
    const cls = ["b", "d", "i", "u", "x"].filter((k) => style[k]);
    if (typeof fg === "number") cls.push("f" + fg);
    if (!cls.length && fg === undefined && bg === undefined) return void div.append(text);
    const span = el("span", cls.join(" "), text);
    if (typeof fg === "string") span.style.color = fg;
    if (bg !== undefined) span.style.backgroundColor = css(bg);
    div.append(span);
  };
  let last = 0;
  for (const m of line.matchAll(ESCAPES)) {
    put(line.slice(last, m.index));
    last = m.index + m[0].length;
    if (m[2] === "m") sgr(style, m[1]);
  }
  put(line.slice(last));
  // A line drawn over the width of the desktop stays one line here.
  if (/^\s*[─━═╌┄▔▁╭╰┌└├]{1}[─━═╌┄▔▁]{7,}/.test(plain)) div.classList.add("rule");
  return div;
}

// Brings `box` to `lines` and touches only the rows that changed.
function drawRows(box, lines) {
  const style = {};
  const old = box.children;
  lines.forEach((line, i) => {
    const key = JSON.stringify(style) + line;
    if (old[i]?.key === key) {
      for (const m of line.matchAll(ESCAPES)) if (m[2] === "m") sgr(style, m[1]);
      return;
    }
    const div = row(line, style);
    div.key = key;
    if (old[i]) old[i].replaceWith(div);
    else box.append(div);
  });
  while (box.children.length > lines.length) box.lastChild.remove();
}

// ------------------------------------------------------------- message text

// Enough Markdown to read an answer, built from nodes and never from HTML.
function inline(box, text) {
  const re = /`([^`\n]+)`|\*\*([^*\n]+)\*\*|(https?:\/\/[^\s<>"'`)\]]*[^\s<>"'`)\].,;:!?])/g;
  let last = 0;
  for (const m of text.matchAll(re)) {
    box.append(text.slice(last, m.index));
    last = m.index + m[0].length;
    if (m[1]) box.append(el("code", "", m[1]));
    else if (m[2]) box.append(el("b", "", m[2]));
    else {
      const a = el("a", "", m[3]);
      a.href = m[3];
      a.target = "_blank";
      a.rel = "noopener noreferrer";
      box.append(a);
    }
  }
  box.append(text.slice(last));
}

function prose(text) {
  const out = [];
  let lines = [];
  let kind = null; // "pre", "table" or null
  const flush = () => {
    if (lines.length && (kind || lines.some((l) => l.trim()))) {
      if (kind) out.push(el("pre", "", lines.join("\n")));
      else {
        const p = el("div", "prose");
        const body = lines.join("\n").replace(/^\n+|\s+$/g, "").split("\n");
        body.forEach((l, i) => {
          const h = l.match(/^#{1,6} (.*)/);
          if (h) p.append(el("b", "h", h[1]));
          else inline(p, l);
          if (i < body.length - 1) p.append("\n");
        });
        out.push(p);
      }
    }
    lines = [];
  };
  let fence = "";
  for (const l of text.split("\n")) {
    const f = l.match(/^\s*(```+|~~~+)/);
    if (kind === "pre") {
      if (f && f[1].startsWith(fence) && l.trim() === f[1]) flush(), (kind = null);
      else lines.push(l);
    } else if (f) {
      flush();
      [kind, fence] = ["pre", f[1]];
    } else {
      const table = /^\s*\|.*\|\s*$/.test(l) ? "table" : null;
      if (table !== kind) flush(), (kind = table);
      lines.push(l);
    }
  }
  flush();
  return out;
}

// ------------------------------------------------------------- sessions

const STATES = {
  input: ["!", "Needs you", "s-input"],
  done: ["✓", "Done", "s-done"],
  working: ["●", "Working", "s-working"],
  background: ["◐", "Background", "s-background"],
  "no agent": ["·", "No agent", ""],
  "-": ["·", "Running", ""],
};
const stateOf = (s) => STATES[s] || (s.startsWith("exited") ? ["✗", s.replace("(", " ("), "s-failed"] : ["·", s, ""]);

function ago(s) {
  for (const [u, n] of [["d", 86400], ["h", 3600], ["m", 60]]) if (s >= n) return Math.floor(s / n) + u;
  return "now";
}

let sessions = [];
let listRev = "";
let current = null; // the open session, as last seen
let tab = "live";

function drawList() {
  const waiting = sessions.filter((s) => s.state === "input");
  $("needs").hidden = !waiting.length;
  $("needs").replaceChildren(
    el("p", "", waiting.length === 1 ? "1 session waits for you" : waiting.length + " sessions wait for you"),
    ...waiting.map((s) => {
      const b = el("button", "", s.name);
      b.onclick = () => open(s.instance);
      return b;
    }),
  );
  const focused = document.activeElement?.closest?.("#tree button")?.dataset.instance;
  $("tree").replaceChildren(
    ...sessions.map((s) => {
      const [glyph, label, cls] = stateOf(s.state);
      const b = el("button");
      b.dataset.instance = s.instance;
      b.style.setProperty("--depth", Math.min(s.depth, 5));
      b.setAttribute("aria-current", s.instance === current?.instance);
      const g = el("span", "glyph " + cls, glyph);
      g.setAttribute("role", "img");
      g.setAttribute("aria-label", label);
      const where = [s.harness, s.branch || s.dir].filter(Boolean).join(" · ");
      b.append(g, el("span", "name", s.name), el("span", "idle", ago(s.idle)));
      const about = s.title && s.title !== s.name ? s.title : s.brief;
      if (about) b.append(el("span", "about", about));
      b.append(el("span", "where", where));
      b.onclick = () => open(s.instance);
      const li = el("li");
      li.append(b);
      if (s.instance === focused) setTimeout(() => b.focus({ preventScroll: true }));
      return li;
    }),
  );
  $("empty").hidden = sessions.length > 0;
  const others = waiting.filter((s) => s.instance !== current?.instance).length;
  $("back-count").hidden = !others;
  $("back-count").textContent = others;
  $("back").setAttribute("aria-label", others ? `All sessions, ${others} waiting for you` : "All sessions");
  document.title = (waiting.length ? `(${waiting.length}) ` : "") + (current ? current.name + " · " + APP : APP);
}

const pollList = poll(3000, async () => {
  const r = await api("sessions", { rev: listRev });
  if (!r.same) {
    listRev = r.rev;
    sessions = r.sessions;
    drawList();
  }
  if (current) {
    const seen = sessions.find((s) => s.instance === current.instance);
    if (seen) current = seen;
    drawHead(!seen);
  }
  tidyAlerts().catch(() => {});
});

function drawHead(gone) {
  const s = current;
  $("name").textContent = s.name;
  const about = [s.harness, s.model, s.branch || s.dir].filter(Boolean).join(" · ");
  $("meta").replaceChildren(...(LABEL ? [el("b", "", LABEL), " · "] : []), about);
  const [glyph, label, cls] = gone ? ["✗", "Ended", "s-failed"] : stateOf(s.state);
  const text = glyph + " " + label;
  if ($("state").textContent !== text) $("state").textContent = text;
  $("state").className = cls;
  $("gone").hidden = !gone;
  $("end").hidden = gone || !s.closable;
  if (gone) {
    const next = sessions.find((x) => x.name === s.name);
    const ended = closed.get(s.instance);
    $("gone").firstElementChild.textContent = next
      ? "This run of the session ended, and another one started under the same name."
      : ended || "This session ended or restarted.";
    $("reopen").hidden = !next;
    $("revive").hidden = !ended || !!next;
    $("reopen").onclick = () => open(next.instance, true);
  }
  current.gone = gone;
  drawComposer();
}

// ------------------------------------------------------------- ending a session

// What to say about the sessions that this page closed, by instance.
const closed = new Map();
let ending = null; // {instance, name, rev} of the open dialog
const plural = (n, one, many) => (n === 1 ? "1 " + one : n + " " + many);

async function askToClose(why) {
  const { instance, name } = current;
  ending = { instance, name };
  $("closing-title").textContent = `Close ${name}?`;
  $("closing-facts").replaceChildren();
  $("closing-status").textContent = "Checking…";
  $("closing-yes").disabled = true;
  if (!$("closing").open) $("closing").showModal();
  try {
    const { facts, rev } = await api("closing", { instance });
    if (ending?.instance !== instance) return;
    ending.rev = rev;
    const kids = facts.children;
    const says = [
      facts.working && "The agent is still working. Its turn is lost.",
      facts.changes && `${plural(facts.changes, "file has", "files have")} uncommitted changes. They stay on disk.`,
      kids.length && `${plural(kids.length, "session it launched stays", "sessions it launched stay")} open: ${kids.join(", ")}.`,
      facts.attached && "It is open at the desktop.",
      "You can resume it later.",
    ];
    $("closing-facts").replaceChildren(...says.filter(Boolean).map((t) => el("li", "", t)));
    $("closing-status").textContent = why || "";
    $("closing-yes").disabled = false;
  } catch (e) {
    failed(e);
    if (ending?.instance === instance) $("closing-status").textContent = e instanceof HttpError ? e.message : "No answer from bud.";
  }
}

async function endSession() {
  const { instance, name, rev } = ending;
  $("closing-yes").disabled = true;
  $("closing-status").textContent = "Closing…";
  try {
    const { leftover } = await api("close", null, { instance, rev });
    closed.set(instance, "You closed this session." + (leftover ? ` ${plural(leftover, "process it started still runs", "processes it started still run")}.` : ""));
  } catch (e) {
    failed(e);
    if (ending?.instance !== instance) return;
    if (e instanceof HttpError && e.status === 409) return askToClose(e.message);
    // It may have closed all the same; then offer to resume it.
    closed.set(instance, "This session ended.");
    $("closing-status").textContent = "No answer from bud. Look at whether the session is still there.";
    return;
  }
  if (ending?.instance === instance) $("closing").close();
  listRev = "";
  pollList();
}

async function revive() {
  const { instance, name } = current;
  $("revive").disabled = true;
  closed.set(instance, "Starting it again…");
  drawHead(true);
  try {
    const { warning } = await api("resume", null, { name });
    closed.delete(instance);
    listRev = "";
    const r = await api("sessions", {});
    sessions = r.sessions;
    drawList();
    const next = sessions.find((s) => s.name === name);
    if (next && current?.instance === instance) open(next.instance, true);
    if (warning) $("offline").insertAdjacentElement("afterend", notice(warning));
  } catch (e) {
    failed(e);
    closed.set(instance, e instanceof HttpError ? e.message : "No answer from bud. It may have started; look at the list.");
  }
  $("revive").disabled = false;
  pollList();
}

function notice(text) {
  const p = el("p", "notice", text + " (Tap to dismiss.)");
  p.setAttribute("role", "status");
  p.onclick = () => p.remove();
  return p;
}

$("end").onclick = () => askToClose();
$("closing-yes").onclick = endSession;
$("closing-no").onclick = () => $("closing").close();
$("closing").addEventListener("close", () => (ending = null));
$("revive").onclick = revive;

// ------------------------------------------------------------- notifications

const canAlert = "serviceWorker" in navigator && "PushManager" in window && "Notification" in window;
// What this browser asked for: {endpoint, done, hide}, or null.
const alerts = () => store.get("alerts", null);

async function subscribe({ done, hide }) {
  const { key } = await api("push");
  const bytes = Uint8Array.from(atob(key.replaceAll("-", "+").replaceAll("_", "/")), (c) => c.charCodeAt(0));
  const { pushManager } = await navigator.serviceWorker.ready;
  let sub = await pushManager.getSubscription();
  // Made for a key that the server no longer has.
  if (sub && String(new Uint8Array(sub.options.applicationServerKey || [])) !== String(bytes)) {
    await sub.unsubscribe();
    sub = null;
  }
  sub ||= await pushManager.subscribe({ userVisibleOnly: true, applicationServerKey: bytes });
  const { endpoint, keys } = sub.toJSON();
  const old = alerts()?.endpoint;
  await api("push", null, { endpoint, keys, done, hide });
  store.set("alerts", { endpoint, done, hide });
  if (old && old !== endpoint) await api("push/off", null, { endpoint: old });
}

async function unsubscribe() {
  const { endpoint } = alerts() || {};
  store.set("alerts", null);
  const off = endpoint && token ? api("push/off", null, { endpoint }) : null;
  const sub = canAlert && (await navigator.serviceWorker.getRegistration().then((r) => r?.pushManager.getSubscription()));
  // Without the subscription the push service refuses what the server still sends.
  await Promise.all([off, sub && sub.unsubscribe()]);
}

// The browser can replace a subscription, and the server can lose it.
async function renewAlerts() {
  const a = alerts();
  if (!a || !canAlert) return;
  if (Notification.permission === "granted") await subscribe(a);
  else await unsubscribe();
}

function drawAlerts(status) {
  const on = !!alerts();
  const blocked = canAlert && Notification.permission === "denied";
  if (!canAlert) status = "This browser cannot show notifications here. On an iPhone or iPad, add bud to the home screen, and turn them on in the app.";
  else if (blocked) status = "Notifications are blocked for this site. Allow them in the settings of the browser or the app.";
  $("alerting-status").textContent = status || "";
  $("alerting-toggle").hidden = !canAlert || blocked;
  $("alerting-toggle").textContent = on ? "Turn off" : "Turn on";
  $("alerting-toggle").classList.toggle("primary", !on);
  $("alerting-test").hidden = !on;
  $("alerting-choices").hidden = !canAlert || blocked;
}

// Runs one change at a time, and shows what became of it.
async function changeAlerts(doing, f) {
  const controls = ["toggle", "test", "done", "hide"].map((k) => $("alerting-" + k));
  for (const c of controls) c.disabled = true;
  $("alerting-status").textContent = doing;
  let status;
  try {
    status = await f();
  } catch (e) {
    failed(e instanceof DOMException ? new HttpError(0, "") : e);
    status = e instanceof HttpError ? e.message : e instanceof DOMException ? "The browser refused: " + e.message : "No answer from bud.";
  }
  for (const c of controls) c.disabled = false;
  drawAlerts(status);
}

const alertChoices = () => ({ done: $("alerting-done").checked, hide: $("alerting-hide").checked });

$("alerts").onclick = () => {
  $("alerting-done").checked = !!alerts()?.done;
  $("alerting-hide").checked = !!alerts()?.hide;
  drawAlerts();
  $("alerting").showModal();
};
$("alerting-close").onclick = () => $("alerting").close();
$("alerting-toggle").onclick = () =>
  changeAlerts("One moment…", async () => {
    if (alerts()) return unsubscribe().then(() => "Off for this device.");
    // First, because it must follow the tap directly.
    if ((await Notification.requestPermission()) !== "granted") return "The browser did not allow notifications.";
    await subscribe(alertChoices());
    return "On for this device.";
  });
$("alerting-choices").onchange = () => {
  if (alerts()) changeAlerts("Saving…", () => subscribe(alertChoices()).then(() => "Saved."));
};
$("alerting-test").onclick = () =>
  changeAlerts("Sending…", () => api("push/test", null, { endpoint: alerts()?.endpoint }).then(() => "Sent. It should appear in a few seconds."));

// Removes notifications about waits that are over, and about the state of the
// session on screen. A message is only in its notification, so it stays.
async function tidyAlerts() {
  if (!alerts() || !canAlert) return;
  const waiting = new Set(sessions.filter((s) => s.state === "input").map((s) => s.instance));
  const reg = await navigator.serviceWorker.getRegistration();
  for (const n of (await reg?.getNotifications()) || []) {
    const { instance, kind } = n.data || {};
    if (!instance || kind === "message") continue;
    if (instance === current?.instance || (kind === "waits" && !waiting.has(instance))) n.close();
  }
}

if (canAlert)
  navigator.serviceWorker.addEventListener("message", (e) => {
    if (!e.data?.open || !token) return;
    if ($("alerting").open) $("alerting").close();
    open(e.data.open);
  });

// ------------------------------------------------------------- open and close

const route = () => decodeURIComponent(location.hash.match(/^#s=(.*)/)?.[1] || "");

function open(instance, replace) {
  const url = "#s=" + encodeURIComponent(instance);
  if (replace || current) history.replaceState(history.state, "", url);
  else history.pushState({ fromList: true }, "", url);
  follow();
}

function close() {
  if (history.state?.fromList) history.back();
  else history.replaceState(null, "", "/"), follow();
}

function follow() {
  const instance = route();
  if (instance === (current?.instance || "")) return;
  const found = sessions.find((s) => s.instance === instance);
  current = instance ? found || { instance, name: outbox[instance]?.name || drafts[instance]?.name || "Session", state: "-" } : null;
  $("app").classList.toggle("open", !!current);
  if ($("closing").open) $("closing").close();
  $("live").replaceChildren();
  liveRev = "";
  resetHistory();
  drawList();
  if (!current) return;
  $("text").value = drafts[instance]?.text || "";
  grow();
  drawHead(!found);
  show("live");
  resume(instance);
  pollList();
}

function show(which) {
  tab = which;
  for (const t of ["live", "history"]) {
    $(t).hidden = t !== which;
    $("tab-" + t).setAttribute("aria-selected", t === which);
    $("tab-" + t).tabIndex = t === which ? 0 : -1;
  }
  drawLatest();
  (which === "live" ? pollLive : pollHistory)();
}

// ------------------------------------------------------------- scrolling

const atEnd = (box) => box.scrollHeight - box.scrollTop - box.clientHeight < 40;
// Whether each view follows new text; the user's own scrolling decides it.
const following = { live: true, history: true };
const toEnd = (box) => (box.scrollTop = box.scrollHeight);

function drawLatest() {
  $("latest").hidden = following[tab];
}

function selecting(box) {
  const s = getSelection();
  return !s.isCollapsed && box.contains(s.anchorNode);
}

for (const t of ["live", "history"]) {
  $(t).addEventListener("scroll", () => {
    if ($(t).hidden) return;
    following[t] = atEnd($(t));
    drawLatest();
    if (t === "history" && $(t).scrollTop < 400 && !following[t]) older();
  }, { passive: true });
  new ResizeObserver(() => following[t] && toEnd($(t))).observe($(t));
}

// ------------------------------------------------------------- live

let liveRev = "";

const pollLive = poll(1000, async () => {
  if (!current || tab !== "live") return;
  const { instance } = current;
  let r;
  try {
    r = await api("live", { instance, rev: liveRev });
  } catch (e) {
    if (e.status === 404 && current?.instance === instance) pollList();
    throw e;
  }
  if (r.same || current?.instance !== instance || selecting($("live"))) return;
  liveRev = r.rev;
  drawRows($("live"), r.lines);
  if (following.live) toEnd($("live"));
  current = r.session;
  drawHead(false);
});

// ------------------------------------------------------------- history

let past; // {kind, source, before, items|lines, start, rev}
let loading = false;

function resetHistory() {
  past = null;
  following.history = following.live = true;
  $("items").replaceChildren();
  $("older").hidden = true;
  $("history-note").hidden = true;
}

function message(m) {
  const div = el("article", "msg " + m.role);
  div.dataset.id = m.id;
  const by = el("p", "by");
  by.append(el("b", "", m.role === "user" ? "You" : current.harness || "Agent"));
  if (m.at) {
    const at = new Date(m.at);
    const today = at.toDateString() === new Date().toDateString();
    const day = today ? {} : { month: "short", day: "numeric" };
    by.append(" " + at.toLocaleString([], { ...day, hour: "numeric", minute: "2-digit" }));
  }
  div.append(by, ...prose(m.text));
  if (m.cut) div.append(el("p", "by", "The rest of this long message is not shown."));
  return div;
}

function note(text) {
  $("history-note").hidden = !text;
  $("history-note").textContent = text || "";
}

const total = (source) => Number(source?.split(":")[1]);

// Shows the newest page, joined to the older ones if they meet.
function merge(r) {
  const box = $("items");
  if (r.kind === "messages") {
    const last = past?.items?.at(-1)?.id;
    const joins = past?.kind === "messages" && past.source === r.source && (r.items.some((m) => m.id === last) || (last === undefined && !past.before));
    if (!joins) {
      box.replaceChildren(...r.items.map(message));
      past = { ...r };
    } else {
      const fresh = r.items.filter((m) => !(m.id <= last));
      box.append(...fresh.map(message));
      past.items.push(...fresh);
      past.rev = r.rev;
    }
    note(past.items.length || past.before ? r.note : "Nothing has been said in this conversation yet.");
  } else if (r.kind === "terminal") {
    const joins = past?.kind === "terminal" && total(r.source) >= total(past.source) && past.start <= r.start && past.start + past.lines.length >= r.start;
    const lines = joins ? [...past.lines.slice(0, r.start - past.start), ...r.lines] : r.lines;
    past = { ...r, lines, start: joins ? past.start : r.start, before: joins ? past.before : r.before };
    drawTerminal();
    note("");
  } else {
    box.replaceChildren();
    past = r;
    note(r.reason);
  }
  $("older").hidden = past.before == null;
}

function drawTerminal() {
  let box = $("items").firstElementChild;
  if (!box?.classList.contains("term-lines")) {
    box = el("div", "term-lines");
    $("items").replaceChildren(box);
  }
  drawRows(box, past.lines);
}

const pollHistory = poll(3000, async () => {
  if (!current || current.gone || tab !== "history" || loading) return;
  const { instance } = current;
  const r = await api("history", { instance, rev: past?.rev || "" });
  if (r.same || loading || current?.instance !== instance || selecting($("history"))) return;
  const top = $("history").scrollTop;
  merge(r);
  if (following.history) toEnd($("history"));
  else $("history").scrollTop = top;
  drawLatest();
});

async function older() {
  if (loading || past?.before == null) return;
  loading = true;
  const { instance } = current;
  const box = $("history");
  $("older").disabled = true;
  $("older").textContent = "Loading…";
  try {
    // A stretch of tool output can hold no message at all.
    for (let i = 0, got = 0; i < 8 && !got && past?.before != null; i++) {
      const r = await api("history", { instance, source: past.source, before: past.before });
      if (current?.instance !== instance || !past) return;
      const height = box.scrollHeight;
      const top = box.scrollTop;
      past.before = r.before;
      if (r.kind === "messages") {
        got = r.items.length;
        past.items.unshift(...r.items);
        $("items").prepend(...r.items.map(message));
      } else if (r.kind === "terminal") {
        got = r.lines.length;
        past.lines.unshift(...r.lines);
        past.start = r.start;
        past.source = r.source;
        drawTerminal();
      }
      $("older").hidden = r.before == null;
      box.scrollTop = top + box.scrollHeight - height;
    }
  } catch (e) {
    if (e.status === 409) resetHistory(), setTimeout(pollHistory);
    failed(e);
  } finally {
    loading = false;
    $("older").disabled = false;
    $("older").textContent = "Load earlier";
  }
}

// ------------------------------------------------------------- composer

// The states of a delivery at the server, and two of the page's own:
// "sending" (no answer yet) and "stuck" (no answer for too long).
const PENDING = ["sending", "waiting", "delivering"];
const STATUS = {
  sending: "Sending…",
  waiting: "Someone is typing at the desktop. It goes when they pause.",
  delivering: "Pasting into the agent…",
  submitted: "Submitted to the agent.",
  canceled: "Canceled. Nothing was pasted.",
  stuck: "No answer from bud, so it may or may not have arrived. Trying again cannot send it twice.",
};

function grow() {
  const t = $("text");
  t.style.height = "auto";
  t.style.height = t.scrollHeight + 2 + "px";
}

function saveDraft(instance, name, text) {
  if (text.trim()) drafts[instance] = { name, text, at: Date.now() };
  else delete drafts[instance];
  saveDrafts();
}

function drawComposer() {
  if (!current) return;
  const out = outbox[current.instance];
  $("outgoing").hidden = !out;
  if (out) {
    $("out-text").textContent = out.text;
    const status = [STATUS[out.status], out.detail].filter(Boolean).join(" ");
    if ($("out-status").textContent !== status) $("out-status").textContent = status;
    $("outgoing").classList.toggle("bad", !PENDING.includes(out.status) && out.status !== "submitted");
    $("out-retry").hidden = out.status !== "stuck";
    $("out-edit").hidden = !["refused", "canceled"].includes(out.status);
    $("out-cancel").hidden = out.status !== "waiting";
    $("out-dismiss").hidden = PENDING.includes(out.status) || out.status === "submitted";
  }
  const asks = drawTrust();
  $("entry").hidden = asks;
  const refusal = current.gone || asks ? "" : current.refusal;
  $("refusal").hidden = !refusal;
  $("refusal").textContent = refusal || "";
  $("text").placeholder = "Message " + current.name;
  const busy = out && (PENDING.includes(out.status) || out.status === "stuck");
  $("send").disabled = !!(busy || refusal || current.gone || !$("text").value.trim());

  const live = new Set(sessions.map((s) => s.instance));
  const old = Object.keys(drafts).find((k) => drafts[k].name === current.name && !live.has(k) && k !== current.instance);
  $("old-draft").hidden = !old || current.gone;
  if (old) {
    $("old-draft").querySelector("blockquote").textContent = drafts[old].text;
    $("draft-use").onclick = () => {
      putBack(drafts[old].text);
      delete drafts[old];
      saveDrafts();
      drawComposer();
    };
    $("draft-drop").onclick = () => {
      delete drafts[old];
      saveDrafts();
      drawComposer();
    };
  }
}

// The agent's question about its folder. Its buttons are made once for each
// question, so that a redraw cannot swallow or redirect a tap.
let asked = "";
function drawTrust() {
  const q = !current.gone && current.trust;
  $("trust").hidden = !q;
  if (!q) asked = "";
  if (!q || asked === q.id) return !!q;
  asked = q.id;
  $("trust-text").textContent = q.text;
  $("trust-status").textContent = "";
  const { instance } = current;
  $("trust-choices").replaceChildren(...q.choices.map((text, choice) => {
    const b = el("button", "", text);
    b.type = "button";
    b.onclick = () => answerTrust(instance, q.id, choice);
    return b;
  }));
  return true;
}

async function answerTrust(instance, question, choice) {
  const say = (text, busy) => {
    if (asked !== question) return;
    $("trust-status").textContent = text;
    for (const b of $("trust-choices").children) b.disabled = busy;
  };
  say("Answering…", true);
  try {
    await api("trust", null, { instance, question, choice });
    say("Answered.", true);
  } catch (e) {
    failed(e);
    say(e instanceof HttpError ? e.message : "No answer from bud. If the question still shows, choose again.", false);
  }
  pollLive();
  pollList();
}

function putBack(text) {
  const t = $("text");
  t.value = t.value.trim() ? text + "\n\n" + t.value : text;
  saveDraft(current.instance, current.name, t.value);
  grow();
  t.focus();
}

// Follows one delivery to its end. Every request names the same ID, so
// asking again never pastes again.
const delivering = new Set();
async function resume(instance) {
  const out = outbox[instance];
  if (!out || delivering.has(instance) || !PENDING.includes(out.status)) return;
  delivering.add(instance);
  let since = Date.now();
  let wait = 300;
  while (outbox[instance] === out && PENDING.includes(out.status)) {
    try {
      const r = out.status === "sending"
        ? await api("send", null, { id: out.id, instance, text: out.text })
        : await api("delivery", { id: out.id });
      [out.status, out.detail, wait, since] = [r.status, r.detail || "", 400, Date.now()];
    } catch (e) {
      if (e instanceof HttpError) {
        // The server answered, and started nothing for this request.
        if (e.status === 401) break;
        if (out.status !== "sending") [out.status, out.detail] = ["unknown", "bud lost track of this message. Look at the session before you send it again."];
        else [out.status, out.detail] = ["refused", e.message];
      } else {
        failed(e);
        wait = Math.min(wait * 2, 5000);
        if (Date.now() - since > 60000) out.status = "stuck";
      }
    }
    saveOutbox();
    if (current?.instance === instance) drawComposer();
    if (PENDING.includes(out.status)) await new Promise((r) => setTimeout(r, wait));
  }
  delivering.delete(instance);
  if (out.status === "submitted") {
    pollLive();
    pollHistory();
    setTimeout(() => {
      if (outbox[instance] !== out) return;
      delete outbox[instance];
      saveOutbox();
      drawComposer();
    }, 4000);
  }
}

function randomId() {
  return Array.from(crypto.getRandomValues(new Uint8Array(16)), (b) => b.toString(16).padStart(2, "0")).join("");
}

function send() {
  const text = $("text").value.trim();
  if ($("send").disabled || !text) return;
  const { instance, name } = current;
  outbox[instance] = { id: randomId(), name, text, at: Date.now(), status: "sending", detail: "" };
  // On disk first: after a reload the same ID must be asked for.
  if (!saveOutbox()) {
    outbox[instance] = { ...outbox[instance], status: "refused", detail: "This browser cannot store the message, so it was not sent." };
    drawComposer();
    return;
  }
  $("text").value = "";
  saveDraft(instance, name, "");
  grow();
  drawComposer();
  resume(instance);
}

$("composer").addEventListener("submit", (e) => (e.preventDefault(), send()));
$("text").addEventListener("input", () => {
  saveDraft(current.instance, current.name, $("text").value);
  grow();
  drawComposer();
});
$("text").addEventListener("keydown", (e) => {
  if (e.key === "Enter" && (e.ctrlKey || e.metaKey) && !e.isComposing) e.preventDefault(), send();
});
$("out-retry").onclick = () => {
  outbox[current.instance].status = "sending";
  drawComposer();
  resume(current.instance);
};
$("out-edit").onclick = () => {
  const { text } = outbox[current.instance];
  delete outbox[current.instance];
  saveOutbox();
  putBack(text);
  drawComposer();
};
$("out-cancel").onclick = () => api("cancel", null, { id: outbox[current.instance].id }).catch(failed);
$("out-dismiss").onclick = () => {
  delete outbox[current.instance];
  saveOutbox();
  drawComposer();
};

// ------------------------------------------------------------- the rest

$("back").onclick = close;
$("older").onclick = older;
$("latest").onclick = () => {
  following[tab] = true;
  toEnd($(tab));
  drawLatest();
};
for (const t of ["live", "history"]) $("tab-" + t).onclick = () => show(t);
document.querySelector("[role=tablist]").addEventListener("keydown", (e) => {
  if (e.key !== "ArrowLeft" && e.key !== "ArrowRight") return;
  show(tab === "live" ? "history" : "live");
  $("tab-" + tab).focus();
});

function setWrap(on) {
  $("stage").classList.toggle("wrapped", on);
  $("wrap").setAttribute("aria-pressed", on);
  store.set("wrap", on);
}
$("wrap").onclick = () => setWrap(!$("stage").classList.contains("wrapped"));
setWrap(store.get("wrap", true));

function signOut(why) {
  token = null;
  store.clear();
  for (const box of [drafts, outbox]) for (const k in box) delete box[k];
  sessions = [];
  listRev = "";
  history.replaceState(null, "", "/");
  follow();
  drawList();
  start(why);
}
$("sign-out").onclick = () => {
  unsubscribe().catch(() => {});
  signOut("");
};

$("login-form").addEventListener("submit", (e) => {
  e.preventDefault();
  const m = $("token").value.trim().match(/(?:^|token=)([0-9a-f]{64})$/);
  $("token").value = "";
  if (!m) return void ($("login-error").textContent = "That is not a bud link or token.");
  token = m[1];
  store.set("token", token);
  start("");
});

function start(why) {
  $("login").hidden = !!token;
  $("app").hidden = !token;
  $("login-error").textContent = why || "";
  if (!token) return;
  follow();
  pollList();
  pollLive();
  pollHistory();
  renewAlerts().catch(() => {});
}

// The link's token stays out of the address bar and the browser's history.
function takeToken() {
  const m = location.hash.match(/^#token=([0-9a-f]{64})$/);
  if (!m) return false;
  token = m[1];
  store.set("token", token);
  history.replaceState(null, "", "/");
  return true;
}
takeToken();
addEventListener("hashchange", () => (takeToken() ? start("") : token && follow()));
addEventListener("popstate", () => token && follow());

// iOS puts the keyboard over the page and does not resize it.
if (window.visualViewport) {
  const fit = () => {
    document.documentElement.style.setProperty("--h", visualViewport.height + "px");
    scrollTo(0, 0);
  };
  visualViewport.addEventListener("resize", fit);
  fit();
}

if ("serviceWorker" in navigator) navigator.serviceWorker.register("/sw.js").catch(() => {});
start("");
