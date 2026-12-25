// Keeps the files of the page for a start without a connection. Requests for
// session data (/api/) never reach a cache.
const CACHE = "bud-shell-1";
const SHELL = ["/", "/app.js", "/style.css", "/manifest.webmanifest", "/icon.svg", "/icon-192.png"];

self.addEventListener("install", (e) => {
  self.skipWaiting();
  e.waitUntil(caches.open(CACHE).then((c) => c.addAll(SHELL)));
});

self.addEventListener("activate", (e) => {
  const old = (keys) => Promise.all(keys.filter((k) => k !== CACHE).map((k) => caches.delete(k)));
  e.waitUntil(caches.keys().then(old).then(() => self.clients.claim()));
});

self.addEventListener("fetch", (e) => {
  const url = new URL(e.request.url);
  if (e.request.method !== "GET" || url.origin !== location.origin || !SHELL.includes(url.pathname)) return;
  e.respondWith(
    fetch(e.request)
      .then((r) => {
        if (r.ok) {
          const copy = r.clone();
          e.waitUntil(caches.open(CACHE).then((c) => c.put(url.pathname, copy)));
        }
        return r;
      })
      .catch(() => caches.match(url.pathname).then((r) => r || Response.error())),
  );
});

// A notification from the server; the browser has decrypted it.
self.addEventListener("push", (e) => {
  let note = {};
  try {
    note = e.data.json();
  } catch {
    // Browsers require that something is shown for every push.
  }
  // A newer state of a session replaces the last one. Messages stay.
  const tag = note.kind === "message" ? "" : note.instance || "bud";
  e.waitUntil(
    self.registration.showNotification(note.title || "bud", {
      body: note.body || "",
      tag,
      renotify: !!tag,
      icon: "/icon-192.png",
      data: { instance: note.instance || "", kind: note.kind },
    }),
  );
});

self.addEventListener("notificationclick", (e) => {
  e.notification.close();
  const { instance } = e.notification.data;
  const show = async () => {
    const [page] = await self.clients.matchAll({ type: "window" });
    if (!page) return self.clients.openWindow(instance ? "/#s=" + encodeURIComponent(instance) : "/");
    if (instance) page.postMessage({ open: instance });
    return page.focus();
  };
  e.waitUntil(show());
});
