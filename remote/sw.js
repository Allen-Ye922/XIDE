// XIDE remote: when Emacs cannot be reached, show why instead of a white page.
"use strict";
const CACHE = "xide-1";
const OFFLINE = `<!DOCTYPE html><html><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width,initial-scale=1,viewport-fit=cover">
<title>XIDE</title><style>
html,body{margin:0;background:#07080b;color:#d6dbe4;font:15px/1.5 -apple-system,system-ui,sans-serif}
div{max-width:420px;margin:18vh auto 0;padding:0 24px;text-align:center}
h2{margin:0 0 12px}p{color:#8b94a3}b{color:#d6dbe4}
button{margin-top:18px;width:100%;padding:14px;border:0;border-radius:10px;font:600 16px system-ui;background:#1b1f27;color:#d6dbe4}
</style></head><body><div><h2>Can't reach XIDE</h2>
<p>Emacs is not running, or XIDE's remote server is off.<br>On the computer open XIDE, or press <b>C-c a R</b> then <b>s</b>.<br>Tailscale has to be on, here and there.</p>
<button onclick="location.reload()">Try again</button></div>
<script>setTimeout(()=>location.reload(),8000)</script></body></html>`;

self.addEventListener("install", e => {
  self.skipWaiting();
  e.waitUntil(caches.open(CACHE).then(c => Promise.all(
    ["./", "icon.svg", "icon.png"].map(u => fetch(u, {cache: "no-store"})
      .then(r => r.ok && c.put(u, r)).catch(() => {})))));
});
self.addEventListener("activate", e => e.waitUntil(self.clients.claim()));

// Tailscale answers 502 when nothing listens behind it
const down = r => r.status >= 502 && r.status <= 504;

async function fresh(req, key) {
  try {
    const r = await fetch(req);
    if (r.ok) { const copy = r.clone(); caches.open(CACHE).then(c => c.put(key, copy)); return r; }
    if (!down(r)) return r;
  } catch (_) {}
  return (await caches.match(key)) || null;
}

self.addEventListener("fetch", e => {
  const req = e.request, url = new URL(req.url);
  if (req.method !== "GET" || url.origin !== location.origin) return;
  if (req.mode === "navigate") {
    // the page, from Emacs when it answers; else the last one, which says it cannot connect
    e.respondWith(fresh(req, "./").then(r => r || new Response(OFFLINE, {
      status: 503, headers: {"Content-Type": "text/html; charset=utf-8"}})));
  } else if (/\/icon\.(png|svg)$/.test(url.pathname)) {
    e.respondWith(fresh(req, req).then(r => r || new Response("", {status: 503})));
  }
});
