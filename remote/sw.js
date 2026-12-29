// XIDE remote: the page opens at once also when the computer does not answer;
// it says itself what is wrong, and connects when it can.
"use strict";
const CACHE = "xide-2";
// for a phone that never had the page
const OFFLINE = `<!DOCTYPE html><html><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width,initial-scale=1,viewport-fit=cover">
<title>XIDE</title><style>
html,body{margin:0;background:#07080b;color:#d6dbe4;font:15px/1.5 -apple-system,system-ui,sans-serif}
div{max-width:420px;margin:18vh auto 0;padding:0 24px;text-align:center}
h2{margin:0 0 12px}p{color:#8b94a3}b{color:#d6dbe4}
button{margin-top:18px;width:100%;padding:14px;border:0;border-radius:10px;font:600 16px system-ui;background:#1b1f27;color:#d6dbe4}
</style></head><body><div><h2>No answer from the computer</h2>
<p>XIDE has to be open there, its phone's side on (<b>C-c a R</b> then <b>c</b>), and Tailscale connected there and on this phone.</p>
<button onclick="location.reload()">Try again</button></div>
<script>setTimeout(()=>location.reload(),8000)</script></body></html>`;

self.addEventListener("install", e => {
  self.skipWaiting();
  e.waitUntil(caches.open(CACHE).then(c => fetch("./", {cache: "no-store"}).then(r => r.ok && c.put("./", r))).catch(() => {}));
});
self.addEventListener("activate", e => e.waitUntil(
  caches.keys().then(ks => Promise.all(ks.filter(k => k !== CACHE).map(k => caches.delete(k)))).then(() => self.clients.claim())));

self.addEventListener("fetch", e => {
  // only the page: what it asks for goes its own way
  if (e.request.mode === "navigate" && new URL(e.request.url).origin === location.origin) e.respondWith(page(e));
});

// The one it has, at once; XIDE's, for the next time.  (Once it is connected
// the page sees that it is an old one, and takes the new one itself.)  To
// wait for the network first can take minutes: a connection that died while
// the phone slept.
async function page(e) {
  const kept = await caches.match("./", {cacheName: CACHE});
  const net = fetch(e.request).then(async r => {
    if (!r.ok) return null;                 // 502: nothing listens behind Tailscale
    await (await caches.open(CACHE)).put("./", r.clone());
    return r;
  }).catch(() => null);
  e.waitUntil(net);
  return kept || (await net) || new Response(OFFLINE, {status: 503, headers: {"Content-Type": "text/html; charset=utf-8"}});
}
