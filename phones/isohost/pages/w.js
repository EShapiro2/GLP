// p10: a worker with an address of its own: dedicated or service, by how the page starts it.
importScripts('probe.js');
(function () {
  var q = new URLSearchParams(location.search), tag = q.get('tag'), grs = location.protocol === 'grs:';
  function run(to) { probe(self, tag, grs, function (k, v) { to.postMessage([k, String(v)]); }); }
  if (self.registration && self.clients) {
    self.addEventListener('install', function () { self.skipWaiting(); }); self.addEventListener('activate', function (e) { e.waitUntil(self.clients.claim()); });
    self.addEventListener('message', function (e) { e.waitUntil(new Promise(function (ok) { setTimeout(ok, 16000); })); run(e.source); });
    self.addEventListener('fetch', function (e) { if (/through-sw/.test(e.request.url)) e.respondWith(fetch(e.request)); }); return; }
  run(self);
  if (q.get('nest')) try { var k = new Worker('w.js?tag=nested-in-address'); k.onmessage = function (e) { postMessage(e.data); }; k.onerror = function () { postMessage(['nested-in-address', 'FAILED']); }; } catch (e) { postMessage(['nested-in-address', 'THREW ' + e]); }
})();
