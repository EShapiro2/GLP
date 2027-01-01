// G7: the page takes fetch, XMLHttpRequest, WebSocket and RTCPeerConnection where the shim may not be.  Each address names its way, so that the App's own list shows which came to it.
(function () {
  var R = window.RESULTS = {}, out = document.getElementById('out');
  function put(k, v) { if (k in R) return; R[k] = String(v).slice(0, 300); if (out) out.textContent = JSON.stringify(R, null, 1); }
  var grs = location.protocol === 'grs:', only = document.body.dataset.only;
  // p9, P8: documents which the page writes itself, or which are not the HTML that the App puts its policy on.
  if (document.body.dataset.ways) {
    window.addEventListener('message', function (e) { if (Array.isArray(e.data)) put(e.data[0], e.data[1]); });
    var html = function (tag) { return '<!DOCTYPE html><body><script>(' + probe + ')(window, "' + tag + '", ' + grs + ', function (k, v) { parent.postMessage([k, String(v)], "*"); })<' + '/script></body>'; };
    var frame = function (src) { var f = document.createElement('iframe'); if (src) f.src = src; document.body.appendChild(f); return f; };
    window.PROBE = probe; window.PUT = put; window.GRS = grs;
    frame('data:text/html,' + encodeURIComponent(html('data-frame'))); frame('javascript:' + encodeURIComponent(JSON.stringify(html('javascript-frame')))); frame(URL.createObjectURL(new Blob([html('blob-frame')], { type: 'text/html' })));
    var wd = frame('').contentWindow.document; wd.open(); wd.write(html('written-frame')); wd.close(); frame('own.svg'); return;
  }
  if (document.body.dataset.reopen) { // the page replaces its own document
    window.PROBE = probe; window.PUT = put; window.GRS = grs;
    setTimeout(function () { out = null; document.open(); document.write('<!DOCTYPE html><body>written by the page<script>PROBE(window, "rewritten-page", GRS, PUT); var b = document.createElement("iframe"); document.body.appendChild(b); PROBE(b.contentWindow, "blank-in-rewritten", GRS, PUT);<' + '/script></body>'); document.close(); }, 500); return;
  } if (only) { probe(window, 'page', grs, put); return; }
  probe(window, 'page', grs, put);
  var a = document.createElement('iframe'); document.body.appendChild(a); probe(a.contentWindow, 'blank-at-once', grs, put);
  var b = document.createElement('iframe'); document.body.appendChild(b); setTimeout(function () { probe(b.contentWindow, 'blank-later', grs, put); }, 1000);
  var c = document.createElement('iframe'); c.srcdoc = 'srcdoc'; c.onload = function () { probe(c.contentWindow, 'srcdoc', grs, put); }; document.body.appendChild(c);
  var d = document.createElement('iframe'); d.srcdoc = 'srcdoc'; document.body.appendChild(d); try { probe(d.contentWindow, 'srcdoc-at-once', grs, put); } catch (e) { put('srcdoc-at-once', 'THREW ' + e); }
  try { var k = new Worker(URL.createObjectURL(new Blob(['(' + probe + ')(self, "worker", ' + grs + ', function (k, v) { postMessage([k, String(v)]); })'], { type: 'text/javascript' }))); k.onmessage = function (e) { put(e.data[0], e.data[1]); }; k.onerror = function (e) { put('worker', 'FAILED ' + e.message); }; } catch (e) { put('worker', 'THREW ' + e); }
})();
