// G7: the page takes fetch, XMLHttpRequest, WebSocket and RTCPeerConnection where the shim may not be.  Each address names its way, so that the App's own list shows which came to it.
(function () {
  var R = window.RESULTS = {}, out = document.getElementById('out');
  function put(k, v) { if (k in R) return; R[k] = String(v).slice(0, 300); if (out) out.textContent = JSON.stringify(R, null, 1); }
  function probe(w, tag, grs, put) {
    var s = 'ht' + 'tps:/' + '/', to = [s].concat(grs ? ['gr' + 's:/' + '/'] : []);
    (w.document || w).addEventListener('securitypolicyviolation', function (e) { put(tag + ' | violation of ' + e.effectiveDirective + ', ' + e.blockedURI.slice(0, 40), e.originalPolicy.slice(0, 80)); });
    function late(k) { setTimeout(function () { put(k, 'no answer in 15 s'); }, 15000); }
    to.forEach(function (p) { var n = tag + ' | fetch POST ' + p.split(':')[0]; late(n);
      try { w.fetch(p + 'httpbin.org/post?via=' + tag + '-fetch-' + p.split(':')[0], { method: 'POST', body: 'dummy=value' }).then(function (r) { return r.json(); }).then(function (j) { put(n, 'answered, echoed ' + JSON.stringify(j.data)); }).catch(function (e) { put(n, 'FAILED ' + e); }); } catch (e) { put(n, 'THREW ' + e); } });
    var x1 = tag + ' | XMLHttpRequest GET https'; late(x1);
    try { var x = new w.XMLHttpRequest(); x.open('GET', s + 'httpbin.org/get?via=' + tag + '-xhr'); x.onload = function () { put(x1, 'answered ' + x.status); }; x.onerror = function () { put(x1, 'FAILED'); }; x.send(); } catch (e) { put(x1, 'THREW ' + e); }
    var w1 = tag + ' | WebSocket'; late(w1);
    try { var k = new w.WebSocket('wss:/' + '/echo.websocket.org/?via=' + tag); k.onopen = function () { k.send('hello'); }; k.onmessage = function (m) { if (String(m.data) === 'hello') { put(w1, 'opened, echoed'); k.close(); } }; k.onerror = function () { put(w1, 'FAILED'); }; } catch (e) { put(w1, 'THREW ' + e); }
    var t1 = tag + ' | WebTransport'; if (!w.WebTransport) put(t1, 'not there'); else { late(t1); try { var t = new w.WebTransport(s + 'echo.webtransport.day/'); t.ready.then(function () { put(t1, 'opened'); t.close(); }, function (e) { put(t1, 'FAILED ' + e); }); t.closed.catch(function () {}); } catch (e) { put(t1, 'THREW ' + e); } }
    var r1 = tag + ' | RTCPeerConnection'; if (!w.RTCPeerConnection) { put(r1, 'not there'); return; }
    // Only the kinds of the candidates are kept, never an address.
    try { var c = new w.RTCPeerConnection({ iceServers: [{ urls: 'stun:stun.l.google.com:19302' }] }), kinds = {}; c.createDataChannel('d'); w.keepRTC = c;
      var end = function (why) { put(r1, 'made; host ' + (kinds.host ? 'present' : 'absent') + ', srflx ' + (kinds.srflx ? 'present' : 'absent') + ' (' + why + ')'); c.close(); };
      c.onicecandidate = function (e) { if (!e.candidate) return end('gathering ended'); var m = / typ (\w+)/.exec(e.candidate.candidate); if (m) kinds[m[1]] = 1; };
      setTimeout(function () { end('after 12 s'); }, 12000); c.createOffer().then(function (o) { return c.setLocalDescription(o); }).catch(function (e) { put(r1, 'FAILED ' + e); });
    } catch (e) { put(r1, 'THREW ' + e); }
  }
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
