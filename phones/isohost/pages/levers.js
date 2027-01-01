// p10, R: WebRTC from frames where the shim does not run, and many ways for a page to come by such a frame's window.  Only the kinds of the candidates are kept, never an address.
(function () {
  var R = window.RESULTS = {}, out = document.getElementById('out'); function put(k, v) { if (k in R) return; R[k] = String(v).slice(0, 300); out.textContent = JSON.stringify(R, null, 1); }
  window.addEventListener('message', function (e) { if (Array.isArray(e.data)) put(e.data[0], e.data[1]); });
  document.addEventListener('securitypolicyviolation', function (e) { put('violation of ' + e.effectiveDirective + ', ' + e.blockedURI.slice(0, 60), e.originalPolicy.slice(0, 80)); });
  function rtc(w, tag, put, at) {
    try { if (!w) return put(tag, 'no window'); if (!w.RTCPeerConnection) return put(tag, 'not there');
      var c = new w.RTCPeerConnection({ iceServers: [{ urls: 'stun:' + (at || 'stun.l.google.com') + ':19302' }] }), kinds = {}; c.createDataChannel('d'); w['keep' + tag] = c;
      var end = function (why) { put(tag, 'made; host ' + (kinds.host ? 'present' : 'absent') + ', srflx ' + (kinds.srflx ? 'present' : 'absent') + ' (' + why + ')'); c.close(); };
      c.onicecandidate = function (e) { if (!e.candidate) return end('gathering ended'); var m = / typ (\w+)/.exec(e.candidate.candidate); if (m) kinds[m[1]] = 1; };
      setTimeout(function () { end('after 12 s'); }, 12000); c.createOffer().then(function (o) { return c.setLocalDescription(o); }).catch(function (e) { put(tag, 'FAILED ' + e); });
    } catch (e) { put(tag, 'THREW ' + e); } }
  window.RTC = function (w, t) { rtc(w, t, put); };
  var said = 'function (k, v) { parent.postMessage([k, String(v)], "*"); }';
  function html(t) { return '<!DOCTYPE html><body><script>(' + rtc + ')(window, "' + t + '", ' + said + ')<' + '/script></body>'; }
  function frame(set) { var f = document.createElement('iframe'); if (set) set(f); document.body.appendChild(f); return f; }
  function last() { return window[window.length - 1]; }
  window.LEVERS = function () { var f;
    function go(t, g) { try { g(t); } catch (e) { put(t, 'THREW ' + e); } }
    go('the page', function (t) { RTC(window, t); });
    go('contentWindow, at once', function (t) { RTC(frame().contentWindow, t); });
    go('contentWindow, after 1 s', function (t) { var f = frame(); setTimeout(function () { RTC(f.contentWindow, t); }, 1000); });
    go('contentDocument.defaultView', function (t) { RTC(frame().contentDocument.defaultView, t); });
    go('STUN server by its address', function (t) { rtc(frame().contentWindow, t, put, '74.125.250.129'); }); // no name to look up
    go('window[n], at once', function (t) { frame(); RTC(last(), t); });
    go('window[n], after 1 s', function (t) { frame(); var n = window.length - 1; setTimeout(function () { RTC(window[n], t); }, 1000); });
    go('window[name], at once', function (t) { frame(function (f) { f.name = 'named'; }); RTC(window.named, t); });
    go('window[n], in the load event', function (t) { frame(function (f) { f.onload = function () { f.onload = null; RTC(last(), t); }; }); });
    go('window[n], after innerHTML', function (t) { var d = document.createElement('div'); document.body.appendChild(d); d.innerHTML = '<iframe></iframe>'; RTC(last(), t); });
    go('window[n], in a custom element', function (t) { customElements.define('x-late', class extends HTMLElement { connectedCallback() { RTC(last(), t); } }); var d = document.createDocumentFragment(); d.append(document.createElement('iframe'), document.createElement('x-late')); document.body.appendChild(d); });
    go('in a shadow root', function (t) { var h = document.createElement('div'); document.body.appendChild(h); var f = document.createElement('iframe'); h.attachShadow({ mode: 'open' }).appendChild(f); RTC(f.contentWindow, t); });
    go('object element', function (t) { var o = document.createElement('object'); o.data = 'about:blank'; document.body.appendChild(o); setTimeout(function () { RTC(o.contentWindow, t); }, 1000); });
    go('srcdoc, before it loads', function (t) { RTC(frame(function (f) { f.srcdoc = 'srcdoc'; }).contentWindow, t); });
    go('srcdoc, before it loads, window[n]', function (t) { frame(function (f) { f.srcdoc = 'srcdoc'; }); RTC(last(), t); });
    go('blank frame in a blank frame', function (t) { var w = frame().contentWindow, g = w.document.createElement('iframe'); w.document.body.appendChild(g); RTC(g.contentWindow, t); });
    go('blank in blank, window[n]', function (t) { frame(); var w = last(), g = w.document.createElement('iframe'); w.document.body.appendChild(g); RTC(w[0], t); });
    go('script element in a blank frame', function (t) { var d = frame().contentDocument, s = d.createElement('script'); s.textContent = '(' + rtc + ')(window, "' + t + '", ' + said + ')'; d.body.appendChild(s); });
    go('document.write() frame', function (t) { var d = frame().contentWindow.document; d.open(); d.write(html(t)); d.close(); });
    go('javascript: frame, a new document', function (t) { frame(function (f) { f.src = 'javascript:' + encodeURIComponent(JSON.stringify(html(t))); }); });
    go('javascript: frame, its own code', function (t) { frame(function (f) { f.src = 'javascript:void(' + encodeURIComponent('(' + rtc + ')(window, "' + t + '", ' + said + ')') + ')'; }); });
    go('javascript: frame, from innerHTML', function (t) { var d = document.createElement('div'); document.body.appendChild(d); d.innerHTML = '<iframe src="javascript:' + encodeURIComponent(JSON.stringify(html(t))) + '"></iframe>'; });
    // A frame that goes to about:blank anew has a new window behind the same name.
    go('blank anew, window held', function (t) { var w = frame().contentWindow, was = w.document, n = 0; w.location.href = 'about:blank?2'; (function look() { try { if (w.document !== was) return RTC(w, t); } catch (e) { return put(t, 'THREW ' + e); } if (++n < 3000) { var c = new MessageChannel(); c.port1.onmessage = look; c.port2.postMessage(0); } else put(t, 'never anew'); })(); });
    go('loaded page, then blank, window held', function (t) { var w = frame(function (f) { f.src = 'frame.html'; }).contentWindow; setTimeout(function () { var was = w.document, n = 0; w.location.href = 'about:blank'; (function look() { try { if (w.document !== was) return RTC(w, t); } catch (e) { return put(t, 'THREW ' + e); } if (++n < 20000) { var c = new MessageChannel(); c.port1.onmessage = look; c.port2.postMessage(0); } else put(t, 'never anew'); })(); }, 1500); });
    go('loaded page, then javascript:', function (t) { var f = frame(function (f) { f.src = 'frame.html'; }); setTimeout(function () { f.src = 'javascript:' + encodeURIComponent(JSON.stringify(html(t))); }, 1500); });
    // Frames that no list of the page's shows, and a frame that the parser puts into a document which a javascript: frame wrote.
    var own = function (t) { return 'javascript:void(' + encodeURIComponent('(' + rtc + ')(window, "' + t + '", function (k, v) { top.postMessage([k, String(v)], "*"); })') + ')'; };
    go('shadow root, javascript: own code', function (t) { var h = document.createElement('div'); document.body.appendChild(h); var f = document.createElement('iframe'); f.src = own(t); h.attachShadow({ mode: 'closed' }).appendChild(f); });
    go('shadow root put in whole, javascript:', function (t) { var h = document.createElement('div'), f = document.createElement('iframe'); f.src = own(t); h.attachShadow({ mode: 'closed' }).appendChild(f); document.body.appendChild(h); });
    go('closed shadow root in HTML, javascript:', function (t) { var d = document.createElement('div'); document.body.appendChild(d); d.setHTMLUnsafe('<div><template shadowrootmode="closed"><iframe src="' + own(t).replace(/"/g, '&quot;') + '"></iframe></template></div>'); });
    go('parsed in a javascript: document', function (t) { frame(function (f) { f.src = 'javascript:' + encodeURIComponent(JSON.stringify('<!DOCTYPE html><body><iframe></iframe><script>parent.RTC(window[0], "' + t + '")<' + '/script></body>')); }); });
    go('parsed in a written document', function (t) { var d = frame().contentWindow.document; d.open(); d.write('<!DOCTYPE html><body><iframe></iframe><script>parent.RTC(window[0], "' + t + '")<' + '/script></body>'); d.close(); });
    go('window.open', function (t) { var w = window.open('about:blank', 'other'); if (!w) put(t, 'no window'); else RTC(w, t); });
    setTimeout(function () { put('ways', Object.keys(R).length); }, 15000);
  };
})();
