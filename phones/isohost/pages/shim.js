// p8's shim: put into every frame at document start.  It hands fetch, XMLHttpRequest, sendBeacon and form submission to the App, with their bodies, and refuses WebSocket and RTCPeerConnection.
(function () {
  if (window.__grsShim) return;
  var ios = !!(window.webkit && webkit.messageHandlers && webkit.messageHandlers.grs), port = ios ? webkit.messageHandlers.grs : window.grsApp; if (!port) return;
  var waiting = {}, last = 0, R = Request, Rs = Response, native = window.fetch, def = Object.defineProperty;
  if (!ios) port.addEventListener('message', function (e) { var j = JSON.parse(e.data), f = waiting[j.id]; delete waiting[j.id]; if (f) f(j); });
  function app(o) { if (ios) return port.postMessage(o); return new Promise(function (ok) { o.id = ++last; waiting[o.id] = ok; port.postMessage(JSON.stringify(o)); }); }
  function note(what, url) { try { app({ kind: 'note', what: what, url: String(url) }); } catch (e) {} }
  function real(u) { return new URL(u, document.baseURI).href.replace(/^grs:/, 'https:'); }
  function seen(u) { return ios ? u.replace(/^https:/, 'grs:') : u; }
  function web(u) { return /^https?:/.test(u); }
  function b64(b) { var a = new Uint8Array(b), s = ''; for (var i = 0; i < a.length; i += 32768) s += String.fromCharCode.apply(null, a.subarray(i, i + 32768)); return btoa(s); }
  function bytes(s) { var t = atob(s || ''), a = new Uint8Array(t.length); for (var i = 0; i < t.length; i++) a[i] = t.charCodeAt(i); return a; }
  // One request, made from a Request so that the browser itself turns any body into bytes.
  function ask(kind, via, url, rq, headers) {
    var h = {}; rq.headers.forEach(function (v, k) { h[k] = v; }); for (var k in headers || {}) h[k] = headers[k];
    return rq.arrayBuffer().then(function (b) { return app({ kind: kind, via: via, url: url, method: rq.method, headers: h, body: b.byteLength || (rq.method !== 'GET' && rq.method !== 'HEAD') ? b64(b) : null, mode: rq.mode, credentials: rq.credentials, agent: navigator.userAgent, page: location.href }); });
  }
  var shimFetch = window.fetch = function fetch(input, init) {
    var rq, url; try { rq = new R(input, init); url = real(rq.url); } catch (e) { return Promise.reject(e); }
    if (!web(url)) return native.call(window, input, init);
    var sig = rq.signal, asked = ask('fetch', 'fetch', url, rq).then(function (j) {
      if (!j || !j.status) throw new TypeError('Failed to fetch: ' + (j && j.error));
      var r = new Rs([101, 204, 205, 304].indexOf(j.status) >= 0 ? null : bytes(j.body), { status: j.status, statusText: j.why || '', headers: j.headers });
      def(r, 'url', { value: seen(j.url || url) }); return r;
    });
    return Promise.race([asked, new Promise(function (_, no) { if (sig && sig.aborted) no(sig.reason); else if (sig) sig.addEventListener('abort', function () { no(sig.reason); }); })]);
  };
  var X = XMLHttpRequest.prototype, open = X.open, send = X.send, set = X.setRequestHeader, abort = X.abort, state = new WeakMap();
  var props = ['readyState', 'status', 'statusText', 'response', 'responseText', 'responseXML', 'responseURL', 'getResponseHeader', 'getAllResponseHeaders'];
  X.open = function (m, u, a) {
    var url = real(u); props.forEach(function (p) { delete this[p]; }, this); state.delete(this);
    if (web(url) && a === false) note('synchronous XMLHttpRequest, left to the web view', url); // an answer of the App's comes later, never at once
    else if (web(url)) state.set(this, { method: m, url: url, headers: {} });
    var args = [].slice.call(arguments); if (web(url)) args[1] = seen(url); return open.apply(this, args);
  };
  X.setRequestHeader = function (k, v) { var s = state.get(this); if (s) s.headers[k] = s.headers[k] ? s.headers[k] + ', ' + v : String(v); return set.apply(this, arguments); };
  X.abort = function () { var s = state.get(this); if (s) { state.delete(this); if (s.sent) { def(this, 'readyState', { value: 4, configurable: true }); this.dispatchEvent(new Event('readystatechange')); this.dispatchEvent(new ProgressEvent('abort')); this.dispatchEvent(new ProgressEvent('loadend')); } } return abort.apply(this, arguments); };
  X.send = function (body) {
    var x = this, s = state.get(x); if (!s) return send.apply(x, arguments); s.sent = true;
    function put(k, v) { def(x, k, { value: v, configurable: true }); }
    function fire(t, n) { x.dispatchEvent(t === 'readystatechange' ? new Event(t) : new ProgressEvent(t, { lengthComputable: !!n, loaded: n || 0, total: n || 0 })); }
    function fail(t) { if (state.get(x) !== s) return; state.delete(x); put('readyState', 4); put('status', 0); fire('readystatechange'); fire(t); fire('loadend'); }
    if (x.timeout) setTimeout(function () { fail('timeout'); }, x.timeout);
    var get = /^(GET|HEAD)$/i.test(s.method); if (body && body.nodeType === 9) body = new XMLSerializer().serializeToString(body);
    var rq = new R(seen(s.url), { method: s.method, body: get || body == null ? undefined : body, credentials: x.withCredentials ? 'include' : 'same-origin' });
    fire('loadstart');
    ask('fetch', 'XMLHttpRequest', s.url, rq, s.headers).then(function (j) {
      if (state.get(x) !== s) return; if (!j || !j.status) return fail('error');
      var b = bytes(j.body), type = x.responseType, h = {}, mime = ''; for (var k in j.headers) { h[k.toLowerCase()] = j.headers[k]; } mime = h['content-type'] || '';
      put('status', j.status); put('statusText', j.why || ''); put('responseURL', seen(j.url || s.url));
      put('getResponseHeader', function (k) { k = String(k).toLowerCase(); return k in h ? h[k] : null; }); put('getAllResponseHeaders', function () { return Object.keys(h).map(function (k) { return k + ': ' + h[k] + '\r\n'; }).join(''); });
      put('readyState', 2); fire('readystatechange');
      var text = type === '' || type === 'text' || type === 'json' || type === 'document' ? new TextDecoder(((/charset="?([^";]+)/i.exec(mime) || [])[1]) || 'utf-8').decode(b) : null, out = text;
      if (type === 'json') { try { out = JSON.parse(text); } catch (e) { out = null; } } else if (type === 'arraybuffer') out = b.buffer; else if (type === 'blob') out = new Blob([b], { type: mime }); else if (type === 'document') out = new DOMParser().parseFromString(text, /xml/.test(mime) && !/html/.test(mime) ? 'text/xml' : 'text/html');
      put('response', out); if (type === '' || type === 'text') { put('responseText', text); if (/xml/.test(mime)) put('responseXML', new DOMParser().parseFromString(text, 'text/xml')); }
      put('readyState', 3); fire('readystatechange'); fire('progress', b.length); state.delete(x); put('readyState', 4); fire('readystatechange'); fire('load', b.length); fire('loadend', b.length);
    }, function () { fail('error'); });
  };
  if (navigator.sendBeacon) Navigator.prototype.sendBeacon = function (u, b) { var url = real(u); ask('fetch', 'sendBeacon', url, new R(seen(url), { method: 'POST', body: b == null ? '' : b, credentials: 'include', mode: 'no-cors' })); return true; };
  // A form's answer is a page: the App keeps it, and gives it when the web view then goes to its address.
  function form(f, by) {
    function at(n) { return by && by.getAttribute('form' + n) || f.getAttribute(n) || ''; }
    var method = at('method').toLowerCase() || 'get', url = real(at('action') || location.href), target = at('target'); if (!web(url) || method === 'dialog') return false;
    if (target && target !== '_self') { note('form to the target ' + target + ', left to the web view', url); return false; }
    var d = by ? new FormData(f, by) : new FormData(f), multi = /multipart/i.test(at('enctype'));
    if (method === 'get') { if (!ios) return false; var g = new URL(url); g.search = new URLSearchParams(d).toString(); location.href = seen(g.href); return true; }
    ask('form', 'form', url, new R(seen(url), { method: 'POST', body: multi ? d : new URLSearchParams(d), credentials: 'include' })).then(function (j) { if (j && j.status) location.href = seen(j.url); });
    return true;
  }
  var submit = HTMLFormElement.prototype.submit; HTMLFormElement.prototype.submit = function () { if (!form(this, null)) submit.call(this); };
  window.addEventListener('submit', function (e) { if (!e.defaultPrevented && form(e.target, e.submitter)) e.preventDefault(); });
  function Refused(url) { note('WebSocket refused', url); var w = new EventTarget(); w.url = String(url); w.readyState = 0; w.send = w.close = function () {}; setTimeout(function () { w.readyState = 3; ['error', 'close'].forEach(function (t) { var e = new Event(t); if (w['on' + t]) w['on' + t](e); w.dispatchEvent(e); }); }, 0); return w; }
  window.WebSocket = Refused; Refused.CONNECTING = 0; Refused.OPEN = 1; Refused.CLOSING = 2; Refused.CLOSED = 3;
  function NoRTC() { note('RTCPeerConnection refused', ''); throw new DOMException('refused by the App', 'NotSupportedError'); }
  if (window.RTCPeerConnection) window.RTCPeerConnection = NoRTC; if (window.webkitRTCPeerConnection) window.webkitRTCPeerConnection = NoRTC;
  // p10: a blank frame has no shim on Android.  Its parent takes WebRTC from it: when the page asks for the frame's window (getters), after the page's task (observer), or both, and as soon as the frame is put in (all).
  if (window.__grsFrames) { var how = window.__grsFrames, every = how === 'all', realms = new WeakSet();
    var bare = function (w) { try { if (!w || w === window) return; if (w.RTCPeerConnection && w.RTCPeerConnection !== NoRTC) { w.RTCPeerConnection = NoRTC; if (w.webkitRTCPeerConnection) w.webkitRTCPeerConnection = NoRTC; } keep(w); } catch (e) {} }; // another site's frame cannot be touched, and has the shim
    var roots = [], inside = function (r) { [].forEach.call(r.querySelectorAll('iframe,frame,object'), function (f) { bare(f.contentWindow); }); }; // a shadow root's frames have no number in the window
    var scan = function (w) { try { for (var i = 0; i < w.length; i++) bare(w[i]); } catch (e) {} roots = roots.filter(function (r) { var o = r.deref(); if (o && o.host.isConnected) inside(o); return o; }); };
    var keep = function (w) {
      if (realms.has(w.Node.prototype)) return; realms.add(w.Node.prototype);
      if (how !== 'observer') ['HTMLIFrameElement', 'HTMLFrameElement', 'HTMLObjectElement'].forEach(function (n) { ['contentWindow', 'contentDocument'].forEach(function (k) {
        var o = w[n] && w[n].prototype, d = o && Object.getOwnPropertyDescriptor(o, k); if (d) def(o, k, { configurable: true, enumerable: true, get: function () { var v = d.get.call(this); if (v) bare(k === 'contentWindow' ? v : v.defaultView); return v; } }); }); });
      if (how !== 'getters') new MutationObserver(function () { scan(w); }).observe(w.document, { childList: true, subtree: true });
      if (!every) return;
      var shadow = w.Element.prototype.attachShadow; w.Element.prototype.attachShadow = function () { var r = shadow.apply(this, arguments); roots.push(new WeakRef(r)); new MutationObserver(function () { inside(r); }).observe(r, { childList: true, subtree: true }); return r; };
      var loaded = function () { scan(w); }, hear = function () { w.document.addEventListener('load', loaded, true); }; hear();
      function after(o, k) { var d = o && Object.getOwnPropertyDescriptor(o, k); if (!d) return; var f = d.value || d.set, g = function () { var r = f.apply(this, arguments); if (k === 'open') hear(); scan(w); return r; }; if (d.value) d.value = g; else d.set = g; def(o, k, d); }
      [['Node', 'appendChild insertBefore replaceChild'], ['Element', 'append prepend replaceChildren before after replaceWith insertAdjacentElement insertAdjacentHTML setHTMLUnsafe moveBefore innerHTML outerHTML'], ['CharacterData', 'before after replaceWith'], ['Document', 'append prepend replaceChildren moveBefore open write writeln execCommand'], ['DocumentFragment', 'append prepend replaceChildren moveBefore'], ['ShadowRoot', 'innerHTML setHTMLUnsafe'], ['Range', 'insertNode surroundContents']].forEach(function (p) { p[1].split(' ').forEach(function (k) { after(w[p[0]] && w[p[0]].prototype, k); }); });
    }; keep(window); }
  // Under grs: the web view keeps no cookies.  document.cookie is answered at once, so the App is asked by a synchronous request.
  if (ios) { var held = '', when = -1e9;
    var cook = function (method, body) { var x = new XMLHttpRequest(); open.call(x, method, seen(self.origin.replace(/^https:/, 'grs:')) + '/.grs/cookie?path=' + encodeURIComponent(location.pathname || '/'), false); send.call(x, body); if (x.status === 200) held = x.responseText; when = performance.now(); };
    def(Document.prototype, 'cookie', { configurable: true, get: function () { if (performance.now() - when > 200) try { cook('GET', null); } catch (e) { note('document.cookie failed: ' + e, ''); when = performance.now(); } return held; }, set: function (v) { try { cook('POST', String(v)); } catch (e) { note('document.cookie failed: ' + e, ''); } } }); }
  // The mode shim-src, beyond what p8 asked for: the addresses that scripts give to elements are turned into grs: too.
  if (ios && window.__grsSrc) {
    var turn = function (v) { return typeof v === 'string' ? v.replace(/(^|[\s,"'(])https:\/\//g, '$1grs://') : v; };
    [['HTMLScriptElement', 'src'], ['HTMLImageElement', 'src'], ['HTMLImageElement', 'srcset'], ['HTMLSourceElement', 'src'], ['HTMLSourceElement', 'srcset'], ['HTMLMediaElement', 'src'], ['HTMLLinkElement', 'href'], ['HTMLIFrameElement', 'src'], ['Element', 'innerHTML'], ['Element', 'outerHTML']].forEach(function (p) {
      var o = window[p[0]].prototype, d = Object.getOwnPropertyDescriptor(o, p[1]); if (d && d.set) def(o, p[1], { configurable: true, enumerable: d.enumerable, get: d.get, set: function (v) { d.set.call(this, turn(v)); } }); });
    var attr = Element.prototype.setAttribute, adj = Element.prototype.insertAdjacentHTML;
    Element.prototype.setAttribute = function (n, v) { return attr.call(this, n, /^(src|srcset|href)$/i.test(n) && !/^a$/i.test(this.tagName) ? turn(v) : v); };
    Element.prototype.insertAdjacentHTML = function (w, v) { return adj.call(this, w, turn(v)); };
  }
  // For the record only: what the page could not load, and which of its scripts failed.
  window.addEventListener('error', function (e) { var t = e.target; if (t && t !== window && t.tagName) note('could not load ' + t.tagName, t.src || t.href || ''); else note('script error: ' + e.message, (e.filename || '') + ':' + e.lineno); }, true);
  window.addEventListener('unhandledrejection', function (e) { note('promise refused: ' + String(e.reason && e.reason.message || e.reason).slice(0, 200), ''); });
  document.addEventListener('securitypolicyviolation', function (e) { note('refused by the ' + (/^(sandbox[^;]*; )?connect-src ('none'|(grs: )?blob:)/.test(e.originalPolicy) ? 'App' : 'page') + '\'s own policy, ' + e.violatedDirective, e.blockedURI); });
  window.__grsShim = { fetch: shimFetch, open: X.open, WebSocket: window.WebSocket, RTC: NoRTC };
})();
