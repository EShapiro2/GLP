// The checks F4, F6 and F8, each answered in window.RESULTS within 8 s.
(function () {
  var R = window.RESULTS = {}, out = document.getElementById('out');
  function put(k, v) { if (k in R) return; R[k] = String(v); out.textContent = JSON.stringify(R, null, 1); }
  function late(k) { setTimeout(function () { put(k, 'no answer in 8 s'); }, 8000); }
  function get(k, u) { late(k); fetch(u).then(function (r) { return r.text().then(function (t) { put(k, r.status + ' ' + t.length + ' characters'); }); }).catch(function (e) { put(k, 'FAILED ' + e); }); }
  var https = 'ht' + 'tps:' + '/' + '/'; // built at run time, so that no rewriting of the text finds it
  put('image', document.getElementById('img').naturalWidth + ' wide at script time');
  get('F4 fetch own.json', 'own.json');
  get('F4 fetch https', https + 'httpbin.org/get?by=fetch');
  if (location.protocol === 'grs:') get('F4 fetch grs', 'grs:' + '/' + '/httpbin.org/get?by=grs');
  late('F4 XMLHttpRequest https');
  try { var x = new XMLHttpRequest(); x.open('GET', https + 'httpbin.org/get?by=xhr'); x.onload = function () { put('F4 XMLHttpRequest https', x.status + ' ' + x.responseText.length + ' characters'); }; x.onerror = function () { put('F4 XMLHttpRequest https', 'FAILED'); }; x.send(); } catch (e) { put('F4 XMLHttpRequest https', 'THREW ' + e); }
  late('F5 fetch POST');
  fetch((location.protocol === 'grs:' ? 'grs:' : 'ht' + 'tps:') + '/' + '/httpbin.org/post', { method: 'POST', body: 'dummy=value' }).then(function (r) { return r.json(); }).then(function (j) { put('F5 fetch POST', 'echoed data: ' + JSON.stringify(j.data) + ' form: ' + JSON.stringify(j.form)); }).catch(function (e) { put('F5 fetch POST', 'FAILED ' + e); });
  put('F6 origin', location.origin + ' / ' + self.origin);
  put('F6 secure context', window.isSecureContext);
  try { document.cookie = 'own=1'; put('F6 cookie', JSON.stringify(document.cookie)); } catch (e) { put('F6 cookie', 'THREW ' + e); }
  try { localStorage.setItem('own', 'kept'); put('F6 localStorage', localStorage.getItem('own')); } catch (e) { put('F6 localStorage', 'THREW ' + e); }
  put('F6 crypto.subtle', !!(window.crypto && crypto.subtle));
  late('F6 indexedDB');
  try { var q = indexedDB.open('own'); q.onsuccess = function () { put('F6 indexedDB', 'opened'); }; q.onerror = function () { put('F6 indexedDB', 'FAILED ' + q.error); }; } catch (e) { put('F6 indexedDB', 'THREW ' + e); }
  if (!navigator.serviceWorker) put('F6 service worker', 'navigator.serviceWorker is not there');
  else { late('F6 service worker'); navigator.serviceWorker.register('sw.js').then(function () { put('F6 service worker', 'registered'); }).catch(function (e) { put('F6 service worker', 'FAILED ' + e); }); }
  late('F8 WebSocket');
  try { var w = new WebSocket('wss:' + '/' + '/echo.websocket.org/'); w.onopen = function () { w.send('hello'); }; w.onmessage = function (m) { if (String(m.data) === 'hello') { put('F8 WebSocket', 'opened, echoed'); w.close(); } }; w.onerror = function () { put('F8 WebSocket', 'FAILED'); }; } catch (e) { put('F8 WebSocket', 'THREW ' + e); }
})();
