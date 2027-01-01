(function () { var t = performance.timing, i = [].slice.call(document.images);
  return JSON.stringify({ href: location.href, title: document.title, secure: isSecureContext,
    load: t.loadEventEnd ? t.loadEventEnd - t.navigationStart : null, dom: t.domContentLoadedEventEnd ? t.domContentLoadedEventEnd - t.navigationStart : null,
    entries: performance.getEntriesByType('resource').map(function (e) { return [e.name.slice(0, 400), e.initiatorType, e.responseStatus === undefined ? null : e.responseStatus, e.decodedBodySize]; }),
    images: i.length, shown: i.filter(function (x) { return x.naturalWidth > 0; }).length, lazy: i.filter(function (x) { return !x.complete; }).length,
    sheets: document.styleSheets.length, frames: document.querySelectorAll('iframe').length, text: document.body ? document.body.innerText.length : 0, start: document.body ? document.body.innerText.slice(0, 700) : '', cookies: (function () { try { return document.cookie.split('; ').map(function (c) { return c.split('=')[0]; }); } catch (e) { return ['' + e]; } })(), results: window.RESULTS || null }); })()
