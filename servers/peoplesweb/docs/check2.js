const { chromium } = require('playwright');
(async () => {
  const b = await chromium.launch(); const p = await b.newPage(); const errs = [];
  // No font of Google: where it answers slowly, a page is not idle for 30 s (2026-12-29); no text or count here depends on it.
  await p.route(/^https:\/\/fonts\.(googleapis|gstatic)\.com\//, r => r.abort());
  p.on('pageerror', e => errs.push(e.message));
  const base = process.argv[2];
  await p.goto(base + '/index.html', {waitUntil:'networkidle'}); await p.waitForTimeout(3000);
  console.log('globe nodes', await p.evaluate(() => document.querySelectorAll('#graph *').length));
  await p.goto(base + '/index.html#contracts', {waitUntil:'networkidle'}); await p.waitForTimeout(1500);
  console.log('shelves apps', await p.evaluate(() => document.querySelectorAll('#shelves .app').length));
  const ids = await p.evaluate(() => [...document.querySelectorAll('#shelves .app')].map(a=>a.dataset.id));
  for (const c of ids.filter(i => /groups|friendship|chess/i.test(i)).slice(0,3)) {
    await p.goto(base + '/index.html#' + c, {waitUntil:'networkidle'}); await p.waitForTimeout(1200);
    const r = await p.evaluate(() => ({bi: [...document.querySelectorAll('#view ol.cl b > i')].slice(0,2).map(e=>e.textContent), acts: [...document.querySelectorAll('#view ol.cl b')].filter(e=>!e.querySelector('i')).slice(0,3).map(e=>e.textContent)}));
    console.log(c, JSON.stringify(r));
  }
  await p.goto(base + '/index.html#papers', {waitUntil:'networkidle'}); await p.waitForTimeout(1000);
  const pt = await p.evaluate(() => document.body.innerText);
  console.log('papers GUI', pt.includes('The Grassroots UI Layer'));
  console.log('errors', errs.length, errs.slice(0,5).join(' | '));
  await b.close();
})();
