const { chromium } = require('playwright');
// How long the globe's layout stops the page, and the arrows that cross a contract they do not join; more than 6 s is an error (it was 31 s on the digital sphere, 2026-12-29).
const drawn = async p => { const r = await p.evaluate(() => { const a = performance.now(); clearLayout(); layout(); return [Math.round(performance.now() - a), globeFaults()]; });
  console.log('globe drawn in', r[0], 'ms, faults', r[1].length, r[1].join('; ')); return r[0]; };
(async () => {
  const b = await chromium.launch(); const p = await b.newPage(); const errs = [];
  p.on('pageerror', e => errs.push(e.message));
  // A page of the site asks no other host for anything: it would wait for that host, and give it the visitor's address.
  p.on('request', r => /^https?:/.test(r.url()) && !r.url().startsWith(base) && errs.push('outside request ' + r.url()));
  const base = process.argv[2];
  await p.goto(base + '/index.html', {waitUntil:'networkidle'}); await p.waitForTimeout(3000);
  if (await drawn(p) > 6000) errs.push('the globe takes too long');
  console.log('globe nodes', await p.evaluate(() => document.querySelectorAll('#graph *').length));
  // A change of the hash stays in one page, for which networkidle sometimes never comes: wait for the content.
  await p.goto(base + '/index.html#contracts', {waitUntil:'load'}); await p.waitForSelector('#shelves .app', {state:'attached'}); await p.waitForTimeout(1500);
  console.log('shelves apps', await p.evaluate(() => document.querySelectorAll('#shelves .app').length));
  const ids = await p.evaluate(() => [...document.querySelectorAll('#shelves .app')].map(a=>a.dataset.id));
  for (const c of ids.filter(i => /groups|friendship|chess/i.test(i)).slice(0,3)) {
    await p.goto(base + '/index.html#' + c, {waitUntil:'load'}); await p.waitForSelector('#cbox', {state:'attached'}); await p.waitForTimeout(1200);
    const r = await p.evaluate(() => ({bi: [...document.querySelectorAll('#view ol.cl b > i')].slice(0,2).map(e=>e.textContent), acts: [...document.querySelectorAll('#view ol.cl b')].filter(e=>!e.querySelector('i')).slice(0,3).map(e=>e.textContent)}));
    console.log(c, JSON.stringify(r));
  }
  await p.goto(base + '/index.html#papers', {waitUntil:'load'}); await p.waitForTimeout(1000);
  const pt = await p.evaluate(() => document.body.innerText);
  console.log('papers GUI', pt.includes('The Grassroots UI Layer'));
  console.log('errors', errs.length, errs.slice(0,5).join(' | '));
  await b.close();
})();
