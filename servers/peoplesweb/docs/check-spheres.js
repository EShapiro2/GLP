const { chromium } = require('playwright');
// How long the globe's layout stops the page, and the arrows that cross a contract they do not join; more than 6 s is an error (it was 31 s on the digital sphere, 2026-12-29).
const drawn = async p => { const r = await p.evaluate(() => { const a = performance.now(); clearLayout(); layout(); return [Math.round(performance.now() - a), globeFaults()]; });
  console.log('globe drawn in', r[0], 'ms, faults', r[1].length, r[1].join('; ')); return r[0]; };
(async () => {
  const b = await chromium.launch(); const p = await b.newPage(); const errs = [];
  p.on('pageerror', e => errs.push(p.url() + ' ' + e.message));
  // A page of the site asks no other host for anything: it would wait for that host, and give it the visitor's address.
  p.on('request', r => /^https?:/.test(r.url()) && !r.url().startsWith(base) && errs.push('outside request ' + r.url()));
  const base = process.argv[2];
  // A change of the hash stays in one page, for which Playwright's networkidle sometimes never comes: wait for the content.
  for (const [s, cs] of [['abstract', ['Friendship', 'Guardians', 'Identity']], ['digital', ['Digital-Friendship', 'Digital-Acquaintance', 'App']], ['childhood', ['Childhood', 'Children', 'Warded-Groups']], ['villagers', ['Village-Governance', 'Care', 'Digital-Children']]]) {
    if (['childhood', 'villagers'].includes(s) && !(await p.request.get(`${base}/${s}/index.html`)).ok()) { console.log(s + ' is not shown'); continue; }
    await p.goto(`${base}/${s}/index.html`, {waitUntil:'networkidle'}); await p.waitForTimeout(3000); if (await drawn(p) > 6000) errs.push(s + ': the globe takes too long');
    const g = await p.evaluate(() => ({globe: document.querySelectorAll('#graph *').length, title: document.title, h2: document.querySelector('#sphere') && document.querySelector('#sphere').textContent, bar: document.querySelector('.bar-logo') && document.querySelector('.bar-logo').textContent}));
    await p.goto(`${base}/${s}/index.html#contracts`, {waitUntil:'load'}); await p.waitForSelector('#shelves .app', {state:'attached'}); await p.waitForTimeout(1500);
    const n = await p.evaluate(() => document.querySelectorAll('#shelves .app').length);
    console.log(s, JSON.stringify(g), 'contracts', n);
    for (const c of cs) {
      await p.goto(`${base}/${s}/index.html#${c}`, {waitUntil:'load'}); await p.waitForSelector('#cbox', {state:'attached'}); await p.waitForTimeout(1200);
      const r = await p.evaluate(() => ({cl: document.querySelectorAll('#view ol.cl li').length, pre: (document.querySelector('#cbox') || {}).innerText ? document.querySelector('#cbox').innerText.slice(0, 90) : null, prag: !!document.querySelector('#prag'), by: [...document.querySelectorAll('#view .box, #view .sec h3, #view h3')].map(e => e.textContent.trim()).slice(0, 8)}));
      let pt = '';
      if (r.prag) { await p.click('#prag summary'); await p.waitForTimeout(800); pt = await p.evaluate(() => document.querySelector('#prag .txt').textContent.slice(0, 60)); }
      console.log(' ', c, r.cl, JSON.stringify(r.pre), r.prag, JSON.stringify(pt), JSON.stringify(r.by));
    }
  }
  await p.goto(`${base}/digital/index.html#projects`, {waitUntil:'load'}); await p.waitForTimeout(1000);
  console.log('projects', JSON.stringify((await p.evaluate(() => document.querySelector('#tab-projects').innerText)).slice(0, 300)));
  console.log('errors', errs.length, errs.slice(0, 5).join(' | '));
  await b.close();
})();
