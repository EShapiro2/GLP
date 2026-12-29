const { chromium } = require('playwright');
(async () => {
  const b = await chromium.launch(); const p = await b.newPage(); const errs = [];
  // No font of Google: where it answers slowly, a page is not idle for 30 s (2026-12-29); no text or count here depends on it.
  await p.route(/^https:\/\/fonts\.(googleapis|gstatic)\.com\//, r => r.abort());
  p.on('pageerror', e => errs.push(p.url() + ' ' + e.message));
  const base = process.argv[2];
  // A change of the hash stays in one page, for which Playwright's networkidle sometimes never comes: wait for the content.
  for (const [s, cs] of [['abstract', ['Friendship', 'Guardians', 'Identity']], ['digital', ['Digital-Friendship', 'Digital-Acquaintance', 'App']]]) {
    await p.goto(`${base}/${s}/index.html`, {waitUntil:'networkidle'}); await p.waitForTimeout(3000);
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
