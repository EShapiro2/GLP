// The site's English text, unit by unit, for its translators (web/nav.js, Udi, 2026-12-04: the site in seven
// languages).  Run against a build served at BASE (python3 -m http.server in build/www):
//   node tools/lang_strings.js http://localhost:8765 > web/lang/strings.json
// It opens each page with ?i18n=collect, presses the buttons that change what a page shows, and prints every
// unit of text nav.js gathered, with the pages it is on, as a JSON array in the order first seen.  A language's
// file, web/lang/<code>.json, maps each of these English units to its translation.
const { chromium } = require('playwright');
const BASE = (process.argv[2] || 'http://localhost:8765').replace(/\/$/, '');
const PAGES = [['index.html', ''], ['index.html', '#contracts'], ['index.html', '#papers'], ['index.html', '#projects'],
  ['index.html', '#Friendship'], ['index.html', '#Chess'], ['how.html', ''], ['feedback.html', ''], ['app.html', '&c=gsg']];
(async () => {
  const browser = await chromium.launch();
  const seen = new Map();
  for (const [page, rest] of PAGES) {
    const p = await browser.newPage({ viewport: { width: 1200, height: 900 } });
    const hash = rest.startsWith('#') ? rest : '', more = rest.startsWith('&') ? rest : '';
    await p.goto(BASE + '/' + page + '?i18n=collect' + more + hash, { waitUntil: 'load' });
    await p.waitForTimeout(1500);
    // Buttons that change the page's text: how.html's figures, a contract page's "Under the hood" and its views.
    const contractPage = page === 'index.html' && hash.length > 1 && !/^#(contracts|papers|projects)$/.test(hash);
    const sel = page === 'how.html' ? 'main button' : contractPage ? '#view button' : '';
    if (sel) for (const b of await p.$$(sel)) { try { await b.click({ timeout: 1000 }); await p.waitForTimeout(250); } catch (e) {} }
    const units = await p.evaluate(() => [...(window.I18N_UNITS || [])]);
    const name = page + hash;
    for (const u of units) { if (!seen.has(u)) seen.set(u, []); if (!seen.get(u).includes(name)) seen.get(u).push(name); }
    await p.close();
  }
  await browser.close();
  process.stdout.write(JSON.stringify([...seen].map(([en, pages]) => ({ en, pages })), null, 1) + '\n');
})();
