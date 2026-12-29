// Prints, for each contract of the site at the address given, the stages of its record as its page shows them.
// NODE_PATH=$(npm root -g) node docs/records.js http://localhost:8765
const { chromium } = require('playwright');
(async () => {
  const b = await chromium.launch(), p = await b.newPage();
  // No font of Google: where it answers slowly, a page is not idle for 30 s (2026-12-29); no text or count here depends on it.
  await p.route(/^https:\/\/fonts\.(googleapis|gstatic)\.com\//, r => r.abort());
  await p.goto((process.argv[2] || 'http://localhost:8765') + '/index.html', { waitUntil: 'load' });
  await p.waitForTimeout(1500);
  const r = await p.evaluate(async () => {
    const o = {};
    for (const c of Object.values(C)) {
      location.hash = c.id;
      await new Promise(r => setTimeout(r, 25));
      o[c.id] = (document.querySelector('#view').innerText.match(/[✓■·✗✕] (Acts|Checked|Platform|Compiled|Running)/g) || []).join(' ');
    }
    return o;
  });
  for (const k of Object.keys(r).sort()) console.log(k, r[k]);
  await b.close();
})();
