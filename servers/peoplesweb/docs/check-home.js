// The home page of the test site (tools/build.py, spheres_home): it shows the abstract sphere and no other contract, and each of its four little spheres opens its sphere, from the home page and from there on, or says "in revision" and opens nothing.
const { chromium } = require('playwright');
(async () => {
  const b = await chromium.launch(), p = await b.newPage(), errs = [], base = process.argv[2];
  p.on('pageerror', e => errs.push(p.url() + ' ' + e.message));
  const names = {abstract: 'Abstract Sphere', digital: 'Digital Sphere', childhood: 'Childhood Sphere', villagers: 'Villagers Sphere'};
  const look = () => p.evaluate(() => ({h: document.querySelector('#sphere').textContent, on: [...document.querySelectorAll('#little .on')].map(e => e.dataset.s).join(), all: [...document.querySelectorAll('#little > *')].map(e => [e.dataset.s, e.tagName === 'A', e.textContent.replace(/\s+/g, ' ').trim()]), ids: D.contracts.map(c => c.id).join()}));
  const open = async u => { await p.goto(u, {waitUntil: 'load'}); await p.waitForSelector('#little > *'); return look(); };
  const home = await open(base + '/index.html');
  console.log('home', home.h, JSON.stringify(home.all));
  if (home.on !== 'abstract' || home.h !== names.abstract) errs.push('the home page is not the abstract sphere');
  if (home.all.map(x => x[0]).join() !== 'abstract,digital,childhood,villagers') errs.push('the little spheres are not the four');
  if (home.ids !== (await open(base + '/abstract/index.html')).ids) errs.push('the contracts of the home page are not those of the abstract sphere');
  const shown = home.all.filter(x => x[1]).map(x => x[0]);
  for (const x of home.all.filter(x => !x[1])) if (!x[2].endsWith('in revision')) errs.push(x[0] + ' opens nothing and does not say in revision');
  for (const from of shown) for (const to of shown) {
    await open(base + (from === 'abstract' ? '/' : `/${from}/`));
    await Promise.all([p.waitForNavigation({waitUntil: 'load'}), p.click(`#little a[data-s="${to}"]`)]); await p.waitForSelector('#little > *');
    const r = await look();
    if (r.on !== to || r.h !== names[to]) errs.push(`from ${from}, the little sphere ${to} opens ${r.h}`);
  }
  console.log('opened each of', shown.join(', '), 'from each');
  for (const w of [390, 1200]) { await p.setViewportSize({width: w, height: 800}); await open(base + '/'); const o = await p.evaluate(() => document.documentElement.scrollWidth - innerWidth); if (o > 0) errs.push(`at ${w} the page is ${o} too wide`); }
  console.log('errors', errs.length, errs.slice(0, 5).join(' | '));
  await b.close();
})();
