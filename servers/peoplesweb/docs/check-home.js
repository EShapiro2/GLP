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
  for (const w of [390, 1200]) { await p.setViewportSize({width: w, height: 800}); await open(base + '/'); const o = await p.evaluate(() => document.documentElement.scrollWidth - innerWidth); if (o > 0) errs.push(`at ${w} the page is ${o} too wide`);
    // The QR code is on the line of the little spheres, right of them, in their size (Udi, 2026-12-31).
    const [q, ...ss] = await p.evaluate(() => [document.querySelector('.qr img'), ...document.querySelectorAll('#little svg')].map(e => { const r = e.getBoundingClientRect(); return [r.width, r.height, r.top, r.left, r.right].map(Math.round); }));
    if (ss.some(x => x[0] !== q[0] || x[1] !== q[1] || x[2] !== q[2] || x[4] > q[3])) errs.push(`at ${w} the QR code is not in the line and the size of the little spheres: ${JSON.stringify([q, ...ss])}`); }
  // The home keeps the site's name and address; a link to a contract of the site before the spheres opens it where it is; no choice of language without a translation, no button of an app that the site has not.
  await open(base + '/');
  const m = await p.evaluate(() => ({t: document.title, bar: document.querySelector('.bar-logo').textContent, og: ['title', 'site_name', 'url', 'image'].map(k => document.querySelector(`meta[property="og:${k}"]`).content).join(' '), lang: !!document.querySelector('.bar-lang').offsetParent, codes: document.querySelectorAll(".bar-lang option").length > 1, moved: DATA.moved}));
  if (m.t !== 'The Grassroots Sphere' || !m.bar.startsWith('The Grassroots Sphere') || m.og !== 'The Grassroots Sphere The Grassroots Sphere https://peoplesweb.org/ https://peoplesweb.org/og.jpg') errs.push('the home page has another name or address: ' + JSON.stringify([m.t, m.bar, m.og]));
  if (m.lang !== m.codes) errs.push('the choice of a language does not follow the translations');
  const old = Object.entries(m.moved).filter(([, [s]]) => !s || shown.includes(s)), ids = {'': home.ids};
  for (const [id, [s, to]] of old) { ids[s] ??= (await open(base + `/${s}/`)).ids; if (!ids[s].split(',').includes(to)) errs.push(`the old link #${id} goes to ${s} ${to}, which is not there`); }
  for (const from of ['/', '/abstract/']) for (const [id, [s, to, line]] of old.filter(x => (from === '/' ? ['Rendezvous', 'Knowledge', 'Forwarding', 'Children', 'Secure-Friendship'] : ['Rendezvous', 'Knowledge']).includes(x[0]))) {
    await p.goto('about:blank'); await p.goto(base + from + '#' + id, {waitUntil: 'load'});
    try { await p.waitForFunction(([s, to]) => location.hash === '#' + to && (!s || location.pathname.endsWith(`/${s}/`)) && document.querySelector('#view h1'), [s, to], {timeout: 5000}); } catch (e) { errs.push(`the old link ${from}#${id} opens ${p.url()}`); continue; }
    if (line && (await p.textContent('.movedline').catch(() => '')) !== line) errs.push(`${id}: the page does not say where it went`);
  }
  console.log('old links', old.length);
  await p.goto(base + '/how.html', {waitUntil: 'load'});
  const app = await p.evaluate(() => { const a = document.querySelector('#demo'); return a ? a.getAttribute('href') : ''; });
  if (app && !(await (await p.request.get(base + '/data.js')).text()).includes('"live": true')) errs.push('How it works opens an app that the site has not');
  console.log('errors', errs.length, errs.slice(0, 5).join(' | '));
  await b.close();
})();
