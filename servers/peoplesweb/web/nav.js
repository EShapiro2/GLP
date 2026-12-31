// The site's one menu bar, the same on every page (Udi, 2026-11-12, to GSA
// #5): the site's name, The Grassroots Sphere, the five tabs --- Home, Contracts, Papers, Projects
// and How it works --- and the search.  A page holds <header id="bar"
// data-tab="..."> and loads this file after it; data-tab names the tab the
// page is under, and setTab(name) changes it, as index.html does when it
// shows another of its tabs.  The first four tabs are parts of index.html,
// which shows each by the address after the #.  On a page other than
// index.html the search opens the contracts that match, on index.html
// (data-search), which reads what is typed itself.  The addresses are
// relative, so the bar works at the site's root and on the test site, under
// /next, which the bar marks as such.
(function(){
  const TABS = [['home', 'Home', './'], ['contracts', 'Contracts', './#contracts'], ['papers', 'Papers', './#papers'],
                ['projects', 'Projects', './#projects'], ['how', 'How it works', 'how.html'], ['feedback', 'Feedback', 'feedback.html']];
  const TEST = /\/next\//.test(location.pathname);
  // A site below the root, the Villagers Sphere at /villagers or the Childhood Sphere at /childhood, is named in the bar
  // by its sphere's name, which tools/build.py writes into OWN from its SUBSITES (Udi, 2026-11-29).
  const OWN = '', VILL = '';
  document.head.insertAdjacentHTML('beforeend', `<style>
#bar{position:sticky;top:0;z-index:10;background:rgba(245,245,247,.82);-webkit-backdrop-filter:saturate(180%) blur(18px);backdrop-filter:saturate(180%) blur(18px);border-bottom:1px solid rgba(0,0,0,.06);font:15px/1.5 Inter,-apple-system,BlinkMacSystemFont,"Segoe UI",sans-serif}
.bar-in{max-width:1120px;margin:0 auto;padding:8px 24px;display:flex;align-items:center;gap:6px 18px}
.bar-logo{font-weight:700;font-size:16px;letter-spacing:-.01em;display:flex;align-items:center;gap:9px;color:#1d1d1f;white-space:nowrap;text-decoration:none}
.bar-logo .mark{width:26px;height:26px;border-radius:8px;background:conic-gradient(from 200deg,#4f7bd9,#2bb3a0,#9b7bd4,#f0b54a,#4f7bd9);flex:none}
.bar-logo .test{font-size:11px;font-weight:700;letter-spacing:.06em;text-transform:uppercase;color:#a35b00;background:#fff7e8;border:1px solid #f3d39a;border-radius:6px;padding:1px 6px}
.bar-tabs{display:flex;gap:2px;margin-left:8px}
.bar-tabs a{padding:6px 12px;border-radius:999px;font-size:14.5px;font-weight:500;color:#6e6e73;white-space:nowrap;text-decoration:none}
.bar-tabs a:hover{color:#1d1d1f;background:rgba(118,118,128,.1)}
.bar-tabs a.on{color:#1d1d1f;font-weight:600;background:rgba(118,118,128,.16)}
.bar-search{position:relative}.bar-lang[hidden]+.bar-search{margin-left:auto}
.bar-lang{margin-left:auto;font:inherit;font-size:13.5px;color:#3a3a3c;background:rgba(118,118,128,.12);border:none;border-radius:10px;padding:7px 8px;cursor:pointer}
[dir=rtl] .bar-tabs{margin-left:0;margin-right:8px}[dir=rtl] .bar-lang{margin-left:0;margin-right:auto}
[dir=rtl] .bar-search input{padding:8px 32px 8px 12px}[dir=rtl] .bar-search svg{left:auto;right:10px}
.bar-search input{width:min(220px,40vw);padding:8px 12px 8px 32px;border:none;border-radius:10px;background:rgba(118,118,128,.12);font:inherit;font-size:14px;outline:none}
.bar-search input:focus{background:#fff;box-shadow:0 0 0 3px rgba(10,122,255,.25)}
.bar-search svg{position:absolute;left:10px;top:50%;transform:translateY(-50%);opacity:.5}
@media (max-width:900px){.bar-in{flex-wrap:wrap;padding:8px 16px}.bar-logo{font-size:14.5px}
  .bar-tabs{order:3;width:100%;margin:0 -6px;overflow-x:auto;scrollbar-width:none}.bar-tabs::-webkit-scrollbar{display:none}
  .bar-tabs a{padding:5px 10px;font-size:14px}.bar-search{flex:1 1 60px;max-width:150px;min-width:60px}.bar-search input{width:100%}
  .bar-lang{width:52px;font-size:12.5px;padding:6px 4px;flex:0 0 auto;margin-right:6px}[dir=rtl] .bar-lang{margin-right:auto;margin-left:6px}}
@media (max-width:480px){.bar-tabs{justify-content:space-between;flex-wrap:wrap;gap:0;margin:0 -4px;width:calc(100% + 8px);overflow:visible}.bar-tabs a{padding:5px 4px;font-size:12px;letter-spacing:-.01em}}
@media (max-width:380px){.bar-tabs{justify-content:center;gap:2px 6px}.bar-logo{font-size:13.5px}.bar-lang{width:46px;margin-right:4px}.bar-search{min-width:50px}.bar-in{column-gap:10px}}
</style>`);
  // The site in the reader's language (Udi, 2026-12-04, to the coordinator: the site and each contract in seven
  // languages, Hebrew and Arabic right to left).  The language is ?lang= or the reader's last choice, English
  // where there is none; lang/<code>.json maps the site's English text to that language, and a text it has
  // no line for stays English.  A unit of text is an element that holds only text and inline elements, taken
  // with its markup as one line, its English normalised (runs of space made one, the ends trimmed); a text
  // between block elements is a unit by itself; placeholder, title, aria-label and alt are units too.  What
  // is under [data-notr] is not the site's own text (a contract's text, a paper's title, a name) and is left
  // as it is.  ?i18n=collect gathers every unit a page shows into window.I18N_UNITS, from which
  // tools/lang_strings.js writes lang/strings.json, the list a language's translator works from.
  const LANGS = [['en', 'English'], ['zh', '中文'], ['hi', 'हिन्दी'], ['es', 'Español'], ['ar', 'العربية'], ['fr', 'Français'], ['he', 'עברית']];
  // The languages that have a translation, lang/<code>.json, which tools/build.py writes here; with none the choice of a language is not shown.
  const DONE = [];
  const RTL = {ar: 1, he: 1};
  const qs = new URLSearchParams(location.search);
  let LANG = qs.get('lang') || '';
  try { if (LANG) localStorage.setItem('lang', LANG); else LANG = localStorage.getItem('lang') || ''; } catch (e) {}
  if (!DONE.includes(LANG)) LANG = 'en';
  const COLLECT = qs.get('i18n') === 'collect';
  let TR = null;
  if (LANG !== 'en') {
    try { const x = new XMLHttpRequest(); x.open('GET', 'lang/' + LANG + '.json', false); x.send();
      if (x.status === 200) TR = JSON.parse(x.responseText); } catch (e) {}
    document.documentElement.lang = LANG;
    if (RTL[LANG]) document.documentElement.dir = 'rtl';
  }
  window.LANG = LANG;
  // T(english, {name: value}) is the same lookup for a text a page's script writes, its values put in after.
  const UNITS = window.I18N_UNITS = new Set();
  window.T = (s, v) => { if (COLLECT) UNITS.add(s); let t = (TR && TR[s]) || s;
    if (v) t = t.replace(/\{(\w+)\}/g, (m, k) => k in v ? v[k] : m); return t; };
  if (TR || COLLECT) {
    const INLINE = /^(B|I|EM|STRONG|A|SPAN|CODE|BR|SUP|SUB|SMALL|U|S|TEMPLATE|KBD|ABBR|MARK|IMG)$/;
    const SKIP = 'script,style,svg,code,pre,textarea,select,option,[data-notr]';
    const norm = s => s.replace(/\s+/g, ' ').trim();
    const word = s => { const t = s.replace(/<[^>]*>/g, '').trim(); return t.length > 1 && /\p{L}/u.test(t); };
    const own = el => [...el.childNodes].some(n => n.nodeType === 3 && n.data.trim());
    const tr = k => { if (!word(k)) return null; if (COLLECT) UNITS.add(k); return TR && TR[k] || null; };
    const leaf = el => [...el.childNodes].every(n => n.nodeType === 3 || n.nodeType === 8 || (n.nodeType === 1 && INLINE.test(n.tagName) && !n.matches(SKIP) && leaf(n)));
    const attrs = el => { for (const a of ['placeholder', 'title', 'aria-label', 'alt']) { const v = el.getAttribute(a);
      if (v && !el['_tr_' + a]) { const t = tr(norm(v)); if (t) { el.setAttribute(a, t); el['_tr_' + a] = 1; } } } };
    const walk = el => {
      if (el.nodeType !== 1 || el.matches(SKIP) || el.closest(SKIP)) return;
      attrs(el);
      if (el._tr !== undefined && el.innerHTML === el._tr) return;
      if (own(el) && leaf(el)) {
        el.querySelectorAll('*').forEach(attrs);
        const t = tr(norm(el.innerHTML));
        if (t) { el.innerHTML = t; el._tr = el.innerHTML; }
        return; }
      for (const n of [...el.childNodes]) {
        if (n.nodeType === 1) walk(n);
        else if (n.nodeType === 3 && n.data.trim() && n._tr !== n.data) {
          const t = tr(norm(n.data));
          if (t) { n.data = n.data.replace(/\S[\s\S]*\S|\S/, t); n._tr = n.data; } } } };
    const run = root => walk(root || document.body);
    new MutationObserver(ms => { for (const m of ms) {
      const t = m.target.nodeType === 1 ? m.target : m.target.parentElement;
      if (!t) continue;
      let u = t; while (u.parentElement && u.parentElement !== document.body && leaf(u.parentElement)) u = u.parentElement;
      walk(u); } })
      .observe(document.documentElement, {childList: true, subtree: true, characterData: true});
    if (document.title) { const t = tr(norm(document.title)); if (t) document.title = t; }
    window.I18N_RUN = run;
  }
  const bar = document.getElementById('bar');
  bar.insertAdjacentHTML('afterbegin', `<div class="bar-in">
  <a class="bar-logo" href="./" data-t="home"><span class="mark"></span><span>${OWN || 'The Grassroots Sphere'}</span>${TEST ? '<span class="test" title="The test site: what it shows is not yet on the live site">Test</span>' : ''}${VILL ? `<span class="test" title="The contracts and the paper of ${VILL} alone">${VILL}</span>` : ''}</a>
  <nav class="bar-tabs">${TABS.map(([t, name, href]) => `<a href="${href}" data-t="${t}">${name}</a>`).join('')}</nav>
  <select class="bar-lang" aria-label="Language" data-notr${DONE.length ? '' : ' hidden'}>${LANGS.filter(([c]) => c === 'en' || DONE.includes(c)).map(([c, n]) => `<option value="${c}"${c === LANG ? ' selected' : ''}>${n}</option>`).join('')}</select>
  <div class="bar-search"><svg width="14" height="14" viewBox="0 0 24 24"><circle cx="10" cy="10" r="7" stroke="#000" stroke-width="2.4" fill="none"/><path d="M15.5 15.5L21 21" stroke="#000" stroke-width="2.4" stroke-linecap="round"/></svg><input id="q" placeholder="Search contracts" autocomplete="off" aria-label="Search contracts"></div>
</div>`);
  bar.querySelector('.bar-lang').addEventListener('change', e => {
    try { localStorage.setItem('lang', e.target.value); } catch (x) {}
    const u = new URL(location.href); u.searchParams.set('lang', e.target.value); location.href = u.href; });
  window.setTab = t => bar.querySelectorAll('.bar-tabs a').forEach(a => {
    a.classList.toggle('on', a.dataset.t === t);
    if (a.dataset.t === t) a.setAttribute('aria-current', 'page'); else a.removeAttribute('aria-current'); });
  setTab(bar.dataset.tab || '');
  if (!('search' in bar.dataset))
    bar.querySelector('#q').addEventListener('keydown', e => {
      if (e.key === 'Enter' && e.target.value.trim()) location.href = './?q=' + encodeURIComponent(e.target.value.trim()) + '#contracts'; });
})();
