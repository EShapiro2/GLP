// The phone of an app that IVMAT's compiler prints, on the page app.html: what its program shows (screen/11 of app.glp.txt, by tools/site.glp.txt and bin/server.dart), and what the person taps.
// screen(Undertaken, Store, Buttons, Volitions, Declines, Refusals, Questions, Motions, Named, Words, Lists).
(function(){
const TITLES = {};                       // the title of an act, as the buttons of any phone showed it
const CONTRACT = {};                     // a contract's name in the program, as its text has it
const open = {};                         // the form that is open on each phone, the kind of a list, and the text shown
const st = p => (open[p] = open[p] || {tab: 0, form: null, text: 0, vals: {}});
const key = t => JSON.stringify(t);
const named = {};
const who = v => PERSONS.includes(v) ? cap(v) : named[v] || (/^agent-\d+$/.test(v) ? 'Agent ' + v.slice(6) : null);
function val(v, p){
  if (Array.isArray(v)) return v.map(x => val(x, p)).join(', ');
  if (v && typeof v === 'object') return v.f === 'bylaws' ? val(v.a[0], p) + ', any officer decides' : `${v.f.replace(/_/g, ' ')}(${v.a.filter(x => x !== 'none').map(x => val(x, p)).join(', ')})`;
  return who(v) || CONTRACT[v] || String(v);
}
const line = (ws, p) => ws.map(w => w.f === 'shown' ? `<b>${esc(val(w.a[0], p))}</b>` : esc(w.a[0])).join('').replace(/\s+([.,])/g, '$1');
const act = t => TITLES[t] || String(t).replace(/_\d+$/, '').replace(/_/g, ' ');
const tap = (p, v) => { if (ST.status.startsWith('stopped')) return; ST.status = 'working'; render();
  fetch(api('act'), {method: 'POST', body: JSON.stringify({person: p, value: v})}); };
const T = (f, ...a) => ({f, a});
const hash = async s => [...new Uint8Array(await crypto.subtle.digest('SHA-256', new TextEncoder().encode(s)))].map(b => b.toString(16).padStart(2, '0')).join('');
const TEXTS = ['message', 'group', 'ward', 'act', 'contract', 'text', 'name'];
const motionOf = (s, n) => s.motions.find(m => m.a[0] === n);
const motionWords = m => m.a[1].map(w => w.f === 'word' ? w.a[0] : '…').join('');
const shownFields = fs => fs.filter(f => f.a[1] !== 'key_pair');

function read(p){
  const v = ST.persons[p] || {}, a = v.screen && v.screen.a;
  if (!a) return {v, up: false};
  const [und, , buttons, vols, decs, refs, qs, motions, names, words, lists] = a;
  names.forEach(n => named[n.a[0]] = named[n.a[1]] = undefined);
  return {v, up: true, und: und === 'yes', buttons, vols, decs, refs, qs, motions, words, lists};
}
// A field: the agents near, those that there are, a name for the agent that the act creates, or a value by its type.
function field(f, id, p, s, vals){
  const [name, from, type] = f.a, v = vals[id], agents = ST.agents.filter(q => q !== p);
  const lab = `<label>${esc(from === 'met' ? type : name)}</label>`;
  const sel = (os, now) => `<select data-f="${id}">${os.map(([k, t]) => `<option value="${esc(k)}"${k === now ? ' selected' : ''}>${esc(t)}</option>`).join('')}</select>`;
  if (from === 'met' || from === 'agent') return lab + sel((from === 'agent' ? ST.agents : agents).map(q => [q, val(q, p)]), v);
  if (from === 'created') return lab + `<input data-f="${id}" placeholder="its name" value="${esc(v || '')}">`;
  if (type === 'motion'){
    const m = motionOf(s, v) || s.motions[0]; if (!m) return lab + '<i>no motion</i>';
    return lab + sel(s.motions.map(m => [m.a[0], motionWords(m)]), m.a[0]) + shownFields(m.a[2]).map((g, i) => field(g, `${id}.${m.a[0]}.${i}`, p, s, vals)).join('');
  }
  if (/date$/.test(type)) return lab + `<input type="date" data-f="${id}" value="${esc(v || new Date(Date.now() + 864e5 * 30).toISOString().slice(0, 10))}">`;
  if (type === 'number' || type === 'bid') return lab + `<input type="number" data-f="${id}" value="${esc(v || '1')}">`;
  return lab + `<input data-f="${id}" placeholder="${esc(type === 'bylaws' ? 'its purpose' : type)}" value="${esc(v || '')}">`;
}
async function given(f, id, p, s, el){
  const e = el.querySelector(`[data-f="${CSS.escape(id)}"]`), v = e && e.value.trim(), [, from, type] = f.a;
  if (!v) return null;
  if (from !== 'value') return v;
  if (type === 'motion'){
    const m = motionOf(s, v), out = [];
    for (const [i, g] of shownFields(m.a[2]).entries()){ const x = await given(g, `${id}.${v}.${i}`, p, s, el); if (x === null) return null; out.push(g.a[1] === 'agent' ? await hash(x) : x); }
    return out.length ? T(v, ...out) : v;
  }
  if (/date$/.test(type)) return Math.floor(Date.parse(v + 'T00:00:00Z') / 864e5);
  if (type === 'bylaws') return T('bylaws', v, T('rule', 'other', 'officer', 'any'), ...Array(15).fill('none'));
  return !TEXTS.includes(type) && /^-?\d+$/.test(v) ? parseInt(v, 10) : v;
}

window.spherePhone = p => {
  const s = read(p), u = st(p), d = document.createElement('div');
  d.className = 'phone' + (p === SEL ? ' sel' : '');
  if (s.up) for (const b of s.buttons) TITLES[b.a[1]] = b.a[2];
  const texts = s.v.texts || [];
  for (const t of texts) CONTRACT[t.a[0].toLowerCase().replace(/'/g, '').replace(/[ -]/g, '_')] = t.a[0];
  let h = `<div class="scr"><div class="isl"></div><div class="sbar"><span>9:41</span><span>● ● ●</span></div>
    <div class="nav"><div class="av" style="background:${col(p)}">${cap(p)[0]}</div><div><div class="nm">${esc(cap(p))}</div><div class="st">${!s.up ? 'starting…' : s.und ? 'has undertaken ' + esc(texts.length ? texts[0].a[0] : 'the contract') : 'has undertaken nothing yet'}</div></div></div>`;
  if (s.up && !s.und){
    const t = texts[u.text] || texts[0];
    h += texts.length > 1 ? `<div class="seg"><select data-text>${texts.map((t, i) => `<option value="${i}"${i === u.text ? ' selected' : ''}>${esc(t.a[0])}</option>`).join('')}</select></div>` : '';
    h += `<div class="ctext">${t ? t.a[1].map(l => `<p>${esc(l).replace(/\*([^*]+)\*/g, '<b>$1</b>')}</p>`).join('') : ''}</div><div class="acts"><button class="big" data-tap='"undertakes"'>Undertake ${esc(texts.length ? texts[0].a[0] : '')}</button></div>`;
  } else if (s.up){
    h += '<div class="now">';
    for (const q of s.qs) h += `<div class="ask">${line(q.a[2], p)}<div class="btns"><button class="no" data-tap='${esc(key(T('answers', q.a[0], 'no')))}'>No</button><button class="yes" data-tap='${esc(key(T('answers', q.a[0], 'yes')))}'>Yes</button></div></div>`;
    for (const v of s.vols){
      const no = s.decs.filter(x => key(x.a[0]) === key(v)).map(x => val(x.a[3]));
      h += `<div class="pend">${no.length ? '' : '<span class="spin"></span>'}<span>${esc(act(v.a[0]))}: ${esc([...new Set(v.a[1].filter(x => x !== p).map(x => val(x, p)))].join(', '))}${no.length ? `. ${esc(no.join(', '))} said no.` : ''}</span><button class="x" data-tap='${esc(key(T('cancels', v)))}'>Cancel</button></div>`; }
    for (const r of s.refs) h += `<div class="note">Not done: ${esc(act(typeof r.a[0] === 'string' ? r.a[0] : r.a[0].f))}</div>`;
    if (s.v.none) h += `<div class="note">${esc(act(s.v.none[0]))}: no value for ${esc(String(s.v.none[1]))}</div>`;
    h += '</div>';
    const tabs = [...s.lists.map(l => [l.a[1], l.a[2]]), ['All', s.words]];
    if (u.tab >= tabs.length) u.tab = 0;
    h += `<div class="seg">${tabs.map((t, i) => `<button data-tab="${i}" class="${i === u.tab ? 'on' : ''}">${esc(t[0])}</button>`).join('')}</div>`;
    const rows = tabs[u.tab][1];
    h += rows.length ? `<ul class="list">${rows.map(r => `<li><span>${line(r, p)}</span></li>`).join('')}</ul>` : '<div class="empty">Nothing here yet</div>';
    const ways = {}; s.buttons.forEach(b => (ways[b.a[2]] = ways[b.a[2]] || []).push(b));
    h += '<div class="acts"><div class="lbl">Actions</div>';
    for (const t in ways){ const w = ways[t], one = w.length === 1 && !shownFields(w[0].a[4]).length;
      const w0 = one ? w[0].a[3].map(n => val(n.a[1], p)).join(', ') : '';
      h += `<button class="ab" ${one ? `data-tap='${esc(key(T('presses', w[0].a[1], w[0].a[3].map(n => n.a[1]), [])))}'` : `data-form="${esc(t)}"`}>${esc(t)}${w0 ? ' ' + esc(w0) : ''}</button>`; }
    const w = u.form && ways[u.form];
    if (w){ const i = Math.min(+(u.vals.way || 0), w.length - 1), b = w[i];
      h += `<div class="form"><b>${esc(u.form)}</b>${w.length > 1 ? `<label>${esc([...new Set(b.a[3].map(n => n.a[0]))].join(', ')) || 'which'}</label><select data-f="way">${w.map((x, j) => `<option value="${j}"${j === i ? ' selected' : ''}>${esc(x.a[3].map(n => val(n.a[1], p)).join(', '))}</option>`).join('')}</select>` : b.a[3].length ? `<label>${esc(b.a[3].map(n => val(n.a[1], p)).join(', '))}</label>` : ''}${shownFields(b.a[4]).map((f, k) => field(f, 'v' + k, p, s, u.vals)).join('')}<button class="go" data-go="${i}">${esc(u.form)}</button></div>`; }
    h += '</div>';
  }
  d.innerHTML = h + '</div>';
  d.querySelectorAll('[data-tap]').forEach(b => b.onclick = () => tap(p, JSON.parse(b.dataset.tap)));
  d.querySelectorAll('[data-tab]').forEach(b => b.onclick = () => { u.tab = +b.dataset.tab; render(); });
  d.querySelectorAll('[data-text]').forEach(e => e.onchange = () => { u.text = +e.value; render(); });
  d.querySelectorAll('[data-form]').forEach(b => b.onclick = () => { u.form = u.form === b.dataset.form ? null : b.dataset.form; u.vals = {}; render(); });
  d.querySelectorAll('[data-f]').forEach(e => { e.oninput = () => u.vals[e.dataset.f] = e.value; if (e.tagName === 'SELECT') e.onchange = () => { u.vals[e.dataset.f] = e.value; render(); }; });
  d.querySelectorAll('[data-go]').forEach(b => b.onclick = async () => {
    const x = s.buttons.filter(y => y.a[2] === u.form)[+b.dataset.go], out = [];
    for (const [k, f] of shownFields(x.a[4]).entries()){ const v = await given(f, 'v' + k, p, s, d); if (v === null) return; out.push(v); }
    u.form = null; u.vals = {}; tap(p, T('presses', x.a[1], x.a[3].map(n => n.a[1]), out)); });
  return d;
};
window.sphereNames = () => { for (const k in named) delete named[k]; Object.assign(named, ST.names || {}); };
window.sphereNet = ([from, m]) => { const w = m.a[1], x = w.f === 'protocol' ? w.a[0] : w;
  const what = {att: 'attempt', yes: 'yes', no: 'no', hello: 'hello', started: 'started'}[x.f] || x.f, t = x.a[1];
  return `${val(from)} → ${val(m.a[0])}: ${what}${t && t.f ? ' ' + act(t.f) + ' ' + val(t.a) : ''}`; };
})();
