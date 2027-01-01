#!/usr/bin/env python3
"""Checks gff_replay's pointer part (17.12.2026): replaying its events gives what gff_pointers measured on the same
instance, design and scenario, and its phones off are the ones the Mesh Feeds replay of the same scenario takes.
Python only reads the Rust runs' files.

usage: check_replay_pointers.py POINTER_REPLAY.json GFF_POINTERS.json [MESH_REPLAY.json]

Checked (gff_replay itself checks the pointers legal at the end, scenarios::check): the share of the live followers each post after the scenario reaches, from the receipts, equals
gff_pointers' (and so does the share the author's items reach over the rebuilt pointers, by a search of its own);
the phones off are the mesh replay's, the crash's hour and the share joined then too (crash while forming); the
turnover's agents at the end, the acts committed after the crash."""
import json, sys, collections

R = json.load(open(sys.argv[1])); G = json.load(open(sys.argv[2]))
M = json.load(open(sys.argv[3])) if len(sys.argv) > 3 else None
meta = R['meta']; a = meta['author']; d = meta['design']; acts = R['acts']; ok = True
GD = G['designs'][d]

def say(name, mine, theirs, tol=1e-9):
    global ok
    same = (abs(mine - theirs) <= tol) if isinstance(mine, float) else mine == theirs
    ok &= same
    print(f"  {name:52s} replay {mine!s:>22}  other {theirs!s:>22}  {'same' if same else 'DIFFERENT'}")

ev = R['events']; steps = R['steps']
def state_before(t):
    """pointers, phones off, who follows, before time t"""
    ptr = collections.defaultdict(set); off = set(); fol = set(); left = set()
    for h, c in R['initial_links']:
        ptr[h].add(c); fol.add(h)
    for e in ev:
        if e[0] >= t: break
        if e[1] == -1: off.add(e[2][0])
        elif e[1] == -4: fol.discard(e[2][0]); left.add(e[2][0])
        for h, c, m in e[3]:
            if m: ptr[h].add(c); fol.add(h)
            else: ptr[h].discard(c)
    return ptr, off, fol

def connected(ptr, off, fol):
    kids = collections.defaultdict(list)
    for h, cs in ptr.items():
        for c in cs: kids[c].append(h)
    seen = {a}; q = [a]
    while q:
        u = q.pop()
        for v in kids[u]:
            if v not in seen and v not in off: seen.add(v); q.append(v)
    live = [u for u in fol if u != a and u not in off]
    return len([u for u in live if u in seen]) / max(1, len(live)), live

sc = meta['scenario']; print(f"{meta['family']} {meta['n']} {d} {sc}")
posts = [(t, j) for t, k, j in steps if k == 3]
deliv = {'crash-forming': lambda: GD['crash_forming']['delivery'], 'crash': lambda: GD['crash']['delivery'],
         'churn': lambda: GD['churn']['delivery_after']}
if posts:
    gposts = deliv[sc.split(':')[0]]()['posts']
    for (t, j), gp in zip(posts, gposts):
        ptr, off, fol = state_before(t)
        con, live = connected(ptr, off, fol)
        it = R['items'].index(f'after{j}')
        got = {x for x, item, f, tt in R['receipts'] if item == it}
        say(f'after{j}: share of live followers holding it', len([u for u in live if u in got]) / max(1, len(live)), gp['delivered'])
        if d not in ('backchannel_d2', 'backchannel_d3'):   # Back forward reaches beyond the pointers' reach
            say(f'after{j}: share reached over the rebuilt pointers', con, gp['delivered'])
if sc.startswith('crash') and not sc.startswith('crash-forming'):
    snap = GD['crash']['snapshot']
    ptr, off, fol = state_before(posts[0][0])
    say('members (live followers) after the repair', len([u for u in fol if u != a and u not in off]), snap['members'])
    c = collections.Counter()
    t1 = [t for t, k, j in steps if k == 1][0]
    for e in ev:
        # an Introduce refused is in the events (consent 0) but is not committed
        if e[0] >= t1 and e[1] >= 0 and e[0] < posts[0][0] and not (acts[e[1]] == 'Introduce' and e[2][2] == 0):
            c[acts[e[1]]] += 1
    for k, v in GD['crash']['acts'].items():
        say(f'{k} committed after the crash', c.get(k, 0), round(v['committed']))
if sc.startswith('crash-forming'):
    c = G['crashed_forming']; mc = meta['crashed']
    say('crash hour', round(mc[0], 9), round(c['hour'], 9)); say('phones off', mc[2], c['off'])
if sc.startswith('churn'):
    say('agents at the end', meta['churn']['agents_at_end'], GD['churn']['agents_at_end'])
    say('members at the start', meta['churn']['initial_members'], GD['churn']['initial_members'])
if M is not None:
    moff = [e[2][0] for e in M['events'] if e[1] == -1]
    roff = [e[2][0] for e in ev if e[1] == -1]
    if sc.startswith('churn'):
        say('phones lost: the first, as the mesh replay\'s first', roff[:1] == moff[:1], True)
    else:
        say('phones off: the same set as the mesh replay', sorted(roff) == sorted(moff), True)
    if sc.startswith('crash-forming'):
        say('crash: share joined (the mesh replay\'s, Feeds\'s own)', meta['crashed'][1] >= 0.5, M['meta']['crashed'][1] >= 0.5)
print('ALL OK' if ok else 'SOME DIFFER')
sys.exit(0 if ok else 1)
