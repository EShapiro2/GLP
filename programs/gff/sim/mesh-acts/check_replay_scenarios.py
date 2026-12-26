#!/usr/bin/env python3
"""Checks gff_replay's mesh part against gff_mesh on the same instance and scenario (16.12.2026): the acts committed
per act in the scenario, the share of the followers whose phones are on who get each post after it, and the crash's
hour while forming.  usage: check_replay_scenarios.py REPLAY.json GFF_MESH.json"""
import json, sys, collections

R = json.load(open(sys.argv[1])); G = json.load(open(sys.argv[2]))
acts = R['acts']; a = R['meta']['author']; ok = True
def say(name, mine, theirs, tol=1e-9):
    global ok
    same = (abs(mine - theirs) <= tol) if isinstance(mine, float) else mine == theirs
    ok &= same
    print(f"  {name:48s} replay {mine!s:>22}  gff_mesh {theirs!s:>22}  {'same' if same else 'DIFFERENT'}")

# replay the events: who follows, who is off, by the time each step starts
steps = R['steps']; ev = R['events']
fo, un = acts.index('follow'), acts.index('unfollow') if 'unfollow' in acts else -9
def state_before(t):
    follows, off = set(), set()
    for e in ev:
        if e[0] >= t: break
        if e[1] == fo: follows.add(e[2][0])
        elif e[1] == un: follows.discard(e[2][0])
        elif e[1] == -1: off.add(e[2][0])
    return follows, off
def committed(kinds):
    """acts committed within steps of these kinds"""
    c = collections.Counter(); spans = []
    for i, (t, k, j) in enumerate(steps):
        end = steps[i + 1][0] if i + 1 < len(steps) else 1e18
        if k in kinds: spans.append((t, end))
    for e in ev:
        if e[1] >= 0 and any(s <= e[0] < en for s, en in spans): c[acts[e[1]]] += 1
    return c
def posts_delivered():
    out = []
    for i, (t, k, j) in enumerate(steps):
        if k != 3: continue
        follows, off = state_before(t)
        fol = [u for u in follows if u != a and u not in off]
        name = [nm for nm in R['items'] if nm.endswith(str(j)) and nm.startswith('after')][0]
        it = R['items'].index(name)
        got = {x for x, item, f, tt in R['receipts'] if item == it}
        out.append((name, len([u for u in fol if u in got]) / max(1, len(fol))))
    return out

sc = R['meta']['scenario']; print(sc)
if sc.startswith('crash-forming'):
    c = G['crash_forming']['crash']; mc = R['meta']['crashed']
    say('crash hour', round(mc[0], 9), round(c['hour'], 9)); say('phones off', mc[2], c['off'])
    for (name, d), p in zip(posts_delivered(), G['crash_forming']['delivery']['posts']):
        say(f'{name} delivered', d, p['delivered'])
elif sc.startswith('crash'):
    for (name, d), p in zip(posts_delivered(), G['crash']['delivery']['posts']):
        say(f'{name} delivered', d, p['delivered'])
    c = committed({1, 2, 3}); ga = G['crash']['acts']
    for k, v in ga.items():
        say(f'{k} committed after the crash', c.get(k, 0), round(v['committed']))
elif sc.startswith('churn'):
    g = G['churn']; say('agents at the end', R['meta']['churn']['agents_at_end'], g['agents_at_end'])
    say('initial members', R['meta']['churn']['initial_members'], g['initial_members'])
    marks = sorted(float(m) for m in g['snapshots'] if float(m) > 0)
    top = g['snapshots'][[m for m in g['snapshots'] if float(m) == marks[-1]][0]]
    events = round(marks[-1] * g['initial_members'])
    c = committed({4})
    for k, v in top['acts_per_event'].items():
        say(f'{k} committed per turnover event', round(c.get(k, 0) / events, 9), round(v['committed'], 9))
print('ALL OK' if ok else 'MISMATCH')
