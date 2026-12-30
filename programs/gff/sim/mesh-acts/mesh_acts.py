#!/usr/bin/env python3
"""An act-level Python model of a draft contract on Feeds (Mesh Feeds, branch yuval/gff-mesh-contract), for sizes
sGLP cannot reach: every act read from the contract's printed schemas (the cascade record's full-schemas.txt and
NAME.glp), none coded by hand, and the platform's way of taking acts no one wills modelled on vGLP's CVA.

usage:
  mesh_acts.py <record dir> --family ws --n 10000 --k 6 --beta 0.1 --pmille 300 [--gseed G] [--seed S] [--json out]
  mesh_acts.py <record dir> --from-sglp <run.log> [--replay] [--seed S] [--json out]

<record dir> holds a contract's full-schemas.txt and its NAME.glp, as a cascade record has them (Mesh Feeds'
record is printed from programs/gff by ../record.sh into ../records/Mesh-Feeds; README.md says more).

The state.  Each agent's state is a set of atoms whose first argument is the agent, as the platform keeps it.  At the
start the social graph is there (as in pysim.py): for each friendship knows, friend and the friend pointers both ways
(Befriend with Labelled Overlay:4); nothing else.

The persons (feeds_topology.glp.in, as the sGLP source of the mesh runs has them).  Each follower wakes at rate 1 per
hour and, while it does not follow the author's feed, proposes Follow through a friend drawn uniformly (a willed act:
committed or refused at once, no person's approval needed).  Where Follow needs that the follower knows the author, that
friend first introduces the author to it, if the friend knows the author (Introduce, Knowledge:3).  The author posts its items a day apart on average.
Everyone else does nothing by will.

The platform.  An act whose schema is guarded by no one is taken by the platform: an agent proposes it whenever its own
part (the atoms of the first role) holds, binding the other roles from its own atoms.  The other parties vote: yes if
their part holds, else no (unable), and the act commits only on all yes.  As in vGLP's compiler (text.glp):
  - an agent runs one attempt of its own at a time, taking its first candidate (acts in the schemas' order, bindings
    in the order of its atoms; --pick random takes one at random);
  - a refused attempt is held back until each refuser's state comes into the domain of its part (its ready);
  - attempts that share an agent collide: in each round the attempts started are ordered at random (their age), and
    one that needs an agent an older attempt holds is aborted (a yield) and proposed again in the next round.  In
    vGLP the younger one may instead wait for the older; this model counts every collision as a yield.
  The platform runs in rounds until no agent has a candidate, between two acts of will, in no simulated time (in sGLP
  the clock moves only when the platform is idle).

Not modelled: the graph's building, persons' approvals, messages' timing (so the counts of yields are this model's,
not vGLP's), Unfollow (no one leaves; --unfollow is not implemented).

Output: metrics.py's measures of the run (it writes the same run record as pysim.py), and per act the attempts, the
committed, refused and yielded ones, the reasons of the refusals, and the mesh's shape.  Yuval Lande, 2026-12-07.
"""
import argparse
import heapq
import json
import os
import random
import re
import sys
import time
from collections import Counter, defaultdict

TOPO = os.environ.get('GFF_TOPOLOGY', os.path.join(os.path.dirname(os.path.abspath(__file__)), 'topology'))
if not os.path.exists(os.path.join(TOPO, 'pysim.py')):
    raise SystemExit(f'mesh_acts.py needs pysim.py and metrics.py of the feeds-topology study, not found in {TOPO} '
                     '(README.md, "Needs")')
sys.path.insert(0, TOPO)
import metrics  # noqa: E402
import pysim  # noqa: E402

HOUR = 3600.0
DAY = 86400.0

# ---------------------------------------------------------------------------
# Schemas


class Atom:
    __slots__ = ('pred', 'args', 'neg', 'count', 'text')

    def __init__(self, text):
        self.text = text
        self.neg = text.startswith('~')
        m = re.match(r'~?(\w+)\((.*)\)$', text)
        self.pred = m.group(1)
        self.args = [a.strip() for a in m.group(2).split(',')]
        self.count = None
        for i, a in enumerate(self.args):
            c = re.match(r'(<|>=|<=|>)(\d+)$', a)
            if c:
                self.count = (i, c.group(1), int(c.group(2)))


class Schema:
    def __init__(self, name, roles, effects, conds, guarded, possibly):
        self.name, self.roles = name, roles
        self.removes = [Atom(e[1:]) for e in effects if e.startswith('~')]
        self.adds = [Atom(e) for e in effects if not e.startswith('~')]
        self.guarded, self.possibly = guarded, possibly
        self.parts = defaultdict(list)
        for c in conds:
            a = Atom(c)
            self.parts[a.args[0]].append(a)
        self.init = roles[0]
        touched = {a.args[0] for a in self.removes + self.adds} | set(self.parts)
        self.participants = [r for r in roles[1:] if r in touched]
        own = self.parts[self.init]
        self.binders = [a for a in own if not a.neg and a.count is None]
        self.binders.sort(key=lambda a: (a.pred not in ('link_request', 'walk_request', 'item', 'follows', 'left'),))
        self.vars = []
        for a in conds + effects:
            for x in Atom(a).args:
                if x[:1].isupper() and x not in self.vars:
                    self.vars.append(x)


def load_schemas(record):
    roles = {}
    glp = open(os.path.join(record, next(f for f in os.listdir(record) if f.endswith('.glp')
                                          and f not in ('platform.glp', 'interface.glp')))).read()
    for m in re.finditer(r"sas\('?([a-z_]+)'?, *\[([^\]]*)\]", glp):
        rs = [x or y for x, y in re.findall(r"one\('(\w+)', *'\w+'\)|'(\w+)'", m.group(2))]
        roles[m.group(1)] = rs
    out = []
    for line in open(os.path.join(record, 'full-schemas.txt')):
        m = re.match(r'^(.+?) ■ ([^:|]+): (.*)$', line.rstrip('\n'))
        if not m or ' <- ' not in m.group(3):
            continue
        name = m.group(2).strip().lower().replace(' ', '_')
        body = m.group(3).rstrip('.')
        eff, cond = body.split(' <- ', 1)
        g = re.match(r'(.*?)(?: guarded by (.*?))?(?: possibly (.*))?$', cond)
        conds = re.findall(r'~?\w+\([^)]*\)', g.group(1))
        effects = re.findall(r'~?\w+\([^)]*\)', eff)
        guarded = [r.strip() for r in g.group(2).split(',')] if g.group(2) else []
        possibly = {frozenset(p.strip().split('=')) for p in g.group(3).split(',')} if g.group(3) else set()
        if name not in roles:
            raise SystemExit(f'{name}: no roles in the .glp')
        out.append(Schema(name, roles[name], effects, conds, guarded, possibly))
    return out

# ---------------------------------------------------------------------------
# State and matching


class State:
    """state[x][pred] is an insertion-ordered dict of argument tuples (the atom's arguments after the first)."""

    def __init__(self):
        self.s = defaultdict(lambda: defaultdict(dict))

    def add(self, x, pred, tup):
        self.s[x][pred][tup] = None

    def remove(self, x, pred, tup):
        """Remove tup; with a wildcard (None) in it, as Unfollow's ~asked_link(Alice,_,Dave), every tuple that matches."""
        if None in tup:
            for y in [y for y in self.s[x][pred] if len(y) == len(tup) and all(b is None or a == b for a, b in zip(y, tup))]:
                del self.s[x][pred][y]
            return
        self.s[x][pred].pop(tup, None)

    def has(self, x, pred, tup):
        return tup in self.s[x][pred]

    def tuples(self, x, pred):
        return self.s[x][pred]


def is_var(a):
    return a[:1].isupper()


def value(a, b):
    if a == '_':
        return None
    if is_var(a):
        return b.get(a)
    if a.isdigit():
        return int(a)
    return a


def match_tuple(args, tup, b):
    """Extend binding b so that the atom's args (after the first) match tup; None if they do not."""
    if len(args) != len(tup):
        return None
    nb = None
    for a, v in zip(args, tup):
        if a == '_':
            continue
        if is_var(a):
            w = (nb or b).get(a)
            if w is None:
                if nb is None:
                    nb = dict(b)
                nb[a] = v
            elif w != v:
                return None
        elif (int(a) if a.isdigit() else a) != v:
            return None
    return nb if nb is not None else b


def holds(st, atom, b):
    x = b[atom.args[0]]
    rest = atom.args[1:]
    if atom.count is not None:
        i, op, k = atom.count
        i -= 1
        cnt = 0
        for tup in st.tuples(x, atom.pred):
            ok = True
            for j, a in enumerate(rest):
                if j == i or a == '_':
                    continue
                if tup[j] != value(a, b):
                    ok = False
                    break
            if ok:
                cnt += 1
        return {'<': cnt < k, '<=': cnt <= k, '>=': cnt >= k, '>': cnt > k}[op]
    if all(a != '_' for a in rest):
        r = st.has(x, atom.pred, tuple(value(a, b) for a in rest))
    else:
        r = any(match_tuple(rest, tup, b) is not None for tup in st.tuples(x, atom.pred))
    return not r if atom.neg else r


def part_fails(st, sc, role, b):
    return [a.text for a in sc.parts.get(role, ()) if not holds(st, a, b)]


def distinct_ok(sc, b):
    seen = {}
    for r in sc.roles:
        v = b.get(r)
        if v is None:
            continue
        for r2, v2 in seen.items():
            if v2 == v and frozenset((r, r2)) not in sc.possibly:
                return False
        seen[r] = v
    return True


def candidates(st, sc, x):
    """The bindings under which x, as sc's first role, may propose sc: its own part holds."""
    bs = [{sc.init: x}]
    for a in sc.binders:
        nbs = []
        for b in bs:
            for tup in st.tuples(x, a.pred):
                nb = match_tuple(a.args[1:], tup, b)
                if nb is not None:
                    nbs.append(nb)
        bs = nbs
        if not bs:
            return []
    out = []
    for b in bs:
        if all(v in b for v in sc.vars) and distinct_ok(sc, b) \
                and all(holds(st, a, b) for a in sc.parts[sc.init] if a.neg or a.count is not None):
            out.append(b)
    return out


def key_of(sc, b):
    return (sc.name,) + tuple(b.get(v) for v in sc.vars)


def apply(st, sc, b):
    changed = set()
    for a in sc.removes:
        x = b[a.args[0]]
        st.remove(x, a.pred, tuple(value(v, b) for v in a.args[1:]))
        changed.add(x)
    for a in sc.adds:
        x = b[a.args[0]]
        st.add(x, a.pred, tuple(value(v, b) for v in a.args[1:]))
        changed.add(x)
    return changed

# ---------------------------------------------------------------------------
# The platform


class Platform:
    def __init__(self, schemas, st, rng, pick='first'):
        self.auto = [sc for sc in schemas if not sc.guarded]
        self.by_name = {sc.name: sc for sc in schemas}
        self.st, self.rng, self.pick = st, rng, pick
        self.cands = {}                      # agent -> [(key, schema, binding)]
        self.dirty = set()
        self.active = set()
        self.parked = {}                     # key -> set of refusers
        self.waiting = defaultdict(set)      # refuser -> keys
        self.pkey = {}                       # key -> (schema, binding)
        self.stats = defaultdict(Counter)
        self.item_stats = defaultdict(Counter)   # (act, item) -> outcomes, for acts that carry an item
        self.giver = defaultdict(Counter)        # (initiator, item) -> committed and refused, for acts that carry an item
        # who has learned that Alice follows (Mesh Feeds' role names): every other party, but the author, of a decided
        # attempt (committed or refused) of an act with an Alice and no item, and both ends of every link made
        self.told = defaultdict(set)
        self.told_by = defaultdict(lambda: defaultdict(set))   # Alice -> act -> parties
        self.author = None
        # phones that are off (crashed or lost): they propose nothing and answer nothing; an attempt that needs one of
        # them is left unanswered, held for good, and its proposer goes on with its other candidates
        self.offline = set()
        self.reasons = Counter()
        self.rounds = 0
        self.max_rounds = 0
        self.on_commit = None

    def touch(self, xs):
        for y in xs:
            self.dirty.add(y)
            for k in list(self.waiting.get(y, ())):
                sc, b = self.pkey[k]
                if not part_fails(self.st, sc, self._role_of(sc, b, y), b):
                    self.waiting[y].discard(k)
                    rs = self.parked.get(k)
                    if rs is not None:
                        rs.discard(y)
                        if not rs:
                            del self.parked[k]
                            self.active.add(b[sc.init])

    @staticmethod
    def _role_of(sc, b, y):
        return next(r for r in [sc.init] + sc.participants if b.get(r) == y)

    def refresh(self):
        for x in self.dirty:
            cs, seen = [], set()
            for sc in self.auto:
                for b in candidates(self.st, sc, x):
                    k = key_of(sc, b)
                    if k not in seen:
                        seen.add(k)
                        cs.append((k, sc, b))
            self.cands[x] = cs
            if cs:
                self.active.add(x)
        self.dirty.clear()

    def choose(self, x):
        free = [c for c in self.cands.get(x, ()) if c[0] not in self.parked]
        if not free:
            return None
        return free[0] if self.pick == 'first' else free[self.rng.randrange(len(free))]

    def run(self, t):
        n = 0
        while True:
            self.refresh()
            props = []
            for x in sorted(self.active):
                c = self.choose(x) if x not in self.offline else None
                if c is None:
                    self.active.discard(x)
                else:
                    props.append(c)
            if not props:
                break
            n += 1
            self.rng.shuffle(props)
            locked = set()
            go = []
            for c in props:
                sc, b = c[1], c[2]
                ls = {b[sc.init]} | {b[r] for r in sc.participants}
                self.stats[sc.name]['attempts'] += 1
                it = b.get('Item')
                if it is not None:
                    self.item_stats[(sc.name, it)]['attempts'] += 1
                if ls & locked:
                    self.stats[sc.name]['yielded'] += 1
                    if it is not None:
                        self.item_stats[(sc.name, it)]['yielded'] += 1
                    continue
                locked |= ls
                go.append(c)
            for k, sc, b in go:
                off = {b[r] for r in sc.participants} & self.offline
                if off:
                    self.stats[sc.name]['unanswered'] += 1
                    self.parked[k] = set(off)
                    self.pkey[k] = (sc, b)
                    continue
                fails = {r: part_fails(self.st, sc, r, b) for r in sc.participants}
                bad = {r: f for r, f in fails.items() if f}
                self._tell(sc, b)
                it = b.get('Item')
                if it is not None:
                    self.item_stats[(sc.name, it)]['committed' if not bad else 'refused'] += 1
                    self.giver[(b[sc.init], it)]['committed' if not bad else 'refused'] += 1
                if not bad:
                    self.stats[sc.name]['committed'] += 1
                    self._tell_links(sc, b)
                    changed = apply(self.st, sc, b)
                    if self.on_commit:
                        self.on_commit(sc, b, t)
                    self.touch(changed)
                else:
                    self.stats[sc.name]['refused'] += 1
                    for r, f in bad.items():
                        self.reasons[(sc.name, r, ', '.join(f))] += 1
                        self.waiting[b[r]].add(k)
                    self.parked[k] = {b[r] for r in bad}
                    self.pkey[k] = (sc, b)
        self.rounds += n
        self.max_rounds = max(self.max_rounds, n)
        return n

    def _tell(self, sc, b):
        al = b.get('Alice')
        if al is None or 'Item' in b:
            return
        for r in sc.roles:
            y = b.get(r)
            if r not in ('Alice', 'Dave') and y is not None and y != al and y != self.author:
                self.told[al].add(y)
                self.told_by[al][sc.name].add(y)

    def _tell_links(self, sc, b):
        for a in sc.adds:
            if a.pred == 'pointer' and value(a.args[2], b) == self.author:
                x, y = b[a.args[0]], value(a.args[1], b)
                for u, v in ((x, y), (y, x)):
                    if v != self.author and u != v:
                        self.told[u].add(v)
                        self.told_by[u]['link'].add(v)

    def willed(self, name, b, t):
        """An act of will, committed or refused at once (no approval needed: only its proposer guards it)."""
        sc = self.by_name[name]
        self.stats[name]['attempts'] += 1
        if b[sc.init] in self.offline or {b[r] for r in sc.participants} & self.offline:
            self.stats[name]['unanswered'] += 1
            return False
        self._tell(sc, b)
        if part_fails(self.st, sc, sc.init, b) or any(part_fails(self.st, sc, r, b) for r in sc.participants):
            self.stats[name]['refused'] += 1
            return False
        self.stats[name]['committed'] += 1
        self.touch(apply(self.st, sc, b))
        if self.on_commit:
            self.on_commit(sc, b, t)
        return True

    def will_follow(self, u, bb, t):
        """U proposes to follow the author through BB, who first introduces the author to U (Introduce, Knowledge:3),
        as the plays of Mesh Feeds do: only where Follow needs that Alice knows Dave (Mesh Following:1 since
        2026-12-28).  Both persons are taken to approve; the introduction is not counted among the acts."""
        st, a = self.st, self.author
        if any(x.pred == 'knows' and not x.neg and x.args == ['Alice', 'Dave'] for x in self.by_name['follow'].parts['Alice']) \
                and not {u, bb} & self.offline and u != a and not st.has(u, 'knows', (a,)) \
                and st.has(bb, 'knows', (a,)) and st.has(u, 'knows', (bb,)) and st.has(bb, 'knows', (u,)):
            st.add(u, 'knows', (a,))
            self.touch({u})
        return self.willed('follow', {'Alice': u, 'Bob': bb, 'Dave': a}, t)

# ---------------------------------------------------------------------------
# A run


def simulate(schemas, n, edges, author, roles, rng, days=5.0, items=3, start=0.0, pick='first', replay=None,
             horizon=None, quiet=False, crash=None, drop=False):
    """crash: (share of the phones other than the author's, share of the followers joined when they go off, rng),
    the phones off from then on (crash_while_forming in the result)."""
    st = State()
    adj = {u: [] for u in range(1, n + 1)}
    for u, v in edges:
        adj[u].append(v)
        adj[v].append(u)
        for x, y in ((u, v), (v, u)):
            st.add(x, 'knows', (y,))
            st.add(x, 'friend', (y,))
            st.add(x, 'pointer', (y, y))
    for u in adj:
        adj[u].sort()
    pf = Platform(schemas, st, rng, pick)
    pf.author = author
    horizon = horizon if horizon is not None else start + days * DAY
    join, receipts, posted = {}, {}, {}
    attempts, refused = defaultdict(list), Counter()
    for f in adj[author]:
        join[f] = 0.0           # the friend pointer to the author (Labelled Overlay:4)

    def on_commit(sc, b, t):
        for a in sc.adds:
            if a.pred == 'pointer' and value(a.args[2], b) == author:
                x = b[a.args[0]]
                join.setdefault(x, t)
            if a.pred == 'item_from' and value(a.args[2], b) == author:
                x, it = b[a.args[0]], value(a.args[1], b)
                receipts.setdefault((x, it), (value(a.args[3], b), t))
    pf.on_commit = on_commit

    ev = []
    seq = 0
    fol = [u for u in range(1, n + 1) if roles[u] == 'follower']
    if replay:
        for t, u, bb in replay['follows']:
            heapq.heappush(ev, (t, seq, 'follow', (u, bb)))
            seq += 1
        for it, t in replay['posted'].items():
            heapq.heappush(ev, (t, seq, 'post', it))
            seq += 1
    else:
        for u in fol:
            heapq.heappush(ev, (start + rng.expovariate(1.0 / HOUR), seq, 'wake', u))
            seq += 1
        t = start
        for i in range(1, items + 1):
            t += rng.expovariate(1.0 / DAY)
            heapq.heappush(ev, (t, seq, 'post', f'item{i}'))
            seq += 1
    following = set()
    t0 = time.time()
    nev = 0
    crashed = None
    while ev:
        t, _, kind, x = heapq.heappop(ev)
        if t > horizon:
            break
        nev += 1
        if crash and crashed is None and len(join) >= crash[1] * len(fol):
            others = [u for u in range(1, n + 1) if u != author]
            gone = set(crash[2].sample(others, int(round(crash[0] * len(others)))))
            pf.offline |= gone
            if drop:
                for y in sorted(gone):
                    drop_links_to(pf, st, y, author, t)
                pf.run(t)
            crashed = {'hour': t / HOUR, 'joined': len(join) / max(1, len(fol)), 'off': len(pf.offline)}
        if kind != 'post' and (x if kind == 'wake' else x[0]) in pf.offline:
            continue
        if kind == 'post':
            pf.willed('post', {'Alice': author, 'Item': x}, t)
            posted[x] = t
        else:
            u, bb = (x if kind == 'follow' else (x, None))
            if u in following:
                continue
            if bb is None:
                if not adj[u]:
                    continue
                bb = adj[u][rng.randrange(len(adj[u]))]
            attempts[u].append((t, bb))
            if pf.will_follow(u, bb, t):
                following.add(u)
            else:
                refused[u] += 1
                if kind == 'wake':
                    heapq.heappush(ev, (t + rng.expovariate(1.0 / HOUR), seq, 'wake', u))
                    seq += 1
        pf.run(t)
        if not quiet and nev % 2000 == 0:
            print(f'  {nev} events, hour {t / HOUR:.1f}, {len(following)} following, {pf.rounds} rounds, '
                  f'{time.time() - t0:.0f} s', file=sys.stderr)
    # the run record, as metrics.py reads it
    parents, copies = {}, {}
    for u in range(1, n + 1):
        if u == author:
            continue
        ps = sorted(v for (v, d) in st.tuples(u, 'pointer') if d == author and v != u)
        if ps:
            parents[u] = ps
        c = Counter(it for (it, feed, _) in st.tuples(u, 'item_from') if feed == author)
        for it, k in c.items():
            copies[(u, it)] = k
    run = {
        'crash_while_forming': crashed,
        'n': n, 'author': author, 'roles': roles, 'edges': sorted(edges), 'parents': parents,
        'copies': copies, 'join': join, 'posted': posted, 'receipts': receipts,
        'attempts': dict(attempts), 'refused': dict(refused),
        'acts': {k: v['attempts'] for k, v in pf.stats.items()}, 'horizon': horizon, 'start': start, 'built': None,
    }
    return run, pf, st, {'events': nev, 'wall_s': time.time() - t0}


def demand_at(author, n, adj, pmille, rng):
    """pysim.demand with the author given: its friends and an independent cascade from them."""
    from collections import deque
    active = {author} | adj[author]
    dq = deque(sorted(adj[author]))
    while dq:
        u = dq.popleft()
        for v in sorted(adj[u]):
            if v not in active and rng.randint(1, 1000) <= pmille:
                active.add(v)
                dq.append(v)
    return {u: ('author' if u == author else 'follower' if u in active else 'idle') for u in range(1, n + 1)}


def mesh_shape(run, pf, st):
    n, a, roles = run['n'], run['author'], run['roles']
    fol = [u for u in range(1, n + 1) if roles[u] == 'follower']
    ptr = {u: {v for (v, d) in st.tuples(u, 'pointer') if d == a and v != u} for u in range(1, n + 1)}
    friends = {u: set(t[0] for t in st.tuples(u, 'friend')) for u in range(1, n + 1)}
    knows = {u: set(t[0] for t in st.tuples(u, 'knows')) for u in range(1, n + 1)}
    links = {(u, v) for u in fol for v in ptr[u] if u < v and u in ptr.get(v, ())}
    deg = Counter()
    for u, v in links:
        deg[u] += 1
        deg[v] += 1
    member = [u for u in fol if ptr[u] - {a}]
    hist = Counter(deg[u] for u in fol)
    open_req = sum(1 for u in fol for t in st.tuples(u, 'asking') if t[-1] == a)     # asking(x,w), or asking(x,y,w) from v5
    held = sum(1 for u in range(1, n + 1) for t in st.tuples(u, 'link_request') if t[1] == a) + \
        sum(1 for u in range(1, n + 1) for t in st.tuples(u, 'walk_request') if t[1] == a)
    beyond = [len(knows[u] - friends[u] - {a}) for u in fol]
    receipts = sum(1 for (u, it) in run['receipts'] if roles.get(u) == 'follower')
    deliv = pf.stats.get('deliver', Counter())
    deliv_a = pf.stats.get('deliver_from_the_author', Counter())
    return {
        'followers': len(fol),
        'in_mesh': len(member),
        'links': len(links),
        'links_between_friends': sum(1 for u, v in links if v in friends[u]),
        'links_per_follower_hist': dict(sorted(hist.items())),
        'links_per_follower_mean': sum(deg[u] for u in fol) / max(1, len(fol)),
        'requests_open_at_end': open_req,
        'requests_held_at_end': held,
        'known_beyond_friends_mean': sum(beyond) / max(1, len(beyond)),
        'known_beyond_friends_max': max(beyond, default=0),
        'receipts': receipts,
        'deliver_attempts_per_receipt': (deliv['attempts'] + deliv_a['attempts']) / max(1, receipts),
        'duplicate_copies': sum(k - 1 for k in run['copies'].values() if k > 1),
    }


def load_of(run, pf):
    """Per item, the copies each phone sent (committed acts that carry the item, by their initiator) and the offers it
    made (committed and refused; yields are not counted): the author's, the busiest other phone's, the 99th percentile
    of the other phones that sent any, and the mean per follower.  Means over the items posted, and the largest."""
    a, n = run['author'], run['n']
    fol = [u for u in range(1, n + 1) if run['roles'][u] == 'follower']
    per = []
    for it in run['posted']:
        cp = {u: c['committed'] for (u, i), c in pf.giver.items() if i == it}
        of = {u: c['committed'] + c['refused'] for (u, i), c in pf.giver.items() if i == it}
        oth = sorted((v for u, v in cp.items() if u != a and v > 0))
        otho = sorted((v for u, v in of.items() if u != a and v > 0))
        q = lambda xs: xs[min(len(xs) - 1, int(0.99 * len(xs)))] if xs else 0
        per.append({'item': it, 'author_copies': cp.get(a, 0), 'author_offers': of.get(a, 0),
                    'busiest_copies': max(oth, default=0), 'busiest_offers': max(otho, default=0),
                    'p99_copies': q(oth), 'p99_offers': q(otho),
                    'copies_per_follower': sum(v for u, v in cp.items() if u != a) / max(1, len(fol)),
                    'offers_per_follower': sum(v for u, v in of.items() if u != a) / max(1, len(fol))})
    keys = [k for k in (per[0] if per else {}) if k != 'item']
    return {'items': per,
            'mean': {k: sum(p[k] for p in per) / len(per) for k in keys} if per else {},
            'max': {k: max(p[k] for p in per) for k in keys} if per else {}}


def exposure_of(run, pf, st):
    """People who learned that a follower follows, the author not counted, and of whom: current partners, former
    partners, and those who only took part in an act of hers (the friends she asked to Follow through, those she
    asked, those her request was passed to).  As mesh.py counts told[u], to compare with its people_who_learn."""
    a, n = run['author'], run['n']
    fol = [u for u in range(1, n + 1) if run['roles'][u] == 'follower']
    cur = {u: {v for (v, d) in st.tuples(u, 'pointer') if d == a and v != u and v != a} for u in fol}
    tot, now, former, other = [], [], [], []
    parts = Counter()
    for u in fol:
        t = pf.told.get(u, set())
        ever = pf.told_by.get(u, {}).get('link', set())
        tot.append(len(t))
        now.append(len(cur[u] & t))
        former.append(len(ever - cur[u]))
        other.append(len(t - ever - cur[u]))
        for act, ys in pf.told_by.get(u, {}).items():
            if act != 'link':
                parts[act] += len(ys - ever - cur[u])
    m = lambda xs: sum(xs) / max(1, len(xs))
    s = sorted(tot)
    return {'people_who_learned_mean': m(tot), 'p90': s[int(0.9 * len(s))] if s else 0, 'max': max(s, default=0),
            'current_partners': m(now), 'former_partners': m(former), 'others': m(other),
            'others_by_act': {k: v / max(1, len(fol)) for k, v in parts.most_common()}}


def acts_table(pf):
    rows = []
    for name, c in pf.stats.items():
        rows.append({'act': name, 'attempts': c['attempts'], 'committed': c['committed'], 'refused': c['refused'],
                     'yielded': c['yielded'], 'unanswered': c['unanswered']})
    rows.sort(key=lambda r: -r['attempts'])
    return rows


def print_acts(rows, reasons, top=4):
    print(f"{'act':26s} {'attempts':>9s} {'committed':>9s} {'refused':>8s} {'yielded':>8s}")
    for r in rows:
        print(f"{r['act']:26s} {r['attempts']:9d} {r['committed']:9d} {r['refused']:8d} {r['yielded']:8d}")
    tot = {k: sum(r[k] for r in rows) for k in ('attempts', 'committed', 'refused', 'yielded')}
    print(f"{'all':26s} {tot['attempts']:9d} {tot['committed']:9d} {tot['refused']:8d} {tot['yielded']:8d}")
    by = defaultdict(list)
    for (act, role, why), k in reasons.items():
        by[act].append((k, role, why))
    for act in sorted(by):
        rs = sorted(by[act], reverse=True)
        print(f'  {act} refused by: ' + '; '.join(f'{k} {role} [{why}]' for k, role, why in rs[:top]))


def sglp_follows(log):
    out = []
    for line in open(log):
        f = line.rstrip('\n').split('\t')
        if len(f) == 4 and f[2].startswith('Request'):
            m = re.match(r'propose\(follow\(p(\d+), p(\d+), p(\d+)\)\)', f[3])
            if m:
                out.append((float(f[0]), int(m.group(1)), int(m.group(2))))
    return out


# ---------------------------------------------------------------------------
# Leaving, joining and phones off (8.12.2026): the settings of feeds-topology's churn.py and delivery.py, on the
# contract's own acts (Unfollow is a willed act; Leave and Unlink the platform's).


class Pool:
    """A set with random choice and removal in constant time (churn.py's)."""

    def __init__(self, items=()):
        self.items, self.pos = [], {}
        for x in items:
            self.add(x)

    def add(self, x):
        if x not in self.pos:
            self.pos[x] = len(self.items)
            self.items.append(x)

    def remove(self, x):
        i = self.pos.pop(x)
        last = self.items.pop()
        if i < len(self.items):
            self.items[i] = last
            self.pos[last] = i

    def choice(self, rng):
        return self.items[rng.randrange(len(self.items))]

    def __len__(self):
        return len(self.items)


def deliver_graph(st, n, author):
    """Whom each agent can give the author's items to: the other end of each Dave-link (a Dave-pointer each way,
    Deliver), and from the author each friend who points to him (Deliver from the author)."""
    out = defaultdict(list)
    for u in range(1, n + 1):
        for (v, d) in st.tuples(u, 'pointer'):
            if d != author or v == u:
                continue
            if v == author:
                if st.has(author, 'friend', (u,)):
                    out[author].append(u)
            elif st.has(v, 'pointer', (u, author)):
                out[u].append(v)
    return out


def bfs(out, src, dead=()):
    depth = {src: 0}
    q = [src]
    for u in q:
        for v in out.get(u, ()):
            if v not in depth and v not in dead:
                depth[v] = depth[u] + 1
                q.append(v)
    return depth


def snapshot(st, pf, n, author, rng, trials=20, K=6):
    """Over the followers whose phones are on: the share the author's items reach over the links as they stand (a
    leaver still linked relays, a phone off does not), their depth, the share still reached with a random 10% of the
    other phones off as well, links per follower to partners whose phones are on and off, the requests that wait on a
    phone that is off or on someone who has left, and the leavers still linked."""
    off = pf.offline
    F = [u for u in range(1, n + 1) if u != author and u not in off and st.has(u, 'follows', (author,))]
    out = deliver_graph(st, n, author)
    depth = bfs(out, author, off)
    con = [u for u in F if u in depth]
    live = {u: sum(1 for v in out.get(u, ()) if v not in off) for u in F}
    dead = {u: sum(1 for v in out.get(u, ()) if v in off) for u in F}
    fromauthor = set(out.get(author, ()))
    others = [u for u in range(1, n + 1) if u != author and u not in off]
    k10 = int(round(0.1 * len(others)))
    acc = []
    for _ in range(trials):
        d10 = set(rng.sample(others, k10)) | off
        dd = bfs(out, author, d10)
        rem = [u for u in con if u not in d10]
        acc.append(sum(1 for u in rem if u in dd) / max(1, len(rem)))
    held_off = held_left = 0
    for u in range(1, n + 1):
        for (al, w, hop) in st.tuples(u, 'link_request'):
            if w == author and al in live:
                if u in off:
                    held_off += 1
                elif not st.has(u, 'follows', (author,)):
                    held_left += 1
    owed_off = sum(1 for u in off for (al, w) in st.tuples(u, 'owes') if w == author and al in live)
    left_linked = sum(1 for u in range(1, n + 1) if u != author and u not in off and st.has(u, 'left', (author,))
                      and not st.has(u, 'follows', (author,)) and out.get(u))
    m = lambda xs: sum(xs) / max(1, len(xs))
    ds = [depth[u] for u in con]
    return {'members': len(F), 'connected': len(con) / max(1, len(F)), 'depth_mean': m(ds), 'depth_max': max(ds, default=0),
            'robust_random10': m(acc), 'live_links_mean': m(list(live.values())),
            'dead_links_mean': m(list(dead.values())),
            'underfilled': sum(1 for u in F if live[u] < K - 1) / max(1, len(F)),
            'no_live_link': sum(1 for u in F if live[u] == 0 and u not in fromauthor) / max(1, len(F)),
            'asking': sum(1 for u in F if any(t[-1] == author for t in st.tuples(u, 'asking'))),
            'requests_waiting_on_a_phone_off': held_off, 'requests_held_by_leavers': held_left,
            'introductions_owed_by_a_phone_off': owed_off, 'leavers_still_linked': left_linked}


def stats_delta(pf, before, events):
    out = {}
    for k, v in pf.stats.items():
        b = before.get(k, Counter())
        d = {kk: (v[kk] - b[kk]) / max(1, events) for kk in ('committed', 'refused', 'unanswered')}
        if any(d.values()):
            out[k] = d
    return out


def drop_links_to(pf, st, x, author, t):
    """Each partner of X whose phone is on drops her Dave-pointer to X by her own will (Labelled Overlay:3, Labeled
    unpoint), as an app that noticed X is gone would; she may then ask again (Mesh Feeds:3), if anyone is left whom
    she has not asked."""
    n = 0
    for (v, d) in list(st.tuples(x, 'pointer')):
        if d == author and v != author and v not in pf.offline and st.has(v, 'pointer', (x, author)):
            n += pf.willed('labeled_unpoint', {'Alice': v, 'Carol': x, 'Dave': author}, t)
    return n


def new_phone(pf, st, adj, x, nn):
    """X's person comes back with a new phone: a new agent with X's friends (friend pointers both ways, as at the
    start), who does not follow; X's old phone stays off, and the links to it stay as they were."""
    nn[0] += 1
    new = nn[0]
    for f in sorted(adj[x]):
        adj[f].add(new)
        adj[new].add(f)
        for (u, v) in ((new, f), (f, new)):
            st.add(u, 'knows', (v,))
            st.add(u, 'friend', (v,))
            st.add(u, 'pointer', (v, v))
    pf.touch([new] + sorted(adj[x]))
    return new


def churn(pf, st, n, author, adj, rng, mode, turnover, marks, t, trials=20, drop=False):
    """churn.py's turnover on the contract: one event at a time, a follower drawn at random leaves (graceful: she
    unfollows, and Leave and Unlink take her links; vanish: her phone is off for good, and she comes back with a new
    one, outside, as churn.py has it; with DROP, her partners drop their links to the old phone), and then someone who does
    not follow and has a friend who does follows, through friends drawn at random, up to 48 tries; the platform
    runs to quiescence after each.  Measured when as many have left as there were followers, times each mark."""
    nn = [n]
    members = Pool(u for u in range(1, n + 1) if u != author and st.has(u, 'follows', (author,)))
    outside = Pool(u for u in range(1, n + 1) if u != author and not st.has(u, 'follows', (author,)))
    n0 = len(members)
    total = int(turnover * n0)
    want = {int(round(f * n0)): f for f in marks if f <= turnover}
    snaps, failed = {}, 0
    before = {k: Counter(v) for k, v in pf.stats.items()}
    for e in range(total + 1):
        if e in want:
            sn = snapshot(st, pf, nn[0], author, rng, trials)
            sn['failed_joins_per_event'] = failed / e if e else None
            sn['acts_per_event'] = stats_delta(pf, before, e) if e else None
            snaps[f'{want[e]:g}'] = sn
        if e == total or not len(members):
            break
        x = members.choice(rng)
        members.remove(x)
        if mode == 'graceful':
            pf.willed('unfollow', {'Alice': x, 'Dave': author}, t)
            outside.add(x)
        else:
            pf.offline.add(x)
            if drop:
                drop_links_to(pf, st, x, author, t)
            outside.add(new_phone(pf, st, adj, x, nn))
        pf.run(t)
        w = None
        for _ in range(1000 if len(outside) else 0):
            c = outside.choice(rng)
            if any(st.has(f, 'follows', (author,)) and f not in pf.offline for f in adj[c]):
                w = c
                break
        if w is None:
            continue
        fr = sorted(adj[w])
        ok = False
        for _ in range(48):
            if pf.will_follow(w, fr[rng.randrange(len(fr))], t):
                ok = True
                break
        pf.run(t)
        if ok:
            outside.remove(w)
            members.add(w)
        else:
            failed += 1
    return {'mode': mode, 'drop': drop, 'initial_members': n0, 'agents_at_end': nn[0], 'snapshots': snaps}


def post_and_measure(pf, st, run, n, author, posts, t, tag):
    """The author posts POSTS items, one after another, each run to quiescence: the share of the followers whose
    phones are on who hold it, and the hops of the copy each got (from whom she had it first)."""
    F = [u for u in range(1, n + 1) if u != author and u not in pf.offline and st.has(u, 'follows', (author,))]
    res = []
    for i in range(posts):
        it = f'{tag}{i + 1}'
        pf.willed('post', {'Alice': author, 'Item': it}, t)
        pf.run(t)
        giver = {u: g for (u, j), (g, _) in run['receipts'].items() if j == it}
        hops = {}
        for u in F:
            h, v, seen = 0, u, set()
            while v in giver and v not in seen:
                seen.add(v)
                v, h = giver[v], h + 1
            if v == author and u in giver:
                hops[u] = h
        got = [u for u in F if st.has(u, 'item', (it, author))]
        res.append({'item': it, 'delivered': len(got) / max(1, len(F)),
                    'hops_mean': sum(hops.values()) / max(1, len(hops)), 'hops_max': max(hops.values(), default=0)})
    m = lambda k: sum(r[k] for r in res) / max(1, len(res))
    return {'followers_on': len(F), 'delivered': m('delivered'), 'hops_mean': m('hops_mean'),
            'hops_max': max((r['hops_max'] for r in res), default=0), 'posts': res}


def crash_after(pf, st, run, n, author, rng, frac, posts, t, trials=20, drop=False):
    """delivery.py's crash: a share FRAC of the phones other than the author's go off after the mesh has formed, and
    stay off; the author then posts.  The contract has no act that drops a link to a phone that is off, so nothing
    is repaired: what the posts find is what the links were."""
    others = [u for u in range(1, n + 1) if u != author]
    gone = set(rng.sample(others, int(round(frac * len(others)))))
    pf.offline |= gone
    before = {k: Counter(v) for k, v in pf.stats.items()}
    if drop:
        for x in sorted(gone):
            drop_links_to(pf, st, x, author, t)
    pf.run(t)
    out = {'share_off': frac, 'drop': drop, 'snapshot': snapshot(st, pf, n, author, rng, trials),
           'delivery': post_and_measure(pf, st, run, n, author, posts, t, 'after_crash')}
    out['acts'] = stats_delta(pf, before, 1)
    return out


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('record')
    ap.add_argument('--from-sglp')
    ap.add_argument('--replay', action='store_true', help="with --from-sglp: the run's own follows and posts")
    ap.add_argument('--family')
    for k in ('n', 'k', 'm', 'd', 'rows', 'cols', 'q'):
        ap.add_argument('--' + k, type=int)
    ap.add_argument('--beta', type=float)
    ap.add_argument('--exponent', type=float, default=2.0)
    ap.add_argument('--pmille', type=int, default=300)
    ap.add_argument('--gseed', type=int, default=1)
    ap.add_argument('--seed', type=int, default=1)
    ap.add_argument('--days', type=float, default=5.0)
    ap.add_argument('--items', type=int, default=3)
    ap.add_argument('--author-hub', action='store_true',
                    help='the author is the agent with the most friends (lowest number among ties), not drawn')
    ap.add_argument('--hours', type=float, help='stop at this hour (with --replay, of the sGLP clock)')
    ap.add_argument('--pick', choices=('first', 'random'), default='first')
    ap.add_argument('--removal-trials', type=int, default=100)
    ap.add_argument('--churn', choices=('graceful', 'vanish'),
                    help='after the run, turnover: followers leave (unfollowing, or their phones lost) and others join')
    ap.add_argument('--turnover', type=float, default=2.0, help='with --churn: leavers, times the followers at the start')
    ap.add_argument('--marks', default='0,0.1,0.3,1,2', help='with --churn: when to measure, as shares of the followers')
    ap.add_argument('--crash', type=float, help='after the run, this share of the phones off for good, then posts')
    ap.add_argument('--crash-forming', type=float, nargs=2, metavar=('SHARE', 'JOINED'),
                    help='SHARE of the phones off for good once JOINED of the followers have joined; posts after the run')
    ap.add_argument('--drop', action='store_true',
                    help='a phone that goes off is dropped at once by its partners (Labeled unpoint, by their will)')
    ap.add_argument('--posts-after', type=int, default=3, help='with --crash or --crash-forming: posts measured')
    ap.add_argument('--snapshot-trials', type=int, default=20)
    ap.add_argument('--json')
    ap.add_argument('--quiet', action='store_true')
    a = ap.parse_args()
    schemas = load_schemas(a.record)
    replay = None
    start = 0.0
    if a.from_sglp:
        rec = metrics.parse_sglp(a.from_sglp)
        n, edges, author, roles = rec['n'], set(map(tuple, rec['edges'])), rec['author'], rec['roles']
        if a.replay:
            replay = {'follows': sglp_follows(a.from_sglp), 'posted': dict(rec['posted'])}
            start = min(t for t, _, _ in replay['follows'])
    else:
        grng = random.Random(a.gseed)
        n, edges = pysim.family(a, grng)
        adj = {u: set() for u in range(1, n + 1)}
        for u, v in edges:
            adj[u].add(v)
            adj[v].add(u)
        author, roles = pysim.demand(n, adj, a.pmille, grng)
        if a.author_hub:
            author = min(adj, key=lambda u: (-len(adj[u]), u))
            roles = demand_at(author, n, adj, a.pmille, grng)
    horizon = a.hours * HOUR if a.hours is not None else (rec['horizon'] if replay else None)
    crash = (a.crash_forming[0], a.crash_forming[1], random.Random(a.seed + 1000)) if a.crash_forming else None
    run, pf, st, info = simulate(schemas, n, edges, author, roles, random.Random(a.seed), days=a.days,
                                 items=a.items, start=start, pick=a.pick, replay=replay, horizon=horizon,
                                 quiet=a.quiet, crash=crash, drop=a.drop)
    m = metrics.compute(run, removal_trials=a.removal_trials)
    shape = mesh_shape(run, pf, st)
    rows = acts_table(pf)
    print(metrics.summary(run, m))
    print(f"mesh: {shape['in_mesh']} of {shape['followers']} followers in the mesh, {shape['links']} links "
          f"({shape['links_between_friends']} between friends), per follower mean {shape['links_per_follower_mean']:.2f} "
          f"{shape['links_per_follower_hist']}; requests open {shape['requests_open_at_end']}, held "
          f"{shape['requests_held_at_end']}; known beyond friends mean {shape['known_beyond_friends_mean']:.2f} "
          f"(max {shape['known_beyond_friends_max']}); deliver attempts per receipt "
          f"{shape['deliver_attempts_per_receipt']:.2f}; duplicate copies {shape['duplicate_copies']}")
    load = load_of(run, pf)
    expo = exposure_of(run, pf, st)
    print(f"exposure: people who learned that a follower follows, mean {expo['people_who_learned_mean']:.2f} (p90 "
          f"{expo['p90']}, max {expo['max']}): current partners {expo['current_partners']:.2f}, former "
          f"{expo['former_partners']:.2f}, others {expo['others']:.2f} "
          + ', '.join(f'{k} {v:.2f}' for k, v in expo['others_by_act'].items()))
    if load['mean']:
        lm, lx = load['mean'], load['max']
        print(f"load per post: author copies {lm['author_copies']:.1f} (offers {lm['author_offers']:.1f}), busiest other "
              f"phone {lm['busiest_copies']:.1f} (offers {lm['busiest_offers']:.1f}), p99 {lm['p99_copies']:.1f} "
              f"({lm['p99_offers']:.1f}); largest over posts: author {lx['author_copies']}, busiest {lx['busiest_copies']}")
    print(f"platform: {info['events']} events, {pf.rounds} rounds (at most {pf.max_rounds} at one instant); "
          f"wall {info['wall_s']:.1f} s")
    print_acts(rows, pf.reasons)
    extra = {}
    t_end = run['horizon']
    erng = random.Random(a.seed + 2000)
    adjs = defaultdict(set)
    for u, v in edges:
        adjs[u].add(v)
        adjs[v].add(u)
    if a.crash_forming:
        extra['crash_forming'] = {'crash': run['crash_while_forming'],
                                  'snapshot': snapshot(st, pf, n, author, erng, a.snapshot_trials),
                                  'delivery': post_and_measure(pf, st, run, n, author, a.posts_after, t_end, 'after_run')}
        c = extra['crash_forming']
        print(f"crash while forming: {c['crash']}; then {c['snapshot']}; posts delivered {c['delivery']['delivered']:.3f}, "
              f"hops {c['delivery']['hops_mean']:.2f} (max {c['delivery']['hops_max']})")
    if a.crash is not None:
        extra['crash'] = crash_after(pf, st, run, n, author, erng, a.crash, a.posts_after, t_end, a.snapshot_trials,
                                     drop=a.drop)
        c = extra['crash']
        print(f"crash {a.crash:g} after the run: {c['snapshot']}; posts delivered {c['delivery']['delivered']:.3f}, "
              f"hops {c['delivery']['hops_mean']:.2f} (max {c['delivery']['hops_max']})")
    if a.churn:
        marks = [float(x) for x in a.marks.split(',')]
        extra['churn'] = churn(pf, st, n, author, adjs, erng, a.churn, a.turnover, marks, t_end, a.snapshot_trials,
                               drop=a.drop)
        for k, sn in extra['churn']['snapshots'].items():
            print(f"churn {a.churn} {k}: " + ', '.join(f'{kk} {v:.3f}' if isinstance(v, float) else f'{kk} {v}'
                                                       for kk, v in sn.items() if kk != 'acts_per_event'))
    if a.json:
        json.dump({'args': vars(a), 'metrics': m, 'mesh': shape, 'acts': rows, 'load': load, 'exposure': expo, **extra,
                   'reasons': [{'act': k[0], 'role': k[1], 'why': k[2], 'count': v} for k, v in pf.reasons.most_common()],
                   'platform': {'rounds': pf.rounds, 'max_rounds_at_one_instant': pf.max_rounds, **info},
                   'items': {it: {'posted_hour': tp / HOUR,
                                  'joined_by_then': sum(1 for u, tj in run['join'].items() if tj <= tp) / max(1, shape['followers']),
                                  **{f'{act}_{k}': v for (act, i), c in pf.item_stats.items() if i == it for k, v in c.items()}}
                             for it, tp in sorted(run['posted'].items(), key=lambda kv: kv[1])}},
                  open(a.json, 'w'), indent=1, default=str)


if __name__ == '__main__':
    main()
