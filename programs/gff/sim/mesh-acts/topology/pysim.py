#!/usr/bin/env python3
"""A Python model of the sGLP runs of feeds_topology.glp.in, for sizes sGLP cannot reach
(programs/sglp/gff/topology/README.md).  It writes the same run record metrics.py measures, so the
two tiers are compared metric by metric.

usage:
  pysim.py --from-sglp <run.log> [--seed S] [--json out.json]     the graph and demand of an sGLP run
  pysim.py --family ws --n 10000 --k 6 --beta 0.1 --pmille 300 [--gseed G] [--seed S] [--json out.json]

The model, the source's persons and Feeds' acts as the sGLP source has them, without the
platform: the graph is there from the start (no building phase); the author's friends follow from
the start (Labelled Overlay:4); each other follower wakes at rate 1 per hour, and with no pointer
labelled by the author and nothing in flight proposes to point through a friend drawn uniformly,
which succeeds if that friend follows at that moment (Labelled Overlay:1), the pointer set at
once, as in the sGLP runs, where the friend's side commits or refuses the act with no person's
approval (--approve-hours gives a delay, exponential of that mean, during which the follower
proposes nothing); a refusal is at once.  The author posts its items a day apart on average from
the start; an item reaches each follower along its pointer at once when posted, or when the
follower comes to point to someone holding it (Feeds:2).  Not modelled: the graph's building,
the platform's own timing, idle persons' acts (they never relay, which Labelled Overlay:1
already ensures).

--start-hours H starts the model at hour H instead of 0 (the author's friends following before
it), to match an sGLP run whose persons wait for a common start at H after building the graph.

--sglp-starts (with --from-sglp) replays the building phase of the sGLP run instead: each
follower's first attempt at the time of its first attempt there, the author's friends following
when they did there, the items posted when they were there; from then on the model as above.

Families as programs/sglp/graphs/library.glp draws them (the same rules, Python's generator, so
other graphs for the same seed): grid, kleinberg (contacts drawn by distance, rejection outside
the grid), ws, ba, expander; and hk (Holme and Kim, --m and --beta as the triad probability),
which the library does not have.  The demand as feeds_topology.glp.in draws it: an author drawn
uniformly, its friends, and an independent cascade from them with probability pmille/1000.
"""
import argparse
import heapq
import json
import math
import os
import random
import sys
from collections import deque

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import metrics  # noqa: E402

HOUR = 3600.0
DAY = 86400.0

# ---------------------------------------------------------------------------
# Graph families (edges over 1..n)


def g_grid(r, c):
    es = set()
    for i in range(1, r * c + 1):
        if i % c != 0:
            es.add((i, i + 1))
        if i + c <= r * c:
            es.add((i, i + c))
    return r * c, es


def g_kleinberg(r, c, q, x, rng):
    n, es = g_grid(r, c)
    dmax = (r - 1) + (c - 1)
    # P(distance d) proportional to (number of lattice points at distance d) * d^-x, in the
    # infinite grid 4d; draw d, then a point at that distance, and reject outside the grid.
    ws = [4 * d * d ** (-x) for d in range(1, dmax + 1)]
    tot = sum(ws)
    cum = []
    s = 0.0
    for w in ws:
        s += w
        cum.append(s / tot)
    for u in range(1, n + 1):
        ur, uc = divmod(u - 1, c)
        for _ in range(q):
            while True:
                p = rng.random()
                lo, hi = 0, len(cum) - 1
                while lo < hi:
                    mid = (lo + hi) // 2
                    if cum[mid] < p:
                        lo = mid + 1
                    else:
                        hi = mid
                d = lo + 1
                k = rng.randrange(4 * d)
                side, t = divmod(k, d)
                dr, dc = [(d - t, t), (-t, d - t), (t - d, -t), (t, t - d)][side]
                vr, vc = ur + dr, uc + dc
                if 0 <= vr < r and 0 <= vc < c:
                    v = vr * c + vc + 1
                    break
            if v != u:
                es.add((min(u, v), max(u, v)))
    return n, es


def g_ws(n, k, beta, rng):
    adj = {u: set() for u in range(1, n + 1)}
    for u in range(1, n + 1):
        for j in range(1, k // 2 + 1):
            v = (u - 1 + j) % n + 1
            adj[u].add(v)
            adj[v].add(u)
    for j in range(1, k // 2 + 1):
        for u in range(1, n + 1):
            v = (u - 1 + j) % n + 1
            if rng.random() < beta and v in adj[u]:
                if len(adj[u]) >= n - 1:
                    continue
                while True:
                    w = rng.randint(1, n)
                    if w != u and w not in adj[u]:
                        break
                adj[u].discard(v)
                adj[v].discard(u)
                adj[u].add(w)
                adj[w].add(u)
    return n, {(min(u, v), max(u, v)) for u in adj for v in adj[u]}


def g_ba(n, m, rng):
    es = set()
    rep = []
    targets = list(range(2, m + 2))
    for t in targets:
        es.add((1, t))
    rep.extend(targets)
    rep.extend([1] * m)
    for i in range(m + 2, n + 1):
        chosen = set()
        while len(chosen) < m:
            chosen.add(rep[rng.randrange(len(rep))])
        for t in chosen:
            es.add((min(i, t), max(i, t)))
        rep.extend(chosen)
        rep.extend([i] * m)
    return n, es


def g_hk(n, m, pt, rng):
    """Holme and Kim's growth (networkx's powerlaw_cluster_graph): preferential attachment as
    g_ba, except that after each attachment, with probability pt, the next friendship closes a
    triangle with a friend of the one just attached to.  Heavy-tailed degrees with clustering."""
    adj = {u: set() for u in range(1, n + 1)}
    rep = list(range(1, m + 1))
    for i in range(m + 1, n + 1):
        targets = set()
        while len(targets) < m:
            targets.add(rep[rng.randrange(len(rep))])
        targets = sorted(targets)
        rng.shuffle(targets)
        t = targets.pop()
        adj[i].add(t)
        adj[t].add(i)
        rep.append(t)
        count = 1
        while count < m:
            if rng.random() < pt:
                hood = sorted(w for w in adj[t] if w != i and w not in adj[i])
                if hood:
                    w = rng.choice(hood)
                    adj[i].add(w)
                    adj[w].add(i)
                    rep.append(w)
                    count += 1
                    continue
            while targets and targets[-1] in adj[i]:
                targets.pop()
            if not targets:
                break
            t = targets.pop()
            adj[i].add(t)
            adj[t].add(i)
            rep.append(t)
            count += 1
        rep.extend([i] * m)
    return n, {(min(u, v), max(u, v)) for u in adj for v in adj[u]}


def g_expander(n, d, rng):
    es = set()
    for u in range(1, n + 1):
        others = rng.sample([v for v in range(1, n + 1) if v != u], d) if n <= 2000 else None
        if others is None:
            others = set()
            while len(others) < d:
                v = rng.randint(1, n)
                if v != u:
                    others.add(v)
        for v in others:
            es.add((min(u, v), max(u, v)))
    return n, es


def family(a, rng):
    f = a.family
    if f == 'grid':
        return g_grid(a.rows, a.cols)
    if f == 'kleinberg':
        return g_kleinberg(a.rows, a.cols, a.q, a.exponent, rng)
    if f == 'ws':
        return g_ws(a.n, a.k, a.beta, rng)
    if f == 'ba':
        return g_ba(a.n, a.m, rng)
    if f == 'expander':
        return g_expander(a.n, a.d, rng)
    if f == 'hk':
        return g_hk(a.n, a.m, a.beta, rng)
    raise SystemExit(f'unknown family {f}')


def demand(n, adj, pmille, rng):
    author = rng.randint(1, n)
    active = {author} | adj[author]
    dq = deque(sorted(adj[author]))
    while dq:
        u = dq.popleft()
        for v in sorted(adj[u]):
            if v not in active and rng.randint(1, 1000) <= pmille:
                active.add(v)
                dq.append(v)
    roles = {u: ('author' if u == author else 'follower' if u in active else 'idle') for u in range(1, n + 1)}
    return author, roles

# ---------------------------------------------------------------------------
# The model


def simulate(n, edges, author, roles, rng, days=5.0, items=3, attempt_rate=1.0 / HOUR, approve_mean=0.0,
             starts=None, friend_joins=None, posted_times=None, start=0.0):
    """starts, friend_joins, posted_times: the building phase replayed (--sglp-starts); None, all at t=0."""
    adj = {u: [] for u in range(1, n + 1)}
    for u, v in edges:
        adj[u].append(v)
        adj[v].append(u)
    for u in adj:
        adj[u].sort()
    horizon = days * DAY
    parent = {}
    join = {}
    follows = {author}
    ev = []
    for f in adj[author]:
        if roles[f] == 'follower':
            parent[f] = author
            if friend_joins is None:
                join[f] = 0.0
                follows.add(f)
            elif f in friend_joins:
                heapq.heappush(ev, (friend_joins[f], 0, f, 1))
    attempts = {}
    refused = {}
    for u in range(1, n + 1):
        if roles[u] == 'follower' and u not in parent:
            if starts is None:
                heapq.heappush(ev, (start + rng.expovariate(attempt_rate), 0, u, 0))
            elif u in starts:
                heapq.heappush(ev, (starts[u], 0, u, 0))
    seq = 1
    while ev:
        t, _, u, kind = heapq.heappop(ev)
        if t > horizon:
            break
        if kind == 1:            # the approval of u's pointer arrives
            follows.add(u)
            join[u] = t
            continue
        if u in follows or not adj[u]:
            continue
        b = adj[u][rng.randrange(len(adj[u]))]
        attempts.setdefault(u, []).append((t, b))
        if b in follows:
            parent[u] = b
            if approve_mean > 0:
                heapq.heappush(ev, (t + rng.expovariate(1.0 / approve_mean), seq, u, 1))
            else:
                follows.add(u)
                join[u] = t
        else:
            refused[u] = refused.get(u, 0) + 1
            heapq.heappush(ev, (t + rng.expovariate(attempt_rate), seq, u, 0))
        seq += 1
    parent = {u: p for u, p in parent.items() if u in follows}
    # items: posted a day apart on average; held by each follower from max(post, its join, its parent's hold)
    posted = {}
    t = start
    for i in range(1, items + 1):
        t += rng.expovariate(1.0 / DAY)
        if t <= horizon:
            posted[f'item{i}'] = t
    if posted_times is not None:
        posted = {it: tp for it, tp in posted_times.items() if tp <= horizon}
    children = {}
    for c, p in parent.items():
        children.setdefault(p, []).append(c)
    receipts = {}
    copies = {}
    for it, tp in posted.items():
        hold = {author: tp}
        dq = deque([author])
        while dq:
            p = dq.popleft()
            for c in children.get(p, []):
                hc = max(hold[p], join[c])
                if hc <= horizon:
                    hold[c] = hc
                    receipts[(c, it)] = (p, hc)
                    copies[(c, it)] = 1
                    dq.append(c)
    return {
        'n': n, 'author': author, 'roles': roles, 'edges': sorted(edges),
        'parents': {u: [p] for u, p in parent.items()}, 'copies': copies, 'join': join,
        'posted': posted, 'receipts': receipts, 'attempts': attempts, 'refused': refused,
        'acts': {'labeled_point_friend': sum(len(v) for v in attempts.values())}, 'horizon': horizon,
        'start': start, 'built': None,
    }


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--from-sglp')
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
    ap.add_argument('--json')
    ap.add_argument('--record')
    ap.add_argument('--removal-trials', type=int, default=200)
    ap.add_argument('--approve-hours', type=float, default=0.0)
    ap.add_argument('--sglp-starts', action='store_true')
    ap.add_argument('--start-hours', type=float, default=0.0)
    a = ap.parse_args()
    replay = {}
    if a.from_sglp:
        rec = metrics.parse_sglp(a.from_sglp)
        n, edges, author, roles = rec['n'], set(map(tuple, rec['edges'])), rec['author'], rec['roles']
        if a.sglp_starts:
            replay = {'starts': {u: min(t for t, _ in v) for u, v in rec['attempts'].items() if v},
                      'friend_joins': {u: t for u, t in rec['join'].items() if u not in rec['attempts']},
                      'posted_times': dict(rec['posted'])}
    else:
        grng = random.Random(a.gseed)
        n, edges = family(a, grng)
        adj = {u: set() for u in range(1, n + 1)}
        for u, v in edges:
            adj[u].add(v)
            adj[v].add(u)
        author, roles = demand(n, adj, a.pmille, grng)
    run = simulate(n, edges, author, roles, random.Random(a.seed), days=a.days, items=a.items,
                   approve_mean=a.approve_hours * HOUR, start=a.start_hours * HOUR, **replay)
    m = metrics.compute(run, removal_trials=a.removal_trials)
    if a.json:
        json.dump(m, open(a.json, 'w'), indent=1, default=str)
    print(metrics.summary(run, m))


if __name__ == '__main__':
    main()
