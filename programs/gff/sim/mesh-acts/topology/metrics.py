#!/usr/bin/env python3
"""The metrics of one run of Feeds on a social graph (programs/sglp/gff/topology/README.md).

usage: metrics.py <log> [--draw <draw>] [--json <out.json>] [--quiet]

A run is read into a plain record (parse_sglp), and every metric is computed
from that record alone (compute), so that a run of another simulator gives
the same metrics once it is put into the same record.  The record:

  n            the number of agents, 1..n
  author       the author's number
  roles        {agent: 'author' | 'follower' | 'idle'}; the followers are the demand D
  edges        [(u, v)], the friendships at the end, u < v
  parents      {agent: [parent, ...]}, the agents each points to with the author's label at the end
  copies       {(agent, item): k}, the copies of an item an agent holds at the end
  join         {agent: time}, when an agent's first pointer labelled by the author appeared
  posted       {item: time}, when the author came to hold each item
  receipts     {(agent, item): (sender, time)}, when and from whom each agent first held each item
  attempts     {agent: [(time, through)]}, its proposals to point with the author's label
  refused      {agent: k}, its own proposals to point with the author's label that were refused
  acts         {act: k}, every proposal of the run by act
  horizon      the clock at the end
  start        when the persons begin to follow and post (a common start; 0 if none); M3's join
               hours are counted from it
  built        when the last friendship of the end's graph first showed (sGLP runs; None if not known)

Pure Python: no numpy or networkx.
"""
import argparse
import json
import math
import random
import re
import sys
from collections import Counter, defaultdict, deque

# ---------------------------------------------------------------------------
# Reading an sGLP run of programs/sglp/gff/feeds_topology.glp.in

ITEM_FROM = re.compile(r'item_from\(speech\(utterance\("?([^")]*)"?\), (p\d+)\), (p\d+), (p\d+)\)')
PULLED = re.compile(r'(?<![_a-z])pulled\(speech\(utterance\("?([^")]*)"?\), (p\d+)\), (p\d+), (p\d+)\)')   # Lazy Feeds:2, Pull (a draft, branch yuval/gff-tree-contract): an item taken from a friend who announced it
ITEM = re.compile(r'(?<![_a-z])item\(speech\(utterance\("?([^")]*)"?\), (p\d+)\), (p\d+)\)')
POINTER = re.compile(r'(?<![_a-z])pointer\((p\d+), (p\d+)\)')
FRIEND = re.compile(r'(?<![_a-z])friend\((p\d+)\)')


def num(key):
    return int(key[1:])


def view_atoms(term):
    """The atoms of view(Me, Atoms, Friends, Approved, Tabs): the text of its second argument."""
    i = term.index('[')
    depth = 0
    for j in range(i, len(term)):
        c = term[j]
        if c == '[':
            depth += 1
        elif c == ']':
            depth -= 1
            if depth == 0:
                return term[i + 1:j]
    return term[i + 1:]


def parse_sglp(log_path, draw_path=None):
    if draw_path is None:
        draw_path = log_path[:-4] + '.draw' if log_path.endswith('.log') else log_path + '.draw'
    roles = {}
    for line in open(draw_path):
        t = line.split()
        if len(t) >= 3 and t[0] == 'agent':
            prof = t[2]
            roles[int(t[1])] = prof[3:] if prof.startswith('fd_') else prof
    n = len(roles)
    authors = [a for a, r in roles.items() if r == 'author']
    if len(authors) != 1:
        raise SystemExit(f'{draw_path}: {len(authors)} authors, not one')
    author = authors[0]
    akey_num = author
    last = {}
    join = {}
    posted = {}
    receipts = {}
    attempts = defaultdict(list)
    refused = Counter()
    acts = Counter()
    horizon = 0.0
    fseen = {}
    for line in open(log_path):
        f = line.rstrip('\n').split('\t')
        if len(f) == 1 and f[0]:
            try:
                horizon = float(f[0])
            except ValueError:
                pass
            continue
        if len(f) != 4:
            continue
        t, agent, ty, term = float(f[0]), int(f[1]), f[2], f[3]
        horizon = max(horizon, t)
        if ty.startswith('Request'):
            m = re.match(r'propose\((\w+)\(', term)
            if not m:
                continue
            acts[m.group(1)] += 1
            if m.group(1) == 'labeled_point_friend':
                ks = re.findall(r'p\d+', term)
                if len(ks) == 3 and num(ks[2]) == akey_num:
                    attempts[agent].append((t, num(ks[1])))
        elif ty == 'output' and term.startswith('refused('):
            m = re.match(r'refused\((\w+)\((p\d+)', term)
            if m and m.group(1) == 'labeled_point_friend' and num(m.group(2)) == agent:
                refused[agent] += 1
        elif ty == 'output' and term.startswith('view('):
            atoms = view_atoms(term)
            last[agent] = atoms
            for k in FRIEND.findall(atoms):
                fseen.setdefault((agent, num(k)), t)
            if agent not in join:
                for b, d in POINTER.findall(atoms):
                    if num(d) == akey_num:
                        join[agent] = t
                        break
            for m in list(ITEM_FROM.finditer(atoms)) + list(PULLED.finditer(atoms)):
                it, feed, sender = m.group(1), num(m.group(3)), num(m.group(4))
                if feed == akey_num and (agent, it) not in receipts:
                    receipts[(agent, it)] = (sender, t)
            if agent == author:
                for m in ITEM.finditer(atoms):
                    it, feed = m.group(1), num(m.group(3))
                    if feed == akey_num and it not in posted:
                        posted[it] = t
    edges = set()
    parents = {}
    copies = {}
    for a, atoms in last.items():
        for k in FRIEND.findall(atoms):
            b = num(k)
            if a != b:
                edges.add((min(a, b), max(a, b)))
        ps = [num(b) for b, d in POINTER.findall(atoms) if num(d) == akey_num and num(b) != a]
        if ps and a != author:
            parents[a] = sorted(set(ps))
        c = Counter(m.group(1) for m in ITEM_FROM.finditer(atoms) if num(m.group(3)) == akey_num)
        for it, k in c.items():
            copies[(a, it)] = k
    return {
        'n': n, 'author': author, 'roles': roles, 'edges': sorted(edges), 'parents': parents,
        'copies': copies, 'join': join, 'posted': posted, 'receipts': receipts,
        'attempts': dict(attempts), 'refused': dict(refused), 'acts': dict(acts), 'horizon': horizon,
        'start': 0.0, 'built': max((fseen[(a, num(k))] for a, atoms in last.items() for k in FRIEND.findall(atoms)
                                    if (a, num(k)) in fseen), default=None),
    }

# ---------------------------------------------------------------------------
# Small statistics


def stats(xs):
    xs = sorted(x for x in xs if x is not None and not (isinstance(x, float) and math.isinf(x)))
    if not xs:
        return {'count': 0}
    k = len(xs)

    def q(p):
        return xs[min(k - 1, int(math.floor(p * (k - 1) + 0.5)))]
    return {'count': k, 'mean': sum(xs) / k, 'median': q(0.5), 'p90': q(0.9), 'p99': q(0.99),
            'min': xs[0], 'max': xs[-1]}


def gini(xs):
    xs = sorted(xs)
    k = len(xs)
    s = sum(xs)
    if k == 0 or s == 0:
        return 0.0
    cum = sum((i + 1) * x for i, x in enumerate(xs))
    return (2 * cum) / (k * s) - (k + 1) / k


def bfs(adj, src, allowed=None):
    dist = {src: 0}
    dq = deque([src])
    while dq:
        u = dq.popleft()
        for v in adj[u]:
            if v not in dist and (allowed is None or v in allowed):
                dist[v] = dist[u] + 1
                dq.append(v)
    return dist

# ---------------------------------------------------------------------------
# The social graph


def graph_measures(n, adj, rng, max_sources=400):
    nodes = list(range(1, n + 1))
    deg = {u: len(adj[u]) for u in nodes}
    m = sum(deg.values()) // 2
    ds = [deg[u] for u in nodes]
    mean_deg = sum(ds) / n if n else 0
    var = sum((d - mean_deg) ** 2 for d in ds) / n if n else 0
    # clustering
    local = []
    tri2 = 0
    triples = 0
    for u in nodes:
        k = deg[u]
        if k < 2:
            local.append(0.0)
            continue
        nb = adj[u]
        links = sum(1 for v in nb for w in adj[v] if w in nb) // 2
        local.append(2 * links / (k * (k - 1)))
        tri2 += links
        triples += k * (k - 1) // 2
    # distances
    sources = nodes if n <= max_sources else rng.sample(nodes, max_sources)
    tot = cnt = diam = 0
    comp_sizes = []
    seen = set()
    for u in nodes:
        if u not in seen:
            d = bfs(adj, u)
            seen.update(d)
            comp_sizes.append(len(d))
    for s in sources:
        d = bfs(adj, s)
        for v, x in d.items():
            if v != s:
                tot += x
                cnt += 1
                diam = max(diam, x)
    # degree assortativity (Pearson over edge ends)
    xs, ys = [], []
    for u in nodes:
        for v in adj[u]:
            xs.append(deg[u])
            ys.append(deg[v])
    assort = pearson(xs, ys)
    return {
        'n': n, 'friendships': m, 'degree': stats(ds), 'degree_cv': math.sqrt(var) / mean_deg if mean_deg else 0,
        'clustering_mean_local': sum(local) / n if n else 0,
        'transitivity': tri2 / triples if triples else 0,
        'components': len(comp_sizes), 'largest_component': max(comp_sizes) if comp_sizes else 0,
        'mean_distance': tot / cnt if cnt else None,
        'diameter' + ('' if n <= max_sources else '_sampled'): diam,
        'assortativity': assort,
        'spectral_gap': spectral_gap(nodes, adj, deg, rng),
    }


def pearson(xs, ys):
    k = len(xs)
    if k < 2:
        return None
    mx, my = sum(xs) / k, sum(ys) / k
    sxy = sum((x - mx) * (y - my) for x, y in zip(xs, ys))
    sx = math.sqrt(sum((x - mx) ** 2 for x in xs))
    sy = math.sqrt(sum((y - my) ** 2 for y in ys))
    return sxy / (sx * sy) if sx and sy else None


def spectral_gap(nodes, adj, deg, rng, iters=1000):
    """1 - lambda_2 of the random walk, by power iteration on (I + D^-1/2 A D^-1/2)/2
    with the top eigenvector (sqrt of the degrees) projected out.  None if a node is isolated."""
    if any(deg[u] == 0 for u in nodes) or len(nodes) < 3:
        return None
    sq = {u: math.sqrt(deg[u]) for u in nodes}
    norm1 = math.sqrt(sum(deg[u] for u in nodes))
    v1 = {u: sq[u] / norm1 for u in nodes}
    x = {u: rng.random() - 0.5 for u in nodes}
    mu = 0.0
    for _ in range(iters):
        dot = sum(x[u] * v1[u] for u in nodes)
        x = {u: x[u] - dot * v1[u] for u in nodes}
        y = {u: 0.5 * x[u] + 0.5 * sum(x[v] / (sq[u] * sq[v]) for v in adj[u]) for u in nodes}
        nrm = math.sqrt(sum(val * val for val in y.values()))
        if nrm == 0:
            return None
        new_mu = nrm / math.sqrt(sum(val * val for val in x.values()))
        x = {u: y[u] / nrm for u in nodes}
        if abs(new_mu - mu) < 1e-9:
            mu = new_mu
            break
        mu = new_mu
    lam2 = 2 * mu - 1
    return 1 - lam2

# ---------------------------------------------------------------------------
# The overlay and the metrics


def overlay_depths(author, parents, alive=None):
    """Depth of each agent in the overlay: hops to the author through its pointers, the least
    over its parents; agents in alive only (all if None).  Agents with no path are absent."""
    children = defaultdict(list)
    for c, ps in parents.items():
        for p in ps:
            children[p].append(c)
    if alive is not None and author not in alive:
        return {}
    depth = {author: 0}
    dq = deque([author])
    while dq:
        u = dq.popleft()
        for c in children[u]:
            if c not in depth and (alive is None or c in alive):
                depth[c] = depth[u] + 1
                dq.append(c)
    return depth


def item_hops(author, receipts, item):
    """Hops by which each holder got item, following the senders back to the author."""
    sender = {a: s for (a, it), (s, _) in receipts.items() if it == item}
    hops = {author: 0}

    def h(a, seen=()):
        if a in hops:
            return hops[a]
        if a not in sender or a in seen:
            return math.inf
        x = 1 + h(sender[a], seen + (a,))
        hops[a] = x
        return x
    for a in sender:
        h(a)
    return hops


def capped_tree(author, adj, members, best, cap):
    """A greedy yardstick for depth under a fan-out cap: members in order of their best-tree
    distance, each taking the shallowest neighbour already placed with room for a child."""
    depth = {author: 0}
    load = Counter()
    order = sorted((best[v], v) for v in members if v != author and v in best)
    for _, v in order:
        cands = [(depth[u], u) for u in adj[v] if u in depth and load[u] < cap]
        if cands:
            d, u = min(cands)
            depth[v] = d + 1
            load[u] += 1
    placed = [depth[v] for v in members if v != author and v in depth]
    return {'cap': cap, 'placed_share': len(placed) / max(1, len(members) - 1), 'depth': stats(placed)}


def compute(run, seed=0, removal_trials=200):
    rng = random.Random(seed)
    n, a = run['n'], run['author']
    adj = {u: set() for u in range(1, n + 1)}
    for u, v in run['edges']:
        adj[u].add(v)
        adj[v].add(u)
    roles = run['roles']
    D = sorted(u for u, r in roles.items() if r == 'follower')
    Dset = set(D)
    parents = {u: ps for u, ps in run['parents'].items()}
    out = {'graph': graph_measures(n, adj, rng)}

    # demand
    dist_g = bfs(adj, a)
    members = Dset | {a}
    best = bfs(adj, a, allowed=members)
    fol_sub = {u: adj[u] & Dset for u in D}
    out['demand'] = {
        'followers': len(D), 'share': len(D) / n if n else 0,
        'author_degree': len(adj[a]),
        'connected_through_followers': sum(1 for u in D if u in best) / max(1, len(D)),
        'clustering_among_followers': (sum(
            (2 * (sum(1 for v in fol_sub[u] for w in fol_sub[v] if w in fol_sub[u]) // 2)) /
            (len(fol_sub[u]) * (len(fol_sub[u]) - 1)) for u in D if len(fol_sub[u]) >= 2) / len(D)) if D else 0,
        'social_distance': stats([dist_g.get(u, math.inf) for u in D]),
        'best_tree_depth': stats([best.get(u, math.inf) for u in D]),
    }

    # M1 reach
    depth = overlay_depths(a, parents)
    following = [u for u in D if u in parents]
    connected = [u for u in D if u in depth]
    items = sorted(run['posted'], key=lambda it: run['posted'][it])
    holding = {it: sum(1 for u in D if (u, it) in run['receipts']) / max(1, len(D)) for it in items}
    by_dist = defaultdict(lambda: [0, 0])
    for u in D:
        d = dist_g.get(u, math.inf)
        by_dist[d][0] += 1
        by_dist[d][1] += 1 if u in depth else 0
    out['reach'] = {
        'following': len(following) / max(1, len(D)),
        'connected': len(connected) / max(1, len(D)),
        'holding_each_item': holding,
        'holding_all_items': (sum(1 for u in D if all((u, it) in run['receipts'] for it in items)) / max(1, len(D))) if items else None,
        'connected_by_social_distance': {str(d): {'followers': c, 'connected': k / c} for d, (c, k) in sorted(by_dist.items())},
        'items_posted': len(items),
    }

    # M2 path length
    hops_items = {it: item_hops(a, run['receipts'], it) for it in items}
    per_item = {it: stats([h[u] for u in D if u in h]) for it, h in hops_items.items()}
    dep = [depth[u] for u in D if u in depth]
    out['paths'] = {
        'overlay_depth': stats(dep),
        'hops_by_item': per_item,
        'stretch_over_social_graph': stats([depth[u] / dist_g[u] for u in D if u in depth and dist_g.get(u)]),
        'stretch_over_best_tree': stats([depth[u] / best[u] for u in D if u in depth and best.get(u)]),
        'direct_to_author': sum(1 for u in D if a in parents.get(u, [])) / max(1, len(D)),
    }

    # M3 time
    arrive = [(t - run['posted'][it]) / 3600 for (u, it), (_, t) in run['receipts'].items() if u in Dset and it in run['posted']]
    start = run.get('start', 0.0) or 0.0
    joins = sorted(max(0.0, run['join'][u] - start) for u in D if u in run['join'])

    def at_share(p):
        if not joins:
            return None
        k = int(math.ceil(p * len(joins))) - 1
        return joins[max(0, k)] / 3600
    out['time'] = {
        'arrival_hours_after_post': stats(arrive),
        'join_hour': stats([max(0.0, run['join'][u] - start) / 3600 for u in D if u in run['join']]),
        'start_hour': start / 3600,
        'graph_built_hour': run['built'] / 3600 if run.get('built') is not None else None,
        'hour_50pct_of_eventual': at_share(0.5), 'hour_90pct_of_eventual': at_share(0.9),
        'hour_99pct_of_eventual': at_share(0.99), 'horizon_hours': run['horizon'] / 3600,
    }

    # M4 copies
    cps = [k for (u, it), k in run['copies'].items() if u in Dset]
    out['copies'] = stats(cps)

    # M5 fan-out
    children = Counter()
    for u, ps in parents.items():
        for p in ps:
            children[p] += 1
    relayers = [u for u in members]
    fan = [children[u] for u in relayers]
    sends = sorted(fan, reverse=True)
    top = max(1, int(math.ceil(0.01 * len(sends))))
    out['load'] = {
        'author_children': children[a], 'children': stats(fan), 'gini': gini(fan),
        'followers_relaying': sum(1 for u in D if children[u] > 0) / max(1, len(D)),
        'top1pct_share_of_sends': sum(sends[:top]) / max(1, sum(sends)),
        'idle_relaying': sum(1 for u, r in roles.items() if r == 'idle' and children[u] > 0),
    }

    # M7 static robustness, M9 cut off
    base = set(connected)
    others = [u for u in range(1, n + 1) if u != a]
    rob = {}
    for f in (0.01, 0.05, 0.1, 0.2):
        k = max(1, int(round(f * len(others))))
        acc = []
        for _ in range(removal_trials):
            dead = set(rng.sample(others, min(k, len(others))))
            alive = set(range(1, n + 1)) - dead
            dd = overlay_depths(a, parents, alive)
            rem = [u for u in base if u not in dead]
            if rem:
                acc.append(sum(1 for u in rem if u in dd) / len(rem))
        top_fan = sorted((u for u in others), key=lambda u: -children[u])[:min(k, len(others))]
        top_fan_set = set(top_fan)
        alive = set(range(1, n + 1)) - top_fan_set
        dd = overlay_depths(a, parents, alive)
        rem = [u for u in base if u not in top_fan_set]
        rob[str(f)] = {'random': sum(acc) / len(acc) if acc else None,
                       'targeted': (sum(1 for u in rem if u in dd) / len(rem)) if rem else None}
    out['robustness'] = {
        'still_connected_after_removal': rob,
        'two_or_more_parents': sum(1 for u in D if len(parents.get(u, [])) >= 2) / max(1, len(D)),
        'cut_off': sum(1 for u in D if u in parents and u not in depth) / max(1, len(D)),
    }

    # M10 formation cost, M12 exposure
    att = run['attempts']
    out['formation'] = {
        'attempts_per_follower': stats([len(att.get(u, [])) for u in D]),
        'refused_per_follower': stats([run['refused'].get(u, 0) for u in D]),
        'attempts_total': sum(len(v) for v in att.values()),
        'acts': run['acts'],
        'last_join_hour': (max(joins) / 3600) if joins else None,
    }
    exposed = []
    for u in D:
        s = {b for _, b in att.get(u, [])} | set(parents.get(u, []))
        exposed.append(len(s))
    out['exposure'] = {'people_who_learned': stats(exposed), 'author_learns': out['paths']['direct_to_author']}

    # reference overlays
    flood = [len(adj[u] & members) for u in D]
    out['reference'] = {
        'best_tree': out['demand']['best_tree_depth'],
        'star': {'depth': 1, 'author_children': len(D)},
        'capped_greedy': [capped_tree(a, adj, members, best, c) for c in (3, 5, 10)],
        'flooding_copies': stats(flood),
    }
    return out

# ---------------------------------------------------------------------------


def fmt(x, nd=2):
    if x is None:
        return '-'
    if isinstance(x, float):
        return f'{x:.{nd}f}'
    return str(x)


def summary(run, m):
    g, dm, r, p, ld, rb, fm = m['graph'], m['demand'], m['reach'], m['paths'], m['load'], m['robustness'], m['formation']
    lines = [
        f"graph: n {g['n']}, friendships {g['friendships']}, degree mean {fmt(g['degree'].get('mean'))} max {g['degree'].get('max')}, "
        f"clustering {fmt(g['clustering_mean_local'])}, mean distance {fmt(g['mean_distance'])}, spectral gap {fmt(g['spectral_gap'], 3)}",
        f"demand: {dm['followers']} followers ({fmt(100 * dm['share'], 0)}%), author degree {dm['author_degree']}, "
        f"best-tree depth mean {fmt(dm['best_tree_depth'].get('mean'))} max {dm['best_tree_depth'].get('max')}",
        f"M1 reach: following {fmt(100 * r['following'], 1)}%, connected {fmt(100 * r['connected'], 1)}%, "
        f"holding all {r['items_posted']} items {fmt(100 * r['holding_all_items'], 1) if r['holding_all_items'] is not None else '-'}%",
        f"M2 depth: mean {fmt(p['overlay_depth'].get('mean'))} p90 {p['overlay_depth'].get('p90')} max {p['overlay_depth'].get('max')}; "
        f"stretch over best tree {fmt(p['stretch_over_best_tree'].get('mean'))}, over social graph {fmt(p['stretch_over_social_graph'].get('mean'))}",
        f"M5 load: author children {ld['author_children']}, max children {ld['children'].get('max')}, gini {fmt(ld['gini'])}, "
        f"followers relaying {fmt(100 * ld['followers_relaying'], 0)}%",
        f"M7 robustness (10% removed): random {fmt(rb['still_connected_after_removal']['0.1']['random'])}, "
        f"targeted {fmt(rb['still_connected_after_removal']['0.1']['targeted'])}; cut off {fmt(rb['cut_off'])}",
        f"M10 formation: attempts/follower mean {fmt(fm['attempts_per_follower'].get('mean'))}, refused mean "
        f"{fmt(fm['refused_per_follower'].get('mean'))}, 90% joined by hour {fmt(m['time']['hour_90pct_of_eventual'], 1)}",
        f"M12 exposure: people who learned, mean {fmt(m['exposure']['people_who_learned'].get('mean'))}",
    ]
    return '\n'.join(lines)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('log')
    ap.add_argument('--draw')
    ap.add_argument('--json')
    ap.add_argument('--quiet', action='store_true')
    ap.add_argument('--start-hours', type=float, default=0.0, help="the source's common start, M3's origin")
    args = ap.parse_args()
    run = parse_sglp(args.log, args.draw)
    run['start'] = args.start_hours * 3600
    m = compute(run)
    if args.json:
        with open(args.json, 'w') as fh:
            json.dump(m, fh, indent=1, default=str)
    if not args.quiet:
        print(summary(run, m))


if __name__ == '__main__':
    main()
