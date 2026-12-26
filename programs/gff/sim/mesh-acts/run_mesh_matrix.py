#!/usr/bin/env python3
"""Mesh Feeds' versions, and Feeds (pysim.py), on the equal-demand instances (feeds-topology's
eqdemand10k/calibration.json), several at a time, each run's json in <outdir>; then a table.

usage: run_mesh_matrix.py <outdir> [--cells ws10k_k6b01_d50,...] [--gseeds 3,4,5] [--seeds 1] [--versions feeds,mesh]
                          [--record NAME=DIR ...] [--calibration FILE] [--days 5] [--items 3] [--pick first|random]
                          [--jobs 6] [--table-only]

A version is feeds (pysim.py itself) or the name of a contract's cascade record: mesh is Mesh Feeds as
../record.sh prints it from programs/gff (or GFF_RECORD); --record NAME=DIR adds another (NAME with no '-'), e.g.
--record v8=<record dir> --versions feeds,mesh,v8.  The instances are data/calibration.json beside this file,
a copy of feeds-topology's eqdemand10k/calibration.json of 2026-12-06, unless --calibration names another.  The acts
counted as building the mesh (MEMBERSHIP) and as delivering (DELIVERY) are Mesh Feeds' names; a contract with other
acts needs them added there.

A run with a json is not run again.  The table: per cell and version, the mean over runs of the overlay's measures
(metrics.py) and of the acts, attempts per follower split into committed, refused and yielded (yields are this
model's upper bound, as mesh_acts.py says).  Yuval Lande, 2026-12-07.
"""
import argparse
import json
import os
import subprocess
import sys
from collections import defaultdict
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
TOPO = os.environ.get('GFF_TOPOLOGY', os.path.join(HERE, 'topology'))
CAL = os.path.join(HERE, 'data', 'calibration.json')
FAMS = {
    'grid100x100': ['--family', 'grid', '--rows', '100', '--cols', '100'],
    'kleinberg100q1': ['--family', 'kleinberg', '--rows', '100', '--cols', '100', '--q', '1', '--exponent', '2'],
    'ws10k_k6b01': ['--family', 'ws', '--n', '10000', '--k', '6', '--beta', '0.1'],
    'ba10k_m3': ['--family', 'ba', '--n', '10000', '--m', '3'],
    'exp10k_d3': ['--family', 'expander', '--n', '10000', '--d', '3'],
}
RECORDS = {'mesh': os.environ.get('GFF_RECORD', os.path.join(HERE, '..', 'records', 'Mesh-Feeds'))}
MEMBERSHIP = {'join', 'link', 'splice', 'ask', 'walk', 'grant', 'pass', 'pass_when_full', 'return',
              'return_when_full', 'leave', 'unlink',
              'decline', 'decline_as_a_friend_of_the_author', 'pass_later',               # v4
              'withdraw', 'withdraw_when_passed', 'leave_linked_partners', 'unlink_as_a_friend_of_the_author'}              # v5
DELIVERY = {'deliver', 'deliver_from_the_author'}


def jobs_for(a):
    cal = json.load(open(a.calibration))
    records = dict(RECORDS)
    for r in a.record:
        k, d = r.split('=', 1)
        if '-' in k or k == 'feeds':
            raise SystemExit(f'--record {r}: the name may not be feeds or hold a -')
        records[k] = os.path.abspath(d)
    cells = a.cells.split(',')
    gseeds = [int(x) for x in a.gseeds.split(',')]
    out = []
    for r in cal:
        if r['cell'] in cells and r['graph_seed'] in gseeds:
            fam = r['cell'].rsplit('_d', 1)[0]
            for s in [int(x) for x in a.seeds.split(',')]:
                for v in a.versions.split(','):
                    name = f"{v}-{r['cell']}-g{r['graph_seed']}-s{s}"
                    common = FAMS[fam] + ['--pmille', str(r['pmille']), '--gseed', str(r['graph_seed']),
                                          '--seed', str(s), '--days', str(a.days), '--items', str(a.items),
                                          '--removal-trials', '50']
                    if v == 'feeds':
                        cmd = [sys.executable, os.path.join(TOPO, 'pysim.py')] + common
                    else:
                        cmd = [sys.executable, os.path.join(HERE, 'mesh_acts.py'), records[v], '--quiet',
                               '--pick', a.pick] + common
                    out.append((name, r['cell'], v, cmd))
    return out


def run_one(outdir, job):
    name, cell, v, cmd = job
    js = os.path.join(outdir, name + '.json')
    if os.path.exists(js):
        return name, 'kept'
    p = subprocess.run(cmd + ['--json', js + '.tmp'], capture_output=True, text=True)
    open(os.path.join(outdir, name + '.txt'), 'w').write(p.stdout + p.stderr)
    if p.returncode == 0:
        os.replace(js + '.tmp', js)
        return name, 'done'
    return name, f'failed {p.returncode}'


def g(d, *ks):
    for k in ks:
        if not isinstance(d, dict) or k not in d:
            return None
        d = d[k]
    return d


def table(outdir, jobs):
    rows = defaultdict(list)
    for name, cell, v, _ in jobs:
        js = os.path.join(outdir, name + '.json')
        if os.path.exists(js):
            rows[(cell, v)].append(json.load(open(js)))
    lines = []
    hdr = ('| cell | version | runs | depth mean (max) | stretch / best tree | robust random / targeted | 90% joined (h) '
           '| links / follower | known beyond friends | follow attempts / follower | mesh acts / follower: committed, '
           'refused, yielded | deliver per receipt: committed, refused, yielded '
           '| copies per post: author / busiest other / p99 (offers) |')
    lines.append(hdr)
    lines.append('|' + '---|' * (hdr.count('|') - 1))
    for (cell, v), rs in sorted(rows.items()):
        def mean(f):
            xs = [f(r) for r in rs]
            xs = [x for x in xs if x is not None]
            return sum(xs) / len(xs) if xs else None

        def f(x, p=2):
            return '–' if x is None else f'{x:.{p}f}'
        if v == 'feeds':
            m = lambda r: r
        else:
            m = lambda r: r['metrics']
        dep = mean(lambda r: g(m(r), 'paths', 'overlay_depth', 'mean'))
        dmax = mean(lambda r: g(m(r), 'paths', 'overlay_depth', 'max'))
        st = mean(lambda r: g(m(r), 'paths', 'stretch_over_best_tree', 'mean'))
        rr = mean(lambda r: g(m(r), 'robustness', 'still_connected_after_removal', '0.1', 'random'))
        rt = mean(lambda r: g(m(r), 'robustness', 'still_connected_after_removal', '0.1', 'targeted'))
        j90 = mean(lambda r: g(m(r), 'time', 'join_hour', 'p90'))
        fol = mean(lambda r: g(m(r), 'demand', 'followers'))
        fa = mean(lambda r: g(m(r), 'formation', 'attempts_per_follower', 'mean'))
        if v == 'feeds':
            links = known = None
            macts = dacts = None
            # Feeds: each child takes one copy from its parent, so copies per post are children, and offers are copies
            la = mean(lambda r: g(r, 'load', 'author_children'))
            lb = mean(lambda r: g(r, 'load', 'children', 'max'))
            lp = mean(lambda r: g(r, 'load', 'children', 'p99'))
            load = f'{f(la, 1)} / {f(lb, 1)} / {f(lp, 1)}'
        else:
            if all('load' in r and r['load']['mean'] for r in rs):
                L = lambda k: mean(lambda r: r['load']['mean'][k])
                load = (f"{f(L('author_copies'), 1)} / {f(L('busiest_copies'), 1)} / {f(L('p99_copies'), 1)} "
                        f"({f(L('author_offers'), 1)} / {f(L('busiest_offers'), 1)} / {f(L('p99_offers'), 1)})")
            else:
                load = None
            links = mean(lambda r: r['mesh']['links_per_follower_mean'])
            known = mean(lambda r: r['mesh']['known_beyond_friends_mean'])

            def acts(r, group, per):
                c = defaultdict(int)
                for a in r['acts']:
                    if a['act'] in group:
                        for k in ('committed', 'refused', 'yielded'):
                            c[k] += a[k]
                d = per(r)
                return tuple(c[k] / max(1, d) for k in ('committed', 'refused', 'yielded'))
            ma = [acts(r, MEMBERSHIP, lambda r: r['mesh']['followers']) for r in rs]
            da = [acts(r, DELIVERY, lambda r: r['mesh']['receipts']) for r in rs]
            macts = tuple(sum(x[i] for x in ma) / len(ma) for i in range(3))
            dacts = tuple(sum(x[i] for x in da) / len(da) for i in range(3))

        lines.append(f'| {cell} | {v} | {len(rs)} | {f(dep)} ({f(dmax, 0)}) | {f(st)} | {f(rr)} / {f(rt)} | {f(j90, 1)} '
                     f'| {f(links)} | {f(known)} | {f(fa, 1)} | '
                     + ('–' if macts is None else ', '.join(f(x) for x in macts)) + ' | '
                     + ('–' if dacts is None else ', '.join(f(x) for x in dacts)) + ' | '
                     + ('–' if load is None else load) + ' |')
    return '\n'.join(lines)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('outdir')
    ap.add_argument('--cells', default='ws10k_k6b01_d50,ba10k_m3_d50,kleinberg100q1_d50,exp10k_d3_d50,grid100x100_d50')
    ap.add_argument('--gseeds', default='3,4,5')
    ap.add_argument('--seeds', default='1')
    ap.add_argument('--versions', default='feeds,mesh')
    ap.add_argument('--record', action='append', default=[], metavar='NAME=DIR')
    ap.add_argument('--calibration', default=CAL)
    ap.add_argument('--days', type=float, default=5.0)
    ap.add_argument('--items', type=int, default=3)
    ap.add_argument('--pick', choices=('first', 'random'), default='first')
    ap.add_argument('--jobs', type=int, default=6)
    ap.add_argument('--table-only', action='store_true')
    a = ap.parse_args()
    os.makedirs(a.outdir, exist_ok=True)
    jobs = jobs_for(a)
    if not a.table_only:
        with ThreadPoolExecutor(a.jobs) as ex:
            for name, st in ex.map(lambda j: run_one(a.outdir, j), jobs):
                print(name, st, flush=True)
    t = table(a.outdir, jobs)
    open(os.path.join(a.outdir, 'table.md'), 'w').write(t + '\n')
    print(t)


if __name__ == '__main__':
    main()
