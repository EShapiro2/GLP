#!/usr/bin/env python3
"""Half demand for every family at 100,000 and a million agents (16.12.2026), as feeds-topology's equal_demand.py
chose it at 10,000: for each family, size and graph seed, the pmille whose cascade (pysim.demand, from that graph
seed) makes the share of followers closest to the target.  equal_demand.py scans pmille 1..1000; here only a window
around the 10,000-agent pick, `--window` either side (the share is not monotone in pmille, each pmille being a
cascade of its own, but it is far from the target outside the window).  A pick further than `--tol` from the target
is marked not reached, and the next graph seed is tried, until `--want` seeds are reached or `--max-seed` passed.

The instance is then exactly overlays.instance(fam, gseed, pmille), which run_designs_rs.py builds.

usage: calibrate_big.py OUT.json [--sizes 100000,1000000] [--families ba,expander,kleinberg,grid] [--jobs 5]

The cascades run in Rust (feeds-sim's `gff_run --calibrate`, the same graphs and draws as Python's).
"""
import argparse
import json
import os
import sys
import time
from concurrent.futures import ProcessPoolExecutor


# the 10,000-agent half-demand picks (data/calibration.json, graph seeds 3-5), the centre of each window
CENTRE = {'ws': 305, 'ba': 217, 'expander': 237, 'kleinberg': 277, 'grid': 508}


def fam_of(family, n):
    side = int(round(n ** 0.5))
    return {'ws': dict(family='ws', n=n, k=6, beta=0.1),
            'ba': dict(family='ba', n=n, m=3),
            'expander': dict(family='expander', n=n, d=3),
            'kleinberg': dict(family='kleinberg', rows=side, cols=side, q=1),
            'grid': dict(family='grid', rows=side, cols=side)}[family]


HERE = os.path.dirname(os.path.abspath(__file__))
GFF_RUN = os.environ.get('GFF_RUN', os.path.join(HERE, '..', 'feeds-sim', 'target', 'release', 'gff_run'))


def one_rust(job):
    import subprocess
    import tempfile
    family, n, g, target, window, tol = job
    fam = fam_of(family, n)
    c = CENTRE[family]
    with tempfile.NamedTemporaryFile(suffix='.json') as tf:
        subprocess.run([GFF_RUN, '--calibrate'] + sum((['--' + k, str(v)] for k, v in fam.items()), [])
                       + ['--gseed', str(g), '--target', str(target), '--from', str(max(1, c - window)),
                          '--to', str(min(1000, c + window)), '--json', tf.name], check=True, stderr=subprocess.DEVNULL)
        r = json.load(open(tf.name))
    nn = r['n']
    return {'family': family, 'size': n, 'n': nn, 'fam': fam, 'graph_seed': g, 'target': target, 'pmille': r['pmille'],
            'share': r['share'], 'reached': abs(r['share'] - target) <= tol, 'seconds': round(r['seconds'], 1),
            'shares': {int(k): v for k, v in r['shares'].items()}, 'engine': 'rust'}


one = one_rust


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('out')
    ap.add_argument('--sizes', default='100000,1000000')
    ap.add_argument('--families', default='ba,expander,kleinberg,grid')
    ap.add_argument('--target', type=float, default=0.5)
    ap.add_argument('--tol', type=float, default=0.05)
    ap.add_argument('--window', type=int, default=40)
    ap.add_argument('--want', type=int, default=3)
    ap.add_argument('--first-seed', type=int, default=3)
    ap.add_argument('--max-seed', type=int, default=12)
    ap.add_argument('--jobs', type=int, default=5)
    a = ap.parse_args()
    res = json.load(open(a.out)) if os.path.exists(a.out) else []
    done = {(r['family'], r['size'], r['graph_seed']) for r in res}
    groups = [(f, int(n)) for n in a.sizes.split(',') for f in a.families.split(',')]
    next_seed = {gr: a.first_seed for gr in groups}

    def reached(gr):
        return sum(1 for r in res if (r['family'], r['size']) == gr and r['reached'])

    with ProcessPoolExecutor(max_workers=a.jobs) as ex:
        while True:
            jobs = []
            for gr in groups:
                need = a.want - reached(gr)
                while need > 0 and next_seed[gr] <= a.max_seed:
                    g = next_seed[gr]
                    next_seed[gr] += 1
                    if (gr[0], gr[1], g) in done:
                        continue
                    jobs.append((gr[0], gr[1], g, a.target, a.window, a.tol))
                    need -= 1
            if not jobs:
                break
            for r in ex.map(one, jobs):
                res.append(r)
                print(f"{r['family']} {r['size']} g{r['graph_seed']}: pmille {r['pmille']} share {r['share']:.4f}"
                      f"{'' if r['reached'] else ' (not reached)'} ({r['seconds']} s)", flush=True)
                json.dump(res, open(a.out, 'w'), indent=0)


if __name__ == '__main__':
    main()
