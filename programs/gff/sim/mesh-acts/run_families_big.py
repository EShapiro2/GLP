#!/usr/bin/env python3
"""Every design on every family at 100,000 and a million agents, all in Rust (16.12.2026): feeds-sim's gff_run, one
Rust process that builds the graph and the followers, forms the mesh on the Mesh Feeds core from the contract's record,
and forms, delivers and measures Feeds, Short, Resilient and Backchannel Feeds, on the half-demand instances that
calibrate_big.py chose.  This script only starts the runs; it simulates nothing.  The 10,000-agent comparison on the same five
families is charts-1412/designs/ (run_designs.py); Watts-Strogatz at these sizes is designs-rs/runs/.

usage: run_families_big.py CAL.json OUTDIR [--sizes 100000,1000000] [--families ...] [--jobs-100k 6] [--jobs-1m 4]
                           [--seeds 3]

A run whose json exists is skipped.  Forming days start at DAYS (the grid's at 10,000 was 14) and are doubled,
up to --max-days, while Feeds or the mesh leaves more than 0.1% of the followers out; every try is kept as
<name>-d<days>.json and the last as <name>.json.  gff_run takes about 3 GB at a million (run_designs_rs.py 6.5).
"""
import argparse
import json
import os
import subprocess
import sys
import time
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
GFF_RUN = os.environ.get('GFF_RUN', os.path.join(HERE, '..', 'feeds-sim', 'target', 'release', 'gff_run'))
RECORD = os.environ.get('GFF_RECORD', os.path.join(HERE, '..', 'records', 'Mesh-Feeds'))
# each run's time and memory by /usr/bin/time where there is one: -l on macOS, -v on Linux (GNU time)
TIME = ['/usr/bin/time', '-l' if sys.platform == 'darwin' else '-v'] if os.path.exists('/usr/bin/time') else []
DAYS = {('grid', 100000): 40, ('grid', 1000000): 120}
SHORT = {'ba': 'ba{n}_m3', 'expander': 'exp{n}_d3', 'kleinberg': 'kleinberg{side}q1', 'grid': 'grid{side}x{side}',
         'ws': 'ws{n}'}


def name(r):
    side = int(round(r['size'] ** 0.5))
    return SHORT[r['family']].format(n=r['size'], side=side) + f"-g{r['graph_seed']}"


def args_of(r):
    out = []
    for k, v in r['fam'].items():
        out += ['--' + k, str(v)]
    return out + ['--pmille', str(r['pmille']), '--gseed', str(r['graph_seed'])]


def joined(js):
    d = json.load(open(js))
    f = d['followers']
    return d['feeds_joined'] / f, d['rust_core']['mesh_joined'] / f


def one(r, out, trials, max_days):
    base = os.path.join(out, name(r))
    if os.path.exists(base + '.json'):
        return base, 'skip', 0
    days = DAYS.get((r['family'], r['size']), 5)
    t0 = time.time()
    while True:
        js = f'{base}-d{days}.json'
        if not os.path.exists(js):
            cmd = [GFF_RUN, '--record', RECORD] + args_of(r) + ['--days', str(days), '--trials', str(trials), '--json', js]
            with open(f'{base}-d{days}.txt', 'w') as o, open(f'{base}-d{days}.err', 'w') as e:
                subprocess.run(TIME + cmd, stdout=o, stderr=e, check=True)
        fj, mj = joined(js)
        if (fj >= 0.999 and mj >= 0.999) or days * 2 > max_days:
            break
        days *= 2
    for ext in ('json', 'txt', 'err'):
        src = f'{base}-d{days}.{ext}'
        if os.path.exists(base + '.' + ext):
            os.remove(base + '.' + ext)
        os.link(src, base + '.' + ext)
    return base, f'days {days}, joined feeds {fj:.4f} mesh {mj:.4f}', time.time() - t0


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('cal')
    ap.add_argument('out')
    ap.add_argument('--sizes', default='100000,1000000')
    ap.add_argument('--families', default='ba,expander,kleinberg,grid')
    ap.add_argument('--seeds', type=int, default=3)
    ap.add_argument('--trials', type=int, default=30)
    ap.add_argument('--max-days', type=int, default=480)
    ap.add_argument('--jobs-100k', type=int, default=6)
    ap.add_argument('--jobs-1m', type=int, default=4)
    a = ap.parse_args()
    os.makedirs(a.out, exist_ok=True)
    cal = json.load(open(a.cal))
    fams = a.families.split(',')
    for n in map(int, a.sizes.split(',')):
        todo = []
        for f in fams:
            rs = sorted((r for r in cal if r['family'] == f and r['size'] == n and r['reached']),
                        key=lambda r: r['graph_seed'])[:a.seeds]
            todo += rs
        jobs = a.jobs_100k if n <= 100000 else a.jobs_1m
        with ThreadPoolExecutor(max_workers=jobs) as ex:
            for base, st, wall in ex.map(lambda r: one(r, a.out, a.trials, a.max_days), todo):
                print(f'{os.path.basename(base)}: {st} ({wall:.0f} s)', flush=True)


if __name__ == '__main__':
    main()
