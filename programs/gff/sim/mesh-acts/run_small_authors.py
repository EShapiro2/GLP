#!/usr/bin/env python3
"""The small-author study (15.12.2026): every design and the mesh's own measures with audiences from 100 followers to
half the network, thin and local (small_audience.py), on Watts-Strogatz k 6, beta 0.1, at 100,000 and a million.

usage: run_small_authors.py OUTDIR [--sizes 100000,1000000] [--lanes 3] [--dry]

For each instance two runs, both all Rust:
  <name>.d.json   every design (feeds-sim's gff_run with --bound), 30 crash draws a level; its "bound" (the
                  audience's own connectivity under phones down) is also written as <name>.s.json
  <name>.m.json   the mesh's own measures (feeds-sim's gff_mesh: depth, formation, links, acts, load, robustness)
<name> is ws<n>-g<G>-<shape><N>: shape half (the cascade at pmille 308, no cap), local<N> (--cap N) or thin<N>
(--thin N).  30 days for every run, so that every design forms (5 days left 2-16% of a 5% audience out).
A run whose json exists is skipped.  One lane per graph seed runs its instances in turn; the half-demand runs at a
million come last, two at a time.

The audiences (local: the cascade stopped at N followers; thin: a rarer cascade landing at N to 1.25 N) are drawn
in feeds-sim's gen.rs with Python's draws copied.
"""
import argparse
import os
import subprocess
import sys
import time
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
RECORD = os.environ.get('GFF_RECORD', os.path.join(HERE, '..', 'records', 'Mesh-Feeds'))
# each run's time and memory by /usr/bin/time where there is one: -l on macOS, -v on Linux (GNU time)
TIME = ['/usr/bin/time', '-l' if sys.platform == 'darwin' else '-v'] if os.path.exists('/usr/bin/time') else []
GSEEDS = {100000: (3, 4, 5), 1000000: (4, 5, 6)}
AUDIENCES = {100000: [('local', 100), ('local', 1000), ('local', 5000), ('local', 10000),
                      ('thin', 100), ('thin', 1000), ('thin', 5000), ('thin', 10000), ('half', None)],
             1000000: [('local', 100), ('local', 1000), ('local', 10000), ('local', 50000), ('local', 100000),
                       ('thin', 100), ('thin', 1000), ('thin', 10000), ('thin', 50000), ('thin', 100000),
                       ('half', None)]}
DAYS, TRIALS = 30, 30
FS = os.path.join(HERE, '..', 'feeds-sim', 'target', 'release')


def jobs_for(out, n, g, shape, N):
    name = f'ws{n}-g{g}-{shape}{N or ""}'
    aud = [] if shape == 'half' else ['--cap' if shape == 'local' else '--thin', str(N)]
    inst = ['--family', 'ws', '--n', str(n), '--k', '6', '--beta', '0.1', '--pmille', '308', '--gseed', str(g)]
    d = (os.path.join(out, name + '.d'),
         [os.path.join(FS, 'gff_run'), '--record', RECORD, *aud, *inst, '--days', str(DAYS), '--trials', str(TRIALS), '--bound',
          '--json', os.path.join(out, name + '.d.json')])
    m = (os.path.join(out, name + '.m'),
         [os.path.join(FS, 'gff_mesh'), '--record', RECORD, *aud, *inst, '--seed', '1', '--days', str(DAYS),
          '--removal-trials', '20', '--json', os.path.join(out, name + '.m.json')])
    return [d, m]


def run(job, t0):
    stem, cmd = job
    if os.path.exists(stem + '.json') and os.path.getsize(stem + '.json') > 0:
        return
    t = time.time()
    with open(stem + '.txt', 'w') as fo, open(stem + '.err', 'w') as fe:
        r = subprocess.run(TIME + cmd, stdout=fo, stderr=fe)
    if r.returncode == 0 and stem.endswith('.d'):
        import json
        dj = json.load(open(stem + '.json'))
        if 'bound' in dj:
            json.dump(dj['bound'], open(stem[:-2] + '.s.json', 'w'))
    print(f'{os.path.basename(stem)}: {"ok" if r.returncode == 0 else "FAILED " + str(r.returncode)} '
          f'({time.time() - t:.0f} s; {time.time() - t0:.0f} s elapsed)', flush=True)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('out')
    ap.add_argument('--sizes', default='100000,1000000')
    ap.add_argument('--lanes', type=int, default=3)
    ap.add_argument('--dry', action='store_true')
    a = ap.parse_args()
    os.makedirs(a.out, exist_ok=True)
    t0 = time.time()
    for n in map(int, a.sizes.split(',')):
        lanes, big = [], []
        for g in GSEEDS[n]:
            lane = []
            for shape, N in AUDIENCES[n]:
                js = jobs_for(a.out, n, g, shape, N)
                (big if (shape == 'half' and n >= 1000000) else lane).extend(js)
            lanes.append(lane)
        if a.dry:
            for lane in lanes + [big]:
                for stem, cmd in lane:
                    print(' '.join(cmd))
            continue
        with ThreadPoolExecutor(max_workers=a.lanes) as ex:
            list(ex.map(lambda lane: [run(j, t0) for j in lane], lanes))
        with ThreadPoolExecutor(max_workers=2) as ex:
            list(ex.map(lambda j: run(j, t0), big))
    print(f'done ({time.time() - t0:.0f} s)', flush=True)


if __name__ == '__main__':
    main()
