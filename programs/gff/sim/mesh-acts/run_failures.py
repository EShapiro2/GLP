#!/usr/bin/env python3
"""A contract under leaving and phones off, on the equal-demand instances: mesh_acts.py's --churn, --crash and
--crash-forming, several runs at a time, each run's json in <outdir>; then a table.

usage: run_failures.py <outdir> [--record DIR] [--cells ws10k_k6b01_d50,...] [--gseeds 3,4,5] [--seed 1]
                       [--scenarios graceful,vanish,crash0.1,crash0.3,forming0.1,forming0.3] [--jobs 6] [--table-only]

Scenarios:
  graceful, lost     turnover after the mesh has formed (5 days): followers leave one at a time, unfollowing or
                     with their phones lost (the person coming back with a new phone, outside, as in churn.py), and
                     others join, until twice the followers at the start have left (churn.py's setting); measured at
                     0, 10%, 30%, 100% and 200%.  vanish: the first lost-phone runs of 8.12.2026, in which the person
                     never came back, so that half of all the phones were off after one turnover.
  <scenario>_drop    the same, a phone that goes off being dropped at once by its partners (Labeled unpoint).
  crash<F>           a share F of the phones off for good after 5 days, then 3 posts (delivery.py's crash, but
                     the phones stay off).
  forming<F>         a share F of the phones off for good once half the followers have joined; at 5 days, 3 posts.
A run with a json is not run again.  Yuval Lande, 2026-12-08.  Since 16.12.2026 the runs are feeds-sim's gff_mesh
(all Rust: the graph, the run on the Mesh Feeds core and the scenarios); --engine python runs mesh_acts.py as before.
"""
import argparse
import json
import os
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
GFF_MESH = os.environ.get('GFF_MESH', os.path.join(HERE, '..', 'feeds-sim', 'target', 'release', 'gff_mesh'))
RECORD = os.environ.get('GFF_RECORD', os.path.join(HERE, '..', 'records', 'Mesh-Feeds'))
ENGINE = ['rust']
FAMS = {
    'grid100x100': ['--family', 'grid', '--rows', '100', '--cols', '100'],
    'kleinberg100q1': ['--family', 'kleinberg', '--rows', '100', '--cols', '100', '--q', '1', '--exponent', '2'],
    'ws10k_k6b01': ['--family', 'ws', '--n', '10000', '--k', '6', '--beta', '0.1'],
    'ba10k_m3': ['--family', 'ba', '--n', '10000', '--m', '3'],
    'exp10k_d3': ['--family', 'expander', '--n', '10000', '--d', '3'],
}


def scen_args(sc):
    drop = ['--drop'] if sc.endswith('_drop') else []
    base = sc[:-5] if drop else sc
    if base in ('graceful', 'vanish'):
        return ['--churn', base, '--turnover', '2'] + drop
    if base == 'lost':
        return ['--churn', 'vanish', '--turnover', '2'] + drop
    if base.startswith('crash'):
        return ['--crash', base[5:]] + drop
    if base.startswith('forming'):
        if ENGINE[0] == 'rust':
            return ['--crash-forming', base[7:] + ',0.5'] + drop
        return ['--crash-forming', base[7:], '0.5'] + drop
    raise SystemExit(f'unknown scenario {sc}')


CHURN = ('graceful', 'vanish', 'lost', 'lost_drop')


def jobs_for(a):
    cal = json.load(open(a.calibration))
    out = []
    for r in cal:
        if r['cell'] in a.cells.split(',') and r['graph_seed'] in [int(x) for x in a.gseeds.split(',')]:
            fam = r['cell'].rsplit('_d', 1)[0]
            for sc in a.scenarios.split(','):
                name = f"{sc}-{r['cell']}-g{r['graph_seed']}-s{a.seed}"
                if ENGINE[0] == 'rust':
                    cmd = [GFF_MESH, '--record', a.record] + FAMS[fam] + [
                        '--pmille', str(r['pmille']), '--gseed', str(r['graph_seed']), '--seed', str(a.seed), '--days',
                        '5', '--items', '0', '--removal-trials', '10'] + scen_args(sc)
                else:
                    cmd = [sys.executable, os.path.join(HERE, 'mesh_acts.py'), a.record, '--quiet'] + FAMS[fam] + [
                        '--pmille', str(r['pmille']), '--gseed', str(r['graph_seed']), '--seed', str(a.seed), '--days',
                        '5', '--items', '0', '--removal-trials', '10'] + scen_args(sc)
                out.append((name, r['cell'], sc, cmd))
    return out


def run_one(outdir, job):
    name, cell, sc, cmd = job
    js = os.path.join(outdir, name + '.json')
    if os.path.exists(js):
        return name, 'kept'
    p = subprocess.run(cmd + ['--json', js + '.tmp'], capture_output=True, text=True)
    open(os.path.join(outdir, name + '.txt'), 'w').write(p.stdout + p.stderr)
    if p.returncode == 0:
        os.replace(js + '.tmp', js)
        return name, 'done'
    return name, f'failed {p.returncode}'


def mean(xs):
    xs = [x for x in xs if x is not None]
    return sum(xs) / len(xs) if xs else None


def f(x, p=2):
    return '–' if x is None else f'{x:.{p}f}'


def table(outdir, jobs):
    from collections import defaultdict
    rows = defaultdict(list)
    for name, cell, sc, _ in jobs:
        js = os.path.join(outdir, name + '.json')
        if os.path.exists(js):
            rows[(sc, cell)].append(json.load(open(js)))
    lines = ['### Turnover (means over graph seeds)', '',
             '| scenario | cell | runs | at | members | reached | depth | still reached, 10% more off | live links | '
             'links to phones off | under 5 live links | no live link | asking | requests waiting on a phone off | '
             'leavers still linked | joins failed per event |', '|' + '---|' * 16]
    for (sc, cell), rs in sorted(rows.items()):
        if sc not in CHURN:
            continue
        for mark in rs[0]['churn']['snapshots']:
            S = [r['churn']['snapshots'].get(mark) for r in rs]
            S = [s for s in S if s]
            g = lambda k: mean([s[k] for s in S])
            lines.append(f"| {sc} | {cell} | {len(S)} | {mark} | {f(g('members'), 0)} | {f(g('connected'), 3)} | "
                         f"{f(g('depth_mean'))} ({f(g('depth_max'), 0)}) | {f(g('robust_random10'), 3)} | "
                         f"{f(g('live_links_mean'))} | {f(g('dead_links_mean'))} | {f(g('underfilled'), 3)} | "
                         f"{f(g('no_live_link'), 3)} | {f(g('asking'), 1)} | {f(g('requests_waiting_on_a_phone_off'), 1)} | "
                         f"{f(g('leavers_still_linked'), 1)} | {f(g('failed_joins_per_event'), 3)} |")
    lines += ['', '### Phones off (means over graph seeds)', '',
              '| scenario | cell | runs | members on | reached | posts delivered | hops (max) | live links | '
              'links to phones off | under 5 live links | no live link | asking | requests waiting on a phone off | '
              'introductions owed by a phone off |', '|' + '---|' * 14]
    for (sc, cell), rs in sorted(rows.items()):
        if sc in CHURN:
            continue
        key = 'crash' if sc.startswith('crash') else 'crash_forming'
        S = [r[key]['snapshot'] for r in rs]
        D = [r[key]['delivery'] for r in rs]
        g = lambda k: mean([s[k] for s in S])
        lines.append(f"| {sc} | {cell} | {len(rs)} | {f(g('members'), 0)} | {f(g('connected'), 3)} | "
                     f"{f(mean([d['delivered'] for d in D]), 3)} | {f(mean([d['hops_mean'] for d in D]))} "
                     f"({f(mean([d['hops_max'] for d in D]), 0)}) | {f(g('live_links_mean'))} | {f(g('dead_links_mean'))} | "
                     f"{f(g('underfilled'), 3)} | {f(g('no_live_link'), 3)} | {f(g('asking'), 1)} | "
                     f"{f(g('requests_waiting_on_a_phone_off'), 1)} | {f(g('introductions_owed_by_a_phone_off'), 1)} |")
    return '\n'.join(lines)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('outdir')
    ap.add_argument('--record', default=RECORD)
    ap.add_argument('--calibration', default=os.path.join(HERE, 'data', 'calibration.json'))
    ap.add_argument('--cells', default='ws10k_k6b01_d50,ba10k_m3_d50,kleinberg100q1_d50,exp10k_d3_d50')
    ap.add_argument('--gseeds', default='3,4,5')
    ap.add_argument('--seed', type=int, default=1)
    ap.add_argument('--scenarios', default='crash0.1,crash0.3,forming0.1,forming0.3,graceful,vanish')
    ap.add_argument('--jobs', type=int, default=6)
    ap.add_argument('--table-only', action='store_true')
    ap.add_argument('--engine', default='rust', choices=('rust', 'python'))
    a = ap.parse_args()
    ENGINE[0] = a.engine
    a.record = os.path.abspath(a.record)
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
