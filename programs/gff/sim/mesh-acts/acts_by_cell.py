#!/usr/bin/env python3
"""Per cell and version of a run_mesh_matrix.py outdir: each act's attempts per follower, split into committed,
refused and yielded (the model's upper bound), the main refusal reasons, and the platform's busiest instant; means
over the cell's runs.  usage: acts_by_cell.py <outdir> [--md out.md].  Yuval Lande, 2026-12-07.
"""
import glob
import json
import os
import re
import sys
from collections import defaultdict


def main():
    outdir = sys.argv[1]
    runs = defaultdict(list)
    for p in sorted(glob.glob(os.path.join(outdir, '*-*-g*-s*.json'))):
        m = re.match(r'([^-]+)-(.+)-g(\d+)-s(\d+)\.json$', os.path.basename(p))
        if not m or m.group(1) == 'feeds':
            continue
        runs[(m.group(2), m.group(1))].append(json.load(open(p)))
    lines = []
    for (cell, v), rs in sorted(runs.items()):
        k = len(rs)
        acts = defaultdict(lambda: defaultdict(float))
        for r in rs:
            f = r['mesh']['followers']
            for a in r['acts']:
                for x in ('attempts', 'committed', 'refused', 'yielded'):
                    acts[a['act']][x] += a[x] / f / k
        reasons = defaultdict(float)
        for r in rs:
            f = r['mesh']['followers']
            for x in r['reasons']:
                reasons[(x['act'], x['role'], x['why'])] += x['count'] / f / k
        rounds = sum(r['platform']['max_rounds_at_one_instant'] for r in rs) / k
        wall = sum(r['platform']['wall_s'] for r in rs) / k
        lines.append(f'### {cell}, {v} ({k} runs; busiest instant {rounds:.0f} rounds; {wall:.0f} s a run)')
        lines.append('| act | attempts / follower | committed | refused | yielded |')
        lines.append('|---|---|---|---|---|')
        tot = defaultdict(float)
        for name, c in sorted(acts.items(), key=lambda kv: -kv[1]['attempts']):
            if name == 'post':
                continue
            lines.append(f"| {name} | {c['attempts']:.2f} | {c['committed']:.2f} | {c['refused']:.2f} | {c['yielded']:.2f} |")
            for x in c:
                tot[x] += c[x]
        lines.append(f"| all | {tot['attempts']:.2f} | {tot['committed']:.2f} | {tot['refused']:.2f} | {tot['yielded']:.2f} |")
        phase = defaultdict(lambda: defaultdict(float))
        for r in rs:
            f = r['mesh']['followers']
            for it, d in r.get('items', {}).items():
                ph = 'formed' if d['joined_by_then'] >= 0.99 else 'forming'
                phase[ph]['items'] += 1
                for x in ('committed', 'refused', 'yielded'):
                    phase[ph][x] += (d.get(f'deliver_{x}', 0) + d.get(f'deliver_from_the_author_{x}', 0)) / f
        if phase:
            lines.append('')
            lines.append('Deliver per follower per item: ' + '; '.join(
                f"posted while the mesh was {ph} ({int(c['items'])} items): committed {c['committed'] / c['items']:.2f}, "
                f"refused {c['refused'] / c['items']:.2f}, yielded {c['yielded'] / c['items']:.2f}"
                for ph, c in sorted(phase.items())))
        top = sorted(reasons.items(), key=lambda kv: -kv[1])[:8]
        lines.append('')
        lines.append('Refusals per follower: ' + '; '.join(f'{act} by {role} [{why}] {x:.2f}' for (act, role, why), x in top))
        lines.append('')
    out = '\n'.join(lines)
    if '--md' in sys.argv:
        open(sys.argv[sys.argv.index('--md') + 1], 'w').write(out + '\n')
    print(out)


if __name__ == '__main__':
    main()
