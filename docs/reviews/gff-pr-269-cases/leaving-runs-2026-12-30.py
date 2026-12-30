"""leaving-runs-2026-12-30.py --- followers who leave: gff_mesh of GLP pull request 270 on one record of Mesh Feeds.

    python3 leaving-runs-2026-12-30.py GFF_MESH OUTDIR RECORD [FIRST ...]

GFF_MESH is the program of 270 at 82c020f92 with leaving-2026-12-30-measures.patch; RECORD is the directory Mesh-Feeds of
the record.  The graphs are those of leaving-sim.py of GFF T11 (GLP 40ef42e2f), their seeds from FIRST: 0 gives its 331
runs, 1000 the 323 of Yuval Lande, 5000 new ones.  Each run replaces every follower three times.  GFF T12, 2026-12-30."""
import collections, glob, json, os, subprocess, sys
from concurrent.futures import ThreadPoolExecutor
B, O, R = sys.argv[1:4]; SETS = [int(x) for x in sys.argv[4:]] or [0, 1000, 5000]
F = {'ws': '--family ws --n 10000 --k 6 --beta 0.1 --pmille 308', 'grid': '--family grid --rows 100 --cols 100 --pmille 520',
     'kl': '--family kleinberg --rows 100 --cols 100 --q 1 --exponent 2 --pmille 450',
     'exp': '--family expander --n 10000 --d 6 --pmille 300', 'ba': '--family ba --n 10000 --m 3 --pmille 250'}
os.makedirs(O, exist_ok=True)
def one(j):
    f, cap, g = j; out = f'{O}/{cap}-{f}-{g}.json'
    if os.path.exists(out): return
    r = subprocess.run([B, '--record', R, *F[f].split(), '--gseed', str(g), '--seed', '1', '--days', '30', '--items', '1',
                        '--removal-trials', '1', '--snapshot-trials', '1', '--churn', 'graceful', '--turnover', '3',
                        '--marks', ','.join(str(i / 10) for i in range(31)), '--cap', str(cap), '--json', out],
                       capture_output=True, text=True)
    if r.returncode: print(j, r.stderr[-200:])
jobs = [(f, cap, s + g) for s in SETS for f in F for cap, n in ((100, 160 if f == 'ws' else 40), (1000, 30 if f == 'ws' else 10))
        for g in range(100, 100 + n)]
with ThreadPoolExecutor(4) as ex: list(ex.map(one, jobs))
D = collections.defaultdict(lambda: [0] * 7)
for p in glob.glob(O + '/*.json'):
    cap, f, g = os.path.basename(p)[:-5].split('-'); s = max(x for x in SETS if x <= int(g)); c = json.load(open(p))['churn']
    S = [x for t, x in sorted(c['snapshots'].items(), key=lambda q: float(q[0]))]
    if c['initial_members'] < 50 or S[0]['connected'] < 1: continue      # as leaving-sim.py
    d = D[(int(cap), s)]
    worst = max(round((1 - x['connected']) * x['members']) - round(x['no_live_link'] * x['members']) for x in S[1:])
    d[0] += 1; d[1] += worst > 0; d[2] += S[-1]['strangers_still_linked']; d[3] = max([d[3]] + [x['strangers_still_linked'] for x in S])
    d[4] += S[-1]['live_links_mean']; d[5] = max([d[5]] + [x['live_links_max'] for x in S]); d[6] += S[-1]['over6']
print('audience, set | runs | runs with a follower cut off | left, no friend of the author, still linked: mean at the end, most ever | links of a follower: mean, most | followers with more than 6')
for k in sorted(D):
    d = D[k]; n = d[0]; print(*k, '|', n, '|', d[1], '|', round(d[2] / n, 1), d[3], '|', round(d[4] / n, 1), d[5], '|', f'{100 * d[6] / n:.0f}%')
