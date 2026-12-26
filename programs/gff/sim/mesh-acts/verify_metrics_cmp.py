import json, os, sys
sys.path.insert(0, os.environ.get('GFF_TOPOLOGY', os.path.join(os.path.dirname(os.path.abspath(__file__)), 'topology')))
import metrics

r = json.load(open(sys.argv[1])); g = json.load(open(sys.argv[2]))
n, a = r['n'], r['author']
fol = set(r['followers'])
run = {'n': n, 'author': a, 'edges': [tuple(e) for e in r['edges']],
       'roles': {u: ('author' if u == a else 'follower' if u in fol else 'idle') for u in range(1, n + 1)},
       'parents': {int(k): v for k, v in r['parents'].items()},
       'receipts': {(u, it): (fr, t) for u, it, fr, t in r['receipts']},
       'join': {u: t for u, t in r['join']}, 'attempts': {}, 'refused': {u: k for u, k in r['refused']},
       'posted': {it: t for it, t in r['posted']}, 'copies': {(u, it): k for u, it, k in r['copies']},
       'start': 0.0, 'horizon': r['horizon'], 'built': None, 'acts': {}}
for u, bb, t in r['attempts']:
    run['attempts'].setdefault(u, []).append((t, bb))
metrics.graph_measures = lambda n, adj, rng, max_sources=400: {}
m = metrics.compute(run, removal_trials=5)
R = g['metrics']
bad = 0
def walk(p, x, y):
    global bad
    if isinstance(x, dict):
        for k in x:
            if k in ('graph', 'robustness', 'reference', 'acts', 'connected_by_social_distance'):
                continue
            if k not in y:
                print('MISSING', p + '/' + k); bad += 1; continue
            walk(p + '/' + k, x[k], y[k])
    elif isinstance(x, (int, float)) and not isinstance(x, bool):
        if y is None or abs(x - y) > 1e-9 * max(1, abs(x)):
            print('DIFF', p, x, y); bad += 1
    elif x != y:
        print('DIFF', p, x, y); bad += 1
walk('metrics', m, R)
rb = m['robustness']; rr = R['robustness']
print('robustness python random/targeted vs rust:', {f: (round(rb['still_connected_after_removal'][f]['random'], 4), rb['still_connected_after_removal'][f]['targeted']) for f in rb['still_connected_after_removal']}, '|', {f: (round(rr['still_connected_after_removal'][f]['random'], 4), rr['still_connected_after_removal'][f]['targeted']) for f in rr['still_connected_after_removal']})
for k in ('two_or_more_parents', 'cut_off'):
    print(k, rb[k], rr[k])
print('fields compared, differences:', bad)
