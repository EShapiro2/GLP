"""table.py: the tables of REPORT.md, main against each engine.  python3 -I table.py <directory> [<tree> ...]
Each tree is one of the names in the files' "tree" paths; the first run of a file is main's."""
import json, statistics as st, sys

def runs(directory):
    """For each case, in order, its runs on each tree, main first."""
    by = {}
    for group in ('classic', 'real', 'platform'):
        for e in json.load(open(f'{directory}/{group}.json')):
            by.setdefault(e['case'], []).append(e['runs'])
    return by

def median(r, key='run_ms'): return st.median(x[key] for x in r)

def main():
    by = runs(sys.argv[1])
    n = len(next(iter(by.values())))
    print('Time, seconds and change:')
    for c, trees in by.items():
        base = median(trees[0])
        cells = [f'{base / 1000:.2f}'] + [f'{median(r) / 1000:.2f} | {100 * (median(r) / base - 1):+.0f}%'.replace('-', '−') for r in trees[1:]]
        print(f"| {c} | {' | '.join(cells)} |")
    for i in range(1, n):
        for name, cases in (('all', list(by)), ('real', list(by)[9:])):
            ratios = [median(by[c][i]) / median(by[c][0]) for c in cases]
            print(f'tree {i}, {name} {len(cases)}: {100 * (st.geometric_mean(ratios) - 1):+.1f}% (least {100 * (max(ratios) - 1):+.0f}%, most {100 * (min(ratios) - 1):+.0f}%)')
    print('Least and most of the time, s; memory, MB: median, least and most:')
    for c, trees in by.items():
        t = [f"{min(x['run_ms'] for x in r) / 1000:.2f}–{max(x['run_ms'] for x in r) / 1000:.2f}" for r in trees]
        m = [f"{median(r, 'max_rss_mb'):.0f} ({min(x['max_rss_mb'] for x in r):.0f}–{max(x['max_rss_mb'] for x in r):.0f})" for r in trees]
        print(f"| {c} | {' | '.join(t + m)} |")

if __name__ == '__main__':
    main()
