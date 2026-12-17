#!/usr/bin/env python3
"""Puts the cases examples/chess-rules/examples/differential.rs prints to the
chess rules in GLP that the Rust rules replace, programs/gce/chess/Chess-functions.glp
at EShapiro2/GLP 8b9e7344c, before they became the package, by the REPL
(glp_runtime/bin/glpc), and compares each value with the one the Rust rules
give.  Usage: chess_differential.py <cases.tsv> [<commit>]; exits 1 on any
difference, printing it."""
import subprocess, sys, os, re, atexit

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.normpath(os.path.join(HERE, '..', '..'))
RT = os.path.join(ROOT, 'glp_runtime')
cases = [l.rstrip('\n').split('\t') for l in open(sys.argv[1]) if l.strip()]
commit = sys.argv[2] if len(sys.argv) > 2 else '8b9e7344c'
src = subprocess.run(['git', 'show', commit + ':programs/gce/chess/Chess-functions.glp'],
                     cwd=ROOT, capture_output=True, text=True, check=True).stdout
# Beside the tests' programs, under the root self.glp, for the time of the run.
ref = os.path.join(ROOT, 'programs', 'tests', 'chess_rules_%d.glp' % os.getpid())
open(ref, 'w').write(src)
atexit.register(lambda: os.path.exists(ref) and os.remove(ref))
glp = os.path.relpath(ref, RT)
BATCH = 300

def goal(c):
    f, args = c[0], c[1:]
    if f == 'first':
        return 'first(V).', args[0]
    if f in ('legal', 'after', 'follows'):
        return '%s(%s, %s, V).' % (f, args[0], args[1]), args[2]
    return '%s(%s, V).' % (f, args[0]), args[1]

bad = 0
for i in range(0, len(cases), BATCH):
    chunk = cases[i:i + BATCH]
    goals = [goal(c) for c in chunk]
    inp = ':limit 1000000000\nload %s\n' % glp + ''.join(g + '\n' for g, _ in goals) + ':quit\n'
    out = subprocess.run(['bin/glpc'], input=inp, capture_output=True, text=True, cwd=RT).stdout
    vals = re.findall(r'^(?:GLP> )*V = (.*)$', out, re.M)
    if len(vals) != len(goals):
        print('batch %d: %d values for %d goals' % (i, len(vals), len(goals)))
        print(out[-2000:])
        sys.exit(2)
    for (g, want), got in zip(goals, vals):
        if got.strip() != want:
            bad += 1
            if bad <= 20:
                print('DIFFERS: %s\n  glp:  %s\n  rust: %s' % (g[:300], got[:300], want[:300]))
    print('%d/%d checked, %d differ' % (min(i + BATCH, len(cases)), len(cases), bad), file=sys.stderr)
sys.exit(1 if bad else 0)
