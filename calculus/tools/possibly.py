#!/usr/bin/env python3
"""possibly.py --- each pair of names that a contract says are possibly one agent is marked in the contract's term, and
no other pair.

    python3 tools/possibly.py [NAME ...]     the contracts named, or all; a line for each fault, then the count

The pairs of an act are those of its line in the expanded schemas (sasx/), "possibly X=Y", and the marks are one(Name,
Other) of the term that toglp.py prints.  The exit code is 1 where a pair has no mark, or a mark no pair.

Until 2027-01-01 a pair of two roles had a mark only where the older GSC's Definition Binding let one agent take both,
and this script counted the others.  The Calculus has no such condition: two variables over agents are one agent in a
ground instance if the contract says that they are possibly one (Definition Act, "proper").
"""
import os, re, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import names as NM      # the names of the contracts and their files (tools/names.py, NAMES.txt)
ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
import toglp


def term_names(n):
    """The Names of each schema of n's term, in the order of the acts of toglp.schemas(n): [(names, {(x, y)})], the
    second the pairs its marks say are possibly one, one(Name, Other), one(Name, [Others]) and one(Name, '_')."""
    t, _, roles = toglp.contract_term(n)
    if roles:
        return None
    out = []
    for m in re.finditer(r"sas\('?[A-Za-z0-9_-]+'?, \[((?:[^\[\]]|\[[^\[\]]*\])*)\]", t):
        items = re.findall(r"one\('([A-Za-z0-9_]+)', (?:'([^']*)'|\[([^\]]*)\])\)|'([A-Za-z0-9_]+)'", m.group(1))
        names = [a or d for a, b, c, d in items]
        pairs = set()
        for a, b, c, d in items:
            if a:
                ys = [y for y in names if y != a] if b == '_' else [b] if b else re.findall(r"'([^']+)'", c)
                pairs |= {tuple(sorted((a, y))) for y in ys}
        out.append((names, pairs))
    return out


def survey(n):
    """The number of pairs of n, and a line for each fault."""
    acts = [e for e in toglp.schemas(n) if e['kind'] == 'act']
    tn = term_names(n)
    if tn is None:      # a parametric contract has no term of its own
        return 0, []
    tn = tn[len(tn) - len(acts):]      # before the acts the term has Be a person, which toglp.py adds
    if len(tn) != len(acts):
        return 0, ['%s: %d acts, and %d in the term' % (n, len(acts), len(tn))]
    k, out = 0, []
    for e, (_, marked) in zip(acts, tn):
        declared = {tuple(sorted(p.split('='))) for p in e.get('same', [])}
        k += len(declared)
        out += ['%s, %s %s: %s=%s is possibly one, and has no mark' % (n, e['label'], e['name'], *p) for p in sorted(declared - marked)]
        out += ['%s, %s %s: %s=%s has a mark, and is not possibly one' % (n, e['label'], e['name'], *p) for p in sorted(marked - declared)]
    return k, out


def main():
    names = sys.argv[1:] or NM.names_in(os.path.join(ROOT, 'sasx'))
    got = [survey(n) for n in names]
    faults = [x for _, f in got for x in f]
    for x in faults:
        print(x)
    print('%d contracts, %d pairs possibly one agent, %d faults' % (len(names), sum(k for k, _ in got), len(faults)))
    sys.exit(1 if faults else 0)


if __name__ == '__main__':
    main()
