#!/usr/bin/env python3
"""origins.py --- the origin of each act, compared before and after printing.

It runs gcsas.py on the contracts of gr/, and keeps the key (clause, name in the origin) that each act has in memory.
Then syntax.py reads what was printed, and finds the origin of each act.  The key of the act found, in memory, must be
the key of the act, and one act of the contract of origin must have it.  Exit 1 if an act fails, a
contract has a fault in gcsas.py, or there is no contract."""
import sys

import gcsas
import syntax

KEYS = {}        # contract -> (label, name, key) of each printed act, in order


def record():
    """gcsas.py's exit code; KEYS is filled as it prints."""
    now = []
    origin, put = gcsas.origin, gcsas.put

    def origin_(w, e):
        now.append((e['label'], e['name'], gcsas.key(e)[:2]))
        return origin(w, e)

    def put_(d, n, lines):
        if d == 'origins':
            KEYS[n] = now[:]
            now.clear()
        return put(d, n, lines)
    gcsas.origin, gcsas.put = origin_, put_
    try:
        return gcsas.main()
    finally:
        gcsas.origin, gcsas.put = origin, put


def faults(n):
    acts = syntax.acts_of(n)
    if [(e['label'], e['name']) for e in acts] != [k[:2] for k in KEYS[n]]:
        return ['the acts printed are not the acts in memory']
    out = []
    for e, (l, name, k) in zip(acts, KEYS[n]):
        o = syntax.origin_of(e)
        t = k[0].rsplit(':', 1)[0]
        has = [i for i, x in enumerate(KEYS.get(t, [])) if x[2] == k]
        if o is None or len(has) != 1 or syntax.ORIGINS[t][has[0]] is not o:
            out.append('%s %s: its origin is %s %s, and %s' % (l, name, k[0], k[1], 'none is read' if o is None else 'another act is read'))
    return out


def main():
    bad = record()
    fs = [(n, f) for n in KEYS for f in faults(n)]
    for n, f in fs:
        print('%s: %s' % (n, f))
    print('%d contracts, %d acts, %d with another origin or none' % (len(KEYS), sum(map(len, KEYS.values())), len(fs)))
    return 1 if bad or fs or not KEYS else 0


if __name__ == '__main__':
    sys.exit(main())
