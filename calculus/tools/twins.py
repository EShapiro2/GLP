#!/usr/bin/env python3
"""twins.py DIR --- each abstract contract X and its Digital X have the same acts.

DIR is a tree of spheres.py --tree DIR, with gcsas.py run in DIR/abstract and in DIR/digital.  An act is its name in
sasx/.  For a contract that differs it prints the acts that only one of the two has, and exits with 1.
GO T20, 2026-12-29 18:20 UTC: gcsas.py derived no act of an organisation in the digital sphere, and no check found it.
(Calculus T32, 2026-12-29)
"""
import os
import re
import sys


def acts(path):
    """The names of the acts of a file of sasx/: 'Notes:3 ■ Pay: ...'; a clause with no act is 'Notes:3 ○ | ...'."""
    return [m.group(1) for l in open(path, encoding='utf-8') for m in [re.match(r'[^■◆○]*[■◆○] (?!\|)([^:]+): ', l)] if m]


def main():
    d = sys.argv[1]
    a, g = os.path.join(d, 'abstract', 'sasx'), os.path.join(d, 'digital', 'sasx')
    n = bad = 0
    for f in sorted(os.listdir(a)):
        if not os.path.exists(os.path.join(g, 'Digital-' + f)):
            continue
        n += 1
        x, y = acts(os.path.join(a, f)), acts(os.path.join(g, 'Digital-' + f))
        if sorted(x) != sorted(y):
            bad += 1
            print('%s: %d acts, %d in the digital sphere; only abstract: %s; only digital: %s' % (
                f[:-4], len(x), len(y), ', '.join(sorted(set(x) - set(y))) or 'none', ', '.join(sorted(set(y) - set(x))) or 'none'))
    print('%d contracts with a digital twin, %d that differ' % (n, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
