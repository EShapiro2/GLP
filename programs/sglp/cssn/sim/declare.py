#!/usr/bin/env python3
"""declare.py --- the source of one run: CSSN_sglp.glp with its run declaration's census and shares.

  python3 declare.py <census> <policy> <response> [<source>]

<census> is a census of the source: cs_village1, a village of ten families; cs_village1_25, _50 or _75, the village with
each family in the app 25, 50 or 75 times in 100; cs_villages2, two villages; cs_villages, four villages.  <policy> is the policy of every parent and
<response> the response of every child, a profile of the source; a parent's approach stays half and half.  It prints the
source to its standard output, for the <sglp> of ../../cva/record.sh, which takes the seeds and the horizon.
Standard library only.
"""
import os, re, sys


def main(argv):
    if len(argv) not in (4, 5):
        sys.exit(__doc__)
    census, policy, response = argv[1:4]
    src = argv[4] if len(argv) == 5 else os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'CSSN_sglp.glp')
    s = open(src, encoding='utf-8').read()
    if not re.search(r"^   decl\(%s\(dual\('Integer'\), 'List'\('Person'\)\)\)" % re.escape(census), s, re.M):
        sys.exit('declare.py: the source has no census %s' % census)
    head = re.compile(r'^   run\((\w+),$', re.M)
    if len(head.findall(s)) != 1:
        sys.exit('declare.py: the source has not one run declaration')
    s = head.sub('   run(%s,' % census, s)
    for dim, name in (('policy, parent', policy), ('response, child', response)):
        m = re.search(r'mix\(%s, \[(.*?)\]\)' % dim, s)
        names = re.findall(r'share\((\w+), [0-9.]+\)', m.group(1))
        if name not in names:
            sys.exit('declare.py: %s is none of %s' % (name, ', '.join(names)))
        shares = ', '.join('share(%s, %s)' % (n, '1.0' if n == name else '0.0') for n in names)
        s = s[:m.start(1)] + shares + s[m.end(1):]
    sys.stdout.write(s)


if __name__ == '__main__':
    main(sys.argv)
