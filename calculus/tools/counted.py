"""counted.py --- a counted phrase is declared by the pragma 'Counted: s; ...' (the Calculus, Definitions Contract in the
grassroots language and Atoms of a vocabulary, by file 107 of Calculus T32), its number the last argument of its atom.

The owners' files mark the number in the atom: *n for n units, *1 for one, #n for exactly n.  In the text printed
'x holds n y-coins = note(x,y,coin,*n)' has the atom note(x,y,coin,n) and is counted, 'x holds a y-coin' is a defined
phrase, 'x holds a y-coin: x holds 1 y-coins.', and no phrase has 'exactly'.  It goes when the owners' files have it."""
import re

ITEM = re.compile(r'(.*) = ([a-z_0-9]+)\((.*),([*#])([a-z]|1)\)$')
PLACE = r"(?<![A-Za-z'<>-])%s(?![A-Za-z'])"


def text(t):
    ls = t.split('\n')
    items = [(i, x) for i, l in enumerate(ls) if l.startswith('Vocabulary: ') for x in l[len('Vocabulary: '):-1].split('; ')]
    many = [(m.group(1), m.group(2), m.group(3), m.group(5)) for _, x in items for m in [ITEM.match(x)] if m and m.group(4) == '*' and m.group(5) != '1']
    if not any(ITEM.match(x) for _, x in items):
        return t
    out, one, last = {}, [], 0
    for i, x in items:
        m, last = ITEM.match(x), i
        out.setdefault(i, [])
        if not m:
            out[i].append(x)
        elif m.group(4) == '#':
            if len(re.findall(re.escape(m.group(1).split(' exactly ')[0]) + ' exactly ', re.sub(r'(?m)^Vocabulary: .*$', '', t))):
                raise SystemExit('counted.py: exactly is used: %s' % x)
        elif m.group(5) != '1':
            out[i].append('%s = %s(%s,%s)' % m.group(1, 2, 3, 5))
        else:
            for s, p, args, n in many:
                a, b = args.split(','), m.group(3).split(',')
                if p == m.group(2) and len(a) == len(b) and all(u == v or v == re.sub(r'\([a-z]\)', '(_)', u) for u, v in zip(a, b)):
                    s = re.sub(PLACE % n, '1', s)
                    for u, v in zip(a, b):
                        if u != v:
                            s = re.sub(PLACE % re.search(r'\(([a-z])\)', u).group(1), 'any', s)
                    one.append('%s: %s.' % (m.group(1), s))
                    break
            else:
                raise SystemExit('counted.py: no counted phrase for %s' % x)
    new = []
    for i, l in enumerate(ls):
        if i in out:
            if out[i]:
                new.append('Vocabulary: %s.' % '; '.join(out[i]))
        else:
            new.append(l)
        if i == last:
            new += one
    while new and not new[-1]:
        new.pop()
    return '\n'.join(new + ['Counted: %s.' % '; '.join(s for s, _, _, _ in many)]) + '\n'
