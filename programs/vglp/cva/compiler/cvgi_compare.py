#!/usr/bin/env python3
"""cvgi_compare.py PYTHON GLP --- the test of cvgi.glp by cvgi.py.

PYTHON is what cvgi.py printed for a contract, and GLP what the REPL printed for the goal cvgi(SET, RECIPIENTS) of
cvgi.glp, SET and RECIPIENTS the two lines that cvgi.py --term prints for the same contract.  The two are the same
contract if they have the same declarations, the same line for each implication that is mapped, and the same implications,
each as often: its rule, its head and its body as sets of literals, its guards, and each volition as its implication and a pair of sets.  The
order of the implications is not compared.
"""
import collections, os, re, sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cvgi_check

TOKEN = re.compile(r"'[^']*'|[^\s,()\[\]][^,()\[\]]*|[,()\[\]]")     # the REPL prints a constant with a space, as Line up, with no quotes


def parse(s):
    """A term printed by GLP: a constant is a string, a list a list, a compound term a pair."""
    toks, k = TOKEN.findall(s), 0

    def items(end):
        nonlocal k
        out = []
        while toks[k] != end:
            out.append(one())
            if toks[k] == ',':
                k += 1
        k += 1
        return out

    def one():
        nonlocal k
        t = toks[k]
        k += 1
        if t == '[':
            return items(']')
        if k < len(toks) and toks[k] == '(':
            k += 1
            return (t, items(')'))
        return t.strip("'")
    out = one()
    assert k == len(toks), s
    return out


def term(t):
    """The text of a term of cvgi.glp."""
    if t == 'any':
        return '_'
    f, a = t
    if f == 'var':
        return a[0]
    if f == 'con':
        return "'%s'" % a[0]
    args = [term(x) for x in a[1]]
    return '%s(%s)' % (a[0], ','.join(sorted(args) if a[0] == 'set' else args))


def literal(l):
    f, a = l[1][0]
    x, p, ts = a
    return ('~' if l[0] == 'neg' else '') + '%s(%s)' % (p, ','.join([x] + [term(t) for t in ts]))


def pterm(t):
    """The same of a term as cvgi_check.py reads it."""
    if t[0] == '_':
        return '_'
    if t[0] == 'v':
        return t[1]
    if t[0] == 'c':
        return "'%s'" % t[1].strip("'")
    args = [pterm(a) for a in t[2]]
    return '%s(%s)' % (t[1], ','.join(sorted(args) if t[1] == 'set' else args))


def pliteral(l):
    return ('~' if l[1] else '') + '%s(%s)' % (l[2], ','.join(pterm(a) for a in l[3]))


def key(rule, head, body, guards):
    return '%s: %s <- %s guarded by %s' % (rule, ', '.join(sorted(set(head))), ', '.join(sorted(set(body))), ', '.join(sorted(guards)))


def python(path):
    decl, acts, imps = cvgi_check.read(path)
    ds = {}
    for p, d in decl.items():
        ds[p] = (d['kind'], sorted(d['mods']), d['types'], [pliteral(d['head'])] + sorted(pliteral(l) for l in d['body']) if d['kind'] == 'derived' else sorted(d.get('given', [])))
    ms = {n: (a['tvars'], [x for x, y in zip(a['tvars'], a['agent']) if y], a['voters'], a['recs']) for n, a in acts.items()}
    return ds, ms, collections.Counter(key(i['rule'], [pliteral(l) for l in i['head']], [pliteral(l) for l in i['body']], i['guards']) for i in imps), 0


def glp(path):
    ds, ms, imps, twice, ended, left = {}, {}, collections.Counter(), 0, False, set()
    for line in open(path, encoding='utf-8'):
        line = re.sub(r'^(GLP> )+', '', line.rstrip('\n'))
        if line.startswith('→'):
            ended = line == '→ succeeds'
        if not re.match(r'(decl|mapped|not_mapped|imp)\(', line):
            continue
        f, a = parse(line)
        if f == 'imp':
            head, body = [literal(l) for l in a[2]], [literal(l) for l in a[3]]
            twice += len(head) + len(body) - len(set(head)) - len(set(body))
            imps[key(a[0], head, body, a[4])] += 1
        elif f == 'mapped':
            ms[a[0]] = tuple(a[1:])
        elif f == 'not_mapped':
            left.add(a[0])
        elif f == 'decl':
            kind, b = a[0]
            ds[b[0]] = ('derived', [], b[1], ['%s(%s)' % (b[0], ','.join([b[2]] + b[3]))] + sorted(literal(l) for l in b[4])) if kind == 'derived' else (kind, sorted(b[1]), b[2], sorted(b[3]) if kind == 'computable' else [])
    assert ended, '%s: the goal did not succeed' % path
    return ds, {n: m for n, m in ms.items() if n not in left}, imps, twice


def main():
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    (d1, m1, i1, _), (d2, m2, i2, twice) = python(sys.argv[1]), glp(sys.argv[2])
    out = []
    for what, a, b in (('declaration', d1, d2), ('implication', m1, m2)):
        out += ['%s %s: %s in Python, %s in GLP' % (what, k, a.get(k, 'none'), b.get(k, 'none')) for k in sorted(set(a) | set(b)) if a.get(k) != b.get(k)]
    out += ['only in Python, %d: %s' % x[::-1] for x in sorted((i1 - i2).items())] + ['only in GLP, %d: %s' % x[::-1] for x in sorted((i2 - i1).items())]
    print('\n'.join(out + ['%d implications in Python, %d in GLP; %d differences; %d literals printed twice in GLP' % (sum(i1.values()), sum(i2.values()), len(out), twice)]))
    sys.exit(1 if out else 0)


if __name__ == '__main__':
    main()
