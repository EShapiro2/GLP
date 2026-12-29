#!/usr/bin/env python3
"""cvgi_voters.py TERM [--why] --- the check of the voters, the test of voters(SET) of cvgi.glp.

The paper: EShapiro2/IVMAT at 26e37e0, Section 6 (sections/check.tex).  TERM is a file with the set of contracts that
cvgi.py --term prints, its first line.  The program finds the voters of each implication of the set by the four steps of
"Finding the voters", with the check on the implications, and prints the recipients as the list of recipient(N, X) that
cvgi.glp reads.  With --why it prints also, on standard error, each condition that failed.

The parts of the check, each by the paper:
  - conditions (Definition "Requires, Forbids, Plain"): what an implication requires, forbids, adds and removes at each of
    its agents, the undertakings by R2 to R4 of the Calculus with them;
  - direct and rests (Definition "Rests On", and "The check on the implications"): two atoms unify with one agent for the
    two, no variable over agents gets a value that is no agent, and two of one implication get two values, since an act
    is proper.  The chains have one step, and an atom with the anonymous variable is given no instance.  Chains of three
    steps, with an instance taken from the act that adds the first atom, find no more recipients in the 100 digital
    contracts;
  - passes (Definition "Check of the Voters");
  - find ("Finding the voters").
"""
import itertools, re, sys

TOKEN = re.compile(r"'[^']*'|[^\s,()\[\]]+|[,()\[\]]")
ANY = ('any',)


def parse(s):
    toks, k = TOKEN.findall(s), 0

    def one():
        nonlocal k
        t = toks[k]
        k += 1
        if t == '[' or k < len(toks) and toks[k] == '(':
            end, out = ')', []
            if t == '[':
                end = ']'
            else:
                k += 1
            while toks[k] != end:
                out.append(one())
                if toks[k] == ',':
                    k += 1
            k += 1
            return out if t == '[' else (t.strip("'"), *out)
        return t.strip("'")
    out = one()
    assert k == len(toks)
    return out


def rename(t, f):
    """The term with f(X) for each variable X."""
    if isinstance(t, list):
        return [rename(a, f) for a in t]
    if t[0] == 'var':
        return ('var', f(t[1]))
    return (t[0], t[1], rename(t[2], f)) if t[0] == 'fn' else t


def has_any(t):
    return any(map(has_any, t)) if isinstance(t, list) else t == 'any' or t[0] == 'fn' and has_any(t[2])


def vs(t):
    return set().union(*map(vs, t)) if isinstance(t, list) else {t[1]} if t[0] == 'var' else vs(t[2]) if t[0] == 'fn' else set()


class Imp:
    """An implication: for each agent x of ags, the atoms (P, Ts) that it adds, removes, requires and forbids at x."""


def opened(ts, c):
    """The terms with a new variable for each anonymous one."""
    out = []
    for t in ts:
        if t == 'any':
            c[0] += 1
            out.append(('var', '_%d' % c[0]))
        else:
            out.append((t[0], t[1], opened(t[2], c)) if t[0] == 'fn' else t)
    return out


def conditions(d, contract, supers, texts, kinds, derived):
    _, N, H, B, Q, Av = d
    out, c = [], [0]
    name = lambda a: ('at', a[1], 'undertook' if a[2] == 'undertake' else a[2], a[3]) if a[0] == 'at' else a
    H, B = [(l[0], name(l[1])) for l in H], [(l[0], name(l[1])) for l in B]
    H = [(s, ('at', a[1], a[2], opened(a[3], c))) for s, a in H]        # an implication with the anonymous variable in its head is not mapped
    ags = list(dict.fromkeys([a[1] for s, a in H + B if a[0] == 'at'] + Q))
    inbody = {x for s, a in B for x in vs(a[-1]) | ({a[1]} if a[0] == 'at' else set())}
    created = [x for x in ags if Q and x not in Q and x not in inbody]
    for z in created:
        for t in [contract] + supers[contract]:
            if ('pos', ('at', z, 'undertook', [('con', t)])) not in H:
                H.append(('pos', ('at', z, 'undertook', [('con', t)])))
    free = [a[3][0][1] for s, a in H if s == 'pos' and a[2] == 'undertook' and a[3][0][0] == 'var']
    for t in (texts if free else [None]):
        i = Imp()
        th = {v: ('con', t) for v in free}
        val = lambda ts: subst(ts, th)
        i.N, i.ags, i.Q, i.created, i.av = N, ags, Q, created, set(Av) | set(ags)
        i.H = [(s, a[1], a[2], val(a[3])) for s, a in H]
        i.adds, i.rems, i.req, i.forb, i.und, i.plain, i.der = {}, {}, {}, {}, {}, {}, {}
        for x in ags:
            i.adds[x] = [(p, ts) for s, y, p, ts in i.H if y == x and s == 'pos']
            i.rems[x] = [(p, ts) for s, y, p, ts in i.H if y == x and s == 'neg']
            at = [(s, a[2], val(a[3])) for s, a in B if a[0] == 'at' and a[1] == x]
            prim = [l for l in at if kinds.get(l[1], 'primitive') == 'primitive']
            req, forb = [(p, ts) for s, p, ts in prim if s == 'pos'], [(p, ts) for s, p, ts in prim if s == 'neg']
            i.und[x] = und = [ts[0][1] for p, ts in i.adds[x] if p == 'undertook']
            if x in created:
                forb += [('person', []), ('undertook', ['any'])]
            else:
                if contract not in und or x not in Q:
                    req.append(('undertook', [('con', contract)]))
                req += [('undertook', [('con', s)]) for t2 in und for s in supers.get(t2, []) if s not in und]
                if und and x not in Q:
                    forb.append(('person', []))
            i.req[x], i.forb[x] = req, forb
            i.der[x] = {q for s, p, ts in at for q in derived.get(p, ())}
            i.plain[x] = all(l in prim for l in at) and x not in created and not und
        out.append(i)
    return out


def walk(t, th):
    while t[0] == 'var' and t[1] in th:
        t = th[t[1]]
    return t


def subst(t, th):
    if isinstance(t, list):
        return [subst(a, th) for a in t]
    if t == 'any':
        return t
    t = walk(t, th)
    return (t[0], t[1], subst(t[2], th)) if t[0] == 'fn' else t


def new(x):
    return x + '~'


def unify(a, b, th, ag, eg):
    """th with bindings under which a and b are one term, or None; ag the variables over agents of the implication at
    hand, and eg those of the other, whose variables have ~ after them."""
    if th is None:
        return None
    if isinstance(a, list):
        if len(a) != len(b):
            return None
        for x, y in zip(a, b):
            th = unify(x, y, th, ag, eg)
        return th
    a, b = walk(a, th), walk(b, th)
    if a == b:
        return th
    if a[0] == b[0] == 'var':
        rank = lambda t: (t[1] in ag or t[1] in eg, not t[1].endswith('~'))        # the lower rank is bound
        if a[1] in ag and b[1] in ag or a[1] in eg and b[1] in eg:
            return None
        lo, hi = sorted((a, b), key=rank)
        return dict(th, **{lo[1]: hi})
    if a[0] == 'var' or b[0] == 'var':
        a, b = (a, b) if a[0] == 'var' else (b, a)
        return None if a[1] in ag or a[1] in eg or a[1] in vs(subst(b, th)) else dict(th, **{a[1]: b})
    if a[0] == b[0] == 'fn' and a[1] == b[1]:
        return unify(a[2], b[2], th, ag, eg)
    return None


def meet(x, s, y, t, i, d):
    """The bindings by which the atom s at the agent x of i is the atom t at the agent y of d, or None."""
    if s[0] != t[0]:
        return None
    eg = {new(z) for z in d.av}
    th = unify([('var', x)] + s[1], [('var', new(y))] + rename(t[1], new), {}, i.av, eg)
    if th is None:
        return None
    vals = [walk(('var', z), th) for z in eg]
    return th if len(set(vals)) == len(vals) and len({walk(('var', z), th) for z in i.av}) == len(i.av) else None


class Check:
    def __init__(self, term, why):
        _, decls, contracts = parse(term)
        self.why = why
        self.kinds, self.refl, self.func, derived = {}, set(), set(), {}
        for d in decls:
            self.kinds[d[1]] = d[0]
            if d[0] == 'derived':
                derived[d[1]] = [l[1][2] for l in d[5] if l[1][0] == 'at' and l[0] in ('pos', 'neg')]
            else:
                (self.refl.add(d[1]) if 'reflexive' in d[2] else None, self.func.add(d[1]) if d[0] == 'primitive' and 'functional' in d[2] else None)
        supers = {c[1]: c[2] for c in contracts}
        self.imps = [i for c in contracts for d in c[3] for i in conditions(d, c[1], supers, [k[1] for k in contracts], self.kinds, derived)]
        self.voters = {}

    def open(self, i, x, a):
        """The atom a at x is not person, and no atom of x is an instance of it: its predicate is not reflexive, or its
        argument is another agent of an act of i."""
        return a[0] != 'person' and (a[0] not in self.refl or a[1][0][0] == 'var' and a[1][0][1] in i.av - {x})

    def direct(self, i, x, v, y, u):
        """The atom v at x rests directly on u at y, each with no anonymous variable, for each act of i."""
        if not self.open(i, x, v):
            return False
        for d in self.imps:
            for z in d.ags:
                for w in d.adds[z]:
                    th = meet(x, v, z, w, i, d)
                    if th is not None and not self.has(d, d.req, th, y, u) and not self.has(d, d.adds, th, y, u):
                        return False
                for w in d.rems[z]:
                    th = meet(y, u, z, w, i, d)
                    if th is not None and (not self.has(d, d.rems, th, x, v) or self.adds_again(i, x, v, d, th)):
                        return False
        return True

    def adds_again(self, i, x, v, d, th):
        """The implication d has a head atom, at the agent that by th is x, that unifies with v."""
        at = walk(('var', x), th)
        return any(walk(('var', new(z)), th) == at and meet(x, v, z, w, i, d) is not None for z in d.ags for w in d.adds[z])

    def has(self, d, atoms, th, y, u):
        """By th the implication d has u at y among its atoms."""
        goal = (walk(('var', y), th), u[0], subst(u[1], th))
        return any((walk(('var', new(z)), th), p, subst(rename(ts, new), th)) == goal for z in d.ags for p, ts in atoms[z])

    def rests(self, i, x, v, y, us):
        """v at x rests directly on one of the atoms us at y."""
        return not has_any(v[1]) and any(not has_any(u[1]) and self.direct(i, x, v, y, u) for u in us)

    def fails(self, i, x):
        """The condition of Definition "Check of the Voters" that is not proved at the agent x of i, or None; and the
        implications that add a delivery by which it fails at a voter."""
        V = self.voters[i.N]
        if x in V:
            for d, z, w in self.deliveries:
                for a in i.adds[x] + i.rems[x]:
                    if meet(x, a, z, w, i, d) is not None:
                        return 'changes a delivery', d
                for a in i.forb[x]:
                    if meet(x, (a[0], opened(a[1], [0])), z, w, i, d) is not None:
                        return 'forbids a delivery', d
                if w[0] in i.der[x]:
                    return 'derives from a delivery', d
            return None
        if not i.plain[x] or not all(self.open(i, x, u) for u in i.forb[x]):
            return 'not plain', i
        for u in i.req[x]:
            if not any(self.rests(i, m, v, x, [u]) for m in i.ags if m in V for v in i.req[m]):
                return 'requires %s' % (u,), i
        for u in i.forb[x]:
            if not any(self.rests(i, x, u, m, i.forb[m]) for m in i.ags if m in V):
                return 'forbids %s' % (u,), i
        return None

    def share(self):
        """Acts with one volition have the same voters."""
        grew = True
        while grew:
            grew = False
            for i, d, th in self.pairs:
                for x in i.ags:
                    if x not in self.voters[i.N] and any(walk(('var', new(y)), th) == walk(('var', x), th) for y in self.voters[d.N]):
                        self.voters[i.N].add(x)
                        grew = True

    def one_volition(self, i, d):
        """The bindings by which an act of i and one of d have one volition."""
        def go(ls, ms, th):
            if not ls:                               # an agent that the head does not name is any agent that is left
                left = [y for y in d.ags if walk(('var', new(y)), th) == ('var', new(y))]
                rest = [x for x in i.ags if ('var', x) not in [walk(('var', new(y)), th) for y in d.ags]]
                if len(left) == len(rest):
                    for perm in itertools.permutations(rest):
                        yield dict(th, **{new(y): ('var', x) for y, x in zip(left, perm)})
                return
            s, y, p, ts = ls[0]
            for k, (s1, x, p1, us) in enumerate(ms):
                if (s1, p1) == (s, p):
                    t2 = unify([('var', x)] + us, [('var', new(y))] + rename(ts, new), th, i.av, {new(z) for z in d.av})
                    if t2 is not None:
                        yield from go(ls[1:], ms[:k] + ms[k + 1:], t2)
        if len(i.H) == len(d.H) and len(i.ags) == len(d.ags):
            for th in go(d.H, i.H, {}):
                yield th

    def find(self):
        for i in self.imps:
            must = set(i.ags) if not i.Q or i.created else set(i.Q) | {x for x in i.ags if i.rems[x] or any(p in self.func for p, ts in i.adds[x])}
            self.voters.setdefault(i.N, set()).update(must)
        self.pairs = [(i, d, th) for i in self.imps for d in self.imps for th in self.one_volition(i, d)]
        self.share()
        while True:
            self.deliveries = [(d, z, w) for d in self.imps for z in d.ags if z not in self.voters[d.N] for w in d.adds[z]]
            more = {}
            for i in self.imps:
                for x in i.ags:
                    f = self.fails(i, x)
                    if f:
                        more[f[1].N] = '%s at %s of %s: %s' % (f[1].N, x, i.N, f[0])
            if not more:
                break
            for i in self.imps:
                if i.N in more:
                    self.voters[i.N] |= set(i.ags)
                    if self.why:
                        print(more[i.N], file=sys.stderr)
            self.share()
        return [(N, x) for N, x in dict.fromkeys((i.N, x) for i in self.imps for x in i.ags) if x not in self.voters[N]]


def main():
    a = sys.argv[1:]
    c = Check(open(a[0], encoding='utf-8').readline(), '--why' in a)
    print('[%s]' % ','.join("recipient('%s','%s')" % r for r in c.find()))


if __name__ == '__main__':
    main()
