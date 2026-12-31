#!/usr/bin/env python3
"""cvgi_voters.py TERM [--why] --- the check of the voters, the test of voters(SET) of cvgi.glp.

The paper: EShapiro2/IVMAT at 3d5c123, Section 6 (sections/check.tex), with step 3 of "Finding
the voters" as Distributed #21 has it for the next commit (mail to vGLP, 2026-12-31 12:39 UTC).  TERM is a file with the set of contracts that
cvgi.py --term prints, its first line.  The program finds the voters of each implication of the set by the four steps of
"Finding the voters", with the check on the implications, and prints the recipients as the list of recipient(N, X) that
cvgi.glp reads.  With --why it prints also, on standard error, each condition that failed.

The parts of the check, each by the paper:
  - cases (the Calculus, Definition "Act"): an implication has a case for each choice of sets of its variables over agents that may
    be one agent, with one variable in place of each set.  The voters of an act are the variables of N that are voters,
    and a set with a voter votes;
  - conditions (Definitions "Requires, Forbids" and "Plain"): what a case requires, forbids, adds and removes at each of its
    agents, the undertakings by R2 to R4 of the Calculus with them, and the predicates that it derives from;
  - direct and rests (Definition "Rests On", and "The check on the implications"): two atoms unify with one agent for the
    two, no variable over agents gets a value that is no agent, and two of one case get two values.
    An atom of a counted predicate rests on none.  A removal with the anonymous variable removes each instance.  The chains have one step, and an atom with the anonymous variable is given no instance.  Chains of three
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
    """A case of an implication: for each agent x of ags, the atoms (P, Ts) that it adds, removes, requires and forbids at x."""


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


def lit_at(l):
    return (l[0], l[1][1], 'undertook' if l[1][2] == 'undertake' else l[1][2], l[1][3])


def agents_of(H, B, Q):
    """The agents of H <- B guarded by Q, and those that it creates."""
    ags = list(dict.fromkeys([l[1] for l in H + B] + Q))
    inbody = {x for s, x, p, ts in B for x in vs(ts) | {x}}
    return ags, [x for x in ags if Q and x not in Q and x not in inbody]


def well_formed(H, B, Q, names, dec):
    """The conditions of the Calculus that an implication may lose where one variable is in place of several."""
    ags, created = agents_of(H, B, Q)
    prim = lambda p: dec.kinds.get(p, 'primitive') == 'primitive'
    if not H or not set(Q) <= set(ags) or any(p in dec.refl and ts == [('var', x)] for s, x, p, ts in H):                       # W1
        return False
    for n, (s, x, p, ts) in enumerate(H):                                                                                        # W3
        for s1, x1, p1, us in H[:n]:
            if (x, p) == (x1, p1) and (p in dec.func and s == s1 == 'pos' or p in dec.count and s == s1 and common(ts[:-1], us[:-1])):
                return False
    if any(p == 'undertook' and s == 'pos' and x in Q for s, x, p, ts in H):                                                     # C4
        return False
    if not Q:                                                                                                                    # W5
        if set(ags) != {l[1] for l in H}:
            return False
        if not movers(H, B, dec):
            return False
    return bool(initiators(H, B, Q, names, dec))


def movers(H, B, dec):
    """The agents x as in W5: one of the head literals at x changes a state in which the body holds."""
    prim = lambda p: dec.kinds.get(p, 'primitive') == 'primitive'
    return {x for s, x, p, ts in H
            if s == 'pos' and any((s1, x1, p1) == ('neg', x, p) and prim(p) and instance(ts, us) for s1, x1, p1, us in B)
            or s == 'neg' and ('pos', x, p, ts) in B and not (has_any(ts) and (p in dec.refl or p in dec.count)) and not any((s1, x1, p1) == ('pos', x, p) and common(ts, us) for s1, x1, p1, us in H)}


def initiators(H, B, Q, names, dec):
    """The initiators, by W7."""
    ags, created = agents_of(H, B, Q)
    prim = lambda p: dec.kinds.get(p, 'primitive') == 'primitive'
    every = set().union(*(vs(ts) | {x} for s, x, p, ts in H + B)) | set(Q)

    def given(x):                                                                                                                # W7
        out = {x}.union(*(vs(ts) for s, y, p, ts in B if s == 'pos' and y == x and prim(p)))
        if x in Q:
            pers = {y for y in Q if ('pos', y, 'person', []) in B}
            intro = {y for z in pers - {x} if x in pers for y in (x, z) for w, v in ((x, z), (z, x)) if any(s == 'pos' and a == w and ('var', v) in ts for s, a, p, ts in H)}
            out |= {y for s, a, p, ts in H for y in vs(ts) | {a} if y not in names or y in created or y in intro}
        while True:
            more = set()
            for s, y, p, ts in B:
                if s == 'pos' and y == x and dec.kinds.get(p) == 'computable' and p in dec.fun and vs(ts[:-1]) <= out and not vs(ts[-1:]) & names:
                    more |= vs(ts[-1:]) - out
            if not more:
                return out
            out |= more
    return [x for x in (Q or sorted(ags)) if every <= given(x)]


def common(ts, us):
    """The terms have a common instance, the variables of the two apart."""
    c = [0]
    return unify(opened(ts, c), rename(opened(us, c), new), {}, set(), set()) is not None


def instance(ts, us):
    """The terms ts are the terms us with a term in place of each anonymous variable."""
    if isinstance(ts, list):
        return len(ts) == len(us) and all(map(instance, ts, us))
    return us == 'any' or ts == us or ts[0] == us[0] == 'fn' and ts[1] == us[1] and instance(ts[2], us[2])


def cases(d, dec):
    """The cases (H, B, Q, names, one) of an implication: one is the map of each variable to the one in its place."""
    _, N, H, B, Q, Av, One = d
    H, B = [lit_at(l) for l in H], [lit_at(l) for l in B]
    ags, created = agents_of(H, B, Q)
    names = list(dict.fromkeys(ags + sorted({x for s, y, p, ts in H + B for x in vs(ts)} & set(Av))))
    pairs = {frozenset(p[1:]) for p in One}
    out = [[]]
    for x in names:
        out = [bs[:n] + [bs[n] + [x]] + bs[n + 1:] for bs in out for n in range(len(bs)) if all(frozenset((x, y)) in pairs for y in bs[n])] + [bs + [[x]] for bs in out]
    for bs in sorted(out, key=len, reverse=True):
        one = {y: b[0] for b in bs for y in b}
        f = lambda x: one.get(x, x)
        put = lambda ls: unique([(s, f(x), p, rename(ts, f)) for s, x, p, ts in ls])
        h, b = [l for l in put(H) if l[0] == 'neg' or not (l[2] in dec.refl and l[3] == [('var', l[1])])], put(B)
        q, av = list(dict.fromkeys(map(f, Q))), {f(x) for x in names}
        if len(bs) == len(names) or well_formed(h, b, q, av, dec) and set(agents_of(h, b, q)[1]) == set(map(f, created)):
            yield h, b, q, av, one


def unique(ls):
    return [l for n, l in enumerate(ls) if l not in ls[:n]]


def conditions(d, contract, supers, texts, dec):
    out, whole = [], agents_of(*([lit_at(l) for l in ls] for ls in d[2:4]), d[4])[0]
    for H, B, Q, av, one in cases(d, dec):
        out += conditions_of(d[1], H, B, Q, av, one, whole, contract, supers, texts, dec)
    return out


def conditions_of(N, H, B, Q, av, one, whole, contract, supers, texts, dec):
    out, c = [], [0]
    kinds, derived = dec.kinds, dec.derived
    ags, created = agents_of(H, B, Q)
    for z in created:
        for t in [contract] + supers[contract]:
            if ('pos', z, 'undertook', [('con', t)]) not in H:
                H.append(('pos', z, 'undertook', [('con', t)]))
    free = [ts[0][1] for s, x, p, ts in H if s == 'pos' and p == 'undertook' and ts[0][0] == 'var']
    for t in (texts if free else [None]):
        i = Imp()
        th = {v: ('con', t) for v in free}
        val = lambda ts: subst(ts, th)
        i.N, i.ags, i.Q, i.created, i.av, i.B, i.dec, i.names = N, ags, Q, created, av, B, dec, av
        i.of = {x: {y for y in whole if one[y] == x} for x in ags}        # the agents of N in whose place x is
        i.H0 = H
        i.H = [(s, x, p, val(marked(ts))) for s, x, p, ts in H]        # of the volition: no term is an anonymous variable
        i.adds, i.rems, i.req, i.forb, i.und, i.plain, i.der = {}, {}, {}, {}, {}, {}, {}
        for x in ags:
            i.adds[x] = [(p, ts) for s, y, p, ts in i.H if y == x and s == 'pos']
            i.rems[x] = [(p, val(opened(ts, c))) for s, y, p, ts in H if y == x and s == 'neg']
            at = [(s, p, val(ts)) for s, y, p, ts in B if y == x]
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


def marked(t):
    """The term with a constant in place of each anonymous variable."""
    return list(map(marked, t)) if isinstance(t, list) else ('con', '_') if t == 'any' else (t[0], t[1], marked(t[2])) if t[0] == 'fn' else t


def removes(ts, us, th):
    """By th the removal of the atom ts of the other implication removes each instance of us: an opened variable, as _1,
    is any term."""
    if isinstance(ts, list):
        return len(ts) == len(us) and all(removes(t, u, th) for t, u in zip(ts, us))
    if ts[0] == 'var' and ts[1].startswith('_'):
        return True
    u = walk(us, th)
    if ts[0] == 'fn':
        return u[0] == 'fn' and u[1] == ts[1] and removes(ts[2], u[2], th)
    return walk(rename(ts, new), th) == u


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
    if ('con', '_') in (a, b):                       # no term is an anonymous variable
        return None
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
        self.kinds, self.refl, self.func, self.fun, self.count, self.derived, given = {}, set(), set(), set(), set(), {}, {}
        for d in decls:
            self.kinds[d[1]] = d[0]
            if d[0] == 'derived':
                given[d[1]] = [l[1][2] for l in d[5]]
                continue
            for mod, s in (('reflexive', self.refl), ('counted', self.count), ('functional', self.func if d[0] == 'primitive' else self.fun)):
                if mod in d[2]:
                    s.add(d[1])
            if d[0] == 'computable':
                self.derived[d[1]] = {'undertook' if p == 'undertake' else p for p in d[4]}
        for p, ps in given.items():
            self.derived[p] = {q for x in ps for q in self.derived.get(x, {x})}
        supers = {c[1]: c[2] for c in contracts}
        self.imps = [i for c in contracts for d in c[3] for i in conditions(d, c[1], supers, [k[1] for k in contracts], self)]
        # a volition has the implication of its act: its head, its body and its guards
        first = {}
        named = {d[1]: first.setdefault(repr((d[2], d[3], d[4])), d[1]) for c in contracts for d in c[3]}
        for i in self.imps:
            i.C = named[i.N]
        self.voters = {}

    def open(self, i, x, a):
        """The atom a at x is not person, and no atom of x is an instance of it: its predicate is not reflexive, or its
        argument is another agent of an act of i."""
        return a[0] != 'person' and (a[0] not in self.refl or a[1][0][0] == 'var' and a[1][0][1] in i.av - {x})

    def direct(self, i, x, v, y, u):
        """The atom v at x rests directly on u at y, each with no anonymous variable, for each act of i."""
        if not self.open(i, x, v) or {u[0], v[0]} & self.count:
            return False
        for d in self.imps:
            for z in d.ags:
                for w in d.adds[z]:
                    th = meet(x, v, z, w, i, d)
                    if th is not None and not self.has(d, d.req, th, y, u) and not self.has(d, d.adds, th, y, u):
                        return False
                for w in d.rems[z]:
                    th = meet(y, u, z, w, i, d)
                    if th is not None and (not self.gone(d, th, x, v) or self.adds_again(i, x, v, d, th)):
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

    def gone(self, d, th, x, v):
        """By th the implication d removes each instance of v at x."""
        at = walk(('var', x), th)
        return any(p == v[0] and walk(('var', new(z)), th) == at and removes(ts, v[1], th) for z in d.ags for p, ts in d.rems[z])

    def votes(self, i, x):
        """The agent x of i is a voter: one of the variables in whose place it is votes."""
        return bool(i.of[x] & self.voters[i.N])

    def rests(self, i, x, v, y, us):
        """v at x rests directly on one of the atoms us at y."""
        return not has_any(v[1]) and any(not has_any(u[1]) and self.direct(i, x, v, y, u) for u in us)

    def fails(self, i, x):
        """The conditions of Definition "Check of the Voters" that are not proved at the agent x of i, each with the
        implication and the agent of it that step 3 makes a voter: x of i if x is a recipient, and if x is a voter each recipient
        at which an implication adds the delivery by which i fails."""
        V = [m for m in i.ags if self.votes(i, m)]
        if x in V:
            out = []
            for d, z, w in self.deliveries:
                if any(meet(x, a, z, w, i, d) is not None for a in i.rems[x]):
                    out.append(('removes the delivery %s' % w[0], d, z))
                elif any(meet(x, (a[0], opened(a[1], [0])), z, w, i, d) is not None for a in i.forb[x]):
                    out.append(('forbids the delivery %s' % w[0], d, z))
                elif w[0] in i.der[x]:
                    out.append(('derives from the delivery %s' % w[0], d, z))
            return out
        if not i.plain[x] or not all(self.open(i, x, u) for u in i.forb[x]):
            return [('not plain', i, x)]
        for u in i.req[x]:
            if not any(self.rests(i, m, v, x, [u]) for m in V for v in i.req[m]):
                return [('requires %s' % (u,), i, x)]
        for u in i.forb[x]:
            if not any(self.rests(i, x, u, m, i.forb[m]) for m in V):
                return [('forbids %s' % (u,), i, x)]
        return []

    def share(self):
        """Acts with one volition have the same voters."""
        grew = True
        while grew:
            grew = False
            for i, d, th in self.pairs:
                for x in i.ags:
                    if not self.votes(i, x) and any(self.votes(d, y) and walk(('var', new(y)), th) == walk(('var', x), th) for y in d.ags):
                        self.voters[i.N] |= i.of[x]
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
        if i.C == d.C and len(i.H) == len(d.H) and len(i.ags) == len(d.ags):
            for th in go(d.H, i.H, {}):
                yield th

    def base(self, i):
        """With no guard: an initiator whose conditions name each other agent, and an agent x as in W5, one agent that is both if there is one."""
        prim = lambda p: i.dec.kinds.get(p, 'primitive') == 'primitive'
        named = lambda x: {y for s, z, p, ts in i.B if z == x and s == 'pos' and prim(p) for y in vs(ts)}
        inits = [x for x in initiators(i.H0, i.B, i.Q, i.names, i.dec) if set(i.ags) - {x} <= named(x)]
        moves = sorted(movers(i.H0, i.B, i.dec))
        both = [x for x in inits if x in moves]
        return both[:1] or (inits[:1] + moves[:1] if inits and moves else i.ags)

    def find(self):
        for i in self.imps:
            if any(len(i.of[x]) > 1 for x in i.ags):         # the definition is of the implication, and so of its case with no set
                continue
            must = i.ags if i.created else [x for x in i.ags if x in (i.Q or self.base(i)) or i.rems[x] or any(p in self.func | self.count for p, ts in i.adds[x])]
            self.voters.setdefault(i.N, set()).update(y for x in must for y in i.of[x])
        self.pairs = [(i, d, th) for i in self.imps for d in self.imps for th in self.one_volition(i, d)]
        self.share()
        while True:
            self.deliveries = [(d, z, w) for d in self.imps for z in d.ags if not self.votes(d, z) for w in d.adds[z]]
            more = {}
            for i in self.imps:
                for x in i.ags:
                    for why, d, z in self.fails(i, x):
                        for y in d.of[z]:
                            more.setdefault((d.N, y), '%s votes in %s: %s at %s %s' % (y, d.N, i.N, x, why))
            if not more:
                break
            for (N, y), why in more.items():
                self.voters[N].add(y)
                if self.why:
                    print(why, file=sys.stderr)
            self.share()
        return [(N, x) for N, x in dict.fromkeys((i.N, y) for i in self.imps for x in i.ags for y in sorted(i.of[x])) if x not in self.voters[N]]


def main():
    a = sys.argv[1:]
    c = Check(open(a[0], encoding='utf-8').readline(), '--why' in a)
    print('[%s]' % ','.join("recipient('%s','%s')" % r for r in c.find()))


if __name__ == '__main__':
    main()
