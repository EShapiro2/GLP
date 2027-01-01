#!/usr/bin/env python3
"""cvgi.py TREE NAME ... [--recipient 'ACT:Agent'] ... [--report | --term | --terms] --- volition-guarded two-phase commit as a mapping.

The paper: EShapiro2/IVMAT at b02ed0b, Section 3 (sections/cvgi.tex), "The mapping", Figure 1 and the paragraphs after it.
The mapping is of a finite set of contracts to one contract of communicating volition-guarded implications.  This program
prints that contract for each contract NAME with its supercontracts.

TREE is TREE/digital or TREE/abstract as calculus/tools/spheres.py --tree writes it (GLP, branch spheres), after
tools/gcsas.py ran in it.  The program reads each implication as tools/syntax.py of the tree reads it, by a copy of that
file that also keeps each implication; it writes nothing in the tree.

It prints one implication a line, in the form in which the Calculus's tools write an implication:

    RULE, CASE: HEAD <- BODY guarded by GUARDS.

An atom x:s(t1, ...) is s(x,t1,...), and ~ is the negation.  What this program adds to that form, each from the paper:

  - a term of the protocol: r(p,k,a), the name of attempt a of proposal k by p; t(...), the tuple of the universally
    quantified variables of an implication; att(r,N,t), yes(r,N,t,x), no(r,N,t,x), unwilling(r,x), wound(r,x),
    retract(r,x), abort(r) and commit(r,N,t), the messages (Definition "Attempt, Messages");
  - N, the name of an implication (the same Definition), as the constant TEXT_K: TEXT is the canonical text of its
    contract, as a constant, and K its place among the implications of that text, 0 for the implied undertaking;
  - vol(C, set(agents), set(head literals)), the volition of an act: its implication, by the name of the first of the
    set that has its head, its body and its guards, its participants and
    its head (Definition "Contracts, Acts, Volitions"), the last two each a set, so that the two orders of two friends are one volition; a negative
    literal of the head is not(s);
  - held(N,t), the derived predicate by which x is not free for the act of N with t, and waiting(r',r,N,t) and
    pending(k,r,N,t), the two by which r, of that act, is first at x ("Notation", items 7 and 9), each declared with its clause; a derived predicate of a contract is declared with its clause too ("The mapping", after the four kinds);
  - older(x,r,r'), next(x,k,k'), first(x,N,t) and conflicts(x,N',t',N,t), four computable atoms of the agent x of the
    implication: r is older than r' (the same Definition); k' is k + 1; t is the first of the tuples of the act of N with t;
    and the act of N' with t' conflicts at x with that of N with t (Definition "Conflict").  next is functional.

Before the implications it prints the declarations of the printed contract, and for each implication that it maps a line
with its name N, its tuple t, in which ':Agent' marks a variable over agents, its voters and its recipients.  The value
of a functional computable predicate is its last argument.  A line 'Types N' has the type of each variable of N that is not over agents: the
noun that the contract declares it by.  A line 'Source contract' has the canonical text of a contract, as a
constant, and those of its supercontracts; a line 'Source N' has the implication N of that contract in the set, as it is
before the mapping.

An implication whose head has an undertaking of a contract given by a variable is mapped once for each contract of the
set as the value of that variable ("Notation", item 2).

The voters of an implication are its agents, unless --recipient names an agent of an act as a recipient of it, as
'introduce:Carol' by the name of the act or 'digital_acquaintance_2:Carol' by that of the implication.  The check of
Section 6 of the paper is in cvgi.glp, and its test in cvgi_voters.py.  With --report it prints, in place of the contract, the implications that
the mapping does not reach, and those with a guard and no first proposer (Section 4, "The first proposer"), each with
its guards that are initiators, by W7 of the Calculus.

With --term it prints, in place of the contract, the set of contracts that it maps, as the term set(DECLARATIONS,
CONTRACTS) that cvgi.glp reads, on one line, and on a second line the recipients, as a list of recipient(N, X).  An
implication with a literal written >=N, of a tree before file 107 of the Calculus, is left out, with a line on standard error.
With --terms it prints also an empty line, for what the pragmas say, and on a fourth line the contracts that each contract
inherits from, a list of heir(M, MS), as ../platform/compile.sh reads them, and on a fifth line whose lines of the pragmas
each act has, a term acts(..) (Mapping.lines), and on a sixth line the texts of the contracts (Mapping.texts).
"""
import collections, contextlib, functools, io, itertools, os, re, sys

PREDS = ('undertook', 'willing', 'met', 'started', 'maker', 'rec', 'send', 'count', 'asked', 'sent', 'waits', 'tick', 'line', 'busy', 'voted', 'again',
         'ahead', 'conflicts', 'first', 'next', 'less', 'in_order')                 # the predicates of the protocol
VARS = ('Kn', 'Kp', 'An', 'Ap', 'Mn', 'Mp', 'Mu', 'Ge', 'Gf', 'Ef')                 # the variables of the protocol
TP = 'vgtpc'                                                                        # the canonical text of the printed contract, as a constant


def load(tree):
    """The implications of each contract of the tree, as tools/syntax.py reads them."""
    os.chdir(tree)
    src = open('tools/syntax.py', encoding='utf-8').read()
    place = '        # C1, C4, R5 (the Calculus'
    assert src.count(place) == 1, 'tools/syntax.py changed'
    src = src.replace(place, '        DATA.append(record(dict(locals())))\n' + place)
    src = src.split("if __name__ == '__main__':")[0]
    data = []

    def given(L, x):
        """The variables given by x, by W7 of the Calculus."""
        vs, Q, H, agentvars = L['vs'], L['Q'], L['H'], set(L['agents']) | set(L['agentnames'])
        out = {x} | {y for l in L['bpos'] if l[2][0] == x for y in vs(l)}
        if x in Q:
            intro = {y for z in Q if z != x for y in space['introduced']([x, z], H, L['B'])}
            out |= {y for l in H for y in vs(l) if y not in agentvars or y in L['created'] or y in intro}
        grew = True
        while grew:
            grew = False
            for l in L['B']:
                if l[1] in L['fnc'] and not l[0] and l[2][0] == x:
                    val, rest = l[2][-1:], l[2][:-1]
                    new = vs((l[0], l[1], val))
                    if vs((l[0], l[1], rest)) <= out and not new <= out and not new & agentvars:
                        out |= new
                        grew = True
        return out

    def clauses(der):
        """Each derived predicate with its clause, as an implication has literals: a variable of a clause of the tree is one
        letter, lower case, and here upper case."""
        up = lambda a: re.sub(r"(?<![A-Za-z0-9_'])[a-z](?![A-Za-z0-9_'(])", lambda m: m.group(0).upper(), VAR.sub(lambda m: "'%s'" % m.group(0), a))
        return {p: ((False, p, tuple(up(a) for a in args)), [(l[0], l[1], tuple(up(a) for a in l[2])) for l in body]) for p, (args, body) in der.items()}

    def record(L):
        agents, Q = L['agents'], L['Q']
        for l in L['H'] + L['B']:
            if not (l[2] and l[2][0] in agents):
                sys.exit('cvgi.py: %s %s: the atom %s is of no agent (the Calculus, Definition "Syntax")' % (L['e']['label'], L['e']['name'], show(l)))
        return dict(contract=L['n'], label=L['e']['label'], name=L['e']['name'], H=list(L['H']), B=list(L['B']), Q=list(Q),
                    roles=[g for g in L['e']['guards'] if '(' in g], agents=set(agents), created=set(L['created']),
                    comp=set(L['comp']), func=set(L['func']) - set(L['comp']), count=space['pragma_preds'](L['w'], L['n'], 'Counted'), pers=set(L['pers']), fnc=set(L['fnc']), refl=set(L['refl']), der=clauses(L['der']),
                    consts=set(L['consts']), kinds=dict(L['kinds']), agentnames=set(L['agentnames']) | set(L['ag']), own=set(L['own']),
                    inits=[x for x in (Q or sorted(agents)) if set(L['allvars']) - {x} <= given(L, x)],
                    fixed={}, one=[tuple(x.split('=')) for x in L['e'].get('same', [])])

    space = {'__name__': 'syntax_copy', '__file__': os.path.abspath('tools/syntax.py'), 'DATA': data, 'record': record}
    sys.path.insert(0, 'tools')
    exec(compile(src, 'tools/syntax.py', 'exec'), space)
    kept = functools.lru_cache(None)(space['pragma_preds'])     # read once for a contract, and not for each act
    space['pragma_preds'] = lambda *a: set(kept(*a))
    return space, data


ANON = re.compile(r"(?<![A-Za-z0-9_'])_(?![A-Za-z0-9_'])")
VAR = re.compile(r"(?<![A-Za-z0-9_'])[A-Z][A-Za-z]*(?![A-Za-z0-9_(])")


def vars_of(s, consts=()):
    """The variables of a term or of the arguments of a literal, in the order in which they occur."""
    out = []
    for a in ([s] if isinstance(s, str) else s):
        for x in VAR.findall(a):
            if x not in consts and x not in out:
                out.append(x)
    return out


def subst(s, th):
    return VAR.sub(lambda m: th.get(m.group(0), m.group(0)), s) if th else s


def L(neg, pred, *args):
    return (neg, pred, tuple(args))


def show(l):
    return ('~' if l[0] else '') + '%s(%s)' % (l[1], ','.join(l[2]))


def atom(l):
    """The literal as a term of a volition: the constant '_' is in place of each anonymous variable."""
    s = '%s(%s)' % (l[1], ','.join(ANON.sub("'_'", a) for a in l[2]))
    return 'not(%s)' % s if l[0] else s


def tree(s):
    """A term as a tree: a variable or a constant is its text, a compound term a tuple of its functor and its arguments.
    Item@Alice and #Item are compound."""
    toks, k = re.findall(r"'[^']*'|[A-Za-z0-9_]+|\S", s), 0

    def one():
        nonlocal k
        t = toks[k]
        k += 1
        if t == '#':
            return ('#', one())
        if k < len(toks) and toks[k] == '(':
            args = []
            while toks[k] != ')':
                k += 1
                args.append(one())
            k += 1
            t = (t,) + tuple(args)
        if k < len(toks) and toks[k] == '@':
            k += 1
            t = ('@', t, one())
        return t
    out = one()
    assert k == len(toks), 'not a term: ' + s
    return out


def text(t):
    if isinstance(t, str):
        return t
    if t[0] == '#':
        return '#' + text(t[1])
    if t[0] == '@':
        return '%s@%s' % (text(t[1]), text(t[2]))
    return '%s(%s)' % (t[0], ','.join(text(a) for a in t[1:]))


def leaves(t):
    return {t} if isinstance(t, str) else set().union(*(leaves(a) for a in t[1:]))


def const(s):
    return re.sub(r'[^a-z0-9]+', '_', s.lower()).strip('_')


class Mapping:
    def __init__(self, space, data, names, recipients=()):
        self.syntax, self.data = space, data
        w = self.w = space['gcsas'].World(space['NM'].names_in('gr'))
        names = [space['NM'].name_of(n) for n in names]
        self.contracts = names + sorted({s for n in names for s in space['supercontracts'](w, n)} - set(names))
        self.supers = {c: sorted(space['supercontracts'](w, c)) for c in self.contracts}
        self.distinct()
        faults = []
        for c in self.contracts:
            if not any(d['contract'] == c for d in data):
                faults += ['%s: %s' % (c, f) for f in space['check'](c, w)]
        if faults:                                              # nothing is printed of a set with a contract that tools/syntax.py refuses
            sys.exit('\n'.join('cvgi.py: ' + f for f in faults))
        self.acts = [dict(d) for d in data if d['contract'] in self.contracts]
        # IVMAT, Section 2: each named act has one implication.  A name that the contract writes and also inherits is of two named acts, with two labels.
        for (c, at, n), k in collections.Counter((d['contract'], d['label'], d['name']) for d in self.acts).items():
            if k > 1:
                sys.exit('cvgi.py: %s has %d implications of its named act %s, %s; the compiler is of contracts whose named acts have one each' % (c, k, n, at))
        self.text = {c: const(c) for c in self.contracts}
        for c in self.contracts:
            for k, d in enumerate([d for d in self.acts if d['contract'] == c], 1):
                d['N'] = '%s_%d' % (self.text[c], k)
        # the implied undertaking of each contract (the Calculus, Definition "Set of contracts")
        for c in self.contracts:
            H = [L(False, 'undertake', 'Alice', self.text[c])]
            B = [L(False, 'person', 'Alice')] + [L(False, 'undertake', 'Alice', self.text[s]) for s in self.supers[c]]
            self.acts.append(dict(contract=c, label=c, name='Undertake ' + c, N='%s_0' % self.text[c], H=H, B=B, Q=['Alice'], roles=[],
                                  agents={'Alice'}, created=set(), comp=set(), func=set(), pers=set(), fnc=set(), refl=set(), der={}, consts=set(),
                                  kinds={'Alice': {'person'}}, agentnames={'Alice'}, own=set(), inits=['Alice'], value=None, count=set(), one=[], fixed={}))
        for d in self.acts:
            d['H'], d['B'] = list(dict.fromkeys(d['H'])), list(dict.fromkeys(d['B']))    # two sets, so a literal that is there twice is one
            d['source'] = (d['H'], d['B'])
        self.mapped(recipients)

    def mapped(self, recipients):
        """The cases of each implication, each with its voters."""
        # a volition has the implication of its act, which it names by the first of the set that has its head, its body and its guards, each a set
        as_set = lambda ls: sorted({repr(l) for l in ls})
        first = {}
        for c in self.contracts:
            for d in self.acts:
                if d['contract'] == c:
                    d['C'] = first.setdefault(repr((as_set(d['H']), as_set(d['B']), as_set(d['Q']))), d['N'])
        self.recipients = {}
        for r in recipients:
            a, x = r.rsplit(':', 1)
            self.recipients.setdefault(const(a), set()).add(x)
        self.unmapped = []
        # an implication has a case for each choice of sets of its variables over agents that may be one agent, and, if its
        # head has an undertaking of a contract given by a variable, for each contract of the set as the value of the variable
        self.cases = []
        for d in self.acts:
            self.prepare(d)
            var = {l[2][1] for l in d['H'] if l[1] == 'undertake' and not l[0] and l[2][1] not in self.text.values()}
            cases = []
            for one in self.choices(d):
                m = self.merged(d, one) if one else d
                for th in [{x: self.text[c] for x in var} for c in self.contracts] if m and var else [{}] if m else []:
                    if not one and not th:
                        cases.append(d)
                        continue
                    k = dict(m, H=self.put(m['source'][0], th), B=self.put(m['source'][1], th), fixed=dict(one, **th))
                    self.prepare(k)
                    k['recs'] = [x for x in k['ags'] if {x} | {y for y in one if one[y] == x} <= set(d['recs']) | (set(d['tvars']) - set(d['ags']))]
                    k['voters'] = [x for x in k['ags'] if x not in k['recs']]
                    k['tvars'] = d['tvars']
                    k['T'] = '%s(%s)' % (d['N'], ','.join(k['fixed'].get(x, x) for x in d['tvars']))
                    cases.append(k)
            self.cases += cases
            d['cases'] = cases
        wrong = [k for k in self.cases if k['recs'] and not k['skip'] and self.must_vote(k)]
        for k in wrong:
            self.unmapped.append((k, 'not mapped: a recipient that Definition Voters, Recipient has as a voter'))
            k['skip'] = True
        for d in self.acts:
            d['skip'] = all(k['skip'] for k in d['cases'])
        self.out = []

    def put(self, ls, th):
        return [(l[0], l[1], tuple(subst(a, th) for a in l[2])) for l in ls]

    def choices(self, d):
        """The choices of sets of variables over agents of the implication that may be one agent (the Calculus, Definition
        "Well-formed contract", C3, and Definition "Act": each two variables with one value are possibly one), the choice of no set first.  A
        choice is the map of each variable of a set but the first, in the order of the tuple, to the first."""
        names = [x for x in d['tvars'] if x in d['agentnames']]
        pairs = {frozenset(p) for p in d['one']}
        out = [[]]
        for x in names:
            out = [bs[:n] + [bs[n] + [x]] + bs[n + 1:] for bs in out for n in range(len(bs)) if all(frozenset((x, y)) in pairs for y in bs[n])] + [bs + [[x]] for bs in out]
        maps = [{y: b[0] for b in bs for y in b[1:]} for bs in out]
        return sorted(maps, key=len)

    def merged(self, d, one):
        """The implication with one variable in place of each set, and with no head atom x:phi(x) of a reflexive predicate,
        or None if no act is an instance of it: it is not well-formed, or does not create the agents that the implication
        creates (the Calculus, Definition "Act")."""
        H, B = (list(dict.fromkeys(self.put(ls, one))) for ls in d['source'])
        own = lambda l: l[1] in d['refl'] and len(l[2]) == 2 and l[2][0] == l[2][1]
        H = [l for l in H if l[0] or not own(l)]
        Q = list(dict.fromkeys(one.get(x, x) for x in d['Q']))
        agents = {l[2][0] for l in H + B}
        inbody = {x for l in B for x in vars_of(l[2], d['consts'])}
        created = {x for x in agents if Q and x not in Q and x not in inbody}
        names = {one.get(x, x) for x in d['agentnames']}
        func, count, isvar = d['func'], d['count'], lambda x: bool(VAR.fullmatch(x)) and x not in d['consts']
        if not H or any(own(l) for l in H) or not set(Q) <= agents or created != {one.get(x, x) for x in d['created']}:         # W1
            return None
        for n, l in enumerate(H):                                                                                               # W3
            for m in H[:n]:
                if l[1] == m[1] and l[2][0] == m[2][0]:
                    if l[1] in func and not l[0] and not m[0]:
                        return None
                    if l[1] in count and l[0] == m[0] and self.syntax['match'](l[2][1:-1], m[2][1:-1], isvar, True):
                        return None
        if any(l[1] == 'undertake' and l[2][0] in Q for l in H):                                                                # C4
            return None
        prim = lambda l: self.prim(d, l)
        if not Q and (agents != {l[2][0] for l in H} or not self.syntax['changes'](H, B, prim, isvar, d['refl'] | count)):    # W5
            return None
        inits = [x for x in (Q or sorted(agents)) if (set(vars_of([a for l in H + B for a in l[2]], d['consts'])) | set(Q)) - {x} <= self.given(d, H, B, Q, created, names | agents, x)]
        if not inits:                                                                                                           # W7
            return None
        return dict(d, H=H, B=B, Q=Q, source=(H, B), agents=agents, created=created, agentnames=names, inits=inits)

    def given(self, d, H, B, Q, created, names, x):
        """The variables given by x, by W7 of the Calculus, in the implication H <- B guarded by Q."""
        vs = lambda l: set(vars_of(l[2], d['consts']))
        out = {x} | {y for l in B if not l[0] and self.prim(d, l) and l[2][0] == x for y in vs(l)}
        if x in Q:
            intro = {y for z in Q if z != x for y in self.syntax['introduced']([x, z], H, B)}
            out |= {y for l in H for y in vs(l) if y not in names or y in created or y in intro}
        grew = True
        while grew:
            grew = False
            for l in B:
                if l[1] in d['fnc'] and not l[0] and l[2][0] == x:
                    new = vs((0, 0, l[2][-1:]))
                    if vs((0, 0, l[2][:-1])) <= out and not new <= out and not new & names:
                        out |= new
                        grew = True
        return out

    def must_vote(self, d):
        """Definition "Voters, Recipient": an act that creates an agent has no recipient, and one with no guard has an initiator and
        an agent at which it disables itself as voters.  A recipient is no guard, has at it no negative literal and no atom of a
        functional or counted predicate of the head, and votes on no act with the volition of its act."""
        if d['created'] or not d['Q'] and not (set(d['inits']) & set(d['voters']) and self.disables(d) & set(d['voters'])):
            return True
        for x in d['recs']:
            if x in d['Q'] or any(l[0] or l[1] in d['func'] | d['count'] for l in d['H'] if l[2][0] == x):
                return True
            for e in self.cases:
                if not e['skip'] and any(th[y] == own.get(x, x) for own, th in self.same_volition(d, e) for y in e['voters']):
                    return True
        return False

    def disables(self, d):
        """The agents at which the implication disables itself: Definition "Updates, Disables Itself"."""
        isvar = lambda x: bool(VAR.fullmatch(x)) and x not in d['consts']
        return {x for x in d['agents'] if self.syntax['changes']([l for l in d['H'] if l[2][0] == x], d['B'], lambda l: self.prim(d, l), isvar, d['refl'] | d['count'])}

    # ---- what the mapping reads of an implication

    def prepare(self, d):
        c, consts = d['contract'], d['consts']
        clash = [x for l in d['H'] + d['B'] for x in vars_of(l[2], consts) if x in VARS]
        if clash:
            self.unmapped.append((d, 'a variable has a name of the protocol: %s' % clash[0]))
        # a constant that the contract names, as the role Arbiter, is printed in quotes, so that it is no variable
        quote = lambda ls: [(l[0], l[1], tuple(VAR.sub(lambda m: "'%s'" % m.group(0) if m.group(0) in consts else m.group(0), a) for a in l[2])) for l in ls]
        d['H'], d['B'] = quote(d['H']), quote(d['B'])
        # a predicate of a contract with the name of a predicate of the protocol is printed with 'of_contracts_' before it
        apart = lambda ls: [(l[0], 'of_contracts_' + l[1] if l[1] in PREDS else l[1], l[2]) for l in ls]
        d['H'], d['B'] = apart(d['H']), apart(d['B'])
        for k in ('comp', 'func', 'count', 'pers', 'fnc', 'refl'):
            d[k] = d[k] | {'of_contracts_' + x for x in d[k] if x in PREDS}
        d['der'] = {h[0][1]: (h[0], apart(b)) for h, b in ((apart([h]), b) for h, b in d['der'].values())}
        # the head of the implication of G in the set: an agent that it creates undertakes G and its supercontracts
        H = list(d['H'])
        for z in sorted(d['created']):
            for s in [c] + self.supers[c]:
                if L(False, 'undertake', z, self.text[s]) not in H:
                    H.append(L(False, 'undertake', z, self.text[s]))
        d['H'] = H
        order = vars_of([a for l in H + d['B'] for a in l[2]], consts)
        ags = [x for x in order if x in d['agents']] + [x for x in d['Q'] if x not in order]
        d['ags'] = ags
        d['tvars'] = ags + [x for x in order if x not in ags]
        d['T'] = '%s(%s)' % (d['N'], ','.join(d['tvars']))
        d['headagents'] = [x for x in vars_of([a for l in H for a in l[2][1:]], consts) if x in d['agentnames'] and x not in d['agents']]
        d['i'] = 'vol(%s,set(%s),set(%s))' % (d['C'], ','.join(sorted(ags)), ','.join(sorted(atom(self.own(l)) for l in H)))
        d['ivars'] = set(vars_of(d['i'], consts))
        rec = self.recipients.get(d['N'], set()) | self.recipients.get(const(d['name']), set()) | self.recipients.get(const('%s %s' % (d['label'], d['name'])), set())
        d['voters'] = [x for x in ags if x not in rec]
        d['recs'] = [x for x in ags if x in rec]
        for x in rec - set(ags) if not d['fixed'] else ():
            self.unmapped.append((d, '--recipient names %s, which is no agent of the act' % x))
        d['skip'] = False
        if d['roles']:
            self.unmapped.append((d, 'a role in place of a guard, %s: read as the guard that it names' % ', '.join(d['roles'])))
        if any(re.match(r'[<>]', a) for l in H + d['B'] for a in l[2]):
            self.unmapped.append((d, 'not mapped: a literal counts atoms, as >=N, which is no term of Definition "Syntax" of the Calculus'))
            d['skip'] = True

    def own(self, l):
        """A literal of a contract as the printed contract has it: undertook for undertake."""
        return (l[0], 'undertook', l[2]) if l[1] == 'undertake' else l

    def prim(self, d, l):
        return l[1] not in d['comp'] and l[1] not in d['der']

    def Hx(self, d, x):
        return [self.own(l) for l in d['H'] if l[2][0] == x]

    def Bx(self, d, x):
        """B_x: the literals of B at x, and the literals of person and of undertook by which R2, R3 and R4 of the Calculus
        hold of x."""
        c = d['contract']
        out = [self.own(l) for l in d['B'] if l[2][0] == x]
        und = [l[2][1] for l in d['H'] if l[1] == 'undertake' and not l[0] and l[2][0] == x]
        if x in d['created']:
            out += [L(True, 'person', x), L(True, 'undertook', x, '_')]                # R3
        else:
            if self.text[c] not in und or x not in d['Q']:
                out.append(L(False, 'undertook', x, self.text[c]))                       # R2, and R4 of an agent that does not guard the act
            for t in und:                                                                # R4
                g = [k for k in self.contracts if self.text[k] == t]
                for s in (self.supers[g[0]] if g else []):
                    if self.text[s] not in und:
                        out.append(L(False, 'undertook', x, self.text[s]))
            if und and x not in d['Q']:
                out.append(L(True, 'person', x))
        return list(dict.fromkeys(out))

    def Bo(self, d, y):
        """B°_y: the primitive atoms of B_y in which another agent occurs, and met(z) for each other agent z of C or of H
        that occurs in none of them and that C does not create."""
        names = set(d['ags']) | set(d['headagents'])
        out = [l for l in self.Bx(d, y) if not l[0] and self.prim(d, l) and (set(vars_of(l[2][1:], d['consts'])) & names) - {y}]
        seen = {x for l in out for x in vars_of(l[2][1:], d['consts'])}
        return out + [L(False, 'met', y, z) for z in d['ags'] + d['headagents'] if z != y and z not in seen and z not in d['created']]

    def w23(self, d, x):
        """The literals of B_x that W2 and W3 of the Calculus require for H_x."""
        out = []
        for l in self.Hx(d, x):
            if l[0]:
                out += [(False, l[1], l[2])] if not any(ANON.search(a) for a in l[2]) else []
            elif l[1] in d['func'] and x not in d['created']:
                out += [b for b in self.Bx(d, x) if b[0] and b[1] == l[1] and b[2][:-1] == l[2][:-1]]
        return out

    def wiped(self, d, x):
        """The literals that the head of Close with the commit has at an agent that the act creates, by W3 of the Calculus: the act creates it, and Close does not."""
        H = self.Hx(d, x)
        ls = [L(True, l[1], *(l[2][:-1] + type(l[2])(['_']))) for l in H if not l[0] and x in d['created'] and l[1] in d['func']]
        return [l for l in dict.fromkeys(ls) if l not in H]

    def proposers(self, d):
        """The proposers of the implication ("The proposer"): each initiator that guards it; with no guard, an initiator that is a voter, whose conditions name each other agent."""
        if d['Q']:
            return [p for p in d['Q'] if p in d['inits']]
        ps = [p for p in d['inits'] if p in d['voters'] and set(d['ags']) - {p} <= self.named(d, p)]
        # One whose conditions have no atom with the anonymous variable, by which the assumption of Section 3, "The proposer", may fail, if there is one; of these the first with the most conditions.
        sure = [p for p in ps if not any(not l[0] and l[2][0] == p and ANON.search(a) for l in d['B'] for a in l[2])]
        return sorted(sure or ps, key=lambda p: -sum(l[2][0] == p for l in d['B']))[:1]

    def named(self, d, x):
        """The names in the primitive atoms of B_x: the agents among them are those that the conditions on x name."""
        return {y for l in self.Bx(d, x) if not l[0] and self.prim(d, l) for y in vars_of(l[2][1:], d['consts'])}

    def first_proposers(self, d):
        """Section 4, "The first proposer"."""
        out = []
        person = {x for x in d['ags'] if L(False, 'person', x) in d['B']}
        creators = [y for y in d['Q'] if y in d['inits']][:1] if d['created'] else None
        for y in d['Q']:
            if y not in d['inits'] or (creators is not None and y not in creators):
                continue
            named = self.named(d, y)
            if all(z in named or z in d['Q'] and y in person and z in person for z in d['ags'] + d['headagents'] if z != y and z not in d['created']):
                out.append(y)
        return out

    def same_volition(self, d, e):
        """The pairs of a substitution of variables of d and one of the variables of e, by terms, under which an act of d
        and an act of e have one volition; d and e may be one implication, and the variables of e have an x after them."""
        if e['C'] != d['C'] or len(e['ags']) != len(d['ags']) or len(e['H']) != len(d['H']):
            return []
        new = {v: v + 'x' for v in e['tvars'] if v not in e['fixed']}
        dag, eag = {x for x in d['agentnames'] if x not in d['fixed']}, {new[x] for x in e['agentnames'] if x in new}
        head = [(l[0], l[1], tuple(tree(subst(a, new)) for a in l[2])) for l in e['H']]
        dhead = [(l[0], l[1], tuple(tree(a) for a in l[2])) for l in d['H']]

        def value(t, th):
            while isinstance(t, str) and t in th:
                t = th[t]
            return t

        def full(t, th):
            t = value(t, th)
            return t if isinstance(t, str) else (t[0],) + tuple(full(a, th) for a in t[1:])

        def isvar(t):
            return isinstance(t, str) and t[0].isupper()

        def unify(a, b, th):
            """th with bindings under which a and b are one term, or None.  A variable over agents has no value but an agent."""
            if th is None:
                return None
            a, b = value(a, th), value(b, th)
            if a == b:
                return th
            va, vb = isvar(a), isvar(b)
            if '_' in (a, b):                                          # no term is an anonymous variable
                return None
            if va and vb:
                # a variable of e goes to one of d, and one that is not over agents to one that is
                if (b in new.values()) > (a in new.values()) or (b in new.values()) == (a in new.values()) and a in dag | eag and b not in dag | eag:
                    a, b = b, a
                if a in dag and b in dag or a in eag and b in eag:
                    return None                                        # an act is proper
                return dict(th, **{a: b})
            if va or vb:
                a, b = (a, b) if va else (b, a)
                if a in dag | eag or a in leaves(full(b, th)):
                    return None
                return dict(th, **{a: b})
            if isinstance(a, str) or isinstance(b, str) or a[0] != b[0] or len(a) != len(b):
                return None
            for x, y in zip(a[1:], b[1:]):
                th = unify(x, y, th)
            return th

        def heads(ls, ms, th):
            if not ls:
                yield th
                return
            for n, m in enumerate(ms):
                if m[:2] == ls[0][:2] and len(m[2]) == len(ls[0][2]):
                    t2 = th
                    for a, b in zip(ls[0][2], m[2]):
                        t2 = unify(a, b, t2)
                    if t2 is not None:
                        yield from heads(ls[1:], ms[:n] + ms[n + 1:], t2)

        def rest(vs, th):
            """The other variables over agents of e.  Each is an agent of d or another agent, one case for each, since
            distinct variables over agents have distinct values in an act."""
            if not vs:
                yield th
                return
            used = {value(x, th) for x in eag}
            for u in [x for x in d['tvars'] if x in dag and x not in used]:
                yield from rest(vs[1:], dict(th, **{vs[0]: u}))
            yield from rest(vs[1:], th)
        out = []
        for perm in itertools.permutations(d['ags']):
            for th in heads(head, dhead, dict(zip((new[x] for x in e['ags']), perm))):
                values = [value(x, th) for x in sorted(eag)]
                if len(set(values)) < len(values):
                    continue
                for t2 in rest([x for x in sorted(eag) if x not in th], th):
                    pair = ({v: text(full(v, t2)) for v in d['tvars'] if v in t2}, {v: text(full(new[v], t2)) for v in new})
                    if pair not in out:
                        out.append(pair)
        return out

    # ---- the rules of Figure 2

    def emit(self, rule, case, head, body, guards=()):
        head, body = list(dict.fromkeys(head)), list(dict.fromkeys(body))
        self.out.append((rule, case, head, body, list(guards)))

    def generic(self):
        e = self.emit
        e('Undertake', 'the implied undertaking of the printed contract', [L(False, 'undertake', 'Alice', TP)], [L(False, 'person', 'Alice')], ['Alice'])
        e('Meet', '', [L(False, 'met', 'Alice', 'Bob')], [L(False, 'person', 'Alice'), L(False, 'person', 'Bob')], ['Alice', 'Bob'])
        e('Communicate', '', [L(True, 'send', 'Alice', 'Mu', 'Bob'), L(False, 'rec', 'Bob', 'Mu')], [L(False, 'send', 'Alice', 'Mu', 'Bob')])
        # "More implications", item 5: what an agent no longer waits for
        at = 'e(Alice,Kn,An)'
        for what, m in (('a vote yes', 'yes(%s,Bob)' % at), ('a vote no', 'no(%s,Bob)' % at)):
            e('Remove', '%s on an attempt that the agent has not open' % what, [L(True, 'rec', 'Alice', m)], [L(False, 'rec', 'Alice', m), L(True, 'sent', 'Alice', at, '_')])
        m = 'ready(%s,Bob)' % at
        e('Remove', 'an answer to a request that the agent has no more', [L(True, 'rec', 'Alice', m)], [L(False, 'rec', 'Alice', m), L(True, 'asked', 'Alice', 'Kn', '_', '_', '_')])
        e('Remove', 'an answer to a request with a later attempt', [L(True, 'rec', 'Alice', m)], [L(False, 'rec', 'Alice', m), L(False, 'asked', 'Alice', 'Kn', 'Ap', '_', '_'), L(False, 'less', 'Alice', 'An', 'Ap')])

    def compl(self, l):
        return (not l[0], l[1], l[2])

    def present(self, y):
        return [('a person', L(False, 'person', y)), ('an agent that undertook a contract', L(False, 'undertook', y, '_'))]

    def ready(self, d, x):
        """x is ready ("Notation", item 7): one case for the will and one for an attempt that it agreed to, if x is a guard."""
        ways = [('', [])] if x not in d['Q'] else [('willing', [L(False, 'willing', x, d['i'])]), ('bound', [L(False, 'busy', x, '_', '_', d['i'])])]
        return [(w, ls + self.Bx(d, x)) for w, ls in ways]

    def not_ready(self, d, x):
        """x is not ready ("Notation", item 8): one case for each condition, and one for the will, if x is a guard."""
        out = [('for %s' % show(l), [self.compl(l)]) for l in self.Bx(d, x)]
        return out + ([('not willing', [L(True, 'willing', x, d['i']), L(True, 'busy', x, '_', '_', d['i'])])] if x in d['Q'] else [])

    def clears(self, p, a):
        """p clears the attempt (p, k, a) ("Notation", item 10)."""
        e, every = 'e(%s,Kn,%s)' % (p, a), 'e(%s,Kn,_)' % p
        return [L(True, 'sent', p, e, '_'), L(True, 'waits', p, e, '_'), L(True, 'rec', p, 'yes(%s,_)' % e), L(True, 'rec', p, 'no(%s,_)' % e), L(True, 'rec', p, 'ready(%s,_)' % every),
                L(True, 'rec', p, 'att(%s,_)' % e), L(True, 'line', p, e, '_', '_'), L(True, 'busy', p, e, '_', '_')]

    def send(self, x, m, y):
        """x sends y the message m; a message to itself is in its record ("Notation", item 11)."""
        return L(False, 'rec', x, m) if x == y else L(False, 'send', x, m, y)

    def map(self, d):
        e, N, g, i, Q, V = self.emit, d['N'], d['T'], d['i'], d['Q'], d['voters']
        of = '%s %s' % (d['label'], d['name']) + ''.join(', with %s %s' % x for x in d['fixed'].items())
        props = [] if d['skip'] else self.proposers(d)
        if d['skip']:
            return
        if not props:
            self.unmapped.append((d, 'no guard, and no initiator that votes and whose conditions name each other agent (W7 of the Calculus)'))
            return
        will, unwill = lambda x: L(False, 'willing', x, i), lambda x: L(True, 'willing', x, i)
        creator = ([y for y in Q if y in d['inits']] or [None])[0] if d['created'] else None
        # Willing and Withdraw.  A guard with a request of the volition cancels it before it wills the volition again.  The Willing that starts an agent has
        # no such literal, which would have the agent in its body: a request of that volition comes after the start.
        for y in Q:
            none = L(True, 'asked', y, '_', '_', '_', i)
            for who, pres in self.present(y):
                if y == creator:
                    made = [l for z in sorted(d['created']) for l in (L(False, 'maker', z, y), L(False, 'started', y, z), L(False, 'undertake', z, TP))]
                    e('Willing', '%s, of %s, %s, which creates %s' % (of, y, who, ' and '.join(sorted(d['created']))), [will(y)] + made, self.Bo(d, y) + [pres], [y])
                    e('Willing', '%s, of %s, %s, which started %s' % (of, y, who, ' and '.join(sorted(d['created']))), [will(y)], self.Bo(d, y) + [L(False, 'started', y, z) for z in sorted(d['created'])] + [pres, none], [y])
                elif not d['created']:
                    e('Willing', '%s, of %s, %s' % (of, y, who), [will(y)], self.Bo(d, y) + [pres, none], [y])
                for p in props:
                    if p != y:
                        e('Willing', '%s, of %s, %s, with the request by %s in its record' % (of, y, who, p), [will(y)], [L(False, 'rec', y, 'req(%s,Kn,%s)' % (p, g)), pres, none], [y])
            e('Withdraw', '%s, of %s' % (of, y), [unwill(y)], [will(y)], [y])
        for p in props:
            self.proposed(d, p, '%s, by %s' % (of, p))

    def proposed(self, d, p, by):
        """The implications with the proposer p.  C is mapped once for each order of its voters; an implication that has no agent by its place in the order is here once, for each order."""
        e, N, g, i, Q, V = self.emit, d['N'], d['T'], d['i'], d['Q'], d['voters']
        will, unwill = lambda x: L(False, 'willing', x, i), lambda x: L(True, 'willing', x, i)
        at, req, cancel = lambda a: 'e(%s,Kn,%s)' % (p, a), 'req(%s,Kn,%s)' % (p, g), 'cancel(%s,Kn,%s)' % (p, g)
        E, E1 = at('An'), at('Ap')
        others, guards = [x for x in V if x != p], [x for x in Q if x != p]
        asked = lambda a: L(False, 'asked', p, 'Kn', a, g, own)
        unasked = lambda a: L(True, 'asked', p, 'Kn', a, g, own)
        own = i if Q else 'none'                                                   # the volition of a request, or none for an act with no guard
        first = L(True, 'sent', p, E, '_')
        names = lambda *xs: ', '.join(x for x in xs if x)
        b = lambda x: i if x in Q and x != p else 'none'
        rc = lambda x, m: L(False, 'rec', x, m)
        nr = lambda x, m: L(True, 'rec', x, m)
        # Ask
        for w, ready in self.ready(d, p):
            quiet = [L(True, 'asked', p, '_', '_', g, '_'), nr(p, 'req(_,_,%s)' % g), L(False, 'first', p, g)]
            e('Ask', names(by, w), [L(False, 'asked', p, 'Kp', '0', g, own), L(False, 'count', p, 'Kp'), L(True, 'count', p, 'Kn')] + [self.send(p, 'req(%s,Kp,%s)' % (p, g), y) for y in guards],
              [L(False, 'count', p, 'Kn')] + ready + quiet + [L(False, 'next', p, 'Kn', 'Kp')])
            e('Ask', names(by, w, 'with no number'), [L(False, 'asked', p, '1', '0', g, own), L(False, 'count', p, '1')] + [self.send(p, 'req(%s,1,%s)' % (p, g), y) for y in guards],
              [L(True, 'count', p, '_')] + ready + quiet)
        # Consent
        for y in guards:
            m = 'ready(%s,%s)' % (at('0'), y)
            for w, ready in self.ready(d, y):
                e('Consent', names(by, 'of %s' % y, w), [rc(y, m), L(False, 'send', y, m, p)], [rc(y, req)] + ready + [nr(y, m)])
        for y in others:
            for w, ready in self.ready(d, y):
                e('Consent', names(by, 'again, of %s' % y, w), [L(True, 'again', y, E, g), L(False, 'send', y, 'ready(%s,%s)' % (E, y), p)], [L(False, 'again', y, E, g)] + ready)
        # Cancel
        ends = [unasked('An')] + self.clears(p, 'An') + [L(False, 'send', p, cancel, y) for y in guards]
        for w, ls in self.not_ready(d, p):
            e('Cancel', names(by, 'with no attempt', w), ends, [asked('An')] + ls + [first, L(True, 'waits', p, E, '_')])
            for x in others:
                e('Cancel', names(by, 'while it waits for %s' % x, w), ends + ([] if x in Q else [L(False, 'send', p, cancel, x)]), [asked('An')] + ls + [first, L(False, 'waits', p, E, x)])
        # Attempt
        answers = [rc(p, 'ready(%s,%s)' % (at('0'), y)) for y in guards]
        for order in itertools.permutations(V):
            inorder = [L(False, 'in_order', p, 'keys(%s)' % ','.join(order))] if len(order) > 1 else []
            how = 'in the order %s' % ' '.join(order) if inorder else ''
            to = lambda a: [L(False, 'sent', p, at(a), order[0]), self.send(p, 'att(%s,%s)' % (at(a), g), order[0])]
            for w, ready in self.ready(d, p):
                e('Attempt', names(by, 'the first', w, how), [asked('1'), unasked('0')] + [self.compl(l) for l in answers] + to('1'), [asked('0')] + ready + answers + inorder)
                for x in others:
                    had = [L(False, 'waits', p, E, x), rc(p, 'ready(%s,%s)' % (E, x))]
                    e('Attempt', names(by, 'the next, after a vote no of %s' % x, w, how), [asked('Ap'), unasked('An')] + [self.compl(l) for l in had] + to('Ap'), [asked('An')] + ready + had + [L(False, 'next', p, 'An', 'Ap')] + inorder)
                for x, y in zip(order, order[1:]):
                    e('Attempt', names(by, 'to %s after %s' % (y, x), w, how), [L(False, 'sent', p, E, y), self.send(p, 'att(%s,%s)' % (E, g), y)],
                      [asked('An')] + ready + [L(False, 'sent', p, E, x), rc(p, 'yes(%s,%s)' % (E, x)), L(True, 'sent', p, E, y)] + inorder)
            for j, x in enumerate(order):
                there = [L(False, 'sent', p, E, x)] + [L(True, 'sent', p, E, y) for y in order[j + 1:j + 2]] + inorder
                aborts = [L(False, 'send', p, 'abort(%s)' % E, y) for y in order[:j + 1] if y != p]
                for w, ls in self.not_ready(d, p) + [('the giving up', [])]:
                    e('Cancel', names(by, 'with the attempt at %s' % x, w, how), ends + aborts, [asked('An')] + ls + there)
                if x != p:
                    e('Decide', names(by, 'the abort for a vote no of %s' % x, how), self.clears(p, 'An') + [L(True, 'sent', p, E, x), L(False, 'waits', p, E, x)] + aborts[:-1] + [L(False, 'send', p, 'retry(%s)' % E, x)],
                      [asked('An'), L(False, 'sent', p, E, x), rc(p, 'no(%s,%s)' % (E, x))] + inorder)
        # Line up, Vote
        att = 'att(%s,%s)' % (E, g)
        for x in V:
            e('Line up', '%s, of %s' % (by, x), [L(False, 'line', x, E, g, 'Mn'), nr(x, att), L(False, 'tick', x, 'Mp'), L(True, 'tick', x, 'Mn')], [rc(x, att), L(False, 'tick', x, 'Mn'), L(False, 'next', x, 'Mn', 'Mp')])
            e('Line up', '%s, of %s, with no number' % (by, x), [L(False, 'line', x, E, g, '0'), nr(x, att), L(False, 'tick', x, '1')], [rc(x, att), L(True, 'tick', x, '_')])
            line, rest = L(False, 'line', x, E, g, 'Mn'), [L(True, 'busy', x, E, g, b(x)), L(True, 'ahead', x, '_', 'Mn', g)]
            for w, ready in self.ready(d, x):
                e('Vote', names(by, 'yes, of %s' % x, w), [L(False, 'busy', x, E, g, b(x)), self.send(x, 'yes(%s,%s)' % (E, x), p)], [line] + ready + rest)
            for w, ls in self.not_ready(d, x) if x != p else ():
                e('Vote', names(by, 'no, of %s' % x, w), [self.compl(line), L(False, 'voted', x, E, g), L(False, 'send', x, 'no(%s,%s)' % (E, x), p)], [line] + ls + rest)
        # Decide, the commit
        com, mine = 'commit(%s,%s)' % (E, g), p in Q
        e('Decide', '%s, the commit' % by, self.Hx(d, p) + ([unwill(p)] if mine else []) + [unasked('An')] + self.clears(p, 'An') + [L(False, 'send', p, com, x) for x in d['ags'] if x != p],
          [asked('An')] + ([will(p)] if mine else []) + [L(False, 'busy', p, E, g, 'none')] + [rc(p, 'yes(%s,%s)' % (E, x)) for x in V] + self.w23(d, p))
        # Close
        answered = lambda x: [nr(x, 'req(%s,Kn,_)' % p), nr(x, 'ready(e(%s,Kn,_),%s)' % (p, x))]
        for x in others:
            had = [L(False, 'line', x, E, g, 'Mn'), L(False, 'busy', x, E, g, b(x))]
            for w, wb, wh in (('willing', [will(x)], [unwill(x)]), ('not willing', [unwill(x)], [])):
                e('Close', '%s, the commit, of %s, %s' % (by, x, w), self.Hx(d, x) + self.wiped(d, x) + wh + [self.compl(l) for l in had] + answered(x) + [nr(x, com)], [rc(x, com)] + had + wb + self.w23(d, x))
            ab, re = 'abort(%s)' % E, 'retry(%s)' % E
            for w, l in (('before it is in line', rc(x, att)), ('in line', had[0]), ('after its vote no', L(False, 'voted', x, E, g))):
                e('Close', '%s, the abort, of %s, %s' % (by, x, w), [nr(x, 'att(%s,_)' % E), L(True, 'line', x, E, '_', '_'), L(True, 'busy', x, E, '_', '_'), L(True, 'voted', x, E, '_'), nr(x, ab)], [rc(x, ab), l])
            e('Close', '%s, the abort with which %s is asked again' % (by, x), [L(False, 'again', x, E, g), L(True, 'voted', x, E, g), nr(x, re)], [rc(x, re), L(False, 'voted', x, E, g)])
            e('Close', '%s, the cancellation, of %s' % (by, x), answered(x) + [L(True, 'again', x, 'e(%s,Kn,_)' % p, '_'), nr(x, cancel)],
              [rc(x, cancel), L(True, 'voted', x, 'e(%s,Kn,_)' % p, '_')] + ([rc(x, req)] if x in Q else []))
        for x in d['recs']:
            e('Close', '%s, the commit, of the recipient %s' % (by, x), self.Hx(d, x) + [nr(x, com)], [rc(x, com)])

    PROTOCOL = ('person()', 'persistent undertook(Contract)', 'willing(Volition)', 'met(Agent)', 'started(Agent)', 'maker(Agent)', 'rec(Message)', 'send(Message,Agent)',
                'count(Number)', 'asked(Number,Number,Act,Volition)', 'sent(Attempt,Agent)', 'waits(Attempt,Agent)', 'tick(Number)', 'line(Attempt,Act,Number)', 'busy(Attempt,Act,Volition)',
                'voted(Attempt,Act)', 'again(Attempt,Act)')

    def declared(self):
        """The predicates of the contracts: the primitive and the computable ones, each with its kind and its places, and
        the derived ones, each with its clause and its places."""
        preds, derived, dplaces = {}, {}, {}
        for d in self.acts:
            derived.update(d['der'])
            ofclause = [l for h, b in d['der'].values() for l in b]
            for l in d['H'] + d['B'] + ofclause:
                l = self.own(l)
                if l[1] in d['der']:
                    e = dplaces.setdefault(l[1], [False] * (len(l[2]) - 1))
                    dplaces[l[1]] = [x or a in d['agentnames'] for x, a in zip(e, l[2][1:])]
                if l[1] in ('person', 'undertook') or l[1] in d['der']:
                    continue
                args = l[2][1:]
                kind = ('computable' if l[1] in d['comp'] else 'primitive', l[1] in d['fnc'] if l[1] in d['comp'] else l[1] in d['func'], l[1] in d['refl'], l[1] in d['pers'], l[1] in d['count'])
                e = preds.setdefault(l[1], [kind, [False] * len(args)])
                if e[0] != kind or len(e[1]) != len(args):
                    self.unmapped.append((d, 'the predicate %s has two declarations among the contracts' % l[1]))
                    continue
                for j, a in enumerate(args):
                    e[1][j] = e[1][j] or a in d['agentnames']
        return preds, derived, dplaces

    def distinct(self):
        """Two contracts that declare one predicate name have a common subcontract in the set or are a contract and its supercontract, so by C3 of the Calculus the name is of one predicate.  Otherwise the set is refused."""
        names = {}
        for c in self.contracts:
            lex = self.w.lexicon(c)
            names[c] = ({q for t, q, a in lex.basic + lex.roles} | lex.env_preds() | lex.env_preds('fn')) - {'person', 'undertake', 'undertook'} - self.syntax['NUM']
        for p in sorted(set().union(*names.values())):
            by = [c for c in self.contracts if p in names[c] and not any(p in names[s] for s in self.supers[c])]
            for c, d in itertools.combinations(by, 2):
                if not any({c, d} <= {e, *self.supers[e]} for e in self.contracts):
                    sys.exit('cvgi.py: %s and %s, with no common subcontract, each declare %s' % (c, d, p))

    def depends(self, p):
        """The predicates on which the computable predicate p of a contract may depend.  A phrase of numbers depends on none.
        Each other depends, by the Calculus, only on the predicates of the contract that declares it, of itself or by
        inheritance, its supercontracts' among them; the types of its algorithm, once it is written, give fewer.  The current
        date is no phrase of numbers: it depends on the time that its agent keeps."""
        out = set()
        declares = lambda c: p in self.w.lexicon(c).env_preds() | self.w.lexicon(c).env_preds('fn')
        for c in self.contracts if p not in self.syntax['NUM'] - {'today'} else ():
            if declares(c) and not any(declares(s) for s in self.supers[c]):
                for s in [c] + self.supers[c]:
                    lex = self.w.lexicon(s)
                    out |= {q for t, q, a in lex.basic + lex.roles} - lex.env_preds() - lex.env_preds('fn') - set(lex.der_clauses())
        return sorted(out - {'person', 'undertake'} - self.syntax['NUM'])

    def pairs(self, d):
        """The pairs of variables over agents of the implication that are possibly one."""
        return sorted({tuple(sorted(x)) for x in d['one'] if set(x) <= set(d['tvars']) & d['agentnames']})

    def term(self, heirs=False):
        """The set of the contracts and the recipients, as terms of GLP."""
        name = lambda x: x[len('of_contracts_'):] if x.startswith('of_contracts_') else x
        q = lambda x: "'%s'" % x
        qs = lambda xs: '[%s]' % ','.join(q(x) for x in xs)
        preds, derived, dplaces = self.declared()

        def parse(a, consts):
            """A term of an implication as a term of GLP."""
            toks, k = re.findall(r"'[^']*'|[A-Za-z0-9_]+|\S", a), 0

            def one():
                nonlocal k
                t = toks[k]
                k += 1
                if t == '#':
                    return "fn('#',[%s])" % one()
                if t == '_':
                    out = 'any'
                elif t[0] == "'" or t in consts or t[0].islower() or t.isdigit():
                    out = 'con(%s)' % (t if t.isdigit() else q(t.strip("'")))
                elif t[0].isupper():
                    out = 'var(%s)' % q(t)
                else:
                    sys.exit('cvgi.py: no term of GLP for %s' % a)
                if k < len(toks) and toks[k] == '(':
                    args = []
                    while toks[k] != ')':
                        k += 1
                        args.append(one())
                    k += 1
                    out = 'fn(%s,[%s])' % (q(t), ','.join(args))
                if k < len(toks) and toks[k] == '@':
                    k += 1
                    out = "fn('@',[%s,%s])" % (out, one())
                return out
            t = one()
            if k != len(toks):
                sys.exit('cvgi.py: no term of GLP for %s' % a)
            return t

        def lit(l, consts):
            a = 'at(%s,%s,[%s])' % (q(l[2][0]), q(name(l[1])), ','.join(parse(t, consts) for t in l[2][1:]))
            return ('neg(%s)' if l[0] else 'pos(%s)') % a
        lits = lambda ls, consts: '[%s]' % ','.join(lit(l, consts) for l in ls)
        types = lambda places: '[%s]' % ','.join(q('Agent' if x else 'Any') for x in places)
        decls = []
        for p in sorted(preds):
            (kind, fun, refl, pers, count), places = preds[p]
            mods = [w for w, on in (('functional', fun), ('reflexive', refl), ('persistent', pers), ('counted', count)) if on]
            decls.append('%s(%s,[%s],%s%s)' % (kind, q(name(p)), ','.join(mods), types(places), ',' + qs(self.depends(name(p))) if kind == 'computable' else ''))
        for p in sorted(derived):
            h, b = derived[p]
            decls.append('derived(%s,%s,%s,%s,%s)' % (q(name(p)), types(dplaces.get(p, [False] * (len(h[2]) - 1))), q(h[2][0]), qs(h[2][1:]), lits(b, ())))
        contracts = []
        for c in self.contracts:
            imps = []
            for d in self.acts:
                if d['contract'] != c:
                    continue
                H, B = d['source']
                if any(re.match(r'[<>]', a) for l in H + B for a in l[2]):
                    print('%s %s: left out: a literal counts atoms, as >=N, which is no term of Definition "Syntax" of the Calculus' % (d['label'], d['name']), file=sys.stderr)
                    continue
                ls = [lits(x, d['consts']) for x in (H, B)]
                imps.append('vgi(%s,%s,%s,%s,%s,[%s])' % (q(d['N']), ls[0], ls[1], qs(d['Q']), qs(sorted(d['agentnames'])), ','.join('one(%s,%s)' % (q(x), q(y)) for x, y in self.pairs(d))))
            contracts.append('contract(%s,%s,[%s])' % (q(self.text[c]), qs(self.text[x] for x in self.supers[c]), ','.join(imps)))
        recs = ['recipient(%s,%s)' % (q(d['N']), q(x)) for d in self.acts for x in d['recs']]
        return ['set([%s],[%s])' % (','.join(decls), ','.join(contracts)), '[%s]' % ','.join(recs)] + (['', self.heirs(), self.lines(), self.texts()] if heirs else [])

    def heirs(self):
        """Each contract of the set, and each that one of them inherits from, with those that it inherits from, by the names of
        the modules of their algorithms: a digital contract and its abstract one have one module."""
        read = self.syntax['gcsas'].read_sas
        module = lambda c: re.sub('^digital_', '', const(c))

        def parents(c, seen):
            _, first, near, _, _ = read(self.w, c)
            for p in near:
                if p not in seen and p not in self.syntax['gcsas'].supers(c, first):
                    seen.add(p)
                    parents(p, seen)
            return seen
        up = {c: parents(c, set()) for c in self.contracts}
        for c in sorted(set().union(*up.values()) - set(up)):
            up[c] = parents(c, set())
        return '[%s]' % ','.join("heir('%s',[%s])" % (module(c), ','.join("'%s'" % x for x in sorted({module(p) for p in up[c]} - {module(c)}))) for c in sorted(up))

    def texts(self):
        """texts([text(Name, Lines), ...]): the text of the contract that is named first, which a person undertakes (Appendix B,
        "Undertaking"), and those of the contracts that it inherits from and of its supercontracts, each after one that names it."""
        q = lambda x: "'%s'" % x.replace('\\', '\\\\').replace("'", "\\'")
        todo, out = [self.contracts[0]], []
        for c in todo:
            out.append(open('rev/%s.txt' % self.syntax['NM'].file_of(c), encoding='utf-8').read().split('\n'))
            todo += [p for p in self.syntax['gcsas'].read_sas(self.w, c)[2] if p not in todo]
        return 'texts([%s])' % ','.join('text(%s,[%s])' % (q(ls[0]), ','.join(q(l) for l in ls[1:] if l)) for ls in out)

    def lines(self):
        """acts([of(C, Parents, Acts), ...]): each contract of the set, and each whose lines of the pragmas they may have (Appendix B,
        "Pragmas"), with those that it inherits from and its acts.  An act is act(K, N, Name, Vars, Froms): its place in C, the
        name of its implication, or none if C is not in the set, its name in C, its variables, each v(X, T) with the type T that the
        contract gives it, in the order in which they first occur in its text, and what it is: first at(P) for each place P of its label,
        the first that of its origin, and then the acts of other contracts that it is, each cites(C1, K1) if a clause of C has the act, and from(C1, K1) if C inherits it."""
        g, q = self.syntax['gcsas'], lambda x: "'%s'" % x.replace('\\', '\\\\').replace("'", "\\'")
        acts, kinds, out, todo = {}, {}, [], list(self.contracts)

        def of(c):
            if c not in acts:
                if not any(d['contract'] == c for d in self.data):
                    with contextlib.redirect_stdout(io.StringIO()):
                        self.syntax['check'](c, self.w)
                acts[c] = [d for d in self.data if d['contract'] == c]
            return acts[c]
        places = lambda d: re.split(r'\+|, ', d['label'])
        parts = lambda d: set(places(d))
        # Digital X has the pragmas that X is written with, and they name the places of X.
        named = lambda d: list(dict.fromkeys(y for x in places(d) for y in (re.sub('^Digital ', '', x), x)))

        def words(c, d):
            """The text of the act in the full text of its contract, as tools/gcsas.py writes it in gx."""
            hits = []
            for line in open('gx/%s.txt' % self.syntax['NM'].file_of(c), encoding='utf-8'):
                label, dot, rest = line.partition('. ')
                if dot and set(label.split(', ')) == parts(d):
                    hits += re.findall(r"(?:^|[.] |^\W )%s: (.*?)(?=[.] [A-Z][A-Za-z' -]{1,45}: |$)" % re.escape(d['name']), rest.strip())
            if len(hits) != 1:
                sys.exit('cvgi.py: %d texts of %s, %s of %s' % (len(hits), d['name'], d['label'], c))
            return hits[0]

        def typed(c, d, x):
            """The type of a variable of the act, as the contract that has the place of the label writes it."""
            for p in [p.rsplit(':', 1)[0] for p in d['label'].replace('+', ', ').split(', ')] + [None]:
                if (c, p) not in kinds:
                    kinds[c, p] = g.kinds_from(self.w, c, p)
                if kinds[c, p].get(x):
                    return ' or '.join(sorted(kinds[c, p][x]))
            return 'none'
        for c in todo:
            _, first, near, _, entries = g.read_sas(self.w, c)
            up = [p for p in near if p not in g.supers(c, first)]
            own = [e for e in entries if e['kind'] in ('act', 'cite')]
            rows = []
            for k, d in enumerate(of(c), 1):
                # An act that the contract inherits has no place of the contract in its label, and may have the name of one that it writes.
                # A contract may cite two acts of one name, of two contracts: each is that of the place that its label has.
                e, froms = None, []
                if any(x.startswith(c + ':') for x in parts(d)):
                    alike = [x for x in own if x['name'] == d['name']]
                    e = next((x for x in alike if x['kind'] == 'cite' and x['target'] in parts(d)), None) or next((x for x in alike if x['kind'] == 'act'), None) or (alike or [None])[-1]
                if e is None:
                    froms = [(p, j) for p in up for j, x in enumerate(of(p), 1) if x['name'] == d['name'] and parts(x) <= parts(d)]
                elif e['kind'] == 'cite':
                    p = e['target'].rsplit(':', 1)[0]
                    froms = [(p, j) for j, x in enumerate(of(p), 1) if e['target'] in parts(x) and x['name'] == (e.get('tname') or x['name'])]
                if len(froms) != 1 and (e is None and not froms or e is not None and e['kind'] == 'cite'):
                    sys.exit('cvgi.py: %s of %s is an act of %d contracts' % (d['name'], c, len(froms)))
                todo += [p for p, _ in froms if p not in todo]
                rows.append('act(%d,%s,%s,[%s],[%s])' % (k, q('%s_%d' % (self.text[c], k)) if c in self.text else 'none', q(d['name']),
                            ','.join('v(%s,%s)' % (q(x), q(typed(c, d, x))) for x in vars_of(words(c, d)) if any(x in vars_of(l[2]) for l in d['H'] + d['B'])),
                            ','.join(['at(%s)' % q(x) for x in named(d)] + ['%s(%s,%d)' % ('from' if e is None else 'cites', q(const(p)), j) for p, j in froms])))
            todo += [p for p in up if p not in todo]
            out.append('of(%s,[%s],[%s])' % (q(const(c)), ','.join(q(const(p)) for p in up), ','.join(rows)))
        return 'acts([%s])' % ','.join(out)

    def header(self):
        """The declarations of the printed contract, and for each implication that is mapped its name, its tuple, its voters
        and its recipients.  A place of a predicate is of an agent if an implication has a name of an agent in it."""
        out = ['Contract %s: volition-guarded two-phase commit of %s.' % (TP, ', '.join(self.contracts))]
        out += ['Declaration: primitive predicate %s.' % x.replace('persistent ', '') if not x.startswith('persistent') else
                'Declaration: persistent primitive predicate %s.' % x.replace('persistent ', '') for x in self.PROTOCOL]
        preds, derived, dplaces = self.declared()
        for name in sorted(preds):
            (kind, fun, refl, pers, count), places = preds[name]
            dep = ['of_contracts_' + x if x in PREDS else x for x in self.depends(re.sub('^of_contracts_', '', name))] if kind == 'computable' else []
            out.append('Declaration: %s%s predicate %s(%s)%s.' % (''.join(w + ' ' for w, on in (('functional', fun), ('reflexive', refl), ('persistent', pers), ('counted', count)) if on), kind,
                                                                   name, ','.join('Agent' if a else 'Any' for a in places), ' given ' + ', '.join(dep) if dep else ''))
        for name in sorted(derived):
            h, b = derived[name]
            out.append('Declaration: derived predicate %s(%s) with %s <- %s.' % (name, ','.join('Agent' if a else 'Any' for a in dplaces.get(name, [False] * (len(h[2]) - 1))), show(h), ', '.join(show(self.own(l)) for l in b)))
        out.append('Declaration: derived predicate ahead(Number,Number,Act) with ahead(Alice,Mp,Mn,Ge) <- line(Alice,Ef,Gf,Mp), less(Alice,Mp,Mn), conflicts(Alice,Gf,Ge).')
        out.append('Declaration: functional computable predicate next(Number,Number).')
        out.append('Declaration: computable predicate less(Number,Number).')
        out.append('Declaration: computable predicate first(Act).')
        out.append('Declaration: computable predicate conflicts(Act,Act).')
        out.append('Declaration: computable predicate in_order(Keys).')
        for c in self.contracts:
            out.append('Source contract %s: %s; supercontracts %s.' % (self.text[c], c, ', '.join(self.text[x] for x in self.supers[c]) or 'none'))
        for d in self.acts:
            if self.proposers(d) and not d['skip']:
                out.append('Source %s: %s; %s <- %s%s.' % (d['N'], self.text[d['contract']], ', '.join(show(l) for l in d['H']), ', '.join(show(l) for l in d['B']),
                                                           ' guarded by ' + ', '.join(d['Q']) if d['Q'] else ''))
                out.append('Implication %s: %s %s of %s; t(%s); voters %s; recipients %s.' % (
                    d['N'], d['label'], d['name'], d['contract'], ','.join(x + (':Agent' if x in d['agentnames'] else '') for x in d['tvars']),
                    ', '.join(d['voters']), ', '.join(d['recs']) or 'none'))
                one = self.pairs(d)
                if one:
                    out.append('Possibly one %s: %s.' % (d['N'], ', '.join('='.join(p) for p in one)))
                typed = [x for x in d['tvars'] if x not in d['agentnames'] and d['kinds'].get(x)]
                if typed:
                    out.append('Types %s: %s.' % (d['N'], '; '.join('%s, %s' % (x, ' or '.join(sorted(d['kinds'][x]))) for x in typed)))
        return out

    def run(self):
        self.generic()
        for d in self.cases:
            self.map(d)
        return self.out


class TermMapping(Mapping):
    """The mapping of a set that is a term, as --term prints it, with its recipients: the first two lines of a file."""

    def __init__(self, space, path):
        from cvgi_compare import parse
        self.syntax = space
        with open(path, encoding='utf-8') as f:
            (_, (decls, cons)), recs = parse(f.readline().rstrip('\n')), parse(f.readline().rstrip('\n') or '[]')
        kind = lambda *ks: {d[1][0] for d in decls if d[0] in ks}
        mod = lambda m, k: {d[1][0] for d in decls if d[0] == k and m in d[1][1]}
        consts = set()

        def term(t):
            if t == 'any':
                return '_'
            f, a = t
            if f == 'var':
                return a[0]
            if f == 'con':
                if VAR.fullmatch(a[0]):
                    consts.add(a[0])
                return a[0] if re.fullmatch('[A-Za-z0-9_]+', a[0]) else "'%s'" % a[0]
            ts = [term(x) for x in a[1]]
            return '#' + ts[0] if a[0] == '#' else '@'.join(ts) if a[0] == '@' else '%s(%s)' % (a[0], ','.join(ts))
        lits = lambda ls: [(l[0] == 'neg', l[1][0][1][1], tuple([l[1][0][1][0]] + [term(t) for t in l[1][0][1][2]])) for l in ls]
        der = {d[1][0]: ((False, d[1][0], tuple([d[1][2]] + d[1][3])), lits(d[1][4])) for d in decls if d[0] == 'derived'}
        self.given_by = {d[1][0]: d[1][3] for d in decls if d[0] == 'computable'}
        self.contracts = [c[1][0] for c in cons]
        self.text, self.supers, self.acts = {c: c for c in self.contracts}, {c[1][0]: c[1][1] for c in cons}, []
        for _, (c, _, imps) in cons:
            for _, (n, head, body, Q, over, ones) in imps:
                H, B = lits(head), lits(body)
                agents = {l[2][0] for l in H + B}
                inbody = {x for l in B for x in vars_of(l[2], consts)}
                self.acts.append(dict(contract=c, label=n, name='', N=n, H=H, B=B, Q=Q, roles=[], agents=agents, created={x for x in agents if Q and x not in Q and x not in inbody}, comp=kind('computable'),
                                      func=mod('functional', 'primitive'), count=mod('counted', 'primitive'), pers=mod('persistent', 'primitive'), fnc=mod('functional', 'computable'), refl=mod('reflexive', 'primitive'),
                                      der=der, consts=consts, kinds={}, agentnames=set(over), fixed={}, one=[tuple(o[1]) for o in ones]))
        for d in self.acts:
            H, B, Q = d['H'], d['B'], d['Q']
            every = {x for l in H + B for x in vars_of(l[2], consts)} | set(Q)
            d['inits'] = [x for x in (Q or sorted(d['agents'])) if every - {x} <= self.given(d, H, B, Q, d['created'], d['agentnames'] | d['agents'], x)]
            d['H'], d['B'] = list(dict.fromkeys(H)), list(dict.fromkeys(B))
            d['source'] = (d['H'], d['B'])
        self.mapped(['%s:%s' % tuple(r[1]) for r in recs])

    def distinct(self):
        """Two contracts that declare one predicate name have a common subcontract in the set or are a contract and its supercontract, so by C3 of the Calculus the name is of one predicate.  Otherwise the set is refused."""
        names = {}
        for c in self.contracts:
            lex = self.w.lexicon(c)
            names[c] = ({q for t, q, a in lex.basic + lex.roles} | lex.env_preds() | lex.env_preds('fn')) - {'person', 'undertake', 'undertook'} - self.syntax['NUM']
        for p in sorted(set().union(*names.values())):
            by = [c for c in self.contracts if p in names[c] and not any(p in names[s] for s in self.supers[c])]
            for c, d in itertools.combinations(by, 2):
                if not any({c, d} <= {e, *self.supers[e]} for e in self.contracts):
                    sys.exit('cvgi.py: %s and %s, with no common subcontract, each declare %s' % (c, d, p))

    def depends(self, p):
        return sorted(self.given_by[p])


def line(o):
    rule, case, head, body, guards = o
    return '%s%s: %s <- %s%s.' % (rule, ', ' + case if case else '', ', '.join(show(l) for l in head), ', '.join(show(l) for l in body),
                                  ' guarded by ' + ', '.join(guards) if guards else '')


def main():
    args, recs, mode, term, a = [], [], None, None, sys.argv[1:]
    while a:
        if a[0] == '--recipient':
            recs.append(a[1])
            a = a[2:]
        elif a[0] == '--set':
            term, a = os.path.abspath(a[1]), a[2:]
        elif a[0] in ('--report', '--term', '--terms'):
            mode = a[0]
            a = a[1:]
        else:
            args.append(a[0])
            a = a[1:]
    if len(args) < 2 - bool(term):
        sys.exit(__doc__)
    here = os.getcwd()
    space, data = load(args[0])
    m = TermMapping(space, term) if term else Mapping(space, data, args[1:], recs)
    out = m.term(mode == '--terms') if mode in ('--term', '--terms') else m.run()
    os.chdir(here)
    if mode in ('--term', '--terms'):
        print('\n'.join(out))
    elif mode == '--report':
        seen = []
        for d, why in m.unmapped:
            s = '%s %s: %s' % (d['label'], d['name'], why)
            if s not in seen:
                seen.append(s)
                print(s)
        for d in m.acts:
            if d['Q'] and not m.first_proposers(d):
                print('%s %s: no first proposer; %s' % (d['label'], d['name'], 'initiators: ' + ', '.join(d['inits']) if d['inits'] else 'no guard is an initiator'))
        print('%d contracts, %d implications, %d printed implications' % (len(m.contracts), len(m.acts), len(out)))
    else:
        print('\n'.join(m.header()))
        for o in out:
            print(line(o))


if __name__ == '__main__':
    main()
