#!/usr/bin/env python3
"""cvgi_steps.py TERM CONTRACT PROGRAM SHOWS ... --- is each step of a run of a compiled program a step of the printed contract?

The paper: EShapiro2/IVMAT at 68a9a10, Sections 3 and 8.  TERM has the set of the implications of the contracts, on its first
line.  CONTRACT is the printed contract, which the goal cvgi(SET, RECIPIENTS) of cvgi.glp prints of that set.  PROGRAM is the
file self.glp that compile.sh makes of it.  Each SHOWS has what the program showed in a run, with the state of the agent goal
after each input that it read and after each own act that it took: `now(Agent, State)` after `read(Agent, Input)` or
`took(Agent, Deed)`.  steps.sh makes the three.  The program of the test has nothing of the compiler but these files.

The program takes the run again on the printed contract.  It has the local state of each agent by the predicates of
Section 3, conflicts by its Definition "Conflict", and for each step it finds an implication of the rule that Section 8 gives for the step:

  an input    net, a message of the protocol: Communicate, of a message that was sent and not read yet
              person, undertake: Undertake;  request: Willing;  cancel: Withdraw
              approval yes, of an attempt: Willing, by an implication with the attempt in the record
              each other input alters no atom of the protocol
  an own act  meets: Meet;  proposes: Propose;  attempts: Attempt;  drops: Drop;  votes: Vote;  commits, and an abort of the
              proposer: Decide, by which it also gives up an act with no guard;  closes: Close;  wounds: Wound;  retracts, unrefuse, undecline: Retract
              removes, of a vote that came late: Decide, with no such attempt in the record

The act of the implication must be ready (R1 to R4 of the Calculus), and the local state of the agent after it must be the
state that the program shows, atom by atom.  An answer that alters nothing must have no ready implication of Willing that
alters something.  An agent that a Willing starts has its two atoms once it reads the message `started`.  At the end no message is
on its way, and no implication without a guard is ready but Propose of an act that the last report
of the machine does not show, or one with no guard and a voter that the machine does not reach, and the giving up of an act with no guard, which an agent may leave.  The program prints the number of the steps by each rule, the
implications that the runs took, by the contract's name, and each fault; and it fails if there is one.
"""
import collections, os, re, sys, tempfile

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cvgi_run
from cvgi_run import Contract, World, ANY, alter, amended, close, ground, match, matches
from cvgi_check import show
import cvgi_compare

sys.setrecursionlimit(100000)

RULES = {'meets': 'Meet', 'proposes': 'Propose', 'attempts': 'Attempt', 'drops': 'Drop', 'drops_refused': 'Drop', 'votes_yes': 'Vote', 'votes_no': 'Vote',
         'votes_unwilling': 'Vote', 'commits': 'Decide', 'refusal': 'Decide', 'decline': 'Decide', 'withdrawal': 'Decide', 'wounded': 'Decide', 'closes': 'Close',
         'closes_abort': 'Close', 'closes_voted': 'Close', 'gives_up': 'Decide', 'wounds': 'Wound', 'retracts': 'Retract', 'unrefuse': 'Retract', 'undecline': 'Retract', 'removes': 'Decide'}


# ---- the computable predicates of the contracts of the test, by their sentences, on the local state c of the agent a

def each_guardian(c, x, y, agreed, others):
    """Each guardian that the ward has is x, or one of others, or agreed with y."""
    return all(g == x or g in others or (g, y) in c.get(agreed, ()) for (g,) in c.get('has_guardian', ()))


DAY = 4             # the minutes of a day, in the programs of steps.sh


def minutes(c):
    return [int(t[-1][1]) for t in c.get('time', ())]


ALGORITHMS = {
    'all_agreed_guardian': lambda c, a, x, y: each_guardian(c, x, y, 'agreed_guardian', ()),
    'all_agreed_end': lambda c, a, x, y: each_guardian(c, x, y, 'agreed_end', (y,)),
    'judges_end': lambda c, a, x: 'JUDGES' in os.environ,   # the algorithm judges no friendship to end; with JUDGES=1 the program of the test has one that judges each so
    'rich': lambda c, a: True,                      # it has no algorithm, and compile.sh with ANY=1 makes it true
    'has_come': lambda c, a, d: any(t // DAY >= int(d[1]) for t in minutes(c)),
    'lighter': lambda c, a, n: len(c.get('link', ())) + 2 <= int(n[1]),
    'gt': lambda c, a, n, m: int(n[1]) > int(m[1]),
    'le': lambda c, a, n, m: int(n[1]) <= int(m[1]),
}
# the functional ones: the value of the last argument by the others
FUNCTIONS = {
    'first_minute': lambda c, a: 0,
    'next_minute': lambda c, a, t: int(t[1]) + 1,
    'links_of': lambda c, a: len(c.get('link', ())),
    'today': lambda c, a: ([t // DAY for t in minutes(c)] or [None])[0],
}


def one_atom(s, t):
    """The terms s and t, each with ANY in place of each anonymous variable, have a ground instance in common."""
    return ANY in (s, t) or s == t or s[0] == t[0] == 'f' and s[1] == t[1] and len(s[2]) == len(t[2]) and all(map(one_atom, s[2], t[2]))


def meet(a, b):
    return any(p == q and len(x) == len(y) and all(map(one_atom, x, y)) for p, x in a for q, y in b)


class Local(World):
    """A state of the agents, in which a derived atom and one of a functional computable predicate may have a variable with no value."""

    def __init__(self, con, persons, others):
        super().__init__(con, persons, others)
        self.touches, self.clashes = {}, {}

    def reads(self, p):
        """The primitive predicates on which a computable or a derived one rests."""
        d = self.con.decl[p]
        return {q for b in d['body'] for q in ([b[2]] if self.con.prim(b) else self.reads(b[2]))} if d['kind'] == 'derived' else self.con.reads.get(p, set())

    def touched(self, x, g):
        """What the act g, its name and its tuple, changes at x; what it requires or forbids there; the predicates that it derives from there; and its volition: Section 3, "Conflicts"."""
        if (x, g) not in self.touches:
            con, (n, t) = self.con, g
            s, env = con.source[n], dict(zip(con.acts[n]['tvars'], t[2]))
            args = lambda l: tuple(cvgi_run.image(a, env) for a in (l[3][1:-1] if con.counted(l[2]) else l[3][1:]))
            here = lambda ls: [l for l in ls if env[l[3][0][1]] == ('c', x)]
            changes = {(l[2], args(l)) for l in here(s['head'])}
            begun = [l[3][1][1] for l in here(s['head']) if l[2] == 'undertake']
            tests = {('undertake', (('c', u),)) for u in {con.contract_of[n]}.union(*(con.supers[u] for u in begun if u in con.supers)) - set(begun)}
            if x in [env[z][1] for z in s['created']]:
                tests.add(('undertake', (ANY,)))
            tests |= {(l[2], args(l)) for l in here(s['body']) if con.prim(l)}
            derives = set().union(*(self.reads(l[2]) for l in here(s['body']) if not con.prim(l)))
            vol = CON[n], frozenset(env[y] for y in s['agents']), frozenset((l[1], env[l[3][0][1]], l[2], tuple(cvgi_run.image(a, env) for a in l[3][1:])) for l in s['head'])
            self.touches[x, g] = changes, tests, derives, vol
        return self.touches[x, g]

    def conflict(self, x, g, h):
        """The acts g and h conflict at x: Section 3, Definition "Conflict"."""
        if (x, g, h) not in self.clashes:
            (c1, t1, d1, v1), (c2, t2, d2, v2) = self.touched(x, g), self.touched(x, h)
            self.clashes[x, g, h] = v1 == v2 or meet(c1, c2 | t2) or meet(c2, t1) or bool({p for p, a in c1} & d2 or {p for p, a in c2} & d1)
        return self.clashes[x, g, h]

    def holds(self, l, env, one=None):
        _, neg, pred, ts = l
        d = self.con.decl.get(pred, {})
        if d.get('kind') == 'derived':
            some = False
            start = {x[1]: close(a, env) for x, a in zip(d['head'][3], ts) if close(a, env) is not None}
            envs = [start]
            for b in sorted(d['body'], key=lambda b: not self.con.prim(b)):
                envs = [e2 for e in envs for e2 in self.holds(b, e)]
            seen = set()
            for e in envs:
                g = tuple(e[x[1]] for x in d['head'][3])
                for e2 in matches(ts, g, env) if g not in seen else ():
                    some = True
                    if not neg:
                        yield e2
                seen.add(g)
            if neg and not some:
                yield env
        elif pred == 'conflicts':
            n1, t1, n2, t2 = (ground(t, env) for t in ts[1:])
            if self.conflict(env[ts[0][1]][1], (n1[1], t1), (n2[1], t2)) != neg:
                yield env
        elif pred in FUNCTIONS or pred in ALGORITHMS:
            a = env[ts[0][1]][1]
            if pred in ALGORITHMS:
                if ALGORITHMS[pred](self.c[a], a, *(ground(t, env) for t in ts[1:])) != neg:
                    yield env
                return
            v = FUNCTIONS[pred](self.c[a], a, *(ground(t, env) for t in ts[1:-1]))
            envs = [] if v is None else list(match(ts[-1], ('c', str(v)), env))
            yield from [] if neg and envs else [env] if neg else envs
        else:
            yield from super().holds(l, env)


# ---- the terms that the program shows

TOKEN = re.compile(r"'(?:[^'\\]|\\.)*'|\"(?:[^\"\\]|\\.)*\"|[^\s,()\[\]]+(?: [^\s,()\[\]]+)*|[,()\[\]]")


def parse(s):
    """A term of GLP, which the REPL prints with no quotes, so that a text may have spaces: a constant is ('c', text), a list a Python list, and a compound term ('f', name, (terms))."""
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
        name = t[1:-1] if t[0] in '\'"' else t
        if k < len(toks) and toks[k] == '(':
            k += 1
            return ('f', name, tuple(items(')')))
        return ('c', name)
    out = one()
    assert k == len(toks), s
    return out


def plain(t):
    """A term of the printed contract with its constants with no quotes, as parse has them; ANY stays."""
    if isinstance(t, (list, tuple)) and t and t[0] == 'c':
        return t if t == ANY else ('c', t[1].strip('\'"'))
    if isinstance(t, (list, tuple)):
        return type(t)(plain(a) for a in t)
    return t


def value(t):
    """A value of an atom: a list has the functor '.', as the printed contract has none."""
    if isinstance(t, list):
        return ('f', '.', tuple(value(a) for a in t))
    return ('f', t[1], tuple(value(a) for a in t[2])) if t[0] == 'f' else t


def attempt(t):
    return ('f', 'r', tuple(t[2]))


CON = {}            # of each implication, the one by which a volition names it
ORDER = {}          # of each act of the program, its name in the contract, and its tuple with the place in the term of the program of each variable, and with each constant


def act(t):
    """The name and the tuple of an act."""
    args = tuple(value(a) for a in t[2]) if t[0] == 'f' else ()
    n, places = ORDER[t[1]]
    return ('c', n), ('f', 't', tuple(args[k] if isinstance(k, int) else k for k in places))


def orders(path, con):
    """The terms of the acts in the program.  The term of an act has the variables of its tuple, the last one first.  Where some variables
    over agents are possibly one, the program has a term NAME_case_K for each case, in the order of the implications.  The heads of
    the clauses of the program have the names of the variables, and are to agree with this."""
    CON.update(con.of_volition)
    names = collections.defaultdict(set)
    for f, args in re.findall(r'^[a-z_0-9]+\((\w+)\(([^()]*)\), ', open(path, encoding='utf-8').read(), re.M):
        names[f].add(tuple(args.split(', ')))
    cases = collections.defaultdict(list)
    for imp in con.imps:
        if imp['rule'] == 'Attempt':
            for l in imp['head']:
                if l[2] == 'prop' and not l[1]:
                    t = tuple(plain(x) for x in l[3][4][2])
                    if t not in cases[l[3][3][1].strip("'")]:
                        cases[l[3][3][1].strip("'")].append(t)
    for n, ts in cases.items():
        for k, t in enumerate(ts, 1):
            f = n if len(ts) == 1 else '%s_case_%d' % (n, k)
            vs = list(dict.fromkeys(x[1] for x in t if x[0] == 'v'))[::-1]
            for got in names[f]:
                assert len(got) == len(vs) and all(x in ('_', y) or not re.match('[A-Z]', x) for x, y in zip(got, vs)), 'the act %s has the variables %s in the program and %s in the contract' % (f, got, vs)
            assert names[f], 'the program has no act ' + f
            ORDER[f] = n, [vs.index(x[1]) if x[0] == 'v' else x for x in t]


def contract(term_path, path):
    """The printed contract of cvgi.glp, in the lines of cvgi.py."""
    lit, out = cvgi_compare.literal, []
    lits = lambda ls: ', '.join(lit(l) for l in ls)
    by = lambda g: ' guarded by ' + ', '.join(g) if g else ''
    _, (_, cons) = cvgi_compare.parse(open(term_path, encoding='utf-8').readline().rstrip('\n'))
    for _, (name, sup, imps) in cons:
        out.append('Source contract %s: text; supercontracts %s.' % (name, ', '.join(sup) or 'none'))
        for _, (n, head, body, guards, _, ones) in imps:
            out.append('Source %s: %s; %s <- %s%s.' % (n, name, lits(head), lits(body), by(guards)))
            if ones:
                out.append('Possibly one %s: %s.' % (n, ', '.join('='.join(x[1]) for x in ones)))
    ended = 0
    for k, line in enumerate(open(path, encoding='utf-8')):
        line = re.sub(r'^(GLP> )+', '', line.rstrip('\n'))
        ended += line == '→ succeeds'
        if not re.match(r'(decl|mapped|not_mapped|imp)\(', line):
            continue
        f, a = cvgi_compare.parse(line)
        if f == 'imp':
            out.append('%s, %d: %s <- %s%s.' % (a[0], k, lits(a[2]), lits(a[3]), by(a[4])))
        elif f == 'mapped':
            out.append('Implication %s: %s; t(%s); voters %s; recipients %s.' % (a[0], a[0], ','.join(x + ':Agent' * (x in a[2]) for x in a[1]), ', '.join(a[3]), ', '.join(a[4]) or 'none'))
        elif f == 'decl':
            kind, b = a[0]
            if kind == 'derived':
                out.append('Declaration: derived predicate %s(%s) with %s(%s) <- %s.' % (b[0], ','.join(b[1]), b[0], ','.join([b[2]] + b[3]), lits(b[4])))
            else:
                out.append('Declaration: %s%s predicate %s(%s)%s.' % (''.join(m + ' ' for m in b[1]), kind, b[0], ','.join(b[2]), ' given ' + ', '.join(b[3]) if len(b) > 3 and b[3] else ''))
    assert ended, '%s: the goal did not succeed' % path
    with tempfile.NamedTemporaryFile('w', encoding='utf-8', suffix='.cvgi') as t:
        t.write('\n'.join(out) + '\n')
        t.flush()
        return Contract(t.name)


def message(t):
    f, a = t[1], t[2]
    if f in ('att', 'commit', 'yes', 'no'):
        return ('f', f, (attempt(a[0]),) + act(a[1]) + (tuple(a[2:]) if f in ('yes', 'no') else ()))
    return ('f', f, (attempt(a[0]),) + tuple(a[1:]))


def volition(t):
    first, agents, heads = t[2]                          # the class of the volition is the first act of its implication
    lits = []
    for h in heads:
        p, sign, args = h[2]
        a = ('f', p[1], tuple(ANY if x == ('c', '_') else value(x) for x in args))
        lits.append(a if sign[1] == 'adds' else ('f', 'not', (a,)))
    return ('f', 'vol', (('c', CON[ORDER[first[1]][0]]), ('f', 'set', tuple(sorted(agents))), ('f', 'set', tuple(sorted(lits)))))


def atoms(state):
    """The atoms of the state of an agent goal, by their predicates; and whether it is of a person."""
    (_, kind, undertook), store, proto, _, _ = [x[2] if isinstance(x, tuple) and x[0] == 'f' else x for x in state[2]]
    c = {}
    for r in store:
        c[r[2][0][1]] = {tuple(value(v) for v in row) for row in r[2][1]}
    vols, met, started, maker, count, props, rec, busy, voted, heard, refused, declined = proto
    c['willing'] = {(volition(v),) for v in vols}
    c['met'], c['started'], c['maker'] = ({(a,) for a in l} for l in (met, started, maker))
    c['count'] = {(count,)} if count != ('c', '0') else set()
    c['prop'] = {p[2][:2] + act(p[2][2]) for p in props}
    c['rec'] = {(message(m),) for m in rec}
    c['busy'] = {(attempt(e),) for e in busy}
    c['voted'] = {(attempt(e),) for e in voted}
    c['heard'] = {(attempt(h[2][0]),) + act(h[2][1]) for h in heard}
    c['refused'] = {act(r[2][0]) + (attempt(r[2][1]), r[2][2]) for r in refused if r[1] == 'refused'}
    c['unchanged'] = {(attempt(r[2][0]),) for r in refused if r[1] == 'unchanged'}
    c['declined'] = {(volition(d[2][0]),) + act(d[2][1]) + (attempt(d[2][2]), d[2][3]) for d in declined}
    c['undertake'] = {(('c', 'vgtpc'),)} if undertook == ('c', 'yes') else set()
    return {p: s for p, s in c.items() if s}, kind == ('c', 'is_person')


# ---- the printed contract

def constants(t, out):
    if isinstance(t, (list, tuple)):
        if len(t) == 2 and t[0] == 'c' and isinstance(t[1], str):
            out.add(t[1])
        else:
            for a in t:
                constants(a, out)
    return out


class Steps:
    def __init__(self, term_path, path, program):
        self.con = con = contract(term_path, path)
        orders(program, con)
        # the predicates whose atoms the algorithm of a computable one is given: the program names them for each that is given some
        con.reads = {p: set(filter(None, qs.split(', '))) for p, qs in re.findall(r'^reads_of\((\w+), \[(.*?)\]\)\.', open(program, encoding='utf-8').read(), re.M)}
        self.index = collections.defaultdict(list)
        for imp in con.imps:
            for part in ('head', 'body', 'order'):
                imp[part] = [plain(l) for l in imp[part]]
            imp['gives'] = 'the giving up' in imp['name']
            imp['needs'] = [(k, plain(l)) for k, l in imp['needs']]
            # a functional predicate gives its last argument a value, so its atoms are before those of the other computable ones
            imp['order'].sort(key=lambda l: 3 if l[1] else 0 if con.prim(l) else 1 if 'functional' in con.decl[l[2]].get('mods', ()) else 2)
            names = constants(imp['head'] + imp['body'], set()) & set(con.acts)
            for n in names or {None}:
                self.index[imp['rule'], n].append(imp)
        for part in con.source.values():
            for k in ('head', 'body'):
                part[k] = [plain(l) for l in part[k]]
        for d in con.decl.values():
            if d['kind'] == 'derived':
                d['body'], d['head'] = [plain(l) for l in d['body']], plain(d['head'])
        self.rules, self.taken, self.faults, self.nothing = collections.Counter(), collections.Counter(), [], collections.Counter()

    def envs(self, imp, w, env):
        """The extensions of env by which the implication is of an act that may be taken, each with its head."""
        out = [env]
        for l in imp['order']:
            out = [e2 for e in out for a in ([e] if l[3][0][1] in e else [dict(e, **{l[3][0][1]: ('c', p)}) for p in w.P]) for e2 in w.holds(l, a)]
            if not out:
                return
        for e in out:
            head = w.ready(imp, e, 'vgtpc')
            if head is not None:
                yield e, head

    def after(self, w, head):
        """The states of the agents of a head after it, with the others as they are."""
        c = {}
        for neg, a, pred, args in amended(head):
            if a not in c:
                c[a] = {p: set(s) for p, s in w.c[a].items()}
            alter(c[a].setdefault(pred, set()), neg, args, self.con.counted(pred))
        return c


def local(c):
    """The atoms that the state of the agent goal has: those of all predicates but send, of which the program has the message on the network."""
    return {p: s for p, s in c.items() if s and p != 'send'}


def differ(a, b):
    out = []
    for p in sorted(set(a) | set(b)):
        out += ['only by the contract: %s%s' % (p, show(('f', '', x))) for x in sorted(a.get(p, set()) - b.get(p, set()), key=str)]
        out += ['only in the program: %s%s' % (p, show(('f', '', x))) for x in sorted(b.get(p, set()) - a.get(p, set()), key=str)]
    return '; '.join(out)


# ---- a run

class Run:
    def __init__(self, steps, path):
        self.s, self.path = steps, path
        self.todo, self.wants, self.greets, self.starts = collections.OrderedDict(), collections.defaultdict(set), set(), {}
        self.reports, self.finds = {}, set()         # the last report of the machine of each agent, and the predicates of all reports
        persons, others, shown = [], [], {}
        for n, line in enumerate(open(path, encoding='utf-8'), 1):
            line = re.sub(r'^(GLP> )+', '', line.rstrip('\n'))
            m = re.match(r'(read|took|now|wills|unwills)\(', line)
            if not m:
                continue
            f, (a, x) = m.group(1), parse(line)[2]
            a = a[1]
            if f in ('read', 'took'):
                assert a not in shown, '%s:%d: no state after the step before' % (path, n)
                shown[a] = [n, f, x, []]
            elif f == 'now':
                step = shown.pop(a)
                c, person = atoms(x)
                if a not in self.todo:
                    self.todo[a] = collections.deque()
                    (persons if person else others).append(a)
                self.todo[a].append(step + [c])
            else:
                shown[a][3].append((f, volition(x)))
        assert not shown, '%s: a step with no state after it: %s' % (path, shown)
        assert self.todo, '%s: no step' % path
        self.w = Local(steps.con, persons, others)

    def fault(self, a, step, why):
        self.s.faults.append('%s:%d: %s %s: %s' % (self.path, step[0], a, show_term(step[2])[:300], why[:1500]))

    def rule(self, a, step):
        """What the step is: its rule and its act, or None if it alters no atom; and 'later' if the message was not sent yet."""
        n, f, x, _, _ = step
        name = x[1]
        if f == 'took':
            if name == 'stays':
                return None, None
            acts = [y[1] for y in (x[2] if x[0] == 'f' else ()) if y[1] in ORDER]
            if name == 'meets':
                q = x[2][0][1]
                if (q, a) not in self.greets:
                    return 'later', None
                if q not in self.wants[a]:
                    self.fault(a, step, 'the person is not willing to meet')
            if name == 'gives_up' and not any(m[1] == 'att' and m[2][0] == attempt(x[2][0]) for (m,) in self.w.c[a].get('rec', ())):
                return 'Drop', ORDER[acts[0]][0]            # its proposal has no attempt
            return RULES[name], ORDER[acts[0]][0] if acts else None
        if name == 'net':
            to, wire = x[2][0][2]
            if to[1] != a:
                self.fault(a, step, 'the message is to another agent')
            if wire[1] == 'hello':
                return ('hello', None) if a in self.wants[wire[2][0][1]] else ('later', None)
            if wire[1] == 'started':
                return ('started', None) if (a, wire[2][0][1]) in self.starts else ('later', None)
            return ('Communicate', None) if self.senders(a, wire) else ('later', None)
        if name == 'report':
            self.reports[a] = x[2][0] + [r for r in self.reports.get(a, ()) if r[1] == 'reach']   # no run of steps.sh loses a session
            self.finds |= {r[2][0][1] for r in x[2][0] if r[1] != 'reach'}
        if name == 'person':
            r = x[2][0]
            if r == ('c', 'undertake'):
                return 'Undertake', None
            if r[1] == 'meet':
                return 'greets', r[2][0][1]
            return ('Willing' if r[1] == 'request' else 'Withdraw'), volition(r[2][0])
        if name == 'approval':
            q, b = x[2]
            if q[1] == 'greeting':
                return ('greets', q[2][0][1]) if b == ('c', 'yes') else (None, None)
            return ('Willing', q[2][1] if q[2][1][0] == 'f' else ('f', q[2][1][1], ())) if b == ('c', 'yes') else (None, None)
        return None, None

    def step(self, a, step):
        """Take the step of the agent a, or return False if it waits for one of another agent."""
        n, f, x, wills, shown = step
        rule, what = self.rule(a, step)
        if rule == 'later':
            return False
        s, w = self.s, self.w
        here = w.c[a]
        if rule == 'greets':
            if here.get('undertake') and what != a:
                self.wants[a].add(what)
        if rule == 'hello':
            self.greets.add((x[2][0][2][1][2][0][1], a))
        if rule == 'started':
            del self.starts[a, x[2][0][2][1][2][0][1]]
        hidden = {('maker', (('c', q),)) for (z, q) in self.starts if z == a}
        if hidden:
            hidden.add(('undertake', (('c', 'vgtpc'),)))
        want = {p: set(t) for p, t in shown.items()}
        for p, t in hidden:
            want.setdefault(p, set()).add(t)
        if rule in (None, 'greets', 'hello', 'started'):
            self.s.nothing[f if rule is None else rule] += 1
            if local(here) != want:
                self.fault(a, step, 'the state has changed: ' + differ(local(here), want))
                self.follow(a, want)
            return True
        # the implications of the rule, and those of the act where the step names one
        vol, act_name, approved = None, what, None
        if rule in ('Willing', 'Withdraw'):
            if isinstance(what, tuple) and what[1] != 'vol':
                act_name = ORDER[what[1]][0]
                approved = ('f', 'att', (attempt(x[2][0][2][0]),) + act(what))
                env = dict(zip(s.con.acts[act_name]['tvars'], act(what)[1][2]))
                head = [l for l in s.con.source[act_name]['head']]
                lits = []
                for l in head:
                    b = ('f', 'undertook' if l[2] == 'undertake' else l[2], tuple(cvgi_run.image(t, env) for t in l[3]))
                    lits.append(('f', 'not', (b,)) if l[1] else b)
                vol = ('f', 'vol', (('c', CON[act_name]), ('f', 'set', tuple(sorted({env[y] for y in s.con.source[act_name]['agents']}))), ('f', 'set', tuple(sorted(set(lits))))))
            else:
                vol, act_name = what, None
        found, some = None, False
        for imp in (s.index[rule, act_name] if act_name else [i for (r, _), l in s.index.items() if r == rule for i in l]):
            if rule in ('Willing', 'Withdraw'):
                l = [l for l in imp['head'] if l[2] == 'willing'][0]
                start = [e for e in match(l[3][1], vol, {l[3][0][1]: ('c', a)})]
            else:
                g = imp['guards'][:1] or sorted({l[3][0][1] for l in imp['head']})[:1] if rule != 'Communicate' else ['Bob']
                start = [{g[0]: ('c', a)}]
            for env in start:
                for e, head in s.envs(imp, w, env):
                    if approved and not any(l[2] == 'rec' and not l[1] and close(l[3][1], e) == approved for l in imp['body']):
                        continue                    # an approval is of Willing by its implication with the attempt
                    c = s.after(w, head)
                    some = True
                    if local(c.get(a, here)) == want and self.sent(a, head, rule, x):
                        found = imp, head, c
                        break
                if found:
                    break
            if found:
                break
        if found:
            imp, head, c = found
            for neg, z, pred, args in head:
                if pred == 'maker':
                    self.starts[z, a] = True
            w.c.update(c)
            s.rules[rule] += 1
            s.taken[imp['name']] += 1
            if rule in ('Willing', 'Withdraw') and [y for y in wills if y[1] != vol]:
                self.fault(a, step, 'it shows another volition')
        elif rule in ('Willing', 'Withdraw', 'Undertake') and local(here) == want and not (rule == 'Willing' and some and (vol,) not in here.get('willing', ())):
            s.nothing['a person\'s answer that is not ready' if not some else 'a person\'s answer that alters nothing'] += 1
        else:
            self.fault(a, step, 'no ready implication of %s gives the state: %s' % (rule, differ(local(here), want)))
            self.follow(a, want)
        return True

    def sent(self, a, head, rule, x):
        """The messages of the step: of Communicate, the message that was read; a message of another rule is tested when it is read, and at the end."""
        if rule != 'Communicate':
            return True
        wire = x[2][0][2][1]
        return any((True, q, 'send', (message(wire[2][0]), ('c', a))) in head for q in self.senders(a, wire))

    def senders(self, a, wire):
        """The agents that have the message to send to a."""
        return [q for q, c in self.w.c.items() if (message(wire[2][0]), ('c', a)) in c.get('send', ())]

    def follow(self, a, want):
        """After a fault, the state of the agent is that of the program."""
        send = self.w.c[a].get('send', set())
        self.w.c[a] = {p: set(t) for p, t in want.items()}
        self.w.c[a]['send'] = send

    def found(self, head):
        """Does the last report of the machine of the proposer show each atom of the act that a machine finds, and, for an act with no guard, does the machine reach each other voter?  An act is proposed only then."""
        a, args = [(l[1], l[3]) for l in head if l[2] == 'prop'][0]
        source = self.s.con.source[args[2][1]]
        env = dict(zip(self.s.con.acts[args[2][1]]['tvars'], args[3][2]))
        if not source['guards']:
            there = {r[2][0][1] if r[2][0][0] == 'c' else r[2][0][2][0][1] for r in self.reports.get(a, ()) if r[1] == 'reach'}
            if 'everyone' not in there and not {env[y][1] for y in self.s.con.acts[args[2][1]]['voters']} - {a} <= there:
                return False
        for l in source['head']:
            if not l[1] and l[2] in self.finds and env[l[3][0][1]] == ('c', a):
                ts = [ground(t, env) for t in l[3][1:]]
                if not any(r[1] != 'reach' and r[2][0][1] == l[2] and (r[2][1] == ts if r[1] == 'fact' else r[2][1] == ts[:-1] and int(ts[-1][1]) <= int(r[2][2][1])) for r in self.reports.get(a, ())):
                    return False
        return True

    def all(self):
        left = True
        while left:
            left = False
            for a, l in self.todo.items():
                while l and self.step(a, l[0]):
                    l.popleft()
                    left = True
        for a, l in self.todo.items():
            if l:
                self.fault(a, l[0], 'the message was not sent, or the other person was not willing; %d steps of the agent are left' % len(l))
        for a in self.w.P:
            for m in self.w.c[a].get('send', ()):
                self.s.faults.append('%s: the message of %s to %s was not read: %s' % (self.path, a, m[1][1], show(m[0])))
        seen, con = {}, self.s.con
        for imp in con.imps:
            if imp['guards'] or imp['rule'] == 'Communicate' or imp['gives'] or not self.w.possible(imp, seen):
                continue
            for e, head in self.s.envs(imp, self.w, {}):
                if imp['rule'] == 'Propose' and not self.found(head):
                    continue
                self.s.faults.append('%s: at the end the implication %s is ready: %s' % (self.path, imp['name'], ', '.join('%s of %s' % (x, y[1]) for x, y in sorted(e.items()) if y[0] == 'c')))
                break
        for z, q in self.starts:
            self.s.faults.append('%s: %s started %s, which did not read it' % (self.path, q, z))


def show_term(t):
    return '[%s]' % ', '.join(show_term(a) for a in t) if isinstance(t, list) else t[1] + ('(%s)' % ', '.join(show_term(a) for a in t[2]) if t[0] == 'f' else '')


def main():
    if len(sys.argv) < 5:
        sys.exit(__doc__)
    s = Steps(*sys.argv[1:4])
    for path in sys.argv[4:]:
        Run(s, path).all()
    print('steps by rule: ' + ', '.join('%s %d' % x for x in sorted(s.rules.items())))
    print('with no change of an atom: ' + ', '.join('%s %d' % x for x in sorted(s.nothing.items())))
    if os.environ.get('TAKEN'):
        for x in sorted(s.taken.items()):
            print('  %s: %d' % x)
    for f in s.faults[:20]:
        print('FAULT ' + f)
    print('%d runs, %d steps, %d of %d implications taken, %d faults' % (len(sys.argv) - 4, sum(s.rules.values()) + sum(s.nothing.values()), len(s.taken), len({i['name'] for i in s.con.imps}), len(s.faults)))
    sys.exit(1 if s.faults else 0)


if __name__ == '__main__':
    main()
