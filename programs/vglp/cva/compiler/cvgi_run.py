#!/usr/bin/env python3
"""cvgi_run.py FILE SCENARIO [--runs K] [--seed S] [--steps M] [--off] [--stop] [--late NAME] [--show] [--planted] [--term TERM] --- runs of the printed contract, against the contracts.

The paper: EShapiro2/IVMAT at 68a9a10, Sections 3, 4 and 8.  FILE is a contract that cvgi.py printed, or with --term what
cvgi.glp printed of the set of contracts on the first line of the file TERM.  The program takes random runs
of it by the rules Will, Unwill and Act of the Calculus (Definitions "Act", "Ready act", "Transition" and "Run": proper ground instances,
R1 to R4), over the agents of SCENARIO.  After each transition it computes the function sigma of Section 4 and tests:

  - Proposition "Safety": each change of the value of sigma is a transition of the contracts that were mapped, by Will,
    by Unwill, or by Act of an act that is ready and willed for each of its guards, with the label of Definition
    "Implementation, Correct, Complete";
  - Lemma "Invariants", items 1, 4 and 6: each attempt that an agent agreed to is in its record, the acts of two of them do not
    conflict there, and each is ready there, unless its transaction is due; one atom of count, and one proposal of an act;
  - Lemma "Termination": the wills then stay as they are, each transition that may be taken is taken, and at the end no agent
    that did not stop has a proposal of a free act or an attempt of one, and with no stopped agent none has a message to send;
  - Proposition "Rest": the run then ends;
  - Proposition "Liveness in a Run with Stopped Agents": at the end no free act of the scenario may be taken in the value of sigma.

As in Section 8, "Own acts", Propose of an act waits until the proposals and attempts are gone that conflict with it and that were there
when it became ready, though later ones that conflict with it are there, and these proposals are counted; and an act with no guard and two voters or more is proposed and attempted only while each other voter is
reached, and is given up only while one is not.  By --off the phones go off and come back, and an agent may have an old report of who is
reached.  By --stop one agent stops for good.  By --late NAME the last guard of each act of that name wills it only by chance of one in
40, and the acts that are taken while such an act waits are counted.  --planted is a planted fault: the phrase conflicts of the printed
contract holds of an act and itself only, so the runs must have failures.

A scenario names the persons, the other agents, the pairs of persons who are together, and the acts that the persons
will and withdraw at random.  An act is named as the contract names it, with '@' and its contract if two contracts of FILE
have an act of that name.  A TERM has no names of acts, so the scenario of a test contract p names its implications p_1, p_2 and on in turn.  The scenarios are in SCENARIOS, below.  The program prints the count of each rule's
acts over the runs, and each failure with its run and its seed.
"""
import itertools, os, random, re, sys
from cvgi_check import read, split, term, literal, Types, show

SCENARIOS = {
    # Digital Friendship: two persons undertake, come to know each other, befriend and unfriend
    'friends': dict(persons=['alice', 'bob'], others=[], meets=[('alice', 'bob')], acts=[
        ('undertake_digital_identity', ('alice',)), ('undertake_digital_identity', ('bob',)),
        ('undertake_digital_acquaintance', ('alice',)), ('undertake_digital_acquaintance', ('bob',)),
        ('undertake_digital_friendship', ('alice',)), ('undertake_digital_friendship', ('bob',)),
        ('acquaint', ('alice', 'bob')), ('befriend', ('alice', 'bob')), ('befriend', ('bob', 'alice')),
        ('unfriend', ('alice', 'bob')), ('unfriend', ('bob', 'alice'))]),
    # Digital Friendship: three persons, with Introduce, in which Carol may be a recipient
    'three': dict(persons=['alice', 'bob', 'carol'], others=[], meets=[('alice', 'bob'), ('alice', 'carol')], acts=[
        ('undertake_digital_identity', ('alice',)), ('undertake_digital_identity', ('bob',)), ('undertake_digital_identity', ('carol',)),
        ('undertake_digital_acquaintance', ('alice',)), ('undertake_digital_acquaintance', ('bob',)), ('undertake_digital_acquaintance', ('carol',)),
        ('undertake_digital_friendship', ('alice',)), ('undertake_digital_friendship', ('bob',)), ('undertake_digital_friendship', ('carol',)),
        ('acquaint', ('alice', 'bob')), ('acquaint', ('alice', 'carol')), ('acquaint', ('carol', 'alice')),
        ('introduce', ('bob', 'carol', 'alice')), ('introduce', ('carol', 'bob', 'alice')),
        ('befriend', ('alice', 'bob')), ('befriend', ('bob', 'carol')), ('befriend', ('carol', 'alice')), ('befriend', ('carol', 'bob')),
        ('unfriend', ('alice', 'bob')), ('unfriend', ('carol', 'bob'))]),
    # Digital Ward: a person creates a ward and retires it
    'ward': dict(persons=['alice', 'bob'], others=['wendy'], meets=[('alice', 'bob')], acts=[
        ('undertake_digital_identity', ('alice',)), ('undertake_digital_identity', ('bob',)),
        ('undertake_digital_ward', ('alice',)), ('undertake_digital_ward', ('bob',)),
        ('acquaint', ('alice', 'bob')), ('create', ('wendy', 'alice')), ('create', ('wendy', 'bob')), ('retire', ('wendy', 'alice'))]),
    # Digital Guardians, with Ward acquaint: a ward, her guardian and a person whom the guardian knows
    'guardians': dict(persons=['alice', 'bob'], others=['wendy'], meets=[('alice', 'bob')], acts=[
        ('undertake_digital_identity', ('alice',)), ('undertake_digital_identity', ('bob',)),
        ('undertake_digital_acquaintance', ('alice',)), ('undertake_digital_acquaintance', ('bob',)),
        ('undertake_digital_guardians', ('alice',)), ('undertake_digital_guardians', ('bob',)),
        ('acquaint@digital_guardians', ('alice', 'bob')),
        ('create', ('wendy', 'alice')), ('ward_acquaint', ('wendy', 'bob', 'alice'))]),
    # Digital Ward with Digital Friendship: a person has their ward undertake two contracts, each the value of a variable
    'undertake': dict(persons=['alice'], others=['wendy'], meets=[], acts=[
        ('undertake_digital_identity', ('alice',)), ('undertake_digital_ward', ('alice',)), ('create', ('wendy', 'alice')),
        ('undertake', ('wendy', 'alice', 'digital_acquaintance')), ('undertake', ('wendy', 'alice', 'digital_friendship')),
        ('undertake', ('wendy', 'alice', 'digital_ward'))]),
    # the test contract no_guard: End, an act with no guard, has the head of Clear, which Alice guards, and another volition
    'no_guard': dict(names='meet clear end', persons=['alice', 'bob'], others=[], meets=[('alice', 'bob')], acts=[
        ('undertake_p', ('alice',)), ('undertake_p', ('bob',)), ('meet', ('alice', 'bob')), ('meet', ('bob', 'alice')),
        ('clear', ('alice', 'bob')), ('clear', ('bob', 'alice'))]),
    # the test contract tell: Tell, an act with no guard, by which Bob tells Alice of a friend, with Alice as its recipient or as a voter
    'tell': dict(names='meet befriend unfriend tell', persons=['alice', 'bob', 'carol'], others=[], meets=[('alice', 'bob'), ('bob', 'carol'), ('alice', 'carol')], acts=[
        ('undertake_p', (x,)) for x in ('alice', 'bob', 'carol')] + [(n, t) for n in ('meet', 'befriend', 'unfriend') for t in (('alice', 'bob'), ('bob', 'carol'), ('alice', 'carol'))]
        + [('tell', t) for t in itertools.permutations(('alice', 'bob', 'carol'))]),
    # the test contract way: Alice, a child, goes home, and Bob, her guardian, sees where she is
    'way': dict(names='care appear go set_out take_place show_way stop_way tell_end', persons=['alice', 'bob'], others=[], meets=[('alice', 'bob')], acts=[
        ('undertake_p', ('alice',)), ('undertake_p', ('bob',)), ('care', ('alice', 'bob')), ('appear', ('alice', 'p1')), ('set_out', ('alice', 'bob', 'p3')), ('stop_way', ('alice', 'bob', 'p3'))]
        + [('go', ('alice', y, x)) for x, y in itertools.permutations(('p1', 'p2', 'p3'), 2)]
        + [(n, ('alice', 'bob', x)) for n in ('take_place', 'show_way') for x in ('p1', 'p2', 'p3')] + [('tell_end', ('alice', 'bob', 'p3'))]),
    # the test contract minutes: a clock whose minutes Alice requests, beside a loan that reads the minute and has two guards, and Tell roll, which has its value by a phrase computed from two predicates
    'minutes': dict(names='meet first_minute next_minute lend move first_roll next_roll list tell_roll', persons=['alice', 'bob'], others=[], meets=[('alice', 'bob')], acts=[
        ('undertake_p', ('alice',)), ('undertake_p', ('bob',)), ('meet', ('alice', 'bob')), ('first_minute', ('alice', 'm1')), ('first_roll', ('alice', 'x'))]
        + [('next_minute', ('alice', b, a)) for a, b in (('m1', 'm2'), ('m2', 'm3'), ('m3', 'm4'), ('m4', 'm1'))]
        + [('next_roll', ('alice', a, b)) for a, b in (('x', 'y'), ('y', 'x'))]
        + [('lend', ('alice', 'bob', m)) for m in ('m1', 'm2', 'm3', 'm4')] + [('move', ('alice', m)) for m in ('m1', 'm2', 'm3', 'm4')]
        + [('list', ('alice', k, r)) for k in ('k1', 'k2') for r in 'xy'] + [('tell_roll', ('alice', 'bob', 'r%s_%d' % (r, k))) for r in 'xy' for k in range(3)]),
    # the test contract trio: Alice and Bob rest, and Carol asks for each order of the two.  Each of the two acts Join, with no guard, removes what the other requires, and is open to nobody, so one agent refuses it
    'trio': dict(names='meet rest open ask join', persons=['alice', 'bob', 'carol'], others=[], meets=[('alice', 'bob'), ('bob', 'carol'), ('alice', 'carol')], acts=[
        ('undertake_p', (x,)) for x in ('alice', 'bob', 'carol')] + [('meet', ('alice', 'carol')), ('meet', ('bob', 'carol')), ('rest', ('alice', 'yes')), ('rest', ('bob', 'yes')),
        ('ask', ('carol', 'alice', 'bob')), ('ask', ('carol', 'bob', 'alice'))]),
    # the test contract hosts: Alice introduces herself to Bob, whom she knows no fact of, and Carol is their host
    'hosts': dict(names='meet host', persons=['alice', 'bob', 'carol'], others=[], meets=[('alice', 'bob'), ('bob', 'carol'), ('alice', 'carol')], acts=[
        ('undertake_p', ('alice',)), ('undertake_p', ('bob',)), ('undertake_p', ('carol',)),
        ('meet', ('alice', 'bob')), ('meet', ('carol', 'bob')), ('meet', ('alice', 'carol')),
        ('host', ('alice', 'bob', 'carol')), ('host', ('bob', 'alice', 'carol')), ('host', ('carol', 'bob', 'alice'))]),
    # the test contract coins: a counted predicate, a removal with the anonymous variable, an issuer who may be the payer
    # or the payee, a phrase computed from the coins that an agent holds, and Give, an act with no guard
    'coins': dict(names='meet issue pay discard ask give', persons=['alice', 'bob', 'carol'], others=[], meets=[('alice', 'bob'), ('bob', 'carol'), ('alice', 'carol')], acts=[
        ('undertake_p', ('alice',)), ('undertake_p', ('bob',)), ('undertake_p', ('carol',)),
        ('meet', ('alice', 'bob')), ('meet', ('bob', 'carol')), ('meet', ('alice', 'carol')),
        ('issue', ('alice', '3')), ('issue', ('bob', '2')),
        ('pay', ('alice', 'bob', 'alice', '2')), ('pay', ('bob', 'carol', 'alice', '1')), ('pay', ('bob', 'alice', 'alice', '1')), ('pay', ('bob', 'carol', 'bob', '2')),
        ('discard', ('bob', 'alice')), ('discard', ('carol', 'alice')), ('ask', ('bob', 'alice')), ('ask', ('alice', 'bob'))]),
}

# the algorithms of the computable phrases of the test contracts, on the local state c of the agent a; that of a functional one gives its last argument, or None
ALGORITHMS = {
    'rich': lambda c, a: sum(number(g[-1]) for g in c.get('coin', ())) >= 4,
    'roll_is': lambda c, a: ('c', 'r%s_%d' % (min(c['roll'])[0][1], len(c.get('listed', ())))) if c.get('roll') else None,
}

ANY = ('c', "'_'")          # the constant that is in place of an anonymous variable in the head of an act


def image(t, env):
    """The ground term of t, with the constant ANY in place of each anonymous variable."""
    return ANY if t[0] == '_' else ('f', t[1], tuple(image(a, env) for a in t[2])) if t[0] == 'f' and t[1] != 'set' else ground(t, env)


def covers(t, g):
    """The ground term g is t with a term in place of each ANY."""
    return t in (ANY, g) or t[0] == g[0] == 'f' and t[1] == g[1] and len(t[2]) == len(g[2]) and all(map(covers, t[2], g[2]))


def alter(s, neg, args, counted):
    """The set s of the arguments of the atoms of a predicate, after a literal of a head: the Calculus, Definition "Configuration"."""
    if neg:
        gone = {g for g in s if all(map(covers, args[:-1] if counted else args, g))}
        if counted and args[-1] != ANY:
            for g in list(gone):
                m = number(g[-1]) - number(args[-1])
                assert m >= 0, 'a removal of more than there is'
                s.discard(g)
                if m:
                    s.add(g[:-1] + (('c', str(m)),))
        else:
            s -= gone
    elif counted:
        old = [g for g in s if g[:-1] == args[:-1]]
        s -= set(old)
        s.add(args[:-1] + (('c', str(number(args[-1]) + sum(number(g[-1]) for g in old))),))
    else:
        s.add(args)


def amended(head):
    """The literals of a ground head in the order in which an act takes them: it removes, and then it adds."""
    return sorted(head, key=lambda l: not l[0])


# ---- ground terms: ('c', text) and ('f', name, (terms)); a set has its members in order

def ground(t, env):
    if t[0] == 'v':
        return env[t[1]]
    if t[0] == 'f':
        args = tuple(ground(a, env) for a in t[2])
        return ('f', t[1], tuple(sorted(args)) if t[1] == 'set' else args)
    if t[0] == '_':
        raise KeyError('_')
    return t


def match(p, g, env):
    """The extensions of env by which the term p is the ground term g."""
    if p[0] == '_':
        yield env
    elif p[0] == 'v':
        if p[1] in env:
            if env[p[1]] == g:
                yield env
        else:
            e = dict(env)
            e[p[1]] = g
            yield e
    elif p[0] == 'c':
        if p == g:
            yield env
    elif g[0] == 'f' and g[1] == p[1] and len(g[2]) == len(p[2]):
        if p[1] == 'set':
            if any(e == g for e in [close(p, env)]):
                yield env                       # the pattern has no variable that is not in env
            else:
                yield from members(p[2], g[2], env)
        else:
            yield from matches(p[2], g[2], env)


def close(p, env):
    """The ground term of p by env, or None if p has a variable that is not in env."""
    try:
        return ground(p, env)
    except KeyError:
        return None


def members(ps, gs, env):
    """The extensions of env by which the terms ps are the members gs of a set, in some order."""
    if not ps:
        yield env
    for n, g in enumerate(gs):
        if ps:
            for e in match(ps[0], g, env):
                yield from members(ps[1:], gs[:n] + gs[n + 1:], e)


def matches(ps, gs, env):
    if not ps:
        yield env
    else:
        for e in match(ps[0], gs[0], env):
            yield from matches(ps[1:], gs[1:], e)


def number(g):
    return int(g[1])


def nameof(e):
    """The name (p, k, a) of an attempt, and its proposer first."""
    return e[2][0][1], number(e[2][1]), number(e[2][2])


class Contract:
    def __init__(self, path):
        self.decl, self.acts, self.imps = read(path)
        self.types = Types(self.decl, self.acts)
        self.source, self.supers, self.contract_of, self.firsts = {}, {}, {}, {}
        for line in open(path, encoding='utf-8'):
            line = line.rstrip('\n')
            if line.startswith('Source contract '):
                name, rest = line[len('Source contract '):-1].split(': ', 1)
                sup = rest.split('; supercontracts ')[1]
                self.supers[name] = [] if sup == 'none' else sup.split(', ')
            elif line.startswith('Source '):
                name, rest = line[len('Source '):-1].split(': ', 1)
                con, rest = rest.split('; ', 1)
                head, body = rest.split(' <- ', 1)
                guards = []
                if ' guarded by ' in body:
                    body, g = body.rsplit(' guarded by ', 1)
                    guards = [x.strip() for x in g.split(',')]
                self.source[name] = dict(head=[literal(x) for x in split(head)], body=[literal(x) for x in split(body)], guards=guards)
                self.contract_of[name] = con
        for imp in self.imps:
            every = imp['head'] + imp['body']
            imp['needs'] = [(show(l), l) for l in imp['body'] if not l[1] and self.prim(l)]
            imp['agents'] = sorted({l[3][0][1] for l in every})
            imp['case'] = case(imp)
            imp['over'] = sorted(self.types.agents(imp))
            inbody = {v for l in imp['body'] for v in self.names(l)}
            imp['created'] = [x for x in imp['agents'] if imp['guards'] and x not in imp['guards'] and x not in inbody]
            # the atoms that give values first: the primitive ones, then the functional ones
            imp['order'] = sorted(imp['body'], key=lambda l: 0 if not l[1] and self.prim(l) else 1 if not l[1] and 'functional' in self.decl[l[2]]['mods'] else 2 if not l[1] else 3)
        for s in self.source.values():
            every = s['head'] + s['body']
            s['agents'] = sorted({l[3][0][1] for l in every} | set(s['guards']))
            inbody = {v for l in s['body'] for v in self.names(l)}
            s['created'] = [x for x in s['agents'] if s['guards'] and x not in s['guards'] and x not in inbody]
        # a volition names its implication by the first of the set with its head, its body and its guards, each a set; the undertakings of an agent that it creates are of its contract
        self.of_volition, texts = {}, {}
        for c in self.supers:
            # its implications in turn, by the numbers in their names, where they have numbers; that of the undertaking, 0, is the last
            for name in sorted((n for n in self.source if self.contract_of[n] == c), key=lambda n: int((re.search(r'_(\d+)$', n) or [0, 0])[1]) or len(self.source) + 1):
                s = self.source[name]
                text = repr(tuple(sorted({repr(l) for l in ls}) for ls in ([l for l in s['head'] if not (l[2] == 'undertake' and l[3][0][1] in s['created'])], s['body'], s['guards'])))
                self.of_volition[name] = texts.setdefault(text, name)

    def named(self, act, names):
        """The name N of the implication that a scenario names by its act, or by its act and its contract."""
        name, _, contract = act.partition('@')
        if name in names:
            return 'p_%d' % (names.index(name) + 1)
        out = []
        for N, a in self.acts.items():
            c = self.contract_of[N]
            text = re.sub(r'[^a-z0-9]+', '_', a['name'].lower())[:-len('_of_' + c)]
            if N == c + '_0':
                same = name == 'undertake_' + c
            else:
                same = re.fullmatch(r'.*_\d+_' + re.escape(name), text)
            if same and contract in ('', c):
                out.append(N)
        assert len(out) == 1, 'the act %s of the scenario is %s' % (act, ', '.join(out) or 'no act of the contract')
        return out[0]

    def first(self, act):
        """g is the first of the terms of its act with the same guards: of the terms of its implication with which
        the literals of the implication are the same ground literals, and its guards the same agents."""
        name, t = act[1], act[2]
        if act not in self.firsts:
            s, tvars = self.source[name], self.acts[name]['tvars']
            env, parts = dict(zip(tvars, t)), (s['head'], s['body'], [('+', False, 'guard', (('v', x),)) for x in s['guards']])
            gs = [{(l[1], l[2], tuple(image(a, env) for a in l[3])) for l in part} for part in parts]
            envs = [{}]
            for part, g in zip(parts, gs):
                for l in part:
                    envs = [e2 for e in envs for g1 in g if g1[:2] == (l[1], l[2]) and len(g1[2]) == len(l[3])
                            for e2 in matches([('c', "'_'") if a == ('_',) else a for a in l[3]], g1[2], e)]
            same = [e for e in envs if [{(l[1], l[2], tuple(image(a, e) for a in l[3])) for l in part} for part in parts] == gs]
            self.firsts[act] = t == min(tuple(e.get(x, env[x]) for x in tvars) for e in same)
        return self.firsts[act]

    def names(self, t, out=None):
        from cvgi_check import variables
        return variables(t)

    def prim(self, l):
        return l[2] == 'undertake' or self.decl[l[2]]['kind'] == 'primitive'

    def counted(self, pred):
        return pred in self.decl and 'counted' in self.decl[pred]['mods']

    def reflexive(self, pred):
        return pred in self.decl and 'reflexive' in self.decl[pred]['mods']


def one_atom(s, t):
    """The terms s and t, each with ANY in place of each anonymous variable, have a ground instance in common."""
    return ANY in (s, t) or s == t or s[0] == t[0] == 'f' and s[1] == t[1] and len(s[2]) == len(t[2]) and all(map(one_atom, s[2], t[2]))


class World:
    """A state (c, W) over the agents of a scenario."""

    def __init__(self, con, persons, others):
        self.con, self.persons, self.P = con, set(persons), list(persons) + list(others)
        self.c = {p: {} for p in self.P}
        self.W = set()
        self.seen, self.stopped, self.sig, self.planted = {}, set(), None, False

    def lined(self, x):
        """The attempts in line at x, each with its act."""
        return [(e, g) for e, g, n in self.c[x].get('line', ())]

    def asked(self, x):
        """The requests of x, each its number, the number of its attempts and its act."""
        return [t[:3] for t in self.c[x].get('asked', ())]

    def agreed(self, x):
        """The attempts that x agreed to, each with its act."""
        return [(e, g) for e, g, b in self.c[x].get('busy', ())]

    def due(self, x):
        """The transactions due at x: in its record, or on their way to it."""
        return [m for (m,) in self.c[x].get('rec', ()) if m[1] == 'commit'] + [m for y in self.P for (m, z) in self.c[y].get('send', ()) if m[1] == 'commit' and z[1] == x]

    def parts(self, x, g):
        """What the act g writes at x, what it reads there, the predicates on which its computable and derived conditions depend there, and its volition: Definition "Adds, Removes, Writes, Reads"."""
        if (x, g) not in self.seen:
            con = self.con
            head, agents, vol, env, s = self.sig.act(g)
            cut = lambda p, a: a[:-1] if con.counted(p) else a
            changes = {(p, cut(p, a)) for neg, y, p, a in head if y == x}
            tests = {('undertake', (('c', con.contract_of[g[1]]),))}
            tests |= {('undertake', (('c', u),)) for neg, y, p, a in head if y == x and p == 'undertake' for u in con.supers.get(a[0][1], [])}
            if x in [env[z][1] for z in s['created']]:
                tests.add(('undertake', (ANY,)))
            derives = set()
            for l in s['body']:
                if env[l[3][0][1]][1] == x:
                    if con.prim(l):
                        tests.add((l[2], cut(l[2], tuple(image(a, env) for a in l[3][1:]))))
                    else:
                        derives |= self.reads(l[2])
            self.seen[x, g] = changes, tests, derives, vol
        return self.seen[x, g]

    def reads(self, p):
        """The primitive predicates that the computable or derived predicate p rests on."""
        d = self.con.decl[p]
        if d['kind'] == 'derived':
            return {q for b in d['body'] for q in ([b[2]] if self.con.prim(b) else self.reads(b[2]))}
        return set(d['given'])

    def conflict(self, x, g, h):
        """The acts g and h conflict at x: Definition "Conflict"."""
        c1, t1, d1, v1 = self.parts(x, g)
        c2, t2, d2, v2 = self.parts(x, h)
        meet = lambda A, B: any(p == q and len(a) == len(b) and all(map(one_atom, a, b)) for p, a in A for q, b in B)
        return v1 == v2 or meet(c1, c2 | t2) or meet(c2, t1) or bool({p for p, a in c1} & d2 or {p for p, a in c2} & d1)


    def model(self, a, pred):
        out = self.c[a].get(pred, ())
        if pred == 'person' and a in self.persons:
            return {()}
        if self.con.reflexive(pred):
            return set(out) | {(('c', a),)}
        return out

    def empty(self, a):
        return not any(self.c[a].values())

    def true(self, a, pred, ts, env):
        """The extensions of env by which the primitive atom of pred with the terms ts is true at a."""
        for g in self.model(a, pred):
            if self.con.counted(pred) and ts[-1] != ('_',):
                n = close(ts[-1], env)
                for m in [n] if n and number(n) <= number(g[-1]) else [] if n else [('c', str(k + 1)) for k in range(number(g[-1]))]:
                    yield from matches(ts, tuple(g[:-1]) + (m,), env)
            else:
                yield from matches(ts, g, env)

    def has(self, a, pred, args):
        return args in self.c[a].get(pred, ())

    def holds(self, l, env, one=None):
        """The extensions of env by which the body literal l holds."""
        _, neg, pred, ts = l
        d = self.con.decl.get(pred)
        if d and d['kind'] == 'derived':
            # true if some values of the other variables of the clause make its head an instance of the atom and its body true
            envs = [{x[1]: ground(a, env) for x, a in zip(d['head'][3], ts) if a != ('_',)}]
            for b in sorted(d['body'], key=lambda b: not self.con.prim(b)):
                envs = [e2 for e in envs for e2 in self.holds(b, e)]
            if bool(envs) != neg:
                yield env
            return
        if not self.con.prim(l):
            if pred == 'less':
                if (number(ground(ts[1], env)) < number(ground(ts[2], env))) != neg:
                    yield env
            elif pred == 'in_order':
                keys = [a[1] for a in ground(ts[1], env)[2]]
                if (keys == sorted(keys)) != neg:
                    yield env
            elif pred == 'next':
                n = str(number(ground(ts[1], env)) + 1)
                if ts[2][0] == 'v' and ts[2][1] not in env and not neg:
                    yield dict(env, **{ts[2][1]: ('c', n)})
                elif (ground(ts[2], env) == ('c', n)) != neg:
                    yield env
            elif pred == 'first':
                if self.con.first(ground(ts[1], env)) != neg:
                    yield env
            elif pred in ALGORITHMS:
                a = env[ts[0][1]][1]
                if 'functional' in d['mods']:
                    v = ALGORITHMS[pred](self.c[a], a, *(ground(t, env) for t in ts[1:-1]))
                    fit = list(match(ts[-1], v, env)) if v else []
                    yield from ([] if fit else [env]) if neg else fit
                elif ALGORITHMS[pred](self.c[a], a, *(ground(t, env) for t in ts[1:])) != neg:
                    yield env
            elif pred == 'conflicts':
                g, h = ground(ts[1], env), ground(ts[2], env)
                if (g == h if self.planted else self.conflict(env[ts[0][1]][1], g, h)) != neg:
                    yield env
            else:
                raise NotImplementedError('the computable predicate ' + pred)
            return
        a = env[ts[0][1]][1]
        found = False
        for e in self.true(a, pred, ts[1:], env):
            found = True
            if not neg:
                yield e
        if neg and not found:
            yield env

    def ready(self, imp, env, text):
        """R1 to R4 of an instance of a printed implication whose body holds: the ground head, or None."""
        vals = [env[x] for x in imp['over'] if x in env]
        if len(set(vals)) != len(vals):
            return None                                  # not proper
        head = []
        for l in imp['head']:
            a, args = env[l[3][0][1]][1], tuple(image(t, env) for t in l[3][1:])
            head.append((l[1], a, l[2], args))
        for x in imp['agents']:
            a = env[x][1]
            if not self.has(a, 'undertake', (('c', text),)) and (False, a, 'undertake', (('c', text),)) not in head:
                return None                              # R2
            if x in imp['created'] and (a in self.persons or not self.empty(a)):
                return None                              # R3
        return head

    def possible(self, imp, seen):
        """Each primitive atom of the body is true at some agent, each apart from the others: a quick test, whose answers
        for one state are kept in seen.  If it fails, no act of the implication may be taken."""
        if imp['guards'] and not self.W:
            return False
        for k, l in imp['needs']:
            if k not in seen:
                seen[k] = any(True for a in self.P for e in matches(l[3][:1], (('c', a),), {}) for _ in self.true(a, l[2], l[3][1:], e))
            if not seen[k]:
                return False
        return True

    def instances(self, imp, text):
        """The acts of a printed implication that may be taken: (the ground head, the participants, the volition, env)."""
        guards = imp['guards']
        for agents in itertools.permutations(self.P, len(imp['agents'])):
            if self.stopped & set(agents):
                continue
            env0 = {x: ('c', a) for x, a in zip(imp['agents'], agents)}
            if any(not l[1] and self.con.prim(l) and not self.model(env0[l[3][0][1]][1], l[2]) for l in imp['body']):
                continue
            starts = [env0]
            if guards:
                # the variables of the head are given by the will of the first guard
                starts = []
                for (q, vol) in self.W:
                    if q == env0[guards[0]][1] and vol[0] == imp['name'] and vol[1] == frozenset(agents) and len(vol[2]) == len(imp['head']):
                        for perm in itertools.permutations(sorted(vol[2])):
                            envs = [env0]
                            for l, (neg, a, pred, args) in zip(imp['head'], perm):
                                envs = [e2 for e in envs if l[1] == neg and l[2] == pred and e[l[3][0][1]][1] == a for e2 in matches(l[3][1:], args, e)]
                            starts += [(e, vol) for e in envs]
            for start in starts:
                env, vol = start if guards else (start, None)
                envs = [env]
                for l in imp['order']:
                    envs = [e2 for e in envs for e2 in self.holds(l, e)]
                    if not envs:
                        break
                for e in envs:
                    head = self.ready(imp, e, text)
                    if head is None:
                        continue
                    v = (imp['name'], frozenset(agents), frozenset(head))
                    if guards and (v != vol or any((e[g][1], v) not in self.W for g in guards)):
                        continue
                    yield head, agents, v, e

    def take(self, head, vol, guarded):
        for neg, a, pred, args in amended(head):
            alter(self.c[a].setdefault(pred, set()), neg, args, self.con.counted(pred))
        self.W = {(p, j) for (p, j) in self.W if j != vol}


# ---- sigma, and the contracts

def case(imp):
    """The case of its rule that an implication is of, by its literals: 'commit', of Decide; 'the transaction', 'the abort' and 'the cancellation', of Close;
    'giving up', of Cancel; 'to the next voter', of Attempt; or ''."""
    body = {(l[1], l[2]) for l in imp['body']}
    read = {l[3][1][1] for l in imp['body'] if l[2] == 'rec' and not l[1] and l[3][1][0] == 'f'}
    if imp['rule'] == 'Decide':
        return 'commit' if (False, 'busy') in body else 'the abort'
    if imp['rule'] == 'Close':
        return next(c for m, c in (('commit', 'the transaction'), ('abort', 'the abort'), ('retry', 'asked again'), ('cancel', 'the cancellation')) if m in read)
    if imp['rule'] == 'Cancel' and {p for n, p in body} <= {'asked', 'sent', 'in_order'}:
        return 'giving up'
    return 'to the next voter' if imp['rule'] == 'Attempt' and 'yes' in read else ''


def volition(i):
    """The volition of a term vol(C, set(agents), set(literals)) of a local state."""
    lits = set()
    for l in i[2][2][2]:
        neg = l[1] == 'not'
        m = l[2][0] if neg else l
        lits.add((neg, m[2][0][1], 'undertake' if m[1] == 'undertook' else m[1], m[2][1:]))
    return i[2][0][1], frozenset(a[1] for a in i[2][1][2]), frozenset(lits)


class Sigma:
    def __init__(self, con, world):
        self.con, self.w = con, world
        self.preds = {l[2] for s in con.source.values() for l in s['head'] + s['body'] if con.prim(l)} - {'person', 'undertake'}

    def act(self, g):
        """The ground head of the act g, its participants and its volition."""
        name = g[1]
        s = self.con.source[name]
        env = dict(zip(self.con.acts[name]['tvars'], g[2]))
        head = frozenset((l[1], env[l[3][0][1]][1], l[2], tuple(image(a, env) for a in l[3][1:])) for l in s['head'])
        head = frozenset(l for l in head if l[0] or not (self.con.reflexive(l[2]) and l[3] == (('c', l[1]),)))        # the head of an act
        parts = frozenset(env[x][1] for x in s['agents'])
        return head, parts, (self.con.of_volition[name], parts, head), env, s

    def value(self):
        w = self.w
        c = {x: {pred if pred != 'undertook' else 'undertake': set(s) for pred, s in w.c[x].items() if pred in self.preds or pred == 'undertook'} for x in w.P}
        W = set()
        for x in w.P:
            fulfilled = set()
            for m in w.due(x):
                head, parts, vol, env, s = self.act(m[2][1])
                fulfilled.add(vol)
                for neg, a, pred, args in amended(head):
                    if a == x:
                        alter(c[x].setdefault(pred, set()), neg, args, self.con.counted(pred))
            vols = {volition(i) for (i,) in w.c[x].get('willing', ())} | {volition(b) for e, g, b in w.c[x].get('busy', ()) if b[0] == 'f'}
            W |= {(x, v) for v in vols - fulfilled}
        return {x: frozenset((pred, args) for pred, s in c[x].items() for args in s) for x in w.P}, frozenset(W)

    def ready(self, c, g):
        """Is the act g ready in the configuration c of the contracts?  A reason if it is not."""
        w, con, name = self.w, self.con, g[1]
        head, parts, vol, env, s = self.act(g)
        # an act by the Calculus: two variables with one agent are possibly one, and the implication with one variable in
        # their place is well-formed and creates the agents that the implication creates
        over = [x for x, ag in zip(con.acts[name]['tvars'], con.acts[name]['agent']) if ag]
        for x, y in itertools.combinations(over, 2):
            if env[x] == env[y] and (frozenset((x, y)) not in con.acts[name].get('one', ()) or x in s['created'] or y in s['created']):
                return 'not proper: %s and %s' % (x, y)
        if any(neg and con.reflexive(pred) and args == (('c', a),) for neg, a, pred, args in head):
            return 'not proper: a removal of an atom of a reflexive predicate'
        old = w.c
        w.c = {x: {} for x in w.P}
        for x in w.P:
            for pred, args in c[x]:
                w.c[x].setdefault(pred, set()).add(args)
        try:
            for l in s['body']:
                if not any(True for _ in w.holds(l, env)):
                    return 'R1: %s does not hold' % show(l)
            T = ('c', con.contract_of[name])
            for x in s['agents']:
                a = env[x][1]
                if ('undertake', (T,)) not in c[a] and (False, a, 'undertake', (T,)) not in head:
                    return 'R2: %s has not undertaken %s' % (a, T[1])
                if x in s['created'] and (a in w.persons or c[a]):
                    return 'R3: %s' % a
            for neg, a, pred, args in head:
                if pred == 'undertake':
                    for sup in con.supers.get(args[0][1], []):
                        if ('undertake', (('c', sup),)) not in c[a] and (False, a, 'undertake', (('c', sup),)) not in head:
                            return 'R4: %s has not undertaken %s' % (a, sup)
                    x = [y for y in s['agents'] if env[y][1] == a][0]
                    if x not in s['guards'] and x not in s['created'] and (a in w.persons or ('undertake', (T,)) not in c[a]):
                        return 'R4: %s' % a
        finally:
            w.c = old
        return None

    def ready_at(self, c, g, x):
        """A literal of the body at x that does not hold in the local state c_x, or None."""
        w = self.w
        head, parts, vol, env, s = self.act(g)
        old, w.c = w.c, {y: {} for y in w.P}
        for pred, args in c[x]:
            w.c[x].setdefault(pred, set()).add(args)
        try:
            return next((show(l) for l in s['body'] if env[l[3][0][1]][1] == x and not any(True for _ in w.holds(l, env))), None)
        finally:
            w.c = old

    def step(self, before, after, imp, env):
        """Is the change of the value of sigma a transition of the contracts, with the label of Definition "Induced Sequence"?  A reason if it is not."""
        (c0, W0), (c1, W1) = before, after
        if before == after:
            return 'Decide with the commit kept the value of sigma' if imp['case'] == 'commit' else None
        by = env[imp['body'][0][3][0][1]][1]
        will = lambda: volition(ground(next(l for l in imp['head'] if l[2] == 'willing')[3][1], env))
        if c0 == c1 and len(W1 - W0) == 1 and not W0 - W1 and imp['rule'] == 'Willing':
            (x, i), = W1 - W0
            return 'the will of %s is not the one added' % by if (x, i) != (by, will()) else None if x in self.w.persons or c0[x] else 'Will of %s, which is no person and has the empty local state' % x
        if c0 == c1 and len(W0 - W1) == 1 and not W1 - W0 and (imp['rule'] == 'Withdraw' or imp['case'] == 'the abort' and imp['rule'] == 'Close'):
            (x, i), = W0 - W1
            return None if (x, i) == (by, will() if imp['rule'] == 'Withdraw' else self.act(act_of(imp, env))[2]) else 'the will that is removed is not that of the act and its agent'
        if imp['case'] == 'commit':
            t = act_of(imp, env)
            name = t[1]
            head, parts, vol, e, s = self.act(t)
            why = self.ready(c0, t)
            if why:
                return 'the act of %s is not ready: %s' % (name, why)
            for g in s['guards']:
                if (e[g][1], vol) not in W0:
                    return 'the act of %s is not willed for %s' % (name, e[g][1])
            c2 = {x: {} for x in c0}
            for x in c0:
                for pred, args in c0[x]:
                    c2[x].setdefault(pred, set()).add(args)
            for neg, a, pred, args in amended(head):
                alter(c2[a].setdefault(pred, set()), neg, args, self.con.counted(pred))
            if {x: frozenset((pred, args) for pred, s2 in c2[x].items() for args in s2) for x in c2} != c1:
                return 'the act of %s does not produce the configuration' % name
            if frozenset((p, j) for (p, j) in W0 if j != vol) != W1:
                return 'the act of %s: the wills are not those of W with no pair of its volition' % name
            return None
        return 'the value of sigma changed by %s, which is no Will, no Unwill and no Act' % imp['name']


# ---- a run

def candidates(con, world, sc):
    """The volitions that the persons of the scenario may will: of the implied undertaking, of Meet, and of Willing and
    Withdraw of each act of the scenario."""
    out = []
    for imp in con.imps:
        if not imp['guards']:
            continue
        if imp['rule'] == 'Undertake':
            out += [(p, (imp['name'], frozenset([p]), frozenset([(False, p, 'undertake', (ground(imp['head'][0][3][1], {}),))])), 'Undertake') for p in sc['persons']]
        elif imp['rule'] == 'Meet':
            for a, b in sc['meets']:
                for x, y in ((a, b), (b, a)):
                    v = (imp['name'], frozenset([x, y]), frozenset([(False, x, 'met', (('c', y),))]))
                    out += [(x, v, 'Meet'), (y, v, 'Meet')]
        else:
            lit = [l for l in imp['head'] if l[2] == 'willing'][0]
            for name, t in sc['acts']:
                s = con.source[name]
                env = {x: ('c', a) for x, a in zip(con.acts[name]['tvars'], t)}
                parts = ('f', 'set', tuple(sorted({env[x] for x in s['agents']})))
                atoms = {(l[1], ('f', l[2] if l[2] != 'undertake' else 'undertook', tuple(image(a, env) for a in l[3]))) for l in s['head']
                         if l[1] or not (con.reflexive(l[2]) and len(l[3]) == 2 and env[l[3][0][1]] == image(l[3][1], env))}
                lits = ('f', 'set', tuple(sorted(('f', 'not', (g,)) if neg else g for neg, g in atoms)))
                i = ('f', 'vol', (('c', con.of_volition[name]), parts, lits))
                for y in s['guards']:
                    for e in matches(lit[3], (env[y], i), {}):
                        others = [x for x in imp['agents'] if x not in e]
                        for vals in itertools.permutations([a for a in world.P if ('c', a) not in e.values()], len(others)):
                            e2 = dict(e)
                            e2.update({x: ('c', a) for x, a in zip(others, vals)})
                            try:
                                head = frozenset((l[1], e2[l[3][0][1]][1], l[2], tuple(image(a, e2) for a in l[3][1:])) for l in imp['head'])
                            except KeyError:
                                continue
                            out.append((env[y][1], (imp['name'], frozenset(e2[x][1] for x in imp['agents']), head), imp['rule']))
    return sorted(set(out), key=repr)


def act_of(imp, env):
    """The act g that an implication of one act names in its body."""
    for l in imp['body']:
        d = {'asked': 3, 'line': 2, 'busy': 2, 'voted': 2, 'again': 2}.get(l[2])
        t = l[3][d] if d and not l[1] else l[3][1][2][-1] if l[2] == 'rec' and not l[1] and l[3][1][1] in ('req', 'cancel', 'att', 'commit') else None
        if t and t[0] == 'f':
            return ground(t, env)
    return ground(next(l for l in imp['head'] if l[2] == 'asked' and not l[1])[3][3], env)


class Own:
    """What the agent goal puts up of the own acts that may be taken (Section 8, "Own acts")."""

    def __init__(self, con, world):
        self.con, self.w = con, world
        self.reach = {x: set(world.P) for x in world.P}

    def voters(self, g):
        a = self.con.acts[g[1]]
        env = dict(zip(a['tvars'], g[2]))
        return {env[x][1] for x in a['voters']}

    def put_up(self, acts):
        out = []
        for imp, x in acts:
            up = imp['case'] == 'giving up'
            if up or imp['rule'] == 'Ask' or imp['rule'] == 'Attempt' and not imp['case']:
                g, p = act_of(imp, x[3]), x[3][imp['body'][0][3][0][1]][1]
                found = self.voters(g) - {p} <= self.reach[p]
                if up == found or len(self.voters(g)) == 1 and up:
                    if up or imp['rule'] == 'Attempt' or not self.con.source[g[1]]['guards']:
                        continue
            out.append((imp, x))
        return out


def held(world, own, every):
    """The acts that the stopped agents hold at the end of the run, and the free ones among the acts of every (Definitions "Holds" and "Free")."""
    S, rest = world.stopped, [x for x in world.P if x not in world.stopped]
    H = {g for x in rest for e, g in world.agreed(x) if nameof(e)[0] in S} | {m[2][1] for x in rest for m in world.due(x) if nameof(m[2][0])[0] in S}
    live = {g for x in rest for e, g in world.lined(x)}
    clash = lambda g: any(world.conflict(x, g, h) for h in H for x in (own.voters(g) & world.sig.act(h)[1]) - S)
    while True:
        more = {g for g in live - H if clash(g)}
        if not more:
            return H, [g for g in every if not own.voters(g) & S and g not in H and not clash(g)]
        H |= more


def run(con, sc, seed, steps, text, opts):
    rnd = random.Random(seed)
    world = World(con, sc['persons'], sc['others'])
    sigma, world.planted = Sigma(con, world), '--planted' in opts
    world.sig = sigma
    cands = candidates(con, world, sc)
    counts, fails, value = {}, [], sigma.value()
    count = lambda k: counts.update({k: counts.get(k, 0) + 1})
    wills, made = {}, {}                                             # how often each agent became willing each volition, and that number when it made each request
    off, gone = set(), set()
    stop_at, stopper = (rnd.randint(steps // 2, steps), rnd.choice(world.P)) if '--stop' in opts else (0, None)
    late = {con.of_volition[N] for N in con.source if opts.get('--late') and con.acts[N]['name'].split(' of ')[0].split(' ', 1)[-1] == opts['--late']}
    is_late = lambda p, v: any(l[2] == 'willing' and l[3][0][2][0][1] in late and ('c', p) == max(l[3][0][2][1][2]) for l in v[2])
    own = Own(con, world)
    n = 0
    while True:
        n += 1
        settle = n > steps
        if n == stop_at:
            gone = {stopper}
        if '--off' in opts:
            off = set() if settle else off ^ {rnd.choice(world.P)} if rnd.random() < 0.02 else off
        world.stopped = gone | off
        if world.stopped or '--off' in opts:
            if rnd.random() < 0.15:                      # a report of the machine; until it comes the agent has the last one
                own.reach[rnd.choice(world.P)] = set(world.P) - world.stopped
        seen = {}
        acts = own.put_up([(imp, x) for imp in con.imps if world.possible(imp, seen) for x in world.instances(imp, text)])
        if settle and not acts:
            if all(own.reach[x] == set(world.P) - gone for x in set(world.P) - gone):
                break
            own.reach = {x: set(world.P) - gone for x in world.P}
            continue
        if n > 4 * steps + 2000:
            fails.append('the run does not end: %d acts may be taken' % len(acts))
            break
        roll = rnd.random()
        if not settle and (roll < 0.25 or not acts):
            free = [(p, v, k) for (p, v, k) in cands if (p, v) not in world.W and p not in world.stopped and (k != 'Withdraw' or rnd.random() < 0.15) and not (is_late(p, v) and rnd.random() < 0.975)]
            if free:
                p, v, k = rnd.choice(free)
                world.W.add((p, v))
                new = sigma.value()
                if new != value:
                    fails.append('step %d: Will of a volition of the printed contract changed the value of sigma' % n)
                continue
        if not settle and roll > 0.97 and world.W:
            world.W.discard(rnd.choice(sorted(world.W, key=repr)))
            continue
        if not acts:
            continue
        imp, (head, agents, vol, env) = rnd.choice(acts)
        world.take(head, vol, bool(imp['guards']))
        count(imp['rule'] + (', ' + imp['case'] if imp['case'] else ''))
        if '--show' in opts:
            print('%4d %s' % (n, imp['name']), {k: show(v) for k, v in env.items() if k in ('Kn', 'An', 'Ap', 'Mn')})
        by = env[imp['body'][0][3][0][1]][1]
        if imp['rule'] == 'Willing':
            i = by, next(a[0] for neg, x, pred, a in head if pred == 'willing')
            wills[i] = wills.get(i, 0) + 1
        elif imp['rule'] == 'Ask':
            k, i = next((a[0], a[3]) for neg, x, pred, a in head if pred == 'asked' and not neg)
            made[by, k] = wills.get((by, i), 0)
        elif imp['case'] == 'commit':
            k, i = next((a[0], a[3]) for neg, x, pred, a in head if pred == 'asked')
            if made[by, k] != wills.get((by, i), 0):
                fails.append('step %d: %s commits by a request of an earlier will' % (n, by))
        new = sigma.value()
        why = sigma.step(value, new, imp, env)
        if why:
            fails.append('step %d, %s: %s' % (n, imp['name'], why))
        if new[0] != value[0]:
            name = con.acts[act_of(imp, env)[1]]['name']
            count('act ' + name)
            if late and any(con.of_volition[h[1]] in late for x in world.P for e, h in world.agreed(x)):
                count('while %s waits, act %s' % (opts['--late'], name))
        value = new
        fails += ['step %d: %s' % (n, f) for x in world.P for f in invariants(world, value, x)]
    world.stopped = gone
    every = list(dict.fromkeys([('f', name, tuple(('c', a) for a in t)) for name, t in sc['acts']] + [g for x in world.P for e, g in world.lined(x)] + [g for x in world.P for k, a, g in world.asked(x)]))
    H, free = held(world, own, every)
    counts['held at the end'], counts['free at the end'] = len(H), len(free)
    # Proposition "Liveness in a Run with Stopped Agents": the run ended, so no free act may be taken in the value of sigma
    for g in free:
        head, parts, vol, env, s = sigma.act(g)
        if all((env[y][1], vol) in value[1] for y in s['guards']) and not sigma.ready(value[0], g):
            fails.append('at the end the act %s may be taken' % show(g))
    # Lemma "Termination"
    for x in set(world.P) - gone:
        fails += ['at the end an attempt of the free act %s is in line at %s' % (show(g), x) for e, g in world.lined(x) if g in free]
        opened = [(k, a, g) for k, a, g in world.asked(x) if any(e[2][1:] == (k, a) for e, y in world.c[x].get('sent', ()))]
        fails += ['at the end %s has an open attempt of the act %s' % (x, show(g)) for k, a, g in opened if g in free or own.voters(g) & gone]
        if not gone:
            fails += ['at the end %s has %s(%s)' % (x, pred, ','.join(show(t) for t in a)) for pred in ('sent', 'waits', 'line', 'busy', 'voted', 'again', 'send') for a in world.c[x].get(pred, ())
                      if pred not in ('waits', 'again')]
    return counts, fails, value


def invariants(world, value, x):
    """What fails of Lemma "Invariants" at x."""
    c, con = world.c[x], world.con
    agreed, lined, due = world.agreed(x), set(world.lined(x)), world.due(x)
    # (1)
    for e, g in agreed:
        if (e, g) not in lined:
            yield '%s agreed to an attempt that is not in line' % x
    for (_, g), (_, h) in itertools.combinations(agreed, 2):
        if world.conflict(x, g, h):
            yield '%s agreed to attempts of two acts that conflict, of %s and %s' % (x, g[1], h[1])
    if len({e for e, g in lined}) != len(lined):
        yield '%s has one attempt in line of two acts, or twice' % x
    # (2)
    sent = {m[2][0] for (m,) in c.get('rec', ()) if m[1] in ('abort', 'retry')} | {m[2][0] for y in world.P for (m, z) in world.c[y].get('send', ()) if m[1] in ('abort', 'retry') and z[1] == x}
    for m in due:
        a = con.acts[m[2][1][1]]
        if m[2][0] in sent:
            yield 'the transaction and the abort of one attempt are due at %s' % x
        if x in {v[1] for y, v in zip(a['tvars'], m[2][1][2]) if y in a['voters']} and (m[2][0], m[2][1]) not in agreed:
            yield 'a transaction is due at the voter %s, which did not agree to its attempt' % x
    # (3)
    for pred in {p for p, a in value[0][x]}:
        if pred in con.decl and con.decl[pred]['mods'] & {'functional', 'counted'}:
            keys = [a[:-1] for p, a in value[0][x] if p == pred]
            if len(set(keys)) != len(keys):
                yield 'the value of sigma has two atoms of %s at %s with one key' % (pred, x)
    # (4)
    own = {'undertake' if p == 'undertook' else p: s for p, s in c.items()}
    here = {x: [(p, a) for p, s in own.items() if p in world.sig.preds or p == 'undertake' for a in s]}
    for e, g in agreed:
        for what, state in (('its local state', here), ('the value of sigma', value[0])):
            why = (what == 'its local state' or e not in {m[2][0] for m in due}) and world.sig.ready_at(state, g, x)
            if why:
                yield 'the act of %s that %s agreed to is not ready in %s: %s' % (g[1], x, what, why)
    # (6)
    for pred in ('count', 'tick'):
        if len(c.get(pred, ())) > 1:
            yield '%s has two atoms of %s' % (x, pred)
    acts = [g for k, a, g in world.asked(x)]
    if len(set(acts)) != len(acts):
        yield '%s has two requests of one act' % x


def main():
    args, opts, a = [], {'--runs': 20, '--seed': 1, '--steps': 400}, sys.argv[1:]
    while a:
        if a[0] in ('--show', '--off', '--stop', '--planted'):
            opts[a[0]] = True
            a = a[1:]
        elif a[0] in ('--late', '--term'):
            opts[a[0]] = a[1]
            a = a[2:]
        elif a[0] in opts:
            opts[a[0]] = int(a[1])
            a = a[2:]
        else:
            args.append(a[0])
            a = a[1:]
    if len(args) != 2 or args[1] not in SCENARIOS:
        sys.exit(__doc__ + '\nThe scenarios: ' + ', '.join(SCENARIOS))
    if os.environ.get('PYTHONHASHSEED') != '0':         # the order of a set depends on it, so with it a seed repeats its run
        os.execve(sys.executable, [sys.executable] + sys.argv, dict(os.environ, PYTHONHASHSEED='0'))
    if '--term' in opts:
        from cvgi_steps import contract
        con = contract(opts['--term'], args[0])
    else:
        con = Contract(args[0])
    text = [l for l in con.imps if l['rule'] == 'Undertake'][0]['head'][0][3][1][1]
    sc = SCENARIOS[args[1]]
    sc = dict(sc, acts=[(con.named(a, sc.get('names', '').split()), t) for a, t in sc['acts']])
    total, bad = {}, 0
    for k in range(opts['--runs']):
        counts, fails, value = run(con, sc, opts['--seed'] + k, opts['--steps'], text, opts)
        for r, c in counts.items():
            total[r] = total.get(r, 0) + c
        bad += bool(fails)
        for f in fails[:5]:
            print('run with seed %d: %s' % (opts['--seed'] + k, f))
    print('%d runs of %s, %d with a failure.  Acts by rule: %s' % (opts['--runs'], args[1], bad, ', '.join('%s %d' % (r, total[r]) for r in sorted(total))))
    sys.exit(1 if bad else 0)


if __name__ == '__main__':
    main()
