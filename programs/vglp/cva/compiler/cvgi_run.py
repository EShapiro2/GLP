#!/usr/bin/env python3
"""cvgi_run.py FILE SCENARIO [--runs K] [--seed S] [--steps M] [--show] --- runs of the printed contract, against the contracts.

The paper: EShapiro2/IVMAT at 96d8479, Sections 3 and 4.  FILE is a contract that cvgi.py printed.  The program takes random runs
of it by the rules Will, Unwill and Act of the Calculus (Definitions "Act", "Ready act", "Transition" and "Run": proper ground instances,
R1 to R4), over the agents of SCENARIO.  After each transition it computes the function sigma of Section 4 and tests:

  - Proposition "Safety": each change of the value of sigma is a transition of the contracts that were mapped, by Will,
    by Unwill, or by Act of an act that is ready and willed for each of its guards, with the label of Definition
    "Implementation, Correct, Complete";
  - Lemma "Invariants", items 1 and 6: one atom of busy and one of count for an agent, one proposal of an act;
  - Lemma "Termination": the wills then stay as they are, each transition that may be taken is taken, and at the end no
    agent has a proposal, an attempt that it agreed to, or a message to send;
  - Proposition "Liveness": at the end no act of the scenario may be taken in the value of sigma.

A scenario names the persons, the other agents, the pairs of persons who are together, and the acts that the persons
will and withdraw at random.  An act is named as the contract names it, with '@' and its contract if two contracts of FILE
have an act of that name.  The scenarios are in SCENARIOS, below.  The program prints the count of each rule's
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
    'no_guard': dict(persons=['alice', 'bob'], others=[], meets=[('alice', 'bob')], acts=[
        ('undertake_p', ('alice',)), ('undertake_p', ('bob',)), ('meet', ('alice', 'bob')), ('meet', ('bob', 'alice')),
        ('clear', ('alice', 'bob')), ('clear', ('bob', 'alice'))]),
    # the test contract hosts: Alice introduces herself to Bob, whom she knows no fact of, and Carol is their host
    'hosts': dict(persons=['alice', 'bob', 'carol'], others=[], meets=[('alice', 'bob'), ('bob', 'carol'), ('alice', 'carol')], acts=[
        ('undertake_p', ('alice',)), ('undertake_p', ('bob',)), ('undertake_p', ('carol',)),
        ('meet', ('alice', 'bob')), ('meet', ('carol', 'bob')), ('meet', ('alice', 'carol')),
        ('host', ('alice', 'bob', 'carol')), ('host', ('bob', 'alice', 'carol')), ('host', ('carol', 'bob', 'alice'))]),
    # the test contract coins: a counted predicate, a removal with the anonymous variable, an issuer who may be the payer
    # or the payee, a phrase computed from the coins that an agent holds, and Give, an act with no guard
    'coins': dict(persons=['alice', 'bob', 'carol'], others=[], meets=[('alice', 'bob'), ('bob', 'carol'), ('alice', 'carol')], acts=[
        ('undertake_p', ('alice',)), ('undertake_p', ('bob',)), ('undertake_p', ('carol',)),
        ('meet', ('alice', 'bob')), ('meet', ('bob', 'carol')), ('meet', ('alice', 'carol')),
        ('issue', ('alice', '3')), ('issue', ('bob', '2')),
        ('pay', ('alice', 'bob', 'alice', '2')), ('pay', ('bob', 'carol', 'alice', '1')), ('pay', ('bob', 'alice', 'alice', '1')), ('pay', ('bob', 'carol', 'bob', '2')),
        ('discard', ('bob', 'alice')), ('discard', ('carol', 'alice')), ('ask', ('bob', 'alice')), ('ask', ('alice', 'bob'))]),
}

# the algorithms of the computable phrases of the test contracts, on the local state c of the agent a
ALGORITHMS = {'rich': lambda c, a: sum(number(g[-1]) for g in c.get('coin', ())) >= 4}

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


def key(r):
    """The age of an attempt (p, k, a): its proposal's number, then its proposer."""
    return (number(r[2][1]), r[2][0][1])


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
            imp['over'] = sorted(self.types.agents(imp))
            inbody = {v for l in imp['body'] for v in self.names(l)}
            imp['created'] = [x for x in imp['agents'] if imp['guards'] and x not in imp['guards'] and x not in inbody]
            imp['order'] = sorted(imp['body'], key=lambda l: 0 if not l[1] and self.prim(l) else 1 if not l[1] else 2)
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

    def named(self, act):
        """The name N of the implication that a scenario names by its act, or by its act and its contract."""
        name, _, contract = act.partition('@')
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

    def first(self, name, t):
        """t is the first of the tuples of its act, the act of the implication name with the tuple t: of the tuples with which
        the literals of the implication are the same ground literals, and its guards the same agents."""
        if (name, t) not in self.firsts:
            s, tvars = self.source[name], self.acts[name]['tvars']
            env, parts = dict(zip(tvars, t)), (s['head'], s['body'], [('+', False, 'guard', (('v', x),)) for x in s['guards']])
            gs = [{(l[1], l[2], tuple(image(a, env) for a in l[3])) for l in part} for part in parts]
            envs = [{}]
            for part, g in zip(parts, gs):
                for l in part:
                    envs = [e2 for e in envs for g1 in g if g1[:2] == (l[1], l[2]) and len(g1[2]) == len(l[3])
                            for e2 in matches([('c', "'_'") if a == ('_',) else a for a in l[3]], g1[2], e)]
            same = [e for e in envs if [{(l[1], l[2], tuple(image(a, e) for a in l[3])) for l in part} for part in parts] == gs]
            self.firsts[name, t] = t == min(tuple(e.get(x, env[x]) for x in tvars) for e in same)
        return self.firsts[name, t]

    def names(self, t, out=None):
        from cvgi_check import variables
        return variables(t)

    def prim(self, l):
        return l[2] == 'undertake' or self.decl[l[2]]['kind'] == 'primitive'

    def counted(self, pred):
        return pred in self.decl and 'counted' in self.decl[pred]['mods']

    def reflexive(self, pred):
        return pred in self.decl and 'reflexive' in self.decl[pred]['mods']


class World:
    """A state (c, W) over the agents of a scenario."""

    def __init__(self, con, persons, others):
        self.con, self.persons, self.P = con, set(persons), list(persons) + list(others)
        self.c = {p: {} for p in self.P}
        self.W = set()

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
            if pred == 'older':
                if (key(ground(ts[1], env)) < key(ground(ts[2], env))) != neg:
                    yield env
            elif pred == 'next':
                n = str(number(ground(ts[1], env)) + 1)
                if ts[2][0] == 'v' and ts[2][1] not in env and not neg:
                    yield dict(env, **{ts[2][1]: ('c', n)})
                elif (ground(ts[2], env) == ('c', n)) != neg:
                    yield env
            elif pred == 'first':
                if self.con.first(ground(ts[1], env)[1], ground(ts[2], env)[2]) != neg:
                    yield env
            elif pred in ALGORITHMS:
                a = env[ts[0][1]][1]
                if ALGORITHMS[pred](self.c[a], a, *(ground(t, env) for t in ts[1:])) != neg:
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

def attempt_of(imp):
    """The attempt att(r, N, t) in the record of the agent of an implication by Decide."""
    return [l for l in imp['body'] if not l[1] and l[2] == 'rec' and l[3][1][1] == 'att'][0][3][1]


class Sigma:
    def __init__(self, con, world):
        self.con, self.w = con, world
        self.preds = {l[2] for s in con.source.values() for l in s['head'] + s['body'] if con.prim(l)} - {'person', 'undertake'}

    def act(self, name, t):
        """The ground head of the act of the implication name with the tuple t, its participants and its volition."""
        s = self.con.source[name]
        env = dict(zip(self.con.acts[name]['tvars'], t[2]))
        head = frozenset((l[1], env[l[3][0][1]][1], l[2], tuple(image(a, env) for a in l[3][1:])) for l in s['head'])
        head = frozenset(l for l in head if l[0] or not (self.con.reflexive(l[2]) and l[3] == (('c', l[1]),)))        # the head of an act
        parts = frozenset(env[x][1] for x in s['agents'])
        return head, parts, (self.con.of_volition[name], parts, head), env, s

    def value(self):
        w = self.w
        c = {x: {pred if pred != 'undertook' else 'undertake': set(s) for pred, s in w.c[x].items() if pred in self.preds or pred == 'undertook'} for x in w.P}
        due = {x: [] for x in w.P}
        for x in w.P:
            for (m,) in w.c[x].get('rec', ()):
                if m[1] == 'commit':
                    due[x].append(m)
            for (m, y) in w.c[x].get('send', ()):
                if m[1] == 'commit':
                    due[y[1]].append(m)
        duevol = {x: set() for x in w.P}
        for x in w.P:
            for m in due[x]:
                head, parts, vol, env, s = self.act(m[2][1][1], m[2][2])
                duevol[x].add(vol)
                for neg, a, pred, args in amended(head):
                    if a == x:
                        alter(c[x].setdefault(pred, set()), neg, args, self.con.counted(pred))
        W = set()
        for x in w.P:
            vols = set()
            for (i,) in w.c[x].get('willing', ()):
                lits = set()
                for l in i[2][2][2]:
                    neg = l[1] == 'not'
                    m = l[2][0] if neg else l
                    lits.add((neg, m[2][0][1], 'undertake' if m[1] == 'undertook' else m[1], m[2][1:]))
                vols.add((i[2][0][1], frozenset(a[1] for a in i[2][1][2]), frozenset(lits)))
            for (r,) in w.c[x].get('busy', ()):
                for (m,) in w.c[x].get('rec', ()):
                    if m[1] == 'att' and m[2][0] == r:
                        head, parts, vol, env, s = self.act(m[2][1][1], m[2][2])
                        if x in [env[g][1] for g in s['guards']]:
                            vols.add(vol)
            W |= {(x, v) for v in vols if v not in duevol[x]}
        return {x: frozenset((pred, args) for pred, s in c[x].items() for args in s) for x in w.P}, frozenset(W)

    def ready(self, c, name, t):
        """Is the act of name with t ready in the configuration c of the contracts?  A reason if it is not."""
        w, con = self.w, self.con
        head, parts, vol, env, s = self.act(name, t)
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

    def step(self, before, after, imp, env):
        """Is the change of the value of sigma a transition of the contracts?  A reason if it is not."""
        (c0, W0), (c1, W1) = before, after
        if before == after:
            return None
        if c0 == c1 and len(W1 - W0) == 1 and not W0 - W1:
            (x, i), = W1 - W0
            return None if x in self.w.persons or c0[x] else 'Will of %s, which is no person and has the empty local state' % x
        if c0 == c1 and len(W0 - W1) == 1 and not W1 - W0:
            return None
        if imp['rule'] == 'Decide' and 'the commit' in imp['name']:
            m = attempt_of(imp)
            name, t = m[2][1][1], ground(m[2][2], env)
            head, parts, vol, e, s = self.act(name, t)
            why = self.ready(c0, name, t)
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


def run(con, sc, seed, steps, text, show_run=False):
    rnd = random.Random(seed)
    world = World(con, sc['persons'], sc['others'])
    sigma = Sigma(con, world)
    cands = candidates(con, world, sc)
    counts, fails = {}, []
    value = sigma.value()
    n = 0
    while True:
        n += 1
        seen = {}
        acts = [(imp, x) for imp in con.imps if world.possible(imp, seen) for x in world.instances(imp, text)]
        settle = n > steps
        if settle and not acts:
            break
        if n > 4 * steps + 2000:
            fails.append('the run does not end: %d acts may be taken' % len(acts))
            break
        roll = rnd.random()
        if not settle and (roll < 0.25 or not acts):
            free = [(p, v, k) for (p, v, k) in cands if (p, v) not in world.W and (k != 'Withdraw' or rnd.random() < 0.15)]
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
        counts[imp['rule']] = counts.get(imp['rule'], 0) + 1
        if show_run:
            print('%4d %s' % (n, imp['name']), {k: show(v) for k, v in env.items() if k in ('Kn', 'An', 'Ap', 'Kq', 'Aq', 'Pq')})
        new = sigma.value()
        why = sigma.step(value, new, imp, env)
        if why:
            fails.append('step %d, %s: %s' % (n, imp['name'], why))
        if new[0] != value[0]:
            name = attempt_of(imp)[2][1][1]
            name = con.acts[name]['name']
            counts['act ' + name] = counts.get('act ' + name, 0) + 1
        value = new
        for x in world.P:
            if len(world.c[x].get('busy', ())) > 1:
                fails.append('step %d: %s has two atoms of busy' % (n, x))
            if len(world.c[x].get('count', ())) > 1:
                fails.append('step %d: %s has two atoms of count' % (n, x))
            props = [a[2:] for a in world.c[x].get('prop', ())]
            if len(set(props)) != len(props):
                fails.append('step %d: %s has two proposals of one act' % (n, x))
    # Proposition "Liveness": the run ended, so no act of the scenario may be taken in the value of sigma
    for name, t in sc['acts']:
        t = ('f', 't', tuple(('c', a) for a in t))
        head, parts, vol, env, s = sigma.act(name, t)
        if all((env[g][1], vol) in value[1] for g in s['guards']) and not sigma.ready(value[0], name, t):
            fails.append('at the end the act of %s with %s may be taken' % (name, show(t)))
    for x in world.P:
        for pred in ('prop', 'busy', 'send'):
            for a in world.c[x].get(pred, ()):
                fails.append('at the end %s has %s(%s)' % (x, pred, ','.join(show(t) for t in a)))
    return counts, fails, value


def main():
    args, opts, a = [], {'--runs': 20, '--seed': 1, '--steps': 400}, sys.argv[1:]
    show_run = '--show' in a
    a = [x for x in a if x != '--show']
    while a:
        if a[0] in opts:
            opts[a[0]] = int(a[1])
            a = a[2:]
        else:
            args.append(a[0])
            a = a[1:]
    if len(args) != 2 or args[1] not in SCENARIOS:
        sys.exit(__doc__ + '\nThe scenarios: ' + ', '.join(SCENARIOS))
    if os.environ.get('PYTHONHASHSEED') != '0':         # the order of a set depends on it, so with it a seed repeats its run
        os.execve(sys.executable, [sys.executable] + sys.argv, dict(os.environ, PYTHONHASHSEED='0'))
    con = Contract(args[0])
    text = [l for l in con.imps if l['rule'] == 'Undertake'][0]['head'][0][3][1][1]
    sc = SCENARIOS[args[1]]
    sc = dict(sc, acts=[(con.named(a), t) for a, t in sc['acts']])
    total, bad = {}, 0
    for k in range(opts['--runs']):
        counts, fails, value = run(con, sc, opts['--seed'] + k, opts['--steps'], text, show_run)
        for r, c in counts.items():
            total[r] = total.get(r, 0) + c
        bad += bool(fails)
        for f in fails[:5]:
            print('run with seed %d: %s' % (opts['--seed'] + k, f))
    print('%d runs of %s, %d with a failure.  Acts by rule: %s' % (opts['--runs'], args[1], bad, ', '.join('%s %d' % (r, total[r]) for r in sorted(total))))
    sys.exit(1 if bad else 0)


if __name__ == '__main__':
    main()
