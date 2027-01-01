#!/usr/bin/env python3
"""cvgi_check.py FILE --- is each implication that cvgi.py printed a communicating volition-guarded implication?

The paper: EShapiro2/IVMAT at 68a9a10, Section 3, Definition "Communicating Volition-Guarded Implications": a well-formed
implication of the Calculus that is local, a communication or a meeting.  Well-formed is by Definition "Well-formed implication" of the
Calculus (EShapiro2/GCC-Grassroots-Contracts-Calculus at 465894fd, sections/01b-contract-object.tex), W1 to W9.

The program reads FILE as cvgi.py prints it, and tests of each implication: that each of its predicates is declared,
with its number of arguments; that the anonymous variable is in the body and in negated atoms of the head only; W1 to W9; C1 and C4; and
that the implication is local, a communication or a meeting.  It tests also the clause of each derived predicate.  

W6 is tested of each implication with a guard that was mapped, by its lines 'Source N' and 'Types N'.  The variables of
the head of a printed implication with a guard are those of that head, and variables over agents, so W6 holds of it too.
The type of a variable is the noun that the contract declares it by, as 'maturity date'.  No contract defines a type by
its terms, so the program cannot test that a type has no recursion.  A type with the name of an agent in it, as 'act of
Orga', has a parameter, and so is no answer type: the program counts these apart, and prints them, and they are no fault
in its count (sent to the Calculus, 2026-12-29).  The program prints each fault, and the counts.

It also has the reader of FILE, which cvgi_run.py takes from here.
"""
import re, sys

# ---- the reader

def split(s, sep=','):
    """The parts of s between the separators that are in no bracket and no quote."""
    out, depth, quote, cur = [], 0, False, ''
    for ch in s:
        if ch == "'":
            quote = not quote
        if not quote:
            if ch == '(':
                depth += 1
            elif ch == ')':
                depth -= 1
            elif ch == sep and depth == 0:
                out.append(cur.strip())
                cur = ''
                continue
        cur += ch
    if cur.strip():
        out.append(cur.strip())
    return out


def term(s):
    """A term: ('_',), ('v', name), ('c', text) or ('f', functor, [terms])."""
    s = s.strip()
    if s == '_':
        return ('_',)
    m = re.fullmatch(r"([a-z][A-Za-z0-9_]*)\((.*)\)", s, re.S)
    if m and len(split(m.group(0), ',')) == 1:
        return ('f', m.group(1), [term(a) for a in split(m.group(2))])
    if re.fullmatch(r"[A-Z][A-Za-z0-9]*", s):
        return ('v', s)
    if '@' in s and "'" not in s:                    # Item@Alice, as the Calculus's tools write an item that Alice signed
        return ('f', '@', [term(a) for a in s.split('@', 1)])
    if s.startswith('#'):
        return ('f', '#', [term(s[1:])])
    return ('c', s)


def literal(s):
    s = s.strip()
    neg = s.startswith('~')
    t = term(s[1:] if neg else s)
    assert t[0] == 'f', 'not a literal: ' + s
    return ('l', neg, t[1], t[2])


def read(path):
    """The declarations, the implications that were mapped, and the printed implications of FILE."""
    decl, acts, imps = {}, {}, []
    for n, line in enumerate(open(path, encoding='utf-8'), 1):
        line = line.rstrip('\n')
        if not line or line.startswith('Contract '):
            continue
        if line.startswith('Source '):
            if ' <- ' in line and not line.startswith('Source contract '):
                name, rest = line[len('Source '):-1].split(': ', 1)
                acts[name] = dict(source=[literal(x) for x in split(rest.split('; ', 1)[1].split(' <- ', 1)[0])], guarded=' guarded by ' in rest, types={})
            continue
        if line.startswith('Types '):
            name, rest = line[len('Types '):-1].split(': ', 1)
            acts[name]['types'] = dict(x.split(', ', 1) for x in rest.split('; '))
            continue
        if line.startswith('Possibly one '):
            name, rest = line[len('Possibly one '):-1].split(': ', 1)
            acts[name]['one'] = {frozenset(x.split('=')) for x in rest.split(', ')}
            continue
        if line.startswith('Declaration: derived '):
            m = re.fullmatch(r"Declaration: derived predicate (\w+)\((.*?)\) with (.*?) <- (.*)\.", line)
            assert m, 'line %d: %s' % (n, line)
            decl[m.group(1)] = dict(kind='derived', mods=set(), types=m.group(2).split(','), head=literal(m.group(3)), body=[literal(x) for x in split(m.group(4))])
            continue
        if line.startswith('Declaration: '):
            m = re.fullmatch(r"Declaration: ((?:\w+ )*)(primitive|computable) predicate (\w+)\((.*?)\)(?: given (.*))?\.", line)
            assert m, 'line %d: %s' % (n, line)
            decl[m.group(3)] = dict(kind=m.group(2), mods=set(m.group(1).split()), types=[x for x in m.group(4).split(',') if x], given=m.group(5).split(', ') if m.group(5) else [])
            continue
        if line.startswith('Implication '):
            m = re.fullmatch(r"Implication (\w+): (.*); t\((.*?)\); voters (.*?); recipients (.*?)\.", line)
            assert m, 'line %d: %s' % (n, line)
            tv = [x.split(':') for x in m.group(3).split(',')]
            acts[m.group(1)].update(name=m.group(2), tvars=[x[0] for x in tv], agent=[len(x) > 1 for x in tv],
                                    voters=m.group(4).split(', '), recs=[] if m.group(5) == 'none' else m.group(5).split(', '))
            continue
        assert line.endswith('.'), 'line %d: %s' % (n, line)
        name, rest = line[:-1].split(': ', 1)
        head, body = rest.split(' <- ', 1)
        guards = []
        if ' guarded by ' in body:
            body, g = body.rsplit(' guarded by ', 1)
            guards = [x.strip() for x in g.split(',')]
        rule = name.split(',')[0]
        imps.append(dict(line=n, rule=rule, name=name, head=[literal(x) for x in split(head)], body=[literal(x) for x in split(body)], guards=guards))
    return decl, acts, imps


def show(t):
    if t[0] == '_':
        return '_'
    if t[0] in 'vc':
        return t[1]
    if t[0] == 'f':
        return '%s(%s)' % (t[1], ','.join(show(a) for a in t[2]))
    return ('~' if t[1] else '') + '%s(%s)' % (t[2], ','.join(show(a) for a in t[3]))


def variables(t, out=None):
    """The named variables of a term, a literal or a list of them, in order."""
    out = [] if out is None else out
    if isinstance(t, list):
        for a in t:
            variables(a, out)
    elif t[0] == 'v':
        if t[1] not in out:
            out.append(t[1])
    elif t[0] == 'f':
        variables(t[2], out)
    elif t[0] == 'l':
        variables(t[3], out)
    return out


def wild(t):
    if isinstance(t, list):
        return any(wild(a) for a in t)
    return t[0] == '_' or t[0] == 'f' and wild(t[2]) or t[0] == 'l' and wild(t[3])


# ---- which variables are over agents

class Types:
    # the types of the arguments of the messages, of an attempt and of the voters in their order
    TERMS = {'req': ('Agent', 'Number', 'Act'), 'cancel': ('Agent', 'Number', 'Act'), 'att': ('Attempt', 'Act'), 'abort': ('Attempt',), 'retry': ('Attempt',), 'commit': ('Attempt', 'Act'),
             'ready': ('Attempt', 'Agent'), 'yes': ('Attempt', 'Agent'), 'no': ('Attempt', 'Agent')}

    def __init__(self, decl, acts):
        self.decl, self.acts = decl, acts

    def args(self, ts, types, out):
        for a, ty in zip(ts, types):
            self.walk(a, ty, out)

    def walk(self, t, ty, out):
        if t[0] == 'v':
            if ty == 'Agent':
                out.add(t[1])
        elif t[0] == 'f':
            if ty == 'Attempt' and t[1] == 'e':
                self.args(t[2], ('Agent', 'Number', 'Number'), out)
            elif ty == 'Message' and t[1] in self.TERMS:
                self.args(t[2], self.TERMS[t[1]], out)
            elif ty == 'Act' and t[1] in self.acts:
                self.args(t[2], ['Agent' if ag else 'Any' for ag in self.acts[t[1]]['agent']], out)
            elif ty == 'Keys' and t[1] == 'keys':
                self.args(t[2], ['Agent'] * len(t[2]), out)
            elif ty == 'Volition' and t[1] == 'vol':
                self.args(t[2][1][2], ['Agent'] * len(t[2][1][2]), out)
                for a in t[2][2][2]:
                    a = a[2][0] if a[1] == 'not' else a
                    self.atom(a[1], a[2], out)

    def atom(self, pred, ts, out):
        d = self.decl.get(pred)
        if d is None:
            return
        if ts:
            self.walk(ts[0], 'Agent', out)
            ts = ts[1:]
        self.args(ts, d['types'], out)

    def agents(self, imp):
        """The variables over agents of an implication."""
        out = set(imp['guards'])
        for l in imp['head'] + imp['body']:
            self.atom(l[2], l[3], out)
        return out


# ---- the conditions

def one_term(ts, us, instance):
    """With instance, the terms ts are the terms us with a term for each anonymous variable of us, for each value of the
    variables of the implication.  Without it, ts and us have a common instance, the variables of the two taken apart."""
    th, fresh = {}, [0]

    def name(t, side):
        if t == ('_',):
            fresh[0] += 1
            return ('v', ('_', fresh[0]))
        return ('v', (side, t[1])) if t[0] == 'v' else ('f', t[1], tuple(name(a, side) for a in t[2])) if t[0] == 'f' else t

    def walk(t):
        while t[0] == 'v' and t[1] in th:
            t = th[t[1]]
        return t

    def go(a, b):
        a, b = walk(a), walk(b)
        if a == b:
            return True
        if b[0] == 'v' and (not instance or b[1][0] == '_'):
            th[b[1]] = a
            return True
        if a[0] == 'v' and not instance:
            th[a[1]] = b
            return True
        return a[0] == b[0] == 'f' and a[1] == b[1] and len(a[2]) == len(b[2]) and all(map(go, a[2], b[2]))
    if instance and (not ts or ts[0] != us[0]):
        return False
    side = ('t', 't') if instance else ('t', 'u')              # a variable of the body is the variable of the head of its name
    return len(ts) == len(us) and all(go(name(t, side[0]), name(u, side[1])) for t, u in zip(ts, us))


def check(decl, acts, imp, types):
    faults = []
    f = lambda s: faults.append(s)
    H, B, Q = imp['head'], imp['body'], imp['guards']
    every = H + B
    for l in every:
        d = decl.get(l[2])
        if d is None:
            if l[2] != 'undertake':
                f('%s is not declared' % l[2])
        elif len(l[3]) != len(d['types']) + 1:
            f('%s has %d arguments, and its declaration %d' % (show(l), len(l[3]), len(d['types']) + 1))
    if faults:
        return faults, None
    prim = lambda l: l[2] == 'undertake' or decl[l[2]]['kind'] == 'primitive'
    mods = lambda l: {'persistent'} if l[2] == 'undertake' else decl[l[2]]['mods']
    for l in every:
        if l[3][0][0] != 'v':
            f('the agent of %s is no variable' % show(l))
    if faults:
        return faults, None
    agents = {l[3][0][1] for l in every}
    at = lambda l: l[3][0][1]
    if any(not set(Q) <= agents for _ in [0]):
        f('a guard is no agent of the implication')
    inbody = set(variables(B))
    created = {x for x in agents if Q and x not in Q and x not in inbody}
    if any(wild(l) for l in H if not l[1]):
        f('an atom of the head has the anonymous variable')
    # W1
    for l in H:
        if not prim(l):
            f('W1: %s in the head is not of a primitive predicate' % show(l))
        if 'reflexive' in mods(l) and len(l[3]) == 2 and l[3][0] == l[3][1]:
            f('W1: %s of a reflexive predicate' % show(l))
        if l[1] and 'persistent' in mods(l):
            f('W1: the head removes %s, which is persistent' % show(l))
    # W2
    for l in H:
        if l[1] and not wild(l) and ('l', False, l[2], l[3]) not in B:
            f('W2: the head removes %s, which the body does not require' % show(l))
    # W3
    for l in H:
        if not l[1] and 'functional' in mods(l) and prim(l):
            if any(m is not l and not m[1] and m[2] == l[2] and m[3][0] == l[3][0] for m in H):
                f('W3: two head atoms of %s at %s' % (l[2], show(l[3][0])))
            if l[3][0][1] not in created and not any(b[1] and b[2] == l[2] and b[3][:-1] == l[3][:-1] and b[3][-1] == ('_',) for b in B + H):
                f('W3: neither the body nor the head has that no %s holds' % show(('l', False, l[2], l[3][:-1] + [('_',)])))
    for n, l in enumerate(H):
        for m in H[:n]:
            if 'counted' in mods(l) and l[1:3] == m[1:3] and l[3][0] == m[3][0] and one_term(l[3][1:-1], m[3][1:-1], False):
                f('W3: two literals of %s at %s that may be of one count' % (l[2], show(l[3][0])))
    # W4
    for l in every:
        if l[2] in decl and decl[l[2]]['kind'] == 'computable' and wild(l):
            f('W4: %s is computable and has the anonymous variable' % show(l))
        if l[2] in decl and decl[l[2]]['kind'] == 'derived':
            d = decl[l[2]]
            given = set(variables([b for b in d['body'] if prim(b)]))
            if any(a == ('_',) and v[1] not in given for a, v in zip(l[3], d['head'][3])):
                f('W4: %s is derived and has the anonymous variable for an argument that is in no primitive atom of the clause' % show(l))
    # W5
    if not Q:
        for x in sorted(agents - {l[3][0][1] for l in H}):
            f('W5: no guard, and %s has no literal in the head' % x)
        adds = [l for l in H if not l[1]]
        if not any(b[1] and b[2] == l[2] and prim(b) and one_term(l[3], b[3], True) for l in adds for b in B) and not any(
                l[1] and ('l', False, l[2], l[3]) in B and not (wild(l) and mods(l) & {'reflexive', 'counted'}) and not any(a[2] == l[2] and a[3][0] == l[3][0] and one_term(l[3][1:], a[3][1:], False) for a in adds) for l in H):
            f('W5: no guard, and the act may change no local state')
    # W7
    universal = set(variables(H)) | inbody | set(Q)
    over, intro = types.agents(imp), imp['rule'] == 'Meet'          # Meet is the one introductory implication of the printed contract

    def given(x):
        g = set()
        for l in B:
            if not l[1] and prim(l) and at(l) == x:
                g |= set(variables(l))
        if x in Q:
            g |= {v for v in variables(H) if v not in over or v in created or intro and v in agents}
        grew = True
        while grew:
            grew = False
            for l in B:
                if not l[1] and not prim(l) and 'functional' in mods(l) and at(l) == x:
                    val, rest = l[3][-1], l[3][1:-1]
                    if set(variables(rest)) <= g and not set(variables(val)) <= g and not set(variables(val)) & over:
                        g |= set(variables(val))
                        grew = True
        return g
    inits = [x for x in sorted(agents) if universal - {x} <= given(x)]
    if not inits:
        x = Q[0] if Q else sorted(agents)[0]
        f('W7: no initiator; %s does not give %s' % (x, ', '.join(sorted(universal - {x} - given(x)))))
    elif Q and not set(inits) & set(Q):
        f('W7: no initiator is a guard')
    # W8
    primbody = set(variables([l for l in B if not l[1] and prim(l)]))
    for l in H:
        for v in variables(l):
            if v in over and v not in agents and v not in primbody:
                f('W8: %s in %s is no agent of the implication and occurs in no primitive body atom' % (v, show(l)))
    # W9
    edges = {x: set() for x in agents}
    for l in B:
        if not l[1] and prim(l):
            for v in variables(l[3][1:]):
                if v in agents and v != at(l):
                    edges[at(l)].add(v)
                    edges[v].add(at(l))
    comps, seen = [], set()
    for x in sorted(agents):
        if x not in seen:
            comp, todo = set(), [x]
            while todo:
                y = todo.pop()
                if y not in comp:
                    comp.add(y)
                    todo += edges[y]
            seen |= comp
            comps.append(comp)
    if len(comps) > 1 and not all(c & (set(Q) | created) for c in comps):
        f('W9: a component of the graph has no guard and no agent that the implication creates')
    # C4
    for l in H:
        if l[2] == 'undertake' and imp['rule'] != 'Undertake' and (not Q or l[3][0][1] in Q):
            f('C4: %s, of a guard or in an implication with no guard' % show(l))
        if l[2] == 'person':
            f('C4: the head has an atom of person')
    # the kind
    kind = None
    if len(agents - created) == 1:
        kind = 'local'
    elif len(agents) == 2 and not Q and len(H) == 2 and len(B) == 1 and not B[0][1] and B[0][2] == 'send' \
            and ('l', True, 'send', B[0][3]) in H and ('l', False, 'rec', [B[0][3][2], B[0][3][1]]) in H:
        kind = 'communication'
    elif len(agents) == 2 and set(Q) == agents and len(B) == 2 and all(not l[1] and l[2] == 'person' for l in B) \
            and {l[3][0][1] for l in B} == agents and all(not l[1] and (agents - {l[3][0][1]}) <= set(variables(l[3][1:])) for l in H):
        kind = 'meeting'
    else:
        f('not local, no communication and no meeting: its agents are %s' % ', '.join(sorted(agents)))
    return faults, kind


def clause(decl, name):
    """The faults of the clause of a derived predicate, by Definition "Predicates and types"."""
    faults, d = [], decl[name]
    f = lambda s: faults.append('the clause of %s: %s' % (name, s))
    args = d['head'][3]
    if d['head'][1] or d['head'][2] != name or len(args) != len(d['types']) + 1 or any(a[0] != 'v' for a in args) or len({a[1] for a in args}) != len(args):
        f('its head is not an atom of the predicate with different variables')
        return faults
    prims = []
    for l in d['body']:
        b = decl.get(l[2])
        if b is None or b['kind'] == 'derived' or l[1]:
            f('%s is not an atom of a primitive or computable predicate' % show(l))
        elif len(l[3]) != len(b['types']) + 1:
            f('%s has %d arguments, and its declaration %d' % (show(l), len(l[3]), len(b['types']) + 1))
        elif l[3][0] != args[0]:
            f('%s is not at the agent of the clause' % show(l))
        elif b['kind'] == 'primitive':
            prims.append(l)
        elif wild(l):
            f('%s is computable and has the anonymous variable' % show(l))
    for v in variables(d['body']):
        if ('v', v) not in args and v not in variables(prims):
            f('%s is in no primitive atom of it' % v)
    return faults


def answer_types(acts):
    """W6: the implications with a guard with a head variable, over no agent, that has no type; and those that have one of
    a type with a parameter, with the types."""
    untyped, param = [], []
    for name, a in acts.items():
        if not a['guarded']:
            continue
        over = {x for x, ag in zip(a['tvars'], a['agent']) if ag}
        vs = [v for v in dict.fromkeys(variables(a['source'])) if v not in over]
        untyped += ['%s: W6: %s has no type' % (name, v) for v in vs if v not in a['types']]
        ps = ['%s, %s' % (v, a['types'][v]) for v in vs if re.search(r'[A-Z][a-z]', a['types'].get(v, ''))]
        if ps:
            param.append('%s: W6 is open: %s' % (name, '; '.join(ps)))
    return untyped, param


def main():
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    decl, acts, imps = read(sys.argv[1])
    types = Types(decl, acts)
    kinds, bad, guarded = {}, 0, 0
    for name in decl:
        for x in clause(decl, name) if decl[name]['kind'] == 'derived' else []:
            print(x)
            bad += 1
    for imp in imps:
        faults, kind = check(decl, acts, imp, types)
        kinds[kind] = kinds.get(kind, 0) + 1
        guarded += bool(imp['guards'])
        bad += bool(faults)
        for x in faults:
            print('line %d, %s: %s' % (imp['line'], imp['name'], x))
    untyped, param = answer_types(acts)
    for x in untyped + param:
        print(x)
    bad += len(untyped)
    print('%d implications: %d local, %d communication, %d meeting, %d with a guard; %d mapped, W6 open for %d; %d with a fault' % (
        len(imps), kinds.get('local', 0), kinds.get('communication', 0), kinds.get('meeting', 0), guarded, len(acts), len(param), bad))
    sys.exit(1 if bad else 0)


if __name__ == '__main__':
    main()
