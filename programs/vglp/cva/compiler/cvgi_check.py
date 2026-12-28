#!/usr/bin/env python3
"""cvgi_check.py FILE --- is each implication that cvgi.py printed a communicating volition-guarded implication?

The paper: EShapiro2/IVMAT, Section 2, Definition "Communicating Volition-Guarded Implications": a well-formed
implication of the Calculus that is local, a communication or a meeting.  Well-formed is by Definition "Syntax" of the
Calculus (EShapiro2/GCC-Grassroots-Contracts-Calculus, sections/01b-contract-object.tex), W1 to W9, with W7 as
docs/marked-changes-99-2026-12-28.md there has it, and with the repair on which the paper rests: a functional computable
atom gives no agent.

The program reads FILE as cvgi.py prints it, and tests of each implication: that each of its predicates is declared,
with its number of arguments; that the anonymous variable is in the body only; W1 to W5 and W7 to W9; C1 and C4; the
negative literal with a computable condition, as Section 2 of the paper has it; and that the implication is local, a
communication or a meeting.  W6 is of the types of the variables, which FILE does not have: it holds of a printed
implication with a guard if it holds of the implication that was mapped.  The program prints each fault, and the counts.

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
    if s.startswith('no ') and ': ' in s and ' with ' in s:
        names, rest = s[3:].split(': ', 1)
        atom, conds = rest.split(' with ', 1)
        return ('no', [x.strip() for x in names.split(',')], literal(atom), [literal(c) for c in conds.split(' and ')])
    neg = s.startswith('~')
    t = term(s[1:] if neg else s)
    assert t[0] == 'f', 'not a literal: ' + s
    return ('l', neg, t[1], t[2])


def read(path):
    """The declarations, the implications that were mapped, and the printed implications of FILE."""
    decl, acts, imps = {}, {}, []
    for n, line in enumerate(open(path, encoding='utf-8'), 1):
        line = line.rstrip('\n')
        if not line or line.startswith('Contract ') or line.startswith('Source '):
            continue
        if line.startswith('Declaration: '):
            m = re.fullmatch(r"Declaration: ((?:\w+ )*)(primitive|computable) predicate (\w+)\((.*?)\)(, with no agent)?(, its value first)?\.", line)
            assert m, 'line %d: %s' % (n, line)
            decl[m.group(3)] = dict(kind=m.group(2), mods=set(m.group(1).split()), types=[x for x in m.group(4).split(',') if x], agent=not m.group(5), first=bool(m.group(6)))
            continue
        if line.startswith('Implication '):
            m = re.fullmatch(r"Implication (\w+): (.*); t\((.*?)\); voters (.*?); recipients (.*?)\.", line)
            assert m, 'line %d: %s' % (n, line)
            tv = [x.split(':') for x in m.group(3).split(',')]
            acts[m.group(1)] = dict(name=m.group(2), tvars=[x[0] for x in tv], agent=[len(x) > 1 for x in tv],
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
    if t[0] == 'l':
        return ('~' if t[1] else '') + '%s(%s)' % (t[2], ','.join(show(a) for a in t[3]))
    return 'no %s: %s with %s' % (','.join(t[1]), show(t[2]), ' and '.join(show(c) for c in t[3]))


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
    elif t[0] == 'no':
        variables(t[2], out)
        variables(t[3], out)
    return out


def wild(t):
    if isinstance(t, list):
        return any(wild(a) for a in t)
    return t[0] == '_' or t[0] == 'f' and wild(t[2]) or t[0] == 'l' and wild(t[3])


# ---- which variables are over agents

class Types:
    MESSAGE = {'att': ('Attempt', 'Name', 'Tuple'), 'yes': ('Attempt', 'Name', 'Tuple', 'Agent'), 'no': ('Attempt', 'Name', 'Tuple', 'Agent'), 'unwilling': ('Attempt', 'Agent'),
               'wound': ('Attempt', 'Agent'), 'retract': ('Attempt', 'Agent'), 'abort': ('Attempt',), 'commit': ('Attempt', 'Name', 'Tuple')}

    def __init__(self, decl, acts):
        self.decl, self.acts = decl, acts

    def args(self, ts, types, out):
        name = None
        for a, ty in zip(ts, types):
            if ty == 'Name':
                name = a[1] if a[0] == 'c' else None
            self.walk(a, ty, out, name)

    def walk(self, t, ty, out, name=None):
        if t[0] == 'v':
            if ty == 'Agent':
                out.add(t[1])
        elif t[0] == 'f':
            if ty == 'Attempt' and t[1] == 'r':
                self.walk(t[2][0], 'Agent', out)
            elif ty == 'Message' and t[1] in self.MESSAGE:
                self.args(t[2], self.MESSAGE[t[1]], out)
            elif ty == 'Tuple' and name in self.acts:
                for a, ag in zip(t[2], self.acts[name]['agent']):
                    self.walk(a, 'Agent' if ag else 'Any', out)
            elif ty == 'Volition' and t[1] == 'vol':
                for a in t[2][0][2]:
                    self.walk(a, 'Agent', out)
                for a in t[2][1][2]:
                    a = a[2][0] if a[1] == 'not' else a
                    self.atom(a[1], a[2], out)

    def atom(self, pred, ts, out):
        d = self.decl.get(pred)
        if d is None:
            return
        if d['agent'] and ts:
            self.walk(ts[0], 'Agent', out)
            ts = ts[1:]
        self.args(ts, d['types'], out)

    def agents(self, imp):
        """The variables over agents of an implication."""
        out = set(imp['guards'])
        for l in imp['head'] + imp['body']:
            for m in ([l[2]] + l[3] if l[0] == 'no' else [l]):
                self.atom(m[2], m[3], out)
        return out


# ---- the conditions

def check(decl, acts, imp, types):
    faults = []
    f = lambda s: faults.append(s)
    H, B, Q = imp['head'], imp['body'], imp['guards']
    plain = [l for l in B if l[0] == 'l']
    nos = [l for l in B if l[0] == 'no']
    if any(l[0] != 'l' for l in H):
        f('the head has a literal with a condition')
        return faults, None
    every = H + plain + [l[2] for l in nos] + [c for l in nos for c in l[3]]
    for l in every:
        d = decl.get(l[2])
        if d is None:
            if l[2] != 'undertake':
                f('%s is not declared' % l[2])
        elif len(l[3]) != len(d['types']) + d['agent']:
            f('%s has %d arguments, and its declaration %d' % (show(l), len(l[3]), len(d['types']) + d['agent']))
    if faults:
        return faults, None
    prim = lambda l: l[2] == 'undertake' or decl[l[2]]['kind'] == 'primitive'
    mods = lambda l: {'persistent'} if l[2] == 'undertake' else decl[l[2]]['mods']
    has_agent = lambda l: l[2] == 'undertake' or decl[l[2]]['agent']
    for l in every:
        if has_agent(l) and l[3][0][0] != 'v':
            f('the agent of %s is no variable' % show(l))
    if faults:
        return faults, None
    agents = {l[3][0][1] for l in every if has_agent(l)}
    one = sorted(agents)[0] if len(agents) == 1 else None
    at = lambda l: l[3][0][1] if has_agent(l) else one              # a computation with no agent is of the one agent of a local implication
    if any(not set(Q) <= agents for _ in [0]):
        f('a guard is no agent of the implication')
    inbody = set(variables(plain)) | set(variables(nos))
    created = {x for x in agents if Q and x not in Q and x not in inbody}
    if wild(H):
        f('the head has the anonymous variable')
    # W1
    for l in H:
        if not prim(l):
            f('W1: %s in the head is computable' % show(l))
        if 'reflexive' in mods(l) and len(l[3]) == 2 and l[3][0] == l[3][1]:
            f('W1: %s of a reflexive predicate' % show(l))
        if l[1] and 'persistent' in mods(l):
            f('W1: the head removes %s, which is persistent' % show(l))
    # W2
    for l in H:
        if l[1] and ('l', False, l[2], l[3]) not in plain:
            f('W2: the head removes %s, which the body does not require' % show(l))
    # W3
    for l in H:
        if not l[1] and 'functional' in mods(l) and prim(l):
            if any(m is not l and not m[1] and m[2] == l[2] and m[3][0] == l[3][0] for m in H):
                f('W3: two head atoms of %s at %s' % (l[2], show(l[3][0])))
            if l[3][0][1] not in created and not any(b[1] and b[2] == l[2] and b[3][:-1] == l[3][:-1] and b[3][-1] == ('_',) for b in plain):
                f('W3: the body does not require that no %s holds' % show(('l', False, l[2], l[3][:-1] + [('_',)])))
    # W4
    for l in every:
        if not prim(l) and wild(l):
            f('W4: %s is computable and has the anonymous variable' % show(l))
    # W5
    if not Q:
        for x in sorted(agents - {l[3][0][1] for l in H}):
            f('W5: no guard, and %s has no literal in the head' % x)
    # the negative literal with a computable condition
    named = set()
    for l in nos:
        if not prim(l[2]) or l[2][1]:
            f('%s: its atom is not a primitive atom' % show(l))
        for c in l[3]:
            if prim(c) or c[1]:
                f('%s: its condition is not a computable atom' % show(l))
        for v in l[1]:
            if v not in variables(l[2]):
                f('%s: %s does not occur in its atom' % (show(l), v))
            if v in variables(H) or v in variables(plain) or any(v in variables(m) for m in nos if m is not l):
                f('%s: %s occurs in another literal' % (show(l), v))
            named.add(v)
    # W7
    universal = (set(variables(H)) | inbody | set(Q)) - named
    over, intro = types.agents(imp), imp['rule'] == 'Meet'          # Meet is the one introductory implication of the printed contract

    def given(x):
        g = set()
        for l in plain:
            if not l[1] and prim(l) and at(l) == x:
                g |= set(variables(l))
        if x in Q:
            g |= {v for v in variables(H) if v not in over or v in created or intro and v in agents}
        grew = True
        while grew:
            grew = False
            for l in plain:
                if not l[1] and not prim(l) and 'functional' in mods(l) and (at(l) == x or not has_agent(l)):
                    ts = l[3][1:] if has_agent(l) else l[3]
                    val, rest = (ts[0], ts[1:]) if decl[l[2]]['first'] else (ts[-1], ts[:-1])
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
    primbody = set(variables([l for l in plain if not l[1] and prim(l)]))
    for l in H:
        for v in variables(l):
            if v in over and v not in agents and v not in primbody:
                f('W8: %s in %s is no agent of the implication and occurs in no primitive body atom' % (v, show(l)))
    # W9
    edges = {x: set() for x in agents}
    for l in plain:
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
    elif len(agents) == 2 and not Q and len(H) == 2 and len(B) == 1 and B[0][0] == 'l' and not B[0][1] and B[0][2] == 'send' \
            and ('l', True, 'send', B[0][3]) in H and ('l', False, 'rec', [B[0][3][2], B[0][3][1]]) in H:
        kind = 'communication'
    elif len(agents) == 2 and set(Q) == agents and len(B) == 2 and all(l[0] == 'l' and not l[1] and l[2] == 'person' for l in B) \
            and {l[3][0][1] for l in B} == agents and all(not l[1] and (agents - {l[3][0][1]}) <= set(variables(l[3][1:])) for l in H):
        kind = 'meeting'
    else:
        f('not local, no communication and no meeting: its agents are %s' % ', '.join(sorted(agents)))
    return faults, kind


def main():
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    decl, acts, imps = read(sys.argv[1])
    types = Types(decl, acts)
    kinds, bad, guarded = {}, 0, 0
    for imp in imps:
        faults, kind = check(decl, acts, imp, types)
        kinds[kind] = kinds.get(kind, 0) + 1
        guarded += bool(imp['guards'])
        bad += bool(faults)
        for x in faults:
            print('line %d, %s: %s' % (imp['line'], imp['name'], x))
    print('%d implications: %d local, %d communication, %d meeting; %d with a fault; W6 not tested, of %d with a guard' % (
        len(imps), kinds.get('local', 0), kinds.get('communication', 0), kinds.get('meeting', 0), bad, guarded))
    sys.exit(1 if bad else 0)


if __name__ == '__main__':
    main()
