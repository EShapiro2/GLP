#!/usr/bin/env python3
"""syntax.py [NAME ...] --- the verdict of the Calculus on each contract: syntactically grassroots, or the conditions of
Definitions Well-formed implication and Well-formed contract (the Calculus, Section 3.1) that its implications fail.  Run from the top of a tree of the tools, after
tools/gcsas.py (sas/, sasx/, origins/); calculus/tools/spheres.py --tree D writes one for each sphere.

    python3 tools/syntax.py            every contract of gr/, a line each, and the count
    python3 tools/syntax.py NAME ...   the contracts named

The implications of a contract are its expanded schemas (sasx/, the full text: Definition Full text), each with its
origin, the act of origins/ that gcsas.py writes.  The checks, by the names of the paper:

    W1 Head        each head literal is of a primitive predicate; no x:phi(x) of a reflexive phi; no deletion of a
                   persistent predicate ('Persistent: ...' of the Logic pragmas)
    W2 Deletion    the body has x:s for each literal ~x:s of the head
    W3 Functional  for a head atom x:phi(t..., v) of a functional phi ('Functional: ...'), no other atom of phi at x in
                   the head, and ~x:phi(t..., _) in the body or the head if the implication does not create x; and no two
                   head atoms, or negations of two, of a counted phi at one agent that may be of one count
    W4 Computable  no computable atom has an anonymous variable, and a defined atom, 'x points beyond y if x points to z
                   and x is further from z than from y' of the Logic pragmas, has one only in a place that a primitive
                   atom of its clause has (the Calculus at 75ecfe1; Udi, 2026-12-28 20:28 UTC)
    W5 No guard    with no guard, each agent has a literal in the head, and the act changes a local state: the head has an
                   atom x:s with not x:s' in the body, s an instance of s', or it has no longer x:s with x:s in the body
                   and no atom at x that has a common instance with s; in this case s has no anonymous variable if its
                   predicate is reflexive or counted (the Calculus at 7055551; Udi, 2026-12-29 21:57 UTC, file 113)
    W6 Guard       with a guard, no variable of the head is of a recursive type, as 'Seals a list of signatures' of the names line
    W7 Initiator   an agent x, in Q if Q is not empty, such that each other universally quantified variable is given by
                   x, given defined inductively: a variable of a primitive body atom of x; x in Q, a variable of the head
                   that is not an agent variable, or that the implication creates, or that is an agent, as x is, of an
                   introductory implication that the implication is or augments; and the last argument of a functional computable body
                   atom of x whose other variables are given by x
    Q              each guard is an agent of the implication, the agent of one of its literals
    W8 Provenance  each agent variable of a head atom is an agent or occurs in a primitive body atom
    W9 Volition    the graph of the agents, u to v where v occurs in a primitive body atom of u, is connected, or each of
                   its components has a guard or an agent that the implication creates
    C1             the head of each implication has only predicates of the contract, and those that the contract does not
                   declare are of literals of the head of an implication of a supercontract, with a term in place of each
                   variable, none with an anonymous one, that the implication augments; two variables over agents that
                   have one term, or terms possibly one in the implication, are possibly one (the Calculus at c7c4ab46;
                   head_of_super)
    C2             it declares person and k = 0, or it does not and k >= 1; the tools read a contract with a first
                   line as k >= 1, and one with none (Identity) as declaring person
    C3             if an implication or its origin is introductory, the implication is its origin; the implications whose
                   origins have one contract and one name, a named act, have the same agents and the same pairs of
                   names possibly one, create the same agents, and each has every variable of their heads
                   (named_faults; the Calculus at 64788e3b); the names of the
                   predicates that the contract declares and of those of its supercontracts are distinct (name_faults)
    Union          each phrase is declared alike in the contract and in each contract of its first line (kind_faults)
    C4             no head has a literal of person; a head atom x:undertake(t) is in an implication with guards, x is
                   neither a guard nor possibly one with a guard, and t is of the type contract (the Calculus at f0fa5f1;
                   possibly one: Lean Paper T2, 2026-12-30 01:24 UTC)
    R5             an agent that undertakes by an act it neither guards nor is created by is not a person

A contract of which these hold is well-formed.  It is syntactically grassroots if it or one of its supercontracts has an
introductory implication (the Calculus at 95d3e0f, Section 2.1; Udi 2026-12-20 20:35 UTC, for his retrospective
approval).  Its supercontracts are those its first line names as 'N is a subcontract of A.', theirs, and those of each
contract it inherits from (Definition Full text, item 5).

Read as the paper's Section 5.3 has the implemented language: a role in place of a guard, 'deciders(Wendy)', guards for
the agent it names; a guard that is a ward is a guard; 'no one' in a place of an effect, an argument '_' of a head
literal, ends a fact for every agent, and W2 and W8 are not read of it.  The computable predicates are those of numbers
and those that 'Computable:' names; of them sum, product and those that 'Functional:' names are functional, the value
last.  A text of the owners of today may have a fact of numbers with no agent and its value first.  A primitive body atom of x is a body atom x:s, and x occurs in it.  The agent variables of an
implication are its agents, the names that are the agent of a literal of some implication of the contract, and the
names of a kind of agent in the names line.
"""
import os, re, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, 'tools')
import names as NM
import gcsas
import toglp
import nameslines

NUM = {'le', 'ge', 'gt', 'lt', 'eq', 'ne', 'sum', 'product', 'difference', 'today', 'author'}    # numbers and constraints, computable (supplied.py)
WILDS = ('_', gcsas.WILD)


def pragma_phrases(w, n, word):
    """The phrases of n, each with its predicate, that a pragma 'Functional: s, ...' or 'Persistent: s, ...' of n or of
    a contract it is written from names (the Calculus, Section 2.2)."""
    out = set()
    lex = w.lexicon(n)
    norm = lambda t: re.sub(r'[ ,]+', ' ', t).strip()
    for c in gcsas.order([n], w):
        p = os.path.join('gr', NM.file_of(c) + '.txt')
        if not os.path.exists(p):
            continue
        for l in open(p, encoding='utf-8'):
            if l.startswith(word + ': '):
                for t in re.split(r'; |, (?!for [a-z](?:[;,.]|$))(?=[a-z])', l[len(word) + 2:].rstrip().rstrip('.')):
                    out |= {(tt, pr) for tt, pr, a in lex.basic if norm(tt) == norm(t)}
    return out


def pragma_preds(w, n, word):
    return {p for t, p in pragma_phrases(w, n, word)}


def is_var(x):
    return re.fullmatch(gcsas.NAME, x) is not None and x not in WILDS


def VS(l):
    """The variables of a literal, those inside a compound term, 'bond(Day)', among them."""
    return {x for a in l[2] for x in re.findall(r"(?<![A-Za-z0-9_'])[A-Z][A-Za-z0-9]*", a) if is_var(x)}


FUNCTIONAL = {'today', 'sum', 'product', 'difference'}    # computable and functional: the value, the first argument as the tools write it


def agent_kinds(n, w):
    """The order of the kinds that the contracts of n define, 'An *organisation* is a ward ...', with nameslines.BASE: a
    kind under party is a type of agents."""
    ns = gcsas.order([n], w) + sorted(gcsas.all_supers(w, n))
    return nameslines.order_of(l for c in dict.fromkeys(ns) for l in gcsas.get('gr', c) if '*' in l)


def names_of(n, acts, w):
    """The kinds of each name of the names line of n, the names of agents, and the constants: a name with no kind in the
    names lines that is no agent is a constant the contract names, as the role Arbiter or the currency Dollar, as
    toglp.py writes the term (val(C)).  A name is an agent by its type, whether or not it holds an atom or guards an
    act (ChatGPT's review of 2026-12-30, item 4)."""
    values, _, kinds = toglp.values_of(n, set(), set(), set())
    ag = toglp.agents_of(acts, values)
    ak = {'person'} | {k for x in ag for k in kinds.get(x, ())}
    up = agent_kinds(n, w)
    ag = ag | {x for x, ks in kinds.items() if ks & ak or any(nameslines.under(k, 'party', up) for k in ks)}
    return kinds, ag, {a.lstrip('*#') for e in acts for l in e['head'] + e['body'] for a in l[2]
                       if re.fullmatch(gcsas.NAME, a.lstrip('*#')) and a.lstrip('*#') not in kinds and a.lstrip('*#') not in ag}


def check(n, w):
    lex = w.lexicon(n)
    comp = lex.env_preds() | lex.env_preds('fn') | NUM
    refl = lex.refl_preds()
    der = lex.der_clauses()
    said = {k: pragma_phrases(w, n, k) for k in ('Reflexive', 'Persistent', 'Functional', 'Counted', 'Computable')}
    func, pers, cntd = ({p for t, p in said[k]} for k in ('Functional', 'Persistent', 'Counted'))
    own = {p for t, p, a in lex.basic} | {p for t, p, a in lex.roles} | {'person'}
    acts = acts_of(n)
    kinds, ag, consts = names_of(n, acts, w)
    vs = lambda l: VS(l) - consts
    star = lambda ls: [(l[0], l[1], tuple(x.lstrip('*') for x in l[2])) for l in ls]     # '*Sum', a number of notes, is the variable Sum
    for e in acts:
        e['counts'] = [l for l in e['head'] if l[2] and l[2][-1][:1] == '*']     # the head literals of a counted predicate, its number last
        e['head'], e['body'] = star(e['head']), star(e['body'])
    # the agent variables: the names that are the agent of a literal, and each name of a kind of agent in the names line,
    # as Frank of Trading Company:1, the issuer of the coins and the agent of no literal (GO T20 and IVMAT T3, 2026-12-28)
    agentnames = {l[2][0] for e in acts for l in e['head'] + e['body'] if l[2] and (l[1] not in comp or gcsas.number_of_agent(l)) and is_var(l[2][0])} | {x for x in ag if is_var(x)}
    faults = atom_faults(lex.basic, said) + clause_faults(der, comp) + name_faults(n, w) + kind_faults(n, w) + named_faults(acts, consts) + twice_faults(acts, consts, kinds)
    mine = declares(n, w)
    intro = []
    for e in acts:
        lab = '%s %s' % (e['label'], e['name'])
        H, B = e['head'], e['body']
        counts = e['counts']
        Q = []
        for g in e['guards']:
            m = re.match(r'^\w+\((\w+)[,)]', g)          # a role in place of a guard, 'deciders(Wendy)' or 'deciders(Wendy,-Bob)', guards for the agent it names
            Q.append(m.group(1) if m else g)
        for l in H + B:          # a term is a variable, a constant or a compound term (Definition Syntax): '<D', fewer than D persons, is none
            if any(re.match(r'[<>]', x) for x in l[2]):
                faults.append('%s: Syntax, %s(%s) counts atoms, and no literal does' % (lab, l[1], ','.join(l[2])))
        prim = lambda l: l[1] not in comp and l[1] not in der
        agents = {l[2][0] for l in H + B if l[2] and is_var(l[2][0]) and (prim(l) or gcsas.number_of_agent(l) or l[1] not in NUM and l[2][0] in agentnames)} | set(Q)     # x of each literal x:s, s primitive or computable (Definition Syntax); a computable atom whose first argument is no agent, as one of numbers or of a deal, is of the initiator (given_by)
        created = {x for x in agents if Q and x not in Q and not any(x in VS(l) for l in B)}
        bpos = [l for l in B if not l[0] and prim(l)]          # primitive body atoms
        allvars = {x for l in H + B for x in vs(l)} | set(Q)
        fcomp = func & comp           # 'Functional:' of a computable phrase: a functional computable predicate, its value last (the Calculus at 218883b)
        fnc = FUNCTIONAL | lex.env_preds('fn') | fcomp
        value = lambda l: (l[2][-1:], l[2][:-1]) if l[1] == 'today' or l[1] in fcomp or gcsas.number_of_agent(l) else (l[2][:1], l[2][1:])     # the tools write the value first, 'n is m plus k = sum(n,m,k)' (gcsas.py ARITH), 'Functions: n is the root of m', and today(x,t) last
        # W1
        for l in H:
            if l[1] in comp:
                faults.append('%s: W1, %s is computable' % (lab, l[1]))
            if l[1] in der:
                faults.append('%s: W1, %s is defined' % (lab, l[1]))
            if l[1] in refl and len(l[2]) == 2 and l[2][0] == l[2][1]:
                faults.append('%s: W1, %s(%s) of a reflexive predicate' % (lab, l[1], ','.join(l[2])))
            if l[0] and l[1] in pers:
                faults.append('%s: W1, deletes %s, which is persistent' % (lab, l[1]))
        # W2
        for l in H:
            if l[0] and not any(x in WILDS for x in l[2]) and (False, l[1], l[2]) not in B:
                faults.append('%s: W2, deletes %s(%s), which the body does not require' % (lab, l[1], ','.join(l[2])))
        # W3
        for l in H:
            if not l[0] and l[1] in func - comp:
                key = l[2][:-1]
                if any(m is not l and not m[0] and m[1] == l[1] and m[2][0] == l[2][0] for m in H):
                    faults.append('%s: W3, two head atoms of %s at %s' % (lab, l[1], l[2][0]))
                if l[2][0] not in created and not any(b[0] and b[1] == l[1] and b[2][:-1] == key and b[2][-1] in WILDS for b in B + H):
                    faults.append('%s: W3, neither the body nor the head has that no %s(%s, _) holds' % (lab, l[1], ','.join(key)))
        for i, l in enumerate(counts):
            for m in counts[:i]:
                if l[:2] == m[:2] and l[2][0] == m[2][0] and match(l[2][1:-1], m[2][1:-1], lambda x: is_var(x) and x not in consts, True):
                    faults.append('%s: W3, two %s of %s at %s that may be of one count: %s and %s' % (lab, 'negated atoms' if l[0] else 'head atoms', l[1], l[2][0], ','.join(m[2][1:]), ','.join(l[2][1:])))
        # W4 (the Calculus at 23b9990)
        for l in H + B:
            if l[1] in comp and any(a in WILDS for a in l[2]):
                faults.append('%s: W4, %s(%s) is computable and has an anonymous variable' % (lab, l[1], ','.join(l[2])))
            if l[1] in der:
                cp = {x for b in der[l[1]][1] if b[1] not in comp for x in cvars(b)}
                for a, x in zip(l[2], der[l[1]][0]):
                    if a in WILDS and x not in cp:
                        faults.append('%s: W4, %s(%s) has an anonymous variable for %s, which is in no primitive atom of its clause' % (lab, l[1], ','.join(l[2]), x))
        # Q: each guard is an agent of the implication (Definition Syntax: 'its guards are the set Q of agents of C')
        subj = {l[2][0] for l in H + B if l[2] and (prim(l) or gcsas.number_of_agent(l) or l[1] in fcomp or l[1] in der) and is_var(l[2][0])}
        for g in Q:
            if g not in subj:
                faults.append('%s: Q, the guard %s is the agent of no literal' % (lab, g))
        # W5
        if not Q:
            for x in agents:
                if not any(l[2] and l[2][0] == x for l in H):
                    faults.append('%s: W5, no guard, and %s has no literal in the head' % (lab, x))
            if not changes(H, B, prim, lambda x: is_var(x) and x not in consts, refl | cntd):
                faults.append('%s: W5, no guard, and the act may change no local state' % lab)
        # W6
        if Q:
            for x in sorted({x for l in H for x in vs(l)}):
                for k in sorted(k for k in kinds.get(x, ()) if k.startswith('list of ')):     # each other type of the contracts has neither recursion nor parameters, an answer type
                    faults.append('%s: W6, a guard, and %s of the head is a %s, a recursive type' % (lab, x, k))
        # W7
        def given(x):
            return given_by(x, Q, H, B, bpos, fnc, value, vs, agents, agents | agentnames, created)

        def missing(x):
            return sorted(y for y in allvars if y != x and y not in given(x))
        cands = Q if Q else sorted(agents)
        if cands and not any(not missing(x) for x in cands):
            faults.append('%s: W7, no initiator: %s' % (lab, '; '.join('%s is not given %s' % (x, ', '.join(missing(x))) for x in cands)))
        elif not cands:
            faults.append('%s: W7, no initiator: no agent' % lab)
        # W8
        bvars = {x for l in bpos for x in vs(l)}
        for l in H:
            for x in vs((l[0], l[1], l[2][1:])):
                if x in agentnames and x not in agents and x not in bvars:
                    faults.append('%s: W8, %s of a head atom is no agent and in no primitive body atom' % (lab, x))
        # W9
        adj = {x: set() for x in agents}
        for l in bpos:
            if l[2] and l[2][0] in adj:
                for y in vs((l[0], l[1], l[2][1:])):
                    if y in adj and y != l[2][0]:
                        adj[l[2][0]].add(y)
                        adj[y].add(l[2][0])
        seen, comps = set(), []
        for x in sorted(agents):
            if x not in seen:
                st, c = [x], set()
                while st:
                    y = st.pop()
                    if y not in c:
                        c.add(y)
                        st.extend(adj[y] - c)
                seen |= c
                comps.append(c)
        if len(comps) > 1:
            for c in comps:
                if not (c & set(Q)) and not (c & created):
                    faults.append('%s: W9, %s has no guard and no agent it creates' % (lab, ' and '.join(sorted(c))))
        # C1, C4, R5 (the Calculus, record item 283): a head atom p:undertake(t), persistent, in an implication with
        # guards; if p neither guards the act nor is created by it, p is not a person
        for l in H:
            if l[1] == 'person':
                faults.append('%s: C4, the head has person' % lab)
            elif l[1] == 'undertake':
                if l[0]:
                    faults.append('%s: W1, deletes undertake, which is persistent' % lab)
                if not Q:
                    faults.append('%s: C4, undertake in the head of an implication with no guards' % lab)
                p_ = l[2][0] if l[2] else None
                if p_ in [g for g in e['guards'] if not re.match(r'^\w+\(', g)]:     # the Calculus at f0fa5f1, C4: x not a guard, so a person undertakes only by an implied undertaking; a role, 'deciders(Wendy)', guards for those it lists, not for Wendy
                    faults.append('%s: C4, %s undertakes and guards the act' % (lab, p_))
                for g in one_with_guard(p_, e['guards'], e.get('same', [])):
                    faults.append('%s: C4, %s undertakes and is possibly one with the guard %s' % (lab, p_, g))
                t_ = l[2][1] if len(l[2]) > 1 else None
                if t_ is not None and 'contract' not in kinds.get(t_, ()):     # C4 and S1: t of the type contract
                    faults.append('%s: C4, %s of undertake is not of the type contract' % (lab, t_))
                if p_ not in Q and p_ not in created and 'person' in kinds.get(p_, ()):
                    faults.append('%s: R5, %s undertakes by an act it neither guards nor is created by, and is a person' % (lab, p_))
            elif l[1] not in own:
                faults.append('%s: C1, the head has %s, no predicate of the contract' % (lab, l[1]))
        foreign = [l for l in H if l[1] not in mine and l[1] in own and l[1] not in ('person', 'undertake')]
        if foreign and not head_of_super(n, w, e, foreign, agentnames):
            faults.append('%s: C1, the head has %s, and the act augments no act of a supercontract that has it' % (lab, ', '.join('%s(%s)' % (l[1], ','.join(l[2])) for l in foreign)))
        if is_introductory(e):
            intro.append(e)
        o = origin_of(e)
        if o is None:
            faults.append('%s: C3, the origin of the act is not found' % lab)
        elif not c3(e, o):
            faults.append('%s: C3, the act or its origin is introductory, and the act has additions' % lab)
    INTRO[n] = bool(intro)
    return list(dict.fromkeys(faults))


def one_with_guard(x, guards, same):
    """The guards that x is possibly one with, of the pairs same, each 'Alice=Carol' (C4).  A role, as 'deciders(Wendy)', is no name."""
    return [g for g in guards if g != x and any(set(p.split('=')) == {x, g} for p in same)]


def is_introductory(e):
    """The implication e is introductory: two agents, both guards, body x:person, y:person, head atoms only, each naming the other."""
    Q, H, B = e['guards'], e['head'], e['body']
    return len(Q) == 2 and Q[0] != Q[1] and not any('(' in g for g in Q) and set(B) == {(False, 'person', (x,)) for x in Q} and bool(H) \
        and all(not l[0] and l[2] and l[2][0] in Q and Q[1 - Q.index(l[2][0])] in VS((l[0], l[1], l[2][1:])) for l in H)


def c3(e, o):
    """C3: if the implication e or its origin o is introductory, e is o: its head, its body and its guards are the same sets."""
    return all(set(e[f]) == set(o[f]) for f in ('head', 'body', 'guards')) or not (is_introductory(e) or is_introductory(o))


def named_faults(acts, consts=frozenset()):
    """C3: the implications of a named act, those whose origins have one contract and one name, have the same agents and
    the same pairs of agents possibly one, create the same agents, and each has every variable of the head of each."""
    first, heads, out = {}, {}, []
    of = lambda e: re.fullmatch(r'(.*?):\d+ (.*?)(, sentence \d+)?', e.get('origin') or '')
    vs = lambda ls: {x for l in ls for x in VS(l)} - set(consts)
    for e in acts:
        if of(e):
            heads.setdefault(of(e).group(1, 2), set()).update(vs(e['head']))
    for e in acts:
        m = of(e)
        if not m:
            continue
        lack = sorted(heads[m.group(1, 2)] - vs(e['head'] + e['body']) - set(e['guards']))
        out += ['%s %s: C3, it does not have %s, which the head of another implication of %s has' % (e['label'], e['name'], ', '.join(lack), m.group(2))] if lack else []
        agents = {l[2][0].lstrip('*#') for l in e['head'] + e['body'] if l[2] and l[1] not in NUM} | set(e['guards'])
        have = {'agents': agents, 'pairs possibly one': set(e.get('same') or ()), 'created agents': made(e['guards'], e['head'], e['body'])}
        o = first.setdefault(m.group(1, 2), have)
        out += ['%s %s: C3, the implications of %s have other %s' % (e['label'], e['name'], m.group(2), k) for k in have if have[k] != o[k]]
    return out


def one_up_to_names(e, f, consts=frozenset(), kinds={}):
    """Whether the implications e and f are one up to the names of their variables: a map, one to one, of the variables
    of e to those of f, of one type by the names lines, carries the head, the body, the guards and the pairs possibly one
    of e to those of f."""
    lits = lambda e: {(s, bool(l[0]), l[1], tuple(l[2])) for s, ls in (('head', e['head']), ('body', e['body'])) for l in ls} | {('guard', False, '', (g,)) for g in e['guards']}
    words = lambda t: re.findall(r'\w+|\W', t)
    isv = lambda x: is_var(x) and x not in consts
    alike = lambda x, y: isv(x) and isv(y) and (not kinds.get(x) or not kinds.get(y) or bool(set(kinds[x]) & set(kinds[y])))
    pairs = lambda e, m: {frozenset(m.get(x, x) for x in p.split('=')) for p in e.get('same') or ()}
    ls, ks = sorted(lits(e), key=lambda l: (-len(l[3]), l)), lits(f)

    def go(i, m, left):
        if i == len(ls):
            return pairs(e, m) == pairs(f, {})
        for k in left:
            if k[:3] != ls[i][:3]:
                continue
            a, b, n = words(','.join(ls[i][3])), words(','.join(k[3])), dict(m)
            if len(a) == len(b) and all(alike(x, y) and n.setdefault(x, y) == y if isv(x) else x == y for x, y in zip(a, b)) and len(set(n.values())) == len(n) and go(i + 1, n, left - {k}):
                return True
        return False
    return len(ls) == len(ks) and go(0, {}, frozenset(ks))


def twice_faults(acts, consts=frozenset(), kinds={}):
    """C3: each implication of a contract has one name and one origin, so no two are one up to the names of their
    variables.  If one implication were of two named acts, its act would have two volitions (ChatGPT, pull request 363 of
    the audit, 2027-01-01 21:46 UTC, item 1)."""
    of, out = {}, []
    for e in acts:
        k = tuple(sorted((s, bool(l[0]), l[1], len(l[2])) for s, ls in (('head', e['head']), ('body', e['body'])) for l in {(bool(l[0]), l[1], tuple(l[2])) for l in ls})) + (len(set(e['guards'])),)
        out += ['%s %s: C3, it is one implication with %s %s, up to the names of the variables' % (e['label'], e['name'], f['label'], f['name']) for f in of.get(k, ()) if one_up_to_names(e, f, consts, kinds)]
        of.setdefault(k, []).append(e)
    return out


def acts_of(n):
    """The acts of n in sasx/, each with its origin, 'CLAUSE NAME', or 'CLAUSE NAME, sentence K', the line of origins/ in the same order that has its
    label and its name: two citations of one clause may have one name."""
    lines = [l.split(': ') for l in gcsas.get('origins', n)]
    acts = [e for e in toglp.schemas(n, agents=True) if e['kind'] == 'act']
    for e in acts:
        l = next((l for l in lines if l[0] == '%s %s' % (e['label'], e['name'])), None)
        e['origin'] = l and l[1]
        if l:
            lines.remove(l)
    return acts


ORIGINS = {}     # contract -> its acts (acts_of)


def origin_of(e):
    """The act e as the contract that it is of has it, whatever name e has; None if it is not found."""
    if not e['origin']:
        return None
    t = re.match(r'(.*?):\d+ ', e['origin']).group(1)
    if t not in ORIGINS:
        ORIGINS[t] = acts_of(t)
    xs = [x for x in ORIGINS[t] if x['origin'] == e['origin']]
    return xs[0] if len(xs) == 1 else None


INTRO = {}     # contract -> it has an introductory implication


def supercontracts(w, n, seen=None):
    """The supercontracts of n: those its first line names as 'N is a subcontract of A.', theirs, and those of each
    contract it inherits from (the Calculus at 95d3e0f: a subcontract of a subcontract of a contract is a subcontract
    of it; Definition Full text, item 5)."""
    seen = set() if seen is None else seen
    if n in seen:
        return set()
    seen.add(n)
    _, first, parents, _, _ = gcsas.read_sas(w, n)
    out = set(gcsas.supers(n, first))
    for s in list(out):
        out |= supercontracts(w, s, seen)
    for p in parents:
        out |= supercontracts(w, p, seen)
    return out


def introductory(w, n):
    """n has an introductory implication."""
    if n not in INTRO:
        try:
            check(n, w)
        except gcsas.Err:
            INTRO[n] = False
    return INTRO[n]


def grassroots(w, n):
    """The fault of a well-formed n that is not syntactically grassroots, or None."""
    if introductory(w, n) or any(introductory(w, s) for s in supercontracts(w, n)):
        return None
    return 'not syntactically grassroots: no introductory implication in it or in a supercontract'


def introduced(Q, H, B):
    """The agents of the introductory implications that the implication (Q, H, B) is or augments (Definition Introduction
    and augmentation): each two guards x and y with x:person and y:person in the body and, in the head, an atom of x that
    has y or an atom of y that has x.  The introductory implication has those head atoms, the two body atoms and the two
    guards, so the head, the body and the guards of (Q, H, B) include its own, and neither creates x or y."""
    out = set()
    for x in Q:
        for y in Q:
            if x != y and (False, 'person', (x,)) in B and (False, 'person', (y,)) in B \
                    and any(not l[0] and l[2] and l[2][0] == x and y in VS((l[0], l[1], l[2][1:])) for l in H):
                out |= {x, y}
    return out


def parts(t):
    """A term as its functor and its arguments: 'bond(Day)' is ('bond', ['Day']), and a word is (word, None)."""
    m = re.fullmatch(r'(\w+)\((.*)\)', t)
    if not m:
        return t, None
    out, d, b = [], 0, ''
    for c in m.group(2):
        d += (c == '(') - (c == ')')
        if c == ',' and not d:
            out, b = out + [b.strip()], ''
        else:
            b += c
    return m.group(1), out + [b.strip()]


def match(ts, us, isvar, both):
    """The terms ts are the terms us with a term in place of each anonymous variable, a named variable being itself (IVMAT
    T3, 2026-12-29 14:47 UTC: x:p(A) <- not x:p(C) may change no state); or, with both, ts and us have a common instance,
    the variables of the two taken apart."""
    env, fresh = {}, [0]

    def name(t, side):
        if t in WILDS:
            fresh[0] += 1
            return ('_', fresh[0])
        return (side, t)

    def walk(v):
        while v in env:
            v = env[v]
        return v

    def go(a, sa, b, sb):
        va = (isvar(a) or a in WILDS) and (both or sa == 'u')
        vb = both and isvar(b) or b in WILDS
        x, y = name(a, sa) if va else None, name(b, sb) if vb else None
        x, y = walk(x) if x else ('t', a, sa), walk(y) if y else ('t', b, sb)
        if x == y:
            return True
        if x[0] != 't':
            env[x] = y
            return True
        if y[0] != 't':
            env[y] = x
            return True
        (f, k), (g, l) = parts(x[1]), parts(y[1])
        return f == g and (k is None) == (l is None) and (k is None or len(k) == len(l) and all(go(p, x[2], q, y[2]) for p, q in zip(k, l)))
    return len(ts) == len(us) and all(go(t, 'l', u, 'u') for t, u in zip(ts, us))     # 't' marks a term that is no variable (Code T50, 2026-12-29 20:13 UTC)


def changes(H, B, prim, isvar, whole=()):
    """The second condition of W5: a ground instance whose body holds changes the local state of an agent x.  A literal
    of a predicate of whole, those reflexive or counted, removes an atom for sure only if it has no anonymous variable."""
    for n, p, a in H:
        if not n and any(b[0] and prim(b) and b[1] == p and b[2][:1] == a[:1] and match(a[1:], b[2][1:], isvar, False) for b in B):
            return True
        if n and not (p in whole and any(x in WILDS for x in a)) and (False, p, a) in B and not any(not h[0] and h[1] == p and h[2][:1] == a[:1] and match(a[1:], h[2][1:], isvar, True) for h in H):
            return True
    return False


def cvars(l):
    """The variables of a literal of a clause: the places of a phrase, lower-case letters, those of a term among them."""
    return {x for a in l[2] for x in re.findall(r"(?<![A-Za-z0-9_'])[a-z](?![A-Za-z0-9_'(])", a)}


def atom_faults(basic, said):
    """The faults of the atoms of the phrases (the Calculus at 568615b4, Definition Atoms of a vocabulary): the variables
    of an atom are the places of its phrase, each once, its first argument is the first place, the last argument of a functional or counted phrase is a place, its
    value, and of the atoms of two phrases with a common instance exactly one is an instance of the other, as
    note(x,y,coin,n) of note(x,y,t,n).  The phrases of one predicate are declared alike, with
    said the phrases that each word declares (Definition Predicates of a vocabulary)."""
    isvar = lambda t: re.fullmatch(r"[a-z][0-9']*", t) is not None
    anon = lambda ts: tuple(re.sub(r"(?<![A-Za-z0-9_'])[a-z][0-9']*(?![A-Za-z0-9_'(])", '_', t) for t in ts)
    atoms = sorted({(p, t, tuple(x.lstrip('*#') for x in a)) for t, p, a in basic})
    out = []
    for i, (p, t, a) in enumerate(atoms):
        xs = [x for y in a for x in re.findall(r"(?<![A-Za-z0-9_'])[a-z][0-9']*(?![A-Za-z0-9_'(])", y)]
        if len(set(xs)) < len(xs) or set(xs) != set(gcsas.tvars(t)):
            out.append("the atom of '%s' has not its places" % t)
        elif not a or a[0] != gcsas.tvars(t)[0]:
            out.append("the first argument of the atom of '%s' is not its first place" % t)
        for k in ('Functional', 'Counted'):
            if (t, p) in said.get(k, ()) and not (a and isvar(a[-1])):
                out.append("the value of '%s', which is %s, is not a place of it" % (t, k.lower()))
        for q, u, b in atoms[i + 1:]:
            if p == q and len(a) == len(b):
                out += ["'%s' is %s and '%s' is not, of one predicate" % ((t, k.lower(), u) if (t, p) in ps else (u, k.lower(), t))
                        for k, ps in said.items() if ((t, p) in ps) != ((u, p) in ps)]
            if p == q and match(a, b, isvar, True) and match(a, anon(b), isvar, False) == match(b, anon(a), isvar, False):
                out.append("the atoms of '%s' and '%s' have a common instance, and not exactly one is an instance of the other" % (t, u))
    return out


KINDS = ('Reflexive', 'Persistent', 'Functional', 'Counted', 'Computable')


def declares(n, w):
    """The names of the predicates that n declares: those of the vocabulary of n and of each contract it inherits from,
    and not those of its supercontracts (Definition Well-formed contract)."""
    c = w.contract(n)
    sup = gcsas.supers(n, c.first)
    out = {p for t, p, a in c.own.basic + c.own.roles}
    for q in gcsas.first_line(c, w.known)[0]:
        if q not in sup:
            out |= declares(q, w)
    return out


def name_faults(n, w):
    """C3: the names of the predicates that n declares and of the predicates of its supercontracts are distinct."""
    cs = [n] + sorted(gcsas.all_supers(w, n))
    ds = {c: declares(c, w) for c in cs}
    return ['C3, %s is declared by %s and by %s' % (p, c, d) for i, c in enumerate(cs) for d in cs[i + 1:] for p in sorted(ds[c] & ds[d])]


def kind_faults(n, w):
    """A union has one declaration of each predicate name, and so has a contract that inherits: each phrase of n is
    declared as in each contract of the first line that has it."""
    out = []
    mine = {k: {t for t, p in pragma_phrases(w, n, k)} for k in KINDS}
    mine['Defined'] = set(w.lexicon(n).der)
    for q in gcsas.first_line(w.contract(n), w.known)[0]:
        lex = w.lexicon(q)
        his = {k: {t for t, p in pragma_phrases(w, q, k)} for k in KINDS}
        his['Defined'] = set(lex.der)
        for t in sorted({t for t, p, a in lex.basic} & {t for t, p, a in w.lexicon(n).basic}):
            out += ["the union, '%s' is %s in %s and not in %s" % ((t, k.lower()) + ((n, q) if t in mine[k] else (q, n))) for k in mine if (t in mine[k]) != (t in his[k])]
    return out


def head_of_super(n, w, e, foreign, agentnames):
    """C1: an act o of a supercontract of n, with a term in place of each variable, that e augments and whose head has
    the literals foreign.  The term of a variable over agents is one of agentnames, those of n over agents, and that of
    each other variable is not, since implications are typed.  Two variables over agents that have one term, or terms
    possibly one in e, are possibly one."""
    strip = lambda ls: [(l[0], l[1], tuple(x.lstrip('*') for x in l[2])) for l in ls]
    for s in sorted(gcsas.all_supers(w, n)):
        if s not in ORIGINS:
            ORIGINS[s] = acts_of(s)
        _, agents, consts = names_of(s, ORIGINS[s], w)
        for o in ORIGINS[s]:
            H, B = strip(o['head']), strip(o['body'])
            over = {l[2][0] for l in H + B if l[2]} | set(o['guards'])
            people = over | {x for l in H + B for x in VS(l) if x in agents} - consts     # each variable over agents, also one that is only an argument
            for env in instances(H + B, len(H), e['head'], e['body'], {c: c for c in consts}):
                at = lambda t: subst(t, env)
                if not {at(g) for g in o['guards']} <= set(e['guards']):
                    continue
                if not set(foreign) <= {(l[0], l[1], tuple(at(x) for x in l[2])) for l in H}:
                    continue
                if any((at(x) in agentnames) != (x in people) for l in H + B for x in VS(l) if x not in consts):
                    continue
                if any((at(x) == at(y) or one_with_guard(at(x), [at(y)], e.get('same', []))) and not one_with_guard(x, [y], o.get('same', [])) for x in people for y in people if x < y):
                    continue
                if {at(x) for x in made(o['guards'], H, B)} != made(e['guards'], e['head'], e['body']) & {at(x) for x in over}:
                    continue
                return s, o
    return None


def made(Q, H, B):
    """The agents that an implication creates."""
    return {l[2][0] for l in H if l[2] and Q and l[2][0] not in Q and not any(l[2][0] in VS(b) for b in B)}


def subst(t, env):
    """The term t with the term of env in place of each variable."""
    f, k = parts(t)
    return env.get(t, t) if k is None else '%s(%s)' % (f, ','.join(subst(x, env) for x in k))


def instances(ls, heads, H, B, env):
    """The terms for the variables of the literals ls, the first `heads' of them of a head, with which those are in H
    and the others in B."""
    if not ls:
        yield env
        return
    n, p, ts = ls[0]
    for m, q, us in (H if heads > 0 else B):
        if n == m and p == q and len(ts) == len(us):
            new = dict(env)
            if all(put(t, u, new) for t, u in zip(ts, us)):
                yield from instances(ls[1:], heads - 1, H, B, new)


def put(t, u, env):
    """The term u is t with a term in place of each variable, written into env."""
    (f, k), (g, l) = parts(t), parts(u)
    if k is None and is_var(t):
        return not any(re.search(r'(?<![A-Za-z0-9])%s(?![A-Za-z0-9])' % re.escape(x), u) for x in WILDS) and env.setdefault(t, u) == u
    return f == g and (k is None) == (l is None) and (k is None or len(k) == len(l) and all(put(x, y, env) for x, y in zip(k, l)))


def clause_faults(der, comp):
    """The faults of the clauses x:p(x1, ..., xk) <- x:s1, ..., x:sn of the defined predicates (the Calculus at 75ecfe1,
    Definition Predicates and types; Udi, 2026-12-28 20:28 UTC): x, x1, ..., xk are different variables; the
    body has atoms only, of primitive and computable predicates, each of the agent x; no computable one has an anonymous
    variable; and each variable that is not x or one of x1, ..., xk is in a primitive atom.  A fact of numbers has no
    agent in its atom as the tools write it, and is of x."""
    out = []
    for p, (args, body) in sorted(der.items()):
        lab = 'the clause of %s' % p
        if len(set(args)) < len(args):
            out.append('%s: a variable is twice in its head' % lab)
        inprim = {x for l in body if l[1] not in comp and l[1] not in der for x in cvars(l)}
        for l in body:
            at = '%s(%s)' % (l[1], ','.join(l[2]))
            if l[0]:
                out.append('%s: a negative literal, %s' % (lab, at))
            if l[1] in der:
                out.append('%s: %s is defined' % (lab, at))
            if l[1] in comp and any(a in WILDS for a in l[2]):
                out.append('%s: %s is computable and has an anonymous variable' % (lab, at))
            if l[1] not in NUM and l[2][:1] != args[:1]:
                out.append('%s: %s is not of the agent %s' % (lab, at, args[0]))
        for x in sorted({x for l in body for x in cvars(l)} - set(args) - inprim):
            out.append('%s: %s is in no primitive atom' % (lab, x))
    return out


def given_by(x, Q, H, B, bpos, fnc, value, vs, agents, agentvars, created):
    """The variables given by x (W7 of the Calculus, record item 331, file 99 item 1; Udi, 2026-12-28 18:24 UTC), the
    least set with those of a primitive body atom of x; with those of the head, x in Q, that are not agent variables
    (agentvars), or that the implication creates (created), or that are agents, as x is, of an introductory implication
    that it is or augments; and with the last argument of a functional computable body atom of x that has no agent variable and
    whose other variables it has.
    A computable atom whose first argument is no agent, as one of numbers (sum, product, difference) or
    of a 'Functions:' phrase written value first, is of the initiator, where the tools are to place it (Maths #37,
    2026-12-19 09:39 UTC: "A computation is of the agent x: the tools are to place a fact of numbers at the initiator")."""
    out = {x} | {y for l in bpos if l[2] and l[2][0] == x for y in vs(l)}
    if x in Q:
        intro = {y for z in Q if z != x for y in introduced([x, z], H, B)}     # x and y are both agents of it
        out |= {y for l in H for y in vs(l) if y not in agentvars or y in created or y in intro}
    grew = True
    while grew:
        grew = False
        for l in B:
            if l[1] in fnc and not l[0] and l[2] and (l[2][0] == x or l[2][0] not in agents):
                val, rest = value(l)
                if vs((l[0], l[1], rest)) <= out and not vs((l[0], l[1], val)) <= out and not vs((l[0], l[1], val)) & agentvars:     # no computed value is an agent (record item 338; Udi, 2026-12-28 20:26 UTC)
                    out |= vs((l[0], l[1], val))
                    grew = True
    return out


def selftest():
    """The cases of Audit 293 (2026-12-19 09:50 UTC): a computation fed by the head, a chain of two steps, a cycle with no
    seed, and a computable atom with an anonymous variable.  A literal is (negated, predicate, arguments), the agent
    first; f and g are functional computable predicates of x, their value last.  The cases of an agent variable of the
    head (record item 331): the guard X is not given the agent Y of the head, unless a body atom of X has Y, or the
    implication creates Y, or it is or augments an introductory implication of X and Y.  The cases of W5 (record item 345):
    an act with no guard adds an atom that its body requires absent, or removes one and adds none that may be the same; r is reflexive (file 113, 2026-12-29)."""
    vs = VS
    value = lambda l: (l[2][-1:], l[2][:-1])
    fnc = {'f', 'g'}
    P = lambda *a: (False, 'p', a)
    F = lambda pr, *a: (False, pr, a)
    cases = [
        ('head-fed', 'X', ['X'], [F('q', 'X', 'N', 'M')], [F('f', 'X', 'N', 'M', 'K')], {'K'}, True),
        ('two-step chain', 'X', [], [], [P('X', 'A'), F('f', 'X', 'A', 'B'), F('g', 'X', 'B', 'C')], {'C'}, True),
        ('unseeded cycle', 'X', [], [], [F('f', 'X', 'N', 'M'), F('g', 'X', 'M', 'N')], {'N', 'M'}, False),
        ('another agent computes', 'X', [], [], [P('X', 'A'), F('f', 'Y', 'A', 'B')], {'B'}, False),
        ('computed agent', 'X', [], [], [P('X', 'A'), F('f', 'X', 'A', 'Z')], {'Z'}, False),
        ('head agent', 'X', ['X'], [F('q', 'Y', 'X')], [P('X', 'A')], {'Y'}, False),
        ('head agent in the body', 'X', ['X'], [F('q', 'Y', 'X')], [P('X', 'Y')], {'Y'}, True),
        ('head agent, another has it', 'X', ['X'], [F('q', 'Y', 'X')], [P('X', 'Z'), P('Z', 'Y')], {'Y'}, False),
        ('head agent created', 'X', ['X'], [F('q', 'Y', 'X')], [P('X', 'A')], {'Y'}, True),
        ('introduction', 'X', ['X', 'Y'], [F('q', 'X', 'Y'), F('q', 'Y', 'X')], [F('person', 'X'), F('person', 'Y')], {'Y'}, True),
        ('introduction augmented', 'X', ['X', 'Y'], [F('q', 'X', 'Y'), F('r', 'Y', 'A')], [F('person', 'X'), F('person', 'Y'), P('Y', 'A')], {'Y'}, True),
        ('introduction in a term', 'X', ['X', 'Y'], [F('q', 'X', 'c(X,o(Y))'), F('q', 'Y', 'c(Y,o(X))')], [F('person', 'X'), F('person', 'Y')], {'Y'}, True),
        ('introduction, a third guard', 'Z', ['X', 'Y', 'Z'], [F('q', 'X', 'Y'), F('q', 'Y', 'X')], [F('person', 'X'), F('person', 'Y'), P('Z', 'A')], {'X', 'Y'}, False),
        ('two guards, no person', 'X', ['X', 'Y'], [F('q', 'X', 'Y'), F('q', 'Y', 'X')], [P('X', 'A'), P('Y', 'A')], {'Y'}, False),
    ]
    bad = 0
    for name, x, Q, H, B, want, holds in cases:
        bpos = [l for l in B if l[1] not in fnc]
        created = {'Y'} if name == 'head agent created' else set()
        got = want <= given_by(x, Q, H, B, bpos, fnc, value, vs, {'X', 'Y'}, {'X', 'Y', 'Z'}, created)
        print('%-24s %s' % (name, 'given' if got else 'not given'))
        bad += got != holds
    no = lambda *a: (True, 'p', a)
    prim = lambda l: l[1] not in fnc
    w5 = [
        ('added, was absent', [P('X', 'A')], [no('X', 'A')], True),
        ('added, none was held', [P('X', 'A')], [no('X', '_')], True),
        ('added, may hold', [P('X', 'A')], [F('q', 'X', 'A')], False),
        ('added, another variable', [P('X', 'A')], [no('X', 'C')], False),
        ('another was absent', [P('X', 'A')], [no('X', 'b')], False),
        ('absent at another', [P('X', 'A')], [no('Y', 'A')], False),
        ('absent, of the same two', [P('X', 'A', 'B')], [no('X', 'A', 'A')], False),
        ('removed', [no('X', 'A')], [P('X', 'A')], True),
        ('removed, replaced', [no('X', 'A'), P('X', 'B')], [P('X', 'A')], False),
        ('removed, a constant', [no('X', 'a'), P('X', 'b')], [P('X', 'a')], True),
        ('removed, in a term', [no('X', 'f(A)'), P('X', 'g(A)')], [P('X', 'f(A)')], True),
        ('removed, a constant added', [no('X', 'A'), P('X', 'b')], [P('X', 'A')], False),
        ('removed, any', [no('X', '_'), P('X', 'b')], [P('X', '_')], False),
        ('removed, any, none added', [no('X', '_')], [P('X', '_')], True),
        ('removed, reflexive', [(True, 'r', ('X', 'A'))], [F('r', 'X', 'A')], True),
        ('removed, any, reflexive', [(True, 'r', ('X', '_'))], [F('r', 'X', '_')], False),
    ]
    for name, H, B, holds in w5:
        got = changes(H, B, prim, lambda x: x[:1].isupper(), {'r'})
        print('%-24s %s' % (name, 'changes a state' if got else 'may change none'))
        bad += got != holds
    w3 = [      # W3 of a counted predicate: the counts of two head atoms at one agent, without their numbers
        ('counts, coin and Type', ['Bob', 'coin'], ['Bob', 'Type'], True),
        ('counts, Type and coin', ['Bob', 'Type'], ['Bob', 'coin'], True),
        ('counts, two variables', ['Bob', 'Type'], ['Bob', 'Other'], True),
        ('counts, coin and bond', ['Bob', 'coin'], ['Bob', 'bond(E)'], False),
        ('counts, one variable twice', ['A', 'A'], ['coin', 'share'], False),
    ]
    for name, a, b, holds in w3:
        got = match(a, b, lambda x: x[:1].isupper(), True)
        print('%-24s %s' % (name, 'may be one count' if got else 'are two counts'))
        bad += got != holds
    act = lambda head, body, guards: {'head': head, 'body': body, 'guards': guards}
    persons, both = [F('person', 'A'), F('person', 'B')], ['A', 'B']
    meet = act([F('knows', 'A', 'B')], persons, both)
    w_c3 = [
        ('introductory, its origin', meet, meet, True),
        ('introductory, a condition', act(meet['head'], persons + [F('p', 'A')], both), meet, False),
        ('introductory, an effect', act(meet['head'] + [F('knows', 'B', 'A')], persons, both), meet, False),
        ('origin not introductory', act(meet['head'], persons, both), act(meet['head'], persons[:1], both), False),
        ('introductory, a condition twice', act(meet['head'], persons + persons[:1], both), meet, True),
        ('a condition twice, a condition', act(meet['head'], persons + persons[:1] + [F('p', 'A')], both), act(meet['head'], persons + persons[:1], both), False),
        ('one guard twice, a condition', act(meet['head'], persons[:1] + [F('p', 'A')], ['A', 'A']), act(meet['head'], persons[:1], ['A', 'A']), True),
        ('neither, a condition', act([F('p', 'A')], persons, both), act([F('p', 'A')], persons[:1], both), True),
    ]
    for name, e, o, holds in w_c3:
        got = c3(e, o)
        print('%-24s %s' % (name, 'C3 holds' if got else 'C3 fault'))
        bad += got != holds
    w_c4 = [
        ('undertakes, no pair', 'Wendy', ['Alice'], [], True),
        ('undertakes, one with a guard', 'Wendy', ['Alice', 'Bob'], ['Bob=Wendy'], False),
        ('undertakes, the pair turned', 'Wendy', ['Alice'], ['Wendy=Alice'], False),
        ('undertakes, one with no guard', 'Wendy', ['Alice'], ['Wendy=Carol'], True),
        ('undertakes, another pair', 'Wendy', ['Alice', 'Bob'], ['Alice=Bob'], True),
    ]
    for name, x, guards, same, holds in w_c4:
        got = not one_with_guard(x, guards, same)
        print('%-24s %s' % (name, 'C4 holds' if got else 'C4 fault'))
        bad += got != holds
    w4 = any(a in WILDS for a in F('f', 'X', '_', 'K')[2])
    print('%-24s %s' % ('computable wildcard', 'W4 fault' if w4 else 'no fault'))
    bad += not w4
    # A line of an act that is not read is a fault; the plural of two kinds is a fault (ChatGPT's review of 2026-12-30, item 4).
    line = 'Box:1 ■ File: kept(Alice,Low) <- listed(Alice,Low) guarded by Alice.'
    reads = [('a line read', line, True), ('a damaged arrow', line.replace('<-', '->'), False), ('no label', line[6:], False), ('a bracket too many', line.replace('Low) g', 'Low)) g'), False)]
    for name, l, holds in reads:
        try:
            got = bool(toglp.entry_of('Box', l))
        except gcsas.Err:
            got = False
        print('%-24s %s' % (name, 'read' if got else 'not read'))
        bad += got != holds
    plurals = [('branches', {'branch', 'ward'}, 'branch'), ('caches', {'cache'}, 'cache'), ('caches', {'cache', 'cach'}, None), ('foxes', set(), 'fox')]
    for k, known, one in plurals:
        try:
            got = gcsas.nameslines.singular(k, known)
        except ValueError:
            got = None
        print('%-24s %s' % (k, got or 'the plural of two kinds'))
        bad += got != one
    print('%d cases, %d that differ' % (len(cases) + len(w5) + len(w3) + len(w_c3) + len(w_c4) + len(reads) + len(plurals) + 1, bad))
    return bad


def main():
    if sys.argv[1:] == ['--test']:
        sys.exit(1 if selftest() else 0)
    names = [NM.name_of(a) for a in sys.argv[1:]] or NM.names_in('gr')
    w = gcsas.World(NM.names_in('gr'))
    bad = 0
    for n in names:
        try:
            fs = check(n, w)
            if not fs:
                fs = [f for f in [grassroots(w, n)] if f]
        except (gcsas.Err, FileNotFoundError) as e:      # gcsas.py prints no schemas of a contract that has a fault
            fs = ['not read: %s' % e]
        bad += bool(fs)
        print('%-10s %s' % (NM.file_of(n), 'syntactically grassroots' if not fs else 'not syntactically grassroots'))
        for f in fs:
            print('    ' + f)
    print('%d contracts, %d not syntactically grassroots' % (len(names), bad))
    sys.exit(1 if bad else 0)


if __name__ == '__main__':
    main()
