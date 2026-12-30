#!/usr/bin/env python3
"""persons.py --- the persons that each act requires, checked with the table persons.txt.

    python3 tools/persons.py [NAME ...]     after tools/gcsas.py, in the tree of a sphere; exits 1 if an act and the
                                            table differ
    python3 tools/persons.py --write        writes the rows of the contracts of the tree in tools/persons.txt; read them
    python3 tools/persons.py --delete       takes each condition 'x is a person' out in turn, and exits 1 if the check
                                            does not find it
    python3 tools/persons.py --open [NAME ...]  the names that a contract declares persons and no condition requires to be

The names line of a contract says who is a person: 'Alice and Bob are persons, Wendy a ward.'  By the Calculus an
implication has only the conditions of its act, so a ward may take the part of Alice unless a condition refuses it
(CSSN T25, 2026-12-30 15:41 UTC: by Unfriend of Guardians:3 a child ended the friendship with her guardian).

A name x of an act is required to be a person if the act has the condition 'x is a person', or a condition with x in a
place that only persons are in.  The places that only persons are in are the largest set such that each act of the
contract and of its supercontracts that adds a fact has, in each such place of the fact, a name that is required to be a
person.  Each local state is empty at first, so by induction on a run only persons are in these places.  An act of a
subcontract that adds a fact of a supercontract augments an act of the supercontract (C1), and so has its conditions.

The table has one row for each act that requires a person, at each contract with a clause of the act: its own, and one
that augments it, as Warded Groups:3 does Join of Groups:2.

    Digital Organisation:3 Join: Bob; by a fact: Alice

Bob has the condition 'Bob is a person', and Alice is a person since only a person is an officer.  plays.py reads the
same table: it plays a ward in the place of each name of an act that has the condition.  So a condition that goes from a
contract or from the table is found, also that of a name whose consent the act does not need, as Alice in Permit
(ChatGPT's review of 2026-12-30, Sign link).

--open prints, for each act of NAME, each name that the contract of its clause declares a person, and that no condition
requires to be one; an act of a contract that NAME inherits from is printed only if it has no such name there, under the
same clause.  Such a name is a fault if the clause is of persons only.  The owner of the contract reads each.
"""
import os, re, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import names as NM
import gcsas, nameslines, syntax


def known(e, places):
    """The names of the act e that its conditions require to be persons."""
    out = set()
    for n, p, a in e['body']:
        if not n:
            out |= {x for i, x in enumerate(a) if p == 'person' or (p, len(a), i) in places}
    return out


def person_places(acts):
    """The places, (predicate, number of places, place), that only persons are in."""
    places = {(p, len(a), i) for e in acts for n, p, a in e['head'] if not n for i, x in enumerate(a) if syntax.is_var(x)}
    places -= {(p, len(a), i) for e in acts for n, p, a in e['head'] if not n for i, x in enumerate(a) if not syntax.is_var(x)}
    while True:
        bad = set()
        for e in acts:
            k = known(e, places)
            bad |= {(p, len(a), i) for n, p, a in e['head'] if not n for i, x in enumerate(a) if x not in k}
        if not bad & places:
            return places
        places -= bad


def declared(w, n, e, up):
    """The names of the act e of n that the contracts of its clauses declare persons."""
    out = {}
    for o in dict.fromkeys(p.split(':')[0] for p in e['label'].split('+')):
        if o in w.known:
            for x, ks in gcsas.kinds_from(w, n, o).items():
                out.setdefault(x, set()).update(ks)
    return {x for x, ks in out.items() if ks and all(nameslines.under(k, 'person', up) for k in ks)}


def found(w, n, memo):
    """{(clause, name of the act, x)} of n."""
    if n not in memo:
        acts = syntax.acts_of(n)
        places = person_places(acts + [e for s in sorted(gcsas.all_supers(w, n)) for e in syntax.acts_of(s)])
        up = syntax.agent_kinds(n, w)
        out = {}
        for e in acts:
            names = {x for l in e['head'] + e['body'] for x in syntax.VS(l)} | {g for g in e['guards'] if '(' not in g}
            miss = (names & declared(w, n, e, up)) - known(e, places)
            if miss:
                out[(e['label'], e['name'])] = (miss, e)
        memo[n] = out
    return memo[n]


TABLE = os.path.join(os.path.dirname(os.path.abspath(__file__)), 'persons.txt')


def table():
    """{'CLAUSE NAME' of an act: (the names with a condition 'x is a person', the names that a fact requires to be persons)}"""
    out = {}
    for l in open(TABLE, encoding='utf-8'):
        if l.strip() and not l.startswith('#'):
            o, names = re.fullmatch(r'([^:]+:\d+ [^:]+): (.+)', l.strip()).groups()
            own, _, by = names.partition('by a fact: ')
            out[o] = tuple(frozenset(x for x in re.split(r'[,; ]+', t) if x) for t in (own, by))
    return out


def checked(e, t):
    """The names of the act e that the table t has with the condition 'x is a person', at any contract of its clauses."""
    return {x for p in e['label'].split('+') for x in t.get('%s %s' % (p, e['name']), ((), ()))[0]}


def row(r):
    return '; '.join([', '.join(sorted(r[0]))] * bool(r[0]) + ['by a fact: ' + ', '.join(sorted(r[1]))] * bool(r[1])) or 'no person'


def key(n, e):
    """The act e in the table, 'CLAUSE NAME', by the clause of n that it is of; None if it has no clause of n."""
    p = next((p for p in e['label'].split('+') if p.startswith(n + ':')), None)
    return p and '%s %s' % (p, e['name'])


def required(n, acts, others):
    """{key: the row} of the acts of n that have a clause of n, by the acts of n and of its supercontracts."""
    places, out = person_places(acts + others), {}
    for e in acts:
        if key(n, e):
            own = frozenset(a[0] for neg, p, a in e['body'] if not neg and p == 'person')
            names = {x for l in e['head'] + e['body'] for x in syntax.VS(l)} | {g for g in e['guards'] if '(' not in g}
            k = frozenset(known(e, places) & names)
            if k:
                a = key(n, e)
                if a in out and out[a] != (k & own, k - own):
                    raise gcsas.Err('two acts %s require other persons' % a)
                out[a] = (k & own, k - own)
    return out


def others_of(w, n):
    return [e for s in sorted(gcsas.all_supers(w, n)) for e in syntax.acts_of(s)]


def differ(n, got, t):
    """The lines on the acts of n that the rows `got` and the table t do not have alike."""
    was = {o: r for o, r in t.items() if o.startswith(n + ':')}
    return ['%s: the table has %s, and the act %s' % (o, row(was.get(o, ((), ()))), row(got.get(o, ((), ()))))
            for o in dict.fromkeys(list(was) + list(got)) if was.get(o) != got.get(o)]


def main():
    args = sys.argv[1:]
    w = gcsas.World(NM.names_in('gr'))
    if args[:1] == ['--open']:
        return opened(w, args[1:])
    mode = args.pop(0) if args[:1] in (['--write'], ['--delete']) else ''
    names = [NM.name_of(a) for a in args] or NM.names_in('gr')
    t = table() if os.path.exists(TABLE) else {}
    bad = cut = 0
    for n in names:
        acts, others = syntax.acts_of(n), others_of(w, n)
        got = required(n, acts, others)
        if mode == '--write':
            t = {o: r for o, r in t.items() if not o.startswith(n + ':')} | got
            continue
        for l in differ(n, got, t):
            bad += 1
            print('FAULT ' + l)
        for e in acts:      # an act that n inherits has the conditions that the contract of its clause gives it
            lost = checked(e, t) - {a[0] for neg, p, a in e['body'] if not neg and p == 'person'}
            if lost and not key(n, e):
                bad += 1
                print('FAULT %s: %s %s does not require that %s' % (n, e['label'], e['name'], ' and '.join('%s is a person' % x for x in sorted(lost))))
        for i, e in enumerate(acts) if mode == '--delete' else ():
            if not key(n, e):
                continue
            for c in [c for c in e['body'] if not c[0] and c[1] == 'person']:
                cut += 1
                less = acts[:i] + [dict(e, body=[b for b in e['body'] if b != c])] + acts[i + 1:]
                if not any(l.startswith(key(n, e) + ': ') for l in differ(n, required(n, less, others), t)):
                    bad += 1
                    print('FAULT %s without "%s is a person" is not found' % (key(n, e), c[2][0]))
    if mode == '--write':
        head = [l for l in open(TABLE, encoding='utf-8') if l.startswith('#')] if os.path.exists(TABLE) else []
        with open(TABLE, 'w', encoding='utf-8') as f:
            f.write(''.join(head) + ''.join('%s: %s\n' % (o, row(t[o])) for o in sorted(t, key=lambda o: (o.split(':')[0], int(re.search(r':(\d+) ', o)[1])))))
        return 0
    if mode == '--delete':
        print('%d conditions "x is a person" taken out in turn' % cut)
    print('%d contracts, %d faults' % (len(names), bad))
    return 1 if bad else 0


def opened(w, args):
    names = [NM.name_of(a) for a in args] or NM.names_in('gr')
    memo, total = {}, 0
    for n in names:
        up = [p for p in gcsas.first_line(w.contract(n), w.known)[0] if p not in gcsas.supers(n, w.contract(n).first)]
        his = {k: v[0] for p in up for k, v in found(w, p, memo).items()}
        lines = []
        for (lab, name), (miss, e) in found(w, n, memo).items():
            new = miss - his.get((lab, name), his.get((lab.rsplit('+', 1)[0], name), set()))
            if new:
                lines.append('    %s %s: %s' % (lab, name, ', '.join(sorted(x + (' (guard)' if x in e['guards'] else '') for x in new))))
        if lines:
            print('%s' % n)
            print('\n'.join(lines))
        total += len(lines)
    print('%d contracts, %d acts with a person that no condition requires' % (len(names), total))
    return 1 if total else 0


if __name__ == '__main__':
    sys.exit(main())
