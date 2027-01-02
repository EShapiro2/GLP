#!/usr/bin/env python3
"""plays.py --- plays on the implications of the contracts: a person takes each act of PLAYS, and a ward does not.

    python3 tools/plays.py     after tools/gcsas.py, in the tree of the digital sphere; exits 1 if a play fails

A play runs the implications as gcsas.py writes them (syntax.acts_of), by the operational semantics of the Calculus: an
instance is ready if its body holds, and it removes and then adds.  No condition comes from toglp.py or from a names line.
An instance is given by the act and its names; the play takes each computable atom as true, but that x is a service only of
Dave and Dora, and that x is an AI agent only of Dave.  Any agent may will an act
here, also a ward that nobody operates, so each refusal comes from the body.

Each row of PLAYS is an act with the names of a run in which persons take it.  The names in whose place a ward is to be
refused are those that the table persons.txt has for the act with the condition 'x is a person' (persons.py), but for those
that another row of the act plays, OTHER.  The state before it is that of SETTING and of the row's own steps, each an act
that must be ready, or facts that are given.  The play of the ward passes if the only conditions of the body that fail are
that the ward is a person.
"""
import os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import gcsas, names as NM, persons, syntax

P = ('Alice', 'Bob', 'Carol')
W = gcsas.World(NM.names_in('gr'))


class Play:
    def __init__(self, n):
        self.n, self.acts = n, syntax.acts_of(n)
        lex = W.lexicon(n)
        self.comp = (lex.env_preds() | lex.env_preds('fn') | syntax.NUM) - {'service', 'ai_agent'}
        self.state = {('person', (x,)) for x in P} | {('service', (x,)) for x in ('Dave', 'Dora')} | {('ai_agent', ('Dave',))}

    def act(self, name, clause=None):
        xs = [e for e in self.acts if e['name'] == name and (clause is None or clause in e['label'].split('+'))]
        if len(xs) != 1:
            raise SystemExit('plays.py: %s has %d acts %s' % (self.n, len(xs), name))
        return xs[0]

    def fails(self, e, of):
        """The conditions of the instance of e by `of` that do not hold."""
        out = []
        for neg, p, a in e['body']:
            t = tuple(of.get(x, x) for x in a)
            if p in self.comp:
                continue
            hold = any(q == p and len(b) == len(t) and all(x == '_' or x == y for x, y in zip(t, b)) for q, b in self.state)
            if hold == bool(neg):
                out.append(('not ' if neg else '') + '%s(%s)' % (p, ','.join(t)))
        return out

    def take(self, name, of, clause=None):
        if name == 'given':
            self.state |= set(of)
            return
        e = self.act(name, clause)
        bad = self.fails(e, of)
        if bad:
            raise SystemExit('plays.py: %s: %s %s is not ready: %s' % (self.n, name, of, ', '.join(bad)))
        heads = [(neg, p, tuple(of.get(x, x) for x in a)) for neg, p, a in e['head']]
        gone = {(q, b) for neg, p, t in heads if neg for q, b in self.state
                if q == p and len(b) == len(t) and all(x == '_' or x == y for x, y in zip(t, b))}
        self.state = self.state - gone | {(p, t) for neg, p, t in heads if not neg}


def setting(p):
    """The persons are friends.  Wendy is a ward of Alice, Dave and Dora are wards of Carol, and each is a friend of the
    persons.  Dave and Dora are friends of Wendy, who is a guardian of each.  In a contract with no wards the persons know
    nobody, and Wendy is an agent that is no person."""
    if not any(e['name'] == 'Create' and 'Digital Guardians:1' in e['label'] for e in p.acts):
        return
    for x, y in (('Alice', 'Bob'), ('Alice', 'Carol'), ('Bob', 'Carol')):
        p.take('Acquaint', {'Alice': x, 'Bob': y})
        p.take('Befriend', {'Alice': x, 'Bob': y})
    for g, w in (('Alice', 'Wendy'), ('Carol', 'Dave'), ('Carol', 'Dora')):
        p.take('Create', {'Alice': g, 'Wendy': w}, 'Digital Guardians:1')
        for x in P:
            if x != g:
                p.take('Ward acquaint', {'Alice': g, 'Wendy': w, 'Bob': x})
                p.take('Ward befriend', {'Alice': g, 'Wendy': w, 'Bob': x})
    for w in ('Dave', 'Dora'):
        p.take('Wards acquaint', {'Alice': 'Alice', 'Wendy': 'Wendy', 'Bob': 'Carol', 'Will': w})
        p.take('Wards befriend', {'Alice': 'Alice', 'Wendy': 'Wendy', 'Bob': 'Carol', 'Will': w})
        p.take('Make ward guardian', {'Wendy': w, 'Will': 'Wendy', 'Alice': 'Carol', 'Bob': 'Alice'})


DEAL = ('Orga', 'Deal', 'Gov', 'Dollar', 'Sum', 'Total')
ORGA = [('Found', {}), ('Ward acquaint', {'Alice': 'Alice', 'Wendy': 'Orga', 'Bob': 'Bob'}),
        ('Propose', {'Bob': 'Alice'}), ('given', [('knows', ('Wendy', 'Orga'))])]
MEMBER = [('given', [('participant', (x, 'Orga')) for x in ('Bob', 'Wendy')] + [('has_participant', ('Orga', x)) for x in ('Bob', 'Wendy')])]
SERVER = [('Open server', {})]
DIR = [('Open directory', {}), ('Allow', {'Alice': 'Carol', 'Wendy': 'Dora', 'Act': 'ListMe'})]
LINK = SERVER + [('Sign link', {}), ('Invite by link', {})]
PROPOSED = [('Found', {}), ('Propose', {'Bob': 'Alice'})]
MEMBERS = PROPOSED + [('given', [a for x in ('Bob', 'Wendy') for a in (('guardian', (x, 'Demos')), ('has_guardian', ('Demos', x)))])]
FRIEND = PROPOSED + [('given', [a for x in ('Bob', 'Wendy') for a in (('friend', (x, 'Demos')), ('friend', ('Demos', x)))])]
LOCK = [('given', [('role', ('Carol', 'Orga', 'Arbiter')), ('has_role', ('Orga', 'Carol', 'Arbiter'))] + [('arbiter_of', (x, 'Carol', 'Orga')) for x in ('Alice', 'Bob')]
         + [a for x, y in (('Alice', 'Bob'), ('Alice', 'Wendy'), ('Wendy', 'Bob')) for a in (('customer_lock', (x, y) + DEAL), ('provider_lock', (y, x) + DEAL))])]
# (contract, the steps before, the act, its names[, the names that another row of the act plays])
PLAYS = [
    ('Rendezvous', [], 'Open server', {}),
    ('Rendezvous', SERVER, 'Sign link', {}),
    ('Rendezvous', LINK, 'Use link', {}),
    ('Directory', [], 'Open directory', {}),
    ('Directory', DIR, 'Ask to verify', {}),
    ('Directory', DIR, 'List me', {}),
    ('Directory', DIR, 'List me unshown', {}),
    ('Directory', DIR, 'Lookup', {}),
    ('Directory', DIR, 'Lookup by address', {}),
    ('Anonymous Rendezvous', [], 'Make key', {}),
    ('Anonymous Rendezvous', [], 'Learn key', {}),
    ('Anonymous Matching', SERVER, 'Post', {}),
    ('Anonymous Matching', SERVER + [('Post', {})], 'Tell', {}),
    ('Digital Warded Groups', [('Ward create', {})], 'Ward add', {}),
    ('Digital Warded Groups', [('Create', {'Alice': 'Carol'}, 'Digital Groups:2'), ('given', [('leader', ('Wendy', 'Grupo'))])], 'Join', {'Alice': 'Carol'}),
    ('Digital Warded Signing', [], 'Sign', {}),
    ('Digital Warded Signing', [('Sign', {})], 'Forward', {}, ['Alice']),
    ('Digital Warded Signing', [('Sign', {'Alice': 'Carol'}), ('Forward to a ward', {'Alice': 'Carol'}), ('Carry own', {'Dave': 'Carol', 'Erin': 'Wendy'})],
     'Forward', {'Alice': 'Carol'}, ['Bob']),
    ('Digital Organisation', [], 'Found', {}),
    ('Digital Organisation', ORGA, 'Join', {}),
    ('Digital Organisation', ORGA + MEMBER, 'Vote', {}),
    ('Digital Organisation', MEMBER, 'Leave', {}),
    ('AppStore', [], 'Open store', {}),
    ('AppStore', [('Open store', {})], 'Trust store', {}),
    ('Public Websites', [], 'Open mirror', {'Mira': 'Dave'}),
    ('Digital Encounters', [], 'Open place', {}),
    ('Digital Basic Democratic Organ', MEMBERS[:1] + MEMBERS[2:], 'Propose', {}),
    ('Digital Basic Democratic Organ', MEMBERS, 'Vote', {}),
    ('Digital Basic Democratic Organ', MEMBERS, 'Act', {}),
    ('Digital Basic Democratic Organ', FRIEND, 'Admit', {'Carol': 'Alice'}, ['Carol']),
    ('Digital Basic Democratic Organ', MEMBERS, 'Remove', {'Carol': 'Alice'}),
    ('Digital Community Network', LOCK, 'Raise', {}),
    ('Digital Community Network', LOCK, 'Provider raise', {}),
    ('Digital Community Market', [], 'Point friend', {}),
    ('Digital Community Market', [('given', [('recommendation', ('Bob', 'Alice', 'Skill'))])], 'Show', {}),
    ('Digital Rides', [], 'Share', {}),
]


# (contract, the act, the name of its service): "her service Dave".  Alice takes the act with Wendy, her ward, that is no service
SERVICES = [('Rendezvous', 'Open server', 'Dave'), ('Directory', 'Open directory', 'Dora'), ('AppStore', 'Open store', 'Dave'), ('Public Websites', 'Open mirror', 'Mira')]


def main():
    bad = 0
    table = persons.table()
    for n, before, name, of, *other in PLAYS:
        def fresh():
            p = Play(n)
            setting(p)
            for s in before:
                p.take(*s)
            return p
        fresh().take(name, of)
        wards = sorted(persons.checked(fresh().act(name), table) - set(other[0] if other else ()))
        print('%s: %s: a person takes it' % (n, name))
        if not wards:
            bad += 1
            print('    FAULT: the table has no person of this act with a condition')
        for x in wards:
            p = fresh()
            who = 'Wendy' if name != 'Ward add' else 'Dora'      # Wendy is in Ward add already
            got = p.fails(p.act(name), dict(of, **{x: who}))
            ok = got == ['person(%s)' % who]
            bad += not ok
            print('    a ward in place of %s: %s' % (x, 'refused, since the ward is no person' if ok else 'FAULT: ' + (', '.join(got) or 'ready')))
    for n, name, x in SERVICES:
        p = Play(n)
        setting(p)
        p.take(name, {x: 'Dave'})
        got = p.fails(p.act(name), {'Carol': 'Alice', x: 'Wendy'})
        ok = got == ['service(Wendy)']
        bad += not ok
        print('%s: %s: a service of hers, and not another ward of hers: %s' % (n, name, 'refused, since the ward is no service' if ok else 'FAULT: ' + (', '.join(got) or 'ready')))
    # an AI agent sends a message when it is allowed, and not another ward: Dave of Carol, and Wendy of Alice
    p = Play('Provenance Groups')
    setting(p)
    for g, w in (('Carol', 'Dave'), ('Alice', 'Wendy')):
        p.take('Allow', {'Alice': g, 'Wendy': w, 'Act': 'AgentMessage'})
        p.take('given', [('item', (w, 'Text')), ('authored', (w, 'Text'))])
    got = p.fails(p.act('Agent message'), {'Alf': 'Wendy', 'Alice': 'Alice'})
    p.take('Agent message', {'Alf': 'Dave', 'Alice': 'Carol'})
    ok = got == ['ai_agent(Wendy)']
    bad += not ok
    print('Provenance Groups: Agent message: an AI agent, and not another ward: %s' % ('refused, since the ward is no AI agent' if ok else 'FAULT: ' + (', '.join(got) or 'ready')))
    # the permission of a ward (Rendezvous:4): Wendy, a ward of Alice, gives Bob a permission; Carol is her guardian too, and does not know Dave
    def ward_permission(more=()):
        p = Play('Rendezvous')
        setting(p)
        p.take('Open server', {})
        p.state -= {('knows', ('Wendy', 'Dave')), ('knows', ('Carol', 'Dave'))}
        p.state |= {('guardian', ('Carol', 'Wendy')), ('has_guardian', ('Wendy', 'Carol'))}
        for s in more:
            p.take(*s)
        return p
    TOLD = [('Tell of server', {'Carol': 'Alice', 'Bob': 'Wendy'})]
    GIVEN = TOLD + [('Permit', {'Bob': 'Wendy', 'Alice': 'Bob'})]
    SEEN = GIVEN + [('Show permission', {'Bob': 'Wendy', 'Carol': g}) for g in ('Alice', 'Carol')]
    retired = [('given', [('retired', ('Wendy',))])]
    WARDS = [('a guardian tells her ward of the server', TOLD, None, None, []),
             ('Tell of server: a person who is no guardian', [], 'Tell of server', {'Carol': 'Bob', 'Bob': 'Wendy'}, ['guardian(Bob,Wendy)', 'has_guardian(Wendy,Bob)']),
             ('Tell of server: a retired ward', retired, 'Tell of server', {'Carol': 'Alice', 'Bob': 'Wendy'}, ['not retired(Wendy)']),
             ('a ward gives a permission, and each guardian sees it', SEEN, None, None, []),
             ('Permit: a retired ward', TOLD + retired, 'Permit', {'Bob': 'Wendy', 'Alice': 'Bob'}, ['not retired(Wendy)']),
             ('Permit: a ward that does not know the server', [], 'Permit', {'Bob': 'Wendy', 'Alice': 'Bob'}, ['knows(Wendy,Dave)']),
             ('Reach: the ward is reached', SEEN + [('Reach', {'Alice': 'Bob', 'Bob': 'Wendy'})], None, None, []),
             ('Permit and Reach: a person permits a ward, and the ward reaches them', TOLD + [('Permit', {'Bob': 'Bob', 'Alice': 'Wendy'}), ('Reach', {'Alice': 'Wendy', 'Bob': 'Bob'})], None, None, []),
             ('Withdraw: the ward, and then nobody reaches her', SEEN + [('Withdraw', {'Bob': 'Wendy'})], 'Reach', {'Alice': 'Bob', 'Bob': 'Wendy'}, ['not permission_withdrawn(Dave,Perm)']),
             ('Guardian withdraw: a guardian who does not know the server', SEEN + [('Guardian withdraw', {'Carol': 'Carol', 'Bob': 'Wendy'})], 'Reach', {'Alice': 'Bob', 'Bob': 'Wendy'}, ['not permission_withdrawn(Dave,Perm)']),
             ('Retired withdraw, and then nobody reaches her', GIVEN + retired + [('Retired withdraw', {'Bob': 'Wendy'})], 'Reach', {'Alice': 'Bob', 'Bob': 'Wendy'}, ['not permission_withdrawn(Dave,Perm)']),
             ('Reach: a retired ward, before Retired withdraw.  Reach has no condition on Bob, who then need not vote: Alice takes it since her phone does not reach his (Distributed #21, 2026-12-31 12:40 UTC)', GIVEN + retired + [('Reach', {'Alice': 'Bob', 'Bob': 'Wendy'})], None, None, []),
             ('Guardian withdraw: a person who is no guardian', SEEN, 'Guardian withdraw', {'Carol': 'Bob', 'Bob': 'Wendy'}, ['guardian(Bob,Wendy)', 'permission_seen(Bob,Wendy,Perm,Dave)'])]
    for what, steps, name, of, want in WARDS:
        p = ward_permission(steps)
        got = p.fails(p.act(name), of) if name else []
        ok = sorted(got) == sorted(want)
        bad += not ok
        print('Rendezvous: %s: %s' % (what, 'FAULT: ' + (', '.join(got) or 'ready') if not ok else 'refused' if want else 'taken'))
    # a link that has expired is not used (Rendezvous:3)
    p = Play('Rendezvous')
    setting(p)
    for s in LINK + [('Expire', {})]:
        p.take(*s)
    p.comp = p.comp - {'expired'}
    got = p.fails(p.act('Use link'), {})
    ok = got == ['not expired(Dave,Link)']
    bad += not ok
    print('Rendezvous: Use link: an expired link: %s' % ('refused' if ok else 'FAULT: ' + (', '.join(got) or 'ready')))
    # Dora gives a link, or finds it expired, whichever act she takes first, and the other is then refused (Directory:3): a link is given only if Dora does
    # not hold it expired.  The clock and its minute are of the platform (programs/vglp/cva/platform/expiry_test.sh).  ChatGPT, 2027-01-02 01:13 UTC, item 7
    for lists, lookup, give, supply in (('List me', 'Lookup', 'Give link', 'Supply'), ('List me unshown', 'Lookup by address', 'Give link by address', 'Supply unshown')):
        for first, then, want in ((give, 'Expire supplied', ['supplied(Dora,Link,_,_,_)']), ('Expire supplied', give, ['not expired(Dora,Link)'])):
            p = Play('Directory')
            setting(p)
            for s in LINK + DIR + [(lists, {}), (supply, {}), (lookup, {}), (first, {})]:
                p.take(*s)
            p.comp = p.comp - {'expired'}
            got = p.fails(p.act(then), {})
            ok = got == want
            bad += not ok
            print('Directory: %s, and then %s: %s' % (first, then, 'refused' if ok else 'FAULT: ' + (', '.join(got) or 'ready')))
    # an organisation finds that a slot has passed, once, and only one that is booked (Booking:1)
    BOOKED = ORGA + MEMBER + [('Book', {'Alice': 'Bob'})]
    for what, steps, want in (('a booked slot', BOOKED, []),
                              ('a slot that is not booked', ORGA + MEMBER, ['slot_booked(Orga,Res,Slot,_)']),
                              ('a slot that it holds passed', BOOKED + [('Slot passed', {})], ['not slot_passed(Orga,Res,Slot)'])):
        p = Play('Digital Booking')
        setting(p)
        for s in steps:
            p.take(*s)
        got = p.fails(p.act('Slot passed'), {})
        ok = got == want
        bad += not ok
        print('Digital Booking: Slot passed: %s: %s' % (what, 'FAULT: ' + (', '.join(got) or 'ready') if not ok else 'refused' if want else 'taken'))
    # a post is withdrawn from the wall of the keeper, and then from the wall of its poster (Agora:5): Bob, a member, and Alice, the keeper
    for who, more in (('Bob', [('Deliver to poster', {'Carol': 'Bob'})]), ('Alice', [])):
        p = Play('Digital Agora')
        p.state.add(('knows', ('Alice', 'Bob')))
        for s in [('Open', {}), ('Join', {}), ('Make', {'Alice': who}), ('Offer', {'Carol': who})] + more:
            p.take(*s)
        got = p.fails(p.act('Withdraw'), {'Alice': 'Bob', 'Carol': who})      # from Bob's wall first
        p.take('Withdraw', {'Carol': who})
        if more:
            p.take('Withdraw delivered', {'Carol': who, 'Bob': who})
        left = [q for q, b in p.state if q in ('item_post', 'delivered_post')]
        ok = bool(got) and not left
        bad += not ok
        print('Digital Agora: Withdraw: a post of %s: %s' % (who, 'gone from each wall' if ok else 'FAULT: ' + (', '.join(left) or 'ready')))
    # a friend has the name for friends, the new one once it changes, and forgets it after the friendship ends (Homepages:2)
    p = Play('Digital Homepages')
    p.state |= {(q, a) for q in ('knows', 'friend') for a in (('Alice', 'Bob'), ('Bob', 'Alice'))}
    names = lambda: [b[-1] for q, b in p.state if q == 'friend_name_of']
    got = []
    for old, new in ((None, 'Ann'), ('Ann', 'Annie')):
        p.take('Write', {'Close': new})
        got.append(names() == ([old] if old else []))
        p.take('Show name', {'Close': new})
        got.append(names() == [new])
    got.append(p.fails(p.act('Forget name'), {'Close': 'Annie'}) == ['not friend(Alice,Bob)'])
    p.state -= {('friend', ('Alice', 'Bob')), ('friend', ('Bob', 'Alice'))}
    got.append(p.fails(p.act('Show name'), {'Close': 'Annie'}) != [])
    p.take('Forget name', {'Close': 'Annie'})
    got.append(names() == [])
    bad += not all(got)
    print('Digital Homepages: Show name, Forget name: %s' % ('taken' if all(got) else 'FAULT: %s' % got))
    print('%d plays, %d faults' % (len(PLAYS) + len(SERVICES) + 1 + len(WARDS) + 1 + 3 + 2 + 1, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
