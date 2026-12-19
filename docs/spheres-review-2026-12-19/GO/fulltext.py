"""GO's fixes of the Full text of the Logic pragmas (abstract sphere), for the syntax check: python3 text2.py TREE."""
import sys, os
T = sys.argv[1]
def edit(name, pairs):
    p = os.path.join(T, 'gr', name + '.txt'); s = open(p, encoding='utf-8').read()
    for a, b in pairs:
        if a not in s: sys.exit('%s: not found: %s' % (name, a[:90]))
        s = s.replace(a, b)
    open(p, 'w', encoding='utf-8').write(s)
# 1. Mutual Credit:3, as its contract has it
edit('Mutual-Credit', [('only if every member of Orga is then in the red', 'only if every member is then in the red'),
    ('every member of z is then in the red by at most 1000 coins, for x = credit_limit(x,z)', 'every member is then in the red by at most 1000 coins, for x = credit_limit(x)'),
    ('Computable: every member of z is then', 'Computable: every member is then')])
# 2. Community Network:1, the stake goes to each participant; a provider holds S community coins
edit('Community-Network', [('1. ■ Set stake: Those who decide for Orga may set the stake of Orga at S, provided Orga is an organisation.',
      '1. ■ Stake. Set stake: Those who decide for Orga may set the stake of Orga at S, provided Orga is an organisation. Send stake: The stake of Orga goes to Bob, provided Orga has the stake at the number S and Orga has Bob as a participant.'),
    ('Vocabulary: z has the stake at the number n = stake(z,n);', 'Vocabulary: z has the stake at the number n = stake(z,n); y holds the stake of z at the number n = stake_of(y,z,n); z has sent its current stake to y = stake_sent(z,y);'),
    ('After g sets the stake of z at n: the earlier stake of z has ended and z has the stake at the number n.',
     'After g sets the stake of z at n: the earlier stake of z has ended, z has the stake at the number n and z has sent its current stake to no one.\nthe earlier stake of z held by y has ended: y holds the stake of z at no number.\nAfter the stake of z goes to y, which requires z has not sent its current stake to y: the earlier stake of z held by y has ended, y holds the stake of z at the number S and z has sent its current stake to y.'),
    ('y is a participant of Gov, z has the stake at the number S, y holds Held Gov-coins and Held is at least S.', 'y is a participant of Gov, y holds the stake of z at the number S, z has the stake at the number S and y holds S Gov-coins.')])
# 3. Post and Send: Bob sends the listing he posts to each buyer he points to, by his own act; Pass to a buyer
for n, prov, cust in (('Community-Market', 'seller', 'buyer'), ('Lodging', 'host', 'traveller')):
    edit(n, [('Send listing: Listing of Bob goes to Alice in Orga, provided Bob has Listing posted in Orga, Bob points to Alice and Alice is a %s of Orga.' % cust,
              'Send listing: Bob may send Listing to Alice in Orga, provided Bob is a %s of Orga, Bob has Listing posted in Orga, Bob points to Alice and Alice is a %s of Orga.' % (prov, cust)),
             ('After l of y goes to x in z, which requires', 'After y sends l to x in z, which requires'),
             (', Carol is a participant of Gov and Carol accepts a Mark-denominated Gov-coin in payment.', ' and Carol is a %s of Orga.' % cust),
             (' Mark a fiat currency,', ''),
             ('the deposit at Total, Orga has the stake at the number S, Bob holds Held Gov-coins, Top is S plus Total and Held is at least Top.',
              'the deposit at Total, Bob is a %s of Orga, Top is S plus Total and Bob holds Top Gov-coins.' % prov)])
edit('Gigs', [('Send job: Job of Alice goes to Bob in Orga, provided Alice has Job posted in Orga, Alice points to Bob and Bob is a worker of Orga.',
               'Send job: Alice may send Job to Bob in Orga, provided Alice is a client of Orga, Alice has Job posted in Orga, Alice holds the stake of Orga at the number S, Alice points to Bob and Bob is a worker of Orga.'),
              ('After j of x goes to y in z, which requires', 'After x sends j to y in z, which requires'),
              (', Carol is a participant of Gov, Orga has the stake at the number S, Carol holds Kept Gov-coins and Kept is at least S.', ' and Carol is a worker of Orga.'),
              (' Kept, Sum,', ' Sum,'),
              ('Top is S plus Total and Held is at least Top.', 'Top is S plus Total and Bob holds Top Gov-coins.')])
# 4. Workers' Cooperative: the vote has no condition on the denomination of Orga's coins
edit("Workers-Cooperative", [(', Orga has Bob as a participant and Orga holds a Dollar-denominated Iris-coin.', ' and Orga has Bob as a participant.')])
print('text2 patched')
