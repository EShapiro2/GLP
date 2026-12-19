#!/usr/bin/env python3
"""spheres.py [--check] [--tree DIR] --- the abstract sphere and the digital sphere, printed from the contracts of calculus/contracts.

The abstract sphere of grassroots contracts is of persons and the wards they create, each with an identity and an
unforgeable and nonrepudiable signature (the Calculus, the box Grassroots Contracts, item 1).  The digital sphere
implements it with digital agents and public key cryptography, and has the contracts that need keys, a phone or a
machine (Digital Grassroots Contracts, in preparation).  The contracts of a sphere inherit from contracts of that
sphere only, and a digital contract may implement an abstract one: it then has its terms and its implications.

    calculus/abstract/NAME/contract.txt, logic-pragmas.txt    the abstract sphere
    calculus/digital/NAME/contract.txt, logic-pragmas.txt     the digital sphere
    calculus/SPHERES.txt                                      a line a contract: its sphere and how its files are written

A contract is written in one of three ways, which SPHERES.txt names.
    held      its two files are written by hand in its sphere, from the text Udi approved; this tool reads them only.
    main      printed from calculus/contracts/NAME with the changes of RULES below, under its name of RENAMED if it has one.
    digital   Digital X, printed from X of the abstract sphere: its contract.txt is its first line only, 'Digital X
              inherits X, and inherits from Digital P' for each P that X inherits from ('is a subcontract of' where X
              is), and its text is X's, which the tree has with each citation of an abstract contract a citation of its
              Digital one (Digital Grassroots Contracts 2165a24, Section 2; Udi, 2026-12-19 17:52 UTC: "why not say, for
              example: Digital Community Bank inherits Community Bank, and inherits from Digital Bank. and not show any
              further text").

The digital sphere only (SEEDS, and every contract that inherits from one of them): the contracts with keys, a phone or
a machine.  Each is printed from calculus/contracts with the abstract contracts it names as their Digital ones.  The
digital sphere has Digital X for each abstract X that a contract of the digital sphere needs, and for each X of ALSO.

    python3 calculus/tools/spheres.py           writes the two spheres and SPHERES.txt
    python3 calculus/tools/spheres.py --check   prints what differs from what is written, and exits 1 if anything does
    python3 calculus/tools/spheres.py --tree D  writes D/abstract and D/digital, a tree of the tools each (gr/, rev/,
                                                NAMES.txt, tools/), on which tools/gcsas.py is run
"""
import json, os, re, shutil, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(ROOT, 'tools'))
import names as NM

SRC, ABS, DIG = (os.path.join(ROOT, d) for d in ('contracts', 'abstract', 'digital'))
FILES = ('contract.txt', 'logic-pragmas.txt')

# The digital sphere only: keys (AI Agents, Anonymous Rendezvous, Anonymous Matching), a phone (Encounters), a machine
# (Services, Rendezvous, Directory).  Children is Digital Children, held.  Secure Friendship waits for SPM.
SEEDS = ['AI Agents', 'Encounters', 'Services', 'Rendezvous', 'Directory', 'Anonymous Rendezvous', 'Anonymous Matching']
GONE = {'Knowledge': 'Identity is held in its place',
        'Children': 'Digital Children is held in its place, in the digital sphere',
        'Secure Friendship': 'waits for SPM, Securing People and their Machines'}
HELD_ABS = ['Identity', 'Ward', 'Guardians', 'Warded Signing']
# A contract of calculus/contracts that a sphere has under another name: its title, and each place that names it.
RENAMED = {'Forwarding': 'Signing'}
HELD_DIG = ['Digital Identity', 'Digital Children']
# Digital X for these also, which Digital Grassroots Contracts presents.
ALSO = ['Identity', 'Friendship', 'Ward', 'Guardians', 'Groups', 'Signing', 'Warded Signing', 'Gossip', 'Matching', 'Notes', 'Coins',
        'Bonds', 'Denominated Coins', 'Joint Accounts', 'Stays']

# The changes of a contract printed from calculus/contracts into the abstract sphere: (contract or '*', file or '*',
# the text as it is on main, the text in the abstract sphere).  Each rule of a named contract must apply.
RULES = [
    ('*', '*', 'Knowledge', 'Identity'),
    ('*', '*', 'Forwarding', 'Signing'),
    ('Notes', '*', "A *note* includes its issuer's public key and a unique note identifier, is signed by their private key,",
     'A *note* names its issuer and a unique note identifier, is signed by its issuer,'),
    ('Coins', 'contract.txt', '1. ■ Pay issuer: Notes:3, without the consent of Bob, if the coins are Bob-coins.',
     '1. ■ Pay issuer: Alice may pay Bob-coins she holds to Bob, whom she knows.'),
    ('Coins', 'logic-pragmas.txt', '1. ■ Pay issuer: Notes:3, without the consent of Bob, if Carol is Bob.',
     '1. ■ Pay issuer: Alice may pay the issuer Bob Sum Bob-coins, provided Alice knows Bob.'),
    ('Coins', 'logic-pragmas.txt', 'After x pays the issuer y n y-notes of type t: no longer x holds n y-notes of type t and y holds n y-notes of type t.',
     'After x pays the issuer y n y-coins: no longer x holds n y-coins and y holds n y-coins.'),
    ('Organisation', 'logic-pragmas.txt', ', which requires z does not have an identity: z has an identity, z is an organisation,',
     ': z is an organisation,'),       # GO T18, 2026-12-19: no condition on Orga, which the act creates (R4), as Ward:1 has none
    # Pragmas, on main too (Code): GGGA T5, 2026-12-19, item 1
    ('Distrust', 'logic-pragmas.txt', 'Alice may declare distrust of Carol, provided Alice knows Carol and',
     'Alice may declare distrust of Carol, provided Alice is a person, Carol is a person, Alice knows Carol and'),
    ('Distrust', 'logic-pragmas.txt', 'Alice may declare distrust of her friend Carol, provided Alice knows Carol.',
     'Alice may declare distrust of her friend Carol, provided Alice is a person, Carol is a person and Alice knows Carol.'),
    ('Distrust', 'logic-pragmas.txt', 'Alice may declare distrust of Carol, provided Alice does not know Carol,',
     'Alice may declare distrust of Carol, provided Alice is a person, Bob is a person, Carol is a person, Alice does not know Carol,'),
    # Pragmas, on main too (Code): GRH T4, 2026-12-19, items 1 and 4
    ('Second-Score Auction', 'logic-pragmas.txt', 'released to', 'due to'),
    ('Rides', 'logic-pragmas.txt', 'min{P, λδ} is released to', 'min{P, λδ} is due to'),       # the phrases of Second-Score Auction, as it now has them
    ('Rides', 'logic-pragmas.txt', 'the fare and the deposit are released to', 'the fare and the deposit are due to'),
    # GRH item 3 (Udi 2026-12-19 09:37 UTC, GRH marked.md items 11 to 13): Overlay and Auction are subcontracts; Second-Score Auction inherits from Local Overlay and Auction
    ('Overlay', 'contract.txt', 'Overlay inherits from Friendship.', 'Overlay is a subcontract of Friendship.'),
    ('Overlay', 'logic-pragmas.txt', 'Overlay extends Friendship.', 'Overlay is a subcontract of Friendship.'),
    ('Auction', 'contract.txt', 'Auction inherits from Local Overlay.', 'Auction is a subcontract of Local Overlay.'),
    ('Auction', 'logic-pragmas.txt', 'Auction extends Local Overlay.', 'Auction is a subcontract of Local Overlay.'),
    ('Second-Score Auction', 'contract.txt', 'Second-Score Auction inherits from Auction.', 'Second-Score Auction inherits from Local Overlay and Auction.'),
    ('Second-Score Auction', 'logic-pragmas.txt', 'Second-Score Auction weakens Auction.', 'Second-Score Auction unites Local Overlay and Auction, and weakens the union.'),
    # GO T18, 2026-12-19 10:28 and 10:29 UTC (spheres/review-2026-12-19/GO/syntax/fix.md Section 4, items 1 and 6; items 2 to 5 wait on Udi)
    ('Mutual Credit', 'logic-pragmas.txt', 'only if every member of Orga is then in the red', 'only if every member is then in the red'),
    ('Mutual Credit', 'logic-pragmas.txt', 'every member of z is then in the red by at most 1000 coins, for x = credit_limit(x,z)', 'every member is then in the red by at most 1000 coins, for x = credit_limit(x)'),
    ('Mutual Credit', 'logic-pragmas.txt', 'Environment: every member of z is then', 'Environment: every member is then'),     # Computable: once printed
    ("Workers' Cooperative", 'logic-pragmas.txt', ', Orga has Bob as a participant and Orga holds a Dollar-denominated Iris-coin.', ' and Orga has Bob as a participant.'),
    # Unfriend requires the friendship it ends, as the Calculus has it (GGGA T5, 2026-12-19 10:24 UTC)
    ('Friendship', 'logic-pragmas.txt', "After x ends x's friendship with y: x and y are no longer friends.", "After x ends x's friendship with y, which requires x and y are friends: x and y are no longer friends."),
    # Labelled Overlay augments Friendship:1 and 2, which Overlay, a subcontract of Friendship, no longer has (Calculus T30, for GFF, 2026-12-19)
    ('Labelled Overlay', 'contract.txt', 'Labelled Overlay inherits from Overlay.', 'Labelled Overlay inherits from Overlay and Friendship.'),
    ('Labelled Overlay', 'logic-pragmas.txt', 'Labelled Overlay extends Overlay, and augments it.', 'Labelled Overlay unites Overlay and Friendship, and extends and augments the union.'),
    ('Auction', 'logic-pragmas.txt', ' Alice calls for bids from the persons Alice points to, stating the pickup point, the destination, the bidding period and the terms.', ''),
    ('Auction', 'logic-pragmas.txt', ' Alice may not open a bid before then.', ''),
    ('Auction', 'logic-pragmas.txt', " The ride is awarded at the fare the terms set, and Alice's fare and the deposit the terms set for Bob are then locked.", ''),
    ('Auction', 'logic-pragmas.txt', ' The fare and the deposit are then released to Alice and to Bob as the terms say.', ''),
    # Contract text Udi approved on 2026-12-10 (the Calculus's record, items 196 and 198), on main too (Code)
    ('Friendship', 'contract.txt', '1. ○ Befriend: Alice and Bob, who trust each other and are not friends,',
     '1. ■ Befriend: Alice and Bob, who (○ trust each other) and are not friends,'),
    ('Friendship', 'logic-pragmas.txt', '1. ○ Befriend: Alice and Bob may jointly become friends, provided Alice is a person, Bob is a person and Alice and Bob know each other. Alice and Bob will become friends only if they trust each other.',
     '1. ■ Befriend: Alice and Bob may jointly become friends, provided Alice is a person, Bob is a person and Alice and Bob know each other.'),
    ('Separating Distrust', '*', '1. ○ Befriend: Friendship:1,', '1. ■ Befriend: Friendship:1,'),
    # Pragmas, for Definition Syntax W7 (calculus/tools/syntax.py): GW T4, 2026-12-19, Bob reads a page with its visibility
    ('Websites', 'logic-pragmas.txt', 'Read: Bob may read Page under Path from Alice', 'Read: Bob may read Page under Path as Vis from Alice'),
    ('Websites', 'logic-pragmas.txt', 'y has received t under p from x = read_page(y,x,p,t)', 'y has received t under p as v from x = read_page(y,x,p,t,v)'),
    ('Websites', 'logic-pragmas.txt', 'After y reads t under p from x, which requires y has not received t under p from x: y has received t under p from x.',
     'After y reads t under p as v from x, which requires y has not received t under p as v from x: y has received t under p as v from x.'),
    # GFF T8, 2026-12-19: a pointer to someone, the anonymous variable
    ('Labelled Overlay', 'logic-pragmas.txt', 'Alice, Bob, Carol, Dave and Erin are persons, Erin is possibly any of the others; in clause 2 Carol is possibly Dave.',
     'Alice, Bob, Carol and Dave are persons; in clause 2 Carol is possibly Dave.'),
    ('Labelled Overlay', 'logic-pragmas.txt', 'Bob has a Dave-pointer to Erin.', 'Bob has a Dave-pointer to someone.'),
    ('Resilient Feeds', 'logic-pragmas.txt', 'Alice, Bob, Carol, Dave and Erin are persons, Dave and Erin are possibly any of the others.', 'Alice, Bob and Carol are persons.'),
    ('Resilient Feeds', 'logic-pragmas.txt', 'Alice has a Carol-pointer to Dave, Alice has a Carol-pointer to fewer than d persons, Alice and Bob are friends and Bob has a Carol-pointer to Erin.',
     'Alice has a Carol-pointer to someone, Alice has a Carol-pointer to fewer than d persons, Alice and Bob are friends and Bob has a Carol-pointer to someone.'),
    # GM T2, 2026-12-19: Tell with a part of the rest of the budget, Rest gone
    ('Gossip', 'logic-pragmas.txt', 'Post a post, Budget, Rest and Part numbers.', 'Post a post, Budget and Part numbers.'),
    ('Gossip', 'logic-pragmas.txt', 'Budget covers the cost of a forward leaving Rest,', 'Budget covers the cost of a forward,'),
    ('Gossip', 'logic-pragmas.txt', 'forwards Post to Bob with Part of Rest.', 'forwards Post to Bob with Part of the rest of Budget.'),
    ('Gossip', 'logic-pragmas.txt', 'n covers the cost of a forward leaving m, for x = covers(x,n,m)', 'n covers the cost of a forward, for x = covers(x,n)'),
    ('Gossip', 'logic-pragmas.txt', 'the gossip protocol forwards p to y with m of n, for x = protocol(x,p,y,m,n)', 'the gossip protocol forwards p to y with m of the rest of n, for x = protocol(x,p,y,n,m)'),
    ('Gossip', 'logic-pragmas.txt', 'n covers the cost of a forward leaving m, for x; the gossip protocol forwards p to y with m of n, for x.',
     'n covers the cost of a forward, for x; the gossip protocol forwards p to y with m of the rest of n, for x.'),
    # GO T18, 2026-12-19, for Definition Syntax (spheres/review-2026-12-19/GO/syntax/fix.md, Section 1; Backed Community Bank:1 is Currencies T27's, GO agreeing)
    ('Backed Community Bank', 'logic-pragmas.txt', 'every treasurer of Orga stays backed', 'every treasurer stays backed'),
    ('Backed Community Bank', 'logic-pragmas.txt', 'every treasurer of z stays backed, for x = all_stay_backed(x,z)', 'every treasurer stays backed, for x = all_stay_backed(x)'),
    ('Backed Community Bank', 'logic-pragmas.txt', 'Environment: every treasurer of z stays backed, for x', 'Environment: every treasurer stays backed, for x'),
    ('Commercial Bank', 'logic-pragmas.txt', 'Vocabulary: z has the lending limit of x at the number n = lending_limit(z,x,n);', 'Vocabulary: z holds the lending limit of x at the number n = lending_limit(z,x,n); x has the lending limit at the number n in z = own_lending_limit(x,z,n);'),
    ('Commercial Bank', 'logic-pragmas.txt', 'the earlier lending limit of x in z has ended: z has the lending limit of x at no number.', 'z has the lending limit of x at the number n: z holds the lending limit of x at the number n and x has the lending limit at the number n in z.\nthe earlier lending limit of x in z has ended: z holds the lending limit of x at no number and x has the lending limit at no number in z.'),
    ('Community Network', 'logic-pragmas.txt', 'x has n f-denominated c-coins locked in z on k as the customer of y = customer_lock(x,y,z,k,c,f,n); y has n f-denominated c-coins locked in z on k as the provider of x = provider_lock(y,x,z,k,c,f,n)', 'x has n and m f-denominated c-coins locked in z on k as the customer of y = customer_lock(x,y,z,k,c,f,n,m); y has n and m f-denominated c-coins locked in z on k as the provider of x = provider_lock(y,x,z,k,c,f,n,m)'),
    ('Community Network', 'logic-pragmas.txt', "the terms of k set the arbiter's fee at n, for w = arbiter_fee(w,k,n).", "n is the arbiter's fee of k = arbiter_fee(n,k).\nFunctions: n is the arbiter's fee of k."),
    ('Community Network', 'logic-pragmas.txt', 'x has n Dollar-denominated c-coins locked in z on k as the customer of y and y has m Dollar-denominated c-coins locked in z on k as the provider of x.', "x has n and m Dollar-denominated c-coins locked in z on k as the customer of y and y has n and m Dollar-denominated c-coins locked in z on k as the provider of x.\nthe terms of k set the arbiter's fee at n: n is the arbiter's fee of k."),
    ('Community Network', 'logic-pragmas.txt', "Environment: the terms of k set the arbiter's fee at n, for w.\n", ''),
    ('Community Network', 'logic-pragmas.txt', 'Parameters: x has n f-denominated c-coins locked in z on k as the customer of y; y has n f-denominated c-coins locked in z on k as the provider of x.', 'Parameters: x has n and m f-denominated c-coins locked in z on k as the customer of y; y has n and m f-denominated c-coins locked in z on k as the provider of x.'),
    ('Community Market', 'logic-pragmas.txt', 'the terms of l release p to the customer and q to the provider on cancellation, for x = cancel_terms(x,l,p,q)', "p is the customer's release of l on cancellation = cancel_customer(p,l); q is the provider's release of l on cancellation = cancel_provider(q,l)"),
    ('Community Market', 'logic-pragmas.txt', '; the terms of l release p to the customer and q to the provider on cancellation, for x.', ".\nFunctions: p is the customer's release of l on cancellation; q is the provider's release of l on cancellation.\nthe terms of l release p to the customer and q to the provider on cancellation: p is the customer's release of l on cancellation and q is the provider's release of l on cancellation."),
    ('Lodging', 'logic-pragmas.txt', 'the terms of l release p to the customer and q to the provider on cancellation, for x = cancel_terms(x,l,p,q)', "p is the customer's release of l on cancellation = cancel_customer(p,l); q is the provider's release of l on cancellation = cancel_provider(q,l)"),
    ('Lodging', 'logic-pragmas.txt', '; the terms of l release p to the customer and q to the provider on cancellation, for x.', ".\nFunctions: p is the customer's release of l on cancellation; q is the provider's release of l on cancellation.\nthe terms of l release p to the customer and q to the provider on cancellation: p is the customer's release of l on cancellation and q is the provider's release of l on cancellation."),
    ('Gigs', 'logic-pragmas.txt', 'the terms of j release p to the customer and q to the provider on cancellation, for x = cancel_terms(x,j,p,q)', "p is the customer's release of j on cancellation = cancel_customer(p,j); q is the provider's release of j on cancellation = cancel_provider(q,j)"),
    ('Gigs', 'logic-pragmas.txt', '; the terms of j release p to the customer and q to the provider on cancellation, for x.', ".\nFunctions: p is the customer's release of j on cancellation; q is the provider's release of j on cancellation.\nthe terms of j release p to the customer and q to the provider on cancellation: p is the customer's release of j on cancellation and q is the provider's release of j on cancellation."),
    ('Rides', 'logic-pragmas.txt', 'the terms of c release p to x and q to y on arrival = arrival_terms(x,y,c,p,q); the terms of c release p to x and q to y on cancellation = cancel_terms(x,y,c,p,q).', 'p is the release of c to x on arrival = arrival_release(p,c,x); p is the release of c to x on cancellation = cancel_release(p,c,x).\nFunctions: p is the release of c to x on arrival; p is the release of c to x on cancellation.\nthe terms of c release p to x and q to y on arrival: p is the release of c to x on arrival and q is the release of c to y on arrival.\nthe terms of c release p to x and q to y on cancellation: p is the release of c to x on cancellation and q is the release of c to y on cancellation.'),
    ('Rides', 'logic-pragmas.txt', '; the terms of c release p to x and q to y on arrival; the terms of c release p to x and q to y on cancellation.', '.'),
    ('Liquid Cooperative', 'logic-pragmas.txt', 'Vocabulary: y has a delegate in z = delegating(y,z);', 'Vocabulary: y has a delegate in z = delegating(y,z); y has a vote on m counted in z = counted(y,z,m);'),
    ('Liquid Cooperative', 'logic-pragmas.txt', "After z counts y as voting on m, which requires z does not hold y's vote on m: z holds y's vote on m.", "After z counts y as voting on m, which requires z does not hold y's vote on m: z holds y's vote on m and y has a vote on m counted in z."),
    ('Community Network', 'logic-pragmas.txt', 'w holds the dispute of x and y over k in z = dispute(w,x,y,z,k);', 'w holds the dispute of x and y over n and m c-coins on k in z = dispute(w,x,y,z,k,c,n,m);'),
    ('Community Network', 'logic-pragmas.txt', 'the earlier stake of z has ended:', 'w holds the dispute of x and y over k in z: w holds the dispute of x and y over Sum and Total Gov-coins on k in z.\nthe earlier stake of z has ended:'),
    # Maths #37, 2026-12-19 15:34 UTC, at Udi's 15:30 UTC "ok, apply all changes and push": docs/marked-changes-68-2026-12-19.md of the Calculus repo
    ('Friendship', 'contract.txt', 'Friendship inherits from Identity.', 'Friendship is a subcontract of Identity.'),     # Maths #37 15:19 UTC: both papers have it
    ('Friendship', 'logic-pragmas.txt', 'Friendship extends Identity.', 'Friendship is a subcontract of Identity.'),
    ('Community Network', 'contract.txt', '1. ■ Set stake: Those who decide for Orga may set S.', '1. ■ Set stake: Those who decide for Orga may set S, and S then goes to each participant.'),     # item 18
    ('Community Market', '*', 'Listing. Post: ', 'Listing. Post listing: '),     # item 19
    ('Lodging', '*', 'Listing. Post: ', 'Listing. Post listing: '),
    ('Gigs', '*', 'Job. Post: ', 'Job. Post job: '),
    # GO T18, items 2 to 5 (GLP 46ba0b68b, docs/spheres-review-2026-12-19/GO/fix.md, Section 4, and fulltext.py)
    ('Community Network', 'logic-pragmas.txt', '1. ■ Set stake: Those who decide for Orga may set the stake of Orga at S, provided Orga is an organisation.', '1. ■ Stake. Set stake: Those who decide for Orga may set the stake of Orga at S, provided Orga is an organisation. Send stake: The stake of Orga goes to Bob, provided Orga has the stake at the number S and Orga has Bob as a participant.'),
    ('Community Network', 'logic-pragmas.txt', 'Vocabulary: z has the stake at the number n = stake(z,n);', 'Vocabulary: z has the stake at the number n = stake(z,n); y holds the stake of z at the number n = stake_of(y,z,n); z has sent its current stake to y = stake_sent(z,y);'),
    ('Community Network', 'logic-pragmas.txt', 'After g sets the stake of z at n: the earlier stake of z has ended and z has the stake at the number n.', 'After g sets the stake of z at n: the earlier stake of z has ended, z has the stake at the number n and z has sent its current stake to no one.\nthe earlier stake of z held by y has ended: y holds the stake of z at no number.\nAfter the stake of z goes to y, which requires z has not sent its current stake to y: the earlier stake of z held by y has ended, y holds the stake of z at the number S and z has sent its current stake to y.'),
    ('Community Network', 'logic-pragmas.txt', 'y is a participant of Gov, z has the stake at the number S, y holds Held Gov-coins and Held is at least S.', 'y is a participant of Gov, y holds the stake of z at the number S, z has the stake at the number S and y holds S Gov-coins.'),
    ('Community Market', 'logic-pragmas.txt', 'Send listing: Listing of Bob goes to Alice in Orga, provided Bob has Listing posted in Orga, Bob points to Alice and Alice is a buyer of Orga.', 'Send listing: Bob may send Listing to Alice in Orga, provided Bob is a seller of Orga, Bob has Listing posted in Orga, Bob points to Alice and Alice is a buyer of Orga.'),
    ('Community Market', 'logic-pragmas.txt', 'After l of y goes to x in z, which requires', 'After y sends l to x in z, which requires'),
    ('Community Market', 'logic-pragmas.txt', ', Carol is a participant of Gov and Carol accepts a Mark-denominated Gov-coin in payment.', ' and Carol is a buyer of Orga.'),
    ('Community Market', 'logic-pragmas.txt', ' Mark a fiat currency,', ''),
    ('Community Market', 'logic-pragmas.txt', 'the deposit at Total, Orga has the stake at the number S, Bob holds Held Gov-coins, Top is S plus Total and Held is at least Top.', 'the deposit at Total, Bob is a seller of Orga, Top is S plus Total and Bob holds Top Gov-coins.'),
    ('Lodging', 'logic-pragmas.txt', 'Send listing: Listing of Bob goes to Alice in Orga, provided Bob has Listing posted in Orga, Bob points to Alice and Alice is a traveller of Orga.', 'Send listing: Bob may send Listing to Alice in Orga, provided Bob is a host of Orga, Bob has Listing posted in Orga, Bob points to Alice and Alice is a traveller of Orga.'),
    ('Lodging', 'logic-pragmas.txt', 'After l of y goes to x in z, which requires', 'After y sends l to x in z, which requires'),
    ('Lodging', 'logic-pragmas.txt', ', Carol is a participant of Gov and Carol accepts a Mark-denominated Gov-coin in payment.', ' and Carol is a traveller of Orga.'),
    ('Lodging', 'logic-pragmas.txt', ' Mark a fiat currency,', ''),
    ('Lodging', 'logic-pragmas.txt', 'the deposit at Total, Orga has the stake at the number S, Bob holds Held Gov-coins, Top is S plus Total and Held is at least Top.', 'the deposit at Total, Bob is a host of Orga, Top is S plus Total and Bob holds Top Gov-coins.'),
    ('Gigs', 'logic-pragmas.txt', 'Send job: Job of Alice goes to Bob in Orga, provided Alice has Job posted in Orga, Alice points to Bob and Bob is a worker of Orga.', 'Send job: Alice may send Job to Bob in Orga, provided Alice is a client of Orga, Alice has Job posted in Orga, Alice holds the stake of Orga at the number S, Alice points to Bob and Bob is a worker of Orga.'),
    ('Gigs', 'logic-pragmas.txt', 'After j of x goes to y in z, which requires', 'After x sends j to y in z, which requires'),
    ('Gigs', 'logic-pragmas.txt', ', Carol is a participant of Gov, Orga has the stake at the number S, Carol holds Kept Gov-coins and Kept is at least S.', ' and Carol is a worker of Orga.'),
    ('Gigs', 'logic-pragmas.txt', ' Kept, Sum,', ' Sum,'),
    ('Gigs', 'logic-pragmas.txt', 'Top is S plus Total and Held is at least Top.', 'Top is S plus Total and Bob holds Top Gov-coins.'),
    # GGGA T5, 16:03 UTC (GLP f1c6625, docs/spheres-review-2026-12-19/GGGA/item-4.md): each fact Distrust's acts end is required
    ('Distrust', 'logic-pragmas.txt', "After x declares distrust of x's friend y, which requires x has not declared distrust of y:", "After x declares distrust of x's friend y, which requires x has not declared distrust of y and x and y are friends:"),
    ('Distrust', 'logic-pragmas.txt', "After x withdraws x's declaration of distrust of y:", "After x withdraws x's declaration of distrust of y, which requires x has declared distrust of y:"),
    # GSA T13, 16:04 UTC (/mnt/project-files/gsa/t13-2026-12-17/maths37/confirm-7d4052179.md, items 1 and 2), W2
    ('Programs', 'logic-pragmas.txt', "After x withdraws x's declaration of trust in y as a developer:", "After x withdraws x's declaration of trust in y as a developer, which requires x trusts y as a developer:"),
    ('Programs', 'logic-pragmas.txt', 'After x leaves p of z:', 'After x leaves p of z, which requires x has p of z installed:'),
    # GO T18, 16:11 UTC (/mnt/project-files/spheres/review-2026-12-19/GO/confirm-7d4052179/paperform.py): functions in the Calculus's form, 'Computable:' and 'Functional:', the value last
    ('Community Market', 'logic-pragmas.txt', "p is the customer's release of l on cancellation = cancel_customer(p,l); q is the provider's release of l on cancellation = cancel_provider(q,l)", "p is the customer's release of l on cancellation = cancel_customer(l,p); q is the provider's release of l on cancellation = cancel_provider(l,q)"),
    ('Community Market', 'logic-pragmas.txt', "Functions: p is the customer's release of l on cancellation; q is the provider's release of l on cancellation.", "Computable: p is the customer's release of l on cancellation; q is the provider's release of l on cancellation.\nFunctional: p is the customer's release of l on cancellation; q is the provider's release of l on cancellation."),
    ('Lodging', 'logic-pragmas.txt', "p is the customer's release of l on cancellation = cancel_customer(p,l); q is the provider's release of l on cancellation = cancel_provider(q,l)", "p is the customer's release of l on cancellation = cancel_customer(l,p); q is the provider's release of l on cancellation = cancel_provider(l,q)"),
    ('Lodging', 'logic-pragmas.txt', "Functions: p is the customer's release of l on cancellation; q is the provider's release of l on cancellation.", "Computable: p is the customer's release of l on cancellation; q is the provider's release of l on cancellation.\nFunctional: p is the customer's release of l on cancellation; q is the provider's release of l on cancellation."),
    ('Gigs', 'logic-pragmas.txt', "p is the customer's release of j on cancellation = cancel_customer(p,j); q is the provider's release of j on cancellation = cancel_provider(q,j)", "p is the customer's release of j on cancellation = cancel_customer(j,p); q is the provider's release of j on cancellation = cancel_provider(j,q)"),
    ('Gigs', 'logic-pragmas.txt', "Functions: p is the customer's release of j on cancellation; q is the provider's release of j on cancellation.", "Computable: p is the customer's release of j on cancellation; q is the provider's release of j on cancellation.\nFunctional: p is the customer's release of j on cancellation; q is the provider's release of j on cancellation."),
    ('Rides', 'logic-pragmas.txt', 'p is the release of c to x on arrival = arrival_release(p,c,x); p is the release of c to x on cancellation = cancel_release(p,c,x).', 'p is the release of c to x on arrival = arrival_release(c,x,p); p is the release of c to x on cancellation = cancel_release(c,x,p).'),
    ('Rides', 'logic-pragmas.txt', 'Functions: p is the release of c to x on arrival; p is the release of c to x on cancellation.\n', ''),
    ('Rides', 'logic-pragmas.txt', "Environment: the fare and the deposit of x's call c are n and m z-coins.", "Computable: the fare and the deposit of x's call c are n and m z-coins; p is the release of c to x on arrival; p is the release of c to x on cancellation.\nFunctional: p is the release of c to x on arrival; p is the release of c to x on cancellation."),
    ('Community Network', 'logic-pragmas.txt', "n is the arbiter's fee of k = arbiter_fee(n,k).", "n is the arbiter's fee of k = arbiter_fee(k,n)."),
    ('Community Network', 'logic-pragmas.txt', "Functions: n is the arbiter's fee of k.", "Computable: n is the arbiter's fee of k.\nFunctional: n is the arbiter's fee of k."),
    # GO T18 with GRH T4, 16:26 UTC (/mnt/project-files/spheres/review-2026-12-19/GO/rides-award/fix.md): W7 of Rides:1 Award
    ('Rides', 'logic-pragmas.txt', "only if Alice is a customer of Orga, Bob is a provider of Orga, the fare and the deposit of Alice's call Trip are Sum and Total Gov-coins, Top is S plus Total and Held is at least Top,", "only if Alice is a customer of Orga, Alice holds the stake of Orga at the number S, Bob is a provider of Orga, the fare and the deposit of Alice's call Trip are Sum and Total Gov-coins, Top is S plus Total and Bob holds Top Gov-coins,"),
    # Maths #38, 2026-12-19 18:24 UTC, at Udi's approval of 17:47, 17:52 and 18:20 UTC (Calculus repo f0fa5f1, docs/marked-changes-69 and 70)
    ('Friendship', '*', 'believes him to keep the undertakings he signs under grassroots contracts', 'believes him to keep his undertakings under grassroots contracts'),     # the Calculus at f0fa5f1, sections/01a-english.tex
    ('Warded Groups', 'contract.txt', '3. ■ Ward join: Wendy may join a group (Groups:3) only with the consent of Alice, a guardian of Wendy.', '3. ■ A ward\'s memberships. Ward join: Wendy may join a group (Groups:3) only with the consent of Alice, a guardian of Wendy. Ward withdraw: Alice may end Wendy\'s membership in a group. Retire: Guardians:5, and then every membership of Wendy ends and every group of which she is the leader is closed.'),     # file 69, item 14 (CSSN T22)
    ('Warded Groups', 'logic-pragmas.txt', '3. ■ Join: Groups:3 Join,', '3. ■ A ward\'s memberships. Join: Groups:3 Join,'),
    ('Warded Groups', 'logic-pragmas.txt', 'Retire: Guardians:5 Retire, and then Wendy is a member of no group of anyone and no one has Wendy as a member of any group.', 'Retire: Guardians:5 Retire, and then Wendy is a member of no group of anyone, no one has Wendy as a member of any group, Wendy is the leader of no one and no one is a member of any group of Wendy.'),     # CSSN's draft, GLP cdac373c7, with 'no one' where the tools read 'no group' of 'x is the leader of g' wrongly
    # Currencies T27, 18:27 UTC (/mnt/project-files/spheres/review-2026-12-19/Currencies/date-at-guard/Bonds-logic-pragmas.diff): the issuer's date, W7 kept (Maths #38, 18:24 UTC, item 3)
    ('Bonds', 'logic-pragmas.txt', 'Day and Term maturity dates, Today a date;', 'Day and Term maturity dates;'),
    ('Bonds', 'logic-pragmas.txt', 'provided Alice knows Bob, the current date is Today for Bob and Day is at most Today. Redeem bond against bond', 'provided Alice knows Bob and Day has come for Bob. Redeem bond against bond'),
    ('Bonds', 'logic-pragmas.txt', 'against a Carol-bond due Term, provided Alice knows Bob, the current date is Today for Bob and Day is at most Today.', 'against a Carol-bond due Term, provided Alice knows Bob and Day has come for Bob.'),
    ('Bonds', 'logic-pragmas.txt', 'the current date is e, for x = today(x,e);', 'the current date is e, for x = today(x,e); e has come, for x = has_come(x,e);'),
    ('Bonds', 'logic-pragmas.txt', 'After x redeems a y-bond due e against a z-bond due f: no longer x holds a y-bond due e, y holds a y-bond due e, no longer y holds a z-bond due f, x holds a z-bond due f and x knows z.', 'After x redeems a y-bond due e against a z-bond due f: no longer x holds a y-bond due e, y holds a y-bond due e, no longer y holds a z-bond due f, x holds a z-bond due f and x knows z.\nEnvironment: e has come, for x.'),
]
# The same for a contract of the digital sphere only.
RULES_DIG = [
    ('*', '*', 'Knowledge', 'Identity'),
    ('*', '*', 'Forwarding', 'Signing'),
    ('AI Agents', '*', 'Enter: ', 'Create: '),
    ('AI Agents', 'logic-pragmas.txt', "Make guardian: Guardians:2 Make guardian, only if Alf holds the attestation Proof, and then Bob holds a record of Alf's attestation Proof.",
     'Make guardian: Guardians:2 Make guardian, only if Alf holds the attestation Proof.'),      # GAI T18, 2026-12-19, item 1: since Make guardian requires friends, Bob holds the record
    ('Encounters', 'logic-pragmas.txt', ' (GSC, From Grassroots Contract to Grassroots App, https://arxiv.org/abs/2609.06231).', '.'),     # GSA T13, 2026-12-19
    ('Services', 'logic-pragmas.txt', ' (GSC, From Grassroots Contract to Grassroots App, https://arxiv.org/abs/2609.06231).', '.'),
    # AI Agents inherits from Warded Signing: an AI agent signs and forwards by its judgement, as any ward allowed it.
    ('AI Agents', 'contract.txt', 'AI Agents inherits from Guardians and Signing (', 'AI Agents inherits from Warded Signing ('),
    ('AI Agents', 'contract.txt', 'The *developer* of an AI agent is the signer of its code.',
     'The *developer* of an AI agent is the signer of its code. The judgement of an AI agent is by its code.'),
    ('AI Agents', 'logic-pragmas.txt', 'AI Agents unites a renaming of Guardians and Signing, and extends and augments the union (',
     'AI Agents renames Warded Signing, and extends and augments it ('),
    ('AI Agents', 'logic-pragmas.txt', 'The *developer* of an AI agent is the signer of its code.',
     'The *developer* of an AI agent is the signer of its code. The judgement of an AI agent is by its code.'),
    ('AI Agents', 'logic-pragmas.txt', 'Agent sign: Alf may create Item by signing it, provided Alf is an AI agent, Alf holds the attestation Proof and Alf has Alice as a guardian. Agent forward: Alf may forward Item to Bob, adding its signature to the signatures Item carries, provided Alf is an AI agent, Alf holds the attestation Proof, Alf has Alice as a guardian, Alf holds the item Item and Alf and Bob are friends.',
     'Agent sign: Warded Signing:1 Ward sign, only if Alf holds the attestation Proof. Agent forward: Warded Signing:2 Ward forward, only if Alf holds the attestation Proof. Forward to an AI agent: Warded Signing:3 Forward to a ward.'),      # GAI T18, 2026-12-19: Alice takes Forward to an AI agent, not Alf
    ('AI Agents', 'logic-pragmas.txt', 'Renaming of Guardians:', 'Renaming of Warded Signing:'),
    # GAI T18, 2026-12-19, for Definition Syntax W7: Alice, the guardian, holds both records, and is the initiator
    ('AI Agents', 'logic-pragmas.txt', 'AI agents befriend: Guardians:4 Wards befriend, only if Alf holds the attestation Proof and Will holds the attestation Seal.',
     "AI agents befriend: Guardians:4 Wards befriend, only if Alf holds the attestation Proof, Will holds the attestation Seal, Alice holds a record of Alf's attestation Proof and Alice holds a record of Will's attestation Seal."),
    ('AI Agents', 'logic-pragmas.txt', 'AI agents of one guardian befriend: Guardians:4 Wards of one guardian befriend, only if Alf holds the attestation Proof and Will holds the attestation Seal.',
     "AI agents of one guardian befriend: Guardians:4 Wards of one guardian befriend, only if Alf holds the attestation Proof, Will holds the attestation Seal, Alice holds a record of Alf's attestation Proof and Alice holds a record of Will's attestation Seal."),
    # GSA T13, 2026-12-19, for Definition Syntax W7: Bob holds the link by Mail under Name (GNA's box: "by her email address and name if not")
    ('Directory', 'logic-pragmas.txt', "Bob may look Alice up on Dora's page, provided", "Bob may look Alice up on Dora's page by Mail under Name, provided"),
    ('Directory', 'logic-pragmas.txt', 'Bob may look Alice up with Dora by address, provided', 'Bob may look Alice up with Dora by Mail under Name by address, provided'),
    ('Directory', 'logic-pragmas.txt', 'y holds an invitation link of x from d = holds_link(y,x,d).', 'y holds an invitation link of x from d by e under m = holds_link(y,x,d,e,m).'),
    ('Directory', 'logic-pragmas.txt', "After y looks x up on d's page: y holds an invitation link of x from d.", "After y looks x up on d's page by e under m: y holds an invitation link of x from d by e under m."),
    ('Directory', 'logic-pragmas.txt', 'After y looks x up with d by address: y holds an invitation link of x from d.', 'After y looks x up with d by e under m by address: y holds an invitation link of x from d by e under m.'),
    # Udi, 2026-12-19 09:37 UTC, to Spheres T1's q3: no citation of GSC in the first lines
    ('AI Agents', '*', ' (GSC, From Grassroots Contract to Grassroots App, https://arxiv.org/abs/2609.06231)', ''),
    ('Provenance Groups', '*', ' (GSC, From Grassroots Contract to Grassroots App, https://arxiv.org/abs/2609.06231)', ''),
    # GAI T18, 2026-12-19 09:58 UTC (spheres/review-2026-12-19/GAI/agent-message/pragmas-for-calculus-t30.txt): the befriend record (W7), Agent message by judgement (W5); Agent sign and forward have the guardian by Warded Signing (GAI T18, 16:07 UTC)
    ('AI Agents', 'logic-pragmas.txt', 'AI agent befriend: Guardians:3 Ward befriend, only if Alf holds the attestation Proof.', "AI agent befriend: Guardians:3 Ward befriend, only if Alf holds the attestation Proof and Alice holds a record of Alf's attestation Proof."),
    ('Provenance Groups', 'logic-pragmas.txt', 'Agent message: Alf may send Text to Bob, provided Alf is an AI agent, Alf holds the attestation Proof, Alf has Alice as a guardian, Alf holds the item Text and Alf and Bob are friends.', 'Agent message: Alf sends Text to Bob by judgement, provided Alf is an AI agent, Alf is not retired, Alf is allowed the act AgentMessage, Alf holds the attestation Proof, Alf has Alice as a guardian, Alf holds the item Text, Alf and Bob are friends and Alf judges to send Text to Bob.'),
    ('Provenance Groups', 'logic-pragmas.txt', 'Logic pragmas.\n', 'Logic pragmas.\nVocabulary: z judges to send t to y = judges_message(z,t,y); z has sent t to y = sent(z,t,y).\nComputable: z judges to send t to y.\nAfter x sends t to y by judgement, which requires x has not sent t to y: y has the message t from x, y holds the item t and x has sent t to y.\n'),
    ('Encounters', 'contract.txt', ' (GSC, From Grassroots Contract to Grassroots App, https://arxiv.org/abs/2609.06231)', ''),
    ('Services', 'contract.txt', ' (GSC, From Grassroots Contract to Grassroots App, https://arxiv.org/abs/2609.06231)', ''),
    # Udi's Part C, item 10 (Maths #37, 2026-12-19 07:51 UTC): an act requires each fact it ends; Grassroots-Audit 301, test 3 (GSA T13, GM T2)
    ('Encounters', 'logic-pragmas.txt', "After x closes x's place: no longer x has declared the place open.", "After x closes x's place, which requires x has declared the place open: no longer x has declared the place open."),
    ('Rendezvous', 'logic-pragmas.txt', 'After y presents n of x to d: no longer d has n registered for x,', 'After y presents n of x to d, which requires d has n registered for x: no longer d has n registered for x,'),
    ('Directory', 'logic-pragmas.txt', 'After x delists from d by e under m on its page: no longer', 'After x delists from d by e under m on its page, which requires d lists x by e under m on its page: no longer'),
    ('Directory', 'logic-pragmas.txt', 'After x delists from d by e under m off its page: no longer', 'After x delists from d by e under m off its page, which requires d lists x by e under m off its page: no longer'),
    ('Anonymous Rendezvous', 'logic-pragmas.txt', 'd has the keys k and l presented by x = presented_keys(d,k,l,x).', 'd has the keys k and l presented by x = presented_keys(d,k,l,x); x has the address of y by k and l from d = address_by(x,y,k,l,d).'),
    ('Anonymous Rendezvous', 'logic-pragmas.txt', 'After d matches x and y on k and l, which requires x does not have the address of y and y does not have the address of x: no longer d has the keys k and l presented by x, no longer d has the keys l and k presented by y, x has the address of y and y has the address of x.', 'After d matches x and y on k and l, which requires that d has the keys k and l presented by x and d has the keys l and k presented by y: no longer d has the keys k and l presented by x, no longer d has the keys l and k presented by y, x has the address of y by k and l from d and y has the address of x by l and k from d.'),     # the server in the address (Audit 312; GSA T13 and GM T2, 2026-12-19 10:04 UTC)
    ('Anonymous Matching', 'logic-pragmas.txt', 'Post and Reply posts, Key and Pair one-time keys.', 'Post, Reply and Other posts, Key and Pair one-time keys.'),
    ('Anonymous Matching', 'logic-pragmas.txt', 'Meet: Matching:2, only if Alice has the address of Carol and Carol has the address of Alice.', 'Meet: Matching:2, only if Post carries the public key of Key, Other carries the public key of Pair, Alice has the address of Carol by Key and Pair from Dave, Carol has the address of Alice by Pair and Key from Dave and Dave is named by the one of Post and Other whose public key has the smaller hash.'),
    # Maths #37, 2026-12-19 15:34 UTC, at Udi's 15:30 UTC "ok, apply all changes and push": docs/marked-changes-68-2026-12-19.md of the Calculus repo, items 13 to 17 and 20
    ('Promoted Community Market', '*', 'An *offer* is a listing of Community Market,', 'An *offer* is a listing of Digital Community Market,'),     # item 13
    ('Encounters', 'contract.txt', '1. ■ Open place: Alice may declare the place she is in open. Close place: Alice may close it.', '1. ■ Open place: Alice may declare her place open, and so consent to Encounter while it stays open; it stays open wherever she goes. Close place: Alice may close it.'),     # item 14
    ('Encounters', 'contract.txt', '2. ■ Encounter: Alice and Bob, nearby each other, who have both declared the place open, come to know each other.', '2. ■ Encounter: Alice and Bob, nearby each other, who have both declared their places open, come to know each other, by the consent each gave at Open place.'),
    ('Directory', 'contract.txt', "List me: Alice may list herself with Dora by an email address of hers that Dora verified, with a name if she chooses, shown on Dora's page or not; her app then keeps Dora supplied with invitation links of hers.", "List me: Alice may list herself with Dora by an email address of hers, with a name if she chooses, shown on Dora's page or not, with the consent of Dora. Dora consents by its judgement, when allowed (Digital Guardians:2 Allow), once it has verified the email address as Alice's."),     # item 15
    # Dora consents by its judgement, in the form of Ward sign (Calculus T30, for GSA T13)
    ('Directory', 'logic-pragmas.txt', "List me: Alice may list with Dora by Mail under Name on its page, with the consent of Dora, provided Dora is a directory and Alice knows Dora. List me unshown: Alice may list with Dora by Mail under Name off its page, with the consent of Dora, provided Dora is a directory and Alice knows Dora. Dora consents having verified Mail as an email address of Alice. Alice lists with a name if she chooses, shown on Dora's page or not, and her app then keeps Dora supplied with invitation links of hers.", "List me: Alice may list with Dora by Mail under Name on its page, provided Dora is a directory, Alice knows Dora, Dora is not retired, Dora is allowed the act ListMe and Dora judges by ListMe to list Alice by Mail under Name. List me unshown: Alice may list with Dora by Mail under Name off its page, provided Dora is a directory, Alice knows Dora, Dora is not retired, Dora is allowed the act ListMe and Dora judges by ListMe to list Alice by Mail under Name. Dora judges so once it has verified Mail as an email address of Alice. Alice lists with a name if she chooses, shown on Dora's page or not."),
    ('Directory', 'logic-pragmas.txt', 'y holds an invitation link of x from d by e under m = holds_link(y,x,d,e,m).', 'y holds an invitation link of x from d by e under m = holds_link(y,x,d,e,m); d judges by k to list x by e under m = judges_list(d,k,x,e,m).\nComputable: d judges by k to list x by e under m.'),
    # Q: Alice, the guard of Delist me, is the agent of a literal (Calculus T30, for GSA T13)
    ('Directory', 'logic-pragmas.txt', 'Delist me: Alice may delist from Dora by Mail under Name on its page.', 'Delist me: Alice may delist from Dora by Mail under Name on its page, provided Alice knows Dora.'),
    ('Directory', 'logic-pragmas.txt', 'Delist me unshown: Alice may delist from Dora by Mail under Name off its page.', 'Delist me unshown: Alice may delist from Dora by Mail under Name off its page, provided Alice knows Dora.'),
    ('Public Websites', 'contract.txt', "Adopt: Alice, who has opened her website, may adopt Mira, with the consent of Mira, under a web address that is free with Mira; Mira then holds a copy of her public pages.", "Adopt: Alice, who has opened her website and knows Mira, may adopt Mira, with the consent of Mira, under a web address that is free with Mira. Mira consents by its judgement, when allowed (Digital Guardians:2 Allow); Mira then holds a copy of her public pages."),     # item 16
    ('Public Websites', 'contract.txt', 'Abandon: Either Alice or Mira may end the adoption;', 'Abandon: Alice may end the adoption, and so may Mira, when allowed, by its judgement;'),
    # GW, its Logic pragmas of item 16 (GLP 23021d599, docs/spheres-review-2026-12-19/for-maths37/q6/GW-public-websites-2.md, items 2 to 4)
    ('Public Websites', 'logic-pragmas.txt', 'Adopt: Alice may adopt Mira under Addr with Pages, with the consent of Mira, provided Alice is a person, Alice has opened her website and Mira is a mirroring server.', 'Adopt: Alice may adopt Mira under Addr with Pages, provided Alice is a person, Alice has opened her website, Alice knows Mira, Mira is a mirroring server, Mira is not retired, Mira is allowed the act Adopt and Mira judges by Adopt to adopt Alice under Addr.'),
    ('Public Websites', 'logic-pragmas.txt', 'Drop: Mira may drop Alice under Addr with Pages.', 'Drop: Mira drops Alice under Addr with Pages by judgement, provided Mira is not retired, Mira has Carol as a guardian, Mira is allowed the act Drop and Mira judges by Drop to drop Alice under Addr.'),
    ('Public Websites', 'logic-pragmas.txt', 'd holds the copy s of x = mirror_copy(d,x,s).', 'd holds the copy s of x = mirror_copy(d,x,s); d judges by m to adopt x under w = judges_adopt(d,m,x,w); d judges by m to drop x under w = judges_drop(d,m,x,w).\nComputable: d judges by m to adopt x under w; d judges by m to drop x under w.'),
    ('Public Websites', 'logic-pragmas.txt', 'After d drops x under w with s:', 'After d drops x under w with s by judgement:'),
    ('Provenance Groups', 'contract.txt', '1. ■ Agent message: An AI agent may send a message to a friend (Groups:1).', '1. ■ Agent message: An AI agent, when allowed (Guardians:2 Allow), sends a message to a friend (Groups:1), by its judgement.'),     # item 17
    ('Tennis Courts', 'contract.txt', '4. ■ Withdraw: Carol', '4. ■ Withdraw as partner: Carol'),     # item 20
    ('Tennis Courts', 'logic-pragmas.txt', '4. ■ Withdraw: Carol', '4. ■ Withdraw as partner: Carol'),
    # GSA T13, 16:04 UTC (confirm-7d4052179.md, items 3 and 4), W2
    ('AppStore', 'logic-pragmas.txt', 'After x delists from d p of y:', 'After x delists from d p of y, which requires d lists p of y:'),
    ('AppStore', 'logic-pragmas.txt', "After x withdraws x's declaration of trust in d:", "After x withdraws x's declaration of trust in d, which requires x trusts the store d:"),
    # GM T2, 16:04 UTC (/mnt/project-files/spheres/review-2026-12-19/GM/confirm-7d4052179.md): W7 of Organisation ward acquaint; Q of Tennis Courts:4 and 5, the partner's booking
    ('Tennis Courts', 'logic-pragmas.txt', ', provided Club is an organisation, Club has Alice as an officer, Wendy is a ward and Wendy has Bob as a guardian.', ', provided Club is an organisation and Wendy is a ward.'),
    ('Promoted Matching', 'logic-pragmas.txt', ', provided Orga is an organisation, Orga has Alice as an officer, Wendy is a ward and Wendy has Bob as a guardian.', ', provided Orga is an organisation and Wendy is a ward.'),
    ('Rehearsal Rooms', 'logic-pragmas.txt', ', provided Orga is an organisation, Orga has Alice as an officer, Wendy is a ward and Wendy has Bob as a guardian.', ', provided Orga is an organisation and Wendy is a ward.'),
    ('Tennis Courts', 'logic-pragmas.txt', 'with the consent of Carol, and then Club has Slot of Court partnered by Carol.', 'with the consent of Carol, and then Club has Slot of Court partnered by Carol and Carol has a booking of Slot of Court in Club.'),
    ('Tennis Courts', 'logic-pragmas.txt', '3. ■ Cancel: Booking:2, and then Club has Slot of Court partnered by no one.', '3. ■ Cancel: Booking:2, and then Club has Slot of Court partnered by no one and no one has a booking of Slot of Court in Club.'),
    ('Tennis Courts', 'logic-pragmas.txt', 'in Club, provided Club has Slot of Court booked by Alice, Club has Slot of Court partnered by no one,', 'in Club, provided Alice has a booking of Slot of Court in Club, Club has Slot of Court booked by Alice, Club has Slot of Court partnered by no one,'),
    ('Tennis Courts', 'logic-pragmas.txt', 'After x withdraws from s of r in z: no longer z has s of r partnered by x.', 'After x withdraws from s of r in z: no longer z has s of r partnered by x and no longer x has a booking of s of r in z.'),
    ('Tennis Courts', 'logic-pragmas.txt', 'After x and y partner s of r in z: z has s of r partnered by y.', 'After x and y partner s of r in z: z has s of r partnered by y and y has a booking of s of r in z.'),
]
# The changes of Digital X printed from X: (X, file or '*', the text of X, the text of Digital X).  Each must apply.
DIG_OF = [
    ('Gossip', '*', 'Gossip has a *gossip protocol*', 'Digital Gossip has a *gossip protocol*'),     # Maths #37's file 68, item 12
]


NEW = []     # the rows of NAMES.txt that the spheres add: Identity, Ward and each Digital X


def name(n):
    """A name of a sphere that calculus/NAMES.txt may not have yet: its row, in the table and in NEW."""
    if n not in [r[1] for r in NM.TABLE]:
        fl = n.replace(' ', '-').replace("'", '')
        at = re.sub(r'[^a-z0-9]', '_', fl.lower())
        NM.TABLE.append((n, n, fl, at, at))
        NM._index()
    if n not in [r[1] for r in NEW]:
        NEW.append(next(r for r in NM.TABLE if r[1] == n))


for _n in HELD_ABS + HELD_DIG + list(RENAMED.values()):
    name(_n)


def read(d, n, f):
    p = os.path.join(d, NM.file_of(n), f)
    return open(p, encoding='utf-8').read() if os.path.exists(p) else None


def parents(text):
    """The contracts the first line names: 'N inherits from A, B and C (a reference).', 'N extends A and B.'"""
    l = text.split('\n')[1] if '\n' in text else ''
    t = text.split('\n')[0]
    if not l.startswith(t + ' '):
        return []
    s = re.sub(r' \(.*$', '', l[len(t):]).rstrip('.')
    if re.match(r'^ inherits (?!from )', s) or ' implements ' in s:       # 'Digital X inherits X, and inherits from Digital P': X is of the abstract sphere
        s = re.split(r' inherits from | is a subcontract of ', s, maxsplit=1)[1] if re.search(r' inherits from | is a subcontract of ', s) else ''
    return [n for _, _, n in NM.find(s, [r[1] for r in NM.TABLE])]


def rename(text, of):
    """Each name of `of` where it names a contract: in the first line, in a citation NAME:n, and in 'Renaming of NAME'."""
    alt = '|'.join(re.escape(n) for n in sorted([r[1] for r in NM.TABLE], key=lambda n: -len(n)))
    one = lambda m: of.get(m.group(1), m.group(1)) + m.group(2)
    ls = text.split('\n')
    if len(ls) > 1:
        m = re.search(r'^(.*?)((?: \(.*)?\.?)$', ls[1])       # the first line, a reference in parentheses apart
        if m and ls[1].startswith(ls[0] + ' '):
            ls[1] = re.sub(r"(?<![A-Za-z0-9'-])(%s)()(?![A-Za-z0-9'-])" % alt, one, m.group(1)) + m.group(2)
    out = '\n'.join(ls)
    out = re.sub(r"(?<![A-Za-z0-9'-])(%s)(:\d+)" % alt, one, out)
    return re.sub(r"(Renaming of )(%s)(?![A-Za-z0-9'-])" % alt, lambda m: m.group(1) + of.get(m.group(2), m.group(2)), out)


def apply(n, f, text, rules):
    for who, fl, old, new in rules:
        if who not in ('*', n) or fl not in ('*', f):
            continue
        if who == '*':
            text = rename(text, {old: new})
        else:
            if old not in text:
                raise SystemExit("spheres.py: the rule of %s, %s, does not apply: %r" % (n, f, old[:60]))
            text = text.replace(old, new)
    if f == 'logic-pragmas.txt':        # the Calculus at 218883b: 'Computable: phrase, ...' declares a computable phrase (Maths #37, Udi 2026-12-19 07:51 UTC)
        text = re.sub(r'(?m)^Environment: ', 'Computable: ', text)
    return text


def plan():
    """(abstract, digital, how): the files of each sphere, name -> {file: text}, and a line a contract."""
    main = {r[1] for r in NM.TABLE if read(SRC, r[1], 'contract.txt') is not None}
    par = {n: parents(read(SRC, n, 'contract.txt')) for n in main}
    only = set(SEEDS)
    while True:
        more = {n for n in main if n not in only and n not in GONE and any(p in only or p in ('Children', 'Secure Friendship') for p in par[n])}
        if not more:
            break
        only |= more
    abstract, digital, how = {}, {}, []
    for n in HELD_ABS:
        abstract[n] = {f: read(ABS, n, f) for f in FILES}
        if abstract[n]['contract.txt'] is None:
            raise SystemExit("spheres.py: %s is held, and calculus/abstract/%s/contract.txt is not written" % (n, NM.file_of(n)))
        how.append((n, 'abstract', 'held'))
    for n in sorted(main - only - set(GONE) - set(HELD_ABS)):
        a = RENAMED.get(n, n)
        abstract[a] = {f: apply(n, f, t, RULES) for f in FILES for t in [read(SRC, n, f)] if t is not None}
        if a != n:
            abstract[a] = {f: a + t[len(n):] for f, t in abstract[a].items()}       # its title
        how.append((a, 'abstract', 'main' if a == n else 'main, where it is ' + n))
    apar = {n: parents(abstract[n]['contract.txt']) for n in abstract}
    for n in abstract:
        for p in apar[n]:
            if p not in abstract:
                raise SystemExit("spheres.py: %s of the abstract sphere inherits from %s, which is not of it" % (n, p))
    # Digital X for each abstract X that the digital sphere needs.
    need, todo = set(), list(ALSO) + sorted(abstract)      # Digital X for every X of the abstract sphere (Udi, 2026-12-19 09:26 UTC, to Spheres T1's q2)
    for n in only:
        todo += [p for p in [{'Knowledge': 'Identity', **RENAMED}.get(q, q) for q in par[n]] if p in abstract]
    while todo:
        n = todo.pop()
        if n not in need:
            need.add(n)
            todo += apar[n]
    dname = {n: 'Digital ' + n for n in need}
    for n in sorted(need):
        name(dname[n])
    for n in HELD_DIG:
        digital[n] = {f: read(DIG, n, f) for f in FILES}
        if digital[n]['contract.txt'] is None:
            raise SystemExit("spheres.py: %s is held, and calculus/digital/%s/contract.txt is not written" % (n, NM.file_of(n)))
        how.append((n, 'digital', 'held'))
    di = digital['Digital Identity']['contract.txt'].split('\n')
    it = abstract['Identity']['contract.txt'].rstrip('\n').split('\n')
    if di[1] != 'Digital Identity inherits Identity.':
        raise SystemExit("spheres.py: Digital Identity's first line is not 'Digital Identity inherits Identity.'")
    # the text the tools read: Identity's, with the digital proxy of Digital Identity (Digital Grassroots Contracts 2165a24, Section 2)
    full = [di[0], di[1], it[1], it[2] + ' ' + di[2], 'Alice, Bob and Carol are persons, and Mac a ward.'] + it[4:] + di[4:]
    digital['Digital Identity'] = dict(digital['Digital Identity'], **{SHORT: digital['Digital Identity']['contract.txt'], 'contract.txt': '\n'.join(full)})
    for n in sorted(need):
        d = dname[n]
        if d in HELD_DIG:
            continue
        fs = {}
        for f in FILES:
            t = abstract[n].get(f)
            if t is None:
                continue
            ls = rename(t, dname).split('\n')       # in the Logic pragmas the first line keeps its relations, of the Digital contracts
            ls[0] = d
            if f == 'logic-pragmas.txt' and len(ls) > 1:      # and no paper of the abstract contract (GO T18 items 2 to 5, GSA T13, 2026-12-19)
                ls[1] = re.sub(r' \([^()]*\)\.$', '.', ls[1])
            ps = [dname[p] for p in apar[n]]
            lst = ps[0] if len(ps) == 1 else ', '.join(ps[:-1]) + ' and ' + ps[-1] if ps else ''
            if f == 'contract.txt':
                rel = ', and is a subcontract of ' if ' is a subcontract of ' in t.split('\n')[1] else ', and inherits from '     # GRH item 3 (Udi 2026-12-19 09:37 UTC)
                ls[1] = '%s inherits %s%s.' % (d, n, rel + lst if ps else '')
            t = '\n'.join(ls)
            for x, fl, old, new in DIG_OF:
                if x == n and fl in ('*', f):
                    if old not in t:
                        raise SystemExit("spheres.py: the rule of %s, %s, does not apply: %r" % (d, f, old[:60]))
                    t = t.replace(old, new)
            fs[f] = t      # Digital Notes has the definition of Notes (Maths #38, 2026-12-19 18:24 UTC, item 2 (d))
            if f == 'contract.txt':
                fs[SHORT] = '\n'.join(ls[:2]) + '\n'      # the first line only, written in the sphere; the tree has the text
        digital[d] = fs
        how.append((d, 'digital', 'digital of ' + n))
    for n in sorted(only):
        fs = {}
        for f in FILES:
            t = read(SRC, n, f)
            if t is not None:
                fs[f] = rename(apply(n, f, t, RULES_DIG), dname)
        digital[n] = fs
        how.append((n, 'digital', 'main'))
    for n in digital:
        for p in parents(digital[n]['contract.txt'] or ''):
            if p not in digital:
                raise SystemExit("spheres.py: %s of the digital sphere inherits from %s, which is not of it" % (n, p))
    return abstract, digital, how


IFP = 'interface-pragmas.txt'
SHORT = 'first-line'     # the contract.txt of Digital X as the sphere writes it: its title and its first line
# Interface pragmas an owner sent for a contract whose text on main has none: name -> lines
IFP_SENT = {
    # GSA T13, 2026-12-19 10:39 UTC (/mnt/project-files/gsa/t13-2026-12-17/maths37/anonymous-rendezvous-interface-pragmas.txt); Match, Dave's, has no line
    # GFF T8, 2026-12-19 10:40 UTC (spheres/review-2026-12-19/GFF/interface-pragmas.md): no person wills Shorten, Redundant point or Back forward; the heading alone
    'Short Feeds': [], 'Resilient Feeds': [], 'Backchannel Feeds': [],
    'Anonymous Rendezvous': ['Look: \U0001f6f0\ufe0f, network', 'Present: Alice [Present]'],
    # GAI T18, 18:55 UTC (/mnt/project-files/spheres/review-2026-12-19/GAI/confirm-4cc849173/): Create in place of Enter, no line for acts by judgement
    'AI Agents': ['Known AI agents: the attestation records Alice holds.', 'Guardian decisions: Decider [End guardian] <person>', "  Codecider: Decider asks to end Bob's guardianship of your AI agent Alf.", '  Bob [Resign] [Guardian unfriend]', '  Decider [Allow] <act> [Disallow] <act>', 'Retire: Decider [Retire]', '  Codecider: Decider asks to retire your AI agent Alf.', 'AI acts: Alice [Create] <name>', '  Decider [Make guardian] <person>', '  Bob: Decider asks you to be a guardian of the AI agent Alf.', '  Codecider: Decider asks that Bob be a guardian of your AI agent Alf.', '  Bob [AI agent acquaint] <AI agent>', '  Alf: Bob wishes that you know each other.', '  Alice [AI agent befriend] <AI agent>', '  Alf: Alice asks that you and Bob befriend.', '  Bob: Alice asks that you and her AI agent Alf befriend.', '  Alice [AI agent unfriend] <AI agent> <person>', '  Alf [AI agent end]', '  Alf [AI agents acquaint] <AI agent>', '  Will: Alf wishes that you know each other.', '  Alice [AI agents befriend] <AI agent>', '  Alf: Alice asks that you and Will befriend.', '  Will: Alice asks that you and Alf befriend.', '  Bob: Alice asks that Alf and your AI agent Will befriend.', '  Alice [AI agents of one guardian befriend] <AI agent> <other AI agent>', '  Alf: Alice asks that you and Will befriend.', '  Will: Alice asks that you and Alf befriend.', '  Alice [Sign] <text> [Forward]', '  Alice [Forward to an AI agent] <item> <AI agent>'],
    'Provenance Groups': ['Agent message: Alice [Message]', '  Bob [Post]', '  Alice [Post own]', 'Post forward: Bob [Post forward]'],
    # Calculus T30, 2026-12-19, for Spheres T1's request of 10:39 UTC (record of Digital Grassroots Contracts, item 26, open 21): the acts of the clauses, in the form of Guardians'; an act by judgement has no button
    'Ward': ['Wards: those Alice is a guardian of.', 'Create: Alice [Create] <name>', 'Retire: Alice [Retire] <ward>', 'Undertake: Alice [Undertake] <ward> <contract>'],
    'Warded Signing': ['Forward to a ward: Alice [Forward to a ward] <item> <ward>'],
    'Digital Children': ['Children: those Carol is a parent of.',
        'Create: Carol [Create] <person>', '  Alice: Carol asks to create your digital proxy.',
        'Parents: Carol [Make parent] <child> <person>', '  Dave: Carol asks you to be a parent of Alice.', '  Alice: Carol asks that Dave be your parent.',
        '  Dave [Resign] <child>', '  Carol [End parent] <child> <person>',
        "A minor's acquaintances: Alice [Child acquaint] <person>", '  Bob: Alice wishes that you know each other.', '  Carol: Alice asks that she and Bob know each other.',
        '  Alice [Children acquaint] <person>', '  Bob: Alice wishes that you know each other.', '  Carol: Alice asks that she and Bob know each other.', '  Dave: Alice asks that she and your child Bob know each other.',
        '  Alice [Children of one parent acquaint] <person>', '  Bob: Alice wishes that you know each other.', '  Carol: Alice asks that she and Bob know each other.',
        "A minor's friendships: Alice [Child befriend] <person>", '  Bob: Alice asks that you befriend.', '  Carol: Alice asks that she and Bob befriend.',
        '  Alice [Children befriend] <person>', '  Bob: Alice asks that you befriend.', '  Carol: Alice asks that she and Bob befriend.', '  Dave: Alice asks that she and your child Bob befriend.',
        '  Alice [Children of one parent befriend] <person>', '  Bob: Alice asks that you befriend.', '  Carol: Alice asks that she and Bob befriend.',
        '  Carol [Child unfriend] <child> <person>',
        "A minor's groups: Alice [Child create group] <name>", '  Carol: Alice asks to create a group.',
        '  Alice [Child join] <group> <person>', '  Bob: Alice asks you to join the group.', '  Dave: Alice asks that your child Bob join the group.',
        '  Alice [Parent join] <group> <child>', '  Bob: Alice asks you to join the group.',     # CSSN T22, 16:05 UTC
        '  Alice [Children join] <group> <person>', '  Bob: Alice asks you to join the group.', '  Carol: Alice asks that Bob join her group.', '  Dave: Alice asks that your child Bob join the group.',
        '  Alice [Children of one parent join] <group> <person>', '  Bob: Alice asks you to join the group.', '  Carol: Alice asks that Bob join her group.',
        '  Carol [Child leave] <child> <group>', '  Carol [Parent close] <child> <group>',
        'Of age: Carol [Of age] <child>'],
}
for _f in ('interface-sent-gm.json',):       # GM T2, 2026-12-19 10:48 UTC (spheres/review-2026-12-19/GM/interface-pragmas.md): its 20 contracts
    IFP_SENT.update(json.load(open(os.path.join(os.path.dirname(os.path.abspath(__file__)), _f), encoding='utf-8')))
IFP_NONE = {'Separating Distrust'}     # no Interface pragmas: GGGA T5 withdrew its lines, 2026-12-19 10:45 UTC, as main has none
IFP_RULES = {     # an act renamed in a sphere (Maths #37's file 68, item 19)
    'Guardians': [('Enter: Alice [Enter] <name>', 'Create: Alice [Create] <name>'), ('  Wendy: Alice asks to be your guardian.', None),
                  ('  Bob [Resign] [Guardian unfriend]', '  Bob [Resign] [Guardian unfriend]\n  Decider [Allow] <act> [Disallow] <act>')],     # Allow and Disallow of Guardians:2 (GAI T18, 18:55 UTC)     # Guardians:1 is Create, which asks no one (GW T4 through Spheres T1, 18:49 UTC)
    'Public Websites': [('  Mira: Alice asks you to hold a copy of her public pages.', None), ('  Mira [Drop]', None)],     # GW T4, 18:49 UTC: Mira consents and drops by its judgement (file 68, item 16)
    'Directory': [('  Alice [Delist me] <dora> [Delist me unshown] <dora>', '  Alice [Delist me] <mail> <name> [Delist me unshown] <mail> <name>')],     # GSA T13, 16:04 UTC, item 5
    'Community Market': [('Listing: Bob [Post] <listing>', 'Listing: Bob [Post listing] <listing>\n  Bob [Send listing]')],     # Send listing, the sender's act (GO T18, 16:11 UTC)
    'Lodging': [('Listing: Bob [Post] <listing>', 'Listing: Bob [Post listing] <listing>\n  Bob [Send listing]')],
    'Gigs': [('Job: Alice [Post] <job>', 'Job: Alice [Post job] <job>\n  Alice [Send job]')],
}
NO_ACT = {'Identity': ['Establish']}     # Interface pragmas of an act the sphere's contract does not have: Identity has no Establish (vGLP T40, OSPM item 8)


def interface_of(text):
    """The Interface pragmas of an owner's programs/<dir>/NAME.txt: the lines after its heading 'Interface pragmas', to
    the next heading of pragmas or its end."""
    out, on = [], False
    for l in text.split('\n'):
        if re.match(r'^(Interface |Implementation |Logic )?[Pp]ragmas\b', l):
            on = l.startswith('Interface pragmas')
            continue
        if on and l.strip() and not l.startswith('%'):
            out.append(l.rstrip())
    return out


def interfaces(abstract, digital, dname):
    """interface-pragmas.txt of each contract of the two spheres whose owner's text on GLP main has Interface pragmas
    (Spheres T1 for vGLP T40, 2026-12-19: 'carry the owners' Interface pragmas into each sphere contract'): the abstract
    X has X's, Digital X has them too, and a contract of the digital sphere alone its own."""
    try:
        import owners
        files = owners.owner_files('origin/main')
    except Exception:
        return
    def text_of(n):
        if n in IFP_NONE or n[len('Digital '):] in IFP_NONE:
            return None
        if n in IFP_SENT:
            return IFP_SENT[n]
        f = files.get(NM.file_of(n)) or files.get(NM.glp_name(n)) or files.get(n) or files.get({'Identity': 'Knowledge', 'Signing': 'Forwarding'}.get(n, n))
        if not f:
            return None
        ls, drop = interface_of(f[2]), NO_ACT.get(n, [])
        keep, skip = [], False
        for l in ls:
            if not l.startswith(' '):
                skip = any(l.startswith(a + ':') for a in drop)
            if not skip:
                keep.append(l)
        for old, new in IFP_RULES.get(n, []):
            if old not in keep:
                raise SystemExit("spheres.py: the Interface rule of %s does not apply: %r" % (n, old))
            if new is None:
                keep.remove(old)
            else:
                keep[keep.index(old)] = new
        return keep or None
    for n in abstract:
        ls = text_of(n)
        if ls is not None:
            abstract[n][IFP] = '\n'.join([n, 'Interface pragmas.'] + ls) + '\n'
            d = dname.get(n)
            if d in digital:
                digital[d][IFP] = '\n'.join([d, 'Interface pragmas.'] + IFP_SENT.get(d, ls)) + '\n'
    for n in digital:
        if IFP not in digital[n]:
            ls = text_of(n)
            if ls is not None:
                digital[n][IFP] = '\n'.join([n, 'Interface pragmas.'] + ls) + '\n'


def spheres_txt(how):
    head = ["The contracts of the two spheres, a line a contract: its name, its sphere, and how its files are written",
            "(calculus/tools/spheres.py).  Not in a sphere: " + '; '.join('%s, %s' % kv for kv in sorted(GONE.items())) + '.', ""]
    return '\n'.join(head + ['%s | %s | %s' % h for h in sorted(how, key=lambda h: (h[1], h[0].lower()))]) + '\n'


def main():
    abstract, digital, how = plan()
    interfaces(abstract, digital, {n: 'Digital ' + n for n in abstract})
    out = {os.path.join(ROOT, 'SPHERES.txt'): spheres_txt(how)}
    table = open(os.path.join(ROOT, 'NAMES.txt'), encoding='utf-8').read()
    rows = ''.join(' | '.join(r) + '\n' for r in NEW if ('\n' + ' | '.join(r) + '\n') not in table)
    out[os.path.join(ROOT, 'NAMES.txt')] = table + rows
    for d, cs in ((ABS, abstract), (DIG, digital)):
        for n, fs in cs.items():
            for f, t in fs.items():
                if t is not None and f != SHORT:
                    out[os.path.join(d, NM.file_of(n), f)] = fs.get(SHORT, t) if f == 'contract.txt' else t
    if '--tree' in sys.argv:
        D = sys.argv[sys.argv.index('--tree') + 1]
        for s, cs in (('abstract', abstract), ('digital', digital)):
            r = os.path.join(D, s)
            for sub in ('gr', 'rev'):
                os.makedirs(os.path.join(r, sub), exist_ok=True)
            shutil.copytree(os.path.join(ROOT, 'tools'), os.path.join(r, 'tools'), dirs_exist_ok=True, ignore=shutil.ignore_patterns('__pycache__'))
            open(os.path.join(r, 'NAMES.txt'), 'w', encoding='utf-8').write(out[os.path.join(ROOT, 'NAMES.txt')])
            for n, fs in cs.items():
                for f, sub in (('contract.txt', 'rev'), ('logic-pragmas.txt', 'gr')):
                    if fs.get(f) is not None:
                        open(os.path.join(r, sub, NM.file_of(n) + '.txt'), 'w', encoding='utf-8').write(fs[f])
        print("spheres.py: %s/abstract, %d contracts; %s/digital, %d contracts" % (D, len(abstract), D, len(digital)))
        return
    if '--check' in sys.argv:
        bad = [p for p, t in sorted(out.items()) if not os.path.exists(p) or open(p, encoding='utf-8').read() != t]
        for p in bad:
            print("differs: " + os.path.relpath(p, ROOT))
        print("spheres.py: %d abstract, %d digital, %d files that differ" % (len(abstract), len(digital), len(bad)))
        sys.exit(1 if bad else 0)
    for p, t in out.items():
        os.makedirs(os.path.dirname(p), exist_ok=True)
        open(p, 'w', encoding='utf-8').write(t)
    print("spheres.py: %d abstract, %d digital" % (len(abstract), len(digital)))


if __name__ == '__main__':
    main()
