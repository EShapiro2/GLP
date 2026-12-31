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
    --ref REF, after any of them                reads the owners' texts of GLP at REF (default: HEAD, the commit that the
                                                clone is at, so that the tool and the texts are of one commit)
"""
import json, os, re, shutil, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(ROOT, 'tools'))
import names as NM
import agentfirst
import onesum
import anyeffect
import counted

REF = sys.argv[sys.argv.index('--ref') + 1] if '--ref' in sys.argv else 'HEAD'
SRC, ABS, DIG = (os.path.join(ROOT, d) for d in ('contracts', 'abstract', 'digital'))
FILES = ('contract.txt', 'logic-pragmas.txt')

# The digital sphere only: keys (AI Agents, Anonymous Rendezvous, Anonymous Matching), a machine
# (Services, Rendezvous, Directory).  Secure Friendship waits for SPM.
SEEDS = ['AI Agents', 'Services', 'Rendezvous', 'Directory', 'Anonymous Rendezvous', 'Anonymous Matching']
GONE = {'Knowledge': 'Identity is held in its place',
        'Secure Friendship': 'waits for SPM, Securing People and their Machines',
        'Relay': 'is suspended',     # Udi, 2026-12-30 06:36 UTC: "no, I suggest suspend this contract and mail Dan of the problem"; its text is in contracts/Relay and in GSA's programs/examples/rendezvous/Relay.txt
        'Children': 'is of the Childhood sphere, EShapiro2/Children'}     # Udi, 2026-12-26 22:15 UTC, to Maths #47; its files as they were here are at GLP d47b6a72d
HELD_ABS = ['Homepages', 'Organisation Homepages', 'Ads', 'Booking', 'Central Bank', 'Commercial Bank', 'Community Market', 'Community Network', "Consumers' Cooperative", 'Shareholding Corporation', "Workers' Cooperative", 'Foundation', 'Gigs', 'Partnership', 'Trading Company', 'Stays', 'Warnings', 'Time', 'Place', 'Auction', 'Rides', 'Lodging', 'Financial Organisation', 'Backed Community Bank', 'Mutual Credit', 'Nonprofit', 'Identity', 'Acquaintance', 'Ward', 'Guardians', 'Warded Signing', 'Basic Democratic Organ', 'Organisation', 'Constitution', 'Liquid Cooperative', 'Encounters', 'Local Overlay']     # Organisation, Constitution, Liquid Cooperative: GO T18's Logic pragmas for the approved Organisation, 20:15 UTC (spheres/review-2026-12-20/GO/organisation/)
#      # Homepages: GW's, the text that Udi approved (2026-12-31 09:34 UTC, in Papers Grassroots: "ok"); its pragmas by GW T8 and CSSN T25, programs/gw/Homepages.txt; Organisation Homepages the same (2026-12-31 10:39 UTC), programs/gw/Organisation-Homepages.txt
#      # Stays, Warnings: GCE T7, GLP claude/project-thread-1gjma6 at 3559e8ac1 (2026-12-29 20:29 UTC)
#      # Time, Place: Calculus T32, docs/time-and-place-2026-12-29.md of the Calculus (Udi, 2026-12-29 20:19 UTC, record item 349); Auction, Rides: GRH T5, docs/auction-place-2026-12-29/ of its repo at 440a3f4; Lodging: GO T20, docs/place-2026-12-29/ of its repo
#      # Ads to Trading Company: each predicate with a name of its own, GO T20, docs/names-2026-12-29/ of its repo (Currencies T29, 2026-12-29 21:48 UTC)
#      # Local Overlay: clause 4, Share location (Udi, 2026-12-30 06:39 UTC: "yes"); its Logic pragmas are GRH T5's, docs/algorithms-2026-12-30/ of its repo at 79b1f5a
#      # Encounters: GSA T14, GSG 3235c70, docs/pending-2026-12-26/encounters/ (Digital Grassroots Contracts 8fcd0eb, record item 52)
#      # Basic Democratic Organ: approved-2026-12-20-wards.md step 4 (Udi 09:21 UTC; his yes to write it, 17:58 UTC); its Logic pragmas GO T18 2026-12-21 14:40 UTC
# A contract of calculus/contracts that a sphere has under another name: its title, and each place that names it.
RENAMED = {'Forwarding': 'Signing'}
HELD_DIG = ['Digital Identity']     # no Digital Proxy: a person and their personal machine are one agent (Digital Grassroots Contracts eb118de; Udi 2026-12-26 10:03 and 10:13 UTC).  Both are at the tag digital-proxy-2026-12-26-spheres
# Digital X for these also, which Digital Grassroots Contracts presents.
ALSO = ['Identity', 'Acquaintance', 'Friendship', 'Ward', 'Guardians', 'Groups', 'Signing', 'Warded Signing', 'Gossip', 'Matching', 'Notes', 'Coins',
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
    # its persons are persons, also in a union with wards (GRH T6, 2026-12-30)
    ('Overlay', 'logic-pragmas.txt', 'Alice may point to Bob, provided Alice and Bob are friends.', 'Alice may point to Bob, provided Alice is a person, Bob is a person and Alice and Bob are friends.'),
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
    # GFF T8, 2026-12-19: a pointer to someone, the anonymous variable
    ('Labelled Overlay', 'logic-pragmas.txt', 'Alice, Bob, Carol, Dave and Erin are persons, Erin is possibly any of the others; in clause 2 Carol is possibly Dave.',
     'Alice, Bob, Carol and Dave are persons; in clause 2 Carol is possibly Dave.'),
    ('Labelled Overlay', 'logic-pragmas.txt', 'Bob has a Dave-pointer to Erin.', 'Bob has a Dave-pointer to someone.'),
    ('Resilient Feeds', 'logic-pragmas.txt', 'Alice, Bob, Carol, Dave and Erin are persons, Dave and Erin are possibly any of the others.', 'Alice, Bob and Carol are persons.'),
    ('Resilient Feeds', 'logic-pragmas.txt', 'Alice has a Carol-pointer to Dave, Alice has a Carol-pointer to fewer than d persons, Alice and Bob are friends and Bob has a Carol-pointer to Erin.',
     'Alice has a Carol-pointer to any, Alice has a Carol-pointer to fewer than d persons, Alice and Bob are friends and Bob has a Carol-pointer to any.'),
    # GM T2, 2026-12-19: Tell with a part of the rest of the budget, Rest gone
    ('Gossip', 'logic-pragmas.txt', 'Post a post, Budget, Rest and Part numbers.', 'Post a post, Budget and Part numbers.'),
    ('Gossip', 'logic-pragmas.txt', 'Budget covers the cost of a forward leaving Rest,', 'Budget covers the cost of a forward,'),
    ('Gossip', 'logic-pragmas.txt', 'forwards Post to Bob with Part of Rest.', 'forwards Post to Bob with Part of the rest of Budget.'),
    ('Gossip', 'logic-pragmas.txt', 'n covers the cost of a forward leaving m, for x = covers(x,n,m)', 'n covers the cost of a forward, for x = covers(x,n)'),
    ('Gossip', 'logic-pragmas.txt', 'the gossip protocol forwards p to y with m of n, for x = protocol(x,p,y,m,n)', 'the gossip protocol forwards p to y with m of the rest of n, for x = protocol(x,p,y,n,m)'),
    ('Gossip', 'logic-pragmas.txt', 'n covers the cost of a forward leaving m, for x; the gossip protocol forwards p to y with m of n, for x.',
     'n covers the cost of a forward, for x; the gossip protocol forwards p to y with m of the rest of n, for x.'),
    # GM T4, 2026-12-29: the coins of a post have their denomination, which Keep did not name; and x has one part to take for each forward received, of the budget of that forward, since x may receive a post twice
    ('Promoted Gossip', 'logic-pragmas.txt', 'Alice and Bob are persons, Orga a community, Kept a number.', 'Alice and Bob are persons, Orga a community, Dollar a fiat currency, Budget and Kept numbers.'),
    ('Promoted Gossip', 'logic-pragmas.txt', '1. ■ Post: Gossip:1, and then no longer Alice holds Budget Orga-coins, Alice holds Budget Orga-coins for Post and Alice has a part of Post to take.', '1. ■ Post: Gossip:1, and then no longer Alice holds Budget Dollar-denominated Orga-coins, Alice holds Budget Dollar-denominated Orga-coins for Post and Alice has a part of the budget Budget for Post to take.'),
    ('Promoted Gossip', 'logic-pragmas.txt', '2. ■ Tell: Gossip:2, and then no longer Alice holds Part Orga-coins for Post, Bob holds Part Orga-coins for Post and Bob has a part of Post to take.', '2. ■ Tell: Gossip:2, and then no longer Alice holds Part Dollar-denominated Orga-coins for Post, Bob holds Part Dollar-denominated Orga-coins for Post and Bob has a part of the budget Part for Post to take.'),
    ('Promoted Gossip', 'logic-pragmas.txt', '3. ■ Keep: Alice may take Kept Orga-coins of Post, provided Alice holds the post Post and the gossip protocol leaves Alice Kept of Post.', '3. ■ Keep: Alice may take Kept Dollar-denominated Orga-coins of the budget Budget for Post, provided Alice holds the post Post and Alice sees that the gossip protocol leaves Kept of the budget Budget.'),
    ('Promoted Gossip', 'logic-pragmas.txt', 'Vocabulary: x holds n z-coins for p = post_coins(x,p,z,*n); x has a part of p to take = part_due(x,p); the gossip protocol leaves x n of p = leaves(x,p,n).\nAfter x takes n z-coins of p: no longer x has a part of p to take, no longer x holds n z-coins for p and x holds n z-coins.\nEnvironment: the gossip protocol leaves x n of p.', 'Vocabulary: x holds n c-denominated z-coins for p = post_coins(x,p,z,c,n); x has k parts of the budget n for p to take = part_due(x,p,n,k); x sees that the gossip protocol leaves m of the budget n = leaves(x,n,m).\nx has a part of the budget n for p to take: x has 1 parts of the budget n for p to take.\nAfter x takes m c-denominated z-coins of the budget n for p: no longer x has a part of the budget n for p to take, no longer x holds m c-denominated z-coins for p and x holds m c-denominated z-coins.\nComputable: x sees that the gossip protocol leaves m of the budget n.\nFunctional: x sees that the gossip protocol leaves m of the budget n.\nCounted: x holds n c-denominated z-coins for p; x has k parts of the budget n for p to take.'),
    # GO T18, 2026-12-19, for Definition Well-formed implication (spheres/review-2026-12-19/GO/syntax/fix.md, Section 1; Backed Community Bank:1 is Currencies T27's, GO agreeing)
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
    ('Community Market', 'logic-pragmas.txt', 'the deposit at Total, Orga has the stake at the number S, Bob holds Held Gov-coins, Top is S plus Total and Held is at least Top.', 'the deposit at Total, Alice holds the stake of Orga at the number S, Bob is a seller of Orga, Top is S plus Total and Bob holds Top Gov-coins.'),
    ('Lodging', 'logic-pragmas.txt', 'Send listing: Listing of Bob goes to Alice in Orga, provided Bob has Listing posted in Orga, Bob points to Alice and Alice is a traveller of Orga.', 'Send listing: Bob may send Listing to Alice in Orga, provided Bob is a host of Orga, Bob has Listing posted in Orga, Bob points to Alice and Alice is a traveller of Orga.'),
    ('Lodging', 'logic-pragmas.txt', 'After l of y goes to x in z, which requires', 'After y sends l to x in z, which requires'),
    ('Lodging', 'logic-pragmas.txt', ', Carol is a participant of Gov and Carol accepts a Mark-denominated Gov-coin in payment.', ' and Carol is a traveller of Orga.'),
    ('Lodging', 'logic-pragmas.txt', ' Mark a fiat currency,', ''),
    ('Lodging', 'logic-pragmas.txt', 'the deposit at Total, Orga has the stake at the number S, Bob holds Held Gov-coins, Top is S plus Total and Held is at least Top.', 'the deposit at Total, Bob is a host of Orga, Top is S plus Total and Bob holds Top Gov-coins.'),
    ('Gigs', 'logic-pragmas.txt', 'Send job: Job of Alice goes to Bob in Orga, provided Alice has Job posted in Orga, Alice points to Bob and Bob is a worker of Orga.', 'Send job: Alice may send Job to Bob in Orga, provided Alice is a client of Orga, Alice has Job posted in Orga, Alice holds the stake of Orga at the number S, Alice points to Bob and Bob is a worker of Orga.'),
    ('Gigs', 'logic-pragmas.txt', 'After j of x goes to y in z, which requires', 'After x sends j to y in z, which requires'),
    ('Gigs', 'logic-pragmas.txt', ', Carol is a participant of Gov, Orga has the stake at the number S, Carol holds Kept Gov-coins and Kept is at least S.', ' and Carol is a worker of Orga.'),
    ('Gigs', 'logic-pragmas.txt', ' Kept, Sum,', ' Sum,'),
    ('Gigs', 'logic-pragmas.txt', 'Top is S plus Total and Held is at least Top.', 'Alice holds the stake of Orga at the number S, Top is S plus Total and Bob holds Top Gov-coins.'),
    # GGGA T5, 16:03 UTC (GLP f1c6625, docs/spheres-review-2026-12-19/GGGA/item-4.md): each fact Distrust's acts end is required
    ('Distrust', 'logic-pragmas.txt', "After x declares distrust of x's friend y, which requires x has not declared distrust of y:", "After x declares distrust of x's friend y, which requires x has not declared distrust of y and x and y are friends:"),
    ('Distrust', 'logic-pragmas.txt', "After x withdraws x's declaration of distrust of y:", "After x withdraws x's declaration of distrust of y, which requires x has declared distrust of y:"),
    # GSA T13, 16:04 UTC (/mnt/project-files/gsa/t13-2026-12-17/maths37/confirm-7d4052179.md, items 1 and 2), W2
    ('Programs', 'logic-pragmas.txt', "After x withdraws x's declaration of trust in y as a developer:", "After x withdraws x's declaration of trust in y as a developer, which requires x trusts y as a developer:"),
    ('Programs', 'logic-pragmas.txt', 'After x leaves p of z:', 'After x leaves p of z, which requires x has p of z installed:'),
    # GO T18, 16:11 UTC (/mnt/project-files/spheres/review-2026-12-19/GO/confirm-7d4052179/paperform.py): functions in the Calculus's form, 'Computable:' and 'Functional:', the value last
    ('Community Market', 'logic-pragmas.txt', "p is the customer's release of l on cancellation = cancel_customer(p,l); q is the provider's release of l on cancellation = cancel_provider(q,l)", "p is the customer's release of l on cancellation, for x = cancel_customer(x,l,p); q is the provider's release of l on cancellation, for x = cancel_provider(x,l,q)"),
    ('Community Market', 'logic-pragmas.txt', "Functions: p is the customer's release of l on cancellation; q is the provider's release of l on cancellation.", "Computable: p is the customer's release of l on cancellation, for x; q is the provider's release of l on cancellation, for x.\nFunctional: p is the customer's release of l on cancellation, for x; q is the provider's release of l on cancellation, for x."),
    ('Lodging', 'logic-pragmas.txt', "p is the customer's release of l on cancellation = cancel_customer(p,l); q is the provider's release of l on cancellation = cancel_provider(q,l)", "p is the customer's release of l on cancellation, for x = cancel_customer(x,l,p); q is the provider's release of l on cancellation, for x = cancel_provider(x,l,q)"),
    ('Lodging', 'logic-pragmas.txt', "Functions: p is the customer's release of l on cancellation; q is the provider's release of l on cancellation.", "Computable: p is the customer's release of l on cancellation, for x; q is the provider's release of l on cancellation, for x.\nFunctional: p is the customer's release of l on cancellation, for x; q is the provider's release of l on cancellation, for x."),
    ('Gigs', 'logic-pragmas.txt', "p is the customer's release of j on cancellation = cancel_customer(p,j); q is the provider's release of j on cancellation = cancel_provider(q,j)", "p is the customer's release of j on cancellation, for x = cancel_customer(x,j,p); q is the provider's release of j on cancellation, for x = cancel_provider(x,j,q)"),
    ('Gigs', 'logic-pragmas.txt', "Functions: p is the customer's release of j on cancellation; q is the provider's release of j on cancellation.", "Computable: p is the customer's release of j on cancellation, for x; q is the provider's release of j on cancellation, for x.\nFunctional: p is the customer's release of j on cancellation, for x; q is the provider's release of j on cancellation, for x."),
    ('Rides', 'logic-pragmas.txt', 'p is the release of c to x on arrival = arrival_release(p,c,x); p is the release of c to x on cancellation = cancel_release(p,c,x).', 'p is the release of c to x on arrival, for w = arrival_release(w,c,x,p); p is the release of c to x on cancellation, for w = ride_cancel_release(w,c,x,p).'),
    ('Rides', 'logic-pragmas.txt', 'Functions: p is the release of c to x on arrival; p is the release of c to x on cancellation.\n', ''),
    ('Rides', 'logic-pragmas.txt', "Environment: the fare and the deposit of x's call c are n and m z-coins.", "Computable: the fare and the deposit of x's call c are n and m z-coins; p is the release of c to x on arrival, for w; p is the release of c to x on cancellation, for w.\nFunctional: p is the release of c to x on arrival, for w; p is the release of c to x on cancellation, for w."),
    ('Community Network', 'logic-pragmas.txt', "n is the arbiter's fee of k = arbiter_fee(n,k).", "n is the arbiter's fee of k, for w = arbiter_fee(w,k,n)."),
    ('Community Network', 'logic-pragmas.txt', "Functions: n is the arbiter's fee of k.", "Computable: n is the arbiter's fee of k, for w.\nFunctional: n is the arbiter's fee of k, for w."),
    # GO T18 with GRH T4, 16:26 UTC (/mnt/project-files/spheres/review-2026-12-19/GO/rides-award/fix.md): W7 of Rides:1 Award
    ('Rides', 'logic-pragmas.txt', "only if Alice is a customer of Orga, Bob is a provider of Orga, the fare and the deposit of Alice's call Trip are Sum and Total Gov-coins, Top is S plus Total and Held is at least Top,", "only if Alice is a customer of Orga, Alice holds the stake of Orga at the number S, Bob is a provider of Orga, the fare and the deposit of Alice's call Trip are Sum and Total Gov-coins, Top is S plus Total and Bob holds Top Gov-coins,"),
    # Maths #38, 2026-12-19 18:24 UTC, at Udi's approval of 17:47, 17:52 and 18:20 UTC (Calculus repo f0fa5f1, docs/marked-changes-69 and 70)
    ('Friendship', '*', 'believes him to keep the undertakings he signs under grassroots contracts', 'believes him to keep his undertakings under grassroots contracts'),     # the Calculus at f0fa5f1, sections/01a-english.tex
    ('Warded Groups', 'contract.txt', '3. ■ Ward join: Wendy may join a group (Groups:3) only with the consent of Alice, a guardian of Wendy.', '3. ■ A ward\'s memberships. Ward join: Wendy may join a group (Groups:3) only with the consent of Alice, a guardian of Wendy. Ward withdraw: Alice may end Wendy\'s membership in a group. Retire: Guardians:5, and then every membership of Wendy ends and every group of which she is the leader is closed.'),     # file 69, item 14 (CSSN T22)
    ('Warded Groups', 'logic-pragmas.txt', '3. ■ Join: Groups:3 Join,', '3. ■ A ward\'s memberships. Join: Groups:3 Join,'),
    ('Warded Groups', 'logic-pragmas.txt', 'Retire: Guardians:5 Retire, and then Wendy is a member of no group of anyone and no one has Wendy as a member of any group.', 'Retire: Guardians:5 Retire, and then Wendy is a member of no group of anyone, no one has Wendy as a member of any group, Wendy is the leader of no one, Wendy has no one as a member of any group and no one is a member of any group of Wendy.'),     # CSSN's draft, GLP cdac373c7, with 'no one' where the tools read 'no group' of 'x is the leader of g' wrongly
    # Currencies T27, 18:27 UTC (/mnt/project-files/spheres/review-2026-12-19/Currencies/date-at-guard/Bonds-logic-pragmas.diff): the issuer's date, W7 kept (Maths #38, 18:24 UTC, item 3)
    ('Bonds', 'logic-pragmas.txt', 'Day and Term maturity dates, Today a date;', 'Day and Term maturity dates;'),
    ('Bonds', 'logic-pragmas.txt', 'provided Alice knows Bob, the current date is Today for Bob and Day is at most Today. Redeem bond against bond', 'provided Alice knows Bob and Day has come for Bob. Redeem bond against bond'),
    ('Bonds', 'logic-pragmas.txt', 'against a Carol-bond due Term, provided Alice knows Bob, the current date is Today for Bob and Day is at most Today.', 'against a Carol-bond due Term, provided Alice knows Bob and Day has come for Bob.'),
    ('Bonds', 'logic-pragmas.txt', 'the current date is e, for x = today(x,e);', 'the current date is e, for x = today(x,e); e has come, for x = has_come(x,e);'),
    ('Bonds', 'logic-pragmas.txt', 'After x redeems a y-bond due e against a z-bond due f: no longer x holds a y-bond due e, y holds a y-bond due e, no longer y holds a z-bond due f, x holds a z-bond due f and x knows z.', 'After x redeems a y-bond due e against a z-bond due f: no longer x holds a y-bond due e, y holds a y-bond due e, no longer y holds a z-bond due f, x holds a z-bond due f and x knows z.\nEnvironment: e has come, for x.'),
    # File 77 of the Calculus (docs/marked-changes-77-2026-12-20.md, record item 296), approved by Udi 2026-12-20 17:40 UTC; his word for GLP 17:58 UTC (record item 298)
    ('Gossip', 'contract.txt', 'Gossip inherits from Friendship.', 'Gossip is a subcontract of Friendship.'),
    ('Gossip', 'logic-pragmas.txt', 'Gossip extends Friendship.', 'Gossip is a subcontract of Friendship.'),
    ('Websites', 'contract.txt', 'Websites inherits from Friendship.', 'Websites is a subcontract of Friendship.'),
    ('Websites', 'logic-pragmas.txt', 'Websites extends Friendship.', 'Websites is a subcontract of Friendship.'),
    ('Distrust', 'contract.txt', 'Distrust inherits from Friendship.', 'Distrust is a subcontract of Friendship.'),
    ('Distrust', 'logic-pragmas.txt', 'Distrust extends Friendship.', 'Distrust is a subcontract of Friendship.'),
    ('Forwarding', 'contract.txt', 'Signing inherits from Friendship.', 'Signing is a subcontract of Friendship.'),
    ('Forwarding', 'logic-pragmas.txt', 'Signing extends Friendship.', 'Signing is a subcontract of Friendship.'),
    # the author of an item is a fact, which Sign and Ward sign record (GSA T15, 2026-12-30)
    ('Forwarding', 'logic-pragmas.txt', ' = signs_after(x,t,s,r).', ' = signs_after(x,t,s,r); x is the author of t = authored(x,t).'),
    ('Forwarding', 'logic-pragmas.txt', 'x does not hold the item t: x holds the item t.', 'x does not hold the item t: x holds the item t and x is the author of t.'),
    # a ward signs and forwards by Ward sign and Ward forward, when allowed (Warded Signing:1 and 2; Lean Paper T3, 2026-12-30 16:11 UTC)
    ('Forwarding', 'logic-pragmas.txt', 'Alice may create Item by signing it.', 'Alice may create Item by signing it, provided Alice is a person.'),
    ('Forwarding', 'logic-pragmas.txt', 'the signatures Item carries, provided Alice holds', 'the signatures Item carries, provided Alice is a person, Bob is a person, Alice holds'),
    ('Programs', 'contract.txt', 'Programs inherits from Signing (', 'Programs is a subcontract of Signing ('),
    ('Programs', 'logic-pragmas.txt', 'Programs extends Signing (', 'Programs is a subcontract of Signing ('),
    ('Labelled Overlay', 'contract.txt', 'Labelled Overlay inherits from Overlay and Friendship.', 'Labelled Overlay is a subcontract of Overlay.'),
    ('Labelled Overlay', 'logic-pragmas.txt', 'Labelled Overlay unites Overlay and Friendship, and extends and augments the union.', 'Labelled Overlay is a subcontract of Overlay.'),
    ('Separating Distrust', 'contract.txt', 'Separating Distrust inherits from Distrust.', 'Separating Distrust inherits from Distrust and Friendship.'),
    ('Separating Distrust', 'logic-pragmas.txt', 'Separating Distrust weakens Distrust.', 'Separating Distrust unites Distrust and Friendship, and weakens the union.'),
    # Stays:3 (file 77, item 14; Udi 2026-12-19 21:55 UTC): Cancel is Pay of Notes:3 in Coins, Bob a guard whom the interface does not ask (Maths #39, 22:23 UTC)
    # an agent who consents guards the act (the Calculus, Section 2.2, 'with the consent of'); Bob gave this consent at Book
    ('Stays', 'logic-pragmas.txt', ', and Bob must consent, provided', ', with the consent of Bob, provided'),
    # Close ends the membership of the leader, and each other membership ends by an act with no guard of the leader and the member (fixes, 14b; Calculus T32, 2026-12-29)
    ('Groups', 'logic-pragmas.txt', 'Close: Alice may close Grupo by leaving it.', "Close: Alice may close Grupo by leaving it. Close member: Alice ends Bob's membership in the closed Grupo, provided Alice is not the leader of Grupo."),
    ('Groups', 'logic-pragmas.txt', 'no longer x is the leader of g, x has no one as a member of the group g and no one is a member of the group g of x.', "no longer x is the leader of g, no longer x is a member of the group g of x and no longer x has x as a member of the group g.\nAfter x ends y's membership in the closed g: no longer y is a member of the group g of x and no longer x has y as a member of the group g."),
    # Groups: Bob and Carol possibly Alice (file 77); Groups inherits from Friendship and its Unfriend ends the memberships (file 82, item 15, Udi 2026-12-21 14:05 UTC)
    ('Groups', 'logic-pragmas.txt', 'Alice, Bob and Carol are persons, Grupo a group, Text a message, Bob and Carol possibly Alice or one person.', 'Alice, Bob and Carol are persons, Grupo a group, Text a message; in clauses 1 and 4 Bob and Carol are possibly Alice or one person.'),
    # Post and Deliver of Groups:4 have the friendship as a condition (record 215, Udi 2026-12-13 22:29 UTC; audit 332)
    # Post is to a group that its leader has not closed (CSSN T24, 2026-12-29 22:58 UTC, item 7; Grassroots-Audit 230)
    ('Groups', 'logic-pragmas.txt', 'provided Bob is a member of the group Grupo of Alice. Post own:', 'provided Bob is a member of the group Grupo of Alice, Alice is the leader of Grupo and Alice and Bob are friends. Post own:'),
    ('Groups', 'logic-pragmas.txt', 'Alice has the post Text of Bob in Grupo and Alice has Carol as a member of the group Grupo. Deliver leader:', 'Alice has the post Text of Bob in Grupo, Alice has Carol as a member of the group Grupo and Alice and Carol are friends. Deliver leader:'),
    # Labelled Overlay: the pointers of friends by two acts with no guard, in place of Befriend and Unfriend of Friendship (file 77, What follows from it, item 2)
    ('Labelled Overlay', 'logic-pragmas.txt', '4. ■ Friend pointers. Befriend: Friendship:1, and then Alice has a Bob-pointer to Bob and Bob has an Alice-pointer to Alice. Unfriend: Friendship:2, and then no longer Alice has a Bob-pointer to Bob and no longer Bob has an Alice-pointer to Alice.', '4. ■ Friend pointers. Point friend: Alice adds a Bob-pointer to Bob, provided Alice counts Bob as a friend. Unpoint friend: Alice unpoints Bob, provided Alice has a Bob-pointer to Bob and Alice does not count Bob as a friend.'),
    ('Labelled Overlay', 'logic-pragmas.txt', "\nAfter x removes x's w-pointer to y:", "\nAfter x unpoints y: no longer x has a y-pointer to y.\nAfter x removes x's w-pointer to y:"),
    # Meet of Matching:2 has the two conditions of Acquaint of Identity:2 (file 77, What follows from it, item 2)
    ('Matching', 'logic-pragmas.txt', '2. ■ Meet: Alice and Carol may jointly come to know each other, provided Alice has made', '2. ■ Meet: Alice and Carol may jointly come to know each other, provided Alice is a person, Carol is a person, Alice has made'),
    # Ward join of Warded Groups:3, step 3 of the Calculus docs/approved-2026-12-20-wards.md (Udi 2026-12-20 08:00 UTC): the ward is no guard, a guardian of it is
    ('Warded Groups', 'logic-pragmas.txt', 'Ward join: Bob may add Wendy to Grupo, with the consent of Wendy and Alice, provided Bob is the leader of Grupo, Bob is a person, Bob and Wendy are friends, Wendy has Alice as a guardian,', 'Ward join: Bob may add Wendy to Grupo, with the consent of Alice, provided Bob is the leader of Grupo, Bob is a person, Bob and Wendy are friends, Wendy is not a person, Alice is a person, Wendy has Alice as a guardian,'),
    # Organisation, step 4 of the Calculus docs/approved-2026-12-20-wards.md (Udi 2026-12-20 09:21 UTC; its first sentence 15:58 UTC, record item 293); its Logic pragmas are GO's to write again
    ('Organisation', 'contract.txt', "An *organisation* is a ward with *participants*, which include its *officers*, each with a *role*. The *bylaws*, which its founder decides, name the roles of an organisation and say who decides each of its acts and how, their own amendment included.\nAlice and Bob are persons, Orga an organisation.\n1. ■ Found: Alice, or an organisation with the consent of Alice, may create Orga (Guardians:1); Alice is then its first officer.\n2. ■ Acts of the organisation. Propose: An officer, or a person the bylaws name, may propose an act of Orga. Vote: Those who decide the act may vote on it. Act: An officer the bylaws name for the act may take it for Orga after the votes decide it according to the bylaws.\n3. ■ Participation. Join: Bob may become a participant of Orga with the consent of those who decide for Orga. Leave, Expel: Either Bob or those who decide for Orga may end Bob's participation, and with it every role he holds.\n4. ■ Officers. Appoint: Guardians:2, only if Bob is a participant; the decision names his role.\n5. ■ Amend: Those who decide it may amend the bylaws.\n6. ○ Accountability. Orga will be accountable at law for its undertakings where it is a juridical person, and every officer who decided an act of Orga will be accountable for it with Orga.",
     "An *organisation* is a ward with *participants*, which include its *officers*, each a person with a *role* and a guardian of it. An *organ* of an organisation is a ward that is a guardian of it. The *bylaws*, which its founder decides, name the roles and the organs of an organisation and say who decides each of its acts and how, for example any officer, all its officers or an organ, their own amendment included.\nAlice and Bob are persons, Orga an organisation, Will a ward.\n1. ■ Found: Alice, or an organisation with the consent of Alice, may create Orga (Guardians:1); Alice is then its first officer.\n2. ■ Acts of the organisation. Act: An officer or an organ of Orga takes each act of Orga, after it was decided according to the bylaws.\n3. ■ Participation. Join: Bob may become a participant of Orga with the consent of Orga. Leave, Expel: Either Bob or Orga may end Bob's participation, and with it every role he holds.\n4. ■ Officers and organs. Appoint: Guardians:2, only if Bob is a participant; the decision names his role. Establish: Orga may make Will an organ of Orga (Guardians:2).\n5. ■ Amend: Orga may amend the bylaws.\n6. ○ Accountability. Orga will be accountable at law for its undertakings where it is a juridical person, and every person who decided an act of Orga, as an officer or in an organ, will be accountable for it with Orga."),
    # Mutual Credit:1 (Currencies T27, 19:42 UTC, /mnt/project-files/currencies/mutual-credit-w7/; GO T18 agreed 19:43 UTC): W7, Bob given Dollar; written as acts, since an act is cited once (Calculus T32, 2026-12-29)
    ('Mutual Credit', 'logic-pragmas.txt', 'Leave owed nothing: Organisation:3 Leave, only if Orga holds exactly 0 Bob-coins.', 'Leave owed nothing: Bob may end his participation in Orga, provided Bob is not an officer of Orga, Orga holds exactly 0 Bob-coins and Bob holds an Orga-coin.'),
    ('Mutual Credit', 'logic-pragmas.txt', 'Officer leave owed nothing: Organisation:3 Officer leave, only if Orga holds exactly 0 Bob-coins.', 'Officer leave owed nothing: Bob may leave Orga and his office in Orga, provided Orga holds exactly 0 Bob-coins and Bob holds an Orga-coin.'),
    ('Mutual Credit', 'logic-pragmas.txt', 'Bob holds exactly 0 Orga-coins', 'Bob does not hold an any-denominated Orga-coin'),     # 'exactly' is not in the Calculus (Calculus T32, 2026-12-29)
    ('Mutual Credit', 'logic-pragmas.txt', 'Orga holds exactly 0 Bob-coins', 'Orga does not hold an any-denominated Bob-coin'),
    ('*', '*', 'Identity', 'Acquaintance'),     # Maths #42's mail 20:23 UTC, item 3: Acquaintance in place of Identity in each first line (Udi 20:19-20:22 UTC; the Calculus 7c332c5, Section 2.2)
    # a motion has a type of its own: Allow of Guardians:2 is of an act (vGLP T42, 2026-12-29 18:41 UTC)
    ('Charter', 'logic-pragmas.txt', 'Motion an act', 'Motion a motion'),
    ('Foundation', 'logic-pragmas.txt', 'Motion an act', 'Motion a motion'),
    ('Foundation', 'contract.txt', 'Motion an act of Orga', 'Motion a motion'),
    ('Partnership', 'logic-pragmas.txt', 'Motion an act', 'Motion a motion'),
    ('Warnings', 'logic-pragmas.txt', 'Motion an act', 'Motion a motion'),
    # Central Bank:2, file 82 item 14 (Udi 2026-12-21 14:05 UTC): the policy rate goes to each governor; GO T18's Logic pragmas, GLP afe1ea397, docs/spheres-review-2026-12-21/GO/Central-Bank-logic-pragmas.txt
    ('Central Bank', 'contract.txt', '2. ■ Set policy rate: The committee members may set the policy rate for a term.', '2. ■ Set policy rate: The committee members may set the policy rate for a term, and the rate then goes to each governor.'),
    ('Central Bank', 'logic-pragmas.txt', '2. ■ Set policy rate: Alice may set the policy rate of Orga for Term at Rate, provided Alice is a committee member of Orga, Orga holds the votes of at least Votes persons to set the policy rate for Term at Rate, Double is Votes times 2 and Orga has fewer than Double persons in the role Committee. Vote on policy rate: Carol may vote to set the policy rate of Orga for Term at Rate, provided Carol is a committee member of Orga.', '2. ■ Set policy rate: Alice may set the policy rate of Orga for Term at Rate, provided Alice is a committee member of Orga, Orga holds the votes of at least Votes persons to set the policy rate for Term at Rate, Double is Votes times 2 and Orga has fewer than Double persons in the role Committee. Vote on policy rate: Carol may vote to set the policy rate of Orga for Term at Rate, provided Carol is a committee member of Orga. Send policy rate: The policy rate of Orga for Term goes to Alice, provided Orga has the policy rate for Term at the number Rate and Orga has Alice in the role Governor.'),
    ('Central Bank', 'logic-pragmas.txt', '3. ■ Lend: Alice may swap Sum Orga-coins of Orga with Bob for Total Bob-bonds due Term, with the consent of Bob, provided Alice is a governor of Orga, Orga holds the votes of at least Votes persons to lend Bob Sum Orga-coins due Term, Double is Votes times 2, Orga has fewer than Double persons in the role Governor, Bob is a counterparty of Orga, Orga has the policy rate for Term at the number Rate, Interest is Sum times Rate and Total is Sum plus Interest. Bob and Orga swap as many bonds as the coins and the interest on them at the policy rate for that term. Vote to lend: Carol may vote to lend Bob Sum Orga-coins of Orga due Term, provided Carol is a governor of Orga and Orga has Bob as a participant.', '3. ■ Lend: Alice may swap Sum Orga-coins of Orga with Bob for Total Bob-bonds due Term, with the consent of Bob, provided Alice is a governor of Orga, Orga holds the votes of at least Votes persons to lend Bob Sum Orga-coins due Term, Double is Votes times 2, Orga has fewer than Double persons in the role Governor, Bob is a counterparty of Orga, Alice holds the policy rate of Orga for Term at the number Rate, Interest is Sum times Rate and Total is Sum plus Interest. Bob and Orga swap as many bonds as the coins and the interest on them at the policy rate for that term. Vote to lend: Carol may vote to lend Bob Sum Orga-coins of Orga due Term, provided Carol is a governor of Orga and Orga has Bob as a participant.'),
    ('Central Bank', 'logic-pragmas.txt', "Vocabulary: z has the policy rate for e at the number n = policy_rate(z,e,n); z holds v's vote to set the policy rate for e at n = vote_rate(z,v,e,n); z holds v's vote to lend y n z-coins due e = vote_lend(z,v,y,n,e).", "Vocabulary: z has the policy rate for e at the number n = policy_rate(z,e,n); y holds the policy rate of z for e at the number n = rate_of(y,z,e,n); z has sent its current policy rate for e to y = rate_sent(z,e,y); z holds v's vote to set the policy rate for e at n = vote_rate(z,v,e,n); z holds v's vote to lend y n z-coins due e = vote_lend(z,v,y,n,e)."),
    ('Central Bank', 'logic-pragmas.txt', 'the earlier policy rate of z for e has ended: z has the policy rate for e at no number.', 'the earlier policy rate of z for e has ended: z has the policy rate for e at no number.\nthe earlier policy rate of z for e held by y has ended: y holds the policy rate of z for e at no number.'),
    ('Central Bank', 'logic-pragmas.txt', "After x sets the policy rate of z for e at n: the earlier policy rate of z for e has ended, z has the policy rate for e at the number n and z holds no one's vote to set the policy rate for e at n.", "After x sets the policy rate of z for e at n: the earlier policy rate of z for e has ended, z has the policy rate for e at the number n, z holds no one's vote to set the policy rate for e at n and z has sent its current policy rate for e to no one.\nAfter the policy rate of z for e goes to y, which requires z has not sent its current policy rate for e to y: the earlier policy rate of z for e held by y has ended, y holds the policy rate of z for e at the number Rate and z has sent its current policy rate for e to y."),
    # Shareholding Corporation, governed by its shareholders, one share one vote (Udi 2026-12-21 14:16 UTC, Calculus record 308; GO T18, GLP 22b85d95a, docs/spheres-review-2026-12-21/GO/; audit 335)
    ('Shareholding Corporation', 'contract.txt', 'A *shareholding corporation* is a corporation whose bylaws name two roles, *shareholder*, held by every person who holds a share of Orga, and *director*, held by its first officer.', 'A *shareholding corporation* is a corporation governed by its shareholders, one share one vote, whose bylaws name two roles, *shareholder*, held by every person who holds a share of Orga, and *director*, held by its first officer.'),
    ('Shareholding Corporation', 'contract.txt', '1. ■ Dividend. Set dividend: The directors may set a dividend, a number of Dollars a share. Claim: A shareholder may then claim it from Orga, once, in Dollar-denominated coins for the shares they hold.', '1. ■ Dividend. Set dividend: The directors may set a dividend, a number of Dollars a share. Claim: A shareholder may then claim it from Orga, once, in Dollar-denominated coins for the shares they hold.\n2. ■ Governance. Appoint and Establish (Organisation:4), End guardian (Guardians:2), Retire (Guardians:5) and Amend (Organisation:5), each only if the holders of a majority of the shares vote for that act.'),
    ('Shareholding Corporation', 'logic-pragmas.txt', 'A *shareholding corporation* is a corporation whose bylaws name two roles, *shareholder*, held by every person who holds a share of Orga, and *director*, held by its first officer.\nAlice, Bob, Carol and Erin are persons, Orga a shareholding corporation, Dollar a fiat currency, Div a dividend, a number of Dollars a share, Held, Total, Votes and Double numbers; Carol is possibly Alice, Bob or Orga.', 'A *shareholding corporation* is a corporation governed by its shareholders, one share one vote, whose bylaws name two roles, *shareholder*, held by every person who holds a share of Orga, and *director*, held by its first officer.\nAlice, Bob, Carol and Erin are persons, Orga a shareholding corporation, Dollar a fiat currency, Div a dividend, a number of Dollars a share, Held, Total, Votes and Double numbers, Motion a motion of Orga, Role a role, Will a ward; Carol is possibly Alice, Bob or Orga.'),
    ('Shareholding Corporation', 'logic-pragmas.txt', '1. ■ Dividend. Set dividend: Alice may set Div as a dividend of Orga, provided Alice is a director of Orga, Orga holds the votes of at least Votes persons to set Div as a dividend, Double is Votes times 2 and Orga has fewer than Double persons in the role Director. Vote on dividend: Erin may vote to set Div as a dividend of Orga, provided Erin is a director of Orga. Claim: Bob may claim Total Dollar-denominated Carol-coins from Orga as the dividend Div, provided Bob holds a share of Orga, Bob holds exactly Held shares of Orga, Orga has Div as a dividend, Total is Held times Div, Carol has issued coins of the denomination Dollar and Bob accepts a Dollar-denominated Carol-coin in payment. Claim own coins: Bob may claim Total Dollar-denominated Bob-coins from Orga as the dividend Div, provided Bob holds a share of Orga, Bob holds exactly Held shares of Orga, Orga has Div as a dividend, Total is Held times Div, Bob has issued coins of the denomination Dollar and Bob accepts a Dollar-denominated Bob-coin in payment. Claim coins of the corporation: Bob may claim Total Dollar-denominated Orga-coins from Orga as the dividend Div, provided Bob holds a share of Orga, Bob holds exactly Held shares of Orga, Orga has Div as a dividend, Total is Held times Div, Orga has issued coins of the denomination Dollar and Bob accepts a Dollar-denominated Orga-coin in payment.', "1. ■ Dividend. Set dividend: Alice may set Div as a dividend of Orga, provided Alice is a director of Orga, Orga holds the votes of at least Votes persons to set Div as a dividend, Double is Votes times 2 and Orga has fewer than Double persons in the role Director. Vote on dividend: Erin may vote to set Div as a dividend of Orga, provided Erin is a director of Orga. Claim: Bob may claim Total Dollar-denominated Carol-coins from Orga as the dividend Div, provided Bob holds a share of Orga, Bob holds exactly Held shares of Orga, Orga has Div as a dividend, Total is Held times Div, Carol has issued coins of the denomination Dollar and Bob accepts a Dollar-denominated Carol-coin in payment. Claim own coins: Bob may claim Total Dollar-denominated Bob-coins from Orga as the dividend Div, provided Bob holds a share of Orga, Bob holds exactly Held shares of Orga, Orga has Div as a dividend, Total is Held times Div, Bob has issued coins of the denomination Dollar and Bob accepts a Dollar-denominated Bob-coin in payment. Claim coins of the corporation: Bob may claim Total Dollar-denominated Orga-coins from Orga as the dividend Div, provided Bob holds a share of Orga, Bob holds exactly Held shares of Orga, Orga has Div as a dividend, Total is Held times Div, Orga has issued coins of the denomination Dollar and Bob accepts a Dollar-denominated Orga-coin in payment.\n2. ■ Governance. Appoint: Organisation:4 Appoint, only if Orga does not have Motion taken, Orga sees that the holders of a majority of the shares of Orga voted for Motion and Orga is to appoint Bob in the role Role by Motion, and then Orga has Motion taken. Establish: Organisation:4 Establish, only if Orga does not have Motion taken, Orga sees that the holders of a majority of the shares of Orga voted for Motion and Orga is to make Will an organ by Motion, and then Orga has Motion taken. End officer: Organisation:4 End officer, only if Orga does not have Motion taken, Orga sees that the holders of a majority of the shares of Orga voted for Motion and Orga is to end the office of Bob by Motion, and then Orga has Motion taken. Officer expel: Organisation:3 Officer expel, only if Orga does not have Motion taken, Orga sees that the holders of a majority of the shares of Orga voted for Motion and Orga is to end the office of Bob by Motion, and then Orga has Motion taken. Retire: Organisation:4 Retire, only if Orga does not have Motion taken, Orga sees that the holders of a majority of the shares of Orga voted for Motion and Orga is to retire by Motion, and then Orga has Motion taken. Amend: Organisation:5 Amend, only if Orga sees that the holders of a majority of the shares of Orga voted for Motion. Resign, Officer leave and Officer unfriend end an office by the director's own act, with no vote."),
    ('Shareholding Corporation', 'logic-pragmas.txt', 'Vocabulary: z has issued shares = issued_shares(z); the shareholders of z decided the issue of shares by a majority of the shares they hold = share_majority(z); the shareholders of z decided the officers by a majority of the shares they hold = officer_majority(z).', "Vocabulary: z sees that the holders of a majority of the shares of z voted for m = shares_voted(z,m); z is to appoint y in the role r by m = to_appoint(z,m,y,r); z is to make w an organ by m = to_make_organ(z,m,w); z is to end the office of y by m = to_end_office(z,m,y); z is to retire by m = to_retire(z,m)."),
    ('Shareholding Corporation', 'logic-pragmas.txt', 'Environment: z has issued shares; the shareholders of z decided the issue of shares by a majority of the shares they hold; the shareholders of z decided the officers by a majority of the shares they hold.', "Computable: z sees that the holders of a majority of the shares of z voted for m; z is to appoint y in the role r by m; z is to make w an organ by m; z is to end the office of y by m; z is to retire by m."),
    # Shareholding Corporation: the director at first (Udi 2026-12-21 15:18 UTC; GO T18, GLP 6b9e8780f, docs/spheres-review-2026-12-21/GO/marked-Shareholding-Corporation-director.md)
    ('Shareholding Corporation', 'contract.txt', 'and *director*, held by its first officer.', 'and *director*, held at first by its first officer.'),
    ('Shareholding Corporation', 'logic-pragmas.txt', 'and *director*, held by its first officer.', 'and *director*, held at first by its first officer.'),
    # the same words in four more definitions (Udi, 2026-12-28 18:52 UTC, reported by Maths #50; Calculus record item 333; proposed by GO T19)
    ('Central Bank', '*', '*governor*, held by its first officer', '*governor*, held at first by its first officer'),
    ('Commercial Bank', '*', '*director*, held by its first officer', '*director*, held at first by its first officer'),
    ('Cooperative DAO', '*', '*steward*, held by its first officer', '*steward*, held at first by its first officer'),
    ('Trading Company', '*', '*seller*, each held by its first officer', '*seller*, each held at first by its first officer'),
    # W7 of the Calculus, record item 331 (Udi, 2026-12-28 18:24 UTC): a guard that is an initiator has each other agent that
    # the implication names in a primitive atom of its body; the condition of each act that had none (Calculus T32)
    ('Community Network', 'logic-pragmas.txt', 'her dispute with the provider Bob over Deal in Orga, provided Sum',
     'her dispute with the provider Bob over Deal in Orga, provided Alice has Carol as an arbiter of Orga, Sum'),
    ('Community Network', 'logic-pragmas.txt', 'his dispute with the customer Alice over Deal in Orga, provided Sum',
     'his dispute with the customer Alice over Deal in Orga, provided Bob has Carol as an arbiter of Orga, Sum'),
    ('Gigs', 'logic-pragmas.txt', 'raising to Carol the dispute in Orga, provided Bob has attested',
     'raising to Carol the dispute in Orga, provided Alice has Carol as an arbiter of Orga, Bob has attested'),
    ('Disputes', 'logic-pragmas.txt', 'Raise: Alice may raise Issue with Bob in Orga to Carol, provided Alice is a participant of Orga,',
     'Raise: Alice may raise Issue with Bob in Orga to Carol, provided Alice knows Bob, Alice knows Carol, Alice is a participant of Orga,'),
    # a guardian who leads the group adds their ward (CSSN T24, 2026-12-29 14:31 UTC)
    ('Warded Groups', 'logic-pragmas.txt', 'Wards join: Wendy may add Will to Grupo, with', 'Guardian join: Alice may add Wendy to Grupo, provided Alice is the leader of Grupo, Alice is a person, Alice and Wendy are friends, Wendy is not a person, Wendy has Alice as a guardian and Alice is a guardian of Wendy. Wards join: Wendy may add Will to Grupo, with'),
    ('Warded Groups', 'logic-pragmas.txt', "Ward withdraw: Alice may withdraw Wendy from Bob's Grupo, provided Wendy has Alice as a guardian",
     "Ward withdraw: Alice may withdraw Wendy from Bob's Grupo, provided Alice knows Bob, Wendy has Alice as a guardian"),
    # Guardian close and Retire change the state of their participants only; the rest ends by acts with no guard (fixes, 14b; CSSN T24, 2026-12-29)
    # A guardian who leads a group ends the membership of their ward in it, also once it is closed (Childhood #4, 2026-12-29 22:33 UTC; Grassroots-Audit 348)
    ('Warded Groups', 'logic-pragmas.txt', 'Text a message; in clause 1 Wendy is possibly Alice.', 'Text a message, Dave a party; in clause 1 Wendy is possibly Alice, and in clause 3 Bob is possibly Alice.'),
    ('Warded Groups', 'logic-pragmas.txt', 'Retire: Guardians:5 Retire, and then Wendy is a member of no group of anyone, no one has Wendy as a member of any group, Wendy is the leader of no one, Wendy has no one as a member of any group and no one is a member of any group of Wendy.', 'Retire: Guardians:5 Retire. Retired member: Wendy leaves the group Grupo of Dave at retirement, provided Wendy is retired. Retired leader: Wendy closes Grupo at retirement, provided Wendy is retired.'),
    ('Warded Groups', 'logic-pragmas.txt', 'After y closes the group g of z: no longer z is the leader of g, z has no one as a member of the group g and no one is a member of the group g of z.', 'After y closes the group g of z: no longer z is the leader of g, no longer z is a member of the group g of z and no longer z has z as a member of the group g.\nAfter z leaves the group g of y at retirement: no longer z is a member of the group g of y and no longer y has z as a member of the group g.\nAfter z closes g at retirement: no longer z is the leader of g, no longer z is a member of the group g of z and no longer z has z as a member of the group g.'),
    # no one adds a retired ward to a group, before its memberships and its friendships end (CSSN T24, 2026-12-29)
    ('Warded Groups', 'logic-pragmas.txt', 'Bob and Wendy are friends, Wendy is not a person, Alice is a person, Wendy has', 'Bob and Wendy are friends, Wendy is not a person, Wendy is not retired, Alice is a person, Wendy has'),
    ('Warded Groups', 'logic-pragmas.txt', 'Alice and Wendy are friends, Wendy is not a person, Wendy has', 'Alice and Wendy are friends, Wendy is not a person, Wendy is not retired, Wendy has'),
    ('Warded Groups', 'logic-pragmas.txt', 'with the consent of Will, Alice and Bob, provided Wendy is the leader of Grupo, Wendy is a ward, Wendy has Alice as a guardian, Alice is a guardian of Wendy, Wendy and Will are friends, Will is a ward, Will has', 'with the consent of Will, Alice and Bob, provided Wendy is the leader of Grupo, Wendy is a ward, Wendy is not retired, Wendy has Alice as a guardian, Alice is a guardian of Wendy, Wendy and Will are friends, Will is a ward, Will is not retired, Will has'),
    ('Warded Groups', 'logic-pragmas.txt', 'with the consent of Will and Alice, provided Wendy is the leader of Grupo, Wendy is a ward, Wendy has Alice as a guardian, Alice is a guardian of Wendy, Wendy and Will are friends, Will is a ward, Will has', 'with the consent of Will and Alice, provided Wendy is the leader of Grupo, Wendy is a ward, Wendy is not retired, Wendy has Alice as a guardian, Alice is a guardian of Wendy, Wendy and Will are friends, Will is a ward, Will is not retired, Will has'),
    # No message reaches a retired ward, and no post a closed group: CSSN T24, 2026-12-29 (ChatGPT's review of CSSN, issue 230 of Grassroots-Audit)
    ('Warded Groups', 'logic-pragmas.txt', 'Text a message, Dave a party; in clause 1', 'Text a message, Carol and Dave parties; in clause 1'),
    ('Warded Groups', 'logic-pragmas.txt', 'Message: Groups:1, only if Alice is a person.', 'Message: Groups:1, only if Alice is a person and Bob is not retired.'),
    ('Warded Groups', 'logic-pragmas.txt', 'Post: Groups:4 Post, only if Bob is a person.', 'Post: Groups:4 Post, only if Bob is a person and Alice is not retired.'),
    ('Warded Groups', 'logic-pragmas.txt', 'Wendy is not retired and Wendy and Bob are friends. Ward post:', 'Wendy is not retired, Bob is not retired and Wendy and Bob are friends. Ward post:'),
    ('Warded Groups', 'logic-pragmas.txt', 'Wendy is not retired and Wendy is a member of the group Grupo of Alice. Ward post own:', 'Wendy is not retired, Alice is the leader of Grupo, Alice is not retired and Wendy is a member of the group Grupo of Alice. Ward post own:'),
    ('Warded Groups', 'logic-pragmas.txt', 'Wendy is not retired and Wendy is a member of the group Grupo of Wendy.', 'Wendy is not retired and Wendy is a member of the group Grupo of Wendy. Deliver: Groups:4 Deliver, only if Alice is not retired and Carol is not retired. Deliver leader: Groups:4 Deliver leader, only if Alice is not retired.'),
    # a ward does not take the part of a person: its own group gets a member by Ward add, with the consent of its guardian (Warded Groups:3; Calculus T33, 2026-12-30, by the fault of CSSN T25)
    ('Warded Groups', 'logic-pragmas.txt', 'Groups:3 Join, only if Bob is a person.', 'Groups:3 Join, only if Alice is a person and Bob is a person.'),
    ('Warded Groups', 'logic-pragmas.txt', 'Ward add: Wendy may add Bob to Grupo, with the consent of Bob and Alice, provided Wendy is the leader', 'Ward add: Wendy may add Bob to Grupo, with the consent of Bob and Alice, provided Bob is a person, Wendy is the leader'),
    # and none makes a post, or gets one with the budget of a person (Maths #54, 2026-12-30)
    ('Gossip', 'logic-pragmas.txt', 'provided Budget is a budget of a new post.', 'provided Alice is a person and Budget is a budget of a new post.'),
    ('Gossip', 'logic-pragmas.txt', 'with the budget Part, provided Alice holds the post Post,', 'with the budget Part, provided Bob is a person, Alice holds the post Post,'),
    # only a person is shown a recommendation (GO T21, 2026-12-30)
    ('Recommendations', 'logic-pragmas.txt', "Bob may show Carol Alice's recommendation for Skill, provided Bob holds", "Bob may show Carol Alice's recommendation for Skill, provided Carol is a person, Bob holds"),
    ('Commercial Bank', 'logic-pragmas.txt', 'with the consent of Bob, provided Alice is a loan officer of Orga,',
     'with the consent of Bob, provided Alice knows Bob, Alice is a loan officer of Orga,'),
    ('Commercial Bank', 'logic-pragmas.txt', 'provided Erin is a director of Orga and Orga has Bob as a participant.',
     'provided Erin is a director of Orga, Erin knows Bob and Orga has Bob as a participant.'),
    ('Commercial Bank', 'logic-pragmas.txt', 'provided Erin is a director of Orga and Orga has Carol in the role Lender.',
     'provided Erin is a director of Orga, Erin knows Carol and Orga has Carol in the role Lender.'),
    ('Central Bank', 'logic-pragmas.txt', 'provided Carol is a governor of Orga and Orga has Bob as a participant.',
     'provided Carol is a governor of Orga, Carol knows Bob and Orga has Bob as a participant.'),
    ('Auction', 'logic-pragmas.txt', 'Award: Alice may award the ride of her call Trip to Bob, provided the bidding period',
     "Award: Alice may award the ride of her call Trip to Bob, provided Alice has received Bob's bid on Alice's call Trip, the bidding period"),
    ('Auction', 'logic-pragmas.txt', "y has a bid on x's call c = bid(y,x,c);", "y has a bid on x's call c = bid(y,x,c); x has received y's bid on x's call c = received_bid(x,y,c);"),
    ('Auction', 'logic-pragmas.txt', "After y bids a fare and a pickup delay on x's call c: y has a bid on x's call c.",
     "After y bids a fare and a pickup delay on x's call c: y has a bid on x's call c and x has received y's bid on x's call c."),
    ('Bonds', 'logic-pragmas.txt', 'provided Alice knows Bob and Day has come for Bob.',
     'provided Alice knows Bob, Alice knows Carol and Day has come for Bob.'),
    ('Bonds', 'logic-pragmas.txt', 'against a Carol-bond due Day, provided Alice knows Bob.',
     'against a Carol-bond due Day, provided Alice knows Bob and Alice knows Carol.'),
    ('Coins', 'logic-pragmas.txt', 'Redeem: Alice may redeem a Bob-coin against a Carol-coin, provided Alice knows Bob.',
     'Redeem: Alice may redeem a Bob-coin against a Carol-coin, provided Alice knows Bob and Alice knows Carol.'),
    # Alice comes to know the issuers of the coins and bonds Bob holds by the will of neither Bob nor the issuer, so that Chain Redemption of GC and GB holds with W7 (Currencies T29, 2026-12-28; Udi, 2026-12-29 12:14 UTC, record item 343, file 102, items 9 and 10)
    ('Coins', 'contract.txt', '3. ○ Pricing. Alice will price her offerings in Alice-coins and accept them in payment at those prices.',
     '3. ○ Pricing. Alice will price her offerings in Alice-coins and accept them in payment at those prices.\n4. ■ Ask: Alice may ask Bob, whom she knows, who issued the coins he holds, and while she holds a Bob-coin, Bob names each issuer to her.'),
    ('Coins', 'logic-pragmas.txt', '3. ○ Pricing. Alice will price her offerings in Alice-coins and accept them in payment at those prices.\nLogic pragmas.\nVocabulary: ',
     '3. ○ Pricing. Alice will price her offerings in Alice-coins and accept them in payment at those prices.\n4. ■ Ask: Alice may ask Bob for issuers, provided Alice knows Bob. Name issuer: Bob names Carol to Alice, provided Alice has asked Bob for issuers, Alice holds a Bob-coin and Bob holds a Carol-coin.\nLogic pragmas.\nVocabulary: x has asked y for issuers = asked_issuers(y,x); x has named z to y = named_issuer(x,z,y); '),
    ('Coins', 'logic-pragmas.txt', 'After x redeems a y-coin against a z-coin: no longer x holds a y-coin, y holds a y-coin, no longer y holds a z-coin, x holds a z-coin and x knows z.',
     'After x redeems a y-coin against a z-coin: no longer x holds a y-coin, y holds a y-coin, no longer y holds a z-coin, x holds a z-coin and x knows z.\nAfter x asks y for issuers, which requires that x has not asked y for issuers: x has asked y for issuers.\nAfter x names z to y, which requires that x has not named z to y: x has named z to y and y knows z.'),
    ('Bonds', 'contract.txt', '1. ■ Redeem: Alice may redeem a Bob-coin, or a mature Bob-bond, she holds against any coin or bond held by Bob, whom she knows.',
     '1. ■ Redeem: Alice may redeem a Bob-coin, or a mature Bob-bond, she holds against any coin or bond held by Bob, whom she knows.\n2. ■ Ask: Alice may ask Bob, whom she knows, who issued the coins and bonds he holds, and while she holds a Bob-coin or a Bob-bond, Bob names each issuer to her.'),
    ('Bonds', 'logic-pragmas.txt', '\nLogic pragmas.\nVocabulary: ',
     '\n2. ■ Ask: Coins:4. Name bond issuer: Bob names Carol to Alice, provided Alice has asked Bob for issuers, Alice holds a Bob-coin and Bob holds a Carol-bond due Day. Name issuer for bond: Bob names Carol to Alice, provided Alice has asked Bob for issuers, Alice holds a Bob-bond of any maturity and Bob holds a Carol-coin. Name bond issuer for bond: Bob names Carol to Alice, provided Alice has asked Bob for issuers, Alice holds a Bob-bond of any maturity and Bob holds a Carol-bond due Day.\nLogic pragmas.\nVocabulary: x holds a y-bond of any maturity = note(x,y,bond(_),*1); '),
    ('Funded DAO', 'logic-pragmas.txt', 'for Prop, provided Alice is the steward of Delos,',
     'for Prop, provided Alice knows Carol, Alice is the steward of Delos,'),
    # Liquid DAO:1, "another member": by Delegate own and Delegate to the steward a steward could delegate to herself; Delegate with Carol or Dave as Alice has every other case of the two (the review on 363, 2026-12-31 12:36 UTC)
    ('Liquid DAO', 'logic-pragmas.txt', " Delegate own: Alice may make Dave her delegate in Alice's Delos, provided Alice is a member of Alice's Delos, Dave is a member of Alice's Delos, Alice knows Dave and Alice is the steward of Delos. Delegate to the steward: Carol may make Alice her delegate in Alice's Delos, provided Carol is a member of Alice's Delos, Alice is a member of Alice's Delos, Carol knows Alice and Alice is the steward of Delos.", ''),
    ('Liquid DAO', 'logic-pragmas.txt', "Revoke: Carol may revoke her delegation to Dave in Alice's Delos.",
     "Revoke: Carol may revoke her delegation to Dave in Alice's Delos, provided Carol is a member of Alice's Delos and Carol knows Dave."),
    ('Notes', 'logic-pragmas.txt', 'for Total Dave-notes of type Other, provided Alice and Bob know each other.',
     'for Total Dave-notes of type Other, provided Alice and Bob know each other and Alice knows Dave.'),
    ("Workers' Cooperative", 'logic-pragmas.txt', "for Bob's work, provided Carol is a member of Orga and Orga has Bob",
     "for Bob's work, provided Carol is a member of Orga, Carol knows Bob and Orga has Bob"),
    ("Workers' Cooperative", 'logic-pragmas.txt', 'to Bob, provided Carol is a member of Orga and Orga has Bob',
     'to Bob, provided Carol is a member of Orga, Carol knows Bob and Orga has Bob'),
    # Names of predicates of their own, so that a union with Organisation, Groups or Feeds is defined (GCE T7, 2026-12-29 22:24 UTC, GLP fae50d975)
    # listed and delivered of DAO stay, since the Calculus prints them in Deliver proposal of DAO:3 (sections/01b2-realising.tex)
    ('DAO', 'logic-pragmas.txt', '= member(x,d,y)', '= dao_member(x,d,y)'),
    ('DAO', 'logic-pragmas.txt', '= proposed(x,p,d,y)', '= made_proposal(x,p,d,y)'),
    ('DAO', 'logic-pragmas.txt', '= decided(x,p,d)', '= decided_proposal(x,p,d)'),
    # Eight acts of Agora that are a case of another, or another under a second name, go: a volition is of an implication (Udi, 2026-12-31 08:03 UTC; Calculus T33)
    ('Agora', 'logic-pragmas.txt', " Offer own: Alice may post Item to the wall of Alice's Mart, provided Alice is a member of the market Mart of Alice, Alice is the keeper of Mart and Alice has the item Item.", ''),
    ('Agora', 'logic-pragmas.txt', " Want own: Alice may post Wish to the wall of Alice's Mart, provided Alice is a member of the market Mart of Alice and Alice is the keeper of Mart.", ''),
    ('Agora', 'logic-pragmas.txt', " Deliver wanted: Alice delivers Carol's post of Wish in Mart to Bob, provided Alice is the keeper of Mart, Alice sees Carol's post of Wish on the wall of Mart and Alice has Bob as a member of Mart.", ''),
    ('Agora', 'logic-pragmas.txt', " Deliver wanted to an acquaintance: Alice delivers Carol's post of Wish in Mart to Bob, an acquaintance of Carol, provided Alice is the keeper of Mart, Alice sees Carol's post of Wish on the wall of Mart and Alice has Bob as a member of Mart.", ''),
    ('Agora', 'logic-pragmas.txt', " Deliver wanted to poster: Alice delivers Carol's post of Wish in Mart back to Carol, provided Alice is the keeper of Mart, Alice sees Carol's post of Wish on the wall of Mart and Carol is not the keeper of Mart.", ''),
    ('Agora', 'logic-pragmas.txt', " Withdraw wanted: Carol may withdraw her post of Wish in Alice's Mart, provided Carol has posted Wish to Mart and Carol is a member of the market Mart of Alice.", ''),
    ('Agora', 'logic-pragmas.txt', " Withdraw own wanted: Alice may withdraw her post of Wish in Alice's Mart.", ''),
    ('Agora', 'logic-pragmas.txt', " Withdraw delivered wanted: Alice ends Bob's sight of Carol's withdrawn post of Wish in Mart, provided Alice does not see Carol's post of Wish on the wall of Mart.", ''),
    # and Withdraw own, which lacked the conditions of Withdraw: a member who is no keeper withdrew by it only their own copy of their post (ChatGPT, pull request 363 of the audit, 2026-12-31 09:13 UTC)
    ('Agora', 'logic-pragmas.txt', " Withdraw own: Alice may withdraw her post of Item in Alice's Mart.", ''),
    ('Agora', 'logic-pragmas.txt', 'Item and Thing items, Wish something wanted,', 'Item an item or something wanted, Thing an item, Wish something wanted,'),
    ('Agora', 'logic-pragmas.txt', 'Carol may not post Item or Wish to Mart again.', 'Carol may not post Item to Mart again.'),
    # The Calculus prints Deliver proposal of DAO:3, 'Alice has Bob as a member of Delos', so Agora has the words 'the market' (Calculus T32, 2026-12-29)
    ('Agora', 'logic-pragmas.txt', 'as a member of Mart', 'as a member of the market Mart'),
    ('Agora', 'logic-pragmas.txt', 'x has y as a member of m', 'x has y as a member of the market m'),
    ('Agora', 'logic-pragmas.txt', 'x has x as a member of m', 'x has x as a member of the market m'),
    # A majority of the members is one computable predicate, as in Basic Democratic Organ, and DAO needs no product (Calculus T32, 2026-12-29)
    ('DAO', 'logic-pragmas.txt', 'Prop a proposal, Votes and Double numbers, Carol', 'Prop a proposal, Carol'),
    ('DAO', 'logic-pragmas.txt', "Alice holds the votes of at least Votes persons for Prop of Alice's Delos, Double is Votes times 2 and Alice has fewer than Double persons as a member of Delos.", 'and Alice sees that more than half of the members of the DAO Delos voted for Prop.'),
    ('DAO', 'logic-pragmas.txt', "Alice holds the votes of at least Votes persons against Prop of Alice's Delos, Double is Votes times 2 and Alice has fewer than Double persons as a member of Delos.", 'and Alice sees that more than half of the members of the DAO Delos voted against Prop.'),
    ('DAO', 'logic-pragmas.txt', "Alice holds Prop of Alice's Delos, and Alice sees", "Alice holds Prop of Alice's Delos and Alice sees"),
    ('DAO', 'logic-pragmas.txt', '= delivered_decision(x,p,d,y).', '= delivered_decision(x,p,d,y); x sees that more than half of the members of the DAO d voted for p = dao_majority_for(x,p,d); x sees that more than half of the members of the DAO d voted against p = dao_majority_against(x,p,d).'),
    ('DAO', 'logic-pragmas.txt', " decision on p of d to y and y holds p of x's d as rejected.", " decision on p of d to y and y holds p of x's d as rejected.\nComputable: x sees that more than half of the members of the DAO d voted for p; x sees that more than half of the members of the DAO d voted against p."),
    # Consensus DAO has no number of votes either (GCE T7, 2026-12-29 22:48 UTC, GLP 777de8b2a)
    ('Consensus DAO', 'logic-pragmas.txt', 'Prop a proposal, Votes a number.', 'Prop a proposal.'),
    ('Consensus DAO', 'logic-pragmas.txt', "Alice holds Delos as deciding by consensus, Alice holds the votes of at least Votes persons for Prop of Alice's Delos and Alice has at most Votes persons as a member of Delos.", 'Alice holds Delos as deciding by consensus and Alice sees that every member of the DAO Delos voted for Prop.'),
    ('Consensus DAO', 'logic-pragmas.txt', 'x holds d as deciding by consensus = consensus(x,d);', 'x holds d as deciding by consensus = consensus(x,d); x sees that every member of the DAO d voted for p = dao_all_for(x,p,d);'),
    ('Consensus DAO', 'logic-pragmas.txt', "p asks x's d to decide by consensus; p asks x's d to decide by a majority.", "x sees that every member of the DAO d voted for p; p asks x's d to decide by consensus; p asks x's d to decide by a majority."),
    # A passed proposal changes the decision rule of a DAO once (GCE T7, 2026-12-29 23:05 UTC, GLP e2e34ac47)
    ('Consensus DAO', 'logic-pragmas.txt', 'Alice may make Delos decide by consensus,', 'Alice may make Delos decide by consensus by Prop,'),
    ('Consensus DAO', 'logic-pragmas.txt', 'Alice may make Delos decide by a majority,', 'Alice may make Delos decide by a majority by Prop,'),
    ('Consensus DAO', 'logic-pragmas.txt', 'x holds d as deciding by consensus = consensus(x,d);', 'x holds d as deciding by consensus = consensus(x,d); x has applied p to d = applied(x,p,d);'),
    ('Consensus DAO', 'logic-pragmas.txt', 'After x makes d decide by consensus, which requires x does not hold d as deciding by consensus: x holds d as deciding by consensus.', 'After x makes d decide by consensus by p, which requires x does not hold d as deciding by consensus and x has not applied p to d: x holds d as deciding by consensus and x has applied p to d.'),
    ('Consensus DAO', 'logic-pragmas.txt', 'After x makes d decide by a majority, which requires x holds d as deciding by consensus: no longer x holds d as deciding by consensus.', 'After x makes d decide by a majority by p, which requires x holds d as deciding by consensus and x has not applied p to d: no longer x holds d as deciding by consensus and x has applied p to d.'),
    # The same, GO T20: the act that takes a decision of Orga by the count of votes; W7 fails it for Double and Votes too (record item 314)
    ('Central Bank', 'logic-pragmas.txt', 'with the consent of Bob, provided Alice is a governor of Orga,',
     'with the consent of Bob, provided Alice knows Bob, Alice is a governor of Orga,'),
    ('Commercial Bank', 'logic-pragmas.txt', 'with the consent of Bob, provided Alice is a director of Orga,',
     'with the consent of Bob, provided Alice knows Bob, Alice is a director of Orga,'),
    ('Commercial Bank', 'logic-pragmas.txt', 'at Limit, provided Alice is a director of Orga,',
     'at Limit, provided Alice knows Carol, Alice is a director of Orga,'),
    ("Workers' Cooperative", 'logic-pragmas.txt', "for Bob's work, provided Alice is a member of Orga,",
     "for Bob's work, provided Alice knows Bob, Alice is a member of Orga,"),
    ("Workers' Cooperative", 'logic-pragmas.txt', 'to Bob, provided Alice is a member of Orga,',
     'to Bob, provided Alice knows Bob, Alice is a member of Orga,'),
    # The same, GO T20: the issuer of the coins that an act names is an agent of the act, and the agent of no literal there
    ("Workers' Cooperative", 'logic-pragmas.txt', "for Bob's work, provided Alice knows Bob, Alice is", "for Bob's work, provided Alice knows Bob, Alice knows Iris, Alice is"),
    ("Workers' Cooperative", 'logic-pragmas.txt', 'to Bob, provided Alice knows Bob, Alice is', 'to Bob, provided Alice knows Bob, Alice knows Iris, Alice is'),
    ("Workers' Cooperative", 'logic-pragmas.txt', 'provided Carol is a member of Orga, Carol knows Bob and Orga', 'provided Carol is a member of Orga, Carol knows Bob, Carol knows Iris and Orga'),
    ('Trading Company', 'logic-pragmas.txt', 'provided Alice is a buyer of Orga and Alice and Dave know each other', 'provided Alice is a buyer of Orga, Alice knows Frank and Alice and Dave know each other'),
    ('Trading Company', 'logic-pragmas.txt', 'provided Carol is a seller of Orga and Carol and Erin know each other', 'provided Carol is a seller of Orga, Carol knows Frank and Carol and Erin know each other'),
    # The same, IVMAT T3: the label of a pointer is a person, and the agent of no literal of Labelled Overlay
    ('Labelled Overlay', 'logic-pragmas.txt', 'provided Alice and Bob are friends and Bob has a Dave-pointer to someone', 'provided Alice knows Dave, Alice and Bob are friends and Bob has a Dave-pointer to someone'),
    ('Labelled Overlay', 'logic-pragmas.txt', 'provided Alice knows Carol, Alice has a Dave-pointer to Bob and Bob', 'provided Alice knows Carol, Alice knows Dave, Alice has a Dave-pointer to Bob and Bob'),     # as its clause has it (GFF T11, 2026-12-29 14:16 UTC)
    ('Labelled Overlay', 'logic-pragmas.txt', 'provided Alice knows Carol, Alice and Bob are friends and Bob has a Dave-pointer to Carol', 'provided Alice knows Carol, Alice knows Dave, Alice and Bob are friends and Bob has a Dave-pointer to Carol'),
    # Distrust has no Propagate, and Alice takes sides once she knows Carol (Udi, 2026-12-28 19:13 UTC, record item 334)
    ('Distrust', '*', '\nAlice, Bob and Carol are persons.\n', '\nAlice and Carol are persons.\n'),
    ('Distrust', 'contract.txt', '2. ■ Propagate: Alice, who does not know Carol, may declare distrust of Carol provided her friend Bob has declared it.\n3. ■ Cease', '2. ■ Cease'),
    ('Distrust', 'logic-pragmas.txt', '2. ■ Propagate: Alice may declare distrust of Carol, provided Alice is a person, Bob is a person, Carol is a person, Alice does not know Carol, Alice and Bob are friends and Bob has declared distrust of Carol.\n3. ■ Cease', '2. ■ Cease'),
    ('Separating Distrust', '*', '2. ○ Taking sides. Alice, whose friend Bob', '2. ○ Taking sides. Alice, who knows Carol and whose friend Bob'),
    # The texts that Udi approved, 2026-12-29 12:14 UTC (record item 343; file 102): items 3 and 4 (Calculus T32), 11 and 12 (GFF T11)
    ('Disputes', 'contract.txt', 'to Carol, provided Orga has Alice as a participant,', 'to Carol, provided Alice knows Bob and Carol, Orga has Alice as a participant,'),
    ('Warnings', 'contract.txt', 'of an incident, provided Alice is an officer of Orga and Orga', 'of an incident, provided Alice knows Bob, Alice is an officer of Orga and Orga'),
    ('Labelled Overlay', 'contract.txt', 'Alice, who has no Dave-pointer to her friend Bob,', 'Alice, who knows Dave and has no Dave-pointer to her friend Bob,'),
    ('Labelled Overlay', 'contract.txt', 'Alice, who knows Carol and either has', 'Alice, who knows Carol and Dave and either has'),
    ('Community Network', 'contract.txt', '2. ■ Arbitration. Raise:',      # Udi, 2026-12-29 12:14 UTC, Calculus record item 343, item 13 of file 102
     '2. ■ Arbitration. The names of the arbiters go to each participant. Raise:'),
    ('Community Network', 'logic-pragmas.txt', '2. ■ Arbitration. Raise:',      # a participant holds who the arbiters are, as they hold the stake (GO T20, 2026-12-28)
     '2. ■ Arbitration. Send arbiter: The arbiter Carol of Orga goes to Bob, provided Carol is an arbiter of Orga and Orga has Bob as a participant. Raise:'),
    ('Community Network', 'logic-pragmas.txt', 'z has c as its community = community(z,c); x has n',
     'z has c as its community = community(z,c); x has w as an arbiter of z = arbiter_of(x,w,z); z has sent its arbiter w to y = arbiter_sent(z,w,y); w serves y as an arbiter of z = serves(w,y,z); x has n'),
    ('Community Network', 'logic-pragmas.txt', "has sent its current stake to y.\nAfter x raises to w x's dispute",
     "has sent its current stake to y.\nAfter the arbiter w of z goes to y, which requires z has not sent its arbiter w to y: y has w as an arbiter of z, w serves y as an arbiter of z and z has sent its arbiter w to y.\nAfter x raises to w x's dispute"),
    # GO T20, 2026-12-29: a majority of votes is a phrase, as that of Shareholding Corporation's shares is, in place of the count by Votes and Double, which gave no computed value to the guard (Definition Well-formed implication, W7; GO-Grassroots-Organisations docs/decisions.md, item 63)
    ('Central Bank', 'logic-pragmas.txt', ', Orga holds the votes of at least Votes persons to set the policy rate for Term at Rate, Double is Votes times 2 and Orga has fewer than Double persons in the role Committee', ' and more than half of the committee members of Orga voted to set the policy rate for Term at Rate'),
    ('Central Bank', 'logic-pragmas.txt', 'Orga holds the votes of at least Votes persons to lend Bob Sum Orga-coins due Term, Double is Votes times 2, Orga has fewer than Double persons in the role Governor', 'more than half of the governors of Orga voted to lend Bob Sum Orga-coins due Term'),
    ('Central Bank', 'logic-pragmas.txt', 'Rate, Sum, Interest, Total, Votes and Double numbers.', 'Rate, Sum, Interest and Total numbers.'),
    ('Central Bank', 'logic-pragmas.txt', '\nVocabulary: z has the policy rate for e at the number n', '\nVocabulary: more than half of the committee members of z voted to set the policy rate for e at n = majority_rate(z,e,n); more than half of the governors of z voted to lend y n z-coins due e = majority_lend(z,y,n,e); z has the policy rate for e at the number n'),
    ('Central Bank', 'logic-pragmas.txt', "After x swaps n z-coins of z with y for m y-bonds due e: no longer z holds n z-coins, y holds n z-coins, no longer y holds m y-bonds due e, z holds m y-bonds due e and z holds no one's vote to lend y n z-coins due e.\n", "After x swaps n z-coins of z with y for m y-bonds due e: no longer z holds n z-coins, y holds n z-coins, no longer y holds m y-bonds due e, z holds m y-bonds due e and z holds no one's vote to lend y n z-coins due e.\nComputable: more than half of the committee members of z voted to set the policy rate for e at n; more than half of the governors of z voted to lend y n z-coins due e.\n"),
    ('Commercial Bank', 'logic-pragmas.txt', 'Orga holds the votes of at least Votes persons to lend Bob Sum Orga-coins due Day, Double is Votes times 2, Orga has fewer than Double persons in the role Director', 'more than half of the directors of Orga voted to lend Bob Sum Orga-coins due Day'),
    ('Commercial Bank', 'logic-pragmas.txt', 'Orga holds the votes of at least Votes persons to set the lending limit of Carol at Limit, Double is Votes times 2, Orga has fewer than Double persons in the role Director', 'more than half of the directors of Orga voted to set the lending limit of Carol at Limit'),
    ('Commercial Bank', 'logic-pragmas.txt', 'Sum, Total, Limit, Votes and Double numbers.', 'Sum, Total and Limit numbers.'),
    ('Commercial Bank', 'logic-pragmas.txt', '\nVocabulary: z holds the lending limit of x at the number n', '\nVocabulary: more than half of the directors of z voted to lend y n z-coins due e = majority_lend(z,y,n,e); more than half of the directors of z voted to set the lending limit of x at n = majority_limit(z,x,n); z holds the lending limit of x at the number n'),
    ('Commercial Bank', 'logic-pragmas.txt', "After w sets the lending limit of x in z at n: the earlier lending limit of x in z has ended, z has the lending limit of x at the number n and z holds no one's vote to set the lending limit of x at n.\n", "After w sets the lending limit of x in z at n: the earlier lending limit of x in z has ended, z has the lending limit of x at the number n and z holds no one's vote to set the lending limit of x at n.\nComputable: more than half of the directors of z voted to lend y n z-coins due e; more than half of the directors of z voted to set the lending limit of x at n.\n"),
    ('Shareholding Corporation', 'logic-pragmas.txt', ', Orga holds the votes of at least Votes persons to set Div as a dividend, Double is Votes times 2 and Orga has fewer than Double persons in the role Director', ' and more than half of the directors of Orga voted to set Div as a dividend'),
    ('Shareholding Corporation', 'logic-pragmas.txt', 'Held, Total, Votes and Double numbers,', 'Held and Total numbers,'),
    ('Shareholding Corporation', 'logic-pragmas.txt', '\nVocabulary: z has v as a dividend', '\nVocabulary: more than half of the directors of z voted to set u as a dividend = majority_dividend(z,u); z has v as a dividend'),
    ('Shareholding Corporation', 'logic-pragmas.txt', '\nComputable: z sees that the holders', '\nComputable: more than half of the directors of z voted to set u as a dividend; z sees that the holders'),
    # GO T20, 2026-12-29: where the governors or the directors decide together, one act is taken on a motion that each of them voted for, in place of the pragma Roles, which the Calculus does not have (Calculus T32, 16:39 UTC)
    ('Central Bank', 'logic-pragmas.txt', 'Leave: Organisation:3 Leave, only if Orga is an organisation, with the consent of the governors of Orga.', 'Leave: Organisation:3 Leave, only if Orga is an organisation, Orga does not have Motion taken, Orga sees that every governor of Orga voted for Motion and Orga is to end the participation of Bob by Motion, and then Orga has Motion taken.'),
    ('Central Bank', 'logic-pragmas.txt', 'Officer leave: Organisation:3 Officer leave, only if Orga is an organisation, with the consent of the governors of Orga.', 'Officer leave: Organisation:3 Officer leave, only if Orga is an organisation, Orga does not have Motion taken, Orga sees that every governor of Orga voted for Motion and Orga is to end the participation of Bob by Motion, and then Orga has Motion taken.'),
    ('Central Bank', 'logic-pragmas.txt', 'Expel: Organisation:3 Expel, only if Orga is an organisation, with the consent of Bob and the governors of Orga.', 'Expel: Organisation:3 Expel, only if Orga is an organisation, Orga does not have Motion taken, Orga sees that every governor of Orga voted for Motion and Orga is to end the participation of Bob by Motion, with the consent of Bob, and then Orga has Motion taken.'),
    ('Central Bank', 'logic-pragmas.txt', 'Officer expel: Organisation:3 Officer expel, only if Orga is an organisation, with the consent of Bob and the governors of Orga.', 'Officer expel: Organisation:3 Officer expel, only if Orga is an organisation, Orga does not have Motion taken, Orga sees that every governor of Orga voted for Motion and Orga is to end the participation of Bob by Motion, with the consent of Bob, and then Orga has Motion taken.'),
    ('Commercial Bank', 'logic-pragmas.txt', 'Leave: Organisation:3 Leave, only if Orga is an organisation, with the consent of the directors of Orga.', 'Leave: Organisation:3 Leave, only if Orga is an organisation, Orga does not have Motion taken, Orga sees that every director of Orga voted for Motion and Orga is to end the participation of Bob by Motion, and then Orga has Motion taken.'),
    ('Commercial Bank', 'logic-pragmas.txt', 'Officer leave: Organisation:3 Officer leave, only if Orga is an organisation, with the consent of the directors of Orga.', 'Officer leave: Organisation:3 Officer leave, only if Orga is an organisation, Orga does not have Motion taken, Orga sees that every director of Orga voted for Motion and Orga is to end the participation of Bob by Motion, and then Orga has Motion taken.'),
    ('Commercial Bank', 'logic-pragmas.txt', 'Expel: Organisation:3 Expel, only if Orga is an organisation, with the consent of Bob and the directors of Orga.', 'Expel: Organisation:3 Expel, only if Orga is an organisation, Orga does not have Motion taken, Orga sees that every director of Orga voted for Motion and Orga is to end the participation of Bob by Motion, with the consent of Bob, and then Orga has Motion taken.'),
    ('Commercial Bank', 'logic-pragmas.txt', 'Officer expel: Organisation:3 Officer expel, only if Orga is an organisation, with the consent of Bob and the directors of Orga.', 'Officer expel: Organisation:3 Officer expel, only if Orga is an organisation, Orga does not have Motion taken, Orga sees that every director of Orga voted for Motion and Orga is to end the participation of Bob by Motion, with the consent of Bob, and then Orga has Motion taken.'),
    ('Central Bank', 'logic-pragmas.txt', '\nVocabulary: more than half', '\nVocabulary: z sees that every governor of z voted for m = all_governors(z,m); z is to end the participation of y by m = to_end(z,m,y); more than half'),
    ('Central Bank', 'logic-pragmas.txt', '\nComputable: ', '\nComputable: z sees that every governor of z voted for m; z is to end the participation of y by m; '),
    ('Central Bank', 'logic-pragmas.txt', 'Term a maturity date, Rate,', 'Term a maturity date, Motion a motion, Rate,'),
    ('Central Bank', 'logic-pragmas.txt', '\nRoles: the governors of z = governors(z), listed by z has y in the role Governor and y holds the role Governor in z; the committee members of z = committee_members(z).', ''),
    ('Commercial Bank', 'logic-pragmas.txt', '\nVocabulary: more than half', '\nVocabulary: z sees that every director of z voted for m = all_directors(z,m); z is to end the participation of y by m = to_end(z,m,y); more than half'),
    ('Commercial Bank', 'logic-pragmas.txt', '\nComputable: ', '\nComputable: z sees that every director of z voted for m; z is to end the participation of y by m; '),
    ('Commercial Bank', 'logic-pragmas.txt', 'Dollar a fiat currency, Day a maturity date, Sum, Total', 'Dollar a fiat currency, Day a maturity date, Motion a motion, Sum, Total'),
    ('Commercial Bank', 'logic-pragmas.txt', '\nRoles: the directors of z = directors(z), listed by z has y in the role Director and y holds the role Director in z; those who decide the loan for z = loan_deciders(z).', ''),
    ('Shareholding Corporation', 'logic-pragmas.txt', '\nRoles: the directors of z = directors(z); the first officer of z = first_officers(z), listed by z has y as its first officer.', ''),
    # the issuer of a coin takes no part in its payment: whoever holds a Dollar-denominated Carol-coin has it from an act by which Carol issued coins of the denomination (IVMAT T3, 2026-12-29 19:46 UTC; GO T20)
    ('Shareholding Corporation', 'logic-pragmas.txt', 'Total is Held times Div, Carol has issued coins of the denomination Dollar and Bob accepts', 'Total is Held times Div and Bob accepts'),
    ('Commercial Bank', 'logic-pragmas.txt', 'provided Bob is a customer of Orga and Dave has issued coins of the denomination Dollar.', 'provided Bob is a customer of Orga.'),
    # who gets a coin knows its issuer, as in Notes:2 and Notes:3 (GO T20, 2026-12-29)
    ('Commercial Bank', 'logic-pragmas.txt', 'z holds n w-coins, no longer z holds n z-coins and y holds n z-coins.', 'z holds n w-coins, no longer z holds n z-coins, y holds n z-coins and z knows w.'),
    ('Trading Company', 'logic-pragmas.txt', 'no longer z holds n w-coins, y holds n w-coins and z has paid n coins for v.', 'no longer z holds n w-coins, y holds n w-coins, y knows w and z has paid n coins for v.'),
    ('Trading Company', 'logic-pragmas.txt', 'z holds n w-coins, no longer z holds the good v and z has sold v to y.', 'z holds n w-coins, z knows w, no longer z holds the good v and z has sold v to y.'),
    # the treasurers record by a motion that each of them voted for (GO T20, 2026-12-29 17:53 UTC, item 12)
    # GO T20, 2026-12-29: the stake and the fee are set by a motion, in place of "those who decide for Orga", which no guard is (Calculus T32, 16:48 UTC)
    ('Community Network', 'logic-pragmas.txt', 'Set stake: Those who decide for Orga may set the stake of Orga at S, provided Orga is an organisation.', 'Set stake: Alice may set the stake of Orga by Motion, provided Orga is an organisation, Alice is entitled to take Motion for Orga, the votes decide Motion according to the bylaws of Orga, Orga does not have Motion taken and Orga is to set the stake at S by Motion.'),
    ('Community Network', 'logic-pragmas.txt', 'Deal an agreement, S, Held', 'Deal an agreement, Motion a motion, S, Held'),
    ('Community Network', 'logic-pragmas.txt', '\nVocabulary: ', '\nVocabulary: z is to set the stake at n by m = to_set_stake(z,m,n); '),
    ('Community Network', 'logic-pragmas.txt', '\nComputable: ', '\nComputable: z is to set the stake at n by m; '),
    ('Community Network', 'logic-pragmas.txt', '\nFunctional: ', '\nFunctional: z is to set the stake at n by m; '),
    ('Community Network', 'logic-pragmas.txt', 'After g sets the stake of z at n: the earlier stake of z has ended, z has the stake at the number n and', 'After x sets the stake of z by m: z has m taken, the earlier stake of z has ended, z has the stake at the number S and'),
    ("Consumers' Cooperative", 'logic-pragmas.txt', 'Set fee: Those who decide for Orga may set the fee of Orga at Fee, provided Orga is an organisation.', 'Set fee: Bob may set the fee of Orga by Motion, provided Orga is an organisation, Bob is a member of Orga, Orga does not have Motion taken, Orga sees that more than half of the members of Orga voted for Motion and Orga is to set the fee at Fee by Motion.'),
    ("Consumers' Cooperative", 'logic-pragmas.txt', 'After g sets the fee of z at n: the earlier fee of z has ended and z has the fee at the number n.', 'After x sets the fee of z by m: z has m taken, the earlier fee of z has ended and z has the fee at the number Fee.'),
    ("Consumers' Cooperative", 'logic-pragmas.txt', '\nVocabulary: y has paid z the fee = paid_fee(z,y); z has the fee at the number n = fee(z,n).', '\nVocabulary: y has paid z the fee = paid_fee(z,y); z has the fee at the number n = fee(z,n); z is to set the fee at n by m = to_set_fee(z,m,n).\nEnvironment: z is to set the fee at n by m.\nFunctional: z is to set the fee at n by m.'),
    ("Consumers' Cooperative", 'logic-pragmas.txt', 'Dollar a fiat currency, Fee, Sum', 'Dollar a fiat currency, Motion a motion, Fee, Sum'),
    ("Consumers' Cooperative", 'logic-pragmas.txt', 'Fee, Sum, Votes and Double numbers.', 'Fee and Sum numbers.'),     # nothing uses the two (GO T20, 2026-12-29 19:21 UTC)
    ("Workers' Cooperative", 'logic-pragmas.txt', 'Orga holds the votes of at least Votes persons to pay Bob Sum Iris-coins, Double is Votes times 2, Orga has fewer than Double persons as a participant', 'more than half of the members of Orga voted to pay Bob Sum Iris-coins'),
    ("Workers' Cooperative", 'logic-pragmas.txt', 'Orga holds the votes of at least Votes persons to distribute an Iris-coin to Bob, Double is Votes times 2, Orga has fewer than Double persons as a participant', 'more than half of the members of Orga voted to distribute an Iris-coin to Bob'),
    ("Workers' Cooperative", 'logic-pragmas.txt', 'Sum, Votes and Double numbers.', 'Sum a number.'),
    ("Workers' Cooperative", 'logic-pragmas.txt', "\nVocabulary: z holds v's vote to pay y n w-coins", "\nVocabulary: more than half of the members of z voted to pay y n w-coins = majority_pay(z,y,w,n); more than half of the members of z voted to distribute a w-coin to y = majority_distribute(z,y,w); z holds v's vote to pay y n w-coins"),
    ("Workers' Cooperative", 'logic-pragmas.txt', '\nEnvironment: z has distributed no more coins to y than to any other member.', '\nEnvironment: more than half of the members of z voted to pay y n w-coins; more than half of the members of z voted to distribute a w-coin to y; z has distributed no more coins to y than to any other member.'),
    # GO T20, 2026-12-29: no contract fills the two parameters of Community Network, whose heirs add the states by their acts; the line goes with Section 6.3 of the Calculus (docs/fixes-18-2026-12-28.md of its repo, item 16)
    ('Community Network', 'logic-pragmas.txt', '\nParameters: x has n and m f-denominated c-coins locked in z on k as the customer of y; y has n and m f-denominated c-coins locked in z on k as the provider of x.', ''),
    # Ads pays coins: Post locks the budget, and View and Click pay from it, up to the cap of the ad (audit issue 223; Calculus T32, 2026-12-29); no clause changes
    ('Ads', 'logic-pragmas.txt', 'Alice, Bob and Carol are persons, Orga a community, Ad an ad.', 'Alice, Bob and Carol are persons, Orga a community, Dollar a fiat currency, Ad an ad, Budget, Price, Cap, Earned and Raised numbers.'),
    ('Ads', 'logic-pragmas.txt', '1. ■ Posting. Post: Bob may post Ad in Orga, provided Bob is an advertiser of Orga. Bob posts the ad to the members he points to, and its budget, which he holds, is then locked. Send ad: Ad of Bob goes to Alice in Orga, provided Bob has Ad posted in Orga, Bob points to Alice and Alice is a member of Orga. Pass: Alice may pass Ad of Bob to Carol in Orga, provided Alice is a member of Orga, Alice has received Ad of Bob in Orga, Alice points to Carol and Carol is a member of Orga.', '1. ■ Posting. Post: Bob may post Ad in Orga locking Budget Dollar-denominated Orga-coins, provided Bob is an advertiser of Orga, Bob reads in Ad the currency Dollar and Bob reads in Ad the budget Budget. Bob posts the ad to the members he points to, and its budget, which he holds, is then locked. Send ad: Ad of Bob goes to Alice in Orga, provided Bob has Ad posted in Orga, Bob points to Alice and Alice is a member of Orga. Pass: Alice may pass Ad of Bob to Carol in Orga, provided Alice is a member of Orga, Alice has received Ad of Bob in Orga, Alice points to Carol and Carol is a member of Orga.'),
    ('Ads', 'logic-pragmas.txt', "3. ◆ Viewing and clicking. View: Alice may attest a view of Ad of Bob, provided Alice has been shown Ad of Bob in Orga. Click: Alice may attest a click of Ad of Bob, provided Alice has been shown Ad of Bob in Orga. The ad's budget then pays Alice its coins for the view or the click, up to the most one member may earn from it.", "3. ◆ Viewing and clicking. View: Alice may attest a view of Ad of Bob in Orga for Price Dollar-denominated Orga-coins, her earnings from Ad rising from Earned to Raised, provided Alice has been shown Ad of Bob in Orga, Alice reads in Ad the currency Dollar, Alice reads in Ad the price Price of a view, Alice reads in Ad the cap Cap, Raised is Earned plus Price and Raised is at most Cap. Click: Alice may attest a click of Ad of Bob in Orga for Price Dollar-denominated Orga-coins, her earnings from Ad rising from Earned to Raised, provided Alice has been shown Ad of Bob in Orga, Alice reads in Ad the currency Dollar, Alice reads in Ad the price Price of a click, Alice reads in Ad the cap Cap, Raised is Earned plus Price and Raised is at most Cap. The ad's budget then pays Alice its coins for the view or the click, up to the most one member may earn from it."),
    ('Ads', 'logic-pragmas.txt', 'Vocabulary: y has d posted in z = posted(y,d,z); y has the budget of d locked in z = budget_locked(y,d,z); x has received d of y in z = received(x,d,y,z); d is for the profile of x = for_profile(x,d); x has been shown d of y in z = ad_shown(x,d,y,z); x has attested a view of d of y = viewed(x,d,y); x has attested a click of d of y = clicked(x,d,y); y has sent d to x in z = sent(y,d,x,z).', 'Vocabulary: x reads in d the currency c = ad_currency(x,d,c); x reads in d the budget n = ad_budget(x,d,n); x reads in d the price n of a view = view_price(x,d,n); x reads in d the price n of a click = click_price(x,d,n); x reads in d the cap n = ad_cap(x,d,n); y has d posted in z = posted(y,d,z); y has n c-denominated z-coins locked for d = ad_coins(y,d,z,c,*n); x has earned n from d of y in z = ad_earned(x,d,y,z,n); x has received d of y in z = received(x,d,y,z); d is for the profile of x = for_profile(x,d); x has been shown d of y in z = ad_shown(x,d,y,z); x has attested a view of d of y = viewed(x,d,y); x has attested a click of d of y = clicked(x,d,y); y has sent d to x in z = sent(y,d,x,z).'),
    ('Ads', 'logic-pragmas.txt', 'After y posts d in z, which requires y does not have d posted in z: y has d posted in z and y has the budget of d locked in z.', 'After y posts d in z locking n c-denominated z-coins, which requires y does not have d posted in z: y has d posted in z, no longer y holds n c-denominated z-coins and y has n c-denominated z-coins locked for d.'),
    ('Ads', 'logic-pragmas.txt', 'After x is shown d of y in z, which requires x has not been shown d of y in z: x has been shown d of y in z.', 'After x is shown d of y in z, which requires x has not been shown d of y in z: x has been shown d of y in z and x has earned 0 from d of y in z.'),
    ('Ads', 'logic-pragmas.txt', 'After x attests a view of d of y: x has attested a view of d of y.', "After x attests a view of d of y in z for n c-denominated z-coins, x's earnings from d rising from e to f: x has attested a view of d of y, no longer x has earned e from d of y in z, x has earned f from d of y in z, no longer y has n c-denominated z-coins locked for d and x holds n c-denominated z-coins."),
    ('Ads', 'logic-pragmas.txt', 'After x attests a click of d of y: x has attested a click of d of y.', "After x attests a click of d of y in z for n c-denominated z-coins, x's earnings from d rising from e to f: x has attested a click of d of y, no longer x has earned e from d of y in z, x has earned f from d of y in z, no longer y has n c-denominated z-coins locked for d and x holds n c-denominated z-coins."),
    ('Ads', 'logic-pragmas.txt', 'Environment: d is for the profile of x.', 'Functional: x reads in d the currency c; x reads in d the budget n; x reads in d the price n of a view; x reads in d the price n of a click; x reads in d the cap n.\nEnvironment: d is for the profile of x; x reads in d the currency c; x reads in d the budget n; x reads in d the price n of a view; x reads in d the price n of a click; x reads in d the cap n.'),
    # The Calculus, Section 2.1: a condition that no name is in a place is written `not ... any' (Calculus T32, 2026-12-29)
    ('Booking', 'logic-pragmas.txt', 's of r is free in z: z has s of r booked by no one.', 's of r is free in z: z does not have s of r booked by any.'),
    # GO T20, 2026-12-29: Orga has the bound, by its bylaws, and the bookings; Alice has not the bound
    ('Booking', 'logic-pragmas.txt', 'Alice has fewer outstanding bookings in Orga than the bound', 'Orga sees that Alice has fewer outstanding bookings than the bound'),
    ('Booking', 'logic-pragmas.txt', 'x has fewer outstanding bookings in z than the bound = under_bound(x,z)', 'z sees that x has fewer outstanding bookings than the bound = under_bound(z,x)'),
    ('Booking', 'logic-pragmas.txt', 'x has fewer outstanding bookings in z than the bound.', 'z sees that x has fewer outstanding bookings than the bound.'),
    ('Websites', 'logic-pragmas.txt', '= page(x,p,t,v)', '= page(x,t,p,v)'),     # the order of the phrase (GW T7, 2026-12-29 22:40 UTC)
    ('Websites', 'logic-pragmas.txt', 'p is unused by x: x has the page no one under p as anyone.', 'p is unused by x: x does not have the page any under p as any.'),
    # The Calculus, Section 2: a citation names one act; each act of a clause of several is cited by its name (Calculus T32, 2026-12-29)
    ('Bonds', 'logic-pragmas.txt', 'Ask: Coins:4. ', 'Ask: Coins:4 Ask. Name issuer: Coins:4 Name issuer. '),
    ('Denominated Currencies', 'logic-pragmas.txt', 'Redeem: Bonds:1. ', 'Redeem: Bonds:1 Redeem. Redeem coin against bond: Bonds:1 Redeem coin against bond. Redeem bond: Bonds:1 Redeem bond. Redeem bond against bond: Bonds:1 Redeem bond against bond. '),
    # the clause is of persons only (Calculus T33's list, 2026-12-30 17:25 UTC; GFF T12)
    ('Feeds', 'logic-pragmas.txt', '1. ■ Post: Alice may post Item to her feed. Alice has a feed,', '1. ■ Post: Alice may post Item to her feed, provided Alice is a person. Alice has a feed,'),
    ('Feeds', 'logic-pragmas.txt', '3. ■ Labeled point transitive: Labelled Overlay:2, only if Carol knows Alice.', '3. ■ Labeled point transitive: Labelled Overlay:2 Labeled point transitive, only if Carol knows Alice. Labeled point transitive friend: Labelled Overlay:2 Labeled point transitive friend, only if Carol knows Alice.'),
    ('Mutual Credit', 'logic-pragmas.txt', 'Swap: Denominated Currencies:2, only if every member is then in the red by at most 1000 coins.', 'Swap: Denominated Currencies:2 Swap, only if every member is then in the red by at most 1000 coins. Redeem: Denominated Currencies:2 Redeem, only if every member is then in the red by at most 1000 coins. Redeem coin against bond: Denominated Currencies:2 Redeem coin against bond, only if every member is then in the red by at most 1000 coins. Redeem bond: Denominated Currencies:2 Redeem bond, only if every member is then in the red by at most 1000 coins. Redeem bond against bond: Denominated Currencies:2 Redeem bond against bond, only if every member is then in the red by at most 1000 coins. Deposit: Denominated Currencies:2 Deposit, only if every member is then in the red by at most 1000 coins. Deposit own coins: Denominated Currencies:2 Deposit own coins, only if every member is then in the red by at most 1000 coins. Deposit with the issuer: Denominated Currencies:2 Deposit with the issuer, only if every member is then in the red by at most 1000 coins. Deposit more: Denominated Currencies:2 Deposit more, only if every member is then in the red by at most 1000 coins. Deposit own bonds: Denominated Currencies:2 Deposit own bonds, only if every member is then in the red by at most 1000 coins. Deposit bond with the issuer: Denominated Currencies:2 Deposit bond with the issuer, only if every member is then in the red by at most 1000 coins. Deposit bond more: Denominated Currencies:2 Deposit bond more, only if every member is then in the red by at most 1000 coins.'),
    # No phrase has 'exactly' (Calculus T32 to GO T20 and Currencies T29, 2026-12-29 19:10 UTC; file 107)
    ('Shareholding Corporation', 'logic-pragmas.txt', 'Bob holds exactly Held shares of Orga', 'Bob holds Held shares of Orga'),
    ("Consumers' Cooperative", 'logic-pragmas.txt', 'Orga has paid exactly Sum coins for Ware', 'Orga has paid Sum coins for Ware'),
    ('Trading Company', 'logic-pragmas.txt', 'z has paid a coin for v = paid_for(z,v,*1); z has paid n coins for v = paid_for(z,v,*n); z has paid exactly n coins for v = paid_for(z,v,#n);', 'z has paid n coins for v = paid_for(z,v,n);'),
    ('Trading Company', 'logic-pragmas.txt', '\nAfter x and y decide that z pays y n w-coins for v:', '\nFunctional: z has paid n coins for v.\nAfter x and y decide that z pays y n w-coins for v, which requires z has not paid any coins for v:'),
    ('Trading Company', 'logic-pragmas.txt', 'Orga has paid a coin for Ware', 'Orga has paid any coins for Ware'),
    ('Mutual Credit', 'logic-pragmas.txt', 'Pay: Denominated Currencies:4, only if every member is then in the red by at most 1000 coins.', 'Pay accepted coins: Denominated Currencies:4 Pay accepted coins, only if every member is then in the red by at most 1000 coins. Pay own accepted coins: Denominated Currencies:4 Pay own accepted coins, only if every member is then in the red by at most 1000 coins. Pay accepted coins to the issuer: Denominated Currencies:4 Pay accepted coins to the issuer, only if every member is then in the red by at most 1000 coins.'),
    # The Calculus, Definition Full text, item 1: the vocabulary says the lift, so the line `Kind of note' goes (Calculus T32, 2026-12-29)
    ('Denominated Coins', 'logic-pragmas.txt', '\nKind of note: note, Dollar-denominated y-notes of type t for y-notes of type t.', ''),
    # Time and Place (Udi, 2026-12-29 20:19 UTC; the Calculus's record, item 349): the first lines of the contracts that read the current date
    ('Bonds', 'contract.txt', 'Bonds inherits from Coins.', 'Bonds inherits from Coins and Time.'),
    ('Chat', 'contract.txt', 'Chat inherits from Groups.', 'Chat inherits from Groups and Time.'),
    ('Chess', 'contract.txt', 'Chess is a subcontract of Friendship.', 'Chess is a subcontract of Friendship and Time.'),
    ('Library', 'logic-pragmas.txt', 'Day a day and Today a date', 'Day and Today dates'),     # one type of a date, as Chess has it (GCE T7, 2026-12-29 21:23 UTC)
    ('Library', 'contract.txt', 'Library is a subcontract of Acquaintance.', 'Library is a subcontract of Acquaintance and Time.'),
    # the date is of the lender: Bob's date was a condition too, and stood still on his phone while Alice's phone was off (Distributed #21, 2026-12-31 09:26 UTC; Calculus T33)
    ('Library', 'logic-pragmas.txt', 'Alice and Bob have the date Today and', 'the current date is Today for Alice and'),
    ('Library', 'logic-pragmas.txt', '\nx and y have the date e: the current date is e for x and the current date is e for y.', ''),
    # Financial Organisation writes each act taken for an organisation (GO T20, 2026-12-29 17:53 UTC, items 8 and 9; Udi, 2026-12-29 20:19 UTC)
    ('Bank', 'contract.txt', 'Bank inherits from Organisation and Denominated Currencies', 'Bank inherits from Financial Organisation'),
    ('Bank', 'logic-pragmas.txt', 'Bank unites Organisation and Denominated Currencies, and extends the union', 'Bank inherits from Financial Organisation'),
    ('Corporation', 'contract.txt', 'Corporation inherits from Organisation and Denominated Currencies', 'Corporation inherits from Financial Organisation'),
    ('Corporation', 'logic-pragmas.txt', 'Corporation unites Organisation and Denominated Currencies, and extends the union', 'Corporation inherits from Financial Organisation'),
    ('Cooperative', 'contract.txt', 'Cooperative inherits from Constitution and Denominated Currencies', 'Cooperative inherits from Constitution and Financial Organisation'),
    ('Cooperative', 'logic-pragmas.txt', 'Cooperative unites Constitution and Denominated Currencies', 'Cooperative unites Constitution and Financial Organisation'),
    ('Shares', 'contract.txt', 'Shares inherits from Organisation and Notes.', 'Shares inherits from Financial Organisation.'),
    ('Shares', 'logic-pragmas.txt', 'Shares unites Organisation and Notes, and extends the union.', 'Shares inherits from Financial Organisation.'),
    ('Shares', 'logic-pragmas.txt', 'x holds a share of z = note(x,z,share,*1); x holds n shares of z = note(x,z,share,*n); x holds exactly n shares of z = note(x,z,share,#n); z holds n shares of w in escrow from x for y on k = escrow_note(z,w,share,x,y,k,*n).', 'x holds an f-denominated share of z = note(x,z,share,f,*1); x holds n f-denominated shares of z = note(x,z,share,f,*n); x holds exactly n f-denominated shares of z = note(x,z,share,f,#n); z holds n f-denominated shares of w in escrow from x for y on k = escrow_note(z,w,share,f,x,y,k,*n).'),
    ('Shareholding Corporation', 'logic-pragmas.txt', '; x holds an f-denominated share of z = note(x,z,share,f,*1); x holds n f-denominated shares of z = note(x,z,share,f,*n); x holds exactly n f-denominated shares of z = note(x,z,share,f,#n)', ''),
    ('Shareholding Corporation', 'logic-pragmas.txt', 'Bob holds a share of Orga, Bob holds Held shares of Orga', 'Bob holds a Dollar-denominated share of Orga, Bob holds Held Dollar-denominated shares of Orga'),
    ('Programs', 'logic-pragmas.txt', '= participant(x,p,z,y)', '= program_participant(x,p,z,y)'),     # Organisation has participant (GCE T7, 2026-12-29 22:24 UTC; GSA T15)
    # no literal of the Calculus counts atoms (Definition Syntax): in each contract that did, the words that it had are of a computable phrase or of one fact (GRH T5, 2026-12-30 03:42 UTC)
    ('Consensus DAO', 'logic-pragmas.txt', "Alice holds the votes of more than 0 persons against Prop of Alice's Delos", "Alice holds any's vote against Prop of Alice's Delos"),
    ('Resilient Feeds', 'logic-pragmas.txt', 'Vocabulary: y has been pointed to by x with a w-pointer = pointed(y,x,w).', 'Vocabulary: y has been pointed to by x with a w-pointer = pointed(y,x,w); x has a w-pointer to fewer than d persons = few_pointers(x,w).\nEnvironment: x has a w-pointer to fewer than d persons.'),
]
# The same for a contract of the digital sphere only.
RULES_DIG = [
    ('*', '*', 'Knowledge', 'Identity'),
    ('*', '*', 'Forwarding', 'Signing'),
    ('AI Agents', '*', 'Enter: ', 'Create: '),
    ('AI Agents', 'logic-pragmas.txt', "Make guardian: Guardians:2 Make guardian, only if Alf holds the attestation Proof, and then Bob holds a record of Alf's attestation Proof.",
     'Make guardian: Guardians:2 Make guardian, only if Alf holds the attestation Proof.'),      # GAI T18, 2026-12-19, item 1: since Make guardian requires friends, Bob holds the record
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
    # GAI T18, 2026-12-19, for Definition Well-formed implication, W7: Alice, the guardian, holds both records, and is the initiator
    ('AI Agents', 'logic-pragmas.txt', 'AI agents befriend: Guardians:4 Wards befriend, only if Alf holds the attestation Proof and Will holds the attestation Seal.',
     "AI agents befriend: Guardians:4 Wards befriend, only if Alf holds the attestation Proof, Will holds the attestation Seal, Alice holds a record of Alf's attestation Proof and Alice holds a record of Will's attestation Seal."),
    ('AI Agents', 'logic-pragmas.txt', 'AI agents of one guardian befriend: Guardians:4 Wards of one guardian befriend, only if Alf holds the attestation Proof and Will holds the attestation Seal.',
     "AI agents of one guardian befriend: Guardians:4 Wards of one guardian befriend, only if Alf holds the attestation Proof, Will holds the attestation Seal, Alice holds a record of Alf's attestation Proof and Alice holds a record of Will's attestation Seal."),
    # GSA T13, 2026-12-19, for Definition Well-formed implication, W7: Bob holds the link by Mail under Name (GNA's box: "by her email address and name if not")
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
    ('Provenance Groups', 'logic-pragmas.txt', 'Agent message: Alf may send Text to Bob, provided Alf is an AI agent, Alf holds the attestation Proof, Alf has Alice as a guardian, Alf holds the item Text, Alf is the author of Text and Alf and Bob are friends.', 'Agent message: Alf sends Text to Bob by judgement, provided Alf is an AI agent, Alf is not retired, Alf is allowed the act AgentMessage, Alf holds the attestation Proof, Alf has Alice as a guardian, Alf holds the item Text, Alf is the author of Text, Alf and Bob are friends and Alf judges to send Text to Bob.'),
    ('Provenance Groups', 'logic-pragmas.txt', 'Logic pragmas.\n', 'Logic pragmas.\nVocabulary: z judges to send t to y = judges_message(z,t,y); z has sent t to y = sent(z,t,y).\nComputable: z judges to send t to y.\nAfter x sends t to y by judgement, which requires x has not sent t to y: y has the message t from x, x is forwarding t to y, y is receiving t from x and x has sent t to y.\n'),
    # Services, the word of its definition (Udi 2026-12-27 18:51 UTC, file 96 item 12; the digital paper at 816fc62)
    ('Services', 'contract.txt', 'is a ward operated by a machine', 'is a ward hosted by a machine'),
    ('Services', 'logic-pragmas.txt', 'is a ward operated by a machine', 'is a ward hosted by a machine'),
    ('Services', 'contract.txt', ' (GSC, From Grassroots Contract to Grassroots App, https://arxiv.org/abs/2609.06231)', ''),
    # Udi's Part C, item 10 (Maths #37, 2026-12-19 07:51 UTC): an act requires each fact it ends; Grassroots-Audit 301, test 3 (GSA T13, GM T2)
    # the permission of a ward, and its guardian (Maths #54, clause 4 of Rendezvous, 2026-12-31)
    ('Rendezvous', 'contract.txt', 'naming him, a person and a rendezvous server.', 'naming him, a party and a rendezvous server.'),
    ('Rendezvous', 'contract.txt', 'Alice, Bob and Carol are persons, Dave a service.', 'Alice, Bob and Carol are persons, Dave a service; in clause 4 Alice and Bob are parties.'),
    ('Rendezvous', 'contract.txt', '4. ■ Reconnection. Permit:', '4. ■ Reconnection. Tell of server: Carol may tell her ward Bob of Dave, whom she knows, with the consent of Bob; Bob then knows Dave. Permit:'),
    ('Rendezvous', 'contract.txt', 'that names her and Dave. Reach:', 'that names her and Dave. Show permission: Bob, a ward, shows each permission of his to each guardian of his. Reach:'),
    ('Rendezvous', 'contract.txt', 'Withdraw: Bob may withdraw the permission with Dave.', 'Withdraw, Guardian withdraw: Bob, or a guardian of his, may withdraw the permission with Dave.'),
    ('Rendezvous', 'contract.txt', 'Rendezvous inherits from Services.', 'Rendezvous inherits from Services and Digital Time.'),     # a link expires by the current time of the server (Udi, 2026-12-29 21:55 UTC, file 112, item 16)
    ('Rendezvous', 'logic-pragmas.txt', 'After y presents n of x to d: no longer d has n registered for x,', 'After y presents n of x to d, which requires d has n registered for x: no longer d has n registered for x,'),
    ('Directory', 'logic-pragmas.txt', 'After x delists from d by e under m on its page: no longer', 'After x delists from d by e under m on its page, which requires d lists x by e under m on its page: no longer'),
    ('Directory', 'logic-pragmas.txt', 'After x delists from d by e under m off its page: no longer', 'After x delists from d by e under m off its page, which requires d lists x by e under m off its page: no longer'),
    # a one-time key is for anonymous meetings (Udi, 2026-12-28 13:40 UTC; the digital paper at 2aa0ceb, record item 62)
    ('Anonymous Rendezvous', 'contract.txt', 'A *one-time key* is a key pair its maker uses for one meeting.', 'A *one-time key* is a key pair its maker uses for anonymous meetings.'),
    ('Anonymous Rendezvous', 'logic-pragmas.txt', 'A *one-time key* is a key pair its maker uses for one meeting.', 'A *one-time key* is a key pair its maker uses for anonymous meetings.'),
    ('Anonymous Rendezvous', 'logic-pragmas.txt', 'd has the keys k and l presented by x = presented_keys(d,k,l,x).', 'd has the keys k and l presented by x = presented_keys(d,k,l,x); x has the address of y by k and l from d = address_by(x,y,k,l,d).'),
    ('Anonymous Rendezvous', 'logic-pragmas.txt', 'After d matches x and y on k and l, which requires x does not have the address of y and y does not have the address of x: no longer d has the keys k and l presented by x, no longer d has the keys l and k presented by y, x has the address of y and y has the address of x.', 'After d matches x and y on k and l, which requires that d has the keys k and l presented by x and d has the keys l and k presented by y: no longer d has the keys k and l presented by x, no longer d has the keys l and k presented by y, x has the address of y by k and l from d and y has the address of x by l and k from d.'),     # the server in the address (Audit 312; GSA T13 and GM T2, 2026-12-19 10:04 UTC)
    ('Anonymous Rendezvous', 'logic-pragmas.txt', 'Dave a service, Key and Other one-time keys.', 'Dave a service, Key and Pair one-time keys.'),     # GSA T14, 2026-12-26 16:37 UTC: Other is a type in Notes
    ('Anonymous Rendezvous', 'logic-pragmas.txt', 'the keys Key and Other signed with Key', 'the keys Key and Pair signed with Key'),
    ('Anonymous Rendezvous', 'logic-pragmas.txt', 'knows the public key of Other,', 'knows the public key of Pair,'),
    ('Anonymous Rendezvous', 'logic-pragmas.txt', 'Alice and Bob on Key and Other.', 'Alice and Bob on Key and Pair.'),
    ('Anonymous Matching', 'logic-pragmas.txt', 'Meet: Matching:2, only if Alice has the address of Carol and Carol has the address of Alice.', 'Meet: Matching:2, only if Post carries the public key of Key, Reply carries the public key of Pair, Alice has the address of Carol by Key and Pair from Dave, Carol has the address of Alice by Pair and Key from Dave and Dave is named by the one of Post and Reply whose public key has the smaller hash.'),     # GM T3, 2026-12-26 16:40 UTC
    # "meeting key" for "one-time key" (Udi, 2026-12-29 11:22 UTC; record item 64 of the digital paper; GSA T15, 2026-12-29 11:49 UTC; GM T4 agrees)
    ('Anonymous Rendezvous', 'contract.txt', 'A *one-time key* is', 'A *meeting key* is'),
    ('Anonymous Rendezvous', 'contract.txt', 'each holding a one-time key and', 'each holding a meeting key and'),
    ('Anonymous Rendezvous', 'logic-pragmas.txt', 'A *one-time key* is', 'A *meeting key* is'),
    ('Anonymous Rendezvous', 'logic-pragmas.txt', 'Key and Pair one-time keys.', 'Key and Pair meeting keys.'),
    ('Anonymous Rendezvous', 'logic-pragmas.txt', 'provided Alice holds the one-time key Key,', 'provided Alice holds the meeting key Key,'),
    ('Anonymous Rendezvous', 'logic-pragmas.txt', 'x holds the one-time key k = one_time_key(x,k)', 'x holds the meeting key k = meeting_key(x,k)'),
    ('Anonymous Rendezvous', 'logic-pragmas.txt', ': x holds the one-time key k;', ': x holds the meeting key k;'),
    # the two acts of the Logic pragmas (file 121 of the Calculus, for Udi's yes)
    ('Anonymous Rendezvous', 'contract.txt', '1. ■ Meet. Present:', '1. ■ Meet. Make key: Alice may make a meeting key. Learn key: Alice may record the public key of a meeting key. Present:'),
    # the two phrases of keys are facts, which Make key and Learn key record (GSA T15, 2026-12-30): neither is computed from the terms or from the state of the person
    ('Anonymous Rendezvous', 'logic-pragmas.txt', '1. ■ Meet. Present:', '1. ■ Meet. Make key: Alice may make the meeting key Key, provided Alice is a person. Key is a new key pair. Learn key: Alice may record the public key of Pair, provided Alice is a person. Present:'),
    ('Anonymous Rendezvous', 'logic-pragmas.txt', 'After x presents to d the keys', 'After x makes the meeting key k, which requires x does not hold the meeting key k: x holds the meeting key k.\nAfter x records the public key of k, which requires x does not know the public key of k: x knows the public key of k.\nAfter x presents to d the keys'),
    ('Anonymous Rendezvous', 'logic-pragmas.txt', '\nEnvironment: x holds the meeting key k; x knows the public key of k.', ''),
    # a post has the meeting key of its maker and names a server that its maker knows; its maker holds the key by Post, and by Tell and Return the receiver knows its public key, so no person types a key (GM T4, 2026-12-30)
    ('Anonymous Matching', 'logic-pragmas.txt', 'Alice and Carol are persons, Dave', 'Alice, Bob and Carol are persons, Dave'),
    ('Anonymous Matching', 'logic-pragmas.txt', '1. ■ Meet. Present:', '1. ■ Meet. Post: Gossip:1, only if Alice sees that Post carries the public key of Key, Alice does not hold the meeting key Key, Alice sees that Post names Dave and Alice knows Dave, and then Alice holds the meeting key Key. Key is a new key pair. Tell: Gossip:2, only if Alice sees that Post carries the public key of Key, and then Bob knows the public key of Key. Return: Matching:1, only if Bob sees that Reply carries the public key of Pair, and then Alice knows the public key of Pair. Present:'),
    ('Anonymous Matching', 'logic-pragmas.txt', '; d is named by the one of p and q whose public key has the smaller hash, for x = pair_server', '; x sees that p names d = names_server(x,p,d); d is named by the one of p and q whose public key has the smaller hash, for x = pair_server'),
    ('Anonymous Matching', 'logic-pragmas.txt', '\nEnvironment: p carries the public key of k, for x;', '\nEnvironment: p carries the public key of k, for x; x sees that p names d;'),
    ('Anonymous Matching', 'contract.txt', 'of a one-time key of its maker', 'of a meeting key of its maker'),
    ('Anonymous Matching', 'contract.txt', 'with the one-time keys of the two posts', 'with the meeting keys of the two posts'),
    ('Anonymous Matching', 'logic-pragmas.txt', 'of a one-time key of its maker', 'of a meeting key of its maker'),
    ('Anonymous Matching', 'logic-pragmas.txt', 'Key and Pair one-time keys.', 'Key and Pair meeting keys.'),
    # Maths #37, 2026-12-19 15:34 UTC, at Udi's 15:30 UTC "ok, apply all changes and push": docs/marked-changes-68-2026-12-19.md of the Calculus repo, items 13 to 17 and 20
    ('Promoted Community Market', '*', 'An *offer* is a listing of Community Market,', 'An *offer* is a listing of Digital Community Market,'),     # item 13
    # GM T4, 2026-12-29: whether Alice is a seller or a buyer of the network is not in her state alone, so no algorithm computes 'Post suits Alice in Orga' (IVMAT, Appendix B, "Computable phrases"); a contract cites an act once (the Calculus, Definition Full text), so Post request is an act of its own (Calculus T32)
    ('Promoted Community Market', 'logic-pragmas.txt', 'Alice is a person, Orga a community network, Post a post.', 'Alice is a person, Orga a community, Net a community network, Dollar a fiat currency, Dave a service, Post a post, Key a meeting key, Budget a number.'),
    ('Promoted Community Market', 'logic-pragmas.txt', '1. ■ Post: Promoted Gossip:1, only if Post suits Alice in Orga.', '1. ■ Post. Post offer: Promoted Gossip:1, only if Alice sees that Budget is a budget of a new post, Alice sees that Post is an offer, Net has Orga as its community and Alice is a seller of Net. Post request: Alice may make the request Post with the meeting key Key and the budget Budget of Dollar-denominated Orga-coins, provided Alice sees that Budget is a budget of a new post, Alice sees that Post is a request, Alice sees that Post carries the public key of Key, Alice sees that Post names Dave, Alice knows Dave, Net has Orga as its community and Alice is a buyer of Net. Key is a new key pair.'),
    ('Promoted Community Market', 'logic-pragmas.txt', 'Vocabulary: p suits x in z = suits(x,p,z).\nEnvironment: p suits x in z.', 'Vocabulary: x sees that p is an offer = offer(x,p); x sees that p is a request = request(x,p).\nAfter x makes the request p with the meeting key k and the budget n of c-denominated z-coins, which requires that x has not made the post p and x does not hold the meeting key k: x has made the post p, x holds the post p, x holds the meeting key k, x has the budget n for p, no longer x holds n c-denominated z-coins, x holds n c-denominated z-coins for p and x has a part of the budget n for p to take.\nComputable: x sees that p is an offer; x sees that p is a request.'),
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
    ('Public Websites', 'logic-pragmas.txt', 'Adopt: Alice may adopt Mira under Addr with Pages, with the consent of Mira, provided Alice is a person, Alice has opened her website, Alice has Pages as public pages, Alice knows Mira and Mira is a mirroring server.', 'Adopt: Alice may adopt Mira under Addr with Pages, provided Alice is a person, Alice has opened her website, Alice has Pages as public pages, Alice knows Mira, Mira is a mirroring server, Mira is not retired, Mira is allowed the act Adopt and Mira judges by Adopt to adopt Alice under Addr.'),
    ('Public Websites', 'logic-pragmas.txt', 'Drop: Mira may drop Alice under Addr with Pages.', 'Drop: Mira drops Alice under Addr with Pages by judgement, provided Mira is not retired, Mira has Dave as a guardian, Mira is allowed the act Drop and Mira judges by Drop to drop Alice under Addr.'),
    ('Public Websites', 'logic-pragmas.txt', '\nEnvironment: x has s as public pages.', ''),
    ('Public Websites', 'logic-pragmas.txt', 'x has s as public pages = public_pages(x,s).', 'x has s as public pages = public_pages(x,s); d judges by m to adopt x under w = judges_adopt(d,m,x,w); d judges by m to drop x under w = judges_drop(d,m,x,w).\nComputable: x has s as public pages; d judges by m to adopt x under w; d judges by m to drop x under w.'),
    # a guardian may be a ward (GW T8, 2026-12-30)
    ('Public Websites', 'logic-pragmas.txt', 'Alice and Carol are persons, Mira a service,', 'Alice and Carol are persons, Dave a party, Mira a service,'),
    ('Public Websites', 'logic-pragmas.txt', 'After d drops x under w with s:', 'After d drops x under w with s by judgement:'),
    ('Provenance Groups', 'contract.txt', '1. ■ Agent message: An AI agent may send a message to a friend (Groups:1).', '1. ■ Agent message: An AI agent, when allowed (Guardians:2 Allow), sends a message to a friend (Groups:1), by its judgement.'),     # item 17
    ('Tennis Courts', 'contract.txt', '4. ■ Withdraw: Carol', '4. ■ Withdraw as partner: Carol'),     # item 20
    ('Tennis Courts', 'logic-pragmas.txt', '4. ■ Withdraw: Carol', '4. ■ Withdraw as partner: Carol'),
    # AppStore: the friendship by which a program is offered is that of Signing (Udi 2026-12-26 07:39 UTC, item 15 of docs/marked-changes-86-2026-12-25.md of the Calculus; GSA T14, 2026-12-23 21:44 UTC)
    ('AppStore', 'contract.txt', 'AppStore inherits from Programs and Services (', 'AppStore inherits from Programs, Signing and Services ('),
    ('AppStore', 'logic-pragmas.txt', 'AppStore unites Programs and Services, and extends the union', 'AppStore unites Programs, Signing and Services, and extends the union'),
    # GSA T13, 16:04 UTC (confirm-7d4052179.md, items 3 and 4), W2
    ('AppStore', 'logic-pragmas.txt', 'After x delists from d p of y:', 'After x delists from d p of y, which requires d lists p of y:'),
    ('AppStore', 'logic-pragmas.txt', "After x withdraws x's declaration of trust in d:", "After x withdraws x's declaration of trust in d, which requires x trusts the store d:"),
    # GM T2, 16:04 UTC (/mnt/project-files/spheres/review-2026-12-19/GM/confirm-7d4052179.md): W7 of Organisation ward acquaint; Q of Tennis Courts:4 and 5, the partner's booking
    # The clause "Organisation ward acquaint" is deleted: Wards acquaint of Guardians:4 has its effect (GM T4; Udi, 2026-12-29 12:14 UTC, record item 343, file 102, items 6 to 8)
    ('Promoted Matching', 'contract.txt', '\n1. ■ Organisation and ward. Organisation ward acquaint: Orga, an organisation, and Wendy, a ward, may jointly come to know each other.', ''),
    ('Promoted Matching', 'logic-pragmas.txt', ', and extends the union.\n1. ■ Organisation and ward. Organisation ward acquaint: Orga and Wendy may jointly come to know each other, provided Orga is an organisation, Orga has Alice as an officer, Wendy is a ward and Wendy has Bob as a guardian.\nLogic pragmas.\nAfter x and y come to know each other: x and y know each other.', '.'),
    ('Rehearsal Rooms', 'contract.txt', '\n1. ■ Organisation and ward. Organisation ward acquaint: Orga, an organisation, and Wendy, a ward, may jointly come to know each other.', ''),
    ('Rehearsal Rooms', 'logic-pragmas.txt', ', and extends the union.', '.'),
    ('Rehearsal Rooms', 'logic-pragmas.txt', '\n1. ■ Organisation and ward. Organisation ward acquaint: Orga and Wendy may jointly come to know each other, provided Orga is an organisation, Orga has Alice as an officer, Wendy is a ward and Wendy has Bob as a guardian.', ''),
    ('Rehearsal Rooms', 'logic-pragmas.txt', '\nAfter x and y come to know each other: x and y know each other.', ''),
    ('Tennis Courts', 'contract.txt', 'than the bound; Carol is the partner of the booking.', 'than the bound, provided Alice knows Carol; Carol is the partner of the booking.'),
    ('Tennis Courts', 'contract.txt', 'than the bound; so a partner', 'than the bound, provided Alice knows Carol. So a partner'),
    ('Tennis Courts', 'contract.txt', '\n2. ■ Organisation and ward. Organisation ward acquaint: Club, an organisation, and Wendy, a ward, may jointly come to know each other.\n3. ■ Cancel', '\n2. ■ Cancel'),
    ('Tennis Courts', 'logic-pragmas.txt', '\n2. ■ Organisation and ward. Organisation ward acquaint: Club and Wendy may jointly come to know each other, provided Club is an organisation, Club has Alice as an officer, Wendy is a ward and Wendy has Bob as a guardian.\n3. ■ Cancel', '\n2. ■ Cancel'),
    ('Tennis Courts', 'logic-pragmas.txt', '\nAfter x and y come to know each other: x and y know each other.', ''),
    ('Tennis Courts', '*', '\n4. ■ Withdraw as partner: ', '\n3. ■ Withdraw as partner: '),
    ('Tennis Courts', '*', '\n5. ■ Partner: ', '\n4. ■ Partner: '),
    ('Tennis Courts', 'logic-pragmas.txt', 'with the consent of Carol, and then Club has Slot of Court partnered by Carol.', 'with the consent of Carol, and then Club has Slot of Court partnered by Carol and Carol has a booking of Slot of Court in Club.'),
    # "Renaming of" is not in the Calculus: a court is a resource, so that the court partnered is the resource booked (GM T4, 2026-12-29)
    ('Tennis Courts', 'logic-pragmas.txt', '\nRenaming of Booking: a court for a resource.', ''),
    ('Tennis Courts', 'logic-pragmas.txt', 'Club an organisation, Court a court, Slot a slot.', 'Club an organisation, Court a resource, Slot a slot.'),
    ('Rehearsal Rooms', 'logic-pragmas.txt', '\nLogic pragmas.\nRenaming of Booking: a room for a resource.', ''),
    # Cancel ends the booking of the one who booked, and the partner's booking ends by an act with no guard of the club and the partner (GM T4, 2026-12-29)
    ('Tennis Courts', 'logic-pragmas.txt', '2. ■ Cancel: Booking:2, and then Club has Slot of Court partnered by no one.', '2. ■ Cancel: Booking:2. Cancel partner: Carol withdraws from Slot of Court in Club, provided Club has Slot of Court booked by no one.'),
    ('Tennis Courts', 'logic-pragmas.txt', 'in Club, provided Club has Slot of Court booked by Alice, Club has Slot of Court partnered by no one,', 'in Club, provided Alice has a booking of Slot of Court in Club, Club has Slot of Court booked by Alice, Club has Slot of Court partnered by no one,'),
    ('Tennis Courts', 'logic-pragmas.txt', 'After x withdraws from s of r in z: no longer z has s of r partnered by x.', 'After x withdraws from s of r in z: no longer z has s of r partnered by x and no longer x has a booking of s of r in z.'),
    ('Tennis Courts', 'logic-pragmas.txt', 'After x and y partner s of r in z: z has s of r partnered by y.', 'After x and y partner s of r in z: z has s of r partnered by y and y has a booking of s of r in z.'),
    # Directory:2 and 3 with Supply and Lookup of a link that Alice supplied (the Calculus docs/marked-changes-78-2026-12-20.md, items 8 and 9, Udi 2026-12-20 17:48 UTC),
    # and the Logic pragmas of Directory and Rendezvous of the Calculus docs/digital-contracts-2026-12-20 (digital record item 34); Udi's word for GLP 17:58 UTC (Calculus record item 298)
    ('Directory', 'contract.txt', "once it has verified the email address as Alice's. Delist me:", "once it has verified the email address as Alice's. Supply: Alice, listed with Dora, may give Dora invitation links of hers registered with a rendezvous server (Rendezvous:2). Delist me:"),
    ('Directory', 'contract.txt', "Dora then gives Bob an invitation link of Alice's.", 'Dora then gives Bob an invitation link that Alice supplied, which Dora then no longer holds.'),
    # each link to one directory, once, and an unexpired link (Udi, 2026-12-31 07:24 UTC, "yes"; digital paper c8431502, record item 82)
    ('Directory', 'contract.txt', 'registered with a rendezvous server (Rendezvous:2). Delist me:', 'registered with a rendezvous server (Rendezvous:2), each link to one directory, once. Delist me:'),
    ('Directory', 'contract.txt', 'Dora then gives Bob an invitation link that Alice supplied,', 'Dora then gives Bob an unexpired invitation link that Alice supplied,'),
    ('Directory', 'logic-pragmas.txt', "Directory\nDirectory extends Rendezvous.\nA *directory* is a service with a page every person can read.\nAlice, Bob and Carol are persons, Dora a service, Mail an email address, Name a name.\n1. ■ Open directory: Carol may make Dora a directory, provided Carol is a guardian of Dora.\n2. ■ Listing. List me: Alice may list with Dora by Mail under Name on its page, provided Dora is a directory, Alice knows Dora, Dora is not retired, Dora is allowed the act ListMe and Dora judges by ListMe to list Alice by Mail under Name. List me unshown: Alice may list with Dora by Mail under Name off its page, provided Dora is a directory, Alice knows Dora, Dora is not retired, Dora is allowed the act ListMe and Dora judges by ListMe to list Alice by Mail under Name. Dora judges so once it has verified Mail as an email address of Alice. Alice lists with a name if she chooses, shown on Dora's page or not. Delist me: Alice may delist from Dora by Mail under Name on its page, provided Alice knows Dora. Delist me unshown: Alice may delist from Dora by Mail under Name off its page, provided Alice knows Dora.\n3. ■ Lookup: Bob may look Alice up on Dora's page by Mail under Name, provided Bob knows Dora and Dora lists Alice by Mail under Name on its page. Lookup by address: Bob may look Alice up with Dora by Mail under Name by address, provided Bob knows Dora and Dora lists Alice by Mail under Name off its page. Bob looks Alice up on Dora's page if she is shown there, and by her email address and name if not.\nLogic pragmas.\nVocabulary: d is a directory = directory(d); d lists x by e under m on its page = lists_shown(d,x,e,m); d lists x by e under m off its page = lists_unshown(d,x,e,m); y holds an invitation link of x from d by e under m = holds_link(y,x,d,e,m); d judges by k to list x by e under m = judges_list(d,k,x,e,m).\nComputable: d judges by k to list x by e under m.\nAfter x makes d a directory, which requires d is not a directory: d is a directory.\nAfter x lists with d by e under m on its page, which requires d does not list x by e under m on its page: d lists x by e under m on its page.\nAfter x lists with d by e under m off its page, which requires d does not list x by e under m off its page: d lists x by e under m off its page.\nAfter x delists from d by e under m on its page, which requires d lists x by e under m on its page: no longer d lists x by e under m on its page.\nAfter x delists from d by e under m off its page, which requires d lists x by e under m off its page: no longer d lists x by e under m off its page.\nAfter y looks x up on d's page by e under m: y holds an invitation link of x from d by e under m.\nAfter y looks x up with d by e under m by address: y holds an invitation link of x from d by e under m.",
     "Directory\nDirectory extends Rendezvous.\nA *directory* is a service with a page every person can read.\nAlice, Bob and Carol are persons, Dora and Dave services, Mail an email address, Name a name, Link an invitation link.\n1. ■ Open directory: Carol may make Dora a directory, provided Carol is a guardian of Dora.\n2. ■ Listing. List me: Alice may list with Dora by Mail under Name on its page, provided Dora is a directory, Alice knows Dora, Dora is not retired, Dora is allowed the act ListMe and Dora judges by ListMe to list Alice by Mail under Name. List me unshown: Alice may list with Dora by Mail under Name off its page, provided Dora is a directory, Alice knows Dora, Dora is not retired, Dora is allowed the act ListMe and Dora judges by ListMe to list Alice by Mail under Name. Dora judges so once it has verified Mail as an email address of Alice. Alice lists with a name if she chooses, shown on Dora's page or not. Supply: Alice may supply Dora with Link, provided Alice knows Dora, Dora lists Alice by Mail under Name on its page and Dave has Link registered for Alice. Supply unshown: Alice may supply Dora with Link, provided Alice knows Dora, Dora lists Alice by Mail under Name off its page and Dave has Link registered for Alice. Delist me: Alice may delist from Dora by Mail under Name on its page, provided Alice knows Dora. Delist me unshown: Alice may delist from Dora by Mail under Name off its page, provided Alice knows Dora.\n3. ■ Lookup: Bob may look Alice up on Dora's page by Mail under Name for Link, provided Bob knows Dora and Dora lists Alice by Mail under Name on its page. Lookup by address: Bob may look Alice up with Dora by Mail under Name by address for Link, provided Bob knows Dora and Dora lists Alice by Mail under Name off its page. Bob looks Alice up on Dora's page if she is shown there, and by her email address and name if not.\nLogic pragmas.\nVocabulary: d is a directory = directory(d); d lists x by e under m on its page = lists_shown(d,x,e,m); d lists x by e under m off its page = lists_unshown(d,x,e,m); d holds n of x = supplied(d,n,x); y holds the invitation link n of x from d by e under m = holds_link(y,n,x,d,e,m); d judges by k to list x by e under m = judges_list(d,k,x,e,m).\nComputable: d judges by k to list x by e under m.\nAfter x makes d a directory, which requires d is not a directory: d is a directory.\nAfter x lists with d by e under m on its page, which requires d does not list x by e under m on its page: d lists x by e under m on its page.\nAfter x lists with d by e under m off its page, which requires d does not list x by e under m off its page: d lists x by e under m off its page.\nAfter x delists from d by e under m on its page, which requires d lists x by e under m on its page: no longer d lists x by e under m on its page.\nAfter x delists from d by e under m off its page, which requires d lists x by e under m off its page: no longer d lists x by e under m off its page.\nAfter x supplies d with n, which requires d does not hold n of x: d holds n of x.\nAfter y looks x up on d's page by e under m for n, which requires d holds n of x: no longer d holds n of x and y holds the invitation link n of x from d by e under m.\nAfter y looks x up with d by e under m by address for n, which requires d holds n of x: no longer d holds n of x and y holds the invitation link n of x from d by e under m."),
    ('Rendezvous', 'logic-pragmas.txt', 'd does not hold the permission n withdrawn: d holds the permission n withdrawn.', 'd does not hold the permission n withdrawn: d holds the permission n withdrawn.\nComputable: d holds n expired.'),     # GSA T13, 301, item 1
    # Udi's yes, 2026-12-20 17:58 UTC (Calculus record item 298): AI Agents' definitions as the digital paper at 23ead1e has them, and no line of renaming or of roles in AI Agents and Services (digital record item 34)
    ('AI Agents', '*', 'The *developer* of an AI agent is the signer of its code. The judgement of an AI agent is by its code.', 'An *AI agent* is a ward whose judgement is by its code. Its *developer* is the signer of its code, and its *principal* is its creator.'),
    ('AI Agents', 'logic-pragmas.txt', 'AI Agents renames Warded Signing, and extends and augments it.', 'AI Agents extends Warded Signing, and augments it.'),
    ('AI Agents', 'logic-pragmas.txt', '\nRenaming of Warded Signing: an AI agent for a ward, a principal for a creator and the guardians of z for those who decide for z.', ''),
    ('AI Agents', 'logic-pragmas.txt', "\nRoles: the guardians of z = guardians(z), listed by z has y as a guardian, y is a guardian of z and y holds a record of z's attestation Proof.", ''),
    ('Services', 'logic-pragmas.txt', '\nLogic pragmas.\nRoles: the guardians of z = guardians(z), listed by z has y as a guardian and y is a guardian of z.',
     # `her service Dave' is a condition of Open server, Open directory, Open store and Open mirror, which any ward met (ChatGPT's review of 2026-12-30, 80(e); Maths #54, 16:59 UTC)
     '\nLogic pragmas.\nVocabulary: x is a service = service(x).\nComputable: x is a service.'),
    ('Public Websites', 'logic-pragmas.txt', 'provided Carol is a person and Carol is a guardian of Mira.', 'provided Carol is a person, Carol is a guardian of Mira and Mira is a service.'),
    # Directory: "d holds n of x" is the phrase of Programs' "x holds p of y", and App, which unites Directory and AppStore, reads Publish as of both (Calculus T30, 2026-12-20)
    ('Directory', 'logic-pragmas.txt', 'd holds n of x = supplied(d,n,x)', 'd holds n supplied by x by e under m = supplied(d,n,x,e,m)'),
    ('Directory', 'logic-pragmas.txt', 'which requires d does not hold n of x: d holds n of x', 'which requires d does not hold n supplied by x by e under m: d holds n supplied by x by e under m'),
    ('Directory', 'logic-pragmas.txt', 'which requires d holds n of x: no longer d holds n of x and', 'which requires d holds n supplied by x by e under m: no longer d holds n supplied by x by e under m and'),
    # Provenance Groups: with no Renaming in AI Agents, "Alf is an AI agent" is no state; an AI agent is a ward (AI Agents, its definition)
    ('Provenance Groups', 'logic-pragmas.txt', 'Agent message: Alf sends Text to Bob by judgement, provided Alf is an AI agent, Alf is not retired,', 'Agent message: Alf sends Text to Bob by judgement, provided Alf is a ward, Alf is not retired,'),
    # and it is an AI agent, by the clause: the developer gives it, as `x is a service' of Services (Calculus T33, 2026-12-30; Lean Paper T3's proposal, 17:07 UTC)
    ('Provenance Groups', 'logic-pragmas.txt', 'provided Alf is a ward, Alf is not retired,', 'provided Alf is a ward, Alf is an AI agent, Alf is not retired,'),
    ('Provenance Groups', 'logic-pragmas.txt', 'Vocabulary: z judges to send t to y = judges_message(z,t,y);', 'Vocabulary: x is an AI agent = ai_agent(x); z judges to send t to y = judges_message(z,t,y);'),
    ('Provenance Groups', 'logic-pragmas.txt', 'Computable: z judges to send t to y.', 'Computable: x is an AI agent; z judges to send t to y.'),
    # Directory: Supply's W7 (GSA T13, 18:46 UTC, /mnt/project-files/gsa/t13-2026-12-17/recheck-301-2026-12-20/supply-w7.txt): Alice's own fact gives her Dave, and Mail and Name are in the head
    ('Directory', 'logic-pragmas.txt', 'After x supplies d with n, which requires', 'After x supplies d with n by e under m, which requires'),
    ('Directory', 'logic-pragmas.txt', 'Supply: Alice may supply Dora with Link, provided Alice knows Dora, Dora lists Alice by Mail under Name on its page and Dave has Link registered for Alice.', 'Supply: Alice may supply Dora with Link by Mail under Name, provided Alice knows Dora, Alice has signed Link as an invitation link that names Dave and Dora lists Alice by Mail under Name on its page.'),
    ('Directory', 'logic-pragmas.txt', 'Supply unshown: Alice may supply Dora with Link, provided Alice knows Dora, Dora lists Alice by Mail under Name off its page and Dave has Link registered for Alice.', 'Supply unshown: Alice may supply Dora with Link by Mail under Name, provided Alice knows Dora, Alice has signed Link as an invitation link that names Dave and Dora lists Alice by Mail under Name off its page.'),
    # AI Agents (GAI T18, 18:55 UTC, /mnt/project-files/spheres/review-2026-12-20/GAI/wards-1deb1d38c/): with no renaming the inherited acts name the ward Wendy, so the Logic pragmas name Wendy; Bob, a guard of Make guardian, is given Proof (W7)
    ('AI Agents', 'logic-pragmas.txt', 'Alf', 'Wendy'),
    ('AI Agents', 'logic-pragmas.txt', 'Make guardian: Guardians:2 Make guardian, only if Wendy holds the attestation Proof.', "Make guardian: Guardians:2 Make guardian, only if Wendy holds the attestation Proof and Bob holds a record of Wendy's attestation Proof."),
    # GSA T13, 19:05 UTC (/mnt/project-files/gsa/t13-2026-12-17/audit-325-328/answer.txt), Grassroots-Audit 325: Supply has Dave's registration too; 328: each exchange of addresses has its own identifier, the link at Use link and the time at Reach
    ('Directory', 'logic-pragmas.txt', 'Alice has signed Link as an invitation link that names Dave and Dora lists Alice by Mail under Name on its page.', 'Alice has signed Link as an invitation link that names Dave, Dave has Link registered for Alice and Dora lists Alice by Mail under Name on its page.'),
    ('Directory', 'logic-pragmas.txt', 'Alice has signed Link as an invitation link that names Dave and Dora lists Alice by Mail under Name off its page.', 'Alice has signed Link as an invitation link that names Dave, Dave has Link registered for Alice and Dora lists Alice by Mail under Name off its page.'),
    ('Rendezvous', 'logic-pragmas.txt', 'Reach: Alice may present Perm of Bob to Dave as a permission, provided Alice knows Dave, Dave is a rendezvous server', 'Reach: Alice may present Perm of Bob to Dave as a permission in Req, provided Alice knows Dave, Dave is a rendezvous server'),     # GSA T13, audit 328 (2026-12-21, gsa/t13-2026-12-17/audit-325-328/answer-328-2.txt): a new request in place of the time
    ('Rendezvous', 'logic-pragmas.txt', 'x has the address of y = address(x,y);', 'x has the address of y by n = address(x,y,n);'),
    ('Rendezvous', 'logic-pragmas.txt', 'd has received the permission n from x = permission_received(d,n,x)', 'd has received the permission n from x in r = permission_received(d,n,x,r)'),
    ('Rendezvous', 'logic-pragmas.txt', 'd holds n spent for x, x has the address of y and y has the address of x.', 'd holds n spent for x, x has the address of y by n and y has the address of x by n.'),
    ('Rendezvous', 'logic-pragmas.txt', 'After x presents n of y to d as a permission, which requires x holds n of y that names d: d has received the permission n from x, x has the address of y and y has the address of x.', 'After x presents n of y to d as a permission in r, which requires x holds n of y that names d and d has not received the permission n from x in r: d has received the permission n from x in r, x has the address of y by r and y has the address of x by r.'),
    ('Rendezvous', 'logic-pragmas.txt', 'Dave does not hold the permission Perm withdrawn. Withdraw:', 'Dave does not hold the permission Perm withdrawn. Req is a new request. Withdraw:'),     # GSA T13, audit 328
    ('*', '*', 'Identity', 'Acquaintance'),     # Maths #42's mail 20:23 UTC, item 3: Acquaintance in place of Identity in each first line (Udi 20:19-20:22 UTC; the Calculus 7c332c5, Section 2.2), Digital Acquaintance once renamed (item 4)
    # Provenance Groups: Agent message without the attestation, AI agents being as any digital agent (Udi 2026-12-21 15:18 UTC; GAI T18, GLP f9a975a, docs/gai-ai-agents-2026-12-21/)
    ('Provenance Groups', 'logic-pragmas.txt', 'Text a message, Item an item, Proof an attestation.', 'Text a message, Item an item.'),
    ('Provenance Groups', 'logic-pragmas.txt', 'Alf is allowed the act AgentMessage, Alf holds the attestation Proof, Alf has Alice as a guardian,', 'Alf is allowed the act AgentMessage, Alf has Alice as a guardian,'),
    # W7 of the Calculus, record item 331 (Udi, 2026-12-28 18:24 UTC): a guard that is an initiator has each other agent that
    # the implication names in a primitive atom of its body; the condition of each act that had none (Calculus T32)
    ('Tennis Courts', 'logic-pragmas.txt', 'only if Carol is a participant of Club,',
     'only if Alice knows Carol, Carol is a participant of Club,'),
    ('Tennis Courts', 'logic-pragmas.txt', 'Club has Slot of Court partnered by no one, Carol is a participant of Club,',
     'Club has Slot of Court partnered by no one, Alice knows Carol, Carol is a participant of Club,'),
    ('AppStore', 'logic-pragmas.txt', 'Delist: Carol may delist from Dave Prog of Bob, provided Carol is a guardian of Dave.',
     'Delist: Carol may delist from Dave Prog of Bob, provided Carol is a guardian of Dave and Carol knows Bob.'),
    # The Calculus, Section 2.1: a condition that no name is in a place is written `not ... any' (Calculus T32, 2026-12-29)
    ('Public Websites', 'logic-pragmas.txt', 'w is free with d: d holds w for no one.', 'w is free with d: d does not hold w for any.'),
    ('Public Websites', 'logic-pragmas.txt', 'x has not adopted d: x has adopted d under no one.', 'x has not adopted d: x has not adopted d under any.'),
    ('Public Websites', 'logic-pragmas.txt', 'After x sends d s in place of r:', 'After x sends d s in place of r, which requires that x has not sent the copy s to d:'),     # clause 2, 'after she changed them' (GW T8, 89aa8e5cc)
    ('Tennis Courts', 'logic-pragmas.txt', 'Club has Slot of Court partnered by no one', 'Club does not have Slot of Court partnered by any'),
    ('Tennis Courts', 'logic-pragmas.txt', 'provided Club has Slot of Court booked by no one', 'provided Club does not have Slot of Court booked by any'),
    ('Tennis Courts', 'logic-pragmas.txt', 'Carol has fewer outstanding bookings in Club than the bound', 'Club sees that Carol has fewer outstanding bookings than the bound'),     # as Booking (GO T20, 2026-12-29 21:24 UTC)
    # the additions of a citation are in the names of the act cited (the Calculus, Definition Full text, item 3): the club is Orga and the court is Res, as in Digital Booking:1 (Lean Paper T2, 2026-12-30 02:17 UTC)
    ('Tennis Courts', 'logic-pragmas.txt', 'Club an organisation, Court a resource, Slot a slot.', 'Orga an organisation, Res a resource, Slot a slot.'),
    ('Tennis Courts', 'logic-pragmas.txt', 'Slot of Court', 'Slot of Res'),
    ('Tennis Courts', 'logic-pragmas.txt', 'Club', 'Orga'),
    ('Tennis Courts', 'logic-pragmas.txt', '1. ■ Book: Booking:1, only if', '1. ■ Book: Booking:1 Book, only if'),     # Booking:1 has Slot passed too (Calculus T33, 2026-12-31)
    # file 122 of the Calculus, for Udi's yes
    ('Anonymous Matching', 'contract.txt', 'Each post carries the public key of a meeting key of its maker, and names a rendezvous server.', 'Each post carries the public key of a new meeting key of its maker, and names a rendezvous server that its maker knows.'),
    ('Anonymous Matching', 'logic-pragmas.txt', 'Each post carries the public key of a meeting key of its maker, and names a rendezvous server.', 'Each post carries the public key of a new meeting key of its maker, and names a rendezvous server that its maker knows.'),
    # Udi, 2026-12-31 14:36 UTC, "4. ok", in Papers Grassroots, to the two clauses of Maths #54 (its mails of 12:43 and 12:44 UTC, inbox Calculus)
    ('Rendezvous', 'contract.txt', 'may withdraw the permission with Dave.', 'may withdraw the permission with Dave. Retired withdraw: When Bob is retired, each permission of his is withdrawn with Dave.'),
    ('Directory', 'contract.txt', 'and by her email address and name if not; Dora then gives Bob an unexpired invitation link that Alice supplied, which Dora then no longer holds.', 'and by her email address and name if not. If Alice is still listed and Dora holds an unexpired invitation link that Alice supplied, Dora then gives Bob the link, and no longer holds it.'),
]
# The changes of Digital X printed from X: (X, file or '*', the text of X, the text of Digital X).  Each must apply.
DIG_OF = [
    ('Gossip', '*', 'Gossip has a *gossip protocol*', 'Digital Gossip has a *gossip protocol*'),     # Maths #37's file 68, item 12
]


# An owner's whole file for a contract of the digital sphere: (name, file) -> (its base, as printed, and the owner's file), in calculus/tools/sent/
SENT = os.path.join(os.path.dirname(os.path.abspath(__file__)), 'sent')
SENT_DIG = {('AI Agents', 'logic-pragmas.txt'): ('AI-Agents-logic-pragmas.base.txt', 'AI-Agents-logic-pragmas.txt'),
            ('AI Agents', 'contract.txt'): ('AI-Agents-contract.base.txt', 'AI-Agents-contract.txt'),     # AI agents as any digital agent (Udi 2026-12-21 15:18 UTC, GAI T18 f9a975a)
            ('Rendezvous', 'logic-pragmas.txt'): ('Rendezvous-logic-pragmas.base.txt', 'Rendezvous-logic-pragmas.txt'),     # GSA T13, audit 301, GLP ab55d03bc: the serial reserved per issuer
            # the person asks and the service gives, by the new W7 (GSA T15, 2026-12-28 19:12 UTC, docs/pending-2026-12-28/w7/ of GSG-Grassroots-Social-Graph at 468d9ef)
            ('AppStore', 'logic-pragmas.txt'): ('AppStore-logic-pragmas.base.txt', 'AppStore-logic-pragmas.txt'),
            ('Directory', 'logic-pragmas.txt'): ('Directory-logic-pragmas.base.txt', 'Directory-logic-pragmas.txt')}
# AI Agents: GAI T18, 2026-12-21 08:44 UTC (spheres/review-2026-12-21/GAI/evidence/): each act with Wendy requires her attestation (audit 301, 326)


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
            if new and old not in text and new in text:      # the owner's text on main has it already
                continue
            if not new and old not in text:      # the rule deletes a text that the owner's file no longer has
                continue
            if old not in text:
                raise SystemExit("spheres.py: the rule of %s, %s, does not apply: %r" % (n, f, old[:60]))
            text = text.replace(old, new)
    if f == 'logic-pragmas.txt':        # the Calculus at 218883b: 'Computable: phrase, ...' declares a computable phrase (Maths #37, Udi 2026-12-19 07:51 UTC)
        text = re.sub(r'(?m)^Environment: ', 'Computable: ', text)
    return text


def identity_text(di, it):
    """The contract of Digital Identity in full, from its text in the sphere, DI, and the contract of Identity, IT."""
    di, it = di.split('\n'), it.rstrip('\n').split('\n')
    if di[1] != 'Digital Identity inherits Identity.':
        raise SystemExit("spheres.py: Digital Identity's first line is not 'Digital Identity inherits Identity.'")
    # Identity's definitions, then the digital identity and Adopt of Digital Identity (Digital Grassroots Contracts ea4cd5d, Section 2; Udi 2026-12-20 20:20 UTC)
    return '\n'.join(di[:2] + it[1:3] + di[2:4] + it[4:] + di[4:])


def digital_text(n, f, t, par, dname):
    """The file F of Digital N, in full, from T, that of N in the abstract sphere; PAR the contracts N inherits from,
    DNAME the name in the digital sphere of each contract of the abstract one."""
    ls = rename(t, dname).split('\n')       # in the Logic pragmas the first line keeps its relations, of the Digital contracts
    ls[0] = d = dname[n]
    if f == 'logic-pragmas.txt' and len(ls) > 1:      # and no paper of the abstract contract (GO T18 items 2 to 5, GSA T13, 2026-12-19)
        ls[1] = re.sub(r' \([^()]*\)\.$', '.', ls[1])
    ps = [dname[p] for p in par]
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
    return t


def digital_contract(n):
    """The contract of the digital sphere named N, in full, from the files of the two spheres as they are written: that
    of Digital X is there its first line only.  None where the sphere has no N (adopt.py)."""
    t = read(DIG, n, 'contract.txt')
    x = n[len('Digital '):] if n.startswith('Digital ') else None
    a = read(ABS, x, 'contract.txt') if x else None
    if t is None or a is None:
        return t
    if n in HELD_DIG:
        return identity_text(t, a)
    return digital_text(x, 'contract.txt', a, parents(a), {m: 'Digital ' + m for m in (NM.name_of(d) for d in os.listdir(ABS))})


def plan():
    """(abstract, digital, how): the files of each sphere, name -> {file: text}, and a line a contract."""
    main = {r[1] for r in NM.TABLE if read(SRC, r[1], 'contract.txt') is not None}
    par = {n: parents(read(SRC, n, 'contract.txt')) for n in main}
    only = set(SEEDS)
    while True:
        more = {n for n in main if n not in only and n not in GONE and any(p in only or p == 'Secure Friendship' for p in par[n])}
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
    di = digital['Digital Identity']['contract.txt']
    digital['Digital Identity'] = dict(digital['Digital Identity'], **{SHORT: di, 'contract.txt': identity_text(di, abstract['Identity']['contract.txt'])})
    for n in sorted(need):
        d = dname[n]
        if d in HELD_DIG:
            continue
        fs = {}
        for f in FILES:
            t = abstract[n].get(f)
            if t is None:
                continue
            t = digital_text(n, f, t, apar[n], dname)
            fs[f] = t      # Digital Notes has the definition of Notes (Maths #38, 2026-12-19 18:24 UTC, item 2 (d))
            if f == 'contract.txt':
                fs[SHORT] = '\n'.join(t.split('\n')[:2]) + '\n'      # the first line only, written in the sphere; the tree has the text
        digital[d] = fs
        how.append((d, 'digital', 'digital of ' + n))
    for n in sorted(only):
        fs = {}
        for f in FILES:
            t = read(SRC, n, f)
            if t is not None:
                fs[f] = rename(apply(n, f, t, RULES_DIG), dname)
                if (n, f) in SENT_DIG:      # an owner's whole file, written against the file as printed (its base)
                    base, new = (open(os.path.join(SENT, x), encoding='utf-8').read() for x in SENT_DIG[(n, f)])
                    if fs[f] != base:
                        raise SystemExit("spheres.py: %s, %s, differs from the base of its owner's file %s" % (n, f, SENT_DIG[(n, f)][1]))
                    fs[f] = new
        digital[n] = fs
        how.append((n, 'digital', 'main'))
    for n in digital:
        for p in parents(digital[n]['contract.txt'] or ''):
            if p not in digital:
                raise SystemExit("spheres.py: %s of the digital sphere inherits from %s, which is not of it" % (n, p))
    for sph in (abstract, digital):      # a type has no parameter (Definition Predicates and types, "answer type"): 'an act', 'a condition' (IVMAT T3, 2026-12-29 14:47 UTC, item 3)
        for fs in sph.values():
            t = fs.get('logic-pragmas.txt')
            if t:
                fs['logic-pragmas.txt'] = '\n'.join(re.sub(r'\b(an act|a motion) of [A-Z]\w*', r'\1', re.sub(r'\ba condition (?:[A-Z]\w*, )*[A-Z]\w* and [A-Z]\w* agree\b', 'a condition', l))
                                                    if i < 5 and re.match(r'[A-Z]\w*(?:,| and | is | are )', l) and not re.match(r'An? ', l) else l
                                                    for i, l in enumerate(t.split('\n')))
    # The first line of a contract says `inherits from' or `is a subcontract of', in its Logic pragmas too (the Calculus, Section 2.2; Calculus T32, 2026-12-29)
    for sph in (abstract, digital):
        for n, fs in sph.items():
            t, c = fs.get('logic-pragmas.txt'), fs['contract.txt'].split('\n')[1]
            ls = (t or '').split('\n')
            if len(ls) > 1 and ls[1].startswith(n + ' '):
                m = re.match(r'(.*?)(?: inherits (?!from ).*?)?,? ?(?:and )?(inherits from|is a subcontract of) (.*)$', c[len(n):])
                ls[1] = '%s %s %s' % (n, m.group(2), m.group(3))
                fs['logic-pragmas.txt'] = '\n'.join(ls)
    for sph in (abstract, digital):      # each fact begins with its agent (the Calculus, Section 2; Calculus T32, 2026-12-29)
        for n, t in agentfirst.sphere({n: fs['logic-pragmas.txt'] for n, fs in sph.items() if fs.get('logic-pragmas.txt')},
                                      {n: parents(fs['contract.txt'] or '') for n, fs in sph.items()}).items():
            sph[n]['logic-pragmas.txt'] = counted.text(anyeffect.text(onesum.text(t)))      # one effect for the coins of one agent (file 106 of Maths #51), and counted phrases (file 107)
    return abstract, digital, how


IFP = 'interface-pragmas.txt'
SHORT = 'first-line'     # the contract.txt of Digital X as the sphere writes it: its title and its first line
# Interface pragmas an owner sent for a contract whose text on main has none: name -> lines
IFP_SENT = {
    # GSA T13, 2026-12-19 10:39 UTC (/mnt/project-files/gsa/t13-2026-12-17/maths37/anonymous-rendezvous-interface-pragmas.txt); Match, Dave's, has no line
    # GFF T8, 2026-12-19 10:40 UTC (spheres/review-2026-12-19/GFF/interface-pragmas.md): no person wills Shorten, Redundant point or Back forward; the heading alone
    'Backed Community Bank': ['Look: \U0001fa99, money', 'Record: Alice [Record] <act> <amount>', '  Alice [Record payment] <act> <amount>', 'Insolvency: Alice [Insolvency] <act>'],     # each by a motion, 2026-12-29 (GO T20, IVMAT T3)
    'Short Feeds': [], 'Resilient Feeds': [], 'Backchannel Feeds': [],
    'Separating Distrust': ['Look: \U0001f6ab, social'],     # GGGA T6, 2026-12-29 18:43 UTC: GLP branch claude/ggga-t6-distrust at 02aea3da4
    # GSA T15, 2026-12-29, from IVMAT T3's mail of 18:39 UTC: a field is for a variable that the person's facts do not give, a question is put to a guard, and a line begins with the title of its clause (vGLP, Section 5.4, "The contract's words")
    'Anonymous Rendezvous': ['Look: \U0001f6f0\ufe0f, network', 'Meet: Alice [Make key]', '  Alice [Learn key] <pair>', '  Alice [Present]'],
    'Services': ['Look: \U0001f5a5\ufe0f, network'],     # the acts of a service are those of Digital Guardians, with its lines
    'Rendezvous': ['Look: \U0001f6f0\ufe0f, network', 'Open server: Carol [Open server]', 'Invite by link: Alice [Sign link] [Invite by link]', 'Use link: Bob [Use link] <link>', 'Reconnection: Carol [Tell of server]', '  Bob: Carol tells you of the server Dave.', '  Bob [Permit]', '  Alice [Reach]', '  Bob [Withdraw] <perm>', '  Carol [Guardian withdraw]'],
    'Directory': ['Look: \U0001f4c7, network', 'Open directory: Carol [Open directory]', 'Listing: Alice [Ask to verify] <mail>', '  Alice [List me] <mail> <name> [List me unshown] <mail> <name>', '  Alice [Supply] <mail> <name> [Supply unshown] <mail> <name>', '  Alice [Delist me] <mail> <name> [Delist me unshown] <mail> <name>', 'Lookup: Bob [Lookup] <mail> <name> [Lookup by address] <mail> <name>'],
    # GAI T18, 18:55 UTC (/mnt/project-files/spheres/review-2026-12-19/GAI/confirm-4cc849173/): Create in place of Enter, no line for acts by judgement
    'Provenance Groups': ['Agent message: Alice [Message]', '  Bob [Post]', '  Alice [Post own]', 'Post forward: Bob [Post forward]'],
    # Calculus T30, 2026-12-19, for Spheres T1's request of 10:39 UTC (record of Digital Grassroots Contracts, item 26, open 21): the acts of the clauses, in the form of Guardians'; an act by judgement has no button
    'Guardians': ['Guardianships: those Alice is a guardian of.', 'Create: Alice [Create] <name>', 'Guardian decisions: Carol [Make guardian]', '  Bob: Carol asks you to be a guardian of the ward Wendy.', '  Alice [Make ward guardian]', '  Bob: Alice asks that your ward Will be a guardian of her ward Wendy.', '  Carol [End guardian]', '  Bob [Resign] [Guardian unfriend]', '  Alice [Allow] <act> [Disallow] <act>', 'Ward and person: Alice [Ward acquaint]', '  Bob: Alice wishes that you and her ward Wendy know each other.', '  Alice [Ward befriend]', '  Bob: Alice asks that you and her ward Wendy befriend.', '  Alice [Ward unfriend]', '  Bob [Unfriend]', '  Alice [Person unfriend]', 'Wards: Alice [Wards acquaint]', '  Bob: Alice wishes that her ward Wendy and your ward Will know each other.', '  Alice [Wards befriend]', '  Bob: Alice asks that Wendy and your ward Will befriend.', '  Alice [Wards of one guardian befriend]', 'Retire: Alice [Retire]'],     # GAI T18, 19:28 UTC: the same for Guardians, with Make ward guardian; Digital Guardians takes it     # the button is of a guard who is an initiator, and has no field for a value of that guard's state (vGLP T42, 2026-12-29 20:17 UTC, items 5 and 6)     # the fields of five lines: the tab shows the guardianship (IVMAT T2, 2026-12-27 06:39 UTC)
    'Ward': ['Wards: those Alice is a guardian of.', 'Create: Alice [Create] <name>', 'Retire: Alice [Retire]', 'Undertake: Alice [Undertake] <contract>'],     # the tab Wards shows the ward (IVMAT T2, 2026-12-27 02:59 UTC)
    'Warded Signing': ['Forward to a ward: Alice [Forward to a ward]'],
    'Relay': ['Look: \U0001f4e8, network', 'Relays: those Alice relays for.', 'Messages: the relayed messages Alice received.', 'Relaying: Carol [Offer] [Withdraw]', 'Relayed messages: Alice [Send] <text>'],     # GSA T15, 2026-12-29 17:07 UTC
}
for _f in ('interface-sent-gm.json', 'interface-sent-go.json', 'interface-sent-gce.json'):       # GCE T7, 2026-12-29 17:11 UTC (/mnt/project-files/gce/buttons-2026-12-29/): its 14 contracts; GM T2, 2026-12-19 10:48 UTC (spheres/review-2026-12-19/GM/interface-pragmas.md): its 20 contracts; GO T19, 2026-12-26 22:30 UTC (GO repo 9e4342d, docs/organisation-friends-2026-12-26/): Organisation
    IFP_SENT.update(json.load(open(os.path.join(os.path.dirname(os.path.abspath(__file__)), _f), encoding='utf-8')))
# The icon and the family (programs/apps/look.json) of a contract that has no file of an owner (Website T11, 2026-12-29 16:59 UTC)
LOOK = {'Time': '\U0001f570\ufe0f, identity', 'Place': '\U0001f4cd, network', 'Identity': '\U0001faaa, identity', 'Acquaintance': '\U0001f44b, social', 'Ward': '\U0001f9f8, care', 'Signing': '\u270d\ufe0f, identity',
        'Warded Signing': '\U0001f58b\ufe0f, care', 'Basic Democratic Organ': '\U0001f5f3\ufe0f, governance',
        'AI Agents': '\U0001f916, care', 'Provenance Groups': '\U0001f50f, social',     # the two contracts of GAI, which are digital (GAI T20, 2026-12-29)
        'Labelled Overlay': '\U0001f516, network', 'Feeds': '\U0001f4f0, social', 'Short Feeds': '\u2702\ufe0f, social', 'Resilient Feeds': '\U0001f6e1\ufe0f, social', 'Backchannel Feeds': '\u21a9\ufe0f, social',     # GFF T11, 2026-12-30
        'Overlay': '\U0001f449, network', 'Local Overlay': '\U0001f9ed, network', 'Auction': '\U0001f528, network', 'Second-Score Auction': '\U0001f948, network',     # GRH T5, 2026-12-30
        'Agora': '\U0001f3fa, network', 'Bonds': '\U0001f9fe, money', 'Coins': '\U0001f45b, money', 'Community Bank': '\U0001f3e7, money', 'Denominated Coins': '\U0001f4b5, money', 'Denominated Currencies': '\U0001f4b1, money',     # Currencies T29, 2026-12-30
        'Distrust': '\U0001f44e, social',     # GGGA T6, 2026-12-30
        'Friendship': '\U0001f91d, social', 'Groups': '\U0001f4ac, social', 'Guardians': '\U0001f6e1\ufe0f, care', 'Notes': '\U0001f9fe, money'}     # GSC T24, 2026-12-30
IFP_NONE = {'Time', 'Place', 'Identity', 'AI Agents'}     # AI Agents: its acts are those of Digital Guardians and Digital Warded Signing (GAI T18, Udi 2026-12-21 15:18 UTC)
#     # Identity: no act since Acquaintance has Acquaint and Introduce (Maths #42, item 3)
IFP_RULES = {
    'Local Overlay': [('Pointing: the persons Alice points to.', 'Pointing: the persons Alice points to.\nShare location: Alice [Share] [Stop sharing]')],     # clause 4 (GRH T5, 79b1f5a)
    'Auction': [('Bid: Bob [Bid]', 'Bid: Bob [Bid] <bid>')],     # no condition binds the bid (GRH T5, 2026-12-29)
        # an act renamed in a sphere (Maths #37's file 68, item 19)
    'Agora': [('  Alice [Withdraw own]', None), ('  Alice [Offer own] [Want own] <description>', None),     # Offer and Want have the keeper too (Calculus T33, 2026-12-31)
              ('Swap, Escrow: Alice [Swap item for coin] <issuer wanted> <amount wanted> [Swap item for bond] <issuer wanted> <maturity wanted> <amount wanted> [Swap items] <item wanted>',
               'Swap, Escrow: Alice [Swap item for coin] <amount wanted> [Swap item for bond] <maturity wanted> <amount wanted> [Swap items] <item wanted>')],     # the same, 20:43 UTC
    # a line begins with the title of its clause, which the sphere's contract may have anew (IVMAT T2, 2026-12-27 02:59 UTC)
    'Encounters': [('Nearby: those nearby.', 'Encountered: those encountered.')],     # Alice has no fact of who is nearby (GSA T15, 2026-12-29 20:52 UTC)
    'Warded Groups': [('  Wendy [Wards join] <guardian>', '  Alice [Wards join] <group>'), ('  Will: Wendy asks you to join the group.', "  Wendy: Alice asks that Will join your group.\n  Will: Alice asks you to join Wendy's group."),
                      ('  Alice: Wendy asks that Will join the group.', None), ('  Bob: Wendy asks that your ward Will join the group.', "  Bob: Alice asks that your ward Will join Wendy's group."),     # the button is of an initiator (CSSN T24, 2026-12-29 20:53 UTC)
                      ('  Alice [Ward withdraw] <leader> <group>', '  Alice [Ward withdraw] <group>'),     # CSSN T24, 2026-12-28 19:35 UTC
                      ('Ward join: Bob [Ward join]', "A ward's memberships: Bob [Ward join]"), ('  Wendy: Bob asks you to join the group.', None),
                      ('  Alice: Bob asks that your ward Wendy join the group.', '  Alice: Bob asks that your ward Wendy join the group.\n  Alice [Guardian join]')],     # CSSN T24, 2026-12-29 14:31 UTC; a ward does not guard Ward join (IVMAT T2, 06:39 UTC)
    # its four acts; the count of none is over every denomination, so no field (GO T19, 2026-12-27 10:34 UTC)
    'Mutual Credit': [('Leave: Bob [Leave owed nothing] <denomination> [Officer leave owed nothing] <denomination>', 'Leave: Bob [Leave] [Leave owed nothing] [Officer leave] [Officer leave owed nothing]')],
    'Shareholding Corporation': [('Officers: Decider [Appoint] <person> <role>', 'Officers and organs: Decider [Appoint] <person> <role>')],
    'Distrust': [('Propagate: Alice [Propagate] <person>', None)],     # record item 334
    'Guardians': [('  Wendy [Ward end]', None), ('Enter: Alice [Enter] <name>', 'Create: Alice [Create] <name>'),     # Ward end is by judgement, with no button (GAI T18, 19:14 UTC)
                  ('  Wendy: Alice asks to be your guardian.', None),
                  ('  Bob [Resign] [Guardian unfriend]', '  Bob [Resign] [Guardian unfriend]\n  Decider [Allow] <act> [Disallow] <act>')],     # Allow and Disallow of Guardians:2 (GAI T18, 18:55 UTC)     # Guardians:1 is Create, which asks no one (GW T4 through Spheres T1, 18:49 UTC)
    'Public Websites': [('  Mira: Alice asks you to hold a copy of her public pages.', None), ('  Mira [Drop]', None)],     # GW T4, 18:49 UTC: Mira consents and drops by its judgement (file 68, item 16)
    'Constitution': [('Join: Bob [Join] <organisation> <officer> <votes>', 'Join: Bob [Join] <votes>'), ('  Proposer [Proposal of Orga for Join] <person>', '  Proposer [Proposal of Orga for Join]'), ('Leave, Expel: Decider [Expel] <person> <votes>', 'Leave, Expel: Decider [Expel] <votes>'), ('  Proposer [Proposal of Orga for Expel] <person>', '  Proposer [Proposal of Orga for Expel]'), ('  Decider [Officer expel] <person> <votes>', '  Decider [Officer expel] <votes>'), ('  Proposer [Proposal of Orga for Officer expel] <person>', '  Proposer [Proposal of Orga for Officer expel]'), ('  Proposer [Proposal of Orga for Amend] <amender> <amendment>', '  Proposer [Proposal of Orga for Amend] <amendment>')],
    # a name that a condition binds has no field (GO T20's branch at de967a3e5, 2026-12-28 19:45 UTC; IVMAT T3, 19:48 UTC)
    'Trading Company': [('Buy: Alice [Buy] <issuer> <denomination> <amount> <good>', 'Buy: Alice [Buy] <denomination> <amount> <good>'), ('Sell: Carol [Sell] <issuer> <denomination> <amount> <good>', 'Sell: Carol [Sell] <denomination> <amount> <good>')],
    "Workers' Cooperative": [('Pay for work: Alice [Pay for work] <member> <issuer> <denomination> <amount> <votes>', 'Pay for work: Alice [Pay for work] <denomination> <amount> <votes>'), ('  Carol [Vote to pay] <member> <issuer> <amount>', '  Carol [Vote to pay] <amount>'),
                             ('Distribute: Alice [Distribute] <member> <issuer> <denomination> <votes>', 'Distribute: Alice [Distribute] <denomination> <votes>'), ('  Carol [Vote to distribute] <member> <issuer>', '  Carol [Vote to distribute]')],
    'Labelled Overlay': [('Labeled point friend: Alice [Labeled point] <label>', 'Labeled point friend: Alice [Labeled point]')],
    'Coins': [('Swap: Alice [Swap] <amount given> <issuer wanted> <type wanted> <amount wanted>', 'Swap: Alice [Swap] <amount given> <type wanted> <amount wanted>'), ('Redeem: Alice [Redeem] <issuer wanted>', 'Redeem: Alice [Redeem]\nAsk: Alice [Ask]')],     # Alice knows the issuer wanted in each swap and redeeming (Currencies T29, 2026-12-28)
    'Bonds': [('Swap: Alice [Swap] <amount given> <issuer wanted> <type wanted> <amount wanted>', 'Swap: Alice [Swap] <amount given> <type wanted> <amount wanted>'), ('Redeem: Alice [Redeem coin against bond] <issuer wanted> <maturity wanted> [Redeem bond] <issuer wanted> [Redeem bond against bond] <issuer wanted> <maturity wanted>', 'Redeem: Alice [Redeem coin against bond] <maturity wanted> [Redeem bond] [Redeem bond against bond] <maturity wanted>')],     # Alice knows the issuer wanted in each swap and redeeming (Currencies T29, 2026-12-28)
    'Denominated Currencies': [('Swap, Redeem, Escrow: Alice [Swap] <issuer wanted> <amount given> <type wanted> <amount wanted>', 'Swap, Redeem, Escrow: Alice [Swap] <amount given> <type wanted> <amount wanted>'), ('  Alice [Redeem] <issuer wanted>', '  Alice [Redeem]'), ('  Alice [Redeem coin against bond] <issuer wanted> <maturity wanted> [Redeem bond] <issuer wanted> [Redeem bond against bond] <issuer wanted> <maturity wanted>', '  Alice [Redeem coin against bond] <maturity wanted> [Redeem bond] [Redeem bond against bond] <maturity wanted>')],     # Alice knows the issuer wanted in each swap and redeeming (Currencies T29, 2026-12-28)
    'Notes': [('Swap: Alice [Swap] <amount given> <issuer wanted> <type wanted> <amount wanted>', 'Swap: Alice [Swap] <amount given> <type wanted> <amount wanted>')],
    'AppStore': [('Listing: Carol [List] [Delist] <prog> <bob>', 'Listing: Carol [List] [Delist] <prog>'), ('Install from store: Alice [Install from store] <prog> <bob>', 'Install from store: Alice [Install from store] <prog>')],     # GSA T14, the same; GSA T15, 2026-12-28 19:12 UTC
    'Community Market': [('Listing: Bob [Post] <listing>', 'Listing: Bob [Post listing] <listing>\n  Bob [Send listing]')],     # Send listing, the sender's act (GO T18, 16:11 UTC)
    'Lodging': [('Listing: Bob [Post] <listing>', 'Listing: Bob [Post listing] <listing>\n  Bob [Send listing]')],
    'Gigs': [('Job: Alice [Post] <job>', 'Job: Alice [Post job] <job>\n  Alice [Send job]')],
}
for _n, _rs in json.load(open(os.path.join(os.path.dirname(os.path.abspath(__file__)), 'interface-rules-go.json'), encoding='utf-8')).items():     # the buttons of GO's contracts without a field for a name that a condition binds: GO T20's GLP branch claude/project-thread-1qhwaq at 07d348204 (2026-12-28 20:14 UTC)
    IFP_RULES[_n] = IFP_RULES.get(_n, []) + [tuple(r) for r in _rs]
NO_ACT = {'Identity': ['Establish'], 'Acquaintance': ['Establish']}     # Interface pragmas of an act the sphere's contract does not have: Identity has no Establish (vGLP T40, OSPM item 8)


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
    import owners
    if not owners.GLP:
        raise SystemExit("spheres.py: no clone of GLP for the owners' Interface pragmas: set GLP_DIR")
    files = owners.owner_files(REF)
    def text_of(n):
        if n in IFP_NONE or n[len('Digital '):] in IFP_NONE:
            return None
        if n in IFP_SENT:
            return IFP_SENT[n]
        f = files.get(NM.file_of(n)) or files.get(NM.glp_name(n)) or files.get(n) or files.get({'Identity': 'Knowledge', 'Acquaintance': 'Knowledge', 'Signing': 'Forwarding'}.get(n, n))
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
            if new and all(x in keep for x in new.split('\n')):      # the owner's text on main has the line already (GO T19, 2026-12-27 11:05 UTC)
                continue
            if new is None and old not in keep:      # the owner's text has no such line, and the rule deletes it (GGGA T6, 2026-12-29 14:11 UTC)
                continue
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
    # The lines of the buttons by Appendix B of the IVMAT paper, "The vGLP App of a Contract" (Udi, 2026-12-29 22:17 UTC: "yes"), after every other rule: vGLP T42, c46d48f of its repo, and the owners' answers
    rules = json.load(open(os.path.join(os.path.dirname(os.path.abspath(__file__)), 'interface-rules-appendix-b.json'), encoding='utf-8'))
    for n, rs in rules.items():
        for fs in (abstract.get(n), digital.get(dname.get(n, n))):
            if fs is None:
                continue
            for old, new in rs:
                t = '\n' + fs[IFP]
                if not new:      # the line goes: Lent of Library, whose lender has no atom of a loan, and a list that the contract inherits (IVMAT T4, docs/lists-2026-12-30.md of the IVMAT repo)
                    fs[IFP] = t.replace('\n' + old + '\n', '\n')[1:]
                    continue
                if '\n' + new + '\n' in t and '\n' + old + '\n' not in t.replace('\n' + new + '\n', '\n\n'):      # the owner's text has the line already
                    continue
                if t.count('\n' + old + '\n') != 1:
                    raise SystemExit("spheres.py: the rule of Appendix B of %s does not apply once: %r" % (n, old))
                fs[IFP] = t.replace('\n' + old + '\n', '\n' + new + '\n')[1:]
    for n, look in LOOK.items():
        for fs, t in [(abstract.get(n), n), (digital.get(dname.get(n, n)), dname.get(n, n))]:
            if fs is not None and '\nLook: ' not in fs.get(IFP, ''):
                ls = (fs.get(IFP) or '%s\nInterface pragmas.\n' % t).split('\n')
                fs[IFP] = '\n'.join(ls[:2] + ['Look: ' + look] + ls[2:])


IMP = 'implementation-pragmas.txt'
# Implementation pragmas of the owner's text on GLP main, carried into the digital contract, with the owner's changes:
# GSA T13's items 2 and 3 (GLP claude/project-thread-jbh2z8 0ae457c4c, docs/gsa-spheres-2026-12-20/pragmas.txt), Udi's yes 2026-12-20 17:58 UTC (Calculus record item 298)
IMP_RULES = {
    # Directory:2 Ask to verify and Verify (GSA T15, 2026-12-29 23:56 UTC, GSG-Grassroots-Social-Graph docs/pending-2026-12-29/directory; the condition of Verify by Maths #53, 2026-12-30 00:20 UTC)
    'Directory': [("Listing: the directory verifies an email address by sending it a message with a link, which Alice opens.",
                   "Listing: once Alice asks Dora to verify an email address, Dora sends it a message with a link that has the code, and Dora receives the code from the address when the link is opened."),
                  (None, 'Given by the app: Code of Ask to verify, by new_code.'),
                  (None, "Supply: Alice's app supplies Dora only with links that it made for Dora, and puts none of them on the clipboard."),     # Maths #54, 2026-12-31 09:58 UTC, item 4
                  (None, 'Lookup: Dora holds Link expired once the clock of her machine is after the expiry that Link names.'),     # as Use link of Rendezvous
                  (None, 'Kept by the phone: d has received the code c from e.')],
    'Rendezvous': [('Use link: an environment predicate, expired(Dave, Link), the links whose expiry has passed, which Dave keeps current.',
                    "Use link: Dave holds Link expired once the clock of his machine is after the expiry that Link names."),
                   ("Use link, Reconnection: the address of a person is the one at which the server's networking layer observes them, read by peer_address/2; a person given an address punches towards it by punch_udp/1, and the smaller key initiates.  A permission of Bob's is the term permission(Bob, Alice, Dave, DaveAddress, Serial) that he signs by sign/3, the serial a whole number he uses once, so that a permission he gives again differs from one he withdrew; Bob gives a permission for each rendezvous server he uses, and Alice presents each permission of Bob's she holds.",
                    "Use link, Reconnection: the address of a party is the one at which the server's networking layer observes them, read by peer_address/2; a party given an address punches towards it by punch_udp/1, and the smaller key initiates.  A permission of Bob's is the term permission(Bob, Alice, Dave, DaveAddress, Serial) that he signs by sign/3, the serial a whole number he uses once, so that a permission he gives again differs from one he withdrew; Bob gives a permission for each rendezvous server he uses, and Alice presents each permission of Bob's she holds."),
                   (None, "Kept by the phone: d holds n expired."),     # a service has no current time: its machine finds that a link has expired (Calculus T33, 2026-12-31)
                   # Appendix B of the IVMAT paper, "Requests", item 2 (GSA T15, 2026-12-29, answering vGLP T42 of 22:35 UTC): the app gives the link, the permission and the request
                   (None, "Given by the app: Link of Sign link, by new_link."),
                   (None, "Given by the app: Perm of Permit, by new_permission."),
                   (None, "Given by the app: Req of Reach, a new serial."),
                   (None, "Reconnection: permission_of(Alice, Perm, Bob, Dave), permission_of(Dave, Perm, Bob, Dave) and recipient(Alice, Perm) read the term Perm: it is permission(Bob, Alice, Dave, DaveAddress, Serial), and its signature is Bob's."),     # GSA T14, 2026-12-27 20:27 UTC, item 2
                   ("Invite by link: Alice's app makes the link with its serial and its expiry, and signs and registers it at one tap of Alice's.",
                    "Invite by link: Alice's app makes the link with its serial and its expiry, and signs it.\nInvite by link: serial(Dave, Link, Serial) reads the serial of the signed term Link; Dave keeps serial_reserved(Dave, Serial, Alice) for each link he registers, and keeps it after the link is spent or expires.")],     # GSA T13, audit 301
    # `x is nearby y' is no phrase of Encounters since Place: `nearby each other at p' is of the places of the two (Udi, 2026-12-29 20:19 UTC; vGLP T42, 20:41 UTC, item 6)
    'Digital Encounters': [("Encounter: Alice stands on [Open place] until [Close place]; the two phones exchange keys (GNA, open trust).",
                            "Encounter: Alice stands on [Open place] until [Close place].\nEncounter: the two phones exchange keys (GNA, open trust)."),     # a standing act has a line of its own (IVMAT, Appendix B; vGLP T42, 22:36 UTC)
                           ("Nearby: an environment predicate, nearby(Alice, Bob), the persons the networking layer reports nearby, which Alice's app keeps current.", None),
                           ("Found by the phone: x is nearby y.", None),
                           (None, "Encounter: each person's app consents for her while her place is open, by her standing request made at Open place."),
                           (None, 'Encounter: let Alice and Bob have declared their places open, and let their phones reach each other by Bluetooth or the local network.  Each phone tells the other the place of its person, and whether a contract of that person names one of the two places.  If no contract of Bob names the place where he is or the place where Alice is, his phone takes the place where Alice is.  If this holds of both, the one with the smaller key stays.  Two parties at two places are not nearby, though their phones reach each other.'),
                           (None, "Encounter: Alice's phone takes the place of another such person only while it reaches the phone of each such person at that place."),
                           (None, "Encounter: if Alice's phone reaches several such persons with smaller keys, it takes the places of those she has not met, one after the other, and stays at each until the two have met or their phones no longer reach each other.  It then stays where it is."),
                           (None, 'Encounter: let Alice have met each such person with a smaller key that her phone reaches, and each such person at her place that it reaches.  If a person with a larger key whom she has not met cannot take her place, since their phone does not reach another person there, her phone makes a new place at her position.')],
    # how a phone finds a place, and how persons meet in turn: vGLP T42, 2026-12-29 21:02, 21:05 and 21:52 UTC, with GSA T15 (21:54 UTC), GRH T5 and GO T20
    # the facts that the phone finds (IVMAT, Appendix B, Answers that the app gives, item 2; vGLP T42, 2026-12-29 22:36 UTC)
    # Alice writes the text of a page, and her app signs it (IVMAT, Appendix B, Buttons, item 2; GW T7, GLP ab42d288e)
    'Digital Websites': [('Open: an environment predicate, first_homepage(Alice, Page): Page is the public page with the text "Alice\'s homepage", with Alice\'s name, which Alice\'s app writes and she signs.', 'Open: a computable predicate, first_homepage(Alice, Page): Page is the public page with the text "Alice\'s homepage", with Alice named by her key, which the app shows by her name; Alice\'s app writes it and she signs it.  Its algorithm is first_homepage of programs/vglp/cva/algorithms/websites.glp.'),
                         ('Pages: an environment predicate, empty_path(Alice, Path): Path is the empty path.', 'Pages: a computable predicate, empty_path(Alice, Path): Path is the empty path.  Its algorithm is empty_path of the same file.'),
                         (None, 'Given by the app: Page of Publish, by signed_page from <page>.'),
                         (None, 'Given by the app: Page of Supersede, by new_version from <page>.'),
                         (None, 'Given by the app: Page of Supersede homepage, by new_homepage from <page>.')],
    'Digital Homepages': [],     # the owner's lines as they are
    'Digital Organisation Homepages': [],
    'Digital Time': [(None, 'Kept by the phone: x has the current time t.')],
    'Digital Local Overlay': [(None, 'Send location: Alice stands on [Share] until [Stop sharing].')],     # clause 4 (GRH T5, 79b1f5a)
    # GM T5, 2026-12-30: the app makes the meeting key and the post (IVMAT, branch revision at c424c48, Appendix B, "Buttons", item 2); the lines and their check: GM-Grassroots-Matching docs/pending-2026-12-30/app-lines/lines.md
    'Anonymous Matching': [(None, 'Given by the app: Key of Post, a new key pair.')],
    'Dating': [(None, 'Given by the app: Post of Post, by new_profile from <rendezvous server> <who you are> <whom you seek>.')],
    'Jobs': [(None, 'Given by the app: Post of Post, by new_job_post from <rendezvous server> <vacancy or candidacy> <the work> <the person>.')],
    'Help': [(None, 'Given by the app: Post of Post, by new_help_post from <rendezvous server> <service or need> <the work>.')],
    'Lending': [(None, 'Given by the app: Post of Post, by new_lending_post from <rendezvous server> <loan, gift or wish> <the thing>.')],
    'Lost and Found': [(None, 'Given by the app: Post of Post, by new_loss_post from <rendezvous server> <loss or find> <the thing>.')],
    'Carpool': [(None, 'Given by the app: Post of Post, by new_commute from <rendezvous server> <route> <times> <drive, ride or either>.')],
    'Home Exchange': [(None, 'Given by the app: Post of Post, by new_home from <rendezvous server> <your home> <when it is free> <where you seek one> <when you seek one>.')],
    'Partners': [(None, 'Given by the app: Post of Post, by new_plan from <rendezvous server> <activity> <place> <time> <who you are> <whom you seek>.')],
    # an organisation has no current time: its machine finds that a slot has passed, as Expire of Rendezvous:3 (vGLP T43, 2026-12-31 08:37 UTC; Calculus T33)
    'Digital Booking': [(None, 'Book: Orga holds Slot of Res passed once the clock of its machine is after the end of Slot.'),
                        (None, 'Book: a booking is outstanding while Orga does not hold its slot passed.'),
                        (None, 'Kept by the phone: z holds s of r passed.')],
    'Tennis Courts': [(None, 'Given by the app: Post of Post, by new_tennis_plan from <rendezvous server> <club> <slot> <who you are> <whom you seek>.')],
    'Rehearsal Rooms': [(None, 'Given by the app: Post of Post, by new_music_plan from <rendezvous server> <studio> <slot> <who you are> <whom you seek>.')],
    'Promoted Community Market': [(None, 'Given by the app: Post of Post offer, by new_offer from <rendezvous server> <good> <words to find it by> <delivery> <price> <deposit> <fee> <cancellation>.'),
                                  (None, 'Given by the app: Post of Post request, by new_request from <rendezvous server> <good> <price>.'),
                                  (None, 'Given by the app: Key of Post offer, a new key pair.'),
                                  (None, 'Given by the app: Key of Post request, a new key pair.')],
    # fixed when the app is made (IVMAT, Appendix B; GRH T5, 2026-12-30 03:42 UTC): the app of a driver and the app of a rider are two
    # whoever sets up the machine of a service gives it, as the app of a rider is given (Maths #54, 2026-12-30 16:59 UTC)
    'Services': [(None, 'Given by the developer: x is a service.')],
    'Provenance Groups': [(None, 'Given by the developer: x is an AI agent.')],
    'Digital Auction': [(None, 'Given by the developer: x is a rider.'), (None, 'Given by the developer: x is a driver.')],
    'Digital Place': [(None, 'Kept by the phone: x is at the place p since t.'),
                      (None, 'Where a party is: a place has a position and a size.  Alice is at a place when her phone is within it.  Her phone takes first a place that a contract of hers names, as a pickup point, and makes a new place at her position if there is none.'),
                      (None, 'Where a party is: if two places that contracts of hers name have her position, and Alice requests an act that needs one of them, her phone takes that one.'),
                      (None, 'Where a party is: when Alice names a place in an act, and its position is within a place that a contract of hers names, her phone offers that place.')],
}


def implementation_of(text):
    """The Implementation pragmas of an owner's programs/<dir>/NAME.txt: the lines after its heading, to the next
    heading of pragmas or its end."""
    out, on = [], False
    for l in text.split('\n'):
        if re.match(r'^(Interface |Implementation |Logic )?[Pp]ragmas\b', l):
            on = l.startswith('Implementation pragmas')
            continue
        if on and l.strip() and not l.startswith('%'):
            out.append(l.rstrip())
    return out


def implementations(digital):
    import owners
    if not owners.GLP:
        raise SystemExit("spheres.py: no clone of GLP for the owners' Interface pragmas: set GLP_DIR")
    files = owners.owner_files(REF)
    for n, rules in IMP_RULES.items():
        x = n[len('Digital '):] if n.startswith('Digital ') else n
        f = files.get(NM.file_of(x)) or files.get(NM.glp_name(x)) or files.get(x)
        if not f and any(old for old, _ in rules):      # a contract new in the spheres, as Place, has no owner's text on main yet
            raise SystemExit("spheres.py: no text of %s on GLP main for its Implementation pragmas" % n)
        ls = implementation_of(f[2]) if f else []
        for old, new in rules:
            if old is None:
                if new not in ls:      # the owner's text on main may have it already
                    ls.append(new)
            elif old not in ls:
                raise SystemExit("spheres.py: the Implementation rule of %s does not apply: %r" % (n, old[:60]))
            elif new is None:
                ls.remove(old)
            else:
                ls[ls.index(old)] = new
        digital[n][IMP] = '\n'.join([n, 'Implementation pragmas.'] + ls) + '\n'


def spheres_txt(how):
    head = ["The contracts of the two spheres, a line a contract: its name, its sphere, and how its files are written",
            "(calculus/tools/spheres.py).  Not in a sphere: " + '; '.join('%s, %s' % kv for kv in sorted(GONE.items())) + '.', ""]
    return '\n'.join(head + ['%s | %s | %s' % h for h in sorted(how, key=lambda h: (h[1], h[0].lower()))]) + '\n'


def main():
    abstract, digital, how = plan()
    interfaces(abstract, digital, {n: 'Digital ' + n for n in abstract})
    implementations(digital)
    for cs in (abstract, digital):      # 'After act phrase, which requires that conditions: effects.' (the Calculus, Section 2.2, the grammar; Maths #43, 2026-12-21 14:18 UTC)
        for fs in cs.values():
            if fs.get('logic-pragmas.txt') is not None:
                fs['logic-pragmas.txt'] = re.sub(r'(?m)^(After [^\n]*?), which requires (?!that )', r'\1, which requires that ', fs['logic-pragmas.txt'])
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
