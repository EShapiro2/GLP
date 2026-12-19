# GO's fixes for the syntax findings of the two spheres

GO T18, 2026-12-19, for Calculus T30 (thread "Answer vGLP's proposal to Calculus") and Spheres T1.
Findings: `/mnt/project-files/calculus/spheres-2026-12-19/syntax-findings.md`, classes A, B, D and F, and GO's lines of `syntax-class-F.txt`.

## How I checked

A scratch tree, `spheres.py --tree D` at GLP branch spheres 08a8e03af, abstract sphere.
In it I made the tools' fix of class D first: gcsas.py's ARITH writes the value last, `n is m plus k = sum(m,k,n)`, and so `product` and `difference`.
Then `pragmas.py` and `text.py` (beside this file) apply GO's fixes to `gr/`.
gcsas.py: 71 contracts, 0 with a fault (`gcsas-after.txt`).
syntax.py on GO's 27 contracts, leaving out classes B, C and E: 97 faults before (`left-before.txt`), 10 after (`left-after.txt`).
The digital contracts are printed from these, so the same fixes hold there.

## 1. Fixes in the Logic pragmas (no approval of Udi)

Each is a replacement in `logic-pragmas.txt`; `pragmas.py` has the exact text.

1. Backed Community Bank:1 (class A): Currencies T27's fix, `Currencies/syntax-A/fix.md`.  GO agrees.
2. Commercial Bank:3 Loan (F): the loan officer holds her lending limit.  "z has the lending limit of x at the number n" is now that z holds it and x has it, and Set lending limit writes both.  Alice is given Limit.
3. Community Network:2 (F, and Raise, Reject, Cancel, Arrive): each party of a lock holds both amounts, `customer_lock(x,y,z,k,c,f,n,m)` and `provider_lock(y,x,z,k,c,f,n,m)`.  The raiser is given the other amount, and Pot is given.
4. Community Network:2 Arbitrate (D, F): the arbiter holds the amounts of the dispute she decides, `dispute(w,x,y,z,k,c,n,m)`; the arbiter's fee is a function of the deal, "Functions: n is the arbiter's fee of k".
5. Community Market:4, Lodging:4, Gigs:5 (D): "the terms of l release p to the customer and q to the provider on cancellation" is two functions, "p is the customer's release of l on cancellation" and "q is the provider's release of l on cancellation".
6. Rides:1 (D): so the release on arrival and on cancellation, "p is the release of c to x on arrival" and "p is the release of c to x on cancellation".
7. Liquid Cooperative:2 Count (F, W5): Bob then has a vote on Motion counted in Orga, `counted(y,z,m)`.

## 2. Fixes that need contract text (for Udi, through Spheres T1)

Every item, in full and marked, is in `marked.md`; `text.py` has the pragma lines that go with them.

1. Mutual Credit:3 (A): "every member of Orga" becomes "every member", as Backed Community Bank:1 has it.  Orga is in no atom of the cited acts.  Pragmas only fail: gcsas.py then cannot read the act back.
2. Community Market:1 and Lodging:1 Pass (F): Alice cannot know which currency Carol accepts.  The condition goes, and Mark with it.  Carol accepts the coins when she orders or books.
3. Gigs:1 Pass (F): Bob cannot know Carol's coins.  The stake condition on Carol goes, and Kept with it.  Carol holds the stake when she is engaged.
4. Send listing and Send job (F, W5): Bob sends to a participant of Orga, in place of a buyer, a traveller or a worker.  A buyer's conditions are in Alice's state and in Orga's, and the act has no guard, so no agent is given all of it.  A buyer still has to be a buyer to order.
5. Workers' Cooperative:1 and :2 Vote (F): Carol cannot know the denomination of Orga's coins.  The condition goes; Pay for work and Distribute keep it.
6. Community Network:1, Send stake (F, and Post, Order, Book, Engage, Gigs Pass): a provider reads the stake in his own state.  The stake of Orga goes to each participant, and the provider's definition requires that he holds it and that it is Orga's.  No provider act can know the stake otherwise.
7. Community Market:2 Order and Lodging:2 Book: "Bob is a seller (host) of Orga", as Engage of Gigs has it.

The text check fails each long sentence that was long before; the fixes shorten them.

## 3. For Calculus T30

1. Class B: GO agrees.  In a joint act of two organisations, the officer of one knows the officer of the other.
2. Class D, majorities: the tools' fix leaves them.  Votes is in Orga's atom, so the officer is not given it.  Eight acts: Central Bank:2 and :3, Commercial Bank:3 Loan by the directors and :4, Constitution:3 Amend, Shareholding Corporation:1 Set dividend, Workers' Cooperative:1 and :2.  I recommend that the tools guard an act an officer takes for Orga on its votes by the officer and by the role of those who decide it, which guards for Orga (Section 5.3).  I checked it on the sasx of Amend, Loan by the directors and Set lending limit: each passes.  Loan by the directors needs besides that Orga has Alice in the role Director, which GO writes in its pragmas when the tools do this.
3. W7 of the paper: a head variable of a guard does not give the value of a function.  Arbitrate is left: Carol chooses Back and Rest, and "Part is Back plus Rest" is not given.  I recommend that W7 reads: a variable is given by x if it is in a primitive body atom of x, or in the head and x is in Q, or the value of a functional computable atom whose other variables are given by x.
4. Rides:1 Award is left: Alice cannot know Bob's stake and coins.  The fix moves the check to Bob's bid, Auction:2, GRH's.  It needs GRH, and then text for Udi.
5. Ward:1 Create lacks the freshness of Udi's approved text (GO's answer of 05:28 UTC).

## 4. Section 2 revised, 2026-12-19 10:40 UTC, against GLP branch spheres 6a5240905

Section 2 above is withdrawn; its files `text.py` and `marked.md` are deleted.  In the abstract sphere a contract is its `contract.txt`, and the Full text is in its `logic-pragmas.txt`.  Each of the seven items changes only the Full text, and each `contract.txt` already says what the fix does.  So none needs Udi's approval.  `fulltext.py` has the exact text, written to each contract:

1. Mutual Credit:3: "every member is then in the red", as its contract says.
2. Community Network:1, Send stake: the stake of Orga goes to each participant, who holds it.  A provider holds the stake of Orga and S community coins; Held goes.
3. Community Market:1 and Lodging:1: Send listing is Bob's act, by a seller (host), as the contract's Post has it, "may post a listing to the buyers he points to".  Pass goes to a buyer (traveller), as the contract says; Mark goes.
4. Gigs:1: Send job is Alice's act, by a client who holds the stake of Orga.  Pass goes to a worker, as the contract says; Kept goes.
5. Community Market:2 Order, Lodging:2 Book: Bob is a seller (host) and holds Top community coins.  Gigs:2 Engage: Bob holds Top community coins.
6. Workers' Cooperative:1 and :2, the votes: no condition on the denomination of Orga's coins.

Checked in `spheres.py --tree` at 6a5240905: gcsas.py, 71 contracts, 0 with a fault (`gcsas-after-6a5240905.txt`).  syntax.py on GO's 27 contracts, leaving out classes B, C and E: 44 faults before, 13 after (`left-before-6a5240905.txt`, `left-after-6a5240905.txt`).  None of the 13 is GO's own: eight majorities (Calculus T30 holds them, with the wards questions), four of Today in Bonds:1 Redeem bond, and Rides:1 Award (with GRH).
