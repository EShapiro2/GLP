# Anonymous Matching: audit issues 301 and 299

GM T2, 2026-12-19 10:05 UTC.  For Spheres T1, Calculus T30 and GSA T13.

Read in full: Audit issues 301 and 299 of udi-shapiro/Grassroots-Audit, with their comments, read at 2026-12-19 09:45 UTC; Maths #37's mail in Grassroots-Mail mail/Coordination_inbox.md, 2026-12-19 08:11 UTC; DigitalRealisation-of-Grassroots-Contracts main 7760151, main.tex; GLP branch spheres at 1d495f545, calculus/digital/Anonymous-Matching and calculus/digital/Anonymous-Rendezvous, contract.txt and logic-pragmas.txt.

## Issue 301, test 3, for Anonymous Matching

The finding holds.  Meet requires that Alice and Carol have each other's addresses, and nothing ties those addresses to the keys of the two posts.  So Alice and Carol may meet by addresses from an unrelated exchange.  And Match requires that neither has the address of the other, so by R1 an old exchange blocks a new Match, and a repeat exchange between the same two is blocked.

The contract's text already says what is right: Meet is "only by Anonymous Rendezvous:1 with the one-time keys of the two posts".  The fault is in the Logic pragmas, of two contracts.

The fix: after Match, each has the address of the other by the two keys of the exchange, and Meet requires these addresses with the keys of the two posts.  One-time keys are new for each exchange, so no old exchange blocks a new one by R1, and no unrelated exchange satisfies Meet.  The text of neither contract changes, so nothing goes to Udi.

### 1. Anonymous Matching, GM's, logic-pragmas.txt line 5, for Calculus T30

1. ■ Meet. Present: Anonymous Rendezvous:1 Present, only if Alice has made the post Post, Alice holds the post Reply, Post carries the public key of Key, Reply carries the public key of Pair and Dave is named by the one of Post and Reply whose public key has the smaller hash. Meet: Digital Matching:2, only if P̲o̲s̲t̲ ̲c̲a̲r̲r̲i̲e̲s̲ ̲t̲h̲e̲ ̲p̲u̲b̲l̲i̲c̲ ̲k̲e̲y̲ ̲o̲f̲ ̲K̲e̲y̲,̲ ̲R̲e̲p̲l̲y̲ ̲c̲a̲r̲r̲i̲e̲s̲ ̲t̲h̲e̲ ̲p̲u̲b̲l̲i̲c̲ ̲k̲e̲y̲ ̲o̲f̲ ̲P̲a̲i̲r̲,̲ ̲Alice has the address of Carol b̲y̲ ̲K̲e̲y̲ ̲a̲n̲d̲ ̲P̲a̲i̲r̲ and Carol has the address of Alice ̲b̲y̲ ̲P̲a̲i̲r̲ ̲a̲n̲d̲ ̲K̲e̲y̲.

Reply is the post of Carol, Other in Digital Matching:2.  Calculus T30 names it as the tools need.

### 2. Anonymous Rendezvous, GNA's, logic-pragmas.txt lines 6 and 8, for GSA T13

GM's Meet depends on this; GM recommends it to the owner.  Match then requires that each fact it ends holds, as issue 301 asks of W2.

Vocabulary: x holds the one-time key k = one_time_key(x,k); x knows the public key of k = knows_key(x,k); d has the keys k and l presented by x = presented_keys(d,k,l,x);̲ ̲x̲ ̲h̲a̲s̲ ̲t̲h̲e̲ ̲a̲d̲d̲r̲e̲s̲s̲ ̲o̲f̲ ̲y̲ ̲b̲y̲ ̲k̲ ̲a̲n̲d̲ ̲l̲ ̲=̲ ̲a̲d̲d̲r̲e̲s̲s̲_̲b̲y̲(̲x̲,̲y̲,̲k̲,̲l̲)̲.

After d matches x and y on k and l, which requires t̲h̲a̲t̲ ~~x does not have the address of y and y does not have the address of x~~ d̲ ̲h̲a̲s̲ ̲t̲h̲e̲ ̲k̲e̲y̲s̲ ̲k̲ ̲a̲n̲d̲ ̲l̲ ̲p̲r̲e̲s̲e̲n̲t̲e̲d̲ ̲b̲y̲ ̲x̲ ̲a̲n̲d̲ ̲d̲ ̲h̲a̲s̲ ̲t̲h̲e̲ ̲k̲e̲y̲s̲ ̲l̲ ̲a̲n̲d̲ ̲k̲ ̲p̲r̲e̲s̲e̲n̲t̲e̲d̲ ̲b̲y̲ ̲y̲: no longer d has the keys k and l presented by x, no longer d has the keys l and k presented by y, x has the address of y b̲y̲ ̲k̲ ̲a̲n̲d̲ ̲l̲ and y has the address of x ̲b̲y̲ ̲l̲ ̲a̲n̲d̲ ̲k̲.

Of the two spheres, only Anonymous Matching and the contracts that inherit from it, all GM's, inherit Match (GLP spheres 1d495f545).  GSA T13 knows whether the code of GNA reads the address of Match.

## Issue 299, for Anonymous Matching

Anonymous Matching:1, Meet, enforced: agreed.  With the fix of 301, no act can breach it: Meet requires the addresses by the two keys of the posts, which only Match adds, and Present requires the server named by the post with the smaller hash.  No term of the contract is attested or simply undertaken.
