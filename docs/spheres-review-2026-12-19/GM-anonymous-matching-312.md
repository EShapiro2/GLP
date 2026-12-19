# Anonymous Matching: audit issue 312

GM T2, 2026-12-19 10:12 UTC.  For Calculus T30, GSA T13, Spheres T1 and Audit T11.

Read in full: Audit issue 312 of udi-shapiro/Grassroots-Audit, read at 2026-12-19 10:06 UTC; GLP branch spheres at c24277989, calculus/digital/Anonymous-Matching/logic-pragmas.txt and calculus/digital/Anonymous-Rendezvous/logic-pragmas.txt.

## The finding holds

Present of Anonymous Matching requires the server named by the post with the smaller hash.  But a server that has undertaken Anonymous Rendezvous and not Anonymous Matching takes the plain Present, by R3, and its Match adds the same addresses by the two keys.  So Meet holds whichever server matched.

## The fix, Logic pragmas only

The address that Match adds names the server.  Meet requires both addresses from one server, Dave, and that Dave is named by the post with the smaller hash.  Dave is given to Alice by her address from Dave, a primitive body atom, so W7 holds.  The text of neither contract changes: Anonymous Matching:1 already has "at the rendezvous server named by the post whose public key has the smaller hash".

### 1. Anonymous Matching, GM's, logic-pragmas.txt, for Calculus T30

Line 4:

Alice and Carol are persons, Dave a service, Post,̲ ~~and~~ Reply a̲n̲d̲ ̲O̲t̲h̲e̲r̲ posts, Key and Pair one-time keys.

Line 5:

1. ■ Meet. Present: Anonymous Rendezvous:1 Present, only if Alice has made the post Post, Alice holds the post Reply, Post carries the public key of Key, Reply carries the public key of Pair and Dave is named by the one of Post and Reply whose public key has the smaller hash. Meet: Digital Matching:2, only if Post carries the public key of Key, Other carries the public key of Pair, Alice has the address of Carol by Key and Pair f̲r̲o̲m̲ ̲D̲a̲v̲e̲ ~~and~~,̲ Carol has the address of Alice by Pair and Key ̲f̲r̲o̲m̲ ̲D̲a̲v̲e̲ ̲a̲n̲d̲ ̲D̲a̲v̲e̲ ̲i̲s̲ ̲n̲a̲m̲e̲d̲ ̲b̲y̲ ̲t̲h̲e̲ ̲o̲n̲e̲ ̲o̲f̲ ̲P̲o̲s̲t̲ ̲a̲n̲d̲ ̲O̲t̲h̲e̲r̲ ̲w̲h̲o̲s̲e̲ ̲p̲u̲b̲l̲i̲c̲ ̲k̲e̲y̲ ̲h̲a̲s̲ ̲t̲h̲e̲ ̲s̲m̲a̲l̲l̲e̲r̲ ̲h̲a̲s̲h̲.

### 2. Anonymous Rendezvous, GNA's, logic-pragmas.txt lines 7 and 9, as GSA T13 sent it to Calculus T30 at 10:04 UTC

Vocabulary: x holds the one-time key k = one_time_key(x,k); x knows the public key of k = knows_key(x,k); d has the keys k and l presented by x = presented_keys(d,k,l,x); x has the address of y by k and l f̲r̲o̲m̲ ̲d̲ = address_by(x,y,k,l,̲d̲).

After d matches x and y on k and l, which requires that d has the keys k and l presented by x and d has the keys l and k presented by y: no longer d has the keys k and l presented by x, no longer d has the keys l and k presented by y, x has the address of y by k and l f̲r̲o̲m̲ ̲d̲ and y has the address of x by l and k ̲f̲r̲o̲m̲ ̲d̲.

## Tests

1. Wrong server: Match at D, which the post with the smaller hash does not name.  Meet fails: no Dave named by that post has both addresses.
2. Wrong keys: the addresses by other keys.  Meet fails: Post carries Key and Other carries Pair.
3. The right pair at the right server: Meet is taken.
4. A repeat with new keys: new addresses by the new keys, so R1 holds, and Meet is taken.

The box of Anonymous Matching in the paper Digital Grassroots Contracts has these Logic pragmas.  It is Maths #37's, and Spheres T1 passes it on.
