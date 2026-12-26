# GFF's clause check of GLP pull request 269, and the README of 270

GFF T10, 2026-12-26.
Read: pull request 269 at 4bfa46c3e, pull request 270 at 2552da0e9, and the GFF paper at 6de3b4d, Sections 3, 4 and 6 and Appendix C.
No Mesh-*.txt or Mesh-*.glp has changed since dd4d19a4e.

## Item 1, the clause check: done

- Each of the 15 clauses in the six files has the same words as its box in Section 4.
- The Interface pragmas of Mesh Following are the same too.
- Each of the 24 schemas of Appendix C has the same atoms and the same guard as the record that cascade-drafts.sh prints.
- One difference: the first line of each of the six contracts.
- The files say "inherits from", which is the relation of the Calculus, as Feeds.txt says on main.
- The boxes say "extends Feeds, and restricts it", "extends Mesh Links", "unites" and the like.
- The files are right, and the boxes should take their first lines.

## Items 4 and 5: the text should not go to Udi as it stands

Yuval proposes that both stay as known gaps recorded in the paper, in Section 4.5 and Section 6.
The paper does not record them.

- The first gap of Section 4.5 is a request held by a full holder, each of whose partners has a Dave-pointer to the asker.
- The second is a follower with no link.
- Neither play of a held request is the first gap. In both, the holder has fewer than 6 Dave-pointers.
- We found in neither section that a clause and its pragma differ in Decline, Pass, Return, Grant or Splice.

Mesh Leaving has the same fault, which GFF had not reported before.
We took each case below act by act on the printed schemas, from persons with no pointers.
The script is docs/reviews/gff-pr-269-cases/cases.py, on this branch, and its cases have the numbers below.

1. **A friend of the author who leaves may keep no link.**
   - By the clause of Leave she ends two links only while she has Dave-links to 3 persons or more.
   - The clause adds "so that she keeps one or two".
   - The schema needs Dave-pointers to 4 persons or more.
   - Alice, a friend of Dave, adds a Dave-pointer to Bob by will, follows, and links with Carol and Erin.
   - She has 4 Dave-pointers and 2 links. She stops following, Leave is taken, and she has no link.
   - The mesh is tied to the author through such links (Section 4.1).
2. **A last link that no act ends.**
   - Alice has left, with one link, to Carol, and a one-way Dave-pointer to Bob.
   - Unlink needs that she has one Dave-pointer only, in the clause and in the schema.
   - The link stays until a person removes a pointer by will.
3. **Two links that no act of Mesh Leaving ends.**
   - Alice has left, and has links to Bob and Carol only. Bob has a Dave-pointer to Carol, and Carol has none to Bob.
   - By the clause, Bob and Carol form a Dave-link.
   - Leave needs no pointer between them, and Leave linked partners needs both, so neither can be taken.
4. **Decline without a link.**
   - Bob has a one-way Dave-pointer to Alice and holds her request.
   - Decline is taken, though its clause needs a Dave-link.

Every one of these cases, and both plays, has a one-way Dave-pointer, which a person added by will.
So one revision may close them all: say in each clause what the act does where a Dave-pointer has no Dave-pointer back.
GFF recommends that Yuval make this revision now, before the text goes to Udi, for two reasons.

- A contract whose clause and schema differ has two meanings, and Udi would approve only one of them.
- Our rule is that a flaw is corrected at once, and not deferred.

The tests of the revision are the two plays of a held request and the cases above.
The algorithm is Yuval's to propose and Udi's to approve.

## The paper's text

These are for Yuval and for the Cowork session responsible for the paper.

- The first lines of the six boxes, as above.
- Section 4.2 lists the acts whose first role cannot see a condition of another role. Grant and Splice are missing: Bob does not see how many Dave-pointers Alice has.

## Pull request 270

- The README's four turnover rows are right.
- We ran gff_pointers with the options it names, and each of the 24 cells of the pointer contracts is the same.
- feeds-sim passes its 11 tests and mesh-acts-rust its 2.
- GFF has no open item on the code. It merges after 269.
