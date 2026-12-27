# GFF's check of the revision of GLP pull request 269

GFF T10, 2026-12-27.
Read: pull request 269 at 7acddb76d, and the GFF paper at 4c215c6, which has Yuval's text of Overleaf.

## The check against the paper: done

- The 16 clauses of the six files, with their first lines and Interface pragmas, have the same words as the boxes of Section 4.
- The 26 schemas of Appendix C are the same as those of the record that cascade-drafts.sh prints.
- The verdict of Mesh Feeds is syntactically_grassroots.
- Each clause now agrees with its schemas, but for the end of the clause of Leave (below).

## What the revision closes

- Drop is right. It removes the cause of the two plays and of cases 2, 3 and 4 of our last review.
- We ran play_held_oneway, play_held_no_friends, play_leave and play_friend_leaves. In both plays of a held request the request is now granted.
- We ran 400 random worlds, with worlds.py in docs/reviews/gff-pr-269-cases.

| In 400 worlds | 4bfa46c3e | 7acddb76d | with GFF's two corrections |
|---|---|---|---|
| worlds with a request held at rest | 281 | 0 | 0 |
| worlds with a leaver who has a link at rest | 64 | 0 | 0 |
| times that Leave took the last link of a friend of the author | 230 | 113 | 0 |

We drew other worlds than Yuval did, so the counts differ.

## Two corrections

Two faults remain, and Yuval marks both as open.
GFF proposes a correction of each.
The patch is proposal-2026-12-27.patch in the same directory, with the clauses, the pragmas and the printed schemas.
With it the verdicts of Mesh Leaving, Mesh Settling and Mesh Feeds are syntactically_grassroots.
The eight plays that ran to their end at 7acddb76d run to their end with it.

### 1. Leave keeps a link of a friend of the author

The clause ends "she keeps one or two Dave-links", and this is false where Leave is taken before Drop.
Yuval writes that a third Dave-link cannot be in the schema, since no atom names its holder.
An atom can name them, as the atom dropped does in Drop.
The atom must name Bob, Carol and Erin together, since a signature atom is the only atom of its predicate.

Mesh Leaving, clause 1, the last sentence, now:

> A friend of Dave's does so only while she has Dave-pointers to 4 persons or more, Dave among them, so that, once she has dropped those who have none to her (Mesh Links:7), she keeps one or two Dave-links.

GFF proposes:

> A friend of Dave's does so only while she has a Dave-link to a third person, Erin. She keeps it, and it is recorded that she left Bob and Carol and kept Erin.

### 2. Withdraw at 5 Dave-pointers

Mesh Settling, clause 1, now:

> Withdraw: Alice, who has a request out that Bob holds and Dave-pointers to 6 persons or more, takes it back.

GFF proposes:

> Withdraw: Alice, who has a request out that Bob holds and Dave-pointers to 5 persons or more, takes it back.

Alice asks only while she has fewer than 5 (Mesh Links:1), so she takes the request back when she would no longer make it.
Then no request is held for good while the machines are up. The argument, once every one-way Dave-pointer is dropped:

- If Alice has 5 Dave-pointers or more, she withdraws. So let her have fewer than 5.
- If Bob has a Dave-link to her and the request was passed to him, he returns it.
- If Bob has a Dave-link to her and holds it as she made it, he passes it to another partner. If he has none, he declines.
- If Bob has no Dave-link to her and fewer than 6 Dave-pointers, he grants.
- If he has 6 or more and the request was passed to him, he returns it.
- If he has 6 or more and holds it as she made it, he has at least 5 partners. She has fewer than 5 Dave-pointers, so one of the partners has none to her, and Bob passes the request to them.

We ran gff_mesh with this change, with 100,000 persons, two graphs, two seeds and a full turnover by Unfollow.
Links per follower, depth and connection are as before, within the spread of the two seeds.

## The two questions marked in the paper

1. **Do persons who do not follow keep the two acts that add a Dave-pointer?** GFF recommends yes. In Mesh Feeds such a pointer carries no item, since Mesh Delivery delivers only to a partner, so Drop takes nothing from them.
2. **Is a friend of the author with no link a third known gap?** No, with correction 1.

With correction 2 the first known gap of Section 4.5 is closed.
The second gap, a follower with no link, stays open.

## Next

- Yuval takes the two corrections, or writes others, and revises the paper to match.
- play_withdraw stops at Follow, so a new play must show Withdraw.
- The fifteen sGLP runs of Section 5 are to be made again on the corrected text, once and not before it.
- Then GFF checks the text again, and it goes to Udi through a Cowork session.
