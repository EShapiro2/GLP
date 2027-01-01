# Plays of the Mesh Feeds draft

Plays with scripted persons for the draft contract Mesh Feeds (`../Mesh-Feeds.txt`, the union of Mesh Following, Mesh Links, Mesh Settling, Mesh Leaving and Mesh Delivery), Yuval Lande's draft for GFF, Section 4 of the GFF paper.  They run its platform with a few persons whose every step is scripted, so that each act the platform takes on its own can be seen happening as the clauses say.  The draft is in none of `cascade.sh`'s tables, so the plays are run by hand.

## The files

| File | What it holds |
|---|---|
| `platform.sh` | prints `platform.vglp`, the canonical CVA platform of Mesh Feeds, from the contract's cascade (`../cascade-drafts.sh`).  The platform is printed, not committed (`.gitignore`); run `platform.sh` once before the plays, and again whenever a part of Mesh Feeds changes.  The directory compiles it to GLP when it loads |
| `miniapp.glp` | `programs/apps/gff/miniapp.glp`, the platform as a mini-app, with `to_person/2` typed by the dispatcher's channel in place of the open `Stream(_)` |
| `person.glp` | `programs/apps/gff/person.glp`, the scripted person, every step of every person given by the play |
| `plays.glp` | the plays, and the watchers that give a person the rest of their script once another person's machine state shows an atom |
| `self.glp` | the platform's types the modules name, as the platform prints them, the person's steps, and the exports |

A person logs the views it is drawn only while it has steps to take: one whose script has reached a tail the play has not given yet takes no draw until it is given.  So each atom a watcher waits for on a person's screen is one that person's own script waits for too.  A watcher takes a view for each of its wants in turn, so conditions that must hold at once, where the state may change no further, are one want, `all(Wants)`.

## Running

From the repository's root, once:

```bash
bash programs/gff/mesh-plays/platform.sh
```

Then from `glp_runtime/`:

```bash
printf '../programs/gff/mesh-plays\n:limit 300000000\nplay_unlink(A, B, D).\n:quit\n' | bin/glpc
```

The other plays the same way: `play_leave(A, B, C, D)`, `play_triangle(A, B, C, D)`, `play_withdraw(A, B, D, F1, F2, F3, F4, F5)`, `play_oneway(A, B, D)`, `play_friend_leaves(A, B, C, D)`, `play_author_friend_leaves(A, B, C, E, D)`, `play_comes_back(A, B, D)`, `play_held_no_friends(A, B, C, D)`, `play_held_oneway(A, B, D)`.  Each binds every person to the views it was drawn; the last view's machine state is the person's state when the play ends, and the run ends suspended, as GFF's own play does (`programs/apps/gff`).

## The plays

Dave is the author in each.  A person follows his feed only once they know him (Mesh Following:1, since 2026-12-28).  So each person who knows dave already introduces him, before they follow, to those who do not (Knowledge:3): alice does so in `play_unlink`, `play_triangle`, `play_withdraw`, `play_friend_leaves`, `play_author_friend_leaves` and `play_held_no_friends`, bob in `play_comes_back` and `play_held_oneway`, and in `play_leave` alice introduces dave to bob, and bob to carol.  In `play_oneway` both befriend dave.

**`play_unlink(A, B, D)`**, Unlink, and the author's friend who keeps her last link.  Alice meets and befriends dave, so she has a dave-pointer to him, and meets bob.  Bob follows dave's feed through alice (Mesh Following:1); he asks her and she grants it (Mesh Links:1, 2).  Alice follows through bob and asks him; bob, linked to her alone, declines and owes her an introduction (Mesh Settling:2).  Alice unfollows (Mesh Links:6): her pointer to dave and her link to bob are two dave-pointers, so neither Unlink nor Leave applies, and she keeps the link.  Bob unfollows with one dave-pointer, and Unlink ends the link (Mesh Leaving:2).

**`play_leave(A, B, C, D)`**, Leave where the leaver's partners are not linked.  Alice, dave's friend, does not follow.  Bob follows through alice and is granted; carol, who knows bob and, by his introduction, dave, follows through him and is granted; bob asks carol, who declines.  Bob unfollows: Leave ends his two links and links alice and carol (Mesh Leaving:1).  Carol asks alice: Decline as a friend of the author.  Dave posts an item: it reaches alice from him and carol from alice, and not bob.

**`play_triangle(A, B, C, D)`**, Leave where the leaver's partners are linked already.  Alice, bob and carol each know the other two; alice does not follow.  Bob and carol follow and the three come to be linked to each other.  Once every request has ended, bob unfollows: Leave ends his two links and forms none, and alice and carol stay linked.  Dave's item reaches alice and carol, not bob.

**`play_withdraw(A, B, D, F1, F2, F3, F4, F5)`**, Withdraw (Mesh Settling:1).  Alice and bob befriend dave, so each has a dave-pointer to him.  Alice meets bob and f1 to f5, follows through bob and asks him.  Bob proposes to grant her request, and the play delays his messages to her from that proposal on (`delay_grant`, on the conversation from bob to alice), as a slow network may.  Meanwhile f1 to f5 follow through alice and ask her, and she grants all five, reaching 6 dave-pointers.  Then bob's messages reach her: his Grant can no longer be taken, since she has 6 dave-pointers, and Withdraw is taken, since she has 5 or more.  Bob holds her request no longer, and there is no Dave-link between them.  The delay is needed because a request waits only where the asker fills up before the holder acts: without it bob grants her request at once.

**`play_oneway(A, B, D)`**, Ask to someone who knows the asker only one way (Mesh Links:1).  Alice and bob befriend dave; dave introduces bob to alice, so alice knows bob and bob does not know her.  Alice follows through bob; her Ask, which needs that they know each other, is taken only once they do, and bob grants it.  The screens show only the Ask taken, not a refused one.

**`play_friend_leaves(A, B, C, D)`**, a friend of the author leaving with two Dave-links (Mesh Leaving:1).  Alice befriends dave and knows bob and carol, who know her and, by her introduction, dave.  Bob and carol follow through alice, ask her and are granted.  Alice follows through bob and asks bob and carol, each linked to her alone, who decline.  Alice unfollows and keeps both links, being a friend of the author with no Dave-link to a third person, and dave's item reaches bob and carol from her.

**`play_author_friend_leaves(A, B, C, E, D)`**, Leave as a friend of the author (Mesh Leaving:1).  Alice befriends dave and knows bob, carol and erin, who know her alone and, by her introduction, dave.  The three follow through alice in turn, ask her and are granted.  Alice follows through bob and asks the three, each linked to her alone, who decline.  Alice unfollows, and Leave ends her links to bob and carol, links the two, and keeps erin: alice's state holds `linked_kept(carol, bob, erin, dave)` and erin's `kept(alice, dave)`.  Dave's item reaches alice from him and erin from alice.  It does not reach bob and carol, who still follow: their one way to dave was through alice, and each has asked everyone they know with a dave-pointer.

**`play_comes_back(A, B, D)`**, a follower who leaves and comes back (Mesh Links:6).  Bob befriends dave and does not follow; alice, who knows bob and, by his introduction, dave, follows through him, asks him and is granted.  She unfollows, and Unlink ends her link.  She follows again: her Unfollow forgot whom she had asked, so she asks bob again and is granted, and dave's item reaches her through bob.

**`play_held_no_friends(A, B, C, D)`**, a request that was held for good before the revision of 2026-12-27 (GFF's review of 2026-12-21).  Alice and carol are dave's friends; bob, their friend, not following, adds dave-pointers to alice and carol, and alice follows through him and asks him.  Bob drops both pointers (Mesh Links:7) and grants her request, and dave's item reaches him.  If bob drops them before alice follows, her Follow is refused and the play stops there.

**`play_held_oneway(A, B, D)`**, the other request that was held for good (GFF's review of 2026-12-21).  Bob is dave's friend; alice befriends bob and, not following, adds a dave-pointer to him (Labelled Overlay:1).  She follows through bob and asks him.  Alice drops her pointer to bob, who has none to her (Mesh Links:7), bob grants her request, and dave's item reaches her from him.

In these two plays the holder is not full, so neither is the first known gap of Section 4.5 of the GFF paper, a request held by a full holder.  They are the tests of the revision of 2026-12-27, with the four cases of GFF's clause check (GLP commit 92aed1fbb, `docs/reviews/gff-pr-269-clauses-2026-12-26.md`).

A follower who has left keeps the introductions she owes: bob's final state in `play_unlink` still holds `owes(alice, dave)` after he has left, and no clause ends an `owes` atom but the pass that gives the introduction.  Unfollow ends her `asked_link` atoms (Mesh Links:6), so none is left in the final states of those who have left.

## Runs

Later on 2026-12-29, `play_author_friend_leaves` was added and ended in the state described above, on the platform of the contracts in GFF T11's wording, which is the same as before it.  No play shows Leave linked partners as a friend of the author.

On 2026-12-29, on the same platform as the runs below, with `play_withdraw` written again so that it reaches Withdraw, all nine plays ended in the state described above.

Later on 2026-12-28, on the platform of the contracts with GFF T11's corrections (Follow only of an author one knows, Mesh Following:1; the record of Drop at the person dropped, Mesh Links:7; a record at the person kept, Mesh Leaving:1), and with the introductions above, the eight plays ended in the state described above, and `play_withdraw` stopped at alice's Follow.

On 2026-12-28, on the platform of the contracts with GFF's two corrections (Withdraw at 5 Dave-pointers, Mesh Settling:1; a friend of the author takes Leave only while she keeps a Dave-link to a third person, Mesh Leaving:1), the same eight plays ended in the state described above, and `play_withdraw` stopped at alice's Follow.  No play has a friend of the author with three Dave-links, so none shows her Leave or its record.

On 2026-12-27, on the platform of the revised contracts, eight plays ended in the state described above, and `play_withdraw` stopped at alice's Follow.  On 2026-12-21, on the platform before the revision, all nine ended as described then.
