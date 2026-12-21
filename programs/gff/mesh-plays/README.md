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

The other plays the same way: `play_leave(A, B, C, D)`, `play_triangle(A, B, C, D)`, `play_withdraw(A, B, C, D, F1, F2, F3, F4, F5)`, `play_oneway(A, B, D)`, `play_friend_leaves(A, B, C, D)`, `play_comes_back(A, B, D)`, `play_held_no_friends(A, B, C, D)`, `play_held_oneway(A, B, D)`.  Each binds every person to the views it was drawn; the last view's machine state is the person's state when the play ends, and the run ends suspended, as GFF's own play does (`programs/apps/gff`).

## The plays

Dave is the author in each.

**`play_unlink(A, B, D)`**, Unlink, and the author's friend who keeps her last link.  Alice meets and befriends dave, so she has a dave-pointer to him, and meets bob.  Bob follows dave's feed through alice (Mesh Following:1); he asks her and she grants it (Mesh Links:1, 2).  Alice follows through bob and asks him; bob, linked to her alone, declines and owes her an introduction (Mesh Settling:2).  Alice unfollows (Mesh Links:6): her pointer to dave and her link to bob are two dave-pointers, so neither Unlink nor Leave applies, and she keeps the link.  Bob unfollows with one dave-pointer, and Unlink ends the link (Mesh Leaving:2).

**`play_leave(A, B, C, D)`**, Leave where the leaver's partners are not linked.  Alice, dave's friend, does not follow.  Bob follows through alice and is granted; carol, who knows only bob, follows through him and is granted; bob asks carol, who declines.  Bob unfollows: Leave ends his two links and links alice and carol (Mesh Leaving:1).  Carol asks alice: Decline as a friend of the author.  Dave posts an item: it reaches alice from him and carol from alice, and not bob.

**`play_triangle(A, B, C, D)`**, Leave where the leaver's partners are linked already.  Alice, bob and carol each know the other two; alice does not follow.  Bob and carol follow and the three come to be linked to each other.  Once every request has ended, bob unfollows: Leave ends his two links and forms none, and alice and carol stay linked.  Dave's item reaches alice and carol, not bob.

**`play_withdraw(A, B, C, D, F1, F2, F3, F4, F5)`**, Withdraw (Mesh Settling:1).  Alice and carol befriend dave.  Bob befriends alice and carol and, not following, adds a dave-pointer to each (Labelled Overlay:1, which Mesh Following:3 leaves to one who does not follow).  Alice meets f1 to f5, follows through bob and asks him.  Bob holds her request and can take no act on it: he has a dave-pointer to her, so he cannot grant or splice; he has no Dave-link to her and fewer than 6 dave-pointers, so he cannot pass; and he has dave-pointers to two persons and is no friend of dave's, so he cannot decline.  F1 to f5 follow through alice and ask her, and she grants all five, reaching 6 dave-pointers.  Then Withdraw: alice takes her request back, and bob holds it no longer.

**`play_oneway(A, B, D)`**, Ask to someone who knows the asker only one way (Mesh Links:1).  Alice and bob befriend dave; dave introduces bob to alice, so alice knows bob and bob does not know her.  Alice follows through bob; her Ask, which needs that they know each other, is taken only once they do, and bob grants it.  The screens show only the Ask taken, not a refused one.

**`play_friend_leaves(A, B, C, D)`**, a friend of the author leaving with two Dave-links (Mesh Leaving:1).  Alice befriends dave and knows bob and carol, who know only her.  Bob and carol follow through alice, ask her and are granted.  Alice follows through bob and asks bob and carol, each linked to her alone, who decline.  Alice unfollows and keeps both links, being a friend of the author with fewer than 3, and dave's item reaches bob and carol from her.

**`play_comes_back(A, B, D)`**, a follower who leaves and comes back (Mesh Links:6).  Bob befriends dave and does not follow; alice, who knows only bob, follows through him, asks him and is granted.  She unfollows, and Unlink ends her link.  She follows again: her Unfollow forgot whom she had asked, so she asks bob again and is granted, and dave's item reaches her through bob.

**`play_held_no_friends(A, B, C, D)`**, a request held for good (GFF's review of 2026-12-21).  `play_withdraw` without f1 to f5: bob, not following, has dave-pointers to alice and carol, and alice asks him.  Bob can take no act on her request, and alice can withdraw it only once she has 6 dave-pointers, which never come.  The play ends with the request held (`link_request(alice, dave, 0)` in bob's state, `asking(bob, dave)` in alice's).

**`play_held_oneway(A, B, D)`**, a request held for good (GFF's review of 2026-12-21).  Bob is dave's friend; alice befriends bob and, not following, adds a dave-pointer to him (Labelled Overlay:1).  She follows through bob and asks him.  Bob has no dave-pointer to her, so he can neither decline, pass nor return it, and her pointer to him keeps Grant from being taken; nor can she withdraw it.  The play ends with the request held, and alice has no item of dave's.

These two plays show what Mesh Settling does not yet settle: a request with no act that can take it, one of the two known gaps of Section 4.5 of the GFF paper.  They are kept as tests of the revision of Mesh Links and Mesh Settling that will close it.

A follower who has left keeps the introductions she owes: bob's final state in `play_unlink` still holds `owes(alice, dave)` after he has left, and no clause ends an `owes` atom but the pass that gives the introduction.  Unfollow ends her `asked_link` atoms (Mesh Links:6), so none is left in the final states of those who have left.

## Runs

On 2026-12-21, on the platform `platform.sh` prints from the contracts beside this directory, every play ended in the state described above; the two plays of a held request were added and run the same day.
