# GCE handover (GCE T8, after its 2nd compaction, 2026-12-30 14:44 UTC)

GCE is Nimrod Talmon's contracts, `programs/gce` of GLP.  Its record is this file, and its mail is `mail/GCE_inbox.md`.  The rules are `organisation/claude.md` of GLP main.

## Where the work is

The branch is `claude/project-thread-9wbwxy` of GLP, over new-cascade 134a4ed5d.  The contracts of GCE T7 (41620ccef) are in new-cascade.  The branch adds:

1. Twenty plays of the sixteen contracts, `NAME.scene` and `NAME.seen`, and `plays.sh`, which runs them: c3c5b5c7b, 84e45b381.
2. The new lines of the lists of ten contracts, by IVMAT 38d0b53: a4ba37b3c and 7a970ead5.  They wait for Udi's yes, which the coordinator asked at 13:44 UTC, and nobody merges the branch before it.  3. The change of Organisation by GO T21 (9aafc29ac): Join, Expel and Appoint take a decided motion and end it.  The plays of Disputes, Partnership and Warnings press Appoint with the motion.  Join of Foundation and Partnership has the shorter line, and six contracts are printed again.
4. `chess/Chess-functions.glp` with the guards that GLP T25's compiler asks for.

After Udi's yes the lists go into new-cascade together with IVMAT-cvgi-107 c19f8a325 and the lines of the other contracts, `/mnt/project-files/gce/lists-2026-12-30/lists-digital-revision.patch`.

## State, checked 2026-12-30 14:40 UTC

- All sixteen compile and all twenty plays pass with calculus-revision c0240647f, IVMAT-cvgi-107 9741787af, the lists, and GO's algorithms.patch (`/mnt/project-files/go/motions-2026-12-30/`), which IVMAT T4 has still to take.  Without the patch, Appoint, Join and Expel fail.
- Section GCE of the suite: 103 of 103 passed.
- Each NAME.glp is the one that adopt.py prints at calculus-new-cascade 61d054848, with the line "% Sphere: abstract." after the first line of a copy of NAME.txt.
- The list of faults: `docs/faults.md`.

## Next step

1. After Udi's yes to the lists, tell Code T51 to merge this branch with calculus-new-cascade, IVMAT-cvgi-107, digital-revision and the patch of the lists, and propose that Section GCE runs `plays.sh` (9 minutes on 4 cores).
2. `ui/pictures/chessboard.glp` is GUI's, and GLP T25's compiler (claude/project-thread-78bcm6) refuses six readers of its own part: offer, choices, pick_r, promoted.  GUI has the mail of 14:44 UTC, and no GUI thread runs.  Section GCE checks that its copy of the rules is Chess-functions.glp's: `ui/tools/rules.py` prints it.
3. Chess: `term(T) or none` is rejected.  GLP T25's guard term_text (a99e362b3) needs a clause with it and one with otherwise where chess.glp reads a text.  Code joins the two after Udi's yes to GLP's papers.
4. When the old compiler goes, delete `chess/Chess-functions.glp`, with GUI and Code.
5. When Code merges new-cascade to main, tell Audit that issue 157 is corrected.

## Open

- Marked for Udi, after the four papers: Disputes:1, `docs/marked-disputes.md`; Warnings:3, `docs/marked-warnings.md`.
- #246 (Chess on packages, Tic-Tac-Toe, Packages) waits for `made(x,g,m,b)` and "parties".
- #128 (Dial and Plane Governance) waits for Nimrod's new text.
- #61 (Guild, Association, Names DAO, Grocery Cooperative): the names are approved, and the texts are for Udi.  The pragmas are at b0a25c87 of the Calculus repo, `measure/calc28/lwg-logic-pragmas-2026-12-10.md`.
- #226 (Budget, Committee) waits for a count.
- "Do you approve 6 to 13?" (GCE_inbox.md, 2026-11-28 15:34 UTC) has no answer on record.

## How GCE works

- A clause changes only with Udi's yes to marked text.  Logic and Interface pragmas need no yes.
- The owner edits `programs/gce/<dir>/NAME.txt`, and adopt.py prints NAME.glp, never by hand.  `ui` is GUI's.
- Checks: `calculus/tools/spheres.py --tree DIR`, then `tools/gcsas.py` and `tools/syntax.py` in DIR/digital, with names as "Digital Funded DAO"; `plays.sh NAME`.
