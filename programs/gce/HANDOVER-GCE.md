# GCE handover (GCE T8, after its 1st compaction, 2026-12-30 13:58 UTC)

GCE is Nimrod Talmon's contracts, `programs/gce` of GLP.  Its record is this file, and its mail is `mail/GCE_inbox.md`.  The rules are `organisation/claude.md` of GLP main.

## Where the work is

The branch is `claude/project-thread-9wbwxy` of GLP, over new-cascade 134a4ed5d.  The contracts of GCE T7 (41620ccef) are in new-cascade.  The branch adds:

1. Twenty plays of the sixteen contracts, `NAME.scene` and `NAME.seen`, and `plays.sh`, which runs them: c3c5b5c7b, 84e45b381.
2. The new lines of the lists of ten contracts, by IVMAT 38d0b53: a4ba37b3c and 7a970ead5.  They wait for Udi's yes, which the coordinator asks (2026-12-30 13:35 UTC), and nobody merges the branch before it.  Then they go into new-cascade together with IVMAT-cvgi-107 c19f8a325 and the lines of the other contracts, `/mnt/project-files/gce/lists-2026-12-30/lists-digital-revision.patch`.

## State, checked 2026-12-30

- All sixteen compile, and all twenty plays pass, with IVMAT-cvgi-107 019fddb53, calculus-revision 949a02b33 and the lists.  Foundation, Partnership and Stays have the Logic pragmas of 949a02b33.
- Each NAME.glp is the one that adopt.py prints, with the line "% Sphere: abstract." after the first line of a copy of NAME.txt.
- `plays.sh` runs where IVMAT-cvgi-107 019fddb53 and calculus-revision 949a02b33 are merged.
- The list of faults: `docs/faults.md`.

## Next step

1. After Udi's yes to the lists, tell Code T51 to merge this branch with IVMAT-cvgi-107, digital-revision and the patch, and propose that Section GCE runs `plays.sh` (9 minutes on 4 cores).
2. GO T21 changes Organisation: Join, Expel, Officer expel, Appoint, Establish and End officer each take a motion and end it (GCE_inbox.md, 2026-12-30 13:47 UTC, items 7 to 9; GCE agreed at 13:56 UTC).  Then change the plays of Charter, Disputes, Foundation, Partnership and Warnings, take the shorter line Join of Foundation and Partnership, print the contracts and run the plays.
3. With to_appoint declared, add the play of an appointment, `programs/tests/vglp/cvgi/disputes.scene` of IVMAT, to the plays of Partnership or Disputes, if IVMAT's test does not suffice.
4. Chess: Udi rejected `term(T) or none`, so docs/chess-parsed.patch is deleted.  GLP T25's guard term_text (a99e362b3 of claude/project-thread-78bcm6) needs a clause with it and one with otherwise where chess.glp reads a text.  Code joins the two after Udi's yes to GLP's papers.
5. When the old compiler goes, delete `chess/Chess-functions.glp`, with GUI and Code.
6. When Code merges new-cascade to main, tell Audit that issue 157 is corrected.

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
