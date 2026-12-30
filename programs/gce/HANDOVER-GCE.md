# GCE handover (GCE T8, after its 2nd compaction, 2026-12-30 18:05 UTC)

GCE is Nimrod Talmon's contracts, `programs/gce` of GLP.  Its record is this file, and its mail is `mail/GCE_inbox.md`.  The rules are `organisation/claude.md` of GLP main.

## Where the work is

The branch is `claude/project-thread-9wbwxy` of GLP, over new-cascade 134a4ed5d.  The contracts of GCE T7 (41620ccef) are in new-cascade.  The branch adds:

1. Twenty plays of the sixteen contracts, `NAME.scene` and `NAME.seen`, and `plays.sh`, which runs them: c3c5b5c7b, 84e45b381.
2. The new lines of the lists of ten contracts, by IVMAT 38d0b53: a4ba37b3c and 7a970ead5.  They wait for Udi's yes, which the coordinator asked at 13:44 UTC, and nobody merges the branch before it.
3. The change of Organisation by GO T21 (9aafc29ac): Join, Expel and Appoint take a decided motion and end it.  The plays of Disputes, Partnership and Warnings press Appoint with the motion.  Join of Foundation and Partnership has the shorter line, and six contracts are printed again.
4. `chess/Chess-functions.glp` with the guards that GLP T25's compiler asks for.  At a merge with claude/project-thread-78bcm6 take the file of 06f96b9a0 there: it is this one, and it reads a text by the guard term_text.
5. The condition "is a person" in the Logic pragmas of DAO, Joint Accounts, Stays and Recommendations, by the list of Calculus T33 of 17:25 UTC.  The patch for calculus/ is `/mnt/project-files/gce/persons-2026-12-30/persons-digital-revision.patch`, over 380b931c4, and Recommendations is GO T21's 196744691.

After Udi's yes the lists go into new-cascade together with IVMAT-cvgi-107 and the lines of the other contracts, `/mnt/project-files/gce/lists-2026-12-30/lists-digital-revision.patch`.

## State, checked 2026-12-30 18:05 UTC

- All sixteen compile and all twenty plays pass with IVMAT-cvgi-107 7e3139642, digital-revision 380b931c4 with the patch of the persons, and the patch of the lists.  The order of some lines changed with 7e3139642, and five files .seen follow it.
- Section GCE of the suite: 103 of 103 passed.
- Each NAME.glp is the one that adopt.py prints at calculus-new-cascade 8bc4e47c1 with the persons, with the line "% Sphere: abstract." after the first line of a copy of NAME.txt.
- The list of faults: `docs/faults.md`.

## Next step

1. After Udi's yes to the lists, tell Code T51 to merge this branch with calculus-new-cascade, IVMAT-cvgi-107, digital-revision and the patch of the lists, and propose that Section GCE runs `plays.sh` (9 minutes on 4 cores).
2. When the old compiler goes, delete `chess/Chess-functions.glp`, with GUI and Code.
3. When Code merges new-cascade to main, tell Audit that issue 157 is corrected.

## Open

- For Udi, sent to the coordinator at 18:05 UTC: the issuer of the coins in Funded DAO and Joint Accounts is a party, `/mnt/project-files/gce/persons-2026-12-30/party-for-udi.md`; the patch is beside it.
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
