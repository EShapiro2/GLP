# GCE handover (GCE T8, after its 1st compaction, 2026-12-30 13:38 UTC)

GCE is Nimrod Talmon's contracts, `programs/gce` of GLP.  Its record is this file, and its mail is `mail/GCE_inbox.md`.  The rules are `organisation/claude.md` of GLP main.

## Where the work is

The branch is `claude/project-thread-9wbwxy` of GLP, over new-cascade 134a4ed5d.  The contracts of GCE T7 (41620ccef) are in new-cascade.  The branch adds:

1. Twenty plays of the sixteen contracts, `NAME.scene` and `NAME.seen`, and `plays.sh`, which runs them: c3c5b5c7b, 84e45b381.
2. The new lines of the lists of ten contracts, by IVMAT 38d0b53: a4ba37b3c and 7a970ead5.  They wait for Udi's yes, which the coordinator asks (2026-12-30 13:35 UTC), and nobody merges the branch before it.  Then they go into new-cascade together with IVMAT-cvgi-107 c19f8a325 and the lines of the other contracts, `/mnt/project-files/gce/lists-2026-12-30/lists-digital-revision.patch`.

## State, checked 2026-12-30

- All sixteen are syntactically grassroots in both spheres, by calculus-revision 6c75734ac.
- All sixteen compile, and all twenty plays pass, with IVMAT-cvgi-107 c19f8a325, calculus-revision 6f0e3a756, the lists, and the two lines below.
- Each NAME.glp is the one that adopt.py prints, with the line "% Sphere: abstract." after the first line of a copy of NAME.txt.  Funded-DAO.glp is the exception: item 1 of the next step.
- `plays.sh` waits for two lines of others: `C="${SCENES:-$R/programs/tests/vglp/cvgi}"` in IVMAT's app_test.sh, and `(?![A-Za-z])` in `possibly()` of the Calculus's gcsas.py, for Funded DAO.
- The list of faults: `docs/faults.md`, 23 to 27 are new.

## Next step

1. When the Calculus has mended `possibly()`, print Funded-DAO.glp again and commit it.
2. When both lines are in new-cascade, merge it, run `plays.sh`, and propose to Code that Section GCE runs it.
3. When a motion can appoint, admit and expel (fault 24), add the play `/mnt/project-files/gce/motions-2026-12-30/Disputes.scene`.
4. When Udi has answered on "Stays inherits from Coins and Time." (fault 26), take the line, print Stays again and run its plays.
5. Chess: Udi rejected `term(T) or none`, so docs/chess-parsed.patch is deleted.  GLP T25's guard term_text (a99e362b3 of claude/project-thread-78bcm6) needs a clause with it and one with otherwise where chess.glp reads a text.  Code joins the two after Udi's yes to GLP's papers.
6. When the old compiler goes, delete `chess/Chess-functions.glp`, with GUI and Code.
7. When Code merges new-cascade to main, tell Audit that issue 157 is corrected.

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
