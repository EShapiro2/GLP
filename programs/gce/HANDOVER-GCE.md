# GCE handover (GCE T8, 2026-12-31 13:18 UTC, after its 3rd compaction)

GCE is Nimrod Talmon's contracts, `programs/gce` of GLP.  Its record is this file, and its mail is `mail/GCE_inbox.md`.  The rules are `organisation/claude.md` of GLP main.

## Where the work is

The branch is `claude/project-thread-9wbwxy` of GLP, over new-cascade cc121eff6, which has all of it to fc53ea574.  It added:

1. Twenty plays of the sixteen contracts, `NAME.scene` and `NAME.seen`, and `plays.sh`, which runs them.
2. The new lines of the lists of ten contracts, as the Calculus has them since 1598c1f2e.  Pragmas need no yes of Udi, so the coordinator withdrew the question (2026-12-30 18:18 UTC).
3. The motions of Organisation (GO T21, 9aafc29ac): Join, Expel and Appoint take a decided motion and end it.
4. The condition "is a person" in DAO, Joint Accounts, Stays and Recommendations.  In Funded DAO and Joint Accounts the issuer of the coins is a party, by the coordinator, who reports it to Udi.
5. `chess/Chess-functions.glp` with the guards that GLP T25's compiler asks for.  At a merge with claude/project-thread-78bcm6 or code/readers take its file and `ui/pictures/chessboard.glp` of 06f96b9a0.
6. Library: Lend requires the current date of Alice only (Calculus T33, 2026-12-31 09:51 UTC, c9cff27f3).

7. `after/5` in `programs/vglp/cva/algorithms/chess.glp`, IVMAT's directory: the position after a move that a person picks on the board (Code T51, 2026-12-31 12:41 UTC), cea61617d.  vGLP T43 calls it for the field of Move and of Drawing move.

## State, checked 2026-12-31 13:18 UTC

- All twenty plays pass in a trial tree: Calculus T33's 43a13457a, with `programs/vglp`, `glp_runtime`, `programs/tests` and `programs/self.glp` of IVMAT T4's d0dcacd8c, which has the app of the new Time, and `programs/gce` and chess.glp of this branch.
- On new-cascade cc121eff6 they fail: it has the new Time of the Calculus and the app of the old one.  Code T51 is asked to merge 43a13457a and d0dcacd8c with this branch.
- Liquid DAO:1 has one act, Delegate: Delegate own and Delegate to the steward are gone, since by them a steward could delegate to herself (Calculus T33, 2026-12-31 13:05 UTC).
- Section GCE of the suite: 103 of 103 passed.
- Each NAME.glp is the one that adopt.py prints, with the line "% Sphere: abstract." after the first line of a copy of NAME.txt.
- The list of faults: `docs/faults.md`.

## Next step

1. When the three branches are in new-cascade, run the plays there.  Code T51 has the proposal that Section GCE runs `plays.sh` (9 minutes on 4 cores).
2. After 5 January: three acts of DAO, and those left of four of Liquid DAO, are cases of another act of the same contract, and go, each with its button and its line of persons.txt (Calculus T33, 2026-12-31 08:24 UTC, item 5).
3. When the old compiler goes, delete `chess/Chess-functions.glp`, with GUI and Code.
4. When Code merges new-cascade to main, tell Audit that issue 157 is corrected.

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
