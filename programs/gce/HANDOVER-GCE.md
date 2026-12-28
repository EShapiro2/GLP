# GCE handover (GCE T7, 2026-12-28 19:36 UTC)

GCE is Nimrod Talmon's contracts, `programs/gce` of EShapiro2/GLP.  It has no paper repo and no Cowork session.  Its record is this file, and its mail is `mail/GCE_inbox.md` of EShapiro2/Grassroots-Mail.  The rules are `organisation/claude.md` of GLP main.  The next thread is GCE T8.

## Where the work is

One unmerged branch of GLP, `claude/project-thread-1gjma6`.  It has the whole of GCE T6's, `claude/project-thread-8q5633` at b7951efd1.  It is for main only together with the branch `spheres` or after it.  It has twelve contracts, each NAME.txt and its printed NAME.glp:

1. Chess, Disputes, Joint Accounts, Recommendations, Warnings: Logic pragmas by which each act has an initiator (Calculus T30's request, GCE_inbox.md, 2026-12-21 08:38 UTC).  76a5213, a70367f, 14a957621.
2. DAO, Liquid DAO, Funded DAO: the DAO fix (Udi, 2026-12-13 20:29 UTC, "Fix it").  1616b6a4e.
3. Chat (#155), Consensus DAO (#129), Charter (#130): approved by Udi, 2026-12-10 10:33 UTC.  6aac4174a.
4. Chess and Library name parties, so that a child may take their acts (Udi, 2026-12-26 23:01 UTC, in Childhood #2; EShapiro2/Children fe8f1c6, items 22 and 23).  4e729ab8b, f2a091d7b.
5. Disputes:1, Funded DAO:2, Liquid DAO:2 and Warnings:1 to 3: the conditions of the new W7 in the Logic pragmas (Calculus record, item 331; Calculus T32, inbox Coordination, 2026-12-28 18:50 UTC).  d7d50c6ce and 89d9fed1a, as at spheres 155a19981.  A name that a condition binds has no field in the Interface pragmas, or `cascade.sh` refuses the line.

The Calculus has all twelve on `spheres`.  Code T49 joined spheres 377982dbf, this branch at 28b0f7a69 and others off main, printed the 95 records of `cascade/`, and its tests passed (GCE_inbox.md, 2026-12-27 13:09 UTC).

## Next step

0. The clauses Disputes:1 and Warnings:1 get the condition only after Udi's yes, which Maths #50 asks for (Calculus T32, inbox Coordination, 2026-12-28 18:57 UTC).  The marked clauses are at the end of `docs/marked-pragmas-2026-12-28-w7.md` of the Calculus repo.  At the merge `calculus/contracts` is printed from these files (Calculus T32, 2026-12-28 19:29 UTC).
1. Wait for `spheres` on main.  By that mail it goes there when Udi releases it and says yes to the six edits of the vGLP paper.  Code merges this branch with it.
2. Then run `calculus/tools/adopt.py --check NAME` on the twelve.  Since spheres 81df55d2e adopt.py also prints `origins_named`, so each NAME.glp here but the four of 5 lacks those lines: at spheres 86d263a97 they are the one difference.  If they are not on main, run `adopt.py NAME`, commit, and mail Code.

## Open

- Guild, Association, Names DAO, Grocery Cooperative (#61 at e8a96f611): Udi approved the names, not the texts.  The Calculus drafts their Logic pragmas first.
- The Calculus's verdict on Dial Governance and Plane Governance (#128), and on Budget and Committee (#226).
- Charter:1 Amend fails W7 by a count of votes, until the logic has a count (Calculus T31 agrees).
- No answer is on record to "Q: Do you approve 6 to 13?" (GCE_inbox.md, 2026-11-28 15:34 UTC).

## How GCE works

- A contract's text changes only with Udi's yes to marked text, which Udi gives in a Cowork session.  The last went through Childhood #2.  Logic and Interface pragmas need no yes.
- The owner edits `programs/gce/<dir>/NAME.txt`.  The Calculus prints `calculus/contracts/NAME`, and then `adopt.py NAME` prints `NAME.glp`: never write them by hand.  Code prints `cascade/`.
- To check pragmas: in a worktree of `spheres` put them in `calculus/contracts/NAME/logic-pragmas.txt`, run `calculus/tools/spheres.py --tree DIR`, then in DIR/abstract `tools/gcsas.py NAME` and `tools/syntax.py NAME`.  Name the contracts: the run on all is slow.
- `deadline_control.py` and `concurrency_control.py` read the printed `.glp`.
- `programs/gce/ui` is GUI's.
- Nimrod's pull requests: review GCE's part, and send Code the verdict.
- Dart 3.13.7 is at storage.googleapis.com/dart-archive.  With it, and `dart pub get` in glp_runtime, `cascade.sh name` and `toglp.py --check NAME` run in the container.
