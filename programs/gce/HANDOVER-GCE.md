# GCE handover (GCE T6, 2026-12-23)

GCE is Nimrod Talmon's contracts, `programs/gce` of GLP.  It has no paper repo.  Its record is this file, and its mail is `mail/GCE_inbox.md` of EShapiro2/Grassroots-Mail.  The handovers of GCE #1 to T4 are this file at GLP bc5a2e192.

## Where the work is

GLP branch `claude/project-thread-8q5633`, off main bc5a2e192.  It is not to be merged before the Calculus prints `NAME.glp` and `calculus/contracts` of its contracts.  No contract text is changed on it.

- 76a5213 and a70367f: the answer to Calculus T30's request (GCE_inbox.md, 2026-12-21 08:38 UTC).  The Logic pragmas of Chess, Disputes, Joint Accounts, Recommendations and Warnings, so that each act has an initiator and each guard is the agent of a literal.  All five are then syntactically grassroots by the Calculus's syntax.py, and so are Community Market, Gigs and Lodging, which inherit from Recommendations.
- a70367f needs the change of the Calculus's gcsas.py and toglp.py that is on spheres at 8a179a9c1.  Warnings:4 counts "at least 2 persons", with no number Enough.
- 1616b6a4e: the DAO fix (Udi, 2026-12-13 20:29 UTC, "Fix it"), which was ae0ebfda3 and never reached main.

- 6aac4174a: Chat (#155), Consensus DAO (#129) and Charter (#130), approved by Udi on 2026-12-10 10:33 UTC, adopted in chat/, cdao/ and charter/, and DAO, Liquid DAO and Funded DAO printed again, by adopt.py from GLP spheres eb37ee9b4.  cascade.sh passes the six there.

The Calculus has all of this on GLP branch spheres, 8a179a9c1 and eb37ee9b4.
- 14a957621: Chess, Disputes, Joint Accounts, Recommendations and Warnings printed by adopt.py from spheres ece506db9.  cascade.sh passes the five there.
- 1df64b426: App.ui, App.style and App.ui.json with Permit, Reach and Withdraw in place of Present, at Code T49's request.  GUI T3 owns it and took it, with two words changed, in 6409d492e of claude/project-thread-uox32m, which Code merges in its place.  Where this branch and main differ in programs/gce/ui, main holds.

## Next step

1. When Calculus T31 mails that spheres is on main, run `adopt.py --check` on the eleven contracts of this branch and ask Code to merge it.  Udi, 2026-12-19 19:02 UTC, by Calculus T31's mail: not before all collaborators agree.
2. The names Guild, Association, Names DAO and Grocery Cooperative (#61 at e8a96f611) are approved, and their texts are not.  The Calculus drafts their Logic pragmas first.

## Waiting on others

- Udi, in Childhood #2 (CSSN_inbox.md, 2026-12-26): Chess and Library name parties, so that a child may take their acts (Childhood #2, 2026-12-26 22:09 UTC).  Marked text, question and Library's pragmas are in `/mnt/project-files/gce/`.  At the yes both change, Chess also by `/mnt/project-files/calculus/chess-parties-2026-12-26/chess-pragmas.patch`, and Calculus T31 prints them.
- Calculus T31: when spheres goes to main.
- The Calculus's verdict on Dial Governance and Plane Governance (#128), and on Budget and Committee (#226).
- Charter:1 Amend fails W7 by a count of votes.  It stays until the logic has a count.
- No answer is on record to "Q: Do you approve 6 to 13?" (GCE_inbox.md, 2026-11-28 15:34 UTC).

## How GCE works

- A contract's text changes only with Udi's yes to marked text.  Its Logic and Interface pragmas need none.
- The owner edits `programs/gce/<dir>/NAME.txt`.  The Calculus prints `calculus/contracts/NAME` and `NAME.glp`: never write them by hand.
- To check pragmas: put them in `calculus/contracts/NAME/logic-pragmas.txt` of a worktree of spheres, run `calculus/tools/spheres.py --tree DIR`, then in DIR/abstract and DIR/digital `tools/gcsas.py NAME` and `tools/syntax.py NAME`.  Name the contracts: the run on all takes three minutes.
- `deadline_control.py` and `concurrency_control.py` read the printed `.glp`.
- A pull request of Nimrod's is reviewed for GCE's part, and the verdict goes to Code.
- Dart 3.13.7 is at storage.googleapis.com/dart-archive, which the container reaches.  With it, and `dart pub get` in glp_runtime, `cascade.sh NAME` and `toglp.py --check NAME` run here.
