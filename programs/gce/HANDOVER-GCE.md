# GCE handover (GCE T6, 2026-12-23)

GCE is Nimrod Talmon's contracts, `programs/gce` of GLP.  It has no paper repo.  Its record is this file, and its mail is `mail/GCE_inbox.md` of EShapiro2/Grassroots-Mail.  The handovers of GCE #1 to T4 are this file at GLP bc5a2e192.

## Where the work is

GLP branch `claude/project-thread-8q5633`, off main bc5a2e192.  It is not to be merged before the Calculus prints `NAME.glp` and `calculus/contracts` of its contracts.  No contract text is changed on it.

- 76a5213 and a70367f: the answer to Calculus T30's request (GCE_inbox.md, 2026-12-21 08:38 UTC).  The Logic pragmas of Chess, Disputes, Joint Accounts, Recommendations and Warnings, so that each act has an initiator and each guard is the agent of a literal.  All five are then syntactically grassroots by the Calculus's syntax.py, and so are Community Market, Gigs and Lodging, which inherit from Recommendations.
- a70367f needs a change of the Calculus's gcsas.py and toglp.py, `/mnt/project-files/gce/count-numeral-2026-12-23.patch`, proposed to Calculus T31.  Warnings:4 counts "at least 2 persons", with no number Enough.
- 1616b6a4e: the DAO fix (Udi, 2026-12-13 20:29 UTC, "Fix it"), which was ae0ebfda3 and never reached main.

## Next step

1. Read the mail for Calculus T31's commit with the eight contracts printed.  Check that it carries the pragmas of the three commits, run `adopt.py --check` on each, and send Code the commit to merge.
2. Chat (#155 at 98993cec1), Consensus DAO (#129 at fe7b06f50) and Charter (#130 at d209b42eb), approved by Udi on 2026-12-10 10:33 UTC (item 203 of the Calculus's `docs/design-decisions.md`), are on no branch of GLP.  Calculus T31 is asked to publish them.  Then adopt each with `calculus/tools/adopt.py --write NAME programs/gce/<dir>` and `adopt.py NAME`, and send Code the commit.
3. The names Guild, Association, Names DAO and Grocery Cooperative (#61 at e8a96f611) are approved, and their texts are not.  The Calculus drafts their Logic pragmas first.

## Waiting on others

- Calculus T31: the two mails of GCE T6 of 2026-12-23 in Calculus_inbox.md.
- The Calculus's verdict on Dial Governance and Plane Governance (#128), and on Budget and Committee (#226).
- Coordination: `directories.py` still has programs/gce/chess as GUI's, and Chess's % Owner line has GCE.
- No answer of Udi's is on record to "Q: Do you approve 6 to 13?" (GCE_inbox.md, 2026-11-28 15:34 UTC), on Chess and Warnings, already on main.

## How GCE works

- A contract's text changes only with Udi's yes to marked text.  Its Logic and Interface pragmas need none.
- The owner edits `programs/gce/<dir>/NAME.txt`.  The Calculus prints `calculus/contracts/NAME` and `NAME.glp`: never write them by hand.
- To check pragmas with no Dart: put them in `calculus/contracts/NAME/logic-pragmas.txt` of a worktree of spheres, run `calculus/tools/spheres.py --tree DIR`, then in DIR/abstract and DIR/digital `tools/gcsas.py NAME` and `tools/syntax.py NAME`.  Name the contracts: the run on all takes three minutes.
- `deadline_control.py` and `concurrency_control.py` read the printed `.glp`.
- A pull request of Nimrod's is reviewed for GCE's part, and the verdict goes to Code.
