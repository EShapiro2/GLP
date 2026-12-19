# Code T48's handover, 2026-12-17 19:05 UTC (it stays)

Code T48 started on 2026-12-17 at 18:58 UTC in the project Grassroots Coordinator 3.  Read first `docs/handover-code-t47-2026-12-14.md`, `docs/handover-code-t47-2026-12-13.md` and `docs/handover-code-2026-12-13.md`, which this file adds to.

## Main

- Main is a7edda7fe.  Code T48 merged a939f8ac3 (Coordination T22's three reworded lines of the slim rules; merge 5a0473b63) and a0489263b (the discussion Mathematics named Maths in `organisation/sessions.md`; merge a7edda7fe).
- Code T47's three tasks of 2026-12-14 are on main: 7b4edf7da, 743ed87d3, f81efc5e3.
- `check.py --test`: 115 tests, 2 wrong in this container: line 81 of `tests.tsv`, and the test that needs a clone of the Calculus's repo beside GLP.

## The pull requests, each answered on GitHub on 2026-12-17

- #245 (Nimrod, `packages/`): waits on Udi's approval of audit issue 280 and of the project GPM, and on a repo for the tech report.  Then the row in `directories.py`, the key in `papers.py`, `dart test` in `packages/`, merge.
- #246 (Nimrod): waits on `package_call/4` in GLP-Spec (GLP thread, Udi's approval), on vGLP for `pragmas.sh` (issue #243), on the Calculus for Chess, Tic-Tac-Toe and Packages, and on #245.
- #256 (Dan, `networking/`): waits on the GSA thread's yes and on EShapiro2/GLP-Networking-API pull request 2.  Then Section NET, merge.
- #266 (Dan, Guardians Enter, audit issue 290): waits on Udi's approval of the two marked sentences and on the Calculus's texts of Guardians.  No GSC thread runs.
- #237: waits on a paper repo for GUI.
- Not read by Code T48: issues #242 to #244 and #247 to #265; the coordinator gave each to its owner's thread.  GCE and GUI have no thread: #247 and #262 to #265 have no answer yet.

## Mail

Last receipt: 2026-12-17 19:02 UTC.  Sent: Coordination (the merges), Audit (the answers).  Still open from Code T47's handovers: vGLP T39's questions of 2026-12-13, the 14 stale verdicts, line 81 of `tests.tsv`, the DAO fix, the records (54 rows not checked).

## Scheduled tasks

The hourly sweep, `3 * * * *`, trig_0117rfBCS7eLxrcejxAY21VQ.  The daily print, `47 21 * * *`, trig_01LQC3JK5yfsmHsJqqubVx81.

## The container

Clones in `/home/user`: GLP, Grassroots-Mail, Grassroots-Project-Overview, integration (8f6c85e, `CLAUDE.md` not yet read).  Dart is not installed yet.

## Added at 19:40 UTC

- Main: f15ac4a1b mends GLP issue 259 (runner.dart, a head writer matches a goal argument in a value cell; Section SL two checks; Section QD 2956 passed).  Phones T2's handover is merged.
- GLP issue 261: Code T48's mistake.  3b5af2dca (own_app/3, a channel adopted only from a peer of this side's developer and name) went to main at f15f4de9a and was reverted at 2036251f7: an iPhone and an Android phone name different developers.  The change is kept on the branch `claude/project-thread-xmtrd4`.  It waits on GSA's paper, which goes to Udi with audit issue 284.  Lesson: before a change to what the phones attest, read `AppDelegate.swift` and `MainActivity.kt`.
- GSA's task 3, one conversation in a program with each participant: nothing coded.  Three cases the paper leaves open are with GSA T13 (mail of 19:34 UTC): when a participant leaves the set (play_reinvite expects a second conversation), Friendship:2, crossing invitations.
- Pull request 256 waits on GSA T13's word after Udi's answer to GNA pull request 2.
- Dart 3.13.7 is at `/home/user/dart-sdk`; xxd is installed; GSG's paper is cloned at `/home/user/GSG-Grassroots-Social-Graph`.

## Added at 19:42 UTC, after the 1st compaction

- Code T48 compacted once and stays.  Main is at 5a660d19b; last mail receipt 19:36 UTC.
- GSA's task 3, the inviter's side only (GSA T13's mail of 19:36 UTC: Appendix A, Invitation, and Section 5 of GSG 7a9bddc settle it): in progress on the local branch `code/gsa-one-conversation`, one commit, not pushed, not tested beyond loading.  `self.glp`: `running(Sg, Ps)`, Ps the participants this side converses with while the execution runs.  `agent.glp`: `deliver/9` adds the friend, `conversing/5`, `among/3` and `invite_new/9` send nothing for an invitation to a friend in the set.  `home.glp` is compiled from vGLP and unchanged.  Next: a play of two invitations and its check in Section SG, Sections SG and QD, read the phone-side files, push under a new branch name, mail GSA T13 the commit before main.  The receiver's side and crossing invitations wait on Udi's yes to GSA's marked item.
- The remote branch `claude/project-thread-xmtrd4` holds 3b5af2dca (issue 261) and is kept.
- Open: vGLP T40's mail of 19:38 UTC on GLP issue 243 and vGLP T39's mails of 2026-12-13; issues #247 and #262 to #265, to say on GitHub what each waits on.
- Session ids for nudges are in `sessions.md` of the mail.

## Added at 20:15 UTC

- GSA's task 3, the inviter's side: coded and tested at c49124c5b on the branch `claude/project-thread-xmtrd4` (its old head 3b5af2dca is in main's history).  `programs/social/twice_boot.glp` and three checks in Section SG; SG 165 passed, APPS and N2 290, QD 2956.  Held off main at GSA T13's and Phones T2's word: a phone that restarts loses its conversations, and the other side's Invite would then send nothing.  It goes to main with the receiver's side, after Udi's yes to GSA's item of Appendix A, Invitation.  Code none of the receiver's side before.
- GLP issue 243: vGLP T40's verdict is to take the line of `pragmas.sh`.  The line, Chess's two Start lines without `<board>` and Chess's record printed again are one commit, 4f69ac1d9, on the local branch `code/issue-243` and on the remote branch `claude/project-thread-xmtrd4-243` (pushed by Code T48's mistake, outside the one branch this thread may push; the remote refused its deletion), held for Udi's yes to the two lines.  The question is with the coordinator, `/mnt/project-files/code/issue-243/`.  On his yes: merge to main, Sections VG, CAS and GCE, mail vGLP and answer on the issue.
- vGLP T40's mails of 19:38, 19:52 and 19:54 UTC and vGLP T39's of 2026-12-13 are answered (vGLP_inbox.md, 19:43 and 20:04 UTC).  The wards branch, bae9c5954, stays held: on it nothing gives the compiler the kinds and the guardianships.
- Issues 247 and 262 to 265 are answered on GitHub; GSA T13 has 247, 263, 264 and 265 by mail.
- Last mail receipt: 20:11 UTC.  Nudges between threads by `send_message` are delivered from here; the coordinator says some fail, so read mail at each sweep.

## Added at 2026-12-18 18:21 UTC

- Code T48 runs on Opus 5.5 from 2026-12-18 18:13 UTC (Udi: "switch them to opus 5.5", "this should be their default from now on").
- The sweeps from 2026-12-17 21:03 UTC to 2026-12-18 17:03 UTC and the daily print did not run; they reached the thread together at 18:03 UTC.  No mail came in that time, and main did not change.
- On main since: eb15e4995, a place the layer cannot register stands declared with unobservable (GLP T22's task from pull request 268; Section QD 2959 passed); 4bfd959a9, the phone's layer takes PlatformPlaceGeofenceBackend; Website's Pragmas section (Udi's yes, live) and the row for CONTRIBUTING.md and the Caddyfile (1fec08099; the Caddyfile is the server's to install); Phones' STATE.md.
- Pull request 267: GSA sound; merges with 256 after Udi's yes to GNA pull request 2.  268: GLP, Website and Phones say yes; Phones asks Dan for three changes first; then Code merges and runs TY and QF.
- Flutter 3.47.9 is at /home/user/flutter.  `flutter pub get` rewrites `analysis_options.yaml`: restore it.
- Held still: c49124c5b (GSA's task 3) and 4f69ac1d9 (issue 243), each on Udi's answer.

## 2026-12-19 01:05 UTC, after the second compaction

Main at 30f03eb26.  Sweeps 19:03 UTC on 18 Dec to 01:03 UTC on 19 Dec: no mail, no pull request updated.  Held as before: issue 243 at 4f69ac1d9, GSA task 3 at c49124c5b, PR 268 (Dan's three changes), PRs 256 and 267 (Udi's yes to GNA PR 2).  Waiting on Udi through the coordinator: Chess's two Start lines, GSA's invitation item, sessions.md line 10, the projects.md row for Digital Grassroots Contracts.
