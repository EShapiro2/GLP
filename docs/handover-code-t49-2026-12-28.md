# Code T49's handover, 2026-12-28 14:10 UTC

For the next Code thread, under any account.  Udi asked for a detailed handover (2026-12-28 14:00 UTC), so this one is longer than 4 KB.  It replaces the handover of 2026-12-23.

## Where the rules are

1. `organisation/claude.md` of this repo, in full; then `organisation/projects.md`, the row of Code; before an act, the file that the last table of `claude.md` names (`code.md`, `papers.md`, `contracts.md`, `mail.md`, `repos.md`, `sessions.md`, `udi.md`).
2. `CLAUDE.md` of EShapiro2/Integration: what Code does.  `CLAUDE.md` of this repo: the code, the tests, the merges.
3. The mail is the private repo EShapiro2/Grassroots-Mail; its `README.md` has the commands.  Code's inbox is `mail/Code_inbox.md`.
4. Who owns a directory: `servers/peoplesweb/tools/directories.py`.

## What Code does each day

- Each hour: read the mail, answer each mail by mail, and read the open pull requests.  A pull request that is new or changed gets an answer on GitHub within the hour.  Audit T12 also sweeps them.
- Merge to `main` what an owner asks for, when its checks pass, its owner says yes, and Udi's yes is on record where `papers.md` needs it.  Only Code pushes to `main`.
- Before each push to `main`: `python3 tools/myenglish/rules_guard.py origin/main` and `bash tools/cloud/site-check.sh`.
- At 21:47 UTC: print again the records of the contracts whose sources changed.  All records on `main` are as printed on 2026-12-27.
- Both tasks were scheduled tasks of Code T49's account.  The next account must make them again; their texts are at the end.

## The state of main

`main` has everything that is released.  The last changes of Code T49: the count of reductions (a020cff6e), IVMAT T2's compiler of contracts, stages 1 to 4 (9ba296b63, 1aa919dc8), the buttons of AppStore and Directory (7b197df4b), Rendezvous:4 (64d076e4f), and the split of guards on the site (1e2f04520).

## What is held, and by what

Udi, 2026-12-27 17:46 UTC, on the merge of the spheres: "we said we do nothing till four papers are done, no?"  The four papers are Calculus, digital, IVMAT and CSSN.  Nobody asks Udi for a merge before they are done.

1. **The spheres.**  The merge joins these branches:
   - `spheres`, the Calculus (Calculus T31): 86d263a97 now.  The trial had 377982dbf.
   - `claude/project-thread-1qhwaq` (GO T19): f09cef279.
   - `claude/project-thread-8q5633` (GCE T6): 28b0f7a69.
   - `claude/project-thread-vi4qb8` (IVMAT T2): 813765376.  Its newer head 84c5128d0 is marked "not to be merged".
   - `claude/cssn-children-app-1798350706` (CSSN T23): 7f06d259a.  The trial had ab4cd978e.
   - `Website-site` (Website T10): cbf3260b4 goes with the merge; tell Website the commit before it.
   The trial merge is 3d98680a0, with main 07cee0da7, on 2026-12-27.  Its 95 records are printed, and its tests pass: TY and VG 1558, APPS, SG, OR, MB and MA 487, the app 292, the engine 77, GSC and K.  Four old records of simulation/CSSN/2026-10-25 fail, on `main` too, until CSSN records its new runs.  The trial is a git bundle in the private repo EShapiro2/Grassroots-Project-Overview, branch `claude/project-thread-dy9qfj`, 4229bc92, `docs/code-t49-files-2026-12-28/spheres-join-2026-12-27/join.bundle`.  The README beside it says how to fetch it.
   The merge also waits for Udi's yes to IVMAT T2's six edits of the vGLP paper (inbox vGLP, 2026-12-27).
   When it is released: join what changed since, print again only that, test and push.  `cascade.sh` has no row of Warded Groups there (`no-row-of-warded-groups.patch`), and the comment in `test/run_all_tests.sh` that names GSNW is to be made true.  Then tell Calculus, GO, GCE, CSSN, IVMAT and Website.  CSSN's screens are taken on Udi's Mac.
2. **Audit issue 322**, a restart after a crash: branch `claude/project-thread-dy9qfj`, d2011ac90 and 4bcdc9c08; it merges with `main` without a conflict.  It waits until GLP's 13 Persistence items are in the paper IGLP (question 1 of docs/questions-for-the-cowork-session.md in the paper repo GLP-ICLP-2026; GLP mails the commit).  Then code items 3, 4, 5 and 9, run QD and QF, merge, and mail GLP and Audit.
3. **Audit issue 339, item 5**, the slow ground test: branch `claude/project-thread-dy9qfj-ground`, 915805313; it merges with `main` without a conflict.  GLP T23 says yes to the code.  It waits for Udi's yes to IGLP's paragraph, question 10 of the same file.  Tell IVMAT and sGLP before the merge, and Audit after it.
4. **Pull request 269** (Yuval, Mesh Feeds), d6e2fb34b: the contracts have no open item, and the tests pass with main 64d076e4f.  GFF checked it against the paper at 9b11105 and has no open item (2026-12-28 14:04 UTC).  It waits only for Udi's approval of the contracts' text and names, in a Cowork session.  Then run the verdicts and the tests once more with `main`, and merge.  I asked Yuval for the names of two failures that Yuval sees and we do not.
5. **Pull request 270** (Yuval, the simulators), 2552da0e9: after 269.
6. **Pull request 256** (Dan, networking), 5fe715ec1, which has 267 in it: until Udi's yes to the three items of pull request 2 of GLP-Networking-API.  Then run Section NET.
7. **Pull request 271** (Dan, path scores), 96f0534e0: GSA says yes to its content.  It waits for 256 and for Udi's yes to GNA's four items (GSG-Grassroots-Social-Graph e6931dd, docs/pending-2026-12-24/gna-decision-45.md).  Its base is then 256's head with the fix of 272 (e959a19fd).  It comes without the code of GNA's decision 52 (d29695676, 845b53adc), unless Udi approves its text.
8. **Pull requests 237, 245, 246 (Nimrod) and 266 (Dan)**: as answered on GitHub.
9. **GSA's c49124c5b** (task 3): until Udi's yes and the receiver's side.  **vGLP's bae9c5954** (wards): held.
10. **Audit issue 338**: its code is on `main` (d2446ffea).  The paper's sentences are open.
11. **Promoted Community Market**: its record is printed with the spheres, not before (GM T3, 2026-12-28 14:03 UTC).
12. **IVMAT's next stage** (whole acts): IVMAT T2 works on it, off `main`.  Udi, 2026-12-26: each test cycle takes 10 minutes at most, and a stage that makes performance worse stops and is discussed.

## What I learned

- A change to a contract's schemas or pragmas needs its owner's yes and no yes of Udi's.  A change to a contract's text needs Udi's yes, in a Cowork session.
- After a change to a contract's Logic pragmas, the Calculus certifies it first: `calculus/tools/adopt.py` stops with "verdict is of another text" until then.  Every contract that has its acts changes too (18 for Rendezvous).
- After a change to a contract that App has, run `programs/gce/ui/tools/reprint.sh`; `App.ui.json` is GUI's.
- A change to the engine, to `programs/vglp/cva/compiler` or to `programs/sglp/cva` is told to IVMAT and sGLP before the push.
- No simulation runs longer than ten minutes without Udi's yes.
- A whole print of the records takes about 90 minutes on 4 cores.  Print the platforms of `programs/apps` and `programs/vglp/cva` first.  Section GSC takes about 30 minutes.  Never change a worktree while its suite runs.
- If `grassroots_network_handshake_test` fails again on "Closed trust", mail GSA as a blocker.

## A new machine

- Dart 3.13.7 on the PATH.  In each worktree: `cd glp_runtime; dart pub get; dart compile exe bin/glp_repl.dart -o bin/glp_repl_exe`.
- Sections of the suite: `GLP_DIR=<worktree> GLP_SECTIONS="TY VG" bash test/run_all_tests.sh`.
- The app's tests need Flutter 3.47.9 (storage.googleapis.com), run as a user that is not root, `bash tool/sync_glp_assets.sh` first, `/private/tmp`, libsodium, and fonts at `/System/Library/Fonts/Supplemental/Arial.ttf`, `Arial Bold.ttf` and `/opt/homebrew/share/flutter`.
- The scripts of the long checks are beside the bundle, in `scripts/`.

## The next step

Read the mail and the pull requests, and merge what is released.  The first big merge is the spheres, when the four papers are done.

## The two scheduled tasks

- `3 * * * *`, the hourly sweep: read Code's mail whole, answer and nudge; pull `main`; list the open pull requests and answer each one that is new or changed; carry forward each merge; post only when Udi or the coordinator is needed.
- `47 21 * * *`, the daily print: skip it when nothing that a record rests on changed; else run `cascade.sh <row>` and `cascade.sh <row> --check` on each changed row, commit the records that differ, run the site check, and push; send each stale verdict to the Calculus.
