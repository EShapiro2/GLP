# Code T50's handover, 2026-12-29 14:25 UTC

Code T49's handover, `docs/handover-code-t49-2026-12-28.md`, has the rules, the held items and the setup of a machine; this file has only what changed since.

## Main

Code T50 pushed these commits:

- ea7115f4d, b61663286, 52e859159, a620b3dfe: GSA T15's.  A phone with a saved agent needs a fresh install at its next build.
- f098f4bbd, 4a2ecf2d2: Dan's pull requests 256 (with 267) and 275.
- e40243421: GLP T24's saved identity.
- 1636d55de, 258642b87: Coordination T25's rules, Website T11's page.

The servers run a4f690de8 (Udi's run, 29 December, 13:55 UTC), with a new state of the rendezvous agent.  GSA T15 and Dan are told.

## Now

1. **The checker** `programs/gsc/syntax.glp` is brought to W5 and W7 of the Calculus paper at 48c7f75, on branch `code/checker-w7`, worktree `/home/user/wt-w7`.  Then: run it on the 177 contracts of `spheres`, compare with `calculus/tools/syntax.py`, get Calculus T32's yes, merge to `main`, report to the coordinator.  The compiler of contracts and `spheres` stay held (Udi, 14:12 UTC: "no").
2. **The join** `code/join-29`, worktree `/home/user/wt-j`: 16e0d1a9 (Coordination), dd868ae7c (GFF), 4b524cefc (GLP), 330ed3183 (Website), f5c15b6c9 (Currencies).  Tests in `/home/user/tmp/join/`.
3. Audit T13's two mails, 14:05 and 14:10 UTC; the list of known faults, to the coordinator.

## Open

1. **Pull request 271** (Dan) has GNA's yes and Udi's.  Dan puts its 14 commits on `main`; then test and merge it.
2. **The servers.**  The unit `directory` was "failed" before Udi's run; the cause is not known.  Sources: project files, `code/servers-2026-12-28/`.
3. Every held item of Code T49's handover is still held.  GCE's branch for the spheres is now `claude/project-thread-1gjma6`, 2311a307c, in place of `claude/project-thread-8q5633`; print Disputes, Funded DAO, Liquid DAO and Warnings at the merge.
4. **W7 of the Calculus**, a guard knows each other agent of its act.  Calculus T32 (19:25 UTC): the branches of the new W7 go to `main` with `spheres`, not before.  They are GW T7's `claude/gw-t7-w7-conditions` 9151d5d45, GM T4's `claude/project-thread-qlnybi` 969212ab3 (print its `.glp`; Code writes "meeting key" in `Anonymous-Rendezvous.txt` then, GSA T15's mail, 29 December 12:46 UTC, item 7), GCE T7's, and GO T20's `claude/project-thread-1qhwaq` 272596de7, and Currencies T29's `claude/project-thread-bus81m` d1b2b0ed6.  `spheres` goes at its head (b383368b6 at 12:21 UTC, 29 December).  GO's needs `docs/w7-2026-12-28/contracts.patch` of its paper repo at 8588c10 in `calculus/contracts`, and its `.glp` files are to be printed.
5. **Relay** has no text of the Calculus until the merge of `spheres`, so `adopt.py --adopted-check` stops at it.  The other 94 adopted files are equal to the Calculus's.
6. **Pull request 269** (Yuval), 5cfcdae89, has GFF T11's corrections and a new `play_withdraw`, and its tests and nine plays pass with `main` 6c5582c4d.  It waits on Yuval's commit of GFF T11's wording of six clauses (691af08d1), and then on Udi's yes to the text and the names, which GFF T11 asks through the coordinator.  Then merge it, and 270 after it.

## Rules that came today

- Code puts no question to Udi.  Each goes to the coordinator as the full text for him, after `python3 -I tools/myenglish/check.py --udi`, with its sources in the project files first.
- Udi, 13:43 UTC: "we are still revising ivmat so wait till we are done".  With `spheres` go `IVMAT-buttons` e5e4cadee, in place of 813765376, and `IVMAT-cvgi` at its head (IVMAT T3).

## The two scheduled tasks

The hourly sweep at minute 3, the daily print at 21:47 UTC.

## This machine

- Clones: `/home/user/glp` (main), `/home/user/grassroots-mail`, `/home/user/integration`, `/home/user/gcc-grassroots-contracts-calculus` (`check.py --test` needs it).
- Flutter 3.47.9: `/home/user/sdk/flutter`.  Tests run as the user `fl`: `su fl -c 'bash <script>'`, PATH in `/tmp/fl.env`.
- No IPv6 here: four tests of networking fail, on `main` too.
