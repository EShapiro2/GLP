# Code T50's handover, 2026-12-29 13:08 UTC

Code T49's handover, `docs/handover-code-t49-2026-12-28.md`, has the rules, the held items and the setup of a machine; this file has only what changed since.

## Main

Code T50 pushed these commits:

- ea7115f4d: GSA T15's fix of audit issue 341, the reconnection at a new address.
- f098f4bbd: pull request 256 (Dan), with 267 in it.
- b61663286: GSA T15's fix of the introduction.  A phone with a saved agent needs a fresh install at its next build.
- 4a2ecf2d2: pull request 275 (Dan), at 10e712fdf.
- 52e859159: GSA T15's reconnection by permissions, b46f1e761.

The servers run 59d4747ba (Udi's run, 28 December, 17:26 UTC).

## Open

1. **The servers need 52e859159**, before any build of the phones from `main`: an older server stops at a new phone's request.  The coordinator has the command for Udi, with `--new-state` (project files, `code/servers-2026-12-29/for-udi.md`).  Tell GSA T15, and Dan on 271, when Udi ran it.  Pull request 271 has GNA's yes and Udi's: Dan puts its commits on `main`; then test and merge it.
2. **The servers.**  The unit `directory` was "failed" before Udi's run; the cause is not known.  My recommendation, a separate clone and a page of the units, waits on the coordinator's list until the four papers are done.  Sources: project files, `code/servers-2026-12-28/`.
3. Every held item of Code T49's handover is still held.  GCE's branch for the spheres is now `claude/project-thread-1gjma6`, 2311a307c, in place of `claude/project-thread-8q5633`; print Disputes, Funded DAO, Liquid DAO and Warnings at the merge.
4. **W7 of the Calculus**, a guard knows each other agent of its act.  Calculus T32 (19:25 UTC): the branches of the new W7 go to `main` with `spheres`, not before.  They are GW T7's `claude/gw-t7-w7-conditions` 9151d5d45, GM T4's `claude/project-thread-qlnybi` 969212ab3 (print its `.glp`; Code writes "meeting key" in `Anonymous-Rendezvous.txt` then, GSA T15's mail, 29 December 12:46 UTC, item 7), GCE T7's, and GO T20's `claude/project-thread-1qhwaq` 272596de7, and Currencies T29's `claude/project-thread-bus81m` d1b2b0ed6.  `spheres` goes at its head (b383368b6 at 12:21 UTC, 29 December).  GO's needs `docs/w7-2026-12-28/contracts.patch` of its paper repo at 8588c10 in `calculus/contracts`, and its `.glp` files are to be printed.
5. **Relay** has no text of the Calculus until the merge of `spheres`, so `adopt.py --adopted-check` stops at it.  The other 94 adopted files are equal to the Calculus's.
6. **Pull request 269** (Yuval), d194caf8c, has GFF T11's corrections, and its tests pass with `main` 626e78d79.  It waits on Yuval's commit of GFF T11's wording of six clauses (691af08d1), and then on Udi's yes to the text and the names, which GFF T11 asks through the coordinator.  Then merge it, and 270 after it.

## Rules that came today

- Code puts no question to Udi.  Each goes to the coordinator as the full text for him, after `python3 -I tools/myenglish/check.py --udi`, with its sources in the project files first.
- Udi, 13:43 UTC: "we are still revising ivmat so wait till we are done".  With `spheres` go `IVMAT-buttons` e5e4cadee, in place of 813765376, and `IVMAT-cvgi` at its head (IVMAT T3).
- Udi, 18:56 UTC, on the model of the threads: "no, use Opus 5.6, Fable is too expensive".  Code T50 runs on claude-opus-5-6 since.
- Nudge a thread by a message to the thread.

## The two scheduled tasks

The hourly sweep at minute 3, the daily print at 21:47 UTC.  No record rests on `programs/social/graph/core` or on the agents of `programs/examples/rendezvous`: nothing was printed on 28 December.

## This machine

- Clones: `/home/user/glp` (main), `/home/user/grassroots-mail`, `/home/user/integration`, `/home/user/gcc-grassroots-contracts-calculus` (`check.py --test` needs it).
- Flutter 3.47.9: `/home/user/sdk/flutter`.  Tests run as the user `fl`: `su fl -c 'bash <script>'`, PATH in `/tmp/fl.env`.
- No IPv6 here: four tests of networking fail, on `main` too.

## The next step

The hourly sweep, and the daily print at 21:47 UTC.
