# Code T50's handover, 2026-12-28 19:02 UTC

Written after Code T50's first compaction.  Code T50 stays and goes on.  Code T49's handover, `docs/handover-code-t49-2026-12-28.md`, has the rules, the held items and the setup of a machine; this file has only what changed since.

## Main

`main` is 3272683dd before this file's commit.  Code T50 pushed these commits on 2026-12-28:

- b9bccb772: Coordination T25's row of Audit in `organisation/projects.md`.
- c9502d4d4: the text check passes a relative clause, as "A guardian that is a ward takes its acts by its guardians in turn" (Maths #50).
- ea7115f4d: GSA T15's fix of audit issue 341, the reconnection at a new address.
- 59d4747ba: `tools/live/update_servers.sh` keeps the queues unless `--move-queues` is given.
- c3da3dca8: Coordination T25's entry 43 of `organisation/claudese.md` (846e17f7b).
- 3272683dd: the text check tests the constructions of entry 43.

Udi ran `update_servers.sh` at 17:26 UTC, and the servers run 59d4747ba.

## Open

1. **Pull request 275** (Dan, networking), 96eb909a8.  GSA T15 says yes to 26 of its 37 commits, no to the three of GNA's decision 52, and eight wait.  The 26 do not apply on `main` without the others, so Dan writes the split and restores three files.  When Dan pushes: test the join with `main` (networking, core, glue, `servers/directory`, the app), ask GSA's yes, merge, and answer on GitHub.  It conflicts with 256 and with 271.
2. **The servers.**  The unit `directory` was "failed" before Udi's run; the cause is not known.  My recommendation, a separate clone for the servers and a page that shows whether the units run, is on the coordinator's reminder list until the four papers are done.  Nothing is merged for it before.  Its sources are in the project files, `code/servers-2026-12-28/`.
3. Every held item of Code T49's handover is still held.  `claude/project-thread-8q5633` is b7951efd1 now.
4. **W7 of the Calculus**, a guard knows each other agent of its act (item 331 of the Calculus's record).  These branches merge with Calculus T32's publication of the same Logic pragmas, and then their records are printed again: GW T7's `claude/gw-t7-w7-conditions`, 9151d5d45 (Public Websites); GM T4's `claude/project-thread-qlnybi`, 04613da3c (Tennis Courts, its `.glp` too).
5. **Relay** has no text on the branch Calculus, so `adopt.py --adopted-check` stops at it.  Calculus T32 is asked for it (mail of 19:04 UTC).

## Rules that came today

- Code puts no question to Udi.  Each goes to the coordinator as the full text for him, after `python3 -I tools/myenglish/check.py --udi`, with its sources in the project files first.
- Udi, 13:43 UTC: "we are still revising ivmat so wait till we are done".  Nothing of IVMAT's branch is merged.
- Udi, 18:56 UTC, on the model of the threads: "no, use Opus 5.6, Fable is too expensive".  Code T50 runs on claude-opus-5-6 since.
- The coordinator, 15:28 UTC: nudge a thread by a message to the thread, not to its session.

## The two scheduled tasks

They are made again, in Code T50's account: the hourly sweep at minute 3, and the daily print at 21:47 UTC.  The first daily print is tonight.  Of today's commits only ea7115f4d changed sources of programs: `programs/social/graph/core`, `programs/examples/rendezvous` and `test/run_all_tests.sh`.  Find the rows that rest on them before the print.

## This machine

- Clones: `/home/user/glp` (main), `/home/user/grassroots-mail`, `/home/user/integration`, `/home/user/gcc-grassroots-contracts-calculus` (`check.py --test` needs it).
- Flutter 3.47.9 is at `/home/user/sdk/flutter`.  The tests run as the user `fl`: `su fl -c 'bash <script>'`, with `/tmp/fl.env` for the PATH.
- This machine has no IPv6: four tests of networking fail here, on `main` too.
- The worktree `/home/user/wt-275` has the join of 275 with `main` b9bccb772.

## The next step

The hourly sweep, and the daily print at 21:47 UTC.
