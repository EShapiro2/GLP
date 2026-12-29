# Handover: remove the hash maps from the GLP engine (branch opt/hashmaps)

Written 2026-12-29 23:59 UTC, after the 1st compaction of the thread "Remove hash maps from GLP engine".

**Task.** Replace the hash maps of the runtime with cheaper structures, one at a time, and measure each with this directory's harness against main `2172ffc` on the same machine.  No change of the language, the instruction format or a paper.  The result is reported in the thread, with a draft of the suggestion to Coordination Grassroots, which the coordinator of the project sends.

**Base.** `opt/baseline` `e62938c9a`; its engine is that of main `2172ffc`.

**Steps, each a commit.**
1. `f1f580464` the tentative bindings in arrays, the commit with no second map.
2. `1dc57b4db` a goal in the queue is its own record; no table of goals by number.
3. `47ed5a982` suspended goals found by the lists on the variables; the two maps of suspensions gone.
4. `a50a7f554` the suspension sets and the guards' notes in arrays (`cells.dart`); tests.
5. `64a25f3a9` the search of a goal for its readers notes what it passed only from the 256th term on.

**Checked.** Main: 3,036 tests of `dart test` in `glp_runtime`, all pass.  Steps 1 to 4: the same 3,036 and 5 new, all pass.  Reductions, clause tries, cells and statuses are those of main in every run measured.

**To do.**
- The full measurement: 5 rounds of 19 programs on main and the five steps, `run_cases.py 5 --tree ... classic|real|platform`.
- The two lists in a drain's result (`suspendedGoals`, `blockingReaders`) found only when read; measure an agent with many suspended goals and short drains.
- `dart test` on the last commit; the other sections of `test/run_all_tests.sh`, compared with main.
- The report, `hashmaps-<date>/REPORT.md` here, and the draft of the suggestion.

**What a reader of the change must know.**
- `GlpRuntime.suspended` is a getter that builds the map when read.  `clearWaitState`, `setWaitReader`, `getWaitReader`, `startWaitTimer`, `waitTimerFired` are gone; `beginWait`, `armWait`, `releaseWait` take the goal's record.
- The order in which the readers of a suspended goal are listed can differ from main's when more than 8 other nodes stand on one variable.  Listing only; no run differs.
- `token` keeps 83 MB in place of 50, the same for 2,500, 10,000 and 30,000 rounds: no leak.
