# Handover: remove the hash maps from the GLP engine (branch opt/hashmaps)

Written 2026-12-30 06:20 UTC, after the 3rd compaction of the thread "Remove hash maps from GLP engine".

**Task.** Replace the hash maps of the runtime with cheaper structures, one at a time, and measure each with this directory's harness against main `2172ffc` on the same machine.  No change of the language, the instruction format or a paper.  The result is reported in the thread, with a draft of the suggestion to Coordination Grassroots, which the coordinator of the project sends.

**Base.** `opt/baseline` `e62938c9a`; its engine is that of main `2172ffc`.

**Steps, each a commit.**
1. `f1f580464` the tentative bindings in arrays, the commit with no second map.
2. `1dc57b4db` a goal in the queue is its own record; no table of goals by number.
3. `47ed5a982` suspended goals found by the lists on the variables; the two maps of suspensions gone.
4. `a50a7f554` the suspension sets and the guards' notes in arrays (`cells.dart`); tests.
5. `64a25f3a9` the search of a goal for its readers notes what it passed only from the 256th term on.

6. `098ed12b9` a run's lists of suspended goals and readers made when read; `6828b5909` the record of an ended goal lets go of its arguments.  `26735d4b7` has main `4890421ca`.

**Results.**  `hashmaps-2026-12-30/REPORT.md` and `SUGGESTION.md`: 42 percent less time than main `77e03f12f` in the mean of 19 programs.  The coordinator of Optimisation Grassroots sends the suggestion.

**To do.**  Udi, 2026-12-30 05:56 UTC, made simpler and shorter code a key criterion.  At `afd75497d` the branch adds 983 lines of code in `glp_runtime/lib` and removes 460, 523 net (754 with comments and blank lines).  Net by step: 1, 83; 2, 150; 3, 102; 4, 187; 5, 0; 6, 1.
The engine is being written again from main's (`99356dc60`), each step as short as possible; the engine of steps 1 to 6 is at `26735d4b7`.
- A, `cbb49c45e`, done: a goal is its own record in the queue and in the suspension lists.  32 lines of code fewer than main.
- C, being written: one array table, `CellTable` (`lib/runtime/cells.dart`), for the tentative bindings, the suspension sets and the guards' sets; the guards read a variable by one procedure, `_valueOf`; the scheduler keeps no table of suspended goals.

What remains: the tests of C (`restart_clause1_test`, `suspended_map_test`, `suspended_restore_test` to be adapted, a short one for `CellTable`); `dart test`, the sections of `test/run_all_tests.sh` (not together in one tree) and the cascade's records; the measurement of the 19 programs; then in the thread a table of each step, with its lines added, removed and net, and its gain.  Bring the report and the suggestion up to date; the coordinator of Optimisation Grassroots sends the suggestion.

The next try that the profile supports is the decision graph for the choice of clause.

**What a reader of the change must know.**
- `GlpRuntime.suspended` is a getter that builds the map when read.  `clearWaitState`, `setWaitReader`, `getWaitReader`, `startWaitTimer`, `waitTimerFired` are gone; `beginWait`, `armWait`, `releaseWait` take the goal's record.
- The order in which the readers of a suspended goal are listed can differ from main's when more than 8 other nodes stand on one variable.  Listing only; no run differs.
