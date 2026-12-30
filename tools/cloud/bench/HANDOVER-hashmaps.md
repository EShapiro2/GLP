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

6. `098ed12b9` a run's lists of suspended goals and readers made when read; `6828b5909` the record of an ended goal lets go of its arguments.  `26735d4b7` has main `4890421ca`.

**Results.**  `hashmaps-2026-12-30/REPORT.md` and `SUGGESTION.md`: 42 percent less time than main `77e03f12f` in the mean of 19 programs.  The coordinator of Optimisation Grassroots sends the suggestion.

**To do.**  The tests on `26735d4b7`: `dart test`, the sections of `test/run_all_tests.sh` (not together in one tree), the cascade's records.  Their results go in the report.  The next try that the profile supports is the decision graph for the choice of clause.

**What a reader of the change must know.**
- `GlpRuntime.suspended` is a getter that builds the map when read.  `clearWaitState`, `setWaitReader`, `getWaitReader`, `startWaitTimer`, `waitTimerFired` are gone; `beginWait`, `armWait`, `releaseWait` take the goal's record.
- The order in which the readers of a suspended goal are listed can differ from main's when more than 8 other nodes stand on one variable.  Listing only; no run differs.
