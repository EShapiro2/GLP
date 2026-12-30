# Draft of the suggestion to the coordinator of Coordination Grassroots

Not sent.  The coordinator of Optimisation Grassroots sends it.

**The runtime of the GLP engine without hash maps takes 40 percent less time.**

- Part: the runtime of the GLP engine, `glp_runtime/lib`.  Its owner is GLP.
- Branch: `opt/hashmaps`, its engine at commit `098ed12b9`.
- Measured against: main `2172ffc`, on the same machine, with the same programs, five rounds.  Main has not changed `glp_runtime` since, to `c133309e2`.  The branch merges with that commit with no conflict.
- Table: `REPORT.md` in this directory.  The ten real programs take 37 to 51 percent less time, and the nine classic ones 24 to 52 percent less.  Each program makes the same reductions, clause tries and heap cells as on main.
- An event of an agent with 200 waiting goals takes 5 microseconds in place of 16, and with 10,000 waiting goals 4 in place of 448.
- Tests: the 3,041 tests of `glp_runtime` pass.  The sections of the test suite are in `REPORT.md`.

What it changes for the owner:

- The tentative bindings, the goals, the suspensions and the suspension sets are in arrays and lists.  Two files are new, `cells.dart` and `goal_record.dart`.
- `GlpRuntime.suspended` is made when it is read.
- Five methods of the waits are gone, and no other code of the repository calls them.
- The language, the instruction format, the format of the saved state and the papers do not change.

What it could break:

- A saved state can list the suspended goals in another order than main's.  The order of waking is the same.
- `suspendedGoals` and `blockingReaders` of a run's result must be read before the machine runs on.
- Three programs of the 19 use more memory: token 88 MB in place of 50, chain 79 in place of 50, compile_big 271 in place of 218.
- The Flutter tests did not run on this machine.  They must run before the merge.
