# Handover: remove the hash maps from the GLP engine (branch opt/hashmaps)

Written 2026-12-30 07:01 UTC by the thread "Remove hash maps from GLP engine" of Optimisation Grassroots, stopped at Udi's word (2026-12-30 06:58 UTC): the work goes on under another Claude account.  Nothing runs, and the thread has no scheduled task.  The files named here are in `tools/cloud/bench/`.

**Task.** Make the runtime of the GLP engine faster without its hash maps, with code no longer than main's (Udi, 2026-12-30 05:56 UTC).  No change of the language, the instruction format or a paper.  The coordinator of the project sends the suggestion; the thread does not.

**The engine.**  Branch `opt/hashmaps`, main `99356dc60` merged in.  It was written again from main's, in two steps.  Lines of code in `glp_runtime/lib`, without comments and blank lines (`python3 -I tools/loc.py <tree> <base> <head>`, in `hashmaps-2026-12-30/`):

| step | commit | added | removed | net |
|---|---|---|---|---|
| A: a goal is its own record in the queue and in the suspension lists | `cbb49c45e` | 180 | 211 | -31 |
| C: one array table (`cells.dart`) for the tentative bindings, the suspension sets and the guards' sets; one procedure `_valueOf` reads a variable; the scheduler has no table of suspended goals | `25ac7a39f` | 277 | 406 | -129 |
| both, against main | `8aedf6adc` | 440 | 600 | -160 |

Tests: 211 lines added, 43 removed.  The first form of the engine, 523 lines longer than main, is at `26735d4b7`.  `hashmaps-2026-12-30/REPORT.md` and `SUGGESTION.md` are still of that form: do not send them.

**Measured so far**, 3 rounds, against main `99356dc60`: nrev -33%, chain -39%; before two last small changes token -36%.  The first form, with main's present compiler: nrev -39 to -42%, chain -39 to -40%, token -45%.  Reductions and tries are equal.  Main `99356dc60` itself runs chain 17% and token 11% slower than main `77e03f12f`, with the same engine: the collector finds another heap after loading.  So always measure against main `99356dc60`.

**Tests at `25ac7a39f`.**
- `dart test` in `glp_runtime`: 3,074 pass, none fails.
- Fast tier and VG: 1,116 checks passed, none failed, not finished (2,378 are expected).
- SGLP: 27 passed, not finished (79 are expected).  The 16 that failed are of the four CSSN records of 2026-10-25, which fail on main too.
- Cascade: 42 of 67 records as recorded, none differs.  GFWC cannot run: its contract file is missing, on main too.  `hashmaps-2026-12-30/tools/cascade_left.txt` has the 24 that are left.

**Next step.**
1. Finish these sections and the 24 records, each tree at `25ac7a39f` or later, no commit in a tree while the suite runs there.
2. Measure the 19 programs, 5 rounds, nothing else running: `run_cases.py 5 --tree <main 99356dc60> --tree <cbb49c45e> --tree <the branch> --tree <26735d4b7 with main's compiler files>` for each of classic, real and platform, then `table.py`, `profile_cases.py` and `events_bench.dart`.  The main tree needs `tools/cloud/bench` and `programs/tests/bench` copied in.
3. Post in the thread a table of each step with its lines and its gain; write REPORT.md and SUGGESTION.md anew.

**What a reader must know.**  `GlpRuntime.suspended` is made when read.  A run's `suspendedGoals` and `blockingReaders` must be read before the machine goes on.  `goalEnded` clears the record's arguments.  The waits' methods take a goal's record.

After that, the next try that the profile supports is the decision graph for the choice of clause.
