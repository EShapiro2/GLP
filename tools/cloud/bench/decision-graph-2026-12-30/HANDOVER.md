# Handover: Speed up GLP clause choice (Optimisation Grassroots), 2026-12-30 05:26 UTC, after the 1st compaction

**Task** (Udi's "yes", 2026-12-29 22:29 UTC, to the plan of stages 0 to 5; first step of stage 3).  Choose the clause of a procedure by one graph of tests, each argument dereferenced and tested once.  The clause chosen, and when a goal suspends or fails, stay as the papers define.  The instruction format stays.  Measure with `tools/cloud/bench/run_cases.py` against opt/hashmaps and main, each at a named commit.  Report the table in the thread; if the gain is 10 percent or more, draft the suggestion there and do not send it: the coordinator of Optimisation Grassroots does.

**Branch.** opt/decision-graph, off opt/hashmaps at afd75497d.  Worktree /home/user/GLP-opt.  Nothing is pushed to opt/hashmaps or main.

**State.** The code is a first draft, not yet compiled or run:
- `glp_runtime/lib/bytecode/clause_graph.dart`, a part of runner.dart: reads each clause's instructions back to patterns and guards, and makes the graph's nodes when a goal first comes to them.
- `glp_runtime/lib/bytecode/runner.dart`: the registers `choice` in RunnerContext.
- `glp_runtime/lib/engine_v2/interp.dart`: the hook at `clauseTry` in `runWithStatus`.  Its locals (`choosing`, `entered`, `chosenBy`, `graphs`, `_graphAt`) are not yet declared.

**Design.** A clause with a guard that is no pure test, or with a repeated head writer, runs its own instructions, and the graph goes on after it.  A goal of a form no node expects is tried by the instructions from the first clause; this is safe because no test changes the goal or the heap.  The first clause that succeeds is chosen, as the GLP paper has it; FCP's graph may choose any.

**Numbers before.** The unchanged engine ran all 19 cases of the harness once in 4 min 23 s.  The reductions and tries of each case must stay as they are.  The thread of opt/hashmaps found 20 to 46 percent of the time in clause tries that fail or suspend: that is the most this step can gain.

**Next.** Declare the hook's locals, compile, compare graph and instructions on every goal, add tests, run `dart test` and the sections of the suite, measure five rounds, write REPORT.md and SUGGESTION.md here.

**To test, and to report if real** (code against paper): `execHeadConstant` with an argument that is a VarRef to a ValueTag cell goes on as if it matched any constant; the same with a Module or MutualRef term; `execUnifyConstant` fails on a VarRef to a ValueTag cell that holds an equal constant.
