# Draft of the suggestion to the coordinator of Coordination Grassroots

**Out of date, do not send**: it is of the first form of the engine, 523 lines longer than main.  The shorter form is described in `docs/handover-optimisation-hashmaps-2026-12-30.md`.

Not sent.  The coordinator of Optimisation Grassroots sends it.

**The runtime of the GLP engine without hash maps takes 42 percent less time.**

- Part: the runtime of the GLP engine, `glp_runtime/lib`.  Its owner is GLP.
- Branch: `opt/hashmaps` at `26735d4b7`, with main `4890421ca` merged in.
- Measured against: main `77e03f12f`, on the same machine, with the same programs, five rounds.  The commits of main from there to `4890421ca` change the compiler in `glp_runtime`, and nothing of the engine.
- Each program makes the same reductions, clause tries and heap cells as on main.
- An event of an agent with 200 waiting goals takes 5 microseconds in place of 16, and with 10,000 waiting goals 4 in place of 448.
- Tests: the 3,051 tests of `glp_runtime` pass on `6828b5909`.  They run again on `26735d4b7`, with the sections of the test suite and the cascade's records; `REPORT.md` has their results.

| program | main, s | branch, s | change | main, MB | branch, MB |
|---|---|---|---|---|---|
| nrev | 0.64 | 0.39 | −38% | 81 | 77 |
| qsort | 2.44 | 1.14 | −53% | 85 | 81 |
| primes | 3.28 | 1.93 | −41% | 77 | 76 |
| queens | 0.79 | 0.49 | −37% | 69 | 61 |
| fib | 1.44 | 1.10 | −24% | 203 | 122 |
| hanoi | 2.13 | 1.47 | −31% | 232 | 143 |
| merge_tree | 1.00 | 0.60 | −40% | 87 | 88 |
| chain | 0.54 | 0.28 | −47% | 50 | 50 |
| token | 1.11 | 0.53 | −53% | 50 | 50 |
| check | 6.09 | 3.10 | −49% | 230 | 231 |
| compile | 2.28 | 1.34 | −41% | 217 | 176 |
| compile_big | 10.94 | 6.08 | −44% | 278 | 218 |
| transform | 5.06 | 2.85 | −44% | 77 | 78 |
| play | 5.61 | 3.49 | −38% | 237 | 240 |
| simulate | 3.67 | 2.15 | −41% | 77 | 77 |
| friendship | 6.20 | 3.65 | −41% | 210 | 94 |
| coins | 3.49 | 2.10 | −40% | 105 | 106 |
| dcoins | 6.60 | 4.07 | −38% | 203 | 106 |
| bonds | 3.61 | 2.17 | −40% | 107 | 176 |

The time is the median of five runs, and the memory the median of the most that the process held.  The memory of hanoi and of the programs from compile to bonds, but for transform and simulate, differs by up to 130 MB from run to run, on main and on the branch alike.  `REPORT.md` has the ranges.

What it changes for the owner:

- The tentative bindings, the goals, the suspensions and the suspension sets are in arrays and lists.  Two files are new, `cells.dart` and `goal_record.dart`.
- `GlpRuntime.suspended` is made when it is read.
- Five methods of the waits are gone, and no other code of the repository calls them.
- The language, the instruction format, the format of the saved state and the papers do not change.

What it could break:

- A saved state can list the suspended goals in another order than main's.  The order of waking is the same.
- `suspendedGoals` and `blockingReaders` of a run's result must be read before the machine runs on.
- The record of a goal that ended holds no arguments.
- The Flutter tests did not run on this machine.  They must run before the merge.
