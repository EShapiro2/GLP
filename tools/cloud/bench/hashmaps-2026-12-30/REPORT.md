# The GLP engine without hash maps, measured against main at 2172ffc

2026-12-30, by the thread "Remove hash maps from GLP engine" of Optimisation Grassroots.

- Branch: `opt/hashmaps`.  Main: `2172ffc`; no commit of main has changed `glp_runtime` since, to `c133309e2` of 2026-12-30.
- Machine: a cloud virtual machine with 4 cores at 2.10 GHz.  Dart 3.13.7, compiled ahead of time.
- Runs: 5 rounds of 19 programs, main and the four steps side by side, each run in a process of its own, nothing else running.
- `table.py` prints the table from `classic.json`, `real.json` and `platform.json`.

## Result

The time of the 19 programs falls by 24 to 52 percent, and by 40 percent in the geometric mean.  The ten real programs (check to bonds) fall by 37 to 51 percent.

Reductions, clause tries, heap cells, goals left and status are the same as on main in every run.

## Time against main

The time is the median of the five runs, without loading.  Each step includes the steps before it.

| program | main, s | step 1 | steps 1–2 | steps 1–3 | all steps | all steps, s | main, least–most | all steps, least–most | processor time | memory on main, MB | memory now, MB |
|---|---|---|---|---|---|---|---|---|---|---|---|
| nrev | 0.67 | −35% | −37% | −37% | −38% | 0.42 | 0.62–0.70 | 0.38–0.48 | −31% | 81 | 79 |
| qsort | 2.45 | −10% | −22% | −34% | −52% | 1.17 | 2.34–2.52 | 1.12–1.39 | −56% | 84 | 79 |
| primes | 3.15 | −5% | +0% | −12% | −39% | 1.93 | 3.10–3.81 | 1.84–2.09 | −35% | 77 | 77 |
| queens | 0.78 | −9% | −19% | −25% | −37% | 0.49 | 0.76–0.82 | 0.46–0.52 | −37% | 69 | 63 |
| fib | 1.47 | +16% | −5% | −13% | −24% | 1.12 | 1.34–1.61 | 1.09–1.49 | −4% | 203 | 120 |
| hanoi | 2.13 | −20% | −31% | −37% | −37% | 1.35 | 2.00–2.35 | 1.19–1.50 | −27% | 232 | 144 |
| merge_tree | 0.91 | −25% | −29% | −30% | −34% | 0.60 | 0.89–1.01 | 0.56–0.63 | −35% | 86 | 91 |
| chain | 0.52 | −35% | −25% | −26% | −27% | 0.38 | 0.52–0.59 | 0.36–0.41 | −12% | 50 | 79 |
| token | 1.11 | −17% | −19% | −25% | −39% | 0.68 | 1.07–1.15 | 0.65–0.72 | −32% | 50 | 88 |
| check | 6.65 | −12% | −28% | −34% | −51% | 3.23 | 6.19–7.50 | 3.00–4.10 | −55% | 230 | 230 |
| compile | 2.52 | −14% | −27% | −33% | −42% | 1.48 | 2.46–2.79 | 1.35–1.55 | −42% | 217 | 215 |
| compile_big | 12.14 | −13% | −22% | −29% | −42% | 6.99 | 11.13–13.92 | 6.77–11.23 | −42% | 218 | 271 |
| transform | 5.50 | −11% | −19% | −27% | −45% | 3.05 | 5.14–9.19 | 2.84–3.63 | −44% | 77 | 77 |
| play | 5.85 | −9% | −21% | −26% | −37% | 3.68 | 5.56–8.40 | 3.37–4.11 | −36% | 238 | 241 |
| simulate | 3.97 | −5% | −14% | −20% | −43% | 2.27 | 3.66–5.23 | 2.14–2.81 | −45% | 77 | 78 |
| friendship | 6.85 | −19% | −25% | −30% | −42% | 3.96 | 6.63–7.60 | 3.77–4.17 | −42% | 210 | 94 |
| coins | 3.85 | −16% | −23% | −30% | −40% | 2.30 | 3.62–4.00 | 2.08–2.61 | −38% | 105 | 105 |
| dcoins | 7.11 | −15% | −22% | −24% | −38% | 4.42 | 6.76–7.24 | 4.15–4.66 | −37% | 105 | 105 |
| bonds | 3.85 | −12% | −19% | −25% | −40% | 2.32 | 3.71–3.92 | 2.17–2.40 | −38% | 176 | 107 |

1. `f1f580464`: the tentative bindings of a clause are in arrays, and the commit makes no second map.
2. `1dc57b4db`: a goal in the queue is its own record, so no goal is found in a table by its number.
3. `47ed5a982`: a suspended goal is found by the lists on the variables, and the two maps of suspensions are gone.
4. `a50a7f554` and `64a25f3a9`: the suspension sets and the notes of the guards are in arrays, with an index past 16 entries; a search of a goal for its readers takes notes from the 256th term on.
5. `098ed12b9`: a run's lists of suspended goals and of the readers they wait for are made when they are read.  It came after the measurement above; the next two tables measure it.

The gain is more than the 22 to 25 percent that the hash maps had in the baseline's profile, since the maps also made garbage and the collector's work.

## An agent with waiting goals

`events_bench.dart` with `programs/tests/bench/events.glp`: many goals wait, and each event wakes one goal in a run of its own.  Microseconds an event, the median of five rounds:

| goals waiting | main | steps 1–4 | step 5 |
|---|---|---|---|
| 0 | 7.4 | 5.6 | 4.9 |
| 200 | 15.9 | 65.3 | 4.7 |
| 10,000 | 447.7 | 6,042 | 4.3 |

On main each event costs time for every goal that waits.  Steps 1 to 4 without step 5 are slower than main here, so step 5 is needed.

## The last commit, `098ed12b9`

Five rounds of five programs, main and the last commit side by side (`last.json`):

| program | main, s | now, s | change |
|---|---|---|---|
| nrev | 0.76 | 0.45 | −41% |
| qsort | 2.65 | 1.28 | −52% |
| compile | 2.73 | 1.53 | −44% |
| transform | 5.41 | 2.92 | −46% |
| simulate | 3.79 | 2.30 | −39% |

## What changes in the code

- New files: `glp_runtime/lib/runtime/cells.dart` (a table and a set of cells in arrays) and `goal_record.dart` (a goal's record, and the table of the goals held).
- `GlpRuntime.suspended` is made from the lists on the variables when it is read.
- Removed from `GlpRuntime`: `clearWaitState`, `setWaitReader`, `getWaitReader`, `startWaitTimer`, `waitTimerFired`.  No code in the repository outside the engine calls them.
- `addGoal`, `goalEnded`, `releaseWait`, `armWait` and `beginWait` take a goal's record in place of its number.  The methods by number that the tests and the hosts use stay.
- No test of main was changed.  Five tests were added, `glp_runtime/test/heap/cells_test.dart` and `suspended_restore_test.dart`.
- The language, the instruction format, the format of the saved state and the papers do not change.

## What it could break

- The order in which `suspended` lists the goals and readers can differ from main's when more than 8 goals wait on one variable for another reader.  So the bytes of a saved state can differ in that order.  No order of waking differs.
- `DrainResult.suspendedGoals` and `blockingReaders` must be read before the machine runs on.
- The memory of `token` is 88 MB in place of 50, and of `chain` 79 in place of 50.  For token it is the same after 2,500, 10,000 and 30,000 rounds, so it is no leak.  `compile_big` has 271 in place of 218.

## Tests

- `dart test` in `glp_runtime`, on `098ed12b9`: 3,041 tests, all pass.  On main: 3,036, all pass.
- The fast tier of `test/run_all_tests.sh`: 3,155 checks, 3,154 pass, on the branch and on main.  The one that failed, in Section OR, reads old commits that the clone did not have; it passes since they were fetched.  The tier called the branch's run invalid, since this report was committed during it; no code changed.
- Section VG, the canonical compilation and the compiler of contracts: 1,547 checks, all pass.
- Section CAS, the 96 records of the cascade: 43 checked so far, each printed as recorded; the others run.
- Section SGLP: the four records of CSSN of 2026-10-25 fail their check, on main and on the branch alike, since their printed programs are out of date; the other records checked so far pass, and the rest run.
- Not run: the Flutter tests and the network's (Sections QF and NET), since this machine has no Flutter, and Section DL.
