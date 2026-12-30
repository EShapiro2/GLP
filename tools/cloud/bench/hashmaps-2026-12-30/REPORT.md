# The GLP engine without hash maps, measured against main at 77e03f12f

2026-12-30, by the thread "Remove hash maps from GLP engine" of Optimisation Grassroots.

- Branch: `opt/hashmaps`.  The measured engine is `6828b5909`, on main `77e03f12f`.
- Main has since changed `glp_runtime` only in its compiler, to `4890421ca`.  The branch has that main too, at `26735d4b7`.
- Machine: a cloud virtual machine with 4 cores at 2.10 GHz.  Dart 3.13.7, compiled ahead of time.
- Runs: 5 rounds of 19 programs, main and the branch in turn, each run in a process of its own, nothing else running.
- `table.py` prints the table from `classic.json`, `real.json` and `platform.json`.

## Result

The time of the 19 programs falls by 24 to 53 percent, and by 42 percent in the geometric mean.  The ten real programs (check to bonds) fall by 38 to 49 percent.

Reductions, clause tries, heap cells, goals left and status are the same as on main in every run.

## Time and memory

The time is the median of the five runs, without loading.  The memory is the most that the process held, loading included: the median, and the least and the most of the five.

| program | main, s | branch, s | change | main, least–most | branch, least–most | main, MB | branch, MB | main, MB least–most | branch, MB least–most |
|---|---|---|---|---|---|---|---|---|---|
| nrev | 0.64 | 0.39 | −38% | 0.62–0.70 | 0.38–0.42 | 81 | 77 | 81–82 | 77–77 |
| qsort | 2.44 | 1.14 | −53% | 2.29–2.54 | 1.11–1.20 | 85 | 81 | 84–85 | 80–82 |
| primes | 3.28 | 1.93 | −41% | 3.05–3.40 | 1.87–1.98 | 77 | 76 | 77–77 | 76–76 |
| queens | 0.79 | 0.49 | −37% | 0.75–0.84 | 0.47–0.50 | 69 | 61 | 68–69 | 61–61 |
| fib | 1.44 | 1.10 | −24% | 1.40–1.59 | 1.08–1.18 | 203 | 122 | 203–203 | 118–122 |
| hanoi | 2.13 | 1.47 | −31% | 2.07–2.33 | 1.33–1.56 | 232 | 143 | 218–253 | 138–146 |
| merge_tree | 1.00 | 0.60 | −40% | 0.90–1.03 | 0.56–0.62 | 87 | 88 | 86–87 | 87–90 |
| chain | 0.54 | 0.28 | −47% | 0.51–0.54 | 0.27–0.29 | 50 | 50 | 50–50 | 50–51 |
| token | 1.11 | 0.53 | −53% | 1.08–1.14 | 0.51–0.54 | 50 | 50 | 50–50 | 50–50 |
| check | 6.09 | 3.10 | −49% | 5.89–6.44 | 2.90–3.17 | 230 | 231 | 229–231 | 230–231 |
| compile | 2.28 | 1.34 | −41% | 2.15–2.41 | 1.29–1.44 | 217 | 176 | 142–219 | 147–216 |
| compile_big | 10.94 | 6.08 | −44% | 10.87–11.34 | 5.75–6.29 | 278 | 218 | 196–279 | 144–273 |
| transform | 5.06 | 2.85 | −44% | 4.93–5.40 | 2.78–2.94 | 77 | 78 | 77–78 | 77–78 |
| play | 5.61 | 3.49 | −38% | 5.51–5.71 | 3.36–3.65 | 237 | 240 | 172–241 | 239–245 |
| simulate | 3.67 | 2.15 | −41% | 3.49–3.75 | 2.14–2.37 | 77 | 77 | 76–78 | 76–78 |
| friendship | 6.20 | 3.65 | −41% | 6.16–6.40 | 3.61–3.78 | 210 | 94 | 94–211 | 94–211 |
| coins | 3.49 | 2.10 | −40% | 3.46–3.53 | 2.07–2.13 | 105 | 106 | 105–225 | 106–106 |
| dcoins | 6.60 | 4.07 | −38% | 6.52–6.62 | 4.05–4.22 | 203 | 106 | 105–229 | 105–212 |
| bonds | 3.61 | 2.17 | −40% | 3.55–3.62 | 2.13–2.19 | 107 | 176 | 107–176 | 105–176 |

In eight programs the memory of one run differs from that of the next by up to 130 MB, on main and on the branch alike.  It depends on when the collector runs while the program loads.  So the medians for compile, compile_big, play, friendship, coins, dcoins, bonds and hanoi compare little.  In the other eleven the branch has at most 1 MB more than main, and in fib 81 less.

## An agent with waiting goals

`events_bench.dart` with `programs/tests/bench/events.glp`: many goals wait, and each event wakes one goal in a run of its own.  Microseconds an event, the median of five rounds, measured before the merge with today's main:

| goals waiting | main `2172ffc` | branch `098ed12b9` |
|---|---|---|
| 0 | 7.4 | 4.9 |
| 200 | 15.9 | 4.7 |
| 10,000 | 447.7 | 4.3 |

On main each event costs time for every goal that waits.

## The steps

Measured against main `2172ffc`; the runs and their table are in `steps/`.  Each step includes the steps before it.

| program | main, s | step 1 | steps 1–2 | steps 1–3 | steps 1–4 |
|---|---|---|---|---|---|
| nrev | 0.67 | −35% | −37% | −37% | −38% |
| qsort | 2.45 | −10% | −22% | −34% | −52% |
| primes | 3.15 | −5% | +0% | −12% | −39% |
| queens | 0.78 | −9% | −19% | −25% | −37% |
| fib | 1.47 | +16% | −5% | −13% | −24% |
| hanoi | 2.13 | −20% | −31% | −37% | −37% |
| merge_tree | 0.91 | −25% | −29% | −30% | −34% |
| chain | 0.52 | −35% | −25% | −26% | −27% |
| token | 1.11 | −17% | −19% | −25% | −39% |
| check | 6.65 | −12% | −28% | −34% | −51% |
| compile | 2.52 | −14% | −27% | −33% | −42% |
| compile_big | 12.14 | −13% | −22% | −29% | −42% |
| transform | 5.50 | −11% | −19% | −27% | −45% |
| play | 5.85 | −9% | −21% | −26% | −37% |
| simulate | 3.97 | −5% | −14% | −20% | −43% |
| friendship | 6.85 | −19% | −25% | −30% | −42% |
| coins | 3.85 | −16% | −23% | −30% | −40% |
| dcoins | 7.11 | −15% | −22% | −24% | −38% |
| bonds | 3.85 | −12% | −19% | −25% | −40% |

1. `f1f580464`: the tentative bindings of a clause are in arrays, and the commit makes no second map.
2. `1dc57b4db`: a goal in the queue is its own record, so no goal is found in a table by its number.
3. `47ed5a982`: a suspended goal is found by the lists on the variables, and the two maps of suspensions are gone.
4. `a50a7f554` and `64a25f3a9`: the suspension sets and the notes of the guards are in arrays, with an index past 16 entries; a search of a goal for its readers takes notes from the 256th term on.
5. `098ed12b9`: a run's lists of suspended goals and of the readers they wait for are made when they are read.
6. `6828b5909`: the record of a goal that ended lets go of its arguments.  Until then the collector kept dead stream elements in token and chain, 30 to 38 MB more than on main.

## Where the time goes now

Percent of the samples of the engine's thread, 997 a second, one run of each (`profile.json`).

| program | head | guards | clause control | dispatch | commit | body | spawn | scheduler | suspension | wake-up | kernels |
|---|---|---|---|---|---|---|---|---|---|---|---|
| nrev | 30 | 0 | 9 | 10 | 11 | 11 | 24 | 5 | 0 | 0 | 0 |
| qsort | 26 | 18 | 10 | 13 | 6 | 11 | 6 | 5 | 1 | 3 | 0 |
| primes | 21 | 28 | 8 | 14 | 5 | 14 | 3 | 3 | 1 | 2 | 0 |
| queens | 18 | 13 | 12 | 18 | 7 | 15 | 9 | 5 | 0 | 1 | 1 |
| fib | 20 | 16 | 9 | 12 | 5 | 19 | 9 | 6 | 2 | 1 | 1 |
| hanoi | 32 | 9 | 3 | 8 | 7 | 14 | 19 | 7 | 1 | 0 | 0 |
| merge_tree | 23 | 4 | 6 | 8 | 10 | 25 | 18 | 5 | 0 | 0 | 0 |
| chain | 25 | 0 | 12 | 12 | 15 | 7 | 17 | 10 | 0 | 0 | 0 |
| token | 35 | 0 | 18 | 13 | 10 | 3 | 8 | 8 | 3 | 1 | 0 |
| check | 26 | 17 | 7 | 15 | 5 | 8 | 11 | 8 | 1 | 1 | 1 |
| compile | 21 | 7 | 13 | 21 | 5 | 5 | 12 | 6 | 0 | 0 | 7 |
| compile_big | 24 | 23 | 9 | 13 | 5 | 6 | 10 | 6 | 0 | 0 | 2 |
| transform | 17 | 24 | 10 | 14 | 5 | 8 | 13 | 6 | 0 | 0 | 1 |
| play | 18 | 14 | 10 | 16 | 9 | 7 | 10 | 5 | 1 | 1 | 9 |
| simulate | 24 | 20 | 10 | 14 | 4 | 7 | 4 | 3 | 4 | 1 | 9 |
| friendship | 19 | 15 | 11 | 20 | 8 | 7 | 10 | 6 | 1 | 0 | 1 |
| coins | 18 | 18 | 11 | 19 | 11 | 6 | 10 | 5 | 1 | 1 | 1 |
| dcoins | 18 | 20 | 12 | 17 | 9 | 7 | 10 | 5 | 1 | 0 | 1 |
| bonds | 18 | 21 | 10 | 18 | 9 | 6 | 10 | 5 | 1 | 0 | 1 |
| **the ten real ones** | **20** | **18** | **10** | **17** | **7** | **7** | **10** | **5** | **1** | **1** | **3** |

Clause control is going from one clause to the next: clearing the tentative bindings and finding the next clause.  Dispatch is the loop over the instructions.

Hash maps and sets have 2 percent of the real programs now, against 22 to 25 before.  Most of that is in two guards' searches of large terms.  Making objects has 7, the collector and the runtime 9, dereferencing 9.

## The next try that the profile supports: the decision graph for the choice of clause

The choice of the clause has two thirds of the time of the ten real programs: head 20 percent, guards 18, dispatch 17, clause control 10.  A part of the dispatch and of the head is of the clause that reduces.

A goal tries 1.8 to 3.9 clauses for each reduction, one after the other, and each try starts from nothing.  To see what the tries that do not reduce cost, five programs ran with each such try made twice, in turn with the engine as it is (5 rounds, `twice.json`):

| program | time as it is, s | tries that fail, again | tries that fail or suspend, again |
|---|---|---|---|
| compile | 1.67 | +14% | +20% |
| transform | 3.16 | +13% | +33% |
| simulate | 2.36 | +16% | +46% |
| friendship | 4.04 | +12% | +29% |
| bonds | 2.36 | +15% | +38% |

So these tries cost 20 to 46 percent of the time, and a decision graph can save a part of that: it tests each argument and each guard once for all clauses.  This is an upper bound; the graph's own tests take time, and nothing of it is measured yet.

An index on first arguments alone reaches less: only 0.24 to 1.07 tries a reduction fail on such a test.

The other parts are smaller: spawn 10 percent, the commit 7, building the body 7, the scheduler 5, suspension and wake-up 2 together.  The head matching of the clause that reduces stays with a graph too.

## What changes in the code

- New files: `glp_runtime/lib/runtime/cells.dart` (a table and a set of cells in arrays) and `goal_record.dart` (a goal's record, and the table of the goals held).
- `GlpRuntime.suspended` is made from the lists on the variables when it is read.
- Removed from `GlpRuntime`: `clearWaitState`, `setWaitReader`, `getWaitReader`, `startWaitTimer`, `waitTimerFired`.  No code in the repository outside the engine calls them.
- `addGoal`, `goalEnded`, `releaseWait`, `armWait` and `beginWait` take a goal's record in place of its number.  The methods by number that the tests and the hosts use stay.
- No test of main was changed.  Six tests were added, `glp_runtime/test/heap/cells_test.dart` and `suspended_restore_test.dart`.
- The language, the instruction format, the format of the saved state and the papers do not change.

## What it could break

- The order in which `suspended` lists the goals and readers can differ from main's when more than 8 goals wait on one variable for another reader.  So the bytes of a saved state can differ in that order.  No order of waking differs.
- `DrainResult.suspendedGoals` and `blockingReaders` must be read before the machine runs on.
- The record of a goal that ended holds no arguments: code that keeps the record and reads them later finds none.

## Tests

- `dart test` in `glp_runtime`, on `6828b5909`: 3,051 tests, all pass.
- On `26735d4b7` the same tests, the sections of `test/run_all_tests.sh` and the cascade's records run now.
- Before the merge, on `098ed12b9`: the fast tier has the same result as main, 3,154 of 3,155 checks.  The one that failed, in Section OR, reads old commits that the clone did not have; it passes since they were fetched.  Section VG: 1,547 checks, all pass.  Section CAS: 44 of the 96 records checked, all as recorded.  Section SGLP: the four records of CSSN of 2026-10-25 fail on main and on the branch alike, since their printed programs are out of date.
- Not run: the Flutter tests and the network's (Sections QF and NET), since this machine has no Flutter, and Section DL.
