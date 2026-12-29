# Handover: Measure GLP engine baseline (Optimisation Grassroots)

Written 2026-12-29 after the thread's 1st compaction.  Branch `opt/baseline`, off main `2172ffc`.

## The task

Stage 1 of the plan Udi approved (2026-12-29 22:29 UTC): benchmarks, a measurement of main's engine, a profile, and a verdict on each cheap try: a larger reduction budget; free lists for goal and suspension records; ground terms built once; indexing for all procedures.  No optimisation in this stage.

## What is here

- `cases.json`, `run_cases.py`, `engine_bench.dart`: the 20 cases and the timed run.
- `platforms.py`: writes the four programs of sGLP T18 on shorter courses.
- `count_cases.py`, `probe.patch`: counters inside the engine, and runs that do one kind of work twice.
- `profile_cases.py`: samples of the compiled engine, and the collector's log.
- `baseline-2026-12-29-2172ffc/`: the results.

## Found so far

- Compiled programs make no tail call, so the reduction budget is never used.
- Ground structures are almost never built in bodies.
- Real programs fail 0.24 to 1.07 clause tries per reduction on a first test that an index would skip.
- `programs/p99/misc` does not load on `2172ffc`: `p99/misc/p91:kt/6`, line 17, variable N has no reader.

## Next

1. The profile of all 20 cases.
2. The runs that do work twice: `count_cases.py twice`.
3. The report in the thread.  Then the thread waits for Udi.
