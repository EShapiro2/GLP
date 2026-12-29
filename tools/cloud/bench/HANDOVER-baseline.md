# Handover: Measure GLP engine baseline (Optimisation Grassroots)

Written 2026-12-29 after the thread's 1st compaction.  Branch `opt/baseline`, off main `2172ffc`.

## The task

Stage 1 of the plan Udi approved (2026-12-29 22:29 UTC): benchmarks, a measurement of main's engine, a profile, and a verdict on each cheap try: a larger reduction budget; free lists for goal and suspension records; ground terms built once; indexing for all procedures.  No optimisation in this stage.

## What is here

- `cases.json`, `run_cases.py`, `engine_bench.dart`: the 19 cases and the timed run.
- `platforms.py`: writes the four programs of sGLP T18 on shorter courses.
- `count_cases.py`, `probe.patch`: counters inside the engine, and runs that do one kind of work twice.
- `profile_cases.py`: samples of the compiled engine, and the collector's log.
- `alloc_cases.py`, `alloc_bench.dart`: the bytes made, by kind of record.
- `README.md`: how to run, and how to add a program.
- `baseline-2026-12-29-2172ffc/REPORT.md`: the report; the other files there are its data.

## Where it stands

The stage is done and reported in the thread.  The report has the table, the profile and the verdicts: the budget, ground terms and free lists no, indexing weak.  It recommends taking the hash maps out of the scheduler, the commit and the suspension.

## Next

The thread waits for Udi.  He may name more programs: add each to `cases.json`.  When the GLP predicates for processor time and memory of the thread "Add GLP time and memory predicates" work, what can be in GLP moves there.
