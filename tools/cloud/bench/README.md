# Benchmarks of the GLP engine

`cases.json` has the programs, each with its goal, its input and what it measures, in three groups:

- `classic`: nine concurrent logic programs, from `programs/book`, `programs/p99` and `programs/tests/bench`.
- `real`: six runs of the programs of this repository: the checker of schemas, the vGLP compiler (twice), sGLP's transformation, a play of CSSN, and sGLP's simulation of the social graph.
- `platform`: the four programs of sGLP T18 (Friendship, Coins, Denominated Coins, Bonds), on shorter courses.

Each run is a process of its own.  Its input is fixed, so its reductions, clause tries, heap cells and status are the same at each run, and the scripts check it.

## Run

From this directory, with `dart` on the path and `dart pub get` done in `glp_runtime`:

    python3 -I run_cases.py 5                          every case, five rounds
    python3 -I run_cases.py 5 compile friendship       two cases
    python3 -I run_cases.py 5 --tree ../../.. --tree ../../../../glp-try --out r.json

The last compares two trees.  Each round runs each case once on each tree, one after the other.  Compare trees only within one such run, by medians: the speed of a machine changes from hour to hour.

Run nothing else on the machine meanwhile.

## Add a program

Add a case to `cases.json`:

- `load`: the files or directories to load, from `programs/`;
- `goal`: the goal, or `goal_file`: a file of `inputs/`;
- `group`, `what`, and `limit`, the largest number of reductions, if the goal needs more than the default.

A platform with recorded persons is a case with `platform`: `platforms.py` has its course and writes its program.

## Count and profile

`count_cases.py` counts what the engine does: tries, suspensions, bindings, terms built, tries that an index would save.  It also runs a program with one kind of work done twice; the time this adds is about what that work costs.  It works in a copy of the tree with `probe.patch` applied, and its head has the two commands that make it.

`profile_cases.py` samples the compiled engine with Linux `perf`, and reads the log of Dart's collector.

## Results

One directory for each measurement, named by its date and its commit of main.  `baseline-2026-12-29-2172ffc/REPORT.md` is the first.
