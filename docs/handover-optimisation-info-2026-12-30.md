# Handover of info/2, 2026-12-30 06:59 UTC

By the thread "Add GLP time and memory predicates" of Optimisation Grassroots. The project restarts under another account.

## The state

1. The branch is opt/info. Its code is at 0e19e29bf, which has main 99356dc60 merged. This handover is the only later commit.
2. info(M, N) assigns N the present value of a measure of the machine: cpu_time, peak_memory, reductions or heap.
3. The type Measure and info/2 are in programs/self.glp. The kernel '_info' is in glp_runtime/lib/runtime/body_kernels.dart. The one counter of the reductions is in runtime.dart.
4. programs/tests/bench/measure.glp measures a computation in GLP. Its head says how to use it.
5. The lines against main: 119 added and 19 removed. The engine and self.glp grow by 24 net.
6. Four benchmarks show no slowdown: fib, token, nrev and primes.

## The tests at 0e19e29bf

1. Passed: 3,073 Dart tests, and the sections TY to N4, O to ZG, APPS, GF, RM to SG, GSC, CALC, GCE and OR, 3,167 checks.
2. Passed: the 115 checks of test_sglp.sh, 5 recorded simulations and 9 records of the cascade.
3. Section VG was stopped by the restart, after "CVA calcs". 1,351 of about 1,591 checks had passed, and none had failed. The earlier form of info/2, 00bea9fad, passed all of VG and DL.
4. Not run: QF, NET, DL, 87 records of the cascade and 23 recorded simulations.
5. The four CSSN simulations of 2026-10-25 fail on main 5c7b85938 too.
6. Section OR needs the whole git history: run git fetch --unshallow first. Sections MB and SL need xxd.

## The next step

1. Run VG and DL at 0e19e29bf, or on its merge with the main of that day.
2. Bring the counts in the suggestion up to date. The suggestion, the text for the paper and the list for the harness are in docs/optimisation of Grassroots-Project-Overview.
3. The coordinator of Optimisation sends the suggestion and the text to the coordinator of Coordination Grassroots.
4. The code goes to main with Udi's yes to the text, and Code merges it.

No scheduled task and no run of this thread is left.
