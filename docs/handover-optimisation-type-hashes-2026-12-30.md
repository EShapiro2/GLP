# Handover: faster hashes of the declared types

By the thread "Speed up declared type hashes" of Optimisation Grassroots, 2026-12-30 07:00 UTC, at the move to another account.

## Where the work stands

- The branch is `opt/type-hashes-short`.  Its code is commit `5ca879544`, made from main at `99356dc60`.
- It answers Udi's word of 2026-12-30 05:56 UTC: an optimisation has to simplify and shorten the code.
- The older branch `opt/type-hashes`, `1d7ce9339`, is the first try.  This one replaces it.
- Udi has not approved a merge.

## The change

- Main builds and minimises an automaton for each declaration.
- The branch builds one for all the declarations of the scope, and minimises it once, in `type_identity.dart`.
- One construction serves a declaration, a type and an opaque instance.
- One extra is back, in 2 lines: declarations with equal automata are hashed once.

## The lines

Of `glp_runtime/lib`, against main:

| Version | Added | Removed | Net |
|---|---|---|---|
| `opt/type-hashes`, the first try | 224 | 8 | +216 |
| GLP T24's, `d1510ac02` | 268 | 121 | +147 |
| `opt/type-hashes-short` | 74 | 133 | -59 |

The tests grow by 86 lines on this branch, and by 182 on GLP T24's.

## The times

Machine: 4 cores, Linux, Dart 3.13.7.  Each time is a median.  Each version is on main at `99356dc60`.

A load, one start of the REPL that loads the program and quits:

| Program | Loads of each | main | GLP T24's | short | Time saved by short | Part of GLP T24's gain kept |
|---|---|---|---|---|---|---|
| `programs/gsc` | 10 | 5.86 s | 4.06 s | 4.25 s | 27% | 89% |
| Bonds, `platform.glp` | 10 | 7.74 s | 6.48 s | 6.65 s | 14% | 86% |
| Gigs, `platform.glp` | 4 | 33.19 s | 15.03 s | 16.25 s | 51% | 93% |

The hashes, the median of 3 runs:

| Program | main | GLP T24's | short |
|---|---|---|---|
| `programs/gsc` | 1,823 ms | 157 ms | 294 ms |
| Bonds | 1,319 ms | 126 ms | 243 ms |
| Gigs | 18,226 ms | 1,594 ms | 2,958 ms |

## The tests

- The hashes, main's against the branch's: every `.glp` file and project of `programs/` and the 78 platforms of `cascade/`, 1,683 loads.  990 loads succeed, and their 317,420 hashes are equal.  The refusals are equal too.
- `dart test` of `test/analysis`, `wire`, `module`, `engine`, `engine_v2` and `compiler`: 2,074 passed, 0 failed.
- The fast tier, sections TY to P: 1,105 passed, 0 failed.

## Not finished

Stopped at Udi's word of 2026-12-30 06:58 UTC:

- The rest of `dart test`: 455 passed and 0 failed when it was stopped.
- The sections J to APPS of the fast tier: 723 checks passed and 0 failed when they were stopped, in Section APPS.
- The sections GF, GSC, CALC, GCE and OR have no result.
- The sections VG, CAS, SGLP, QF, NET and DL were not started.

## The next step

1. Run `dart test` in `glp_runtime`, and `bash test/run_fast.sh`, on this branch.  Section GSC takes over 15 minutes, and the suite needs `xxd`.
2. If they pass, give the coordinator the two tables above for the suggestion to Coordination Grassroots.  GLP T24 owns the part, and Code T50 merges.
