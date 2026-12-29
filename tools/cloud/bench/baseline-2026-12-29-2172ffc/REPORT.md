# The GLP engine of main at 2172ffc, measured

2026-12-29, by the thread "Measure GLP engine baseline" of Optimisation Grassroots.  No part of the engine was changed.

- Commit: main `2172ffc`.  Branch: `opt/baseline`.
- Machine: a cloud virtual machine, 4 cores of an Intel Xeon at 2.10 GHz, 15 GB, Linux 6.18.44.
- Dart 3.13.7, compiled ahead of time, as `bin/glpc` is.
- Runs: 10 of each classic program and 5 of each other one, each in a process of its own, nothing else running.
- The programs and how to run them: `../README.md`.

## Time, reductions, suspensions, memory

The time is the median of the runs.  It is the time of the goal, without loading.

The memory is the most that the process held, loading included.

| program | time, s | least | most | reductions | reductions a second | suspensions | memory, MB |
|---|---|---|---|---|---|---|---|
| nrev | 0.63 | 0.60 | 0.69 | 248,854 | 394,000 | 700 | 81 |
| qsort | 2.31 | 2.15 | 2.37 | 227,794 | 98,000 | 171,770 | 85 |
| primes | 3.00 | 2.87 | 3.15 | 244,761 | 82,000 | 229,760 | 77 |
| queens | 0.77 | 0.73 | 0.89 | 174,186 | 226,000 | 23,994 | 69 |
| fib | 1.36 | 1.31 | 1.57 | 231,836 | 170,000 | 46,366 | 203 |
| hanoi | 1.90 | 1.76 | 1.93 | 409,596 | 216,000 | 32,767 | 232 |
| merge_tree | 0.90 | 0.84 | 0.95 | 256,334 | 285,000 | 89 | 87 |
| chain | 0.52 | 0.51 | 0.77 | 254,754 | 489,000 | 1 | 50 |
| token | 1.07 | 1.05 | 1.32 | 255,403 | 239,000 | 252,601 | 50 |
| check | 5.78 | 5.33 | 6.09 | 1,279,006 | 221,000 | 271,075 | 229 |
| compile | 2.08 | 1.98 | 2.16 | 453,976 | 218,000 | 56,296 | 217 |
| compile_big | 10.25 | 9.68 | 11.23 | 2,180,566 | 213,000 | 244,470 | 218 |
| transform | 5.44 | 5.02 | 5.69 | 1,470,577 | 270,000 | 204,007 | 77 |
| play | 5.54 | 5.21 | 6.27 | 1,191,400 | 215,000 | 264,414 | 200 |
| simulate | 3.63 | 3.46 | 3.67 | 286,574 | 79,000 | 109,698 | 78 |
| friendship | 6.34 | 6.24 | 6.48 | 1,657,318 | 261,000 | 362,132 | 99 |
| coins | 3.53 | 3.47 | 3.58 | 855,761 | 242,000 | 195,229 | 105 |
| dcoins | 6.64 | 6.55 | 7.14 | 1,594,664 | 240,000 | 346,640 | 105 |
| bonds | 3.66 | 3.58 | 4.54 | 814,192 | 222,000 | 191,491 | 104 |

The reductions, the clause tries and the heap cells of a program were the same in every run.

From run to run the time of one program varied by 3 to 26 percent, the most against the least.  One program varied by 49: chain, with one slow run of ten.

So a gain of 10 percent needs several rounds, and medians.

The last four programs are the four of sGLP T18, on shorter courses:

- Friendship: 40 minutes of its course;
- Coins: 30 seconds;
- Denominated Coins: 150 seconds;
- Bonds: 4 hours.

The play, the simulation and these four end suspended, as they must.

## Where the time goes, by the engine's part

Percent of the samples of the engine's thread, 997 a second, one run of each.

| program | head | guards | commit | body | spawn | scheduler | suspension | wake-up | clause control | dispatch | kernels |
|---|---|---|---|---|---|---|---|---|---|---|---|
| nrev | 23 | 0 | 31 | 3 | 14 | 11 | 0 | 0 | 4 | 11 | 0 |
| qsort | 20 | 20 | 11 | 6 | 6 | 8 | 8 | 5 | 5 | 9 | 1 |
| primes | 17 | 28 | 9 | 12 | 3 | 5 | 7 | 2 | 6 | 11 | 0 |
| queens | 15 | 17 | 13 | 8 | 8 | 9 | 2 | 2 | 8 | 17 | 1 |
| fib | 13 | 22 | 11 | 8 | 8 | 11 | 5 | 4 | 6 | 11 | 1 |
| hanoi | 25 | 6 | 23 | 9 | 15 | 9 | 2 | 1 | 3 | 8 | 0 |
| merge_tree | 19 | 7 | 27 | 9 | 15 | 10 | 0 | 0 | 3 | 8 | 1 |
| chain | 21 | 0 | 33 | 4 | 13 | 8 | 0 | 0 | 6 | 15 | 0 |
| token | 26 | 0 | 22 | 1 | 6 | 11 | 14 | 3 | 8 | 9 | 0 |
| check | 16 | 18 | 14 | 5 | 10 | 11 | 7 | 3 | 5 | 11 | 1 |
| compile | 16 | 10 | 15 | 3 | 11 | 9 | 4 | 2 | 10 | 14 | 5 |
| compile_big | 19 | 18 | 13 | 4 | 9 | 8 | 7 | 2 | 6 | 12 | 1 |
| transform | 12 | 27 | 14 | 4 | 11 | 8 | 4 | 1 | 6 | 11 | 0 |
| play | 16 | 14 | 17 | 5 | 8 | 9 | 4 | 2 | 8 | 12 | 6 |
| simulate | 19 | 30 | 8 | 4 | 5 | 4 | 5 | 3 | 6 | 10 | 6 |
| friendship | 15 | 14 | 17 | 5 | 10 | 10 | 6 | 2 | 7 | 13 | 1 |
| coins | 15 | 17 | 17 | 5 | 9 | 8 | 5 | 2 | 9 | 13 | 1 |
| dcoins | 16 | 21 | 16 | 4 | 8 | 8 | 5 | 2 | 8 | 13 | 1 |
| bonds | 14 | 24 | 15 | 4 | 8 | 8 | 5 | 1 | 7 | 13 | 1 |

- head: matching a clause's head, tentative bindings included.
- commit: making the tentative bindings real, and finding the goals to wake.
- dispatch: reading the instructions, and the loop over them.

The time is spread over all the parts.

In the ten real programs (check to bonds) guards have 10 to 30 percent, head 12 to 19, commit 8 to 17, dispatch 10 to 14.

## Where the time goes, by the kind of work

| program | own code | hash maps | allocation | collector and runtime | dereferencing | write barriers | strings |
|---|---|---|---|---|---|---|---|
| nrev | 44 | 24 | 14 | 9 | 4 | 4 | 1 |
| qsort | 35 | 26 | 10 | 15 | 5 | 7 | 3 |
| primes | 42 | 24 | 13 | 4 | 7 | 5 | 5 |
| queens | 50 | 20 | 12 | 6 | 4 | 4 | 5 |
| fib | 38 | 20 | 8 | 19 | 7 | 5 | 2 |
| hanoi | 30 | 17 | 9 | 28 | 8 | 5 | 2 |
| merge_tree | 34 | 17 | 10 | 25 | 6 | 6 | 3 |
| chain | 45 | 27 | 16 | 2 | 3 | 4 | 3 |
| token | 39 | 34 | 13 | 2 | 4 | 5 | 2 |
| check | 41 | 25 | 10 | 11 | 6 | 5 | 2 |
| compile | 42 | 22 | 8 | 15 | 6 | 5 | 2 |
| compile_big | 44 | 25 | 9 | 8 | 8 | 4 | 2 |
| transform | 48 | 24 | 13 | 2 | 5 | 5 | 2 |
| play | 47 | 22 | 11 | 10 | 5 | 4 | 2 |
| simulate | 41 | 24 | 9 | 13 | 6 | 5 | 2 |
| friendship | 48 | 25 | 10 | 5 | 5 | 5 | 2 |
| coins | 48 | 25 | 11 | 5 | 4 | 5 | 2 |
| dcoins | 48 | 25 | 10 | 5 | 5 | 4 | 2 |
| bonds | 47 | 25 | 10 | 6 | 5 | 4 | 2 |

Hash maps and sets have 22 to 25 percent of each of the ten real programs.  On average over these ten, in percent of the time:

- the scheduler, whose table of goals is a hash map by the goal's number: 5.6 (drainWithStatus, _goal, releaseWait, goalRecordOf);
- the commit, which copies the tentative bindings from one hash map to another: 3.9;
- suspension and wake-up, which keep two maps of sets besides the lists on the variables: 4.1;
- the guards, which look for the variables of a term and the readers of the goal: 4.3.

## What each reduction does

Counts for one reduction, but where the column says otherwise.  The bytes are those of the compiled engine, by the collector's log.

| program | clause tries | an index would skip | bindings | guards | variables made | constants built | ground structures built, whole run | bytes made |
|---|---|---|---|---|---|---|---|---|
| nrev | 2.00 | 0.99 | 1.97 | 0.03 | 3.03 | 0.00 | 0 | 2,534 |
| qsort | 3.84 | 0.21 | 1.23 | 3.59 | 9.72 | 0.07 | 0 | 9,587 |
| primes | 5.75 | 0.96 | 1.92 | 11.47 | 21.10 | 3.76 | 0 | 18,291 |
| queens | 2.80 | 0.48 | 0.29 | 2.95 | 7.89 | 0.11 | 0 | 5,096 |
| fib | 2.72 | 0.52 | 0.20 | 2.60 | 5.52 | 0.20 | 0 | 4,573 |
| hanoi | 2.04 | 0.80 | 1.28 | 0.88 | 4.56 | 0.08 | 0 | 3,194 |
| merge_tree | 1.40 | 0.10 | 1.40 | 0.90 | 4.90 | 0.00 | 0 | 3,078 |
| chain | 2.00 | 0.99 | 1.97 | 0.04 | 3.05 | 0.00 | 0 | 2,486 |
| token | 3.99 | 0.99 | 1.96 | 0.08 | 4.11 | 0.00 | 0 | 5,629 |
| check | 1.98 | 0.44 | 0.68 | 0.24 | 3.11 | 0.06 | 0 | 3,892 |
| compile | 3.13 | 1.07 | 1.20 | 0.12 | 3.03 | 0.03 | 2 | 3,465 |
| compile_big | 2.61 | 0.81 | 0.90 | 0.16 | 3.19 | 0.03 | 3 | 3,668 |
| transform | 1.84 | 0.24 | 0.53 | 0.59 | 3.18 | 0.12 | 4 | 4,214 |
| play | 2.50 | 0.65 | 0.83 | 0.34 | 3.58 | 0.04 | 37 | 4,363 |
| simulate | 3.94 | 0.51 | 1.12 | 2.37 | 11.73 | 0.18 | 0 | 11,058 |
| friendship | 2.14 | 0.46 | 1.01 | 0.19 | 3.29 | 0.04 | 0 | 3,806 |
| coins | 2.51 | 0.65 | 0.96 | 0.18 | 3.41 | 0.03 | 0 | 4,265 |
| dcoins | 2.68 | 0.76 | 0.88 | 0.16 | 3.38 | 0.03 | 0 | 4,336 |
| bonds | 2.67 | 0.74 | 0.96 | 0.17 | 3.41 | 0.03 | 0 | 4,573 |

Of the bytes, the records of goals are 1 to 6 percent, and those of suspensions at most 1.  The cells, variables and terms are 6 to 28.  The rest are hash maps, sets, lists and their iterators, made and dropped within the reduction or soon after.

The kinds are counted under Dart's just-in-time compiler (`alloc.json`).  The shares are of the compiled engine's bytes.

The collector stops the engine for 2 to 10 percent of the time in the real programs, and for up to 24 in the classic ones (hanoi).

## The four cheap tries

### A larger reduction budget: no

The compiler of GLP prints no tail call: each goal of a body is spawned (`glp_runtime/lib/compiler/codegen.dart`).  The budget of 26 counts tail calls.  All 19 programs made 0 tail calls and yielded 0 times.  So a larger budget changes nothing.  Code T49 and GLP T23 found the same on 2026-12-26.

### Ground terms built once: no

Bodies build almost none: 0 to 37 ground structures in a whole run.  Constants are 0.03 to 0.18 a reduction in the real programs.

### Free lists for goal and suspension records: no

Eight programs ran with these records made twice, in turn with the engine as it is, 5 rounds.  This added 3 to 7 percent in the real programs.  A free list saves less than that, because taking a record from it and clearing it also takes time.

### Indexing for all procedures: weak

In the real programs 0.24 to 1.07 clause tries a reduction fail on a first test that an index would skip.  Doing them again added 3 to 9 percent.  So an index for all procedures saves about that, less the cost of the index.

| program | time as it is, s | failed tries again | records again |
|---|---|---|---|
| nrev | 0.598 | +8.2% | +6.6% |
| primes | 2.805 | +5.0% | +1.6% |
| hanoi | 1.742 | +16.4% | +13.1% |
| token | 1.040 | +8.0% | +5.0% |
| compile | 2.005 | +9.4% | +3.8% |
| transform | 4.946 | +3.4% | +7.4% |
| simulate | 3.348 | +3.9% | +2.9% |
| friendship | 6.055 | +8.1% | +6.9% |

What is done again finds its data in the processor's cache, so the true costs may be larger.

## What the profile supports

Take the hash maps out of the scheduler, the commit and the suspension.  They have about 14 percent of the time of the real programs.  Making them is also a part of the allocation, 8 to 13 percent of the time.

- A goal in the queue holds its own record, and no table by number is read.
- The commit binds from the list of tentative bindings, with no second map.
- A suspended goal is found by the lists on the variables, and the two maps go.

Each is a change inside the runtime, and programs behave as before.  No saving is measured yet.

## A fault found

`programs/p99/misc` does not load on main: `p91.glp`, line 17, the variable N of the first clause of kt/6 has no reader.  The benchmark queens loads `p90.glp` of that directory.
