# The new pipeline and the original one, measured on 2026-12-30

By the thread "Compare speed of new and original pipelines", 2026-12-30 16:00 UTC. The new one is measured at GLP 068d9d233, after the correction of that day.

## What was compared

- **Original**: the compiler of GLP 52b8c808e, as it stands on GLP main 03eed7586, with the contracts of main and their records in `cascade/`.
- **New**: the compiler and the platform of GLP 068d9d233 (branch `IVMAT-cvgi-107`), with the contracts of `new-cascade` 3db823130.
- **Engine**: that of 068d9d233 on both sides. Between it and main only the type checker, the parser, the linker, the vGLP compiler and one line of the engine differ.
- **Machine**: one container of 4 cores, both sides in one session. No phone was measured.
- **Requests**: one course for each contract, three agents, each person says yes. `course.py` writes each act once and prints it for both sides. Each act of the course was taken on both sides.
- Reductions and messages are of one run. Times and memory are the median of three runs, one at a time, with nothing else running.
- **In a scratch copy only**, the patch of the lists that waits for Udi's yes is applied, since the new compiler refuses the contracts without it.
- The old benchmark `cycle.py` runs under sGLP, and the new compiler prints no interface for sGLP. So both sides ran under a new driver in plain GLP, and these times are not to be set beside those of 2026-12-29.

## Before the correction

At 1188c4915 the agent found the candidates of a volition again at each input. A Swap of Coins took 59,190 reductions, Redeem bond 65,481, the course of Coins 163,118, and that of Bonds 445,050. At 068d9d233 they take 26,044, 34,046, 105,018 and 295,192. This report found the cause, and IVMAT T4 corrected it.

## Compile

| | Friendship | Coins | Denominated Coins | Bonds |
|---|---|---|---|---|
| Original, with its check | 13.9 s | 15.2 s | 15.4 s | 15.9 s |
| New, with its check | 7.7 s | 9.4 s | 10.1 s | 10.4 s |
| Original, without its check | 9.7 s | 10.5 s | 10.9 s | 11.1 s |
| New, without its check | 7.6 s | 9.3 s | 9.9 s | 10.2 s |
| New, without its check, agent only | 6.9 s | 9.1 s | 9.8 s | 10.2 s |
| The check, original | 4.3 s | 4.7 s | 4.5 s | 4.8 s |
| The check, new | 0.12 s | 0.16 s | 0.21 s | 0.25 s |
| Plays, original | 9.3 s | 11.0 s | none | none |
| Reading the contract (as_read), original | 4.2 s | 4.6 s | 4.4 s | 4.4 s |

- The check is the check of the contract against the Calculus: in the original `compile_contract` of `programs/gsc`, in GLP, which also prints the transactions, and in the new one `gcsas.py`, in Python.
- The original reads the contract by `as_read`, which its compiler needs (`cascade.sh`, line 385). So it stays in the row without the check. An earlier count of this day took it for a part of the check, and had the original faster without the check, 5.5 to 6.8 s. That was wrong.
- Most of the time of `as_read` and `compile_contract` is the load of `programs/gsc`, as each is a program run on its own.
- The compile times of the new one have the term and the app, where no row says otherwise.
- The time of the check of the new one was measured at 1188c4915, and `gcsas.py` is the same at 068d9d233.
- The plays are left out of all rows but their own.
- By the plan a change of time under 10 percent does not count. So without the check, Denominated Coins (9 percent) and Bonds (8 percent) take the same time in both.

The steps, median of three, are in `steps.txt`.

## Load and run

| | Friendship | Coins | Denominated Coins | Bonds |
|---|---|---|---|---|
| Reductions of the course, original | 160,629 | 368,073 | 403,740 | 511,018 |
| Reductions of the course, new | 32,463 | 105,018 | 113,401 | 295,192 |
| Messages of the course, original | 31 | 55 | 55 | 67 |
| Messages of the course, new | 26 | 59 | 59 | 78 |
| Load, original | 3.9 s | 4.5 s | 4.6 s | 4.5 s |
| Load, new | 1.6 s | 2.3 s | 2.5 s | 2.5 s |
| One act of the course, original | 59 ms | 58 ms | 69 ms | 62 ms |
| One act of the course, new | 17 ms | 24 ms | 22 ms | 37 ms |
| The same act 30 times, original | 23 ms | 38 ms | 46 ms | 40 ms |
| The same act 30 times, new | 12 ms | 13 ms | 16 ms | 25 ms |
| Memory, original | 85 MB | 97 MB | 99 MB | 97 MB |
| Memory, new | 78 MB | 79 MB | 79 MB | 94 MB |
| Load, new, with its app | 2.3 s | 3.4 s | 3.6 s | 4.0 s |

- An act is the whole of it, at all the agents. The same act is Befriend and Unfriend in turn, or a payment of one coin.
- The load has no app but in the last row. The original computes its buttons in Dart, so it has no such row.
- In every row of load and of repeated acts, the largest of the three times is at most 1.15 times the smallest.

Swap and the redemptions, 20 times each, median of three:

| | Original | New |
|---|---|---|
| Swap of Coins | 168 ms (165 to 169) | 44 ms (42 to 52) |
| Swap of Bonds | 186 ms (180 to 207) | 55 ms (49 to 65) |
| Redeem of Coins | 117 ms (111 to 119) | 47 ms (44 to 49) |
| Redeem bond, and coin against bond | 84 ms (61 to 115) | 76 ms (73 to 77) |

The last row shows no difference, since the spread of the original is larger than the difference. Its reductions are 22,137 in the original and 23,913 in the new one.

## Each act

### Friendship

| Act | Reductions, original | Reductions, new | Messages, original | Messages, new |
|---|---|---|---|---|
| Join | 2,969 | 3,142 | 0 | 0 |
| Join | 2,970 | 3,168 | 0 | 0 |
| Join | 2,971 | 3,172 | 0 | 0 |
| Acquaint | 25,763 | 3,877 | 7 | 5 |
| Acquaint | 26,226 | 4,295 | 7 | 6 |
| Introduce | 30,526 | 2,628 | 8 | 4 |
| Befriend | 22,748 | 6,540 | 3 | 5 |
| Befriend | 22,885 | 3,572 | 3 | 3 |
| Unfriend | 22,904 | 2,015 | 3 | 3 |
| **The whole course** | 160,629 | 32,463 | 31 | 26 |

### Coins

| Act | Reductions, original | Reductions, new | Messages, original | Messages, new |
|---|---|---|---|---|
| Join | 3,412 | 2,278 | 0 | 0 |
| Join | 3,413 | 2,296 | 0 | 0 |
| Join | 3,414 | 2,299 | 0 | 0 |
| Acquaint | 27,566 | 4,270 | 7 | 5 |
| Acquaint | 28,029 | 4,771 | 7 | 6 |
| Introduce | 35,819 | 3,572 | 10 | 6 |
| Acquaint | 23,361 | 4,437 | 3 | 5 |
| Issue | 5,695 | 1,301 | 0 | 0 |
| Issue | 5,690 | 1,309 | 0 | 0 |
| Issue | 5,660 | 1,308 | 0 | 0 |
| Swap | 47,210 | 26,044 | 3 | 11 |
| Pay | 23,457 | 4,712 | 3 | 3 |
| Pay | 24,336 | 6,492 | 5 | 6 |
| Pay issuer | 18,712 | 4,669 | 3 | 3 |
| Deposit | 26,498 | 5,013 | 3 | 3 |
| Release | 27,677 | 5,631 | 5 | 3 |
| Return | 27,090 | 4,181 | 3 | 3 |
| Redeem | 30,367 | 20,381 | 3 | 5 |
| **The whole course** | 368,073 | 105,018 | 55 | 59 |

### Denominated Coins

| Act | Reductions, original | Reductions, new | Messages, original | Messages, new |
|---|---|---|---|---|
| Join | 3,450 | 2,278 | 0 | 0 |
| Join | 3,451 | 2,296 | 0 | 0 |
| Join | 3,452 | 2,299 | 0 | 0 |
| Acquaint | 27,686 | 4,270 | 7 | 5 |
| Acquaint | 28,149 | 4,771 | 7 | 6 |
| Introduce | 36,059 | 3,572 | 10 | 6 |
| Acquaint | 23,481 | 4,437 | 3 | 5 |
| First issue | 7,622 | 1,418 | 0 | 0 |
| First issue | 7,618 | 1,426 | 0 | 0 |
| First issue | 7,587 | 1,425 | 0 | 0 |
| Issue | 7,561 | 1,589 | 0 | 0 |
| Swap | 52,627 | 28,342 | 3 | 11 |
| Pay | 26,335 | 5,115 | 3 | 3 |
| Pay | 25,781 | 6,981 | 5 | 6 |
| Pay issuer | 20,280 | 5,065 | 3 | 3 |
| Deposit | 29,763 | 5,421 | 3 | 3 |
| Release | 29,234 | 6,071 | 5 | 3 |
| Return | 29,148 | 4,503 | 3 | 3 |
| Redeem | 33,789 | 22,068 | 3 | 5 |
| **The whole course** | 403,740 | 113,401 | 55 | 59 |

### Bonds

| Act | Reductions, original | Reductions, new | Messages, original | Messages, new |
|---|---|---|---|---|
| Join | 3,610 | 3,345 | 0 | 0 |
| Join | 3,611 | 3,363 | 0 | 0 |
| Join | 3,612 | 3,366 | 0 | 0 |
| First time | 0 | 2,145 | 0 | 0 |
| First time | 0 | 2,153 | 0 | 0 |
| First time | 0 | 2,154 | 0 | 0 |
| Acquaint | 28,629 | 8,628 | 7 | 5 |
| Acquaint | 29,145 | 9,838 | 7 | 6 |
| Introduce | 37,420 | 7,137 | 10 | 6 |
| Acquaint | 24,190 | 8,890 | 3 | 5 |
| Issue | 5,961 | 2,659 | 0 | 0 |
| Issue | 5,956 | 2,667 | 0 | 0 |
| Issue | 5,926 | 2,666 | 0 | 0 |
| Swap | 48,800 | 36,465 | 3 | 11 |
| Pay | 24,591 | 7,520 | 3 | 3 |
| Pay | 25,604 | 11,774 | 5 | 6 |
| Pay issuer | 19,704 | 7,957 | 3 | 3 |
| Deposit | 27,810 | 7,765 | 3 | 3 |
| Release | 28,856 | 8,386 | 5 | 3 |
| Return | 28,111 | 6,940 | 3 | 3 |
| Redeem | 31,577 | 29,183 | 3 | 5 |
| Issue | 6,340 | 3,552 | 0 | 0 |
| Issue | 6,620 | 3,828 | 0 | 0 |
| Redeem coin against bond | 32,069 | 28,405 | 3 | 6 |
| Redeem bond | 33,696 | 34,046 | 3 | 5 |
| Redeem coin against bond | 13,308 | 15,846 | 3 | 3 |
| Redeem bond against bond | 35,088 | 34,460 | 3 | 5 |
| **The whole course** | 511,018 | 295,192 | 67 | 78 |

Join is Establish in the original, and the undertaking of each contract in the new.

## Growth

Reductions of one act as the state grows, agents only.

| | Original | New |
|---|---|---|
| Pay 1 coin of 5 | 22,276 | 3,979 |
| Pay 1 coin of 80 | 41,851 | 3,979 |
| Pay 50 coins of 100 | 185,368 | 3,980 |
| Pay 1 coin, coins of 1 issuer | 23,038 | 4,597 |
| Pay 1 coin, coins of 8 issuers | 28,401 | 8,279 |
| Befriend, 1 contact | 21,997 | 3,547 |
| Befriend, 12 contacts | 26,344 | 9,377 |

The original lists each coin by its identifier, and the new one counts the coins of an issuer.

## The buttons of the app

The new app computes its buttons in GLP, and the original computes them in Dart. Both find the values of every button again: the new one at each change of the state, the original at each draw of the tab (`glp_multiagent/lib/ui_runtime/named_widgets.dart:1495`, `_waysOf`).

| Contacts | New: a payment with the app, two phones on one machine | Its reductions | Original: one draw of the tab |
|---|---|---|---|
| 1 | 120 ms (100 to 130) | 37,321 | 33 ms |
| 4 | 284 ms (282 to 317) | 87,431 | 53 ms |
| 8 | 1,041 ms (1,029 to 1,084) | 278,809 | 67 ms |

- From 1 to 8 contacts the new one grows 8.7 times, and the original 2 times.
- The two columns of time are not of one kind. The new one is the whole payment in GLP, with no drawing. The original is one draw in Dart, in debug mode, with the drawing.
- The agents take about 4,000 of the 37,321 reductions. The app takes the rest.

## Where the new one takes more

1. **The app with many contacts**, as the table above has it.
2. **Messages of a Swap**: 11 against 3. 2 are of a second attempt, since both machines start one when Bob consents. 6 are of Name issuer, of the new clause Ask of Digital Coins, which each machine tries once after the first Swap. In the repeated Swaps it is 3 against 3.
3. **Messages of a redemption**: 5 against 3. A request of Redeem is first tried as a Swap, since both have one volition, as the paper has it. So Bob is asked, though Redeem needs no consent of Bob's. This was run.
4. **Redeem coin against bond**, the second: 15,846 reductions against 13,308.

## The compilers, in lines

| | Original | New |
|---|---|---|
| Compiler, the new one at 1188c4915 | 19,380 | 6,006 |
| Agent and app that go into each program | in the compiler | 2,269 |
| Procedures by hand for some contracts | not counted | 2,516, in 59 files |
| Check of a contract | 16,572 in GLP | `gcsas.py`, about 4,500 in Python |

## The contracts that each compiles

- Original: `cascade/` has 96 records, and 78 have a program in GLP. The compiler refuses the other 18, since they have no pragmas (six of them were read).
- New: 104 contracts were compiled with the app, at 1188c4915. 92 compiled in this measurement, and 94 compile with the whole patch of the lists. The reasons of the 12 are by IVMAT T4 (2026-12-30 16:23 UTC), who ran the two of item 1:
  1. Digital Websites and Public Websites compile, at GLP 016d6d9e5 with the contracts of `digital-revision` a21a9e985. The patch of the lists had rejects in the scratch copy of this measurement, and this was the fault.
  2. Digital Gossip, Digital Matching, Anonymous Matching, Free Matching, Digital Promoted Gossip and Promoted Matching have an open parameter. Such a contract has no app by design, and its subcontracts have one.
  3. Anonymous Rendezvous lacks one line of its pragmas.
  4. Digital Relay is suspended.
  5. Digital Ads and Digital Shareholding Corporation lack one algorithm each.
- Four at a time, the median of the 104 is 25 s, 26 of them take over 60 s, and the largest takes 260 s. `all-104-new.tsv` has each time.
- Size of the program of Digital Community Market: 2.16 MB in the original, 1.93 MB in the new one with its app.

- At 068d9d233 the contracts with an Organisation, as Community Market, need the pragmas of `digital-revision` 9aafc29ac. The contracts measured here are older, so Community Market was compiled at 1188c4915.

## One large contract

Community Market, compiled once in each, one after the other with nothing else running. The new one is at 1188c4915.

| | Original | New, with its app |
|---|---|---|
| Compile, with the check | 430 s | 146 s |
| Compile, without the check | 366 s | 109 s |
| The compiler of the original | 323 s | |
| Memory | 295 MB | 330 MB |

The check of the new one takes 37 s (37 to 40, three runs), for the contract and the 19 it rests on. The steps are in `large.txt`. The original has no plays for this contract.

## What each checks

- Original: the verdict of the checker on each contract, plays with scripted persons for some, and simulations under sGLP.
- New: the checker of the Calculus on each contract (104 contracts, 0 faults), and a check of each test run against the definition of a run in the IVMAT paper (`test.sh`).

## The contracts differ

- Coins are counted in the new one, and listed by identifier in the original.
- The new contracts have Undertake in place of Establish. Digital Coins has a new clause, Ask, by which a machine names the issuers.
- Digital Bonds has the time of the machine as an act.

## Commands

The programs are in `programs/` beside this file. `mk.sh` makes the test programs, `peract.py CONTRACT` the reductions and messages, `run3.py 3` the times, `acts3.py` the times of Swap and the redemptions, `grow.py KIND` the growth, `compile3.sh ROUND` the compile times, `app8.py` the app, `check3.sh` the check of the new one, `all.sh` the 104 contracts, `report3.py` the tables. `NEWROOT` names the worktree of the new one, and `TAG` the run. `large.sh` the large contract. They need the worktrees that `mk.sh` names.
