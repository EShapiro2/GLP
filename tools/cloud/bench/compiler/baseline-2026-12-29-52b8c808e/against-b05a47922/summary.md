# A cycle of the compiler of contracts to vGLP

Made by tools/cloud/bench/compiler/cycle.py on 2026-12-29 22:24 UTC, in 614 seconds.

- before: GLP b05a479220f4db09b7c2e322c5c4ce92b1320115
- after: GLP 52b8c808ec0bd0e3e3dcd9537b5bb78ab5780be8

For each act taken is the run less its load, over the acts taken.  The simulated seconds are from the event of a request to its act, the mean of the acts taken.

## Friendship

| Measure | Before | After | Change |
|---|---|---|---|
| Wall seconds for each act taken | 0.5043 | 0.1406 | -72.1 % |
| User seconds for each act taken | 0.5046 | 0.1391 | -72.4 % |
| Reductions for each act taken | 117,646 | 27,396 | -76.7 % |
| Messages for each act taken | 4.406 | 4.067 | -7.7 % |
| Simulated seconds from request to act | 1,117 | 373.4 | -66.6 % |
| Load, wall seconds | 13.1 | 14.5 | +10.7 % |
| Run, wall seconds | 221.9 | 73.69 | -66.8 % |
| Reductions | 48,715,491 | 11,542,413 | -76.3 % |
| Messages | 1,824 | 1,712 | -6.1 % |
| Taken: acquaint | 340 | 340 | none |
| Taken: befriend | 57 | 64 | +12.3 % |
| Taken: establish | 17 | 17 | none |
| Refused: befriend | 32 | 42 | +31.2 % |
| Refused: establish | 17 | 17 | none |
| Acts taken | 414 | 421 | +1.7 % |
| Acts refused | 49 | 59 | +20.4 % |
| Requests open at the end | 24 | 7 | -70.8 % |
| Requests that no question took | 0 | 0 | none |
| Largest memory, MB | 141 | 212 | +50.4 % |

**The two copies do not take and refuse the same acts, so the numbers for each act are not of the same work.**

## Bonds

| Measure | Before | After | Change |
|---|---|---|---|
| Wall seconds for each act taken | 1.29 | 0.6189 | -52.0 % |
| User seconds for each act taken | 1.304 | 0.6316 | -51.6 % |
| Reductions for each act taken | 277,812 | 129,692 | -53.3 % |
| Messages for each act taken | 3.652 | 3.652 | none |
| Simulated seconds from request to act | 0 | 0 | none |
| Load, wall seconds | 15.99 | 16.47 | +3.0 % |
| Run, wall seconds | 130.8 | 71.55 | -45.3 % |
| Reductions | 24,726,869 | 11,543,525 | -53.3 % |
| Messages | 325 | 325 | none |
| Taken: acquaint | 3 | 3 | none |
| Taken: deposit | 4 | 4 | none |
| Taken: establish | 3 | 3 | none |
| Taken: introduce | 6 | 6 | none |
| Taken: issue | 9 | 9 | none |
| Taken: pay | 1 | 1 | none |
| Taken: pay_issuer | 19 | 19 | none |
| Taken: redeem | 6 | 6 | none |
| Taken: redeem_coin_against_bond | 6 | 6 | none |
| Taken: release | 10 | 10 | none |
| Taken: swap | 22 | 22 | none |
| Refused: establish | 63 | 63 | none |
| Refused: redeem | 1 | 1 | none |
| Refused: redeem_bond | 9 | 9 | none |
| Refused: redeem_bond_against_bond | 4 | 4 | none |
| Refused: redeem_coin_against_bond | 3 | 3 | none |
| Refused: swap | 2 | 2 | none |
| Acts taken | 89 | 89 | none |
| Acts refused | 82 | 82 | none |
| Requests open at the end | 0 | 0 | none |
| Requests that no question took | 0 | 0 | none |
| Largest memory, MB | 177 | 213 | +20.3 % |

The two copies take and refuse the same acts.

## Denominated-Coins

| Measure | Before | After | Change |
|---|---|---|---|
| Wall seconds for each act taken | 0.4637 | 0.2189 | -52.8 % |
| User seconds for each act taken | 0.4633 | 0.217 | -53.2 % |
| Reductions for each act taken | 104,199 | 43,761 | -58.0 % |
| Messages for each act taken | 3.549 | 3.549 | none |
| Simulated seconds from request to act | 0 | 0 | none |
| Load, wall seconds | 17.24 | 16.92 | -1.9 % |
| Run, wall seconds | 112.8 | 62.02 | -45.0 % |
| Reductions | 21,466,403 | 9,015,614 | -58.0 % |
| Messages | 731 | 731 | none |
| Taken: acquaint | 3 | 3 | none |
| Taken: deposit | 15 | 15 | none |
| Taken: establish | 3 | 3 | none |
| Taken: first_issue | 3 | 3 | none |
| Taken: introduce | 27 | 27 | none |
| Taken: pay | 17 | 17 | none |
| Taken: pay_issuer | 56 | 56 | none |
| Taken: redeem | 19 | 19 | none |
| Taken: release | 27 | 27 | none |
| Taken: return | 2 | 2 | none |
| Taken: swap | 34 | 34 | none |
| Refused: establish | 96 | 96 | none |
| Refused: redeem | 8 | 8 | none |
| Refused: swap | 4 | 4 | none |
| Acts taken | 206 | 206 | none |
| Acts refused | 108 | 108 | none |
| Requests open at the end | 0 | 0 | none |
| Requests that no question took | 0 | 0 | none |
| Largest memory, MB | 212 | 135 | -36.3 % |

The two copies take and refuse the same acts.

## Coins

| Measure | Before | After | Change |
|---|---|---|---|
| Wall seconds for each act taken | 0.507 | 0.2798 | -44.8 % |
| User seconds for each act taken | 0.5076 | 0.2771 | -45.4 % |
| Reductions for each act taken | 114,166 | 50,592 | -55.7 % |
| Messages for each act taken | 4.478 | 4.478 | none |
| Simulated seconds from request to act | 0 | 0 | none |
| Load, wall seconds | 16.49 | 17.77 | +7.8 % |
| Run, wall seconds | 84.43 | 55.26 | -34.5 % |
| Reductions | 15,303,195 | 6,782,460 | -55.7 % |
| Messages | 600 | 600 | none |
| Taken: acquaint | 26 | 26 | none |
| Taken: deposit | 6 | 6 | none |
| Taken: establish | 10 | 10 | none |
| Taken: introduce | 10 | 10 | none |
| Taken: issue | 10 | 10 | none |
| Taken: pay | 8 | 8 | none |
| Taken: pay_issuer | 20 | 20 | none |
| Taken: redeem | 3 | 3 | none |
| Taken: release | 11 | 11 | none |
| Taken: return | 1 | 1 | none |
| Taken: swap | 29 | 29 | none |
| Refused: establish | 45 | 45 | none |
| Refused: introduce | 1 | 1 | none |
| Refused: redeem | 19 | 19 | none |
| Refused: release | 2 | 2 | none |
| Refused: swap | 4 | 4 | none |
| Acts taken | 134 | 134 | none |
| Acts refused | 71 | 71 | none |
| Requests open at the end | 0 | 0 | none |
| Requests that no question took | 0 | 0 | none |
| Largest memory, MB | 118 | 134 | +13.6 % |

The two copies take and refuse the same acts.

## The cascade, cascade.sh --check

| Measure | Before | After | Change |
|---|---|---|---|
| children, wall seconds | 155.3 | 102.5 | -34.0 % |
| friendship, wall seconds | 37.84 | 37.09 | -2.0 % |
| coins, wall seconds | 43.15 | 44.44 | +3.0 % |
| groups, wall seconds | 39.11 | 38.84 | -0.7 % |
| bonds, wall seconds | 21.71 | 21.94 | +1.1 % |
| denominated_coins, wall seconds | 21.05 | 22.17 | +5.3 % |
