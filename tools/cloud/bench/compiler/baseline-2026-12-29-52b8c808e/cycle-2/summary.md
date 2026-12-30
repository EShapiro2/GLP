# A cycle of the compiler of contracts to vGLP

Made by tools/cloud/bench/compiler/cycle.py on 2026-12-29 22:15 UTC, in 527 seconds.

- before: GLP 52b8c808ec0bd0e3e3dcd9537b5bb78ab5780be8
- after: GLP 52b8c808ec0bd0e3e3dcd9537b5bb78ab5780be8

For each act taken is the run less its load, over the acts taken.  The simulated seconds are from the event of a request to its act, the mean of the acts taken.

## Friendship

| Measure | Before | After | Change |
|---|---|---|---|
| Wall seconds for each act taken | 0.1437 | 0.147 | +2.3 % |
| User seconds for each act taken | 0.142 | 0.1456 | +2.5 % |
| Reductions for each act taken | 27,396 | 27,396 | none |
| Messages for each act taken | 4.067 | 4.067 | none |
| Simulated seconds from request to act | 373.4 | 373.4 | none |
| Load, wall seconds | 13.95 | 14.27 | +2.3 % |
| Run, wall seconds | 74.45 | 76.17 | +2.3 % |
| Reductions | 11,542,413 | 11,542,413 | none |
| Messages | 1,712 | 1,712 | none |
| Taken: acquaint | 340 | 340 | none |
| Taken: befriend | 64 | 64 | none |
| Taken: establish | 17 | 17 | none |
| Refused: befriend | 42 | 42 | none |
| Refused: establish | 17 | 17 | none |
| Acts taken | 421 | 421 | none |
| Acts refused | 59 | 59 | none |
| Requests open at the end | 7 | 7 | none |
| Requests that no question took | 0 | 0 | none |
| Largest memory, MB | 211 | 212 | +0.5 % |

The two copies take and refuse the same acts.

## Bonds

| Measure | Before | After | Change |
|---|---|---|---|
| Wall seconds for each act taken | 0.8969 | 0.8715 | -2.8 % |
| User seconds for each act taken | 0.8928 | 0.8631 | -3.3 % |
| Reductions for each act taken | 129,692 | 129,692 | none |
| Messages for each act taken | 3.652 | 3.652 | none |
| Simulated seconds from request to act | 0 | 0 | none |
| Load, wall seconds | 19.64 | 19.88 | +1.2 % |
| Run, wall seconds | 99.46 | 97.44 | -2.0 % |
| Reductions | 11,543,525 | 11,543,525 | none |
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
| Largest memory, MB | 137 | 179 | +30.7 % |

The two copies take and refuse the same acts.

## Denominated-Coins

| Measure | Before | After | Change |
|---|---|---|---|
| Wall seconds for each act taken | 0.2435 | 0.2565 | +5.3 % |
| User seconds for each act taken | 0.2405 | 0.2547 | +5.9 % |
| Reductions for each act taken | 43,761 | 43,761 | none |
| Messages for each act taken | 3.549 | 3.549 | none |
| Simulated seconds from request to act | 0 | 0 | none |
| Load, wall seconds | 17.33 | 17.24 | -0.5 % |
| Run, wall seconds | 67.49 | 70.08 | +3.8 % |
| Reductions | 9,015,614 | 9,015,614 | none |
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
| Largest memory, MB | 138 | 196 | +42.0 % |

The two copies take and refuse the same acts.

## Coins

| Measure | Before | After | Change |
|---|---|---|---|
| Wall seconds for each act taken | 0.2097 | 0.2091 | -0.3 % |
| User seconds for each act taken | 0.2123 | 0.2101 | -1.1 % |
| Reductions for each act taken | 50,592 | 50,592 | none |
| Messages for each act taken | 4.478 | 4.478 | none |
| Simulated seconds from request to act | 0 | 0 | none |
| Load, wall seconds | 14.84 | 14.59 | -1.7 % |
| Run, wall seconds | 42.94 | 42.61 | -0.8 % |
| Reductions | 6,782,460 | 6,782,460 | none |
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
| Largest memory, MB | 116 | 122 | +5.2 % |

The two copies take and refuse the same acts.

## The cascade, cascade.sh --check

| Measure | Before | After | Change |
|---|---|---|---|
| children, wall seconds | 129.9 | 129.9 | -0.0 % |
| friendship, wall seconds | 59.58 | 57.59 | -3.3 % |
| coins, wall seconds | 47.87 | 47.59 | -0.6 % |
| groups, wall seconds | 45.61 | 43.71 | -4.2 % |
| bonds, wall seconds | 26.42 | 27.09 | +2.5 % |
| denominated_coins, wall seconds | 21.18 | 20.97 | -1.0 % |
