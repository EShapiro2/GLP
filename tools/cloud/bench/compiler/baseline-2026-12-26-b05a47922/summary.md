# A cycle of the compiler of contracts to vGLP

Made by tools/cloud/bench/compiler/cycle.py on 2026-12-26 22:39 UTC, in 494 seconds.

- before: GLP b05a479220f4db09b7c2e322c5c4ce92b1320115, with 1 files changed
- after: GLP b05a479220f4db09b7c2e322c5c4ce92b1320115

For each act taken is the run less its load, over the acts taken.  The simulated seconds are from the event of a request to its act, the mean of the acts taken.

## Friendship

| Measure | Before | After | Change |
|---|---|---|---|
| Wall seconds for each act taken | 0.3775 | 0.3787 | +0.3 % |
| User seconds for each act taken | 0.3736 | 0.3751 | +0.4 % |
| Reductions for each act taken | 117,646 | 117,646 | none |
| Messages for each act taken | 4.406 | 4.406 | none |
| Simulated seconds from request to act | 1,117 | 1,117 | none |
| Load, wall seconds | 10 | 10.35 | +3.5 % |
| Run, wall seconds | 166.3 | 167.1 | +0.5 % |
| Reductions | 48,715,491 | 48,715,491 | none |
| Messages | 1,824 | 1,824 | none |
| Taken: acquaint | 340 | 340 | none |
| Taken: befriend | 57 | 57 | none |
| Taken: establish | 17 | 17 | none |
| Refused: befriend | 32 | 32 | none |
| Refused: establish | 17 | 17 | none |
| Acts taken | 414 | 414 | none |
| Acts refused | 49 | 49 | none |
| Requests open at the end | 24 | 24 | none |
| Requests that no question took | 0 | 0 | none |
| Largest memory, MB | 206 | 144 | -30.1 % |

The two copies take and refuse the same acts.

## Bonds

| Measure | Before | After | Change |
|---|---|---|---|
| Wall seconds for each act taken | 1.044 | 1.047 | +0.3 % |
| User seconds for each act taken | 1.036 | 1.038 | +0.2 % |
| Reductions for each act taken | 277,812 | 277,812 | none |
| Messages for each act taken | 3.652 | 3.652 | none |
| Simulated seconds from request to act | 0 | 0 | none |
| Load, wall seconds | 11.95 | 11.7 | -2.1 % |
| Run, wall seconds | 104.9 | 104.9 | +0.0 % |
| Reductions | 24,726,869 | 24,726,869 | none |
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
| Largest memory, MB | 222 | 149 | -32.9 % |

The two copies take and refuse the same acts.

## Denominated-Coins

| Measure | Before | After | Change |
|---|---|---|---|
| Wall seconds for each act taken | 0.3732 | 0.385 | +3.2 % |
| User seconds for each act taken | 0.3708 | 0.3815 | +2.9 % |
| Reductions for each act taken | 104,199 | 104,199 | none |
| Messages for each act taken | 3.549 | 3.549 | none |
| Simulated seconds from request to act | 0 | 0 | none |
| Load, wall seconds | 12.67 | 12.09 | -4.6 % |
| Run, wall seconds | 89.54 | 91.41 | +2.1 % |
| Reductions | 21,466,403 | 21,466,403 | none |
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
| Largest memory, MB | 218 | 219 | +0.5 % |

The two copies take and refuse the same acts.

## Coins

| Measure | Before | After | Change |
|---|---|---|---|
| Wall seconds for each act taken | 0.4282 | 0.4119 | -3.8 % |
| User seconds for each act taken | 0.4251 | 0.4126 | -2.9 % |
| Reductions for each act taken | 114,166 | 114,166 | none |
| Messages for each act taken | 4.478 | 4.478 | none |
| Simulated seconds from request to act | 0 | 0 | none |
| Load, wall seconds | 12.38 | 12.16 | -1.8 % |
| Run, wall seconds | 69.76 | 67.35 | -3.5 % |
| Reductions | 15,303,195 | 15,303,195 | none |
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
| Largest memory, MB | 216 | 165 | -23.6 % |

The two copies take and refuse the same acts.

## The cascade, cascade.sh --check

| Measure | Before | After | Change |
|---|---|---|---|
| children, wall seconds | 148 | 144.4 | -2.4 % |
| friendship, wall seconds | 36.26 | 35.41 | -2.3 % |
| coins, wall seconds | 37.95 | 36.77 | -3.1 % |
| groups, wall seconds | 37.11 | 36.7 | -1.1 % |
| bonds, wall seconds | 20.84 | 21.37 | +2.5 % |
| denominated_coins, wall seconds | 19.83 | 19.34 | -2.5 % |
