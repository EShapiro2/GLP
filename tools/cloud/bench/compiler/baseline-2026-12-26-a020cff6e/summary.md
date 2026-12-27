# The performance of the compiler of contracts to vGLP

Made by tools/cloud/bench/compiler/compare.py on 2026-12-26 17:38 UTC, 3 repetitions, the median of them.

The machine: Intel(R) Xeon(R) Processor @ 2.10GHz, 4 cores, Linux; Dart SDK version: 3.13.7 (stable) (Thu Oct 22 14:28:57 2026 -0700) on "linux_x64".

- before: GLP a020cff6e759ef563974ba327e69fb46de6aba7b

Per act taken is the run less its load, over the acts taken.

## Friendship, until 6 hours, seed 1

| Measure | Median |
|---|---|
| Wall seconds for each act taken | 0.2973 |
| User seconds for each act taken | 0.2993 |
| Reductions for each act taken | 86,580 |
| Messages for each act taken | 4.765 |
| Simulated seconds from request to act, the mean of all acts | 435.3 |
| Simulated seconds from request to act, the median of acquaint | 0 |
| Simulated seconds from request to act, the median of befriend | 2,149 |
| Load, wall seconds | 9.87 |
| Load, user seconds | 11.16 |
| Run, wall seconds | 105.9 |
| Run, user seconds | 107.8 |
| Reductions | 27,974,928 |
| Messages | 1,539 |
| Tries | 34,278,183 |
| Acts taken | 323 |
| Acts refused | 41 |
| Requests open at the end | 50 |
| Largest memory, MB | 126 |

## Friendship, until 6 hours, seed 2

| Measure | Median |
|---|---|
| Wall seconds for each act taken | 0.2976 |
| User seconds for each act taken | 0.2998 |
| Reductions for each act taken | 88,027 |
| Messages for each act taken | 4.727 |
| Simulated seconds from request to act, the mean of all acts | 357.4 |
| Simulated seconds from request to act, the median of acquaint | 0 |
| Simulated seconds from request to act, the median of befriend | 2,605 |
| Simulated seconds from request to act, the median of unfriend | 1,811 |
| Load, wall seconds | 9.57 |
| Load, user seconds | 10.79 |
| Run, wall seconds | 131.6 |
| Run, user seconds | 133.7 |
| Reductions | 36,101,930 |
| Messages | 1,938 |
| Tries | 44,059,466 |
| Acts taken | 410 |
| Acts refused | 57 |
| Requests open at the end | 50 |
| Largest memory, MB | 137 |

## Coins, until 3 minutes, seed 1

| Measure | Median |
|---|---|
| Wall seconds for each act taken | 0.3736 |
| User seconds for each act taken | 0.3776 |
| Reductions for each act taken | 103,739 |
| Messages for each act taken | 4.746 |
| Simulated seconds from request to act, the mean of all acts | 0 |
| Load, wall seconds | 11.19 |
| Load, user seconds | 12.85 |
| Run, wall seconds | 53.78 |
| Run, user seconds | 55.9 |
| Reductions | 11,835,744 |
| Messages | 541 |
| Tries | 14,631,887 |
| Acts taken | 114 |
| Acts refused | 63 |
| Requests open at the end | 0 |
| Largest memory, MB | 113 |

## Coins, until 3 minutes, seed 2

| Measure | Median |
|---|---|
| Wall seconds for each act taken | 0.3366 |
| User seconds for each act taken | 0.3315 |
| Reductions for each act taken | 89,069 |
| Messages for each act taken | 4.363 |
| Simulated seconds from request to act, the mean of all acts | 0 |
| Load, wall seconds | 11.31 |
| Load, user seconds | 12.91 |
| Run, wall seconds | 49.35 |
| Run, user seconds | 50.37 |
| Reductions | 10,069,794 |
| Messages | 493 |
| Tries | 12,424,799 |
| Acts taken | 113 |
| Acts refused | 43 |
| Requests open at the end | 0 |
| Largest memory, MB | 212 |

## Denominated-Coins, until 15 minutes, seed 1

| Measure | Median |
|---|---|
| Wall seconds for each act taken | 0.354 |
| User seconds for each act taken | 0.3539 |
| Reductions for each act taken | 97,055 |
| Messages for each act taken | 3.543 |
| Simulated seconds from request to act, the mean of all acts | 0 |
| Load, wall seconds | 12.66 |
| Load, user seconds | 14.48 |
| Run, wall seconds | 73.91 |
| Run, user seconds | 75.7 |
| Reductions | 16,791,916 |
| Messages | 613 |
| Tries | 20,884,026 |
| Acts taken | 173 |
| Acts refused | 80 |
| Requests open at the end | 0 |
| Largest memory, MB | 124 |

## Denominated-Coins, until 15 minutes, seed 2

| Measure | Median |
|---|---|
| Wall seconds for each act taken | 0.3675 |
| User seconds for each act taken | 0.3684 |
| Reductions for each act taken | 102,927 |
| Messages for each act taken | 3.536 |
| Simulated seconds from request to act, the mean of all acts | 0 |
| Load, wall seconds | 11 |
| Load, user seconds | 12.4 |
| Run, wall seconds | 76.79 |
| Run, user seconds | 78.34 |
| Reductions | 18,425,401 |
| Messages | 633 |
| Tries | 22,956,558 |
| Acts taken | 179 |
| Acts refused | 66 |
| Requests open at the end | 0 |
| Largest memory, MB | 134 |

## Bonds, until 2 days, seed 1

| Measure | Median |
|---|---|
| Wall seconds for each act taken | 1.331 |
| User seconds for each act taken | 1.35 |
| Reductions for each act taken | 352,524 |
| Messages for each act taken | 3.779 |
| Simulated seconds from request to act, the mean of all acts | 0 |
| Load, wall seconds | 11.53 |
| Load, user seconds | 13.11 |
| Run, wall seconds | 216.5 |
| Run, user seconds | 221 |
| Reductions | 54,290,364 |
| Messages | 582 |
| Tries | 68,355,548 |
| Acts taken | 154 |
| Acts refused | 117 |
| Requests open at the end | 0 |
| Largest memory, MB | 175 |

## Bonds, until 2 days, seed 2

| Measure | Median |
|---|---|
| Wall seconds for each act taken | 1.745 |
| User seconds for each act taken | 1.767 |
| Reductions for each act taken | 467,197 |
| Messages for each act taken | 4.181 |
| Simulated seconds from request to act, the mean of all acts | 0 |
| Load, wall seconds | 11.88 |
| Load, user seconds | 13.26 |
| Run, wall seconds | 252.7 |
| Run, user seconds | 257.1 |
| Reductions | 64,474,823 |
| Messages | 577 |
| Tries | 81,181,185 |
| Acts taken | 138 |
| Acts refused | 135 |
| Requests open at the end | 0 |
| Largest memory, MB | 181 |

## The size of the platforms, in bytes

| Measure | Median |
|---|---|
| Friendship, platform.vglp | 451,887 |
| Friendship, platform.glp | 316,524 |
| Coins, platform.vglp | 485,546 |
| Coins, platform.glp | 376,912 |
| Denominated-Coins, platform.vglp | 490,157 |
| Denominated-Coins, platform.glp | 386,579 |
| Bonds, platform.vglp | 501,317 |
| Bonds, platform.glp | 401,769 |

## The cascade, cascade.sh --check

| Measure | Median |
|---|---|
| friendship, wall seconds | 28.01 |
| friendship, user seconds | 31.09 |
| groups, wall seconds | 31.95 |
| groups, user seconds | 34.83 |
| coins, wall seconds | 31.74 |
| coins, user seconds | 35.13 |
| bonds, wall seconds | 18.2 |
| bonds, user seconds | 21.27 |
| children, wall seconds | 121.1 |
| children, user seconds | 136.8 |
| community_market, wall seconds | 567.2 |
| community_market, user seconds | 686 |

The contracts run once: community_market.
