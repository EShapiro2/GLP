# A market on Coins under sGLP, 2026-11-29

Three records of the Coins contract (`programs/currencies/coins/Coins.txt`) run as an everyday market on its own canonical platform, `cascade/Coins/platform.glp` at `84b75410`, by the harness of every canonical platform, each made by `programs/sglp/lbm/coins/record.sh` from the owner's source `programs/sglp/lbm/Coins_sglp.glp` with the census in place: 3, 6 and 10 persons, 30 simulated minutes, seed 1.  What the persons do, and how to replay the records, is in `programs/sglp/lbm/coins/README.md`.  Nobody fails.

Every act of the contract takes effect in every record: Establish, Acquaint, Introduce, Issue, Swap, Pay, Deposit, Release, Return, Pay issuer and Redeem.  A good is given when its price in the seller's coins reaches the seller, by Pay issuer or by an escrow deposit released in full (`replay.py`, which writes each record's `measures.json`).

| Record | Persons | Goods | Via escrow | Deposits (released / returned) | Swaps | Redeems | Pays | Introductions | Acquaints | Refused | Coins issued |
|---|---|---|---|---|---|---|---|---|---|---|---|
| persons_3 | 3 | 120 | 35 | 38 (35 / 3) | 61 | 34 | 29 | 43 | 9 | 31 | 60 |
| persons_6 | 6 | 214 | 50 | 69 (50 / 18) | 130 | 77 | 74 | 88 | 31 | 48 | 180 |
| persons_10 | 10 | 328 | 67 | 85 (67 / 17) | 215 | 137 | 154 | 140 | 55 | 130 | 320 |

Every coin issued is in a wallet or in escrow at the end, and no identifier is held twice.

## Refused acts

A refused act is one the platform turned down because something the contract requires was not true at that moment.

| Record | Redeem guessed wrong | Knowing one way | Partner short | Too early or out of date | All |
|---|---|---|---|---|---|
| persons_3 | 10 | 0 | 3 | 18 | 31 |
| persons_6 | 31 | 10 | 0 | 7 | 48 |
| persons_10 | 69 | 52 | 1 | 8 | 130 |

- Redeem guessed wrong: the issuer held none of the seller's coins (`unable([], [], [])` at the issuer).
- Knowing one way: Introduce makes Bob know Carol, not Carol know Bob; Swap, Deposit and Release need both to know each other (`unable([knows(...)], ...)`, and the escrow friend's Release refused at its own machine).
- Partner short: a Swap asked the seller for coins of its own it did not hold.
- Too early or out of date: an Acquaint of a person not yet established, or an act on coins the person's last act had already moved.

## The records

Each holds what `programs/sglp/cva/record.sh` writes (`Coins_sglp.glp` as run, `profiles.glp`, `population.glp`, `1.log`, `1.draw`, `manifest.md`), `measures.json`, and `summary.md`.  `cva/record.sh --check` passes on each (2 min 46 s for persons_3).
