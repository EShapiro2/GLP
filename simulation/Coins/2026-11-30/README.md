# A market on Coins under sGLP, 2026-11-30

Three records of the Coins contract (`programs/currencies/coins/Coins.txt`) run as an everyday market on its own canonical platform, over the tag `cascade/Coins/2026-11-30` (`6631c9e9`), by the harness of every canonical platform, each made by `programs/sglp/lbm/coins/record.sh` from the owner's source `programs/sglp/lbm/Coins_sglp.glp` with the census and the horizon in place: 3 persons for 30 simulated minutes, 6 for 20 and 10 for 10, seed 1, so that each record's check runs in under ten minutes.  What the persons do, and how to replay the records, is in `programs/sglp/lbm/coins/README.md`.  Nobody fails.

They replace the records of 2026-11-29 (EShapiro2/GLP#205, commit `66c3fe12544fc9eefd00d841652d9d38135d5cbc`), which ran on `cascade/Coins` as a directory.  Since then a person acquaints the other after a refused Swap, Deposit or Release (Knowledge:2 Acquaint makes knowing both ways, Introduce one way; Calculus's answer to Grassroots-Audit#256, finding 1), and does not again ask an issuer whose refused Redeem showed it held none of the seller's coins (GC, "The Graph of Holdings"; Currencies' answer, finding 2).

Every act of the contract takes effect in every record: Establish, Acquaint, Introduce, Issue, Swap, Pay, Deposit, Release, Return, Pay issuer and Redeem.  A good is given when its price in the seller's coins reaches the seller, by Pay issuer or by an escrow deposit released in full (`replay.py`, which writes each record's `measures.json`).

| Record | Persons | Minutes | Goods | Via escrow | Deposits (released / returned) | Swaps | Redeems | Pays | Introductions | Acquaints | Coins issued | `--check` |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| persons_3 | 3 | 29 | 151 | 25 | 32 (25 / 7) | 65 | 28 | 29 | 45 | 8 | 70 | 239 s |
| persons_6 | 6 | 20 | 150 | 26 | 35 (26 / 9) | 89 | 45 | 58 | 56 | 20 | 170 | 385 s |
| persons_10 | 10 | 10 | 81 | 18 | 25 (18 / 6) | 74 | 27 | 41 | 46 | 49 | 270 | 329 s |

Every coin issued is in a wallet or in escrow at the end, and no identifier is held twice.  The `--check` times are `programs/sglp/cva/record.sh --check` run on this branch, in the project's container.

## Refused acts

A refused act is one the platform turned down because something the contract requires was not true at that moment.  The counts are the non-Establish refusals matched to their requests (a refusal of the same proposal within 60 seconds), classified by `replay.py` (`cause`); the last column counts the non-Establish refusal lines of the log no request was matched to.

| Record | Redeem guessed wrong | Missing knowing | Partner short | Too early or out of date | Matched | Unmatched |
|---|---|---|---|---|---|---|
| persons_3 | 5 | 0 | 2 | 5 | 12 | 0 |
| persons_6 | 24 | 3 | 0 | 7 | 34 | 2 |
| persons_10 | 38 | 14 | 0 | 6 | 58 | 3 |

- Redeem guessed wrong: refused at the issuer with no atom missing (`unable([], [], [])`); the issuer held none of the seller's coins.
- Missing knowing: refused for a missing `knows(...)` (Swap, Deposit, Introduce), or a Release, refused at the holder's own machine with no reason given.
- Partner short: a Swap refused by the seller, short of coins of its own.
- Too early or out of date: an Acquaint of a person not yet established, or an act on coins the person's last act had already moved.

## The records

Each holds what `programs/sglp/cva/record.sh` writes (`Coins_sglp.glp` as run, `profiles.glp`, `population.glp`, `1.log`, `1.draw`, `manifest.md`), `measures.json`, and `summary.md`.
