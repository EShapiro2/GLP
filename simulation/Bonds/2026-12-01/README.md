# A market with bonds on Bonds under sGLP, 2026-12-01

Three records of the Bonds contract (`programs/currencies/bonds/Bonds.txt`; GB, *Grassroots Bonds*) run as an everyday market in which people also finance each other, on its own canonical platform, `cascade/Bonds` at main `d9da83507`, by the harness of every canonical platform, each made by `programs/sglp/lbm/bonds/record.sh` from the owner's source `programs/sglp/lbm/Bonds_sglp.glp` with the census in place: 3, 6 and 10 persons, six simulated days, seed 1.  What the persons do, and how to replay the records, is in `programs/sglp/lbm/bonds/README.md`.  Nobody fails.

The platform's today is the simulated day, so bonds mature during the run: each person's bonds are due on its short day (1 or 2) and its long day (3, 4 or 5).  `cva/record.sh --check` re-runs the first simulated day; its times on this branch, in the project's container, are in the last column.

Every act of the contract takes effect in every record: Establish, Acquaint, Introduce, Issue, Swap, Pay, Deposit, Release, Return, Pay issuer, Redeem, Redeem coin against bond, Redeem bond and Redeem bond against bond.

| Record | Persons | Goods | Via escrow | Bonds issued | Bonds bought | Bonds repaid | Rolled over | Coins handed back for bonds | Coins issued | `--check` |
|---|---|---|---|---|---|---|---|---|---|---|
| persons_3 | 3 | 149 | 26 | 18 | 25 | 37 | 6 | 27 | 70 | 126 s |
| persons_6 | 6 | 232 | 36 | 36 | 47 | 81 | 14 | 61 | 190 | 198 s |
| persons_10 | 10 | 367 | 58 | 48 | 72 | 117 | 28 | 83 | 410 | 392 s |

- Every coin and every bond issued is in a wallet or in escrow at the end, and no identifier is held twice.
- A bond repaid goes back to its issuer, who may sell it again (Swap) and redeem it again; so a bond is repaid more than once over the six days, and more bonds are repaid than were issued.
- A person issues its bonds once, while it holds its first 20 coins alone; in the 10-person record two persons had traded before and issued none.

## Refused acts

Matched non-Establish refusals, a refusal of the same proposal within 60 seconds of its request, classified by `replay.py` (`cause`):

| Record | Bond not mature | Redemption guessed wrong | Partner short | Missing knowing | Too early or out of date | All |
|---|---|---|---|---|---|---|
| persons_3 | 27 | 55 | 33 | 0 | 11 | 126 |
| persons_6 | 59 | 186 | 93 | 9 | 6 | 353 |
| persons_10 | 74 | 347 | 160 | 20 | 6 | 607 |

- Bond not mature: Redeem bond or Redeem bond against bond refused for `le(num('Day'), num('Today'))`: the person has no clock and tries before the bond's day.
- Redemption guessed wrong: a Redeem, Redeem coin against bond or Redeem bond against bond refused at the issuer with no atom missing; the issuer held no note of the kind asked for (its own coin, or its bond of that day).
- Partner short: a Swap refused by the other side; for an investment, the issuer had sold its bonds of that day.
- Missing knowing and too early or out of date: as in the Coins market.

## The records

Each holds what `programs/sglp/cva/record.sh` writes (`Bonds_sglp.glp` as run, `profiles.glp`, `population.glp`, `1.log`, `1.draw`, `manifest.md`), `measures.json`, and `summary.md`.  Recording took 28, 106 and 212 minutes.
