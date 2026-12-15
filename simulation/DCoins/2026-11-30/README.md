# A market on Denominated Coins under sGLP, 2026-11-30

Three records of the Denominated Coins contract (GCC, Section 2; `cascade/Denominated-Coins/Denominated-Coins.txt`) run as an everyday market on its own canonical platform, `cascade/Denominated-Coins/platform.glp` at `b8f8f103`, by the harness of every canonical platform, each made by `programs/sglp/lbm/dcoins/record.sh` from the owner's source `programs/sglp/lbm/DCoins_sglp.glp` with the census in place: 3, 6 and 10 persons, 30 simulated minutes, seed 1.  What the persons do, and how to replay the records, is in `programs/sglp/lbm/dcoins/README.md`.  Nobody fails.

It is the Coins market of `simulation/Coins/2026-11-29/` (EShapiro2/GLP#205) with every coin Dollar-denominated: First issue in Dollars, then Issue; each person's service priced in Dollars and paid in their own coins, a Dollar a coin (Pricing); Redeem as the Denomination clause's "a Dollar-denominated coin the bearer accepts".

Every act of the contract takes effect in every record: Establish, Acquaint, Introduce, First issue, Issue (persons_6, persons_10), Swap, Pay, Deposit, Release, Return, Pay issuer and Redeem.  A service is done when its price in the seller's coins reaches the seller, by Pay issuer or by an escrow deposit released in full (`replay.py`, which writes each record's `measures.json`).

| Record | Persons | Services | Via escrow | Deposits (released / returned) | Swaps | Redeems | Pays | Introductions | Acquaints | Refused | Coins issued |
|---|---|---|---|---|---|---|---|---|---|---|---|
| persons_3 | 3 | 125 | 25 | 35 (25 / 9) | 68 | 38 | 33 | 43 | 3 | 19 | 60 |
| persons_6 | 6 | 229 | 41 | 50 (41 / 8) | 133 | 105 | 92 | 95 | 15 | 40 | 170 |
| persons_10 | 10 | 338 | 65 | 78 (65 / 13) | 225 | 156 | 150 | 139 | 42 | 117 | 350 |

Every coin issued is in a wallet or in escrow at the end ($60, $170 and $350 of debt), and no identifier is held twice.

## Refused acts

| Record | Redeem guessed wrong | Knowing one way | Partner short | Too early or out of date | All |
|---|---|---|---|---|---|
| persons_3 | 8 | 0 | 3 | 8 | 19 |
| persons_6 | 32 | 2 | 0 | 6 | 40 |
| persons_10 | 101 | 8 | 1 | 7 | 117 |

- Redeem guessed wrong: the issuer held none of the seller's coins (`unable([], [], [])` at the issuer).
- Knowing one way: Introduce makes Bob know Carol, not Carol know Bob; Swap, Deposit and Release need both.  Against the Coins market (10, 52 at 6 and 10 persons) these persons acquaint the other side when an act is refused for that reason, and an escrow holder acquaints the beneficiary before Release.
- Partner short: a Swap asked the seller for coins of its own it did not hold.
- Too early or out of date: an Acquaint of a person not yet established, or an act on coins the person's last act had already moved.

## What the contract leaves open

- Denomination (Denominated Coins:2) lets Alice redeem "by one Dollar": the platform has no act for it, so a coin is redeemed only against another coin.
- Denomination is Alice's duty, but Redeem is the holder's act alone, and blind: the holder names the coin to take without seeing Alice's wallet.  Most refused acts are such guesses.
- Pay issuer needs no consent and names no offering, so Pricing's "for her offerings" leaves no trace on the platform; the service is recorded only by the simulation.
- Issue is unbounded: Alice may issue any number of her coins at any time.

## The records

Each holds what `programs/sglp/cva/record.sh` writes (`DCoins_sglp.glp` as run, `profiles.glp`, `population.glp`, `1.log`, `1.draw`, `manifest.md`), `measures.json`, and `summary.md`.  `cva/record.sh --check` passes on persons_3 (3 min 57 s).
