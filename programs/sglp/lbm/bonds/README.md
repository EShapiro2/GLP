# A market with bonds on Bonds under sGLP

The Bonds contract (`programs/currencies/bonds/Bonds.txt`; GB, *Grassroots Bonds: Financing by the People, for the People*) simulated as an everyday market in which people also finance each other, on the pattern of the Coins market (`programs/sglp/lbm/coins/`): stochastic persons in place of people on the canonical CVA platform the cascade compiles from Bonds' schemas, `cascade/Bonds/platform.glp`, by the harness of every canonical platform, `programs/sglp/cva/`.  What the clauses permit the platform enforces; what a person chooses to do is the stochastic person's menu, `programs/sglp/lbm/Bonds_sglp.glp`.  Nobody fails.

Bonds inherits Coins, so every act of Coins is used, and the three redemptions Bonds adds.  A bond is a note of type `bond(Day)`, Day its maturity; a bond is mature when Day is at most the platform's today, the day of the simulated clock (the harness sets the machine's clock; the platform reads the date in whole days).  A run is therefore days long: six simulated days, a decision about every 30 minutes.

## What the persons do

- The Coins market, as in `programs/sglp/lbm/coins/README.md`: each sells one good priced in their own coins (Coins:3 Pricing), and is paid in them (Pay issuer), one time in five through escrow (Deposit, Release, Return); a buyer short of the seller's coins swaps for them (Swap) or redeems a third person's coin against one of the seller's (Redeem); people acquaint, introduce and hand each other coins (Acquaint, Introduce, Pay).
- Issue: 20 coins of one's own (Issue), then, holding its first coins alone, 3 bonds due on its short day and 3 due on its long day (alice days 1 and 4, bob 2 and 5, carol 1 and 3, dave 2 and 4, erin 1 and 5, frank 2 and 3, grace 1 and 4, heidi 2 and 5, ivan 1 and 3, judy 2 and 4).  A note's identifier is a number drawn from the tick's seed.
- Invest: swap a coin of one's own for a bond of a person one knows, due its short or long day (Notes:2 Swap, the issuer consenting).
- Repay: redeem a bond one holds against a coin of the issuer's own that the issuer holds (Bonds:1 Redeem bond).  The platform refuses it before the bond's day.
- Roll over: redeem a bond one holds against the issuer's long bond (Bonds:1 Redeem bond against bond), refused, too, before the bond's day.
- Buy a bond back from a coin: redeem a coin of X one holds against a bond X holds, due X's short or long day (Bonds:1 Redeem coin against bond).
- A person learns from its refusals, the proposals refused among the last outputs it has seen: after a refused Swap, Deposit or Release it acquaints the other first (Knowledge:2; Introduce makes knowing one way); it does not ask again, while it remembers (its last 60 outputs), an issuer whose Redeem, Redeem coin against bond, or Redeem bond of that day was refused.  No clock is shown to a profile, so a person tries a bond's redemption without knowing the day, and the platform's refusal says it is not yet mature.
- One profile, `trader`, a decision every 30 minutes on average; escrow duty comes first; then, in ten: 3 buy, 1 invest, 1 repay, 1 buy a bond back from a coin, 1 introduce, pay or meet, 1 roll over, 2 idle.  Every approval is yes.

## The files

| File | What it holds |
|---|---|
| `gen.py` | prints `../Bonds_sglp.glp` (`python3 programs/sglp/lbm/bonds/gen.py 6`) |
| `../Bonds_sglp.glp` | the owner's sGLP source, printed by `gen.py`: three censuses (`mk_town3`, `mk_town6`, `mk_town10`), the profile and the run declaration |
| `record.sh` | a record with a census of its own: the source with the run line's census and horizon in place, recorded whole by `programs/sglp/cva/record.sh` over the platform of `cascade/Bonds`, and beside it `measures.json`; `cva/record.sh --check` passes on the record |
| `replay.py` | the measures of a record (`--measures`), and a self-contained page replaying records: the persons round a circle with their wallets (coins as dots, bonds as diamonds, hollow until mature), each act as an arrow, each good travelling from seller to buyer, Stop, Previous and Next to go act by act, the counts, the people, the acts hour by hour and the records compared |
| `replay.html.in` | the page's template, which `replay.py` fills with the records' data |

To record and replay:

    bash programs/sglp/lbm/bonds/record.sh 6 simulation/Bonds/<date>/persons_6 '6 days' cascade/Bonds
    python3 -I programs/sglp/lbm/bonds/replay.py /tmp/bonds-replay.html simulation/Bonds/<date>/persons_*

## Refused acts

A refused act is one the platform turned down because something the contract requires was not true at that moment.  `replay.py` classifies the matched non-Establish refusals: a Redeem bond or Redeem bond against bond refused for `le(Day, Today)` is a bond not yet mature; a redemption refused at the issuer with no atom missing is a guess at a note the issuer did not hold; an act refused for a missing `knows(...)`, and a Release, is missing knowing; a Swap refused by the other side is that side short (for an investment, the issuer has sold its bonds of that day); the rest are too early or on an out-of-date view.
