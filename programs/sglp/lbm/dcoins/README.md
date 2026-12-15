# A market on Denominated Coins under sGLP

The Denominated Coins contract (GCC, *Grassroots Community Currencies*, Section 2; `cascade/Denominated-Coins/Denominated-Coins.txt`) simulated as an everyday market, on the pattern of the Coins market (`programs/sglp/lbm/coins/`, whose files these are, made Dollar-denominated): stochastic persons in place of people on the canonical CVA platform the cascade compiles from the contract's schemas, `cascade/Denominated-Coins/platform.glp`, by the harness of every canonical platform, `programs/sglp/cva/`.  What the clauses permit the platform enforces; what a person chooses to do is the stochastic person's menu, `programs/sglp/lbm/DCoins_sglp.glp`.  Nobody fails.

Denominated Coins lifts Coins: every coin is Dollar-denominated, an Alice-coin being Alice's debt of one Dollar, and every act of Coins takes the denomination.

## What the persons do

Every act of the contract is used: Establish, Acquaint and Introduce (Knowledge:1–3); First issue and Issue (Denominated Coins:1, Notes:1); Swap, Pay and Escrow's Deposit, Release and Return (Notes:2–4); Pay issuer and Redeem (Coins:1–2).  Denominated Coins:2 Denomination is met by Redeem; its "or by one Dollar" has no act.  Denominated Coins:3 Pricing is the persons' policy: each person offers one silly service priced in Dollars and paid in their own coins, a Dollar a coin (alice sneezes on cue for $2, bob drives you round the block for $3, carol sings the anthem backwards for $1, dave walks your imaginary dog for $2, erin explains blockchain to your grandmother for $4, frank laughs at your worst joke for $3, grace guards your sandwich for $2, heidi hums while you work for $1, ivan names your plant for $2, judy pretends to be your GPS for $3).

- Each person establishes, acquaints the next person round the ring, and issues 20 Dollar coins of their own (First issue); 10 more whenever they hold fewer than 3 of their own (Issue).  A coin's identifier is a number, a hundred times a draw of 1..9999999 from the tick's seed plus 1, 2, ..., since no clock is shown to a profile.
- A purchase: B pays A the price in A-coins (Pay issuer), or, one time in five, deposits them in escrow with a friend for A, who releases them to A (and returns them one time in ten); A then does the service.  Doing the service is not an act of the contract: `replay.py` records it.
- A buyer short of the seller's coins swaps own coins for them with the seller (Swap), or redeems a coin of a third person against one of the seller's (Redeem).
- Knowing both ways: when a person's last act was refused because the other side does not know it (Introduce makes Bob know Carol, not back; Swap, Deposit and Release need both), it acquaints that person first.  The Coins market instead had the escrow holder acquaint the beneficiary at random one time in ten.
- Otherwise a person introduces a friend to a friend, pays a friend a coin of a third person, acquaints someone new, or idles.  Every approval is yes.
- One profile, `trader`, a decision every ten seconds on average; escrow duty comes first.

## The files

| File | What it holds |
|---|---|
| `gen.py` | prints `../DCoins_sglp.glp` (`python3 programs/sglp/lbm/dcoins/gen.py 6`) |
| `../DCoins_sglp.glp` | the owner's sGLP source, printed by `gen.py`: three censuses (`mk_town3`, `mk_town6`, `mk_town10`), the profile and the run declaration |
| `record.sh` | a record with a census of its own: the source with the run line's census in place, recorded whole by `programs/sglp/cva/record.sh` over the platform of `cascade/Denominated-Coins`, and beside it `measures.json` |
| `replay.py` | the measures of a record (`--measures`), and a self-contained page replaying records: the persons round a circle with their wallets, each act as an arrow, each service travelling from seller to buyer; Previous and Next go act by act, saying what the act is and which clause allows it, and for the 3-person run every message between the persons and their apps |
| `replay.html.in` | the page's template, which `replay.py` fills with the records' data |

To record and replay:

    bash programs/sglp/lbm/dcoins/record.sh 6 simulation/DCoins/<date>/persons_6
    python3 -I programs/sglp/lbm/dcoins/replay.py /tmp/dcoins-replay.html simulation/DCoins/<date>/persons_*

## Refused acts

A refused act is one the platform turned down because something the contract requires was not true at that moment; no person breaks a rule.  Most often: a Redeem that guessed wrong (the buyer asks the issuer of a coin it holds for one of the seller's coins without seeing the issuer's wallet); the other side short (a Swap asks the seller for coins of its own it does not hold at that moment); too early or out of date (an act on a view the person's last act has changed).
