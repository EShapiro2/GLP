# A market on Coins under sGLP

The Coins contract (`programs/currencies/coins/Coins.txt`; GC, *Grassroots Currencies*) simulated as an everyday market, on the pattern of GDO's simulation (`programs/sglp/lbm/sim/`): stochastic persons in place of people on the canonical CVA platform the cascade compiles from Coins' schemas, `cascade/Coins/platform.glp`, by the harness of every canonical platform, `programs/sglp/cva/`.  What the clauses permit the platform enforces; what a person chooses to do is the stochastic person's menu, `programs/sglp/lbm/Coins_sglp.glp`.  Nobody fails.

## What the persons do

Every act of the contract is used: Establish, Acquaint and Introduce (Knowledge:1–3); Issue, Swap, Pay and Escrow's Deposit, Release and Return (Notes:1–4); Pay issuer and Redeem (Coins:1–2).  Coins:3 Pricing is the persons' policy: each person sells one good, priced in their own coins (alice apples for 2, bob bread for 3, carol milk for 1, dave eggs for 2, erin cheese for 4, frank fish for 3, grace honey for 2, heidi jam for 1, ivan nuts for 2, judy tea for 3).

- Each person establishes, acquaints the next person round the ring, and issues 20 coins of their own; 10 more whenever they hold fewer than 3 of their own.  A coin's identifier is a number, a hundred times a draw of 1..9999999 from the tick's seed plus 1, 2, ..., since no clock is shown to a profile.
- A purchase: A sells a good for x A-coins; B pays A x A-coins (Pay issuer), or, one time in five, deposits them in escrow with a friend for A, who releases them to A (one coin in ten is returned instead); A then gives the good.  Giving the good is not an act of the contract: `replay.py` records it.
- A buyer short of the seller's coins swaps own coins for them with the seller (Swap), or redeems a coin of a third person against one of the seller's (Redeem).
- A person learns from its refusals, the proposals refused among the last outputs it has seen.  Introduce makes knowing one way and Acquaint both ways (Knowledge:2 and 3), and Swap, Deposit and Release need both: after a refused Swap with the seller, a refused Deposit with an escrow holder, or a refused Release to a beneficiary, the person acquaints that person first.  A refused Redeem of an X-coin against a B-coin shows that X held no B-coin, as X's disclosure of its holdings would (GC, "The Graph of Holdings"), and the person does not ask X again while it remembers (its last 60 outputs).
- Otherwise a person introduces a friend to a friend, pays a friend a coin of a third person, acquaints someone new, or idles.  Every approval is yes.
- One profile, `trader`, a decision every ten seconds on average; escrow duty comes first.

## The files

| File | What it holds |
|---|---|
| `gen.py` | prints `../Coins_sglp.glp` (`python3 programs/sglp/lbm/coins/gen.py 6`) |
| `../Coins_sglp.glp` | the owner's sGLP source, printed by `gen.py`: three censuses (`mk_town3`, `mk_town6`, `mk_town10`), the profile and the run declaration |
| `record.sh` | a record with a census of its own: the source with the run line's census in place, recorded whole by `programs/sglp/cva/record.sh` over the platform of `cascade/Coins`, and beside it `measures.json`; `cva/record.sh --check` passes on the record |
| `replay.py` | the measures of a record (`--measures`), and a self-contained page replaying records: the persons round a circle with their wallets, each act as an arrow, each good travelling from seller to buyer, Stop, Previous and Next to go act by act, the counts, the people, the acts minute by minute and the records compared |
| `replay.html.in` | the page's template, which `replay.py` fills with the records' data |

To record and replay:

    bash programs/sglp/lbm/coins/record.sh 6 simulation/Coins/<date>/persons_6 '20 minutes' cascade/Coins/<date>
    python3 -I programs/sglp/lbm/coins/replay.py /tmp/coins-replay.html simulation/Coins/<date>/persons_*

## Refused acts

A refused act is one the platform turned down because something the contract requires was not true at that moment; no person breaks a rule.  In the records they are, most often first:

1. A Redeem that guessed wrong: the buyer asks the issuer of a coin it holds for one of the seller's coins, without seeing the issuer's wallet, and the issuer holds none; the person then asks someone else.
2. Knowing goes one way: Introduce makes Bob know Carol, not Carol know Bob, and Swap and Escrow need both to know each other; the person then acquaints the other.
3. The other side is short: a Swap asks the seller for coins of its own it does not hold at that moment.
4. Too early or out of date: an Acquaint of a person who has not established yet, or an act on a view the person's last act has changed.
