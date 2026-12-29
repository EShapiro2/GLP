# The app of Denominated Currencies

The app of Denominated Currencies is a mini-app of the Grassroots Super-App.  It is compiled from the act schemas and the pragmas of its contract, as `../gb` is from those of Bonds.  Owner: Currencies.

## The contract

The contract is `programs/currencies/sovereign/Denominated-Currencies.txt`, and its act schemas are `Denominated-Currencies.glp` there.  It inherits from Bonds and Denominated Coins, and through them from Coins, Notes and Knowledge.  Its acts are between persons who know each other, friends or not.

Each note has a denomination, a constant such as `usd`.  `note(p, t, f, i)` is the note `i` of issuer `p`, of type `t`, `coin` or `bond(Day)`, and of denomination `f`.

1. `first_issue` issues a person's first coins and records their denomination, `issued_in(f)`.  `issue` issues more notes of it.  `issue_denominated_bond` issues bonds of a maturity later than the current date.
2. A swap, a redemption and an escrow are of notes of one denomination.
3. `accept` and `accept_by_bond` add acceptances, `accepts(q, f, i)`, each for one coin of `q`.
4. `pay_accepted_coins`, `pay_own_accepted_coins` and `pay_accepted_coins_to_the_issuer` pay a coin that the payee accepts.  The payee is not asked, and the payment uses up one acceptance.

## The files

| File | What it holds |
|---|---|
| `platform.vglp` | the canonical CVA platform of the contract, printed by `../compile.sh`; `../compile.sh --check` compares it |
| `miniapp.glp` | `miniapp/3`: the agent, its dispatcher and its network over the conversations; the same file as the other apps' |
| `person.glp` | `miniapp_person/5`: the scripted person, by role, `alice` or `bob` |
| `plays.glp` | `play_denominated/2`: the mini-app with no super-app, the persons setting the clock |
| `self.glp` | the platform's types written again, and the exports |
| `../dgc_boot.glp` | the super-app hosting the app on two smartphones, the persons of `play_denominated`, under `:boot`; the phone is `programs/social/graph/core/dgc_phone.glp` |

## Running it

From `glp_runtime/`:

```bash
printf '../programs/apps/dgc\n:limit 60000000\nplay_denominated(A, B).\n:quit\n' | bin/glpc
```

`play_denominated` runs alice and bob over one conversation, in the denomination `usd`:

1. Each sets the clock to day 1 and establishes their identity, and they come to know each other.
2. Alice issues the coins `a1` and `a2` and three bonds due day 10, and bob issues the coins `b1` and `b2`.
3. Alice asks bob to swap her two coins for two of his, and he answers yes.
4. Bob accepts one more Alice-coin in payment, and pays alice her coin `a1`.
5. Alice pays `a1` to bob.  He is not asked, and his acceptance is used up.

The run then suspends.  Section APPS of `test/run_all_tests.sh` holds these steps, and holds that each person's screen on two smartphones is the same.
