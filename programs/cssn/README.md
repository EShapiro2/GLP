# CSSN's app

The app of CSSN, the child-safe social network (CSSN, Section 4), as a mini-app of the Grassroots Super-App (GSA's paper), compiled down the abstraction cascade from its contract: its schemas, `Children.glp`, and its Interface pragmas, the lines after `Interface pragmas` in `Children.txt` and in the `interface-pragmas.txt` of each contract it is written from, Warded Groups, Groups, Guardians, Ward, Friendship, Acquaintance and Identity, the contracts of the abstract sphere, in `calculus/abstract/`.  The contracts' names are `calculus/NAMES.txt`'s.  Every word the app shows is the contract's (`organisation/claude.md`, "Sessions": "THE CONTRACT IS THE SOURCE OF ALL TRUTH RELATED TO THE APP"; vGLP, Section 5.4, "The contract's words"; Section 6.2, "The words a platform shows").

## The contract

`Children.txt` holds the contract and its Logic pragmas, both of the Childhood sphere (EShapiro2/Children, `contracts/Children`), and CSSN's Interface pragmas, the tab `Children: those Alice is a guardian of.` and, for each clause whose acts the contract names, a line with a button for each act, its fields, and a question for each other person asked (vGLP, Section 5.4); it ends with its Implementation pragma, `Introduction: knows.`  `Children.glp` is the full schemas as `calculus/tools/adopt.py` prints them from the Logic pragmas, never written by hand; `adopt.py --check` holds it, and `cascade/Children/`, to what the tools print.

## The cascade

1. The schemas, `Children.glp`; GSC's checker's verdict `syntactically_grassroots`, by the Calculus's Definition Syntax, `syntax/3` of `programs/gsc`.
2. The canonical CVA platform, `platform.vglp`, as vGLP's compiler prints it from the schemas, the verdict, the introduction predicate `knows` and the pragmas: `bash programs/cssn/compile.sh` prints it, `--check` re-prints it and compares.
3. GLP: the canonical compilation compiles `platform.vglp` when the directory loads.
4. The mini-app: `miniapp.glp` wraps the compiled agent and its dispatcher in the root's entry template `miniapp/3`.

The platform carries the two widget declarations the compiler prints, `Approval =::= approval_sentence.` and `Menu =::= social_menu(...)` with the labels of the pragmas, so the app writes no `self.vglp`.

## The files

| File | What it holds |
|---|---|
| `Children.txt`, `Children.glp` | the contract, and its schemas as printed |
| `Children.term` | the term from which the compiler of `programs/vglp/cva/platform` makes the app: Digital Children, of the contract EShapiro2/Children 681a923, over GLP 4d0fc9d17, printed by `tools/app_term.py` of EShapiro2/Children.  Its implications are those of `programs/tests/vglp/cvgi/children.term`, which has five more lines of lists and sounds for the tests of the compiler |
| `platform.vglp` | the canonical CVA platform of Children, as printed |
| `compile.sh` | prints `platform.vglp` from the contract, or checks it |
| `miniapp.glp` | `miniapp/3`, the apps' `../apps/gsg/miniapp.glp`, giving the platform's agent also the atoms of its environment predicate, `judges_end`, none here |
| `person.glp` | the scripted person, by role, with the keys the person knows, by which its script names its peers: the village's seven, and `fig_alice` to `fig_dave` of the app's scenario, `greeter` and `onlooker` of the super-app's plays (`programs/social/cssn_boot.glp`, `both_boot.glp`); `village_person/6`, a guardian looking also at their children's phones; and the roles of the four persons of whom one refuses or does not answer, of the child who leads two groups, and of the guardian who resigns |
| `plays.glp` | `play_village/7`, the village of Section 4.6.3, `play_figure/4`, the app's scenario with all four persons scripted, `play_refused/4`, the same four, dave declining once and alice requesting again, `play_four/8`, the same four under roles given, and `play_resigned/3`, a guardian who resigns, each with no super-app |
| `scenes/` | the plays of Section 4.6 on the app that the compiler of IVMAT, Section 8 (`programs/vglp/cva/platform`), makes of Digital Children, whose term is `programs/cssn/Children.term`, of Children of EShapiro2/Children 681a923 over GLP 4d0fc9d17: `NAME.scene`, a play, whose persons press the buttons of the app; `NAME.seen`, its acts and its declines, in turn; and `test.sh`, which runs them.  The plays are the village, the figure's scenario of four, three refusals, no answer of each of the same three, a child who leads two groups, a guardian who resigns, a third guardian, and eight more.  Three have the acts that no other play has, `friends`, `agreements` and `children`.  In `resigned_again`, `unfriended_again` and `own_vote_again` a guardian leaves and is appointed again, and no vote from before counts.  In `guardian_stays` a child ends the friendship with a friend, and has no button to end that with a guardian.  In `no_adult` a child leads a group, and has no button to add to it an adult, a friend of hers and of her guardian.  With them the plays take each act of the contract, or one with the same volition, but two: Undertake for a ward, since a ward has undertaken the contract once Enter made it, and Judged end, since the contract has no judgement.  The algorithms of the contract's two computable phrases are `programs/vglp/cva/algorithms/children.glp` |
| `self.glp` | the platform's types written again, the router's types, and the exports |
| `../sglp/cssn/` | CSSN's simulation under sGLP, CSSN's files under `programs/sglp`, where a simulation of another project's platform lives (sGLP #11, Code_inbox 2026-11-07 21:21 UTC, Udi approving): `CSSN_sglp.glp`, the profiles in sGLP's term form, and `sim/`, the measures of a run's log and the figure of its edges |
| `figures/` | the screens of Figure 3, the band of Figure 2, `village.py`, and their README |

## Running it

From `glp_runtime/`:

```bash
printf '../programs/cssn\n:limit 100000000\nplay_village(A, B, G, F, C, D, E).\n:quit\n' | bin/glpc
```

## The screens

`glp_multiagent/test/apps_screens_test.dart` plays the scenario of Figure 3 on the app: one person at their phone, the other three scripted (`person.glp`, `fig_alice` to `fig_dave`), each act taken on the controls the construct family draws from the platform's widget declarations; `tool/sim_screens.sh` plays it on the iOS Simulator and writes `figures/cssn-app-1.png` to `cssn-app-6.png` (`figures/README.md`).
