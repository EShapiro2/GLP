# The seven-person village, replayed and pinned, for Audit #233

CSSN #20, 2026-11-29 18:53 to 18:59 UTC, in a cloud container (Linux x86-64, Dart SDK 3.13.7 from storage.googleapis.com/dart-archive, stable/release/3.13.7).  The finding is Grassroots-Audit `papers/CSSN.pdf.md#cssn-6`, issue #233: "Supply a pinned run that reproduces the group deliveries, withdrawals and coming of age."

## What was run

Each commit in a worktree detached at it, the REPL `bin/glpc` built by the suite from that commit's own `glp_runtime` sources:

```
git worktree add --detach wt <commit> && cd wt && (cd glp_runtime && dart pub get) && GLP_SECTIONS=K bash test/run_all_tests.sh
cd glp_runtime && printf '%s\n:limit 100000000\nplay_village(A, B, G, F, C, D, E).\n:quit\n' "$PWD/../programs/cssn" | bin/glpc
```

The first command is Section K; the second is the village of Section K run alone, its output the trace from which Section K's village checks read each person's screen.

## Results

| Commit | Section K | File | Village trace |
|---|---|---|---|
| 9b82a635f, the commit of Code #45's log (`tools/cloud/audit-233-section-k-9b82a635f.txt`) | 134 passed, 0 failed | `section-k-9b82a635f.txt` | `village-trace-9b82a635f.txt` |
| edd42e11f, GLP main at 18:41 UTC | 134 passed, 0 failed | `section-k-edd42e11f.txt` | `village-trace-edd42e11f.txt` |

The 134 check lines of both runs are the same as those of Code #45's log, line for line.  The two traces are the same but for the REPL's build line and the worktree's path.  Every file is the command's output, unedited.

The village checks cover the seven persons, Alice, Bob, Grace and Frank and the children Carol, Dave and Eve, through eight acts: identities, acquaintance and friendship of the adults; the children's entry, a second parent made; children's acquaintance and friendship across families and between siblings; Carol's group kids_chat, its invitations and the posts of Carol, Dave and Eve delivered to its members, Eve leaving it; Frank's study group and its deliveries; Grace ending Dave's friendship with Carol, Dave dropped from kids_chat, Bob ending Dave's membership of the study group, Alice requesting kids_chat be closed; Bob declaring Eve of age, the parents' guardianship of Eve ended, and Eve, an adult, coming to know and befriending Frank with no parent among the guards.  No attempt is refused.

## The inputs, as git objects

The same at both commits:

| Path | Git blob |
|---|---|
| programs/cssn/Children.txt (the contract) | 70f840bf1f6a8b1a2f64d25198b15f87a8ba3bc2 |
| programs/cssn/Children.glp (its term) | 453b261e4b953c777da56c4ed40372923526cbb4 |
| programs/cssn/Warded-Groups.txt | ba2165aac6726d2531db47ccb0f09d79a6001df4 |
| programs/cssn/Warded-Groups.glp | 6833df77b183c6fc834d22740220a08622a168da |
| programs/cssn/platform.vglp (the compiled platform) | 2afd09092e9cd277b46b4cb640ce1eb85ea07bc2 |
| programs/cssn/compile.sh | 0af9874bb0a9b04dea590b7c7b0d09e6ecd15f6e |
| programs/cssn/miniapp.glp | 5f4790a8e91e70f50d100f145ea275320e3ffea0 |
| programs/cssn/plays.glp (the play) | 7e05ab3a6c2fbf43f8faa13dcfb52992a3cb1987 |
| programs/cssn/person.glp (the scripted persons) | fa57576df748ead99968abb8467856523dc0605c |
| programs/cssn/self.glp | fcd19d448dec19d040eda444d5ca308bfd5602e7 |
| programs/self.glp | f80e1f8abca3c3ac9ed5c5e1f98d2c3ed6e191c4 |
| programs/vglp (the compiler), tree | 350e40d2f1e5392f044daaf8fe19cffa1313d9e9 |
| glp_runtime/bin, tree | dd155be5b80c251793dd8d1b887a9ce2d385a941 |

Different between the two commits, with the same results:

| Path | 9b82a635f | edd42e11f |
|---|---|---|
| glp_runtime/lib, tree | 13c285008ab865e8c1ce1ae7ba5848dd9b53cd67 | 6ef05f5c6a9a6176560a906b045737cfd5b75254 |
| programs/gsc (the checker), tree | 3db6bf18d79ec420c3cb8fef06c342b7be0b9c9a | a575b3f8b2324528b19a4dcec7d9d0b96a47a7aa |
| calculus/tools, tree | a0ccc0ea7bbf80d7cdae608c0065095d2e747ead | 4ca5e3825aa53e62109f72d419cd537e725f6ae7 |

`git rev-parse <commit>:<path>` prints each.

## After the Groups correction, GLP main 48335af95

CSSN T20 (CSSN #20 until 20:16 UTC), 2026-11-29 20:24 UTC, the same two commands in a worktree detached at 48335af95.  The Groups correction (GCC d67cbea; Grassroots-Audit #245) adds the atom group_named to the acts that create a group, so Groups, Children and Warded Groups were adopted again and CSSN's platform printed again (GLP 0d8d33040 and 819d5704a).

| Commit | Section K | File | Village trace |
|---|---|---|---|
| 48335af95 | 134 passed, 0 failed | `section-k-48335af95.txt` | `village-trace-48335af95.txt` |

The 134 check lines are the same as at 9b82a635f, line for line.  The trace differs from the earlier two only in that each group's creator now holds group_named(G) beside leader(G), and in the names of unbound variables.

The inputs that changed:

| Path | Git object at 48335af95 |
|---|---|
| programs/cssn/Children.glp (its term) | e03ef7f32c82b3613647131e477926deadba054a |
| programs/cssn/Warded-Groups.glp | 3efd79fc19578ba92b2a3726d424be663fd219a0 |
| programs/cssn/platform.vglp (the compiled platform) | 0bad39f673407228bb45b4fbfcc1623b80bfd442 |
| programs/gsc/Groups.txt | 04234f8e8054fbdac1996f91a132378744af9f21 |
| programs/vglp (the compiler), tree | 2177da4385bf12aac52e9284f368254e4c883ebf |
| glp_runtime/lib, tree | 6ef05f5c6a9a6176560a906b045737cfd5b75254 |
| programs/gsc (the checker), tree | 0a74568094017dc1084951ee7dc8a0e8f2391d2d |
| calculus/tools, tree | 4418b158e864d28109dada5dbceda21e64254f59 |

The contract Children.txt, the play plays.glp, the persons person.glp, miniapp.glp and glp_runtime/bin are as in the table above.

## After Monotonic #3's Logic pragmas, GLP main faf51b30f

CSSN T20, 2026-11-30 03:45 UTC, the same two commands in a worktree detached at faf51b30f, the merge of Monotonic #3's batch (Code T46).  Groups' Logic pragmas changed again, so Groups, Children and Warded Groups were adopted again and CSSN's platform printed again (GLP a38f34dc1 among them).

| Commit | Section K | File | Village trace |
|---|---|---|---|
| faf51b30f | 134 passed, 0 failed | `section-k-faf51b30f.txt` | `village-trace-faf51b30f.txt` |

The 134 check lines are the same as at 9b82a635f, line for line.  The trace is the same as at 48335af95 but for the build line, the worktree's path and the names of unbound variables.

The inputs that changed since 48335af95:

| Path | Git object at faf51b30f |
|---|---|
| programs/cssn/Children.glp (its term) | 8ff386735766bd5daf138bb309de1c23b6a59b72 |
| programs/cssn/Warded-Groups.glp | 9bf59d92f88b6c8629729a6ae6fd60bcee987858 |
| programs/cssn/platform.vglp (the compiled platform) | 7d52e2cc0c29cfdf96f7118074d990ab1096787d |
| programs/gsc/Groups.txt | 6921a0abd21a43420ea80489df622d6980dc11d5 |
| programs/vglp (the compiler), tree | 68a4b939905e58a290c7a80b1ae4a726cf2820cd |
| programs/gsc (the checker), tree | d7ebc9f608db00aae1d358cd7e4cb16003842c45 |

The contract Children.txt, the play plays.glp, the persons person.glp, glp_runtime and calculus/tools are as at 48335af95.
