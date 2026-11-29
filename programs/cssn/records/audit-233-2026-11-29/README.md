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
