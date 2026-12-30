# Handover of the thread "Speed up GLP clause choice" (Optimisation Grassroots), 2026-12-30 07:00 UTC, at the move to another account

Udi's key criterion (2026-12-30 05:56 UTC): an optimisation simplifies and shortens the code.  The graph of the clauses (`opt/decision-graph`, 48814596) is stopped and stays as a record.

Two branches, both pushed:

- `opt/clause-choice`, from `opt/hashmaps` afd75497d: one record for each clause (6190b6c74), and the table of term matching (GLP paper, appendix-term-matching.tex) in place of an executor for each head instruction (6e6b3e8f1, cc6302cc6, and this commit).  Code of `glp_runtime/lib` without comments and blank lines: 525 lines added, 2,269 removed, net -1,744.
- `opt/matching-table`, from main b810ea7e4: the same table without the hash map changes and without the clause record (e9a7a269e, 64d0ed703, 15690f640).  471 added, 2,036 removed, net -1,565, before 15690f640, which removes two more methods.  It corrects three cases where main differs from the paper: a head reader that occurs twice, a head constant against a module, `known` on an unassigned reader.  GLP T24 of Coordination Grassroots reviews it.

The instruction format and the compiler do not change.

Checks:

- 66,000 random goals of 11 procedures (in `tools/cloud/bench/clause-choice-2026-12-30/`: `random_goals.dart`, and `random_goals_main.dart` for an engine without the hash map changes): the same outcome as the engine before, but for 589 goals, all of the first of the three cases.
- Dart tests, before the removal of `isReaderBound` and `isValue`: on `opt/clause-choice` 1,176 + 443 + 1,441 passed, on `opt/matching-table` 1,167 + 443 + 1,441, and none failed.  The new test is `test/engine_v2/matching_table_test.dart`; `next_clause_search_test.dart` and `register_growth_test.dart` are adapted to the code they call.
- The fast tier of the suite, stopped before its end at the move: 2,157 checks passed on `opt/clause-choice` (stopped in Section GSC) and 1,116 on `opt/matching-table` (stopped in VG), and none failed.  Run it again on both, with VG, SGLP, CAS, QD and NET.  QF needs Flutter, which this machine does not have.

Time, a first short run (`ab.py` there, two rounds, the suites running beside it), `opt/clause-choice` against `opt/hashmaps`: qsort -27%, hanoi -27%, chain -25%, simulate -21%, coins -34%, with the same reductions and clause tries.  Not a result: the measurement is still to be made.

Next steps: finish the suite; measure five rounds on a quiet machine with `run_cases.py`, `opt/matching-table` against main b810ea7e4, and `opt/clause-choice` against afd75497d and main; write REPORT.md with time, memory and the lines of code, tests and data apart, and draft SUGGESTION.md, which the coordinator of Optimisation Grassroots sends.

No question waits for Udi.  The thread has no scheduled task.  A new thread clones GLP, checks out both branches, reads the rules and goes on with the next steps, after the coordinator's word.
