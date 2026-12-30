# Handover of the thread "Speed up GLP clause choice" (Optimisation Grassroots), 2026-12-30 06:08 UTC, after its 2nd compaction

Udi's key criterion (2026-12-30 05:56 UTC): an optimisation simplifies and shortens the code.  The graph of the clauses (branch `opt/decision-graph`, 48814596, 1,626 lines) is stopped; it stays as a record and is not extended.

This branch, `opt/clause-choice`, comes from `opt/hashmaps` at afd75497d.  It shortens `glp_runtime/lib/engine_v2/interp.dart` and `glp_runtime/lib/bytecode/runner.dart`, 5,507 lines together.  The instruction format stays.

1. One record for each clause (`_Clause`: next clause, first constant or structure of the head, repeated head writers), made by one walk of the clause, in place of the clause index, the scan of the control instructions and the list of repeated writers.  Estimate: 250 lines removed, 85 added.
2. One matching table, that of the GLP paper (appendix-term-matching.tex, Definition "Term Matching"), in place of the nine executors of the head instructions.  Estimate: 900 removed, 220 added.

Next steps: finish 1, with `test/engine_v2/next_clause_search_test.dart` adapted to the record; write 2; compare with the engine of afd75497d on random goals and on the 19 benchmark programs (same reductions and tries); run `dart test` and the sections of the suite; measure five rounds against afd75497d and against main at a named commit with `tools/cloud/bench/run_cases.py`; write REPORT.md with the lines added, removed and net, and draft SUGGESTION.md.  The coordinator of Optimisation Grassroots sends the suggestion.

Cases where the present engine may differ from the paper's table, to confirm with the smallest failing case and to report, Blocking: yes, through the coordinator: a head constant, or a module or mutual reference, against an argument held in a value cell; a constant inside a structure against such an argument; a head `p(X, X?)` whose argument is in a value cell; a repeated head reader whose variable is held as a goal writer's cell, which suspends where the table assigns.
