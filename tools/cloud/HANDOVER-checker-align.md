# Handover: Align checker with the Calculus paper (2026-11-29, after 1st compaction)

Task: Calculus #16 to Code, 16:25 UTC: the checker's grassroots verdict follows
Sections 3.1 and 5 of the Calculus paper (GCC main 4481ede); the wards check of
GSC goes.  Udi's "yes" 16:57 UTC.  Rule: code only shrinks.

Branch `claude/project-thread-rbfpfq`, this commit (WIP).

Done
- check.glp: verdict = intro_faults (Definition Introductory implication:
  schema of two guarded roles, body person each beside identity, adds naming
  the other) + GSC traceable provenance + volition.  Verdict ::=
  syntactically_grassroots ; not_grassroots(F) ; malformed(F).
- unobstructed.glp and wards/ deleted; wards clauses out of compile.glp,
  restrict.glp, contracts.glp, self.glp; dead code removed
  (22,191 -> 15,792 lines).
- gkk/gsg/gsn fixtures: establish adds person, acquaint requires person.
- run_all_tests.sh Children block: one verdict check.
- 106 re-run: 63 verdicts changed (wards variants -> syntactically_grassroots;
  AI-Agents, Provenance-Groups, Village-Social now grassroots), 9 not grassroots
  unchanged.  /mnt/project-files/calculus/calc26/checker-align/v106-changes.txt.
  19,588 s -> 2,751 s.

Open
1. test_gsc.sh: about 100 tests still fail (expectations of the old
   verdict).  Lines ~175-260 done.  Categories: (A) unobstructed/wards tests:
   delete; (B) fixtures with no acquaint: not_grassroots([no_introductory_act]);
   (C) intro_acts -> [acquaint], traceable lists gain person; (D) wards
   verdicts -> syntactically_grassroots; (E) compile tests on fixtures no
   longer grassroots.  Run `bash programs/gsc/test_gsc.sh` (~12 min).
2. BLOCKER for merge: vGLP compiler cvac.glp verdict_marks (195-204) takes
   ward marks from the wards verdict; `bash programs/cssn/compile.sh --check`
   fails ("not a local specification" at end_parent, make_parent, retire).
   Reported to coordinator for vGLP Cowork
   (/mnt/project-files/calculus/calc26/checker-align/blocker-vglp-marks.md).
   Code must not merge until vGLP decides.
3. Then: send branch to Code #45; mail Calculus Cowork the 106 result and
   decisions for retrospective approval: identity allowed beside person;
   GSC provenance and volition kept (question: should they become the paper's
   Agent provenance / Volition? Calculus's call).
