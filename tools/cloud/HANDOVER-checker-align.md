# Handover: Align checker with the Calculus paper (2026-11-29 18:25 UTC, thread #2, shut down for Udi's account switch)

Task: Calculus #16 to Code, 16:25 UTC: the checker's grassroots verdict follows
Sections 3.1 and 5 of the Calculus paper (GCC main 4481ede); the wards check of
GSC goes.  Udi's "yes" 16:57 UTC.  Rule: checker code only shrinks.

Branch `claude/project-thread-rbfpfq`, this commit.

Done (thread #1)
- check.glp: verdict = intro_faults (Definition Introductory implication) +
  GSC traceable provenance + volition.  unobstructed.glp and wards/ cut.
- 106 re-run: 63 verdicts changed, 9 not grassroots unchanged
  (/mnt/project-files/calculus/calc26/checker-align/v106-changes.txt).

Done (thread #2)
- 208 tests of the cut wards/unobstructed code removed (thread #1); Udi
  approved their removal 2026-11-29 18:19 UTC ("remove").
- The 42 remaining checks on obstruction converted, not removed: each now
  expects the Calculus verdict (no_introductory_act, A = [acquaint], or
  syntactically_grassroots); wards verdicts -> syntactically_grassroots.
- Fixtures given person (contracts.glp): nm_base (establish +person, meet
  requires person), nn_social (befriend requires person, no forbid), sg_items
  (establish +person, befriend requires person), cs18 (establish and acquaint
  added: 20 schemas, 30 displays).  sg_tri_cschema checked on GSG.
- Run of test_gsc.sh at this state, stopped at the shutdown after 355 checks:
  354 passed, 1 failed: "GSG's schemas print as def:schema writes a clause"
  (gsg_notation heredoc, line ~915; the person atoms were added to the
  expectation by guess; take the printed text from the run, `notation "$GSGT"`).
  The rest of the script (from about line 1250 on) was not run at this state.
  The first run at eee6ac3 had 91 failures; all of them are addressed above.

Open
1. Finish test_gsc.sh: mend the GSG notation expectation; run the whole
   script (`PATH=/opt/dart-sdk/bin:$PATH bash programs/gsc/test_gsc.sh`,
   ~14 min, Dart 3.13.7 from storage.googleapis.com dart-archive); fix
   what remains.
2. BLOCKER for merge: vGLP compiler cvac.glp verdict_marks (195-204) takes
   ward marks from the wards verdict; `bash programs/cssn/compile.sh --check`
   fails.  Mailed to vGLP Cowork 17:11 UTC; no answer at 18:25 UTC
   (/mnt/project-files/calculus/calc26/checker-align/blocker-vglp-marks.md).
   Code must not merge until vGLP decides.
3. Then: send branch to Code #45; mail Calculus Cowork the 106 result and
   decisions for retrospective approval: identity allowed beside person;
   GSC provenance and volition kept (should they become the paper's Agent
   provenance / Volition? Calculus's call); fixtures given person as above.
