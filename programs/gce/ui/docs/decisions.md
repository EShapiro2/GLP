# GUI --- record

GUI is the project of the paper The Grassroots UI Layer, Nimrod Talmon's, on his Overleaf with no copy in a repo.  It answers for programs/gce/ui and programs/gce/chess of GLP (servers/peoplesweb/tools/directories.py).  Its inbox is mail/GUI_inbox.md of EShapiro2/Grassroots-Mail, made by GUI T1 on 2026-12-01.  Its threads are GUI Tn; GUI T1 was the first.

## Decisions

1. 2026-12-01, GUI T1: verdict on GLP PR #229 (Nimrod, a52ba7c51) sent to Code T46, Code_inbox.md 2026-12-01 18:19 UTC; the text is in the project files, gui/pr229-verdict-2026-12-01.txt.  Not ready to merge: chessboard.glp does not load by itself (its "%% uses:" line is a comment), and Section GCE's chessboard checks were not brought to its new draw/3 and pick.
2. 2026-12-02, GUI T1: second verdict on GLP PR #229 at b6a80733 sent to Code T46, Code_inbox.md 2026-12-02 06:46 UTC; the text is in the project files, gui/pr229-verdict-2-2026-12-02.txt.  Items 1, 2, 4, 6 and 7 fixed; item 3 half fixed (nothing defines G.CHESS on the page); item 5 withdrawn.  New, blocking: reprint.sh --check cannot print Chess.ui.json and Chat.ui.json from the repo until Chess and Chat are recorded in cascade/.  Open for GUI: Nimrod's proposal that the checker not ask a source for a value that is not a place of the request, which waits on what Proposition 1 of GUI's paper requires.
3. 2026-12-02, GUI T1: third verdict on GLP PR #229 at f0ec960 sent to Code T46, Code_inbox.md 07:46 UTC (project files, gui/pr229-verdict-3-2026-12-02.txt): GUI's part ready to merge once cascade/Chess is recorded from the Calculus's 111b12d.
4. 2026-12-02, GUI T1: Audit issue 264 (may a script that follows a rule the person chose answer for her): GUI's answer waits on its paper, The Grassroots UI Layer, being put in a repo; asked of Nimrod through Audit T9 and the coordinator (Audit_inbox.md and GSA_inbox.md, 07:46 UTC).  GSA T11 holds, by GSA's Appendix A, that such a rule is not her act.
5. 2026-12-04, Code T46: GLP PR #229 merged to main at 001f8c0b3, with #236, the Calculus's 111b12d87 and cascade/Chess recorded again (GUI_inbox.md, 2026-12-04 07:00 UTC).
