# GCE handover (GCE #1 2026-11-25; GCE #2 2026-11-25)

GCE is Nimrod Talmon's contracts, `programs/gce`, mail `GCE_inbox.md`.  Branch `claude/project-thread-q08byy`.  Full log: project memory `gce-thread`.  Udi's retrospective list: `/mnt/project-files/gce/audit-135-136-marked-2026-11-25.md` (items 1-9).

## Done by GCE #2

`programs/gce/chess/Chess-functions.glp` loads and type-checks in glpc (two clauses added: `cell` and `set` on `[]`, which the checker's coverage asked for).  Tested in Section GCE of `test/run_all_tests.sh` (33 checks, all pass): first position, legal moves and not, castling, en passant, promotion, a check blocked and not, fool's mate, stalemate, the kings alone, fifty moves, threefold repetition.  `draw` on a position with moves scans for a legal move and takes about 50,000 reductions; the REPL's default limit of 10,000 caps it, so the section sets `:limit`.  Mailed vGLP #34 and Code #39 the commit.

Then (Udi approved string_to_term, 2026-11-25 22:52 UTC): the six functions take and give positions and moves as constants, the text of their terms, by string_to_term and term_to_string; the procedures over terms are renamed with `_pos` and Section GCE tests them (33 checks, pass).  Merged Code #39's kernel branch code39-s2t; string_to_term gives a Term, so term_pos and term_move read it into Position and Move, a text of no position or move read as none (legal 0, side, mate, draw 0, after the position given).  Section GCE 42 checks and TY pass.

Encoding: square = rank*8 + file (a1 = 0, h8 = 63); cell 0 empty, else colour*10 + kind (colour 1 white, 2 black; kind 1 pawn ... 6 king); `pos(Cells, Side, cas(WK,WQ,BK,BQ), Ep or -1, HalfMoves, Keys)`; `mv(From, To, PromoKind or 0)`.

## Done by GCE #2, second task (2026-11-25 23:20 UTC)

e08383fdd: Chess #160 (Move / Drawing move by autodraw, Claim draw by the player to move, Draw after two half-moves), #161 (Start requires neither started); Warnings #136 (dated warnings, count toward Expel from seven days, stay when the officer leaves).  Certified by gcsas, relations, toglp --check.  Answers sent to the Audit #5 thread; Calculus asked to publish; Code #39 to adopt.  Decisions for Udi's retrospective list: the seven days; a warning staying after its officer leaves; Drawing move as an act (a grassroots contract has no automatic end).

## Waiting on others

- #135 Disputes, #136 Warnings (e4aacb8): verified by the auditor; wait for Code to adopt to GLP main, then give Audit #5 thread the main commit.
- #151 Warnings act/amend: answered See:, waits on Code/vGLP compiler (vGLP 33f81f6); give Audit #5 the main commit.
- #157 Chess (0ec40a3): Findings 2-4 corrected, 1 and 5 See:.  Calculus asked to publish; Chess.glp not printed again yet.  Finding 1 is functions.glp above.
- Udi's retrospective yes on items 6-9 of the marked list.

## Done by GCE T4 (2026-11-29)

Calculus T28's task (GCE_inbox.md 2026-11-29 22:08 UTC): Nonprofit and Foundation adopted from its GLP 9b446d08f (branch claude/project-thread-x5e5eq) by calculus/tools/adopt.py, on GLP claude/project-thread-uietyz 8f1b329cc.  Nonprofit:1 is the text Udi approved at 21:13 UTC (GLP PR #198, Nimrod's): Pay, Pay issuer, Pay accepted coins of Notes:3, Coins:1 and Denominated Currencies:4.  Foundation's text is unchanged; its Foundation.glp and cascade/ are printed again.  adopt.py --check passes for both.  Sent to Code to merge after 9b446d08f; no Dart in the container, so Section CAS is Code's to run.

Next: Code's main commit, then tell Calculus T28.

## GCE T4, 2026-11-30 to 2026-12-04

- GLP PR #130 (Charter): answered Code that Charter:1 counts every vote Orga holds on Motion, as its pragma has it.
- GLP PR #229 (Nimrod): reviewed GCE's part at a52ba7c51, b6a807334 and f0ec96072.  Merged to main at 001f8c0b3 with the Calculus's 111b12d87 (Chess's pragmas printed and certified).  Chess stays GCE's by its % Owner line (directories.py's line for programs/gce/chess to go, Coordination T21); os.glp withdrawn to #231, to GSA.
- Udi approved, 2026-12-10 10:33 UTC (Calculus #20, record item 203 of GCC): Chat (#155), Consensus DAO (#129) and Charter (#130), each GCE's, Chat with no definition of a message; and the names Guild, Association, Names DAO and Grocery Cooperative (#61), texts not yet.  Next: Calculus T28's commit taking them into calc28; then adopt each by adopt.py and send Code the commit.
