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

## GCE T4's handover at the refresh, 2026-12-13 21:00 UTC (Udi, 20:53 UTC; organisation/claude.md, "THE REFRESH")

GCE T4 retires with this.  The next thread is GCE T5.  GCE has no paper repo of ours: its record is this file, its mail `mail/GCE_inbox.md` of EShapiro2/Grassroots-Mail, its contracts `programs/gce` of GLP, its branch of GLP `claude/project-thread-uietyz` (a new thread gets a branch of its own; take the commits named below from this one).

### Approved and applied, on GLP main

- Nonprofit:1 (Udi, 2026-11-29 21:13 UTC, PR #198), with Foundation printed again: main faf51b30f.
- PR #229, Chess and the UI of App and Chess (Nimrod), with the Calculus's 111b12d87: main 001f8c0b3.  Chess is GCE's by its % Owner line.
- Library's Look line, `Look: 📚, sharing` (CSSN T20's request; a pragma): main 99711fe33.

### Approved by Udi and not yet applied

- Chat (#155 at 98993cec1), Consensus DAO (#129 at fe7b06f50) and Charter (#130 at d209b42eb), each GCE's, approved 2026-12-10 10:33 UTC (Calculus #20's mail, GCE_inbox.md 2026-12-10 10:41 UTC; record item 203 and docs/marked-changes-19-2026-12-10.md of EShapiro2/GCC-Grassroots-Contracts-Calculus at 99da5b5).  First lines "Chat inherits from Groups.", "Consensus DAO inherits from DAO.", "Charter inherits from Organisation."; Chat has no definition of a message.  None is in programs/gce or calculus/contracts of main at a7bbbfdca.  They wait on Calculus T28 taking them into its branch calc28 and publishing; then GCE adopts each with `calculus/tools/adopt.py --write NAME programs/gce/<dir>` and `adopt.py NAME`, checks `adopt.py --check NAME`, and sends Code the commit.  Merge nothing of them before the Calculus's commit.
- The names Guild, Association, Names DAO and Grocery Cooperative (#61 at e8a96f611), each GCE's, approved the same day; their texts are not approved: Calculus T28 drafts their Logic pragmas first.

### Done and not on main: the DAO fix

- Udi, 2026-12-13 20:29 UTC, item 3: "Fix it", of the fault Calculus T28 found: a member's facts had the DAO's name and no steward, so Bob, a member of Alice's Delos and of Carol's Delos, could vote in Carol's on a proposal delivered to him in Alice's.
- The fix, Logic pragmas only, no contract text: GLP `claude/project-thread-uietyz` ae0ebfda3, in programs/gce/dao/DAO.txt, programs/gce/ldao/Liquid-DAO.txt and programs/gce/fdao/Funded-DAO.txt.  proposal, voted, vote_for, vote_against, passed and rejected take the steward as their last argument, written "x holds p of y's d", "x has voted on p of y's d", "x holds y's vote for p of z's d", "x holds p of y's d as passed".  adopt.py's compile at that commit: DAO extends Knowledge, Liquid DAO extends DAO, Funded DAO extends DAO and Coins: each holds.  Cooperative DAO and Liquid Cooperative (GO's) inherit from Cooperative and need no change.
- It is not to be merged alone: NAME.glp, calculus/contracts and the cascade rows are the Calculus's and Code's to print.  Calculus T28 agreed (GCE_inbox.md 2026-12-13 20:33 and 20:47 UTC) and made the same replacements on calc28, with the six places of Consensus DAO's pragmas ("of Alice's Delos" for "of Delos" after "holds Prop", "for Prop", "against Prop").  There DAO compiles; Liquid DAO, Funded DAO and Consensus DAO fail in gcsas.py with or without the fix ("no act phrase has these effects": Liquid DAO:2 Revoke, Notes:4 Deposit, Consensus DAO:3 Decide by a majority), faults older than the fix, which Calculus T28 took to find.  It publishes the four and tells GCE and Code the commit; Code merges.  GCE T5: read the mail for that commit, check that main's DAO.txt, Liquid-DAO.txt and Funded-DAO.txt carry ae0ebfda3's pragmas, and answer the coordinator.

### Shown to Udi and not answered

- Nothing of GCE T4's.  Of GCE's Cowork session: Coordination #19's mail of 2026-11-28 15:34 UTC in GCE_inbox.md, "Q: Do you approve 6 to 13?", the retrospective items of Chess and Warnings already on main (a9d40778a); I have no record of his answer.

### Waiting on others

- Calculus T28: the DAO publication above; Chat, Consensus DAO and Charter on calc28; its verdict on Dial Governance and Plane Governance (#128) and on #226 (Budget, Committee).
- `programs/gce/app/os.glp` was withdrawn from #229 to #231; Coordination T21 proposed GSA as its owner (2026-12-01), GSA T11 asked.
- directories.py still gives programs/gce/chess to GUI; Coordination T21 proposed dropping that line (2026-12-01).  Check it on main.

### How GCE works, learnt in this thread

- A contract's text changes only with Udi's yes to marked text; its Logic and Interface pragmas need none.  The owner edits `programs/gce/<dir>/NAME.txt`; the Calculus prints and certifies (`calculus/contracts/NAME`, `NAME.glp`); `adopt.py --check NAME` says "verdict is of another text" until it has.  Never write calculus/contracts or NAME.glp by hand.
- `adopt.py`'s compile runs without Dart: in calculus/tools, `import adopt; adopt.compiled(NAME)` gives the schemas and the relations of the first line, which is how the DAO fix was checked.  Section CAS and cascade.sh need Dart, which this container lacks: they are Code's.
- A pull request of Nimrod's is reviewed for GCE's part only; the verdict goes to Code, which posts it on the PR.  Read the % Owner line of a contract, not only directories.py: I called Chess GUI's from directories.py on 2026-12-01 and was wrong.
- The text check (`python3 -I tools/myenglish/check.py --udi`) flags struck words of a marked text; say so when sending it to the coordinator.
- Mail: `bash bin/mail-read GCE "GCE T5" > file`, read whole; `bin/mail-send`, then nudge by the session id of the `Nudge:` line.
