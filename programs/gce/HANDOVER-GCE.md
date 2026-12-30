# GCE handover (GCE T7, after its 4th compaction, 2026-12-29 23:00 UTC)

GCE is Nimrod Talmon's contracts, `programs/gce` of GLP.  Its record is this file, and its mail is `mail/GCE_inbox.md`.  The rules are `organisation/claude.md` of GLP main.  The next thread is GCE T8.

## Where the work is

One unmerged branch of GLP, `claude/project-thread-1gjma6`, its contracts at 216d2196b.  It is for main only together with the branch `spheres` or after it.  It has:

1. Logic pragmas by which each act has an initiator, and the conditions of W7: d7d50c6ce, 89d9fed1a, and the clauses Disputes:1 and Warnings:1 at ef791a398 (Udi, 2026-12-29 12:14 UTC).
2. DAO, Liquid DAO, Funded DAO: 1616b6a4e (Udi, 2026-12-13 20:29 UTC).
3. Chat (#155), Consensus DAO (#129), Charter (#130): 6aac4174a (Udi, 2026-12-10 10:33 UTC).
4. Chess and Library name parties: 4e729ab8b, f2a091d7b (Udi, 2026-12-26 23:01 UTC).
5. Stays:3 (Udi, 2026-12-20 17:40 UTC, Calculus record, item 296), and each NAME.glp printed at spheres 8c39dbf40: e85c70aed.

## State, checked 2026-12-29

- The texts are those of `calculus/abstract` at spheres f3a7e8404, line by line.  Each NAME.glp is printed over it by adopt.py with the line "% Sphere: abstract.".
- All sixteen pass gcsas.py and syntax.py in both spheres.  The buttons are by Appendix B of the IVMAT paper (Udi, 2026-12-29 22:17 UTC).
- The algorithms of Charter, Foundation, Partnership, DAO, Consensus DAO and Chess are in `programs/vglp/cva/algorithms` of IVMAT-cvgi-107, the one copy, since 861f96afc.  `algorithms/` here has only a faster chess, which IVMAT T3 is to take: follows, mate and autodraw take at most 50,000 goals, and an app stops at 200,000.  `chess/Chess-functions.glp` stays while the old compiler, Section GCE and GUI's `rules.py` read it.  Motion phrases need none.
- `cascade.sh` ran on twelve before Appendix B.  Foundation, Nonprofit, Partnership and Stays wait for the new compiler, IVMAT T3's, branch IVMAT-cvgi-107.
- The list of faults: `/mnt/project-files/gce/faults-2026-12-29/faults.md`.

## Next step

1. When IVMAT T3 has taken `algorithms/`, delete it here.  When the old compiler goes, delete Chess-functions.glp, with GUI T4 and Code T50.
2. A position of Chess stays a text, since a variable of an act is of a type with no recursion (W6; IVMAT T3, 2026-12-30 01:58 UTC).  The parts of 3d050897f are withdrawn.  string_to_term aborts on a wrong text: IVMAT T3 asked GLP T23 for read_term.  When it is there, chess.glp reads by it.  GUI T4 copies the procedures of a position: mail GUI a change of a name there.
3. When spheres changes, print the sixteen again, commit, and tell Code T50 the commit.
4. When the compiler is ready, run `cascade.sh` on Foundation, Nonprofit, Partnership, Stays, and then on each app of a subcontract.
5. GO T20 writes proposer(z,x) and voter(z,x,m) in Organisation next: print the six that inherit from it.  GO gives the bylaws fixed fields: bring foundation.glp to them.

## Open

- Marked for Udi: Disputes:1, `/mnt/project-files/gce/disputes-2026-12-29/marked.md`; Warnings:3, `/mnt/project-files/gce/warnings-2026-12-29/marked.md`.
- #246 (Chess on packages, Tic-Tac-Toe, Packages): Nimrod's, waits for `made(x,g,m,b)` and "parties".
- #128 (Dial and Plane Governance): waits for Nimrod's new text, with no parameters.
- #61 (Guild, Association, Names DAO, Grocery Cooperative): the names are approved; the Calculus's drafts of the pragmas are at b0a25c87 of its repo, `measure/calc28/lwg-logic-pragmas-2026-12-10.md`.  The texts are for Udi after the four papers.
- #226 (Budget, Committee): waits for a count.
- "Do you approve 6 to 13?" (GCE_inbox.md, 2026-11-28 15:34 UTC) has no answer on record.

## How GCE works

- A clause changes only with Udi's yes to marked text.  Logic and Interface pragmas need no yes.
- The owner edits `programs/gce/<dir>/NAME.txt`.  The Calculus prints `calculus/contracts/NAME`, then `adopt.py NAME` prints `NAME.glp`: never by hand.  `ui` is GUI's.
- Checks: `calculus/tools/spheres.py --tree DIR`, then in DIR/abstract `tools/gcsas.py NAME` and `tools/syntax.py NAME`; `deadline_control.py`; `concurrency_control.py`; `cascade.sh name`.
