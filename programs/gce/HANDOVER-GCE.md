# GCE handover (GCE T7, after its 3rd compaction, 2026-12-29 20:28 UTC)

GCE is Nimrod Talmon's contracts, `programs/gce` of GLP.  Its record is this file, and its mail is `mail/GCE_inbox.md`.  The rules are `organisation/claude.md` of GLP main.  The next thread is GCE T8.

## Where the work is

One unmerged branch of GLP, `claude/project-thread-1gjma6`, its contracts at 3559e8ac1.  It is for main only together with the branch `spheres` or after it.  It has:

1. Logic pragmas by which each act has an initiator, and the conditions of W7: d7d50c6ce, 89d9fed1a, and the clauses Disputes:1 and Warnings:1 at ef791a398 (Udi, 2026-12-29 12:14 UTC).
2. DAO, Liquid DAO, Funded DAO: 1616b6a4e (Udi, 2026-12-13 20:29 UTC).
3. Chat (#155), Consensus DAO (#129), Charter (#130): 6aac4174a (Udi, 2026-12-10 10:33 UTC).
4. Chess and Library name parties: 4e729ab8b, f2a091d7b (Udi, 2026-12-26 23:01 UTC).
5. Stays:3 (Udi, 2026-12-20 17:40 UTC, Calculus record, item 296), and each NAME.glp printed at spheres 8c39dbf40: e85c70aed.

## State, checked 2026-12-29

- All sixteen pass gcsas.py and syntax.py in both spheres.  Charter's count is a computable phrase since 9f1b88aa5, and the compiler does not compute it yet (IVMAT's item 27).  Udi approved file 107 of the Calculus on 2026-12-29 at 19:35 UTC.
- `cascade.sh` exits 0 on twelve; on Funded DAO only with the new Coins of the merge.  Foundation, Nonprofit and Partnership wait for GO's branch 272596de7 and Currencies' 942db9cfd.  Stays waits for the compiler, step 1.
- The list of faults: `/mnt/project-files/gce/faults-2026-12-29/faults.md`.
- The texts are those of `calculus/abstract` at spheres 8e9064845, but for the Logic pragmas of Stays and Warnings, which the Calculus is to take.  The sixteen NAME.glp are printed over spheres af26fab9c, by adopt.py with the line "% Sphere: abstract.".
- Nonprofit:1 is to cite GO's written acts of Pay (Financial Organisation).

## Next step

1. When the compiler reads the line, add "Bob consented at [Book]" to Stays, under Cancel (item 5 of vGLP T42).
2. When spheres has GO's and Currencies' branches, print and run `cascade.sh` on Foundation, Nonprofit and Partnership.
3. No app of a subcontract (Library, Recommendations, DAO and its heirs, Chess, Stays) is printed at the merge until the compiler takes the supercontracts too, as Establish of Acquaintance (Calculus T32, 2026-12-29 16:10 UTC).
4. When Udi approves item 6 of vGLP T42 (`docs/for-cowork/code-alignment-2026-12-29/marked-items.md` of the vGLP repo) and IVMAT T3 sends the types of the arguments, write the algorithms of all_voted (Charter), all_trustees, to_admit and keeps_purpose (Foundation), and all_partners and to_admit (Partnership), as typed GLP procedures in NAME-functions.glp beside each contract (GCE_inbox.md, 2026-12-29 15:34 UTC).  Then write the majorities of DAO and Consensus DAO as such phrases, so Pass and Reject lose the field <votes>.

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
