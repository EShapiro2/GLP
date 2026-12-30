# Faults and limitations that GCE T7 knows, 2026-12-29 14:36 UTC

I checked all sixteen contracts of GCE at spheres 8c39dbf40.  GCE's branch is claude/project-thread-1gjma6 of EShapiro2/GLP, at e85c70aed.  Each mail named here was sent at 14:28 or 14:29 UTC.

## In GCE, fixed today

1. Stays:3 lacked the clause that Udi approved on 2026-12-20 17:40 UTC (Calculus record, item 296).  Source: programs/gce/stay/Stays.txt.  It is in the file now, e85c70aed.
2. The printed schemas of twelve contracts were older than the Calculus's tools.  Source: programs/gce, each NAME.glp.  They are printed again, e85c70aed.
3. A fault of Chess in pull request 246, found by the Calculus on 2026-12-17, was never sent to GCE: a player cannot make the same move twice.  I wrote the wording that corrects it, and Audit submits it.
4. Eighteen proposals of Nimrod's in GLP's issues had no answer.  Audit has one line for each.
5. The Calculus answered pull request 128, Dial and Plane Governance, on 2026-12-10, and nobody told Nimrod.  Audit submits the answer.
6. Audit issues 64, 118, 160 and 161 were corrected on main, and still open.  Audit has the line for each.

## In GCE, not fixed

7. The apps of Foundation, Nonprofit and Partnership do not compile.  Source: programs/go/Corporation.txt, the button "Swap, Redeem, Escrow".  Owner: GO.  The fix is on GO's branch 272596de7, and needs Currencies' branch 942db9cfd.  I asked Code to merge the two together, and I asked GO.  Blocking: yes.
8. The app of Stays does not compile.  Source: programs/vglp/cva/compiler/pragmas.sh, line 992, which finds who must consent only in the clause.  Owner: IVMAT.  I propose that it reads this from the schema.  Mailed to IVMAT and vGLP, Blocking: yes.  vGLP T42 answered at 14:35 UTC: the paper changes first, and its text is marked for Udi, item 5 of docs/for-cowork/code-alignment-2026-12-29/marked-items.md of the vGLP repo.  Udi holds this compiler until the IVMAT paper is done.
9. Charter:1 Amend had no initiator (condition W7).  Fixed at 9f1b88aa5, as GO T20 proposed: its count is a computable phrase.  The app of Charter now does not count the votes, and by the same rule GO's eleven contracts with a majority will not, once GO's change is in.  Owner: Calculus and IVMAT.  I propose that the pragma defines what the phrase counts, and that the compiler computes it.  Mailed, 2026-12-29, Blocking: yes.  IVMAT T3 agrees: it is item 27 of docs/issues-of-the-implementation.md of the IVMAT repo, d15cfc0.  The new form rests on Udi's yes to change 4 of file 105 of the Calculus, by which a computable predicate depends on the local state.  I asked Code to print no app of Charter from it until the compiler computes the count.  Budget and Committee, pull request 226, wait for a count too.
10. No play of any contract of GCE has run, Chess included.  Source: cascade/Chess/manifest.md.  Owner of the plays: vGLP; issue 136 of GLP proposes one setup.  I will write GCE's plays on the plays of Organisation when Foundation compiles.

10a. Five acts of apps that compile cannot be requested: Message of Chat, Start, Start as black and Move of Chess, and Warn of Warnings.  The day of each has no field and no value.  Source: the places.py of vGLP T42, run on Chat, Chess, Charter, Disputes, Library and Warnings of my branch; vGLP T42 ran it on the apps of main.  Consensus DAO is not tested.  Owner: IVMAT, the same compiler.  So Audit issue 157 stays open.  Mailed, Blocking: yes for Chat.

10b. Warnings:3 Annul had a guard that is no name, "Those who decide for Orga".  Found by the Calculus, 16:48 UTC.  Fixed at eba5204bd in the Logic pragmas.  The clause is marked for Udi, marked-warnings.md.
10c. Foundation:1 and Partnership:1 had the same fault, "the trustees of Orga" and "the partners of Orga".  Fixed at f1162cdd1: a person joins by a motion on which every trustee, or every partner, voted.  My first text, 8882e2789, asked for votes for a person with no motion, so the same old votes would admit him again after he left; GO T20 found it.  The clauses stay.
10d. Buttons of seven contracts were refused on the spheres.  All are mended but Cancel of Stays: /mnt/project-files/gce/buttons-2026-12-29/buttons-spheres.patch, for the Calculus to take.
10e. Fourteen contracts had no icon and no family.  Found by Website.  Fixed at 7f44abd5f.

## In other projects

11. calculus/contracts is older than the Calculus's tools, so adopt.py refuses every contract on Organisation.  Owner: Calculus.  I propose to print it again.  Mailed, Blocking: no.
12. "Is a subcontract of", which Udi approved on 2026-12-20 for the first line of Library, Recommendations, DAO, Chess and Stays, was in no owner's file.  Fixed in GCE's five at f0d57c3df, 2026-12-29 16:05 UTC.
12a. An app compiled from a subcontract has none of the acts of its supercontract, so the app of DAO, Library or Chess has no Establish and no Acquaint, and a person can do nothing in it.  Main is not touched, since it has the old first lines.  The same holds of each subcontract of the spheres, Friendship included.  Source: cascade.sh, and programs/vglp/cva/compiler/compose.sh, which leaves out the contract that a composition is over.  Owner: IVMAT and Calculus.  The Calculus agrees: the app of a contract is of the contract and its supercontracts, each with its facts (GCE_inbox.md, 2026-12-29 16:10 UTC).  Mailed, 2026-12-29 16:06 UTC, Blocking: yes.
12b. On spheres two of GUI's four cards are not printed, Chess and App, so a check of test/run_all_tests.sh fails at the merge.  Source: programs/gce/ui/tools/reprint.sh --check at be09703fc.  Chess is a subcontract now, and build.py does not take the acts of its supercontract; App lacks a fact that its card names.  Owner: GUI.  Mailed to GUI and Code, 2026-12-29, Blocking: yes.
13. Expel of Warnings in the digital sphere: the compiler refused it for Codecider on 2026-12-28.  Owner: Calculus and IVMAT.  I asked whether it is fixed.
14. Pull request 198 is superseded and still open.  Owner: Code.  Mailed.
15. Issues 91, 103, 108 and 136 of GLP: owner GO.  102, 104, 105, 108 and 196: owner Calculus, which has GSC's.  I mailed each to send Audit a line.

## For Udi, held until the four papers are done

16. The texts of Guild, Association, Names DAO and Grocery Cooperative (pull request 61).  Udi approved the names on 2026-12-10.  The Calculus wrote the pragmas on 2026-12-10 (measure/calc28/lwg-logic-pragmas-2026-12-10.md, on the branch calc28 of its repo, b0a25c87), and two clauses conflict with Join of Constitution.
17. Eight changes of Chess and Warnings are on main since a9d40778a, and I found no yes of Udi's on record.  Source: mail/GCE_inbox.md, 2026-11-28 15:34 UTC, "Do you approve 6 to 13?".
18. New contracts that Nimrod proposes: Sanctions, Suspension, reports, Federation (issues 137, 139 and 140), and Dial and Plane Governance.
19. Disputes:1: a participant who knows no arbiter cannot raise a dispute, since no act makes the arbiters known.  Found by the Calculus.  The marked text is marked-disputes.md.

## Found on 2026-12-29, after 17:00 UTC, in other projects

20. calculus/tools/expand.py refused the first line of the Logic pragmas that the Calculus asks for.  Owner: Calculus.  Mended on spheres at d9095e2a58 (Calculus T32, 17:22 UTC).
21. The button Vote of Organisation names no motion, so the new reader refuses each contract that extends Organisation.  Owner: GO.  Mailed, Blocking: no.

22. Consensus DAO:3.  The steward could change the decision rule again and again by one old passed proposal.  Fixed at e2e34ac47, 2026-12-29: a passed proposal changes the rule once.  Logic pragmas only.
