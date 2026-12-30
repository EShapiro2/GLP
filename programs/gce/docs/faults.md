# Faults and limitations that GCE knows (GCE T7, 2026-12-29; GCE T8, 2026-12-30 13:50 UTC)

I checked all sixteen contracts of GCE at spheres 8c39dbf40.  GCE's branch is claude/project-thread-1gjma6 of EShapiro2/GLP, at e85c70aed.  Each mail named here was sent at 14:28 or 14:29 UTC.

## In GCE, fixed today

1. Stays:3 lacked the clause that Udi approved on 2026-12-20 17:40 UTC (Calculus record, item 296).  Source: programs/gce/stay/Stays.txt.  It is in the file now, e85c70aed.
2. The printed schemas of twelve contracts were older than the Calculus's tools.  Source: programs/gce, each NAME.glp.  They are printed again, e85c70aed.
3. A fault of Chess in pull request 246, found by the Calculus on 2026-12-17, was never sent to GCE: a player cannot make the same move twice.  I wrote the wording that corrects it, and Audit submits it.
4. Eighteen proposals of Nimrod's in GLP's issues had no answer.  Audit has one line for each.
5. The Calculus answered pull request 128, Dial and Plane Governance, on 2026-12-10, and nobody told Nimrod.  Audit submits the answer.
6. Audit issues 64, 118, 160 and 161 were corrected on main, and still open.  Audit has the line for each.

## In GCE, not fixed

7 to 10a.  Closed, 2026-12-30.  All sixteen contracts compile with IVMAT's compiler, and the twenty plays of `plays.sh` run to the end, the counts of Charter, Foundation and Partnership included.

10b. Warnings:3 Annul had a guard that is no name, "Those who decide for Orga".  Found by the Calculus, 16:48 UTC.  Fixed at eba5204bd in the Logic pragmas.  The clause is marked for Udi, marked-warnings.md.
10c. Foundation:1 and Partnership:1 had the same fault, "the trustees of Orga" and "the partners of Orga".  Fixed at f1162cdd1: a person joins by a motion on which every trustee, or every partner, voted.  My first text, 8882e2789, asked for votes for a person with no motion, so the same old votes would admit him again after he left; GO T20 found it.  The clauses stay.
10d. Buttons of seven contracts were refused on the spheres.  All are mended but Cancel of Stays: /mnt/project-files/gce/buttons-2026-12-29/buttons-spheres.patch, for the Calculus to take.
10e. Fourteen contracts had no icon and no family.  Found by Website.  Fixed at 7f44abd5f.

## In other projects

11. calculus/contracts is older than the Calculus's tools, so adopt.py refuses every contract on Organisation.  Owner: Calculus.  I propose to print it again.  Mailed, Blocking: no.
12. "Is a subcontract of", which Udi approved on 2026-12-20 for the first line of Library, Recommendations, DAO, Chess and Stays, was in no owner's file.  Fixed in GCE's five at f0d57c3df, 2026-12-29 16:05 UTC.
12a. Closed, 2026-12-30.  The app of a subcontract has the acts of its supercontracts, as the plays show.
12b. Closed, 2026-12-30.  `ui/tools/reprint.sh --check` gives four cards that are the same.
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

## Found on 2026-12-30 by the plays

23. Funded DAO: a member who holds coins of their own cannot fund the DAO.  `possibly()` of calculus/tools/gcsas.py reads "Dave possibly" as "Dav", so two cases are lost.  Owner: Calculus.  The mending is `(?![A-Za-z])` after NAME in its line for `nm`.  Then Funded-DAO.glp is to be printed again.
24. Organisation, Foundation, Partnership, Disputes, Charter, Warnings: if the bylaws let a majority or all officers decide, no motion can appoint an officer or make an organ, and in Organisation, Disputes, Charter and Warnings none can admit or expel.  Organisation has no phrases to_appoint and to_make_organ, and its line Computable lacks to_admit and to_expel.  Owner: GO and Calculus.  The compiler then has to show also a motion phrase that no act names: with the phrases declared, the app proposes the motion `none`.  Owner: IVMAT.  The case: /mnt/project-files/gce/motions-2026-12-30.
25. The lists of the apps have the new form in programs/gce.  The same change for calculus is lists-digital-revision.patch, /mnt/project-files/gce/lists-2026-12-30.
26. Stays:3 Cancel pays Alice-coins back, and no act of Coins does so, so Stays is no subcontract of Coins (Lean Paper T3, 13:17 UTC).  The first line would be "Stays inherits from Coins and Time."  It waits for Udi's yes, which the thread of the Calculus asks for.
27. In the app of Warnings, Withdraw is shown for each pair of agents that Alice knows, since no atom of hers records a warning that she gave.  In Disputes, Raise is shown for each pair of persons, since the state has no arbiter: marked-disputes.md.
