# Shareholding Corporation, governed by its shareholders, one share one vote (GO T18, 2026-12-21, revised 14:20 UTC)

For Udi's approval.  Audit issue 335, Udi, 2026-12-21 11:39 UTC: "a problem with shareholding corporation: it does not say that it is governed by their shareholders, one share is one vote".  Against GLP branch spheres 7f2efcb46, calculus/abstract/Shareholding-Corporation/contract.txt.  Revised after the auditors' comment of 13:28 UTC: Retire is added, and each vote is for one act.

The two items, marked (inserted text underlined):

A *shareholding corporation* is a corporation g̲o̲v̲e̲r̲n̲e̲d̲ ̲b̲y̲ ̲i̲t̲s̲ ̲s̲h̲a̲r̲e̲h̲o̲l̲d̲e̲r̲s̲,̲ ̲o̲n̲e̲ ̲s̲h̲a̲r̲e̲ ̲o̲n̲e̲ ̲v̲o̲t̲e̲,̲ ̲whose bylaws name two roles, *shareholder*, held by every person who holds a share of Orga, and *director*, held by its first officer.

2̲.̲ ̲■̲ ̲G̲o̲v̲e̲r̲n̲a̲n̲c̲e̲.̲ ̲A̲p̲p̲o̲i̲n̲t̲ ̲a̲n̲d̲ ̲E̲s̲t̲a̲b̲l̲i̲s̲h̲ ̲(̲O̲r̲g̲a̲n̲i̲s̲a̲t̲i̲o̲n̲:̲4̲)̲,̲ ̲E̲n̲d̲ ̲g̲u̲a̲r̲d̲i̲a̲n̲ ̲(̲G̲u̲a̲r̲d̲i̲a̲n̲s̲:̲2̲)̲,̲ ̲R̲e̲t̲i̲r̲e̲ ̲(̲G̲u̲a̲r̲d̲i̲a̲n̲s̲:̲5̲)̲ ̲a̲n̲d̲ ̲A̲m̲e̲n̲d̲ ̲(̲O̲r̲g̲a̲n̲i̲s̲a̲t̲i̲o̲n̲:̲5̲)̲,̲ ̲e̲a̲c̲h̲ ̲o̲n̲l̲y̲ ̲i̲f̲ ̲t̲h̲e̲ ̲h̲o̲l̲d̲e̲r̲s̲ ̲o̲f̲ ̲a̲ ̲m̲a̲j̲o̲r̲i̲t̲y̲ ̲o̲f̲ ̲t̲h̲e̲ ̲s̲h̲a̲r̲e̲s̲ ̲v̲o̲t̲e̲ ̲f̲o̲r̲ ̲t̲h̲a̲t̲ ̲a̲c̲t̲.̲

So the shareholders choose and remove the directors and the organs, retire the corporation and amend the bylaws, and the directors set the dividend (clause 1).  A director who resigns, leaves or ends his friendship with Orga ends his office by his own act, with no vote.

The Logic pragmas (no approval needed): Shareholding-Corporation-logic-pragmas.txt and Shareholding-Corporation.diff beside this file.  Each act of clause 2 cites the act of Organisation, Officer expel among them, with a computable condition of Orga that names that act and its places: "the holders of a majority of the shares of Orga voted that Carol appoints Bob in the role Role", "... that Carol ends Bob's office in Orga", "... that Alice makes Will an organ of Orga", "... that Alice retires Orga", "... that Alice amends the bylaws of Orga as Motion says" (sas-Shareholding-Corporation-2.txt).  The shares counted are those held when the act is taken.  gcsas.py: 72 abstract contracts, 0 with a fault (gcsas-7f2efcb46.txt); syntax.py: only Set dividend, the count of the directors' votes, as before (syntax-Shareholding-Corporation.txt).

Open, with the count of votes (the Calculus, Section 6.3): a vote recorded as a fact, its time, and its use once.  A computable condition is true of Orga's state and is not consumed, so a vote for Bob's appointment stays true after he is removed by another vote.
