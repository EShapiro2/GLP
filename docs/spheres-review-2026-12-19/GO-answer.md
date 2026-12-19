# GO's review of its contracts in the two spheres

GO T18, 2026-12-19.
Read in full: the branch spheres of EShapiro2/GLP at 42769bf, and Guardians:2 at 7f77d69.
Read in full: calculus/contracts on GLP main 77554c6.
Read in full: the paper, EShapiro2/GO-Grassroots-Organisations main a5479eb, main_characterisation_ArXiv.tex, and its record, docs/decisions.md.
The sources quoted below are in sources/.

## Each contract

1. GO agrees to 26 abstract contracts as printed, each as on main.
They are Ads, Appointments, Backed Community Bank, Bank, Booking, Central Bank, Commercial Bank, Community Market, Community Network, Constitution, Consumers' Cooperative, Cooperative, Cooperative DAO, Corporation, Democratic Community, Gigs, Liquid Cooperative, Lodging, Meeting Rooms, Mutual Credit, Rides, Shareholding Corporation, Shares, Single-Person Company, Trading Company and Workers' Cooperative.
2. GO agrees to Digital Backed Community Bank and Digital Booking as printed.
3. Organisation: one revision of its Logic pragmas, item 1 below.
On main, Found by an organisation requires that Orga has no identity.
So only a new Orga is founded.
The rule of spheres.py for Organisation deletes that condition with the atom identity.
It puts no condition in its place, so an organisation may found an existing Orga.
Item 1 requires that Orga is not an organisation, the ward of the renaming of Guardians.
4. Digital Organisation, Digital Bank, Digital Community Network and Digital Community Market: one revision each, items 2 to 5 below.
The first line of their Logic pragmas cites the paper of the abstract contract: GSC, SGC or GRH.
That paper has no digital contract, and their contract.txt cites none.
Items 2 to 5 delete the citation, and the rest of each is agreed.
5. Make guardian at 7f77d69 (the record of Digital Grassroots Contracts, item 20): agreed for Organisation.
Appoint, Organisation:4, is Make guardian.
So Orga may appoint a participant only after Orga and he know each other and are friends, by Ward acquaint and Ward befriend of Guardians:3.
Join makes neither.

## For Calculus T30, on Ward

Ward:1 Create of the abstract sphere requires nothing of the ward it creates (sources/abstract-Ward-logic-pragmas-42769bf.txt).
The text Udi approved on 2026-12-17 has "After x creates z, which requires z does not have an identity: z has an identity, z is a ward, z has x as a guardian and x is a guardian of z."
That text is in /mnt/project-files/calculus/wards-2026-12-17/sources/, section 4 of the approved texts.
Found, Organisation:1, is Guardians:1 and so Ward:1, with the same gap.
GO recommends the held Ward as Udi approved it.
Item 1 holds either way.

## For GO's paper, after the branch moves to main

The paper lags main.
GO prints its boxes again after the merge, by docs/tools/boxes.py.
GO first changes boxes.py to read the sign "at most" of Backed Community Bank.
The boxes then have Identity for Knowledge, and Notes and Coins:1 as in the abstract sphere.
They have Organisation:1 and Ads as on main, a box for Democratic Community, and each first line as contract.txt has it.
The prose then has Retire of Orga by an officer, with the consent of those who decide for Orga (Guardians:5).

## How spheres.py would print the revisions

Item 1: the rule of Organisation prints ", which requires that z is not an organisation: z is an organisation,".
It prints it in place of ", which requires z does not have an identity: z has an identity, z is an organisation,".
Item 1 has "requires that", as the Calculus paper has it (sections/01a-english.tex line 33, GCC main bed56d0).
The other lines of the abstract sphere have "requires" as on main, which the tools read.
Items 2 to 5: the first line of the Logic pragmas of Digital X has no reference in parentheses.
gcsas.py has not checked them: on a tree of the abstract sphere it stops at Guardians:1, with item 1 and without it.
Maths #36 reported that stop (its mail to Coordination, 2026-12-19 04:52 UTC).

## The revisions, marked

Each item is the full line.
Logic pragmas need no approval of Udi: "yes. you don't need my approval to change pragmas" (Udi, 2026-11-20 20:22 UTC, to GO #14; GO's record, item 36).

1. Organisation, the abstract sphere, its Logic pragmas, line 28 (calculus/abstract/Organisation/logic-pragmas.txt at 42769bf).

After x founds z with w in the role r,̲ ̲w̲h̲i̲c̲h̲ ̲r̲e̲q̲u̲i̲r̲e̲s̲ ̲t̲h̲a̲t̲ ̲z̲ ̲i̲s̲ ̲n̲o̲t̲ ̲a̲n̲ ̲o̲r̲g̲a̲n̲i̲s̲a̲t̲i̲o̲n̲: z is an organisation, z has x as an officer, x is the creator of z, x is an officer of z, x and z know each other, x and z are friends, z has x as its first officer, x holds the role r in z, z has x in the role r, x is a participant of z, z has x as a participant and w is the founder of z.

2. Digital Organisation, its Logic pragmas, line 2 (calculus/digital/Digital-Organisation/logic-pragmas.txt at 42769bf).

Digital Organisation renames Digital Guardians, and extends and augments it ~~(GSC, From Grassroots Contract to Grassroots App, https://arxiv.org/abs/2609.06231)~~.

3. Digital Bank, its Logic pragmas, line 2 (calculus/digital/Digital-Bank/logic-pragmas.txt at 42769bf).

Digital Bank unites Digital Organisation and Digital Denominated Currencies, and extends the union ~~(SGC, Sovereign Grassroots Currencies: A CBDC Architecture for Credit and Monetary Policy, https://arxiv.org/abs/2609.27727)~~.

4. Digital Community Network, its Logic pragmas, line 2 (calculus/digital/Digital-Community-Network/logic-pragmas.txt at 42769bf).

Digital Community Network extends Digital Backed Community Bank, and augments it ~~(SGC, Sovereign Grassroots Currencies: A CBDC Architecture for Credit and Monetary Policy, https://arxiv.org/abs/2609.27727)~~.

5. Digital Community Market, its Logic pragmas, line 2 (calculus/digital/Digital-Community-Market/logic-pragmas.txt at 42769bf).

Digital Community Market unites Digital Community Network, Digital Overlay and Digital Recommendations, and extends and weakens the union ~~(GRH, Grassroots Ride-Hailing, in preparation)~~.

