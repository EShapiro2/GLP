# GAI's review of its contracts in the two spheres

GAI T18, 2026-12-19.
The branch spheres of EShapiro2/GLP, at 42769bf, 7f77d69 and cfbaa2f.
7f77d69 changed Make guardian in Guardians:2 and Digital Guardians:2.
The contracts on main are calculus/contracts at GLP main 77554c6.
GAI's paper is EShapiro2/GAI-Grassroots-Building-AI-Resilience-with-AI main c075ca2, read in full.
The contracts are the GAI row of review-2026-12-19/owners.md.
Every source is in sources/.

## 1. AI Agents, of the digital sphere: one revision, Item 1 below

Its files on the branch are those of calculus/contracts/AI-Agents on main, with three names changed.
Digital Guardians is in place of Guardians, Digital Forwarding of Forwarding, and Create of Enter, as Digital Guardians:1 names the act.
That is agreed.
"Signed over Alf's public key" holds in the digital sphere.
Digital Grassroots Contracts has "Persons and digital agents each have a unique cryptographic key pair" (main.tex line 104).
GAI's paper has an AI agent "a program that holds a key pair of its own" (Section 2, "The grassroots social graph").

The revision.
Since 7f77d69, Make guardian of Digital Guardians:2 requires that Bob and Wendy are friends.
AI Agents' Make guardian adds "Bob holds a record of Alf's attestation Proof".
Every person who is a friend of Alf is its principal, or became its friend by AI agent befriend.
AI agent befriend requires that the two know each other.
A person comes to know Alf only by Create or by AI agent acquaint.
Each of the two adds the record at that person.
No act deletes the record.
So Bob holds the record before Make guardian.
R1 of the Calculus is "each literal of its head changes c" (sections/01b-contract-object.tex line 89).
So AI Agents' Make guardian is never ready.
7f77d69 corrected this fault in Guardians (record of Digital Grassroots Contracts, item 20, (b)1).
After the revision every guardian still holds the record.
So the role "the guardians of z" keeps "y holds a record of z's attestation Proof".
The same item is in Digital Grassroots Contracts, main.tex line 387.

## 2. Provenance Groups, of the digital sphere: agreed

Its files on the branch are those of calculus/contracts/Provenance-Groups on main, with Digital Groups in place of Groups.
Digital Groups has the acts and the clause numbers of Groups.
Provenance Groups inherits AI Agents, so Item 1 reaches it unchanged.

## 3. A point open with Maths #36, for both contracts

Alf is the one guard of Agent sign and Agent forward of AI Agents:2.
Alf is the one guard of Agent message of Provenance Groups:1.
The record of Digital Grassroots Contracts has "in the Calculus only a person wills" (item 18, (c)).
In item 20, (c), Maths #36 is to show Udi a clause of AI Agents.
By that clause the guardians of Alf allow it to sign and to forward.
GAI asks that the clause reach Agent message too.
GAI's paper, Section 3.1, has:
"The principal's will is given once, when they create the AI agent; after that the AI agent acts on its own".
It also has "every act of the AI agent requires the attestation" (Section 3.1).
The attestation is a fact of Alf, which Create adds.
Its principal guards Create.
Item 20, (c), has the decision of the guardians in that form.

Since cfbaa2f the branch has Allow and Disallow in Digital Guardians:2, by which those who decide for Wendy allow her a named act.
At cfbaa2f AI Agents and Provenance Groups are unchanged.
Agent sign, Agent forward and Agent message do not yet require that Alf is allowed the act.
GAI asks that the three acts require it, in the form that Maths #36 gives the clause.

## 4. GAI's paper, once the branch moves to main

The paper follows the branch at the merge.
The boxes of AI Agents and Provenance Groups change, in their first lines and in Enter.
The box of Guardians in Section 3.1 changes.
Section 3.3, parts (1) and (2), on Create and Make guardian, changes.
Appendix B's schemas of Guardians:1, 2 and 4 change.
Section 3.1, on the acts an AI agent takes with no guardian, changes once point 3 is settled.
GAI shows Udi each change marked then.

## Item 1: AI Agents, logic-pragmas.txt, clause 2, the full clause

2\. ■ AI acts. Create: Digital Guardians:1, only if Alice holds the item Proof and Alice is the author of Proof, and then Alf holds the attestation Proof and Alice holds a record of Alf's attestation Proof. The principal of Alf attests at its creation, signed over Alf's public key, that Alf runs code signed by its developer. Make guardian: Digital Guardians:2 Make guardian, only if Alf holds the attestation ~~Proof, and then Bob holds a record of Alf's attestation~~ Proof. AI agent acquaint: Digital Guardians:3 Ward acquaint, only if Alf holds the attestation Proof, and then Bob holds a record of Alf's attestation Proof. AI agent befriend: Digital Guardians:3 Ward befriend, only if Alf holds the attestation Proof. AI agent end: Digital Guardians:3 Ward end, only if Alf holds the attestation Proof. AI agents acquaint: Digital Guardians:4 Wards acquaint, only if Alf holds the attestation Proof and Will holds the attestation Seal, and then Alf holds a record of Will's attestation Seal and Will holds a record of Alf's attestation Proof. AI agents befriend: Digital Guardians:4 Wards befriend, only if Alf holds the attestation Proof and Will holds the attestation Seal. AI agents of one guardian befriend: Digital Guardians:4 Wards of one guardian befriend, only if Alf holds the attestation Proof and Will holds the attestation Seal. Sign: Digital Forwarding:1, only if Alice is a person. Forward: Digital Forwarding:2, only if Alice is a person. Agent sign: Alf may create Item by signing it, provided Alf is an AI agent, Alf holds the attestation Proof and Alf has Alice as a guardian. Agent forward: Alf may forward Item to Bob, adding its signature to the signatures Item carries, provided Alf is an AI agent, Alf holds the attestation Proof, Alf has Alice as a guardian, Alf holds the item Item and Alf and Bob are friends. Every act of Alf requires this attestation and names its developer and its principal.

The change is to the Logic pragmas.
contract.txt is unchanged.
