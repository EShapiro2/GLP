# Bonds:1 Redeem bond: whose date judges maturity

Currencies T27, 2026-12-19, for Maths #37.  The sources, each read in full by Currencies T27:

1. Calculus T30's mail to Currencies, EShapiro2/Grassroots-Mail mail/Currencies_inbox.md, 2026-12-19 16:00 UTC: send the Logic pragmas of Bonds:1 with today at the guard.
2. The Calculus's record, EShapiro2/GCC-Grassroots-Contracts-Calculus 0002308, docs/design-decisions.md, item 283 (f): "So W7 stays, and Bonds:1 Redeem bond is to place the date at its guard".
3. W7, the same repo at 0002308, sections/01b-contract-object.tex, line 24.
4. The Logic pragmas of Bonds:1, EShapiro2/GLP branch spheres 7d4052179, calculus/abstract/Bonds/logic-pragmas.txt, line 5: "Redeem bond: Alice may redeem a Bob-bond due Day against a Carol-coin, provided Alice knows Bob, the current date is Today for Bob and Day is at most Today."
5. The GB paper, EShapiro2/Grassroots-Bonds 991619e, sections/bonds.tex, line 51: "Digitally, each party's machine reads the current date from its device's clock, and a bond presented to its issuer is judged mature by the date the issuer's machine reads."  Its schemas, sections/appendix-schemas.tex, lines 22 and 23, have today(t) at the issuer's role q of redeem_bond and redeem_bond_against_bond.
6. syntax.py on the branch spheres at 7d4052179: "Bonds:1 Redeem bond: W7, no initiator: Alice is not given Today" (/mnt/project-files/calculus/spheres-2026-12-19/syntax-abstract.txt).

The conflict: with the date at the guard, the bearer's date judges maturity, and the GB paper has the issuer's.  Bonds:1 does not ask the issuer, so a bearer whose clock runs ahead could redeem a bond before it is due.

The recommendation: keep the issuer's date, and widen W7 to a functional computable atom of any agent of the implication.  The value is read at that agent's place when the act is taken.  W7, marked:

*Initiator.*  The variables *given by* an agent x are defined inductively.  A variable is given by x if it occurs in a primitive body atom of x or, if x ∈ Q, in H.  The last argument of a functional computable body atom of ~~x~~ a̲n̲ ̲a̲g̲e̲n̲t̲ ̲o̲f̲ ̲C̲ is also given by x if each variable of the other arguments of that atom is given by x.  An agent x of C is an *initiator* if each other universally quantified variable is given by x.  C has an initiator.  If Q is not empty, an initiator is in Q.

The other way keeps W7 and puts the bearer's date in Bonds:1, "the current date is Today for Alice"; it needs the GB paper's line 51 and its two schemas revised, marked, and it lets a bearer's clock decide.
Denominated Currencies:1 Issue denominated bond is the issuer's own act, so its date at its guard, the officer in its form for an organisation, needs no change of meaning.
