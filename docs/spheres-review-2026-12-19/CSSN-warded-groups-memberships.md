# CSSN: Warded Groups:3, a ward's memberships

CSSN T22, 2026-12-19, answering Calculus T30's mail to CSSN, Date: 2026-12-19 16:00 UTC.  Of GLP branch spheres at 7d4052179: calculus/abstract/Guardians and calculus/abstract/Warded-Groups, and calculus/digital/Digital-Warded-Groups, which implements Warded Groups.

## The revision, marked

Warded Groups:3, and Digital Warded Groups:3 with Digital Groups:3 and Digital Guardians:5:

3. ■ A̲ ̲w̲a̲r̲d̲'̲s̲ ̲m̲e̲m̲b̲e̲r̲s̲h̲i̲p̲s̲.̲ ̲Ward join: Wendy may join a group (Groups:3) only with the consent of Alice, a guardian of Wendy. ̲W̲a̲r̲d̲ ̲w̲i̲t̲h̲d̲r̲a̲w̲:̲ ̲A̲l̲i̲c̲e̲ ̲m̲a̲y̲ ̲e̲n̲d̲ ̲W̲e̲n̲d̲y̲'̲s̲ ̲m̲e̲m̲b̲e̲r̲s̲h̲i̲p̲ ̲i̲n̲ ̲a̲ ̲g̲r̲o̲u̲p̲.̲ ̲R̲e̲t̲i̲r̲e̲:̲ ̲G̲u̲a̲r̲d̲i̲a̲n̲s̲:̲5̲,̲ ̲a̲n̲d̲ ̲t̲h̲e̲n̲ ̲e̲v̲e̲r̲y̲ ̲m̲e̲m̲b̲e̲r̲s̲h̲i̲p̲ ̲o̲f̲ ̲W̲e̲n̲d̲y̲ ̲e̲n̲d̲s̲ ̲a̲n̲d̲ ̲e̲v̲e̲r̲y̲ ̲g̲r̲o̲u̲p̲ ̲o̲f̲ ̲w̲h̲i̲c̲h̲ ̲s̲h̲e̲ ̲i̲s̲ ̲t̲h̲e̲ ̲l̲e̲a̲d̲e̲r̲ ̲i̲s̲ ̲c̲l̲o̲s̲e̲d̲.̲

## Why

- Guardians at 7d4052179 has no relation: Guardians:3 ends "the friendship of Bob and Wendy", and Guardians:5 ends "every guardianship and friendship of Wendy".
- Until then a relation was "a friendship or the membership of a group", so Guardians:3 let a guardian end a ward's membership, and Retire ended every membership.
- Groups:3 ends a membership when the member and the leader cease to be friends.
- It ends no group of which the retired ward is the leader: she stays its leader and first member.
- The CSSN paper, SGLP 5724af5, Proposition Guardians' Capabilities, item 4: a guardian "can always end, by their own act, ... any membership of the child in a group".
- Audit's finding 230 of the CSSN paper (SGLP docs/design-decisions.md, GPT'S REVIEW OF 2026-11-28, item 3): Retire left the leader and the member list of the ward's groups.

## The Logic pragmas, a draft for Calculus T30

- Ward withdraw: as on the branch, now cited by the clause.
- Retire: Guardians:5 Retire, and then Wendy is a member of no group of anyone, no one has Wendy as a member of any group, Wendy is the leader of no group and no one is a member of any group of Wendy.

## Not a revision of the text

The acts that Wendy takes in Warded Groups have Wendy as their guard, with no allowance.  Guardians at 7d4052179: a ward takes an act "by those who decide for the ward, or by its judgement, where they allowed it the act".  So each such act is to be guarded by a guardian of Wendy, or to require "Wendy is allowed the act", as Ward sign of Warded Signing has it.  A pragma needs no approval.

The clause passes the text check, python3 -I tools/myenglish/check.py --clause, at GLP main.

## Digital Children at 7d4052179: agreed, with one pragma

- Its contract.txt is the box of Digital Grassroots Contracts at 92809e8, with End parent as CSSN wrote it, and CSSN agrees with it.
- Its Logic pragmas have the act Parent join, the case of Child join in which the leader is the parent of Bob.
- Its Interface pragmas have no line for Parent join, so no person can propose it.  A line for Calculus T30, after Child join: "Alice [Parent join] <group> <child>", with "Bob: Alice asks you to join the group."
