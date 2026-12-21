# Central Bank:2, the policy rate goes to each governor (GO T18, 2026-12-21)

For Udi's approval, through Maths #42.  Calculus T30's syntax check (mail to GO, 2026-12-21 08:38 UTC; Calculus 57e2f96, Definition Syntax, W7) finds that Lend of Central Bank:3 has no initiator: the governor Alice who lends is not given Rate, the policy rate, which Orga holds.  With the rate sent to each governor, as the stake is sent to each participant in Community Network:1, Alice holds it, and Lend is left with the count of votes only, which the logic does not have yet.

The item, marked (inserted text underlined):

2. ■ Set policy rate: The committee members may set the policy rate for a term,̲ ̲a̲n̲d̲ ̲t̲h̲e̲ ̲r̲a̲t̲e̲ ̲t̲h̲e̲n̲ ̲g̲o̲e̲s̲ ̲t̲o̲ ̲e̲a̲c̲h̲ ̲g̲o̲v̲e̲r̲n̲o̲r̲.

The Logic pragmas (no approval needed): Central-Bank-logic-pragmas.txt and .diff beside this file, on GLP spheres 4a1dc1fd0: an act Send policy rate, with no guard, and Lend reads "Alice holds the policy rate of Orga for Term at the number Rate".  gcsas.py: 72 abstract contracts, 0 with a fault (gcsas-4a1dc1fd0.txt); syntax.py Central-Bank: only Double and Votes, the count (syntax-Central-Bank.txt).
