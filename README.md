# The contracts of the village

Villagers is a grassroots contract that we designed to address the needs of villagers.
This branch has its 13 contracts: Villagers, the six groups that it unites, and the six contracts that the village adds to the digital sphere, with Digital Children, printed from EShapiro2/Children.

They are printed here from the repository of the paper, EShapiro2/Villagers, at commit 4bbdf9cb4c6a842245f240f86992e19a8f1cf150.
This branch is not merged into main.

For each contract NAME, the directory `contracts/NAME/` has:

- `contract.txt`, the contract.
- `logic-pragmas.txt`, its Logic pragmas, for the six contracts that have clauses.
- `interface-pragmas.txt`, its Interface pragmas, for the same.
- `schemas.txt` and `full-schemas.txt`, its implications, and those with every implication that it inherits, as the Calculus's `gcsas.py` prints them.
- `full-contract.txt`, the contract with every clause that it inherits, as the Calculus's `expand.py` prints it.

`contracts/MASTER.txt` names the commit of the branch spheres whose `calculus/digital` they inherit from, and the commit of EShapiro2/Children.
