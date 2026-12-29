# Tests of the mapping from volition-guarded implications to communicating ones

Each NAME.term is a set of contracts and its recipients, as `cvgi.py --term` prints it, and NAME.cvgi is the contract of the protocol, as `cvgi.py` prints it (`programs/vglp/cva/compiler/README.md`, the last section).  Section VG of `test/run_all_tests.sh` holds what `cvgi.glp` prints of NAME.term to NAME.cvgi, checks each implication by `cvgi_check.py`, and takes random runs by `cvgi_run.py`.  When the mapping changes, print the six files again.

- **friendship**: Digital Friendship with its supercontracts, of the branch `spheres` at 7b71d16aa.
- **no_guard**: a test contract in which End, an act with no guard, has the volition of Clear, an act that Alice guards.
- **recipient**: a test contract in which Bob is named as the recipient of Note.  Two acts of Note may have one volition and different voters, so by Definition "Voters, Recipient" of IVMAT the implication is not mapped.
- **payment**, **overdue** and **renewed**, of `voters` only: the payment of IVMAT, Section 6, "The examples".  In the first Bob, the payee, is the recipient of a payment.  In the second he may mark a payment overdue, the mark forbids the atom that a payment adds at him, and so he votes on each payment.  In the third the payment requires that Bob accepts Alice.  By a renewal Bob accepts her no longer, and Alice removes that she has opened to him and adds it again.  So what the payment requires of Alice does not rest on what it requires of Bob, and he votes.
