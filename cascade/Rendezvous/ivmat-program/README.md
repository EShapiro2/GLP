# The program of Rendezvous, by the compiler of the IVMAT paper

The contract is `calculus/digital/Rendezvous/logic-pragmas.txt` of this commit: the text of GLP `new-cascade` f67e89d5c, with the condition of Use link of 3bc14f0f4, "Dave does not have Link registered for Bob".  Udi has not approved the condition, so this is on a branch only.

`rendezvous.term` is what `programs/vglp/cva/platform/term.sh` prints of the contract with its supercontracts.  The other files are the program, which `APP=1 programs/vglp/cva/platform/compile.sh rendezvous.term <directory>` prints of it.  The two scenes of `programs/tests/vglp/cvgi/rendezvous.scene` run in it as recorded in `rendezvous.seen`.
