# The program of Rendezvous, by the compiler of the IVMAT paper

The contract is `calculus/digital/Rendezvous/logic-pragmas.txt` of this commit: the text of GLP `new-cascade` f67e89d5c, with the condition of Use link of 3bc14f0f4, "Dave does not have Link registered for Bob".  Udi has not approved the condition, so this is on a branch only.

`rendezvous.term` is what `programs/vglp/cva/platform/term.sh` prints of the contract with its supercontracts.  The other files are the program, which `APP=1 programs/vglp/cva/platform/compile.sh rendezvous.term <directory>` prints of it.  The three scenes of `programs/tests/vglp/cvgi/rendezvous.scene` run in it as recorded in `rendezvous.seen`.

`uses_a_link.txt` is what the third scene commits, with `alice` for her key and `Link` for the link.  Alice signs a link of Wendy, her server, and registers it (acts 28 and 29).  Alice presents it, and Wendy refuses.  Bob presents it (act 30), and Wendy gives Alice and Bob the address of each other by it (act 31).  Bob presents it again, then Carol, and Wendy refuses both.  The step `refused_act` waits for each refusal of act 30, and the act after it shows that the refusal came: Befriend of Alice and Bob, Unfriend of Bob, Befriend of Carol and Alice.  By the contract without the condition Alice's own presentation is committed, and the scene ends there.
