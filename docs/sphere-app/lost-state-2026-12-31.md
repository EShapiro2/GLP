# What happens when a phone loses its state and keeps its key

Code T51, 2026-12-31 08:40 UTC.  A run of three phones in our test, at GLP a84586a77 of code/sphere-app, Digital Children: Alice and Bob are friends, and Alice has entered the child Carol.  Alice's app ends on the screen, with no save, and starts again.

1. Alice's phone asks her again to undertake the contract.  She has no contact, no friend, no child and no group.
2. Bob's phone still shows Alice among his contacts and friends.  Carol's phone still shows Alice as her friend.  Nothing tells them that Alice lost everything.
3. Bob writes to Alice.  His message waits without end, and Alice sees nothing.
4. Bob is near, and Alice requests Acquaint.  Bob is asked nothing.  Bob requests it, and Alice is asked nothing.  Both requests wait without end.
5. So with that key Alice cannot become a contact, a friend or a guardian again.  Carol has lost her only guardian.
6. The one way back today: Alice erases the app, gets a new key, and starts as a new person.  Carol cannot leave her old guardian, so she too starts anew.

## The steps of the test

The phones are those of glp_multiagent/test/sphere_phones_test.dart, over the simulated layer of glp_multiagent/test/helpers/air.dart.  In that layer a message to a phone that is away waits, and a phone that leaves is reported lost and is found again.

1. Alice and Bob each start, undertake, and open the place.
2. Alice requests Acquaint with Bob, and Bob says yes.  Alice requests Befriend with him, and Bob says yes.
3. Carol's phone starts as a new phone of a child, and her holder chooses Alice.  Alice requests Enter with it.
4. Alice's phone leaves the layer, and its host is disposed with no save.
5. A new host of Alice starts with the same key and the same store.  The running mark is set, so it discards the state and starts in the next incarnation.  Alice undertakes and opens the place.
6. Bob requests Message to Alice.  After 2 seconds Alice shows nothing, and Bob's act waits.
7. Alice requests Acquaint with Bob.  After 2 seconds Bob has no question.
8. Bob requests Acquaint with Alice.  After 2 seconds Alice has no question, and Bob's act waits.

The agents of the sphere speak by Cold-call to a key (sphere.glp.txt, "The network"), and have no channel between them.  So no reader is widowed at Bob, and the program has nothing by which it learns the loss.  That may be the whole reason of items 2 to 4; I have not traced the messages.

## Recommendation

1. First, part B of the text of IGLP (GLP #24, 2026-12-31 08:25 UTC): a save at each rest, on the screen too.  Then a state is lost only with the phone or its disk.
2. After it, the recovery of a state from the peers, which the IGLP paper names and which has no code.
