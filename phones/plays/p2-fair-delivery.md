# p2-fair-delivery: a message to an absent friend waits and arrives once

Dan Bachar, 2026-12-01.  The devices are two Android phones, Alice's and Bob's, already friends from `p1-two-phones-lan.md`.  The message is a mini-app invitation: Alice trusts the ping mini-app's compiler, installs ping and invites Bob to it (GSG paper, Section 3).  What must happen is GNA's Sections "Point-to-Point Communication", "Message Protocol" and "Networking Assumptions" ("Fair message delivery": the queue survives the termination of the application; a delivered message is delivered again until it is acknowledged).
<!-- Replaced 2026-12-18 (Phones T1, 2026-12-01 00:52 UTC, item 1: "It should open Dan Bachar, 2026-12-01"): the play opened "Phones Mac, 2026-12-01." -->

## Functions

`send`, `onMessageReceived` (its `senderMessageId` the identifier `send` returned), `acknowledge`; the sender's queue across a restart.

## Network

Both phones on one local network; Bluetooth off on both.

## Script

1. Alice: open the app.  Bob: open the app.  Both connected over `lan`.  Each, where not done before: Trust the compiler key `7743be72598e5079408ac48517f260900ba02c72c4ebd20b1841186509439162`; Install `ping` from `pingapp.glpw`, as setup: "The invitation is the same whether Bob has the program or not" (GSA, Section 5, "Distribution with an invitation").
<!-- Replaced 2026-12-18 (Phones T1, 2026-12-01 00:52 UTC, item 4): 1. Alice: open the app.  Bob: open the app.  Both connected over `lan`.  Each, where not done before: Trust the compiler key `7743be72598e5079408ac48517f260900ba02c72c4ebd20b1841186509439162`; Install `ping` from `pingapp.glpw` (an invitation is shown only to a person who has the mini-app, GSG paper, Section 3). -->
2. Bob: go Home, then close the app (force-stop).
3. When Alice's `layer` reports `onPeerDisconnected` of Bob: Alice: Invite Bob to ping.
4. Wait 30 s.  Alice: go Home, close the app, open it again.
5. Wait 30 s.  Bob: open the app.
6. Bob: accept the invitation.
7. Bob: go Home, close the app, open it again.

## Expectations

1. Within 30 s: `onPeerConnected` on `lan` on both.
2. On Alice, within 35 s: `onPeerDisconnected` of Bob on `lan`.
3. On Alice, within 5 s of Invite: `runtime` sends the invitation on Bob's friend channel; `layer` takes it (`MessageSendingAction`) and queues it for Bob, one pending; nothing is sent while Bob is away.
4. On Alice after the restart: the queued message is still pending for Bob (the queue survives the termination of the application); it is not dropped.
5. On both, within 30 s of Bob's opening: connected over `lan`; Alice's `layer` sends the queued message to Bob; Bob's `layer` reports `onMessageReceived` from Alice whose `senderMessageId` is the identifier Alice's `send` returned for it; Bob's `runtime` applies it and his `screen` shows Alice's invitation to ping.
6. On both, within 30 s: ping reaches `opened(…)` and `greeted(…)`.
7. On Bob after the restart: the invitation is not delivered again: no second `onMessageReceived` with the same `senderMessageId` (it was acknowledged when applied).

## Known at writing

- The friend channel carries nothing after a restart (EShapiro2/GLP#206): Alice's step 4 restart comes after the message is in the layer's queue, so it tests the layer's queue and not the channel; a send made after a restart would hit #206.
- Pixel A (55281FDCH002QK) loses Wi-Fi traffic once the app connects over Bluetooth (EShapiro2/GLP#207): keep its Bluetooth off.
