# p2-lan-loss: two friends lose and regain the local network

Dan Bachar, 2026-12-01.  The devices are two Android phones, Alice's and Bob's, already friends from `p1-two-phones-lan.md` (its steps 1 to 6, run first where they are not).  What must happen is GNA's Sections "Connection and Reachability", "ANNOUNCE and Liveness" ("Heartbeat") and "Proximity Underlays", and the WAN group's local-network functions (GNA, "Local network identity").
<!-- Replaced 2026-12-18 (Phones T1, 2026-12-01 00:52 UTC, item 1: "It should open Dan Bachar, 2026-12-01"): the play opened "Phones Mac, 2026-12-01." -->

## Functions

`onPeerConnected` and `onPeerDisconnected` on `lan`; `lan.onPeerDiscovered` and `lan.onPeerLost`; `wan.onNetworkChanged` and `wan.onConnectivityStatusChanged`.

## Network

Both phones on one local network; Bluetooth off on both, so that only the LAN carries the play.

## Script

1. Alice: open the app.  Bob: open the app.
2. Bob: turn Wi-Fi off.
3. Wait 60 s.  Bob: turn Wi-Fi on.
4. Wait 60 s.  Bob: go Home, then close the app (force-stop).
5. Wait 60 s.  Bob: open the app.

## Expectations

In each phone's log, within the bound given; a key is the other phone's.

1. Within 30 s: both `layer`s declare the other a known peer, discover it on `lan` under closed trust and report `onPeerConnected` on `lan`.
2. On Bob, at once: `onNetworkChanged(N, null)`, N his network's identity, and `onConnectivityStatusChanged(A, null)`, A his public address, where he had one.  On Bob, within 35 s, `onPeerDisconnected` of Alice on `lan`, and on Alice, within 35 s, `onPeerDisconnected` of Bob on `lan`: each side tears the LAN session down after two silent heartbeat intervals of 10 s, checked on the next tick, up to 30 s, and a margin (GNA, "ANNOUNCE and Liveness").  `lan.onPeerLost` of the other, on either side, is recorded, not required: GNA, "Discovery", gives it no bound, and an mDNS record with no goodbye stays observed until it expires.  Neither `runtime` reports an error.
<!-- Replaced 2026-12-18 (Phones T1, 2026-12-01 00:52 UTC, item 3): 2. On Bob, at once: `onNetworkChanged(N, null)`, N his network's identity, and `onConnectivityStatusChanged(A, null)`, A his public address, where he had one; `onPeerDisconnected` of Alice on `lan`.  On Alice, within 35 s (stale after two silent heartbeat intervals of 10 s, checked on the next tick: up to 30 s, and a margin): `onPeerDisconnected` of Bob on `lan`, and `lan.onPeerLost` of Bob.  Neither `runtime` reports an error. -->
3. On Bob, within 15 s of Wi-Fi on: `onNetworkChanged(null, N)`, the same N as before, and `onConnectivityStatusChanged(null, A')`.  On both, within 30 s: the other discovered on `lan` again and `onPeerConnected` on `lan`.
4. On Alice, within 35 s: `onPeerDisconnected` of Bob on `lan`.  `lan.onPeerLost` of Bob is recorded, not required (GNA, "Discovery", as in expectation 2).
<!-- Replaced 2026-12-18 (Phones T1, 2026-12-01 00:52 UTC, item 3): 4. On Alice, within 35 s: `onPeerDisconnected` of Bob on `lan`; `lan.onPeerLost` of Bob (the service withdrawn, or not seen again). -->
5. On both, within 30 s of Bob's opening: `onPeerConnected` on `lan`; the friendship is intact on both screens.

## Known at writing

- Pixel A (55281FDCH002QK) loses Wi-Fi traffic once the app connects over Bluetooth (EShapiro2/GLP#207): keep its Bluetooth off.
- The friend channel carries nothing after a restart (EShapiro2/GLP#206): this play sends nothing on it.
