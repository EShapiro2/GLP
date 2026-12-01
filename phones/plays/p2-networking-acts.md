# p2-networking-acts: the layer's queries and declarations, through the person's acts

Phones Mac, 2026-12-01.  The devices are two Android phones, Alice's and Bob's, friends from `p1-two-phones-lan.md`, with the build of branch `phones/networking-acts`, whose home menu adds the acts Forget, Remember, Peer address, My address, Remove rendezvous, Declare place, Remove place, Reachability and Scan (`programs/social/graph/core/layer.glp`).  Each act tells the person its result as a notice, which the `screen` log shows.  What must happen is GNA's Sections "Known Peers", "Connection and Reachability", "Proximity Underlays", "WAN", "Local network identity", "Rendezvous" and "Geofencing".

## Functions

`removeKnownPeer` (Forget), `putKnownPeer` again (Remember); `isPeerReachable` and `peerUnderlays` (Reachability); `pan.getPeers` and `lan.getPeers` (Scan); `wan.observedPeerAddress` (Peer address); `wan.getPublicAddress` and `wan.networkIdentity` (My address); `wan.removeRendezvousServer` (Remove rendezvous); `declarePlace`, `onPlaceEvent` and `removePlace` (Declare place, Remove place).

## Network

Both phones on one local network with a path to the Internet; Bluetooth off on both; location on, and the app allowed precise location ("Precise" at the first launch's question: the platform's geofences need it).

## Script

1. Alice: open the app.  Bob: open the app.  Both connected over `lan`.
2. Alice: My address.
3. Alice: Reachability, Bob's key.
4. Alice: Scan.
5. Alice: Peer address, Bob's key.
6. Alice: Declare place, `home`, radius 100.  Wait 10 s.  Alice: go Home for 30 s, then bring the app back.  Wait 10 s.  Alice: Remove place, `home`.
7. Bob: turn Wi-Fi off.  Wait 40 s.  Alice: Reachability, Bob's key.  Alice: Scan.  Bob: turn Wi-Fi on, and wait until the two are connected over `lan` again.
8. Alice: Remove rendezvous, the server's key `bc18e1f97440e40a7a96ead5110fc8e37ed843f0a18d52267ad873a1a88dbd6e`.  Wait 30 s.  Alice: My address.
9. Alice: Forget, Bob's key.  Wait 40 s.  Alice: Reachability, Bob's key.
10. Alice: go Home, close the app, open it again.  Wait 40 s.
11. Alice: Remember, Bob's key.

## Expectations

1. Within 30 s: `onPeerConnected` on `lan` on both.
2. Within 5 s: Alice is told `my_address(address(A), attached(N))`, A the public address her `layer` last reported in `onConnectivityStatusChanged`, N the identity her `layer` last reported in `onNetworkChanged`.
3. Within 5 s: `reachability(Bob, reachable, [lan])`.
4. Within 5 s: `scanned(lan, [Bob])` and `scanned(pan, [])`.
5. Within 5 s: `peer_address(Bob, address(S))`, S the address at which Alice's `layer` observes Bob (his LAN address and port, as in `[lan] recognized known peer … at …`), or `peer_address(Bob, none)` where GNA defines the observed address only for a WAN peer; which, recorded.
6. Within 5 s of Declare place: `place_declared(home, 100)`, and no place event: being inside at declaration is not a crossing, and `observable` is told only when reporting resumes (GNA, "Geofencing"); while Alice is in the background, `place_event(home, unobservable)` and on her return `observable`, and no `entered`, the device not having moved (GNA, "Geofencing": the platform stops reporting in the background); the `layer` reports each as `onPlaceEvent`.  On Remove place: `place_removed(home)` and `place_closed(home)`, and no further event.
7. Within 5 s of each act, after Alice's `onPeerDisconnected` of Bob: `reachability(Bob, unreachable, [])` and `scanned(lan, [])` (Bob is no longer discovered).  After Wi-Fi on: connected over `lan` within 60 s.
8. Within 5 s: `rendezvous_removed(<server>)`; Alice's `layer` ends its session with the server and does not dial it again (no `[rendezvous]` dial in the next 30 s); My address then tells `my_address(none, attached(N))` or the address last known — which, recorded against GNA "Rendezvous".
9. Within 5 s: `forgotten(Bob)`; Alice's `layer` ends Bob's sessions, `onPeerDisconnected` of Bob on `lan`, and does not accept Bob's dials (under closed trust an unknown peer gets no session, GNA "Trust levels"); Reachability tells `unreachable`.  Bob's side: disconnected, and his dials refused.
10. After reopening: the runtime makes again the standing declarations it holds (`INIT: N standing declarations made to the layer again`), and Forget's removal of Bob's is one of them, so Bob stays unrecognised under closed trust (`unmatched instance … ignored`) and the two do not connect; the rendezvous server removed in step 8 is not dialled either.
11. Within 5 s: `remembered(Bob)`; Alice's `layer` declares Bob a known peer again (`KnownPeerPutAction`), and within 30 s the two connect over `lan`.

## Known at writing

- Leave the app with Home, never Back: Back ends the app without saving the agent's state, as a crash (filed this day).
- Declare place and Remove place need a geofence backend the phone build of 2026-12-01 does not supply (filed this day); the test build `phones/test-acts-geofence` supplies it.

- A malformed key in a key field aborts the act's goal (`[ABORT]` in the runtime log).
- The `layer` log shows callbacks and trust levels only; calls into the layer (removeKnownPeer, getPeers, …) are seen through the acts' notices and the layer's own diagnostics.
- Reachability and Scan stand on three seam predicates no paper specifies yet (`peer_reachable/2`, `peer_underlays/2`, `discovered_peers/2`, commit `3eafab665`).
- Pixel A (55281FDCH002QK) loses Wi-Fi traffic once the app connects over Bluetooth (EShapiro2/GLP#207): keep its Bluetooth off.
