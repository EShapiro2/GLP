# p2-networking-acts: the layer's queries and declarations, through the tester's harness

Dan Bachar, 2026-12-18.  The devices are two Android phones, Alice's and Bob's, each with the tester's build of the app, `glp_multiagent/lib/main_tester.dart`, whose agent runs the tester's harness `programs/phones/harness` in place of the Grassroots App (GSA T11, 2026-12-01 00:45 UTC, on EShapiro2/GLP#225: "a boot or a test of Phones' that drives the operating system's seam calls").  Alice's build names Bob's key in `GLP_KNOWN`, and Bob's Alice's.  Each is built by `phones/tools/build.sh <phone> tester <the other's key>`, which builds `lib/main_tester.dart` with the bundle staged by `tool/sync_glp_assets.sh --tester`, the one bundle that carries the harness; the default bundle, the released app's, carries none of it.  At the start the harness declares to the layer the rendezvous servers of `services.json`, the peer named, and the trust of `pan` and `lan` closed, and watches the agents nearby over each, the peers reached over the WAN, the agent's public address and its local network, telling each element as it comes (`programs/phones/harness/self.glp`).  Each act is a button of the tester's screen, done by one seam call, and what it finds is told on the screen and in the runtime's `userOutput` log.  What must happen is GNA's Sections "Known Peers", "Connection and Reachability", "Proximity Underlays", "WAN", "Local network identity", "Rendezvous Server" and "Geofencing", and the GLP paper's "Networking seam" (`programs/self.glp`).

## Functions

`putKnownPeer`, `putRendezvousServer` and `setTrustLevel` at the start; `pan.onPeerDiscovered`, `pan.onPeerLost`, `lan.onPeerDiscovered` and `lan.onPeerLost` (the watches `nearby(pan, S)` and `nearby(lan, S)`); `onPeerConnected` and `onPeerDisconnected` (Peer app, `peer_app/2`; the watch `reachable(S)` on the WAN); `removeKnownPeer` (Forget, `retire(peer(K))`), `putKnownPeer` again (Remember); `wan.observedPeerAddress` (Peer address); `wan.getPublicAddress`, `wan.onConnectivityStatusChanged`, `wan.networkIdentity` and `wan.onNetworkChanged` (the watches `public_address(S)` and `network(S)`, My address); `wan.removeRendezvousServer` (Remove rendezvous); `declarePlace`, `onPlaceEvent` and `removePlace` (Declare place, Remove place).  `isPeerReachable`, `peerUnderlays` and `pan.getPeers`/`lan.getPeers` are not reached: they are the runtime's calls, not a program's (GLP T20, 2026-12-01 00:46 UTC).

## Network

Both phones on one local network with a path to the Internet; Bluetooth off on both; location on, and the app allowed precise location ("Precise" at the first launch's question: the platform's geofences need it).

## Script

1. Alice: open the app.  Bob: open the app.
2. Alice: My address.
3. Alice: Peer app, Bob's key.
4. Alice: Peer address, Bob's key.
5. Alice: Declare place, `home`, radius 100.  Wait 10 s.  Alice: go Home for 30 s, then bring the app back.  Wait 10 s.  Alice: Remove place, `home`.
6. Bob: turn Wi-Fi off.  Wait 40 s.  Alice: Peer app, Bob's key.  Bob: turn Wi-Fi on, and wait until the two are connected over `lan` again.
7. Alice: Remove rendezvous, the server's key `bc18e1f97440e40a7a96ead5110fc8e37ed843f0a18d52267ad873a1a88dbd6e`.  Wait 30 s.  Alice: My address.
8. Alice: Forget, Bob's key.  Wait 40 s.  Alice: Peer app, Bob's key.
9. Alice: go Home, close the app, open it again.  Wait 40 s.  Alice: Peer app, Bob's key.
10. Alice: Remember, Bob's key.

## Expectations

In each phone's log, within the bound given; Bob and Alice stand for their keys.

1. Within 30 s, on both: `tester(<own key>)`; the `layer` is given the rendezvous server, the other as a known peer (`KnownPeerPutAction`), and both trusts closed; `public_address(A)` and `network(W)` are told; `onPeerConnected` on `lan` of the other; `nearby(lan, seen(<other>))`.
2. Within 5 s: `public_address(A)` and `network(W)` told again, A `address(S)` with S the public address Alice's `layer` last reported in `onConnectivityStatusChanged`, or `none` where it reported none, and W `attached(N)` with N the identity it last reported in `onNetworkChanged`.
3. Within 5 s: `peer_app(Bob, P)`, P the app Alice's `layer` reported attested in its session with Bob, `app(D, N, V)`, or `unattested`; not `none`, the two holding a session on `lan`.
4. Within 5 s: `peer_address(Bob, A)`.  OPEN: what A is.  The play records what Peer address shows, `address(S)` with S Bob's LAN address and port, or `none`; GNA's paper is in conflict on it, a question for GNA.  Its Implementation Notes: "\func{observedPeerAddress} reports the address observed on the live WAN session, else on the live LAN session, not the recorded one" (`sections/implementation-notes.tex`), by which A is Bob's LAN address, Alice holding Bob's session on `lan`.  Its API table, row "Observed address": "The public \code{ip:port} at which the layer observes the connected peer" (`sections/ip.tex`), which names a public address only, so that A may be `none` on a LAN session.
<!-- Replaced 2026-12-18 (expectation 4 made OPEN, GNA's Implementation Notes and its API table being in conflict): 4. Within 5 s: `peer_address(Bob, none)`: the layer records an observed address only on a WAN session (GNA, Implementation Notes, "One address per peer": "An observed address is recorded for a key in the known-peer set only, on a WAN session"), and Alice holds Bob's session on `lan` only. -->
5. Within 5 s of Declare place: `place_declared(home, 100)`, and no place event: being inside at declaration is not a crossing, and `observable` is told only when reporting resumes (GNA, "Geofencing"); while Alice is in the background, `place_event(home, unobservable)` and on her return `place_event(home, observable)`, and no `entered`, the device not having moved (GNA, "Geofencing": the platform stops reporting in the background); the `layer` reports each as `onPlaceEvent`.  On Remove place: `place_removed(home)`, then `place_closed(home)`, the place's stream closed ("place(P) ends the declaration of P, closing its stream", the GLP paper's "Networking seam", `programs/self.glp`, remove/1), and no further event.
6. After Alice's `onPeerDisconnected` of Bob on `lan`, within 35 s of Wi-Fi off: Peer app tells `peer_app(Bob, none)`.  `nearby(lan, gone(Bob))` is recorded, not required (GNA, "Discovery", gives `onPeerLost` no bound).  After Wi-Fi on: connected over `lan` within 60 s.
7. Within 5 s: `rendezvous_removed(<server>)`; Alice's `layer` ends its session with the server and does not dial it again (no `[rendezvous]` dial in the next 30 s).  My address then tells `public_address(address(S))`, S the address last known: removing the server does not change the agent's public address (Dan, 2026-12-18).  GNA's Implementation Notes, "One address per peer", clear it nowhere: "the first connection to a declared rendezvous server seeds it from the address that server observes, later observations correct it, and \func{getPublicAddress} returns \code{null} until then".
<!-- Replaced 2026-12-18 (Dan: "the public address of a peer does not change if its RV server is removed"): 7. Within 5 s: `rendezvous_removed(<server>)`; Alice's `layer` ends its session with the server and does not dial it again (no `[rendezvous]` dial in the next 30 s).  OPEN: what My address then tells of the public address, `public_address(none)` or the address last known.  The play records which; GNA's Section "Rendezvous Server" does not settle it. -->
8. Within 5 s: `forgotten(Bob)`; Alice's `layer` takes Bob off its known peers (`removeKnownPeer`), ends Bob's sessions, `onPeerDisconnected` of Bob on `lan`, and does not accept Bob's dials (under closed trust an unknown peer gets no session, GNA "Trust levels"); Peer app tells `peer_app(Bob, none)`.  Bob's side: disconnected, and his dials refused.
9. After reopening: the runtime makes again the standing declarations it holds (`INIT: N standing declarations made to the layer again`), and Bob's is not among them: `retire(peer(Bob))` took it off, and Bob stays among the retired agents, part of the agent's local state, until `declare(peer(Bob))` (IGLP, Definition "Retire an Agent").  So Bob stays unrecognised under closed trust and the two do not connect; Peer app tells `peer_app(Bob, none)`; the rendezvous server removed in step 7 is not dialled either.
10. Within 5 s: `remembered(Bob)`; Alice's `layer` declares Bob a known peer again (`KnownPeerPutAction`), and within 30 s the two connect over `lan`.

## Known at writing

- Leave the app with Home, never Back: Back ends the app without saving the agent's state, as a crash.
- The phone build on `main` gives the layer no geofence backend (`glp_multiagent/lib/phone_network.dart` makes `GrassrootsNetwork` with none, and its `declarePlace` throws "declarePlace needs a PlaceGeofenceBackend"), so expectation 5 fails until it does: a fault to Code.
- A malformed key in the key field aborts the act's goal (`[ABORT]` in the runtime log).
- The `layer` log shows callbacks and trust levels only; calls into the layer (removeKnownPeer, removeRendezvousServer, …) are seen through the acts' notices and the layer's own diagnostics.
- Pixel A (55281FDCH002QK) loses Wi-Fi traffic once the app connects over Bluetooth (EShapiro2/GLP#207): keep its Bluetooth off.

<!-- Replaced 2026-12-18 (rewritten against the tester's harness, Phones T1's verdict on EShapiro2/GLP#225, 2026-12-01 00:52 UTC, item 6); the play as it stood:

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
-->
