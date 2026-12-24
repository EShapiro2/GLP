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

## Record, 2026-12-18, Pixel Alice and Pixel Bob

Run by Claude for Dan on two Pixel 10 Pro phones: Alice `55281FDCH002QK`, key `8a5288f514b8f705359ae2ab27f7eafa9ab1f46f752fa53364d1590802f60769`; Bob `56261FDCH00B50`, key `4c30c7acf8dca013bbc40291285687c9e5827df9bc3b8dd794e0b0af9ee64d58`.  Both were on the Wi-Fi network "Infinite Power" (172.20.10.9 and 172.20.10.10), on mains power, with location on (mode 3).  Times are the phones' clock.  The public IP the server reflected is withheld here, as elsewhere on this branch; its port is kept.

### Build

- Commit `b9c8fbb3859a267682af98e3b801ef2ebb075b31`, branch `claude/phones-tester-harness`.  The tree was clean apart from the first substitution below.
- **Substitution 1, the server.**  For the build, `programs/social/graph/core/services.json` was set to exactly `{"rendezvous":[{"key":"bbae7bb3ed031576123a8f562060c4395ec78d06a6cc1e787c39df86bd53eabc","address":"136.108.40.104:9516"}]}`, Dan's VM only, with no directory.  It was restored byte for byte afterwards.  So in step 7 Remove rendezvous named `bbae7bb3…`, not `bc18e1f9…`.
- **Substitution 2, no log service.**  `phones/tools/build.sh` was not used, because it defines `GLP_DEBUGLOG`.  The builds followed its `tester` mode by hand, with `GLP_KNOWN` as the only define.  The run was read from `adb logcat`, where the layer's own lines appear, and from the screen (`uiautomator dump`, screenshots).  Without the reporter, the runtime's transcript (`[INIT]`, `[ABORT]`) and the layer-action log (`KnownPeerPutAction`, trust levels) do not reach logcat.  The harness's notices were read from the screen, which a poller dumped every 2 to 4 s.
- Commands, from `glp_multiagent/`:
  1. To find the keys: `flutter clean`, then `bash tool/sync_glp_assets.sh --tester`, then `flutter build apk --profile -t lib/main_tester.dart --dart-define=GLP_KNOWN=`.  On each phone: `adb -s <serial> uninstall com.eshapiro.grassapp`, which removed the other branch's test build; `adb -s <serial> install -r app-profile.apk`; and `adb -s <serial> shell pm grant com.eshapiro.grassapp android.permission.<P>` for BLUETOOTH_SCAN, BLUETOOTH_CONNECT, BLUETOOTH_ADVERTISE, ACCESS_COARSE_LOCATION, POST_NOTIFICATIONS and CAMERA.  Each phone was opened once to read `tester(<own key>)`, then force-stopped.
  2. Alice's build: `flutter clean`, then `bash tool/sync_glp_assets.sh --tester`, then `flutter build apk --profile -t lib/main_tester.dart --dart-define=GLP_KNOWN=4c30c7acf8dca013bbc40291285687c9e5827df9bc3b8dd794e0b0af9ee64d58`.
  3. Bob's build: `bash tool/sync_glp_assets.sh --tester`, then `flutter build apk --profile -t lib/main_tester.dart --dart-define=GLP_KNOWN=8a5288f514b8f705359ae2ab27f7eafa9ab1f46f752fa53364d1590802f60769`.
  4. Install: `adb -s <serial> install -r <apk>`, which kept the key pair.  Then `adb -s <serial> shell run-as com.eshapiro.grassapp rm -rf files/agents`, so the agent started afresh with the new `GLP_KNOWN`.  The bundle's manifest held the harness (`phones/harness`, 1 entry).
- The app's id is `com.eshapiro.grassapp`, so the tester build replaced what the phones held.  Nothing was reinstalled after the run.
- "Precise" location could not be granted.  The manifest caps `ACCESS_FINE_LOCATION` at `maxSdkVersion 30`, and the phones run Android 16, so the app holds coarse location only.
- Network changes, all within the play:
  - Bluetooth off on both at 16:40:01 and 16:40:05, before step 1.
  - Bob's Wi-Fi off at 16:50:21 and on at 16:51:31, in step 6.
  - Bluetooth on again on both at 16:57:20 and 16:57:23.
  - At the end both were back on "Infinite Power" (172.20.10.9 and .10).
- At every start, both phones log the following line.  The harness runs regardless.
  `[CERTIFICATE REFUSED] harness reaches the network or the person: phones/harness:tester_start/1 calls declare/1; … acts/2 calls remove/1`

### Steps and verdicts

1. **Open the app.**  Alice was opened at 16:47:06 and Bob at 16:47:09.  **PASS.**
   - Alice's screen, by 16:47:13:
     - `tester('8a5288f5…')`
     - `public_address(none)`
     - `network(attached('86a5d9d3df1172f571e079c5b645d594'))`
     - `reach(connected(bbae7bb3…))`
     - `public_address(address('<public>:36404'))`
     - `nearby(lan, seen('4c30c7ac…'))`
   - Bob's screen, by 16:47:16: the same, with `nearby(lan, seen('8a5288f5…'))` and `public_address(address('<public>:36458'))`.
   - Alice's log:
     - 16:47:08.139 `[rendezvous] Session established (bbae7bb3..., declared)`
     - 16:47:11.349 `UDP peer connected: lan/4c30c7ac…`
     - 16:47:12.157 `[lan] recognized known peer 4c30c7ac at 172.20.10.10:46684`
   - Bob's log:
     - 16:47:13.212 `[lan] unmatched instance 7014146a8ff83049 ignored (lan trust=closed)`
     - 16:47:13.225 `[lan] recognized known peer 8a5288f5`
     - 16:47:13.226 `UDP peer connected: lan/8a5288f5…`
   - The layer's declarations are seen only through their effects, since no layer-action log runs in this build: the server's session "declared", "recognized known peer", and "lan trust=closed".  The `pan` trust was not observed, with Bluetooth off.
2. **Alice: My address**, at 16:47:57.  **PASS.**
   - At 16:48:00 the screen showed `public_address(address('<public>:36404'))` and `network(attached('86a5d9d3df1172f571e079c5b645d594'))`.
   - These match the layer's last reports: `Public address updated via reflection: null → <public>:36404` at 16:47:08.645, and `[local-network] null -> 86a5d9d3…` at 16:47:07.659.
3. **Alice: Peer app, Bob**, at 16:48:06.  **PASS.**
   - At 16:48:09 the screen showed `peer_app('4c30c7ac…', app('8f9d56e91960ada00576a04cd85b2714938effb8072a556b099996ba33a577d3', 'com.eshapiro.grassapp', 1))`.
   - This matches 16:47:11.634 `[attest] 4c30c7ac attested: Application(8f9d56e9…, com.eshapiro.grassapp, 1)`.
4. **Alice: Peer address, Bob**, at 16:48:15.  **OPEN, recorded.**
   - At 16:48:18 the screen showed `peer_address('4c30c7ac…', address('172.20.10.10:46684'))`.  This is Bob's LAN address and port, as in `[lan] recognized known peer 4c30c7ac at 172.20.10.10:46684`.
   - The layer reported the LAN session's address, as the Implementation Notes have it, not `none`.
5. **Alice: Declare place `home`, radius 100**, at 16:48:26.  **FAIL.**
   - Timeline:
     - 16:48:36: nothing new on the screen, no error on the status line, and no app line in logcat.
     - 16:49:06: Home.
     - 16:49:36: back to the app.
     - 16:49:46: Remove place.
     - 16:49:54: still nothing.
     - 16:50:37.685: the next layer event, Alice's `UDP peer disconnected: lan/4c30c7ac…` in step 6.
     - By 16:50:40 the screen showed `place_declared(home, 100)`, `place_removed(home)`, `nearby(lan, gone('4c30c7ac…'))` and `place_closed(home)`, in that order.
   - So `place_declared` came about 2 minutes 10 s after the act, not within 5 s, and only with the next event.  No `place_event` was told: no `unobservable`, no `observable`.
   - The play expects a failure here: the phone build has no geofence backend ("Known at writing").  The notices being held until the next event is a separate fault, below.
   - **Failing goal:** `'_declare'(place(home, 100, E))`, in `acts([declare_place(home, 100) | As], Out)`.  The same applies to `remove(place(home))` in `acts([remove_place(home) | As], Out)`.
   - **Type and procedure declarations:**
     - `TesterAct ::= … ; declare_place(Constant, Number) ; remove_place(Constant)`
     - `procedure acts(Stream(TesterAct)?, Stream(TesterNotice))`
     - `place_events(Constant?, Stream(PlaceEvent)?, Stream(TesterNotice))`
     - `Declaration ::= … ; place(Constant, Number, Stream(PlaceEvent)?)` (`programs/self.glp`, "Networking seam")
   - **Suspected clause(s)**, from reading the code, not from a transcript (UNVERIFIED):
     - `GrassrootsNetwork.declarePlace` and `removePlace` throw `StateError` synchronously when no `PlaceGeofenceBackend` is given (`networking/lib/src/grassroots_network.dart`, lines 2436–2460).
     - `_layerCall` catches `UnsupportedError` only (`glp_runtime/lib/runtime/body_kernels.dart`, lines 1681–1688).
     - So the error leaves the body kernel of `_declarePlace` (`body_kernels.dart`, line 1773).  The goals the cycle had left, the merges that carry the notices, appear to run only at the agent's next event.
6. **Bob: Wi-Fi off; Alice: Peer app; Bob: Wi-Fi on.**  **PASS.**
   - Wi-Fi off at 16:50:21.
     - Bob logged `UDP peer disconnected: lan/8a5288f5…` at 16:50:22.293.
     - Alice logged `[udp-stale] No LAN traffic from 4c30c7ac... for 20s` and `UDP peer disconnected: lan/4c30c7ac…` at 16:50:37.685, 16 s after Wi-Fi off.
     - `nearby(lan, gone('4c30c7ac…'))` was recorded by 16:50:40.
   - Peer app at 16:50:59.  By 16:51:03 the screen showed `peer_app('4c30c7ac…', none)`.
   - Wi-Fi on at 16:51:31.  Alice logged `UDP peer connected: lan/4c30c7ac…` at 16:51:34.300, 3 s later, then `[attest] 4c30c7ac attested` at 16:51:34.679.
   - Recorded, not expected: by 16:51:46 Alice's screen showed `nearby(lan, seen('4c30c7ac…'))` followed by `nearby(lan, gone('4c30c7ac…'))`.  Yet the LAN session stood: `Peer updated: 4c30c7ac... via lan` every 10 s until step 8.  Alice's layer logged no loss.
     - Bob's network identity went `86a5d9d3… → aa9b2454… → 5e2535c7… → 86a5d9d3…`.
     - Bob restarted his UDP transport three times between 16:51:33 and 16:51:43.
     - Bob logged `[rendezvous] Skipping udp-initialized for bbae7bb3... — no usable IPv4 route` and `[rendezvous] Failed to connect (bbae7bb3..., heartbeat)`.  His screen nevertheless showed `reach(connected(bbae7bb3…))` again by 16:51:56.
7. **Alice: Remove rendezvous `bbae7bb3…`**, at 16:51:56, after the chip `rv bbae7bb3` was tapped.  **PASS.**
   - 16:51:56.708: `[udp] Ending the sessions with bbae7bb3: it is no longer a declared rendezvous server`, then `UDP peer disconnected: wan/bbae7bb3…`.
   - By 16:52:01 the screen showed `rendezvous_removed(bbae7bb3…)` and `reach(lost(bbae7bb3…))`.
   - No `[rendezvous]` or `[udp-send] Associating bbae7bb3` line from then to the end of the run.
   - My address at 16:52:26.  At 16:52:29 the screen showed `public_address(address('<public>:36404'))` and `network(attached('86a5d9d3…'))`: the last known address, unchanged.
8. **Alice: Forget Bob**, at 16:52:49.  **PASS.**
   - 16:52:49.944: `[udp] Ending the sessions with 4c30c7ac: its key was removed`, then `UDP peer disconnected: lan/4c30c7ac…`.
   - By 16:52:53 the screen showed `forgotten('4c30c7ac…')`.
   - From 16:53:21: `[noise] Dropping handshake packet: Bad state: Noise IK message 1 from 4c30c7ac refused by the trust level`, four times.
   - Bob's side:
     - 16:53:13.025: `[udp-stale] … disconnecting stale session`, then `UDP peer disconnected: lan/8a5288f5…`.
     - His screen showed `nearby(lan, gone('8a5288f5…'))`.
     - He then logged `[noise] Retransmitting handshake to 8a5288f5 over lan` and received no answer.
   - Peer app at 16:53:30.  By 16:53:34 the screen showed `peer_app('4c30c7ac…', none)`.
9. **Alice: Home at 16:53:54, force-stop at 16:53:59, open at 16:54:03.**  **FAIL.**
   - Home saved `files/agents/person-tester.state` at 16:53.
   - After reopening:
     - 16:54:04.398: `[lan] unmatched instance aa5de140e756373d ignored (lan trust=closed)`, and the same for instances (2) and (3).  Bob stayed unrecognised.
     - No rendezvous dial.
     - The screen showed `public_address(none)` and `network(attached('86a5d9d3…'))`.
   - The `INIT: N standing declarations` line is the runtime's transcript and is not in logcat in this build: not observed.
   - Peer app at 16:54:43: nothing was told in 50 s.  It was tapped once more at 16:55:45, to rule out a lost tap: again nothing.
   - **Failing goal:** `acts(As, Out)` after the restart.  No act of the tester is taken.
   - **Type and procedure declarations:**
     - `TesterIn ::= [] ; [TesterStart | Stream(TesterAct)]`
     - `TesterAct ::= forget(Key) ; remember(Key) ; peer_address(Key) ; peer_app(Key) ; my_address ; remove_rendezvous(Key) ; declare_place(Constant, Number) ; remove_place(Constant)`
     - `procedure acts(Stream(TesterAct)?, Stream(TesterNotice))`
   - **Suspected clause(s)**, from reading the code, not from a transcript (UNVERIFIED):
     - At a restart, `AgentRuntime` grants `refresh` on the person channel in the person's place.  This happens where it holds the person writer (`glp_runtime/lib/multiagent/agent_runtime.dart`, lines 486–489), which the tester's host does.
     - `refresh` is no `TesterAct`, and `acts/2` (`programs/phones/harness/self.glp`) has no clause for it.  So the person stream would stop at `refresh`, and every later act would go untaken.
10. **Alice: Remember Bob**, at 16:56:05.  **FAIL.**
    - Nothing was told in 35 s: no `remembered`.
    - Alice's layer logged nothing: no LAN connection, no recognition of Bob.
    - Bob logged `[lan] recognized known peer 8a5288f5` at 16:54:07 and no session afterwards.
    - The failure follows from step 9's fault.

Verdicts: 1 PASS, 2 PASS, 3 PASS, 4 OPEN (recorded: `address('172.20.10.10:46684')`, Bob's LAN address), 5 FAIL, 6 PASS, 7 PASS, 8 PASS, 9 FAIL, 10 FAIL.

## Rerun of expectations 8 to 10 after the refresh fix, 2026-12-18

This rerun covers step 1, then steps 8, 9 and 10, on the same phones with the same keys.  It used commit `ea1116b32789f69199c88f818ac5a6e0a8c8a27e`, in which `acts/2` takes the runtime's `refresh` at a restart and `TesterAct` names it.

**Network: "MoHo", not "Infinite Power".**  Between the builds and step 1, "Infinite Power" went away.  By 16:19 Mac time (17:19 phone time) neither phone was connected, and the network no longer showed in the phones' scans.  Dan then moved both phones and the Mac to the Wi-Fi network "MoHo": Alice 192.150.0.245, Bob 192.150.0.244.  This was Dan's change.  The apps had been installed but not opened when the network changed, so no step overlapped the switch.  Every step below ran on "MoHo".  Times are the phones' clock.  The public IP is withheld; its port is kept.

### Build

- The rulings were as in the first record:
  - `services.json` was set to Dan's VM only, `bbae7bb3…` at 136.108.40.104:9516, and restored byte for byte afterwards.
  - No `GLP_DEBUGLOG`.
  - The Flutter lock was taken.
- Commands, from `glp_multiagent/`:
  - Alice: `flutter clean`, then `bash tool/sync_glp_assets.sh --tester`, then `flutter build apk --profile -t lib/main_tester.dart --dart-define=GLP_KNOWN=4c30c7acf8dca013bbc40291285687c9e5827df9bc3b8dd794e0b0af9ee64d58`.
  - Bob: `bash tool/sync_glp_assets.sh --tester`, then `flutter build apk --profile -t lib/main_tester.dart --dart-define=GLP_KNOWN=8a5288f514b8f705359ae2ab27f7eafa9ab1f46f752fa53364d1590802f60769`.
- The staged bundle held `programs/phones/harness/self.glp` with the `acts([refresh | As], …)` clause.
- Install: `adb -s <serial> install -r <apk>`, then `adb -s <serial> shell run-as com.eshapiro.grassapp rm -rf files/agents`, a fresh agent with the key pair kept.
- Network changes, within the play:
  - Bluetooth off on Alice at 17:18:28 and on Bob at 17:18:37.
  - Bluetooth on again on both at 17:28:42 and 17:28:44.
  - At the end both phones were on "MoHo": 192.150.0.245 and .244.

### Steps and verdicts

1. **Open the app.**  Alice at 17:23:44, Bob at 17:23:49.  **PASS.**
   - Alice's log:
     - 17:23:46.009 `[rendezvous] Session established (bbae7bb3..., declared)`
     - 17:23:46.508 `Public address updated via reflection: null → <public>:46443`
     - 17:23:49.271 `UDP peer connected: lan/4c30c7ac…`
     - 17:23:50.041 `[lan] recognized known peer 4c30c7ac at 192.150.0.244:46663`
   - Bob's log:
     - 17:23:51.138 `[lan] recognized known peer 8a5288f5 at 192.150.0.245:46443`, then `UDP peer connected: lan/8a5288f5…`
     - 17:23:51.212, the server's session
   - Both screens:
     - `tester(<own key>)`
     - `public_address(none)`
     - `network(attached('7eb0544be8791ccf5548c18eb09fd3e9'))`
     - `reach(connected(bbae7bb3…))`
     - `public_address(address('<public>:…'))`
     - `nearby(lan, seen(<other>))`
   - The screen poller started late, with its first dump at 17:24:26.  The notices were read from the list then, and their timing from the log lines above, all within 7 s of opening.
8. **Alice: Forget Bob**, at 17:24:38.  **PASS.**
   - 17:24:38.908: `[udp] Ending the sessions with 4c30c7ac: its key was removed`, then `UDP peer disconnected: lan/4c30c7ac…`.
   - By 17:24:44 the screen showed `forgotten('4c30c7ac…')` and `nearby(lan, gone('4c30c7ac…'))`.
   - From 17:25:09: `[noise] Dropping handshake packet: … Noise IK message 1 from 4c30c7ac refused by the trust level`, four times.
   - Bob's side:
     - 17:25:00.874: `[udp-stale] … disconnecting stale session`, then `UDP peer disconnected: lan/8a5288f5…`.
     - 17:25:10.871: `UDP peer connected: lan/8a5288f5…`, then handshake retransmissions, attempts 1 to 3, unanswered.
   - Peer app at 17:25:19.  By 17:25:22 the screen showed `peer_app('4c30c7ac…', none)`.
9. **Alice: Home at 17:25:32, force-stop at 17:25:37, open at 17:25:40.**  **PASS.**
   - Home saved `person-tester.state` at 17:25.
   - After reopening:
     - 17:25:42.108: `[lan] unmatched instance da7335e278b9e308 ignored (lan trust=closed)`.  Bob stayed unrecognised.
     - The screen showed `network(attached('7eb0544b…'))`, `public_address(none)`, `reach(connected(bbae7bb3…))` and `public_address(address('<public>:56095'))`.
   - Peer app at 17:26:21.  By 17:26:27 the screen showed `peer_app('4c30c7ac…', none)`.  So the acts are taken after the restart, as they were not in the first run.
   - Not covered by this rerun:
     - The `INIT: N standing declarations` line is the runtime's transcript and is not in logcat in this build.
     - Step 7 was not part of this rerun, so the server stood declared and was dialled after the restart, as it should be.  The clause "the server removed in step 7 is not dialled" was not exercised.
10. **Alice: Remember Bob**, at 17:26:37.  **FAIL.**
    - What worked:
      - By 17:26:41 the screen showed `remembered('4c30c7ac…')`.
      - 17:26:38.070: Alice's layer logged `[lan] recognized known peer 4c30c7ac at 192.150.0.244:46663`.  The known peer was put back.
    - What failed: the two phones did not connect over `lan` within 30 s, nor by 17:28:20, about 100 s after Remember.
      - 17:26:38.071: Alice logged `[lan] deterministic initiator is 4c30c7ac; waiting for its dial`.
      - Bob had last recognized Alice's new instance at 17:25:45.846: `[lan] recognized known peer 8a5288f5 at 192.150.0.245:56095`.  That was before Remember, while Alice still refused him.
      - Bob made no dial after that, and logged nothing more about Alice.
    - This is a fault of the layer, not of the harness, so it goes to Code / GNA.  The suspected cause comes from reading `networking/lib/src/grassroots_network.dart` (UNVERIFIED):
      - On recognition, only the lower key dials, at lines 2202–2208, and Bob's key is the lower.
      - Bob may have returned early at lines 2198–2200.  He still held a LAN path to Alice from 17:25:10 (`UDP peer connected: lan/8a5288f5…`), whose handshake Alice had refused.
      - Nothing makes Bob dial again once Alice's `putKnownPeer` admits him.

Verdicts: 1 PASS, 8 PASS, 9 PASS (the refresh fix holds), 10 FAIL (`remembered` is told, but the layer does not reconnect: the non-initiator waits, and the initiator does not dial again).

## Record, 2026-12-24, Pixel Alice and Pixel Bob

Run by Claude for Dan on two Pixel 10 Pro phones: Alice `55281FDCH002QK`, key `0c53d58a…`; Bob `56261FDCH00B50`, key `7719e5da…`.  Both were on one Wi-Fi network (192.168.1.221 and 192.168.1.119), on mains power, with location on (mode 3) and Bluetooth off.  Times are the phones' clock.

### Build

- The tester's build, from a local merge, not pushed, of `main` at `4bfd959a9` into `claude/continue-previous-session-rl29ml` at `8bd175104`.  `main` has the geofencing backend; the earlier runs had none.
- The two substitutions of the record of 2026-12-18: Dan's VM as the only server, so step 7 named `bbae7bb3…`, and no log service.  The screen was read by `uiautomator dump`, the layer's lines by `adb logcat`.
- The agent of the harness started afresh; the app's own state was kept.  After the run the app each phone had before was installed again, and Bluetooth was turned on.

### Verdicts

| Step | Verdict | What was read |
|---|---|---|
| 1 | PASS | Opened at 01:31:03; Alice's LAN session with Bob at 01:31:05.874; each shows `nearby(lan, seen(…))` of the other or the session with it |
| 2 | PASS | `public_address` and `network` as the layer last reported them |
| 3 | PASS | `peer_app(Bob, app(…, 'com.eshapiro.grassapp', 1))` |
| 4 | OPEN, recorded | `peer_address(Bob, address('192.168.1.119:37934'))`, Bob's LAN address |
| 5 | **FAIL** | Below |
| 6 | PASS | Wi-Fi off 01:33:52; disconnected on Alice 01:34:14; `peer_app(Bob, none)`; Wi-Fi on 01:34:42; session on `lan` 01:34:48.629 |
| 7 | PASS | `rendezvous_removed`, `reach(lost(…))`; no later dial of the server; the public address unchanged |
| 8 | PASS | `forgotten(Bob)`, the session ended at once; 48 s later `peer_app(Bob, none)` |
| 9 | PASS | Reopened 01:37:05; Bob's instance `ignored (lan trust=closed)`; the server not dialled; `peer_app(Bob, none)` |
| 10 | PASS | Remember at 01:38:04; session on `lan` at 01:38:04.502 |

### Step 5: two faults

1. **The application cannot hold precise location on Android 12 and later.**
   - At 01:32:50.501: `Platform refused place-0: uid 10363 does not have android.permission.ACCESS_FINE_LOCATION`.  The screen showed `place_declared(home, 100)` and `place_event(home, unobservable)`, and no `observable` after the return to the foreground.
   - The built APK has `ACCESS_FINE_LOCATION maxSdkVersion='30'`.  `glp_multiagent/android/app/src/main/AndroidManifest.xml` asks for it with no limit; the manifest of the package `grassroots_bluetooth_layer` has the limit, and the manifest merger carries it over.
   - Tried, not committed: `tools:remove="android:maxSdkVersion"` on that line of the application's manifest, with the `tools` namespace declared.  The APK then has no limit, the permission can be granted, and the platform takes the geofence.
2. **A return to the foreground is reported as an entry.**
   - With the permission, the same step showed, in order: `place_declared(home, 100)`; in the background, from 01:39:57 to 01:40:27, `place_event(home, unobservable)`; on the return, `place_event(home, observable)` and `place_event(home, entered)`; on Remove place, `place_removed(home)` and `place_closed(home)`.
   - The device had not moved, so no `entered` is expected.  At the declaration Google's location service logged `geofence trigger … blocked - initial event filter not matched`.  At 01:40:27, on the return, it logged `registration active` and sent the event.
   - The registration asks for no initial event (`setInitialTrigger(0)`, `PlaceGeofencePlugin.kt`).  By this log that holds for the registration and not for its resumption; that the resumption is the cause is read from the log and not proved.

### Also seen, once

After step 6 the LAN session was made at 01:34:48 and lost.  At 01:34:52.960 Bob's local network identity changed, an IPv6 prefix having arrived, and his layer restarted its UDP transport, on a new port, which ended the session on his side.  Alice resolved his new address at 01:34:55.720 and kept the dead session until the silence check at 01:35:24.044.  The two were connected again at 01:35:34.122, about 41 s after the restart.

### Step 5 again, with both faults fixed

The two faults were fixed on `claude/continue-previous-session-rl29ml` at `bfba07c47`, and step 5 was run again on Alice, the build being the same local merge with that change.  **PASS.**

- Android asked, at the start, to change the application's location from approximate to precise, which it could not before; "Change to precise location" was chosen.
- 01:51:37 Declare place: `place_declared(home, 100)`, and no event.  Home at 01:51:46, back at 01:52:16: `place_event(home, unobservable)`, `place_event(home, observable)`, and no `entered`.  01:52:34 Remove place: `place_removed(home)`, `place_closed(home)`, and no further event.
- The geofences are now taken off the platform when the application leaves the foreground and registered again on its return.  Google's location service logged the same refusal of an initial event at the return as at the declaration.
- Not tested: a real crossing, neither phone having been moved.

### Step 5 from the change of 2026-12-24 on

After Declare place the app asks, once, for location "Allow all the time" (`p2-places-background.md`).  Step 5's expectation is that of a person who answers "Not now".

## The identifier on the air and an iPhone in the background, 2026-12-24

GNA, "Deviations and What Is Not Yet Implemented", leaves open the fixed GATT service UUID and scanning under Open PAN trust.  Observed with the iPhone (`4f6d77a5…`, the tester's app), an Android observer on a Pixel 10 Pro, and a CoreBluetooth scanner on the Mac, each a small program apart from the Grassroots App, about 1 m apart.  "In the background" is with Settings opened over the app and the phone unlocked.

| The iPhone's app | Scanner | Scan | What was seen |
|---|---|---|---|
| Open | Android | exact UUID | The rotating UUID; connected; the service `84c40316-0871-e5ad-0000-0000000000da` found |
| Open | Mac | exact UUID | The rotating UUID |
| Background | Android | exact UUID, 20 s | Nothing |
| Background | Android | no filter, 20 s and 40 s | Nothing, then one advertisement of Apple's overflow area, with no UUID, not proved to be the iPhone's |
| Background | Mac | no filter, 10 s | Nothing of the iPhone's; another phone's UUID was seen |
| Background | Mac | exact UUID, 15 s | The rotating UUID, in the overflow area, 24 times; connected; the fixed service found |
| Background from 20:28, over the slot change at 20:30 | Mac | the present slot's UUID, 8 s | Nothing |
| The same | Mac | the slot before's UUID, 8 s | Seen 11 times: the app did not advertise the new slot's token until it was opened |

So the advertised UUID need not name a hosted service, in the background too.  A scan by the prefix does not find an iPhone in the background, and a scan for its exact UUID does, from an Apple device and not from Android.  Not tested: a second iPhone as the scanner, a locked iPhone, the Grassroots App itself under Open trust, and more than one slot in the background.
