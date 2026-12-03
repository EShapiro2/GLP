# The layer's WebRTC transport and the card — Implementation Plan (2 of 5)

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** The layer can connect to a peer over a WebRTC data channel from a swapped pair of cards, on both profiles: `wan.webRtcCard(pk)` returns this side's card, `wan.punchWebRtc(pk, card)` completes the connection from the peer's, and the Noise session, the attestation exchange and the message protocol then run in the channel as over UDP.

**Architecture:** Three new files in `networking/core`, none importing `dart:io` so the browser build of plan 4 reuses them: the card (`WebRtcCard`, cut from an SDP offer, encoded as a string, and turned into the synthesized answer of the spike), an engine interface (`WebRtcEngine`, a thin seam over an `RTCPeerConnection`), and a carrier (`WebRtcCarrier`, one connection per peer, keyed `lan/<hex>` or `wan/<hex>`, the counterpart of the WebSocket carriers of plan 1).  The headless profile and the Flutter profile dispatch to the carrier as they dispatch to UDP and the WebSocket carriers.  Engines: `webrtc_dart` (pure Dart, VM) behind the headless profile's tests, `flutter_webrtc` behind the Flutter profile; the browser's engine is plan 4's.

**Tech Stack:** Dart 3.5, `webrtc_dart` ^0.25.3 (dev dependency of `networking/core`, tests only), `flutter_webrtc` ^1.7.0 (`networking`), `package:test`, `flutter_test`.

**Spec:** `docs/superpowers/specs/2026-12-02-webrtc-transport-design.md`, Section 4 ("The layer") and Decided 1–9; GNA, branch `webrtc-browsers` of EShapiro2/GLP-Networking-API (`/Users/dbachar/git/technion/GLP-Networking-API`), Section 4.2 "WAN in a Browser" and the `wan` table of Section 4.3 (`webRtcCard`, `punchWebRtc`).

**The five plans:** 1 rendezvous server (done); **2 this plan**; 3 GLP (`peer_address/2`'s `webrtc`, `card/3`, `punch_webrtc/3`, `links.glp`, `reconnect.glp`, and `observedPeerAddress`'s `webrtc` mark with its only consumer); 4 the web build; 5 the papers.

## Global Constraints

- Work in the worktree `/Users/dbachar/git/technion/GLP-worktrees/webrtc-transport`, branch `webrtc-transport`.  Stage explicit paths only; never `git add -A`, `git add .` or `commit -a`.  Never stage `networking/analysis_options.yaml`, `glp_multiagent/analysis_options.yaml`, `networking/glue/analysis_options.yaml` or `networking/pubspec.lock` unless a task adds a dependency to `networking/pubspec.yaml` (Task 5 stages the lock then).
- `networking/CLAUDE.md` binds every task, rule 4 above all: "A test waits on the event it tests, a Completer the callback completes, with timeout: Timeout.none; no clock, no poll and no deadline decides a test."  Core tests run with `LIBSODIUM_PATH=/Users/dbachar/.pub-cache/hosted/pub.dev/sodium_libs-3.4.6+4/darwin/Libraries/libsodium.xcframework/macos-arm64_arm64e_x86_64/libsodium.framework/libsodium`; a self-skip counts as not run.  Baselines: core 279 passed, `networking` `flutter test` 621 passed.
- No legacy or compatibility code; a malformed card throws `FormatException` and starts nothing.
- `webrtc_card.dart`, `webrtc_engine.dart` and `webrtc_carrier.dart` import no `dart:io` and no Flutter.
- One data-channel message carries exactly one layer packet, at most `GrassrootsPacket.maxIpPacketBytes` (1200) bytes.
- The data channel: each side opens its own channel labelled `gna`, unordered, `maxRetransmits: 0`, before it makes its offer; it sends on its own channel and receives on the channel the other side opens.  (This replaces the design's pre-negotiated `negotiated: true, id: 0`, which `webrtc_dart` does not offer; see Task 1 and the design's Section 4 as Task 1 amends it.)
- Roles: the side whose public key is lexicographically smaller (hex) is the DTLS client and the Noise initiator.  In its synthesized answer the remote is `a=setup:passive`; in the other side's, `a=setup:active`.
- ICE servers: only the declared rendezvous servers, each as `stun:<ip>:9516` from its declared `ip:port`; no TURN, ever.  Gathering waits for `complete`, at most 4 s.
- A connection whose card was made and whose peer's card never came is closed after 120 s.
- WebRTC runs only where GLP calls `punchWebRtc`; the layer never chooses it, and two smartphones keep connecting over UDP.
- A WebRTC session's underlay: LAN where the selected candidate pair is two `host` candidates and the profile runs the LAN, WAN otherwise; the headless profile runs the WAN only, so all its WebRTC sessions are WAN.

## Review Focus

1. **A card that never comes** (GLP never binds `Theirs`): the pending connection must be closed at 120 s and leave no path, no timer and no engine object behind.  Test in Task 3 through the carrier's sweep hook.
2. **A malformed or hostile card** (not JSON, missing fingerprint, a candidate line with a newline in it, an `a=` line smuggled into a candidate): `FormatException`, nothing applied to the engine.  Tests in Task 2.
3. **A second card for a peer that already has a WebRTC path** (a reconnection after a tab reload): the new connection replaces the old, and the old one's close is not reported as the new one's.  Test in Task 3.
4. **The browser's tab closes mid-session**: the other side reports the peer disconnected from the channel's close, not after the 20 s silence sweep.  Test in Task 4.
5. **A packet over 1200 bytes, or a send before the channel opens**: `sendToPeer` returns false and nothing is queued in the carrier.  Test in Task 3.

---

### Task 1: Gate — the card swap across engines

A throwaway check that decides nothing is built on sand: the spike of 2026-12-02 proved the card swap between browsers (12/12); it has not been tried between `webrtc_dart` and a browser.  A controller-side check on 2026-12-03 (`scratchpad/wd-probe/bin/swap.dart`) proved it between two `webrtc_dart` peers, with each side opening its own `gna` channel, `webrtc_dart` choosing stream ids 0 and 1 by DTLS role; it also found that `webrtc_dart` has no `negotiated` option and puts no candidates in its local description (they arrive by `onIceCandidate` and must be appended to the card).

**Files:**
- Create (throwaway, not committed): `networking/core/tool/webrtc_gate/` with a Dart peer and the spike's page and card server adapted.
- Modify: this plan, Task 1's "Outcome" line; `docs/superpowers/specs/2026-12-02-webrtc-transport-design.md` Section 4 "Transport" (comment out the `negotiated` sentence, `<!-- Superseded 2026-12-03 ... -->`, and state the own-channel rule of the Global Constraints).

- [ ] **Step 1:** Copy `/private/tmp/claude-502/-Users-dbachar-git-technion-grassroots-networking/c7bf2a99-bf2b-4a84-b2f4-7043ebd0eab1/scratchpad/webrtc-spike/{server.mjs,spike.html}` and `.../wd-probe/bin/swap.dart` into `networking/core/tool/webrtc_gate/`.  Change the page to open its own `gna` channel (unordered, `maxRetransmits: 0`) before `createOffer`, not `negotiated`, and to take `ondatachannel` for the peer's.  Make the Dart peer a client of the same card server over HTTP (`package:http` is not a core dependency; use `dart:io` `HttpClient`, this is a tool).
- [ ] **Step 2:** Run the card server; start the Dart peer as `a` and Chrome headless as `b`: `"/Applications/Google Chrome.app/Contents/MacOS/Google Chrome" --headless=new --user-data-dir=$(mktemp -d) --disable-features=WebRtcHideLocalIpsWithMdns 'http://127.0.0.1:8099/?me=b&peers=a'`.  Then swap the keys' order (Chrome the DTLS client).  Each run passes when both sides log a message received over the channel.
- [ ] **Step 3:** Repeat Step 2 once without `--disable-features=WebRtcHideLocalIpsWithMdns`, and record whether `webrtc_dart` resolves Chrome's `.local` host candidate (it exports an mDNS module) or the pair goes through another candidate.  Either is a pass; record which.
- [ ] **Step 4:** Save one Chrome offer SDP and one `webrtc_dart` offer SDP (with its trickled candidates appended as `a=candidate:` lines) as fixtures: `networking/core/test/fixtures/webrtc/chrome_offer.sdp`, `.../webrtc_dart_offer.sdp`.  These are committed; the tool directory is not.
- [ ] **Step 5: Decide.**  Both orders pass → record "Outcome: pass, <date>, mDNS: <resolved|not resolved>" in this task and amend the design as listed above.  Either order fails → stop and report to the controller with the logs: the plan is built on a card that one engine refuses, and every later task would be a guess.
- [ ] **Step 6: Commit** the fixtures, the plan's outcome line and the design amendment:

```bash
git add networking/core/test/fixtures/webrtc/chrome_offer.sdp networking/core/test/fixtures/webrtc/webrtc_dart_offer.sdp docs/superpowers/plans/2026-12-03-webrtc-2-transport-and-card.md docs/superpowers/specs/2026-12-02-webrtc-transport-design.md
git commit -m "WebRTC transport: the card swap holds between webrtc_dart and Chrome, each side on its own channel; offer fixtures"
```

Outcome: pass, 2026-12-03, mDNS: not resolved (webrtc_dart does not resolve Chrome's `.local` host candidates; the pair connected through a peer-reflexive candidate learned from Chrome's checks, 3 of 4 runs, one first run did not connect).  The order with Dart as DTLS client passed only with Chrome's first send delayed 500 ms (webrtc_dart drops a message that arrives in the same flight as the channel open); with Chrome as client it passed without delay.  Finding: a message sent in the same flight as the channel's DCEP open is dropped by `webrtc_dart` (broadcast stream, no listener yet); the first send must wait for the peer's traffic or be repeated.

---

### Task 2: The card

**Files:**
- Create: `networking/core/lib/src/transport/webrtc_card.dart`
- Modify: `networking/core/lib/grassroots_networking_core.dart` (export)
- Test: `networking/core/test/webrtc_card_test.dart`

**Interfaces:**
- Consumes: the fixtures of Task 1.
- Produces:
  - `final class WebRtcCard { final String ufrag; final String pwd; final String fingerprintAlgorithm; final String fingerprint; final List<String> candidates; }` with `const` constructor and `==`/`hashCode`.
  - `static WebRtcCard cut(String offerSdp)` — from an offer whose candidates are in it (`a=candidate:` lines); throws `FormatException` where `a=ice-ufrag`, `a=ice-pwd` or `a=fingerprint` is missing.
  - `String encode()` — JSON `{"u":..,"p":..,"a":..,"f":..,"c":[..]}`, nothing else.
  - `static WebRtcCard decode(String text)` — the inverse; throws `FormatException` on anything else.
  - `String answerSdp({required String localOfferSdp, required bool remoteIsDtlsClient})` — the spike's `answerFrom`, the `mid` taken from `localOfferSdp`.

- [ ] **Step 1: Write the failing tests:**
  - `cut` of each fixture gives the fixture's ufrag, pwd, fingerprint algorithm (`sha-256`) and fingerprint, and its candidates in order, without the `a=` prefix and without trailing whitespace.
  - `decode(card.encode()) == card` for both fixtures.
  - `decode` throws `FormatException` for: `''`; `'{}'`; a JSON array; a card without `"f"`; a card with an extra key `"x"`; a `"c"` that is not a list of strings; a candidate containing `\r` or `\n`; a candidate not starting with `candidate:`; a ufrag or pwd with a space or a newline.
  - `answerSdp(localOfferSdp: chromeOffer, remoteIsDtlsClient: true)` contains `a=setup:active`, the card's `a=ice-ufrag`, `a=ice-pwd` and `a=fingerprint` lines, `a=mid:` with Chrome offer's mid, one `a=candidate:` line per candidate, and ends with `a=end-of-candidates\r\n`; with `remoteIsDtlsClient: false`, `a=setup:passive`.  Every line ends in `\r\n`.
  - `cut` throws `FormatException` for an SDP with no `a=fingerprint`.

- [ ] **Step 2: Run them to verify they fail**

Run: `cd networking/core && dart test test/webrtc_card_test.dart`
Expected: FAIL, `webrtc_card.dart` not found.

- [ ] **Step 3: Implement `WebRtcCard`** in `webrtc_card.dart` (no `dart:io`).  `decode` validates every field before constructing; the validation is what keeps a peer's card from injecting SDP lines into the answer.

- [ ] **Step 4: Run the tests to verify they pass** — same command, expected PASS; then `dart analyze` in `networking/core`, expected no issues.

- [ ] **Step 5: Commit**

```bash
git add networking/core/lib/src/transport/webrtc_card.dart networking/core/lib/grassroots_networking_core.dart networking/core/test/webrtc_card_test.dart
git commit -m "networking: the WebRTC card, cut from an offer, as text, and the answer synthesized from it"
```

---

### Task 3: The engine seam and the carrier

**Files:**
- Create: `networking/core/lib/src/transport/webrtc_engine.dart`, `networking/core/lib/src/transport/webrtc_carrier.dart`
- Create (tests only): `networking/core/test/support/webrtc_dart_engine.dart`, `networking/core/test/support/fake_webrtc_engine.dart`
- Modify: `networking/core/pubspec.yaml` (`dev_dependencies: webrtc_dart: ^0.25.3`), `networking/core/lib/grassroots_networking_core.dart` (export the engine and carrier)
- Test: `networking/core/test/webrtc_carrier_test.dart`

**Interfaces:**
- Consumes: `WebRtcCard` (Task 2); `GrassrootsPacket.maxIpPacketBytes`; `PeerTransport` (`networking/core/lib/src/models/peer.dart`).
- Produces:
  - `abstract interface class WebRtcEngine { Future<WebRtcPeer> createPeer({required List<String> stunUrls}); }`
  - `abstract interface class WebRtcPeer { WebRtcChannel openChannel(String label); Stream<WebRtcChannel> get incomingChannels; Future<String> createOfferAndGather({required Duration limit}); Future<void> applyAnswer(String sdp); Future<WebRtcSelectedPair?> selectedPair(); Stream<WebRtcPeerState> get states; Future<void> close(); }` — `createOfferAndGather` sets the local description and returns it with every gathered candidate as an `a=candidate:` line (appended where the engine trickles them).
  - `abstract interface class WebRtcChannel { Stream<Uint8List> get messages; Future<void> get opened; Future<void> get closed; bool send(Uint8List data); void close(); }`
  - `enum WebRtcPeerState { connecting, connected, failed, closed }`; `final class WebRtcSelectedPair { final String localType; final String remoteType; }` (`host`, `srflx`, `prflx`, `relay`).
  - `class WebRtcCarrier({required String ownPubkeyHex, required WebRtcEngine engine, required List<String> Function() stunUrls, required bool runsLan})` with:
    - `Future<String> makeCard(String peerHex)` — opens the peer's connection and own `gna` channel, makes the offer (4 s gather limit) and returns `WebRtcCard.cut(offer).encode()`; a standing connection or pending card to `peerHex` is closed first, without a report.
    - `Future<void> complete(String peerHex, String card)` — `StateError` where no card was made for `peerHex`; `FormatException` from `WebRtcCard.decode`, the pending connection left as it was; applies `answerSdp(remoteIsDtlsClient: peerHex.compareTo(ownPubkeyHex) < 0)`.
    - `void Function(String pathId, Uint8List data)? onData`; `void Function(String pathId)? onOpened`; `void Function(String pathId)? onClosed` — `pathId` is `'${PeerTransport.lan.name}/<hex>'` or `'${PeerTransport.wan.name}/<hex>'`, fixed when the peer's channel opens by the rule of the Global Constraints; `onClosed` is not reported for a close this side asked for.
    - `bool hasPath(String pathId)`; `Future<bool> sendToPeer(String pathId, Uint8List data)` (false over 1200 bytes, before open, or with no path); `Future<void> close(String pathId)`; `Future<void> dispose()`.
    - `@visibleForTesting void debugSweepPending()` — closes every connection whose card is older than 120 s; the carrier's own `Timer.periodic(Duration(seconds: 30))` calls it.

- [ ] **Step 1: Write the failing tests** in `webrtc_carrier_test.dart`, two carriers `a` (smaller key) and `b`, each with a `WebRtcDartEngine` (test support, wrapping `webrtc_dart`'s `RTCPeerConnection` with `RtcConfiguration(iceServers: [])`; `stunUrls` returning `[]`), the test passing each card to the other:
  - `two carriers connect from swapped cards and carry a packet each way`: `onOpened` fires on both with `wan/<other hex>` when `runsLan: false`; a 1200-byte packet sent each way arrives intact.
  - `on one machine with runsLan, the path is lan` (both selected candidates `host`).
  - `a's close is reported by b from the channel's close`; and `a's own close is not reported to a`.
  - `a second card for the same peer replaces the first connection, and the first one's close is not reported`.
  - `a card for which no card was made is a StateError`; `a malformed card is a FormatException and the pending connection still completes with the right card afterwards`.
  - `a packet of 1201 bytes, or any packet before the channel opens, is refused` (`sendToPeer` false).
  - With `FakeWebRtcEngine` (records calls, completes nothing unless told): `a pending card older than 120 s is closed by the sweep and leaves no path` — the fake's clock is the carrier's injected `DateTime Function() now` (constructor parameter, default `DateTime.now`); the test advances it and calls `debugSweepPending()`, so no real clock decides it.
  - `the side with the smaller key answers with a=setup:passive for the remote, the other with active` (read from the fake's recorded `applyAnswer` SDP).
  - `the ICE servers are stunUrls() at createPeer` (the fake records them).

- [ ] **Step 2: Run them to verify they fail**

Run: `cd networking/core && dart pub get && dart test test/webrtc_carrier_test.dart`
Expected: FAIL, `webrtc_carrier.dart` not found.

- [ ] **Step 3: Implement** the interfaces in `webrtc_engine.dart` and the carrier in `webrtc_carrier.dart` (neither imports `dart:io`), and the two test engines.  The carrier waits for the engine's `opened` of its own channel and the arrival of the peer's `gna` channel before it reports `onOpened`; it reads `selectedPair()` then to fix the path id.  A `failed` or `closed` peer state, or either channel's `closed`, ends the path.

- [ ] **Step 4: Run the tests to verify they pass** — same command, expected PASS; then the whole core suite with `LIBSODIUM_PATH` (279 + the new ones, 0 skipped) and `dart analyze`.

- [ ] **Step 5: Commit**

```bash
git add networking/core/pubspec.yaml networking/core/pubspec.lock networking/core/lib/src/transport/webrtc_engine.dart networking/core/lib/src/transport/webrtc_carrier.dart networking/core/lib/grassroots_networking_core.dart networking/core/test/support/webrtc_dart_engine.dart networking/core/test/support/fake_webrtc_engine.dart networking/core/test/webrtc_carrier_test.dart
git commit -m "networking: the WebRTC carrier, one data channel each way per peer from swapped cards, over an engine seam"
```

(Stage `networking/core/pubspec.lock` only if it is tracked; check with `git ls-files networking/core/pubspec.lock`.)

---

### Task 4: The headless profile over WebRTC

**Files:**
- Modify: `networking/core/lib/src/models/underlay_api.dart` (`WanApi`: two functions)
- Modify: `networking/core/lib/src/headless/headless_grassroots_network.dart` (constructor parameter; `_sendRaw`, `_mapIncoming`, `_hasPathId`, `_disconnect`, line ~1508–1570; `_HeadlessWan`; start/stop)
- Modify: every other implementer of `WanApi` (find with `grep -rn 'implements WanApi' networking glp_multiagent`).  The Flutter profile has no engine until Task 5, so its two functions throw the contract's `StateError` for a layer without a WebRTC engine; that is its correct behaviour without one, not a stub.
- Test: `networking/core/test/headless_webrtc_test.dart`

**Interfaces:**
- Consumes: `WebRtcCarrier`, `WebRtcEngine` (Task 3); `WebRtcDartEngine` (test support).
- Produces:
  - `WanApi.webRtcCard(Uint8List pk) → Future<String>` — GNA 4.3 "Start a WebRTC connection toward the peer and return this side's card"; `StateError` where the layer has no WebRTC engine or `pk` is not a known peer.
  - `WanApi.punchWebRtc(Uint8List pk, String card) → Future<void>` — GNA 4.3 "Complete the connection toward the peer from the peer's card"; the carrier's `StateError` and `FormatException` pass through.
  - `HeadlessGrassrootsNetwork({..., WebRtcEngine? webRtcEngine})`.

- [ ] **Step 1: Write the failing tests** in `headless_webrtc_test.dart` (self-skip without libsodium, as `headless_websocket_test.dart` does): two headless layers, no server address, each `putKnownPeer` of the other, each with a `WebRtcDartEngine`; the test calls `wan.webRtcCard` on both and passes each card to the other's `wan.punchWebRtc`:
  - `two headless layers connect by cards and each reports the other connected over the WAN, unattested` (`onPeerConnected(pk, Underlay.wan, null)` on both, awaited by Completers).
  - `a message sent each way is delivered once` (`onMessageReceived`).
  - `the store shows each peer authenticated and reachable on its first session` (as commit 730914f6d's test does for WebSocket and UDP).
  - `one side's dispose is reported by the other from the channel's close` (`onPeerDisconnected(pk, Underlay.wan)`), with the sweep interval set to one hour (the `heartbeatInterval` constructor parameter, as `headless_websocket_test.dart`'s `noSweep`), so silence cannot be what reports it.
  - `webRtcCard for a key that is not a known peer is a StateError`; `without an engine, webRtcCard is a StateError`.
  - `the declared rendezvous servers are the ICE servers`: with a `FakeWebRtcEngine`, after `wan.putRendezvousServer(pk, '192.0.2.7:9516')`, `webRtcCard` creates its peer with `stunUrls == ['stun:192.0.2.7:9516']`; an IPv6 server `[2001:db8::7]:9516` gives `stun:[2001:db8::7]:9516`.

- [ ] **Step 2: Run them to verify they fail**

Run: `cd networking/core && LIBSODIUM_PATH=<as above> dart test test/headless_webrtc_test.dart`
Expected: FAIL, `webRtcCard` not defined.

- [ ] **Step 3: Implement.**  The headless layer creates a `WebRtcCarrier(runsLan: false)` at `start()` where it was given an engine, `stunUrls` reading the declared rendezvous servers; `_sendRaw`, `_mapIncoming`, `_hasPathId` and `_disconnect` consult it as they consult the WebSocket client carrier (a WebRTC path is keyed by the peer from the start, as the client's is); its `onClosed` goes to `_onWanPathClosed`; on `onOpened` the side with the smaller key starts the IK handshake through `_ensureWanSession`, the other waits for it, as on a dial.  `stop()` disposes the carrier.

- [ ] **Step 4: Run the tests to verify they pass** — same command, expected PASS; then the whole core suite (0 skipped) and `dart analyze` in core and glue.

- [ ] **Step 5: Commit**

```bash
git add networking/core/lib/src/models/underlay_api.dart networking/core/lib/src/headless/headless_grassroots_network.dart networking/core/test/headless_webrtc_test.dart <each other WanApi implementer changed>
git commit -m "networking: the headless layer connects to a peer by WebRTC from swapped cards (wan.webRtcCard, wan.punchWebRtc)"
```

---

### Task 5: The Flutter profile over WebRTC

**Files:**
- Modify: `networking/pubspec.yaml` (`flutter_webrtc: ^1.7.0`), `networking/pubspec.lock`
- Create: `networking/lib/src/transport/flutter_webrtc_engine.dart`
- Modify: `networking/lib/src/grassroots_network.dart` (`_ipMessageSender`, line ~377–395; its `WanApi` sub-object; start/stop; the path teardown `_endIpSession`)
- Modify, where the build needs it: `networking/ios/Podfile` (platform floor), `networking/android/app/build.gradle.kts` (`minSdk`), and the same in `glp_multiagent/` if its build breaks
- Test: `networking/test/webrtc/grassroots_network_webrtc_test.dart`

**Interfaces:**
- Consumes: `WebRtcCarrier`, `WebRtcEngine`, `FakeWebRtcEngine` (copy the fake into `networking/test/support/` or import it from core's test support by relative path, whichever `flutter test` accepts; say which in the report).
- Produces: `FlutterWebRtcEngine implements WebRtcEngine`; the Flutter profile's `wan.webRtcCard` and `wan.punchWebRtc` with Task 4's contracts; its `WebRtcCarrier` with `runsLan` = whether the profile runs the LAN.

- [ ] **Step 1: Record the build baseline** before any change: `cd networking && flutter build apk --debug` and `flutter build ios --debug --no-codesign`; note pass or fail of each in the report (a failure already there is not this task's to fix, but must not get worse).
- [ ] **Step 2: Write the failing tests** with `FakeWebRtcEngine` and two Flutter-profile layers as `networking/test`'s existing two-layer tests build them (find one with `grep -rln 'GrassrootsNetwork(' networking/test`): cards swapped, the fake connecting the two in memory (the fake gains a `link(FakeWebRtcEngine other)` that delivers channel messages between linked fakes and reports a selected pair of the types the test sets):
  - `two phones connect by cards over WebRTC and report the peer on the WAN` (selected pair `srflx`/`srflx`).
  - `a host/host pair with the LAN running is a LAN session` (`onPeerConnected(pk, Underlay.lan, ...)`).
  - `a message each way is delivered once, over the WebRTC path`.
  - `the channel's close reports the peer disconnected on that underlay only`; a UDP session to the same peer on the other underlay stands (transport independence).
  - `removeKnownPeer closes the WebRTC path` (`_endIpSession`).
- [ ] **Step 3: Run them to verify they fail**

Run: `cd networking && flutter test test/webrtc/grassroots_network_webrtc_test.dart`
Expected: FAIL.

- [ ] **Step 4: Implement** `FlutterWebRtcEngine` over `flutter_webrtc`'s `RTCPeerConnection` (`createDataChannel('gna', RTCDataChannelInit()..ordered = false..maxRetransmits = 0)`; candidates appended from `onIceCandidate` as for `webrtc_dart`; the selected pair from `getStats()`, the `candidate-pair` whose `nominated` or `selected` is true and `state` is `succeeded`, as the spike reads it), and wire the carrier into the Flutter profile as Task 4 wires it into the headless one, `_ipMessageSender` sending to the WebRTC carrier where it holds the path.
- [ ] **Step 5: Run the tests to verify they pass**; then `cd networking && flutter test` (621 + the new ones), `flutter analyze` (no issue count above the 93 of 2026-12-03), and the two builds of Step 1 (no worse than the baseline).
- [ ] **Step 6: Commit**

```bash
git add networking/pubspec.yaml networking/pubspec.lock networking/lib/src/transport/flutter_webrtc_engine.dart networking/lib/src/grassroots_network.dart networking/test/webrtc/grassroots_network_webrtc_test.dart <the fake's copy if made> <Podfile / build.gradle.kts if changed>
git commit -m "networking: a phone connects to a peer by WebRTC from swapped cards, on the LAN or the WAN by the selected pair"
```

Note on `networking/pubspec.lock`: it is already modified in the tree by earlier `flutter` runs (a `flutter_launcher_icons` entry and its dependencies).  Run `git diff networking/pubspec.lock` before staging and report whether the staged lock carries only `flutter_webrtc` and its dependencies or the earlier entries too; stage it either way, since the lock must match `pubspec.yaml`.

---

## Not in this plan

- `observedPeerAddress`'s `webrtc` mark and `peer_address/2`'s answer, `card/3`, `punch_webrtc/3` and the glue's adapters: plan 3.
- The browser's engine (`package:web` or `flutter_webrtc`'s web build) and the conditional imports: plan 4.
- A real phone-to-browser run: the play of the design's Tests, after plan 4.
