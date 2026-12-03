# The layer in a browser — Implementation Plan (4 of 5)

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** The layer runs in a browser, as its browser profile: it opens its Noise session with a rendezvous server over the WebSocket, and a WebRTC connection to a peer, with the Noise session inside it, and passes a message.

**Architecture:** The browser runs its own profile, the **browser profile** (Dan, 2026-12-03: "Rename it as a browser profile, not headless"): `BrowserGrassrootsNetwork`, in `networking/core/lib/browser.dart`, built on the pure-Dart layer the headless profile runs (`HeadlessGrassrootsNetwork`, which stays the server's and the tests' profile), with the WebSocket carrier to its rendezvous servers and the browser's WebRTC engine fixed. Only what stops it compiling or running in a browser changes: the IP address type that wraps `dart:io`'s `InternetAddress`, whatever the web compilers refuse to import, and a WebRTC engine over the browser's own `RTCPeerConnection` (`package:web`). Everything is proven by tests that run in Chrome (`dart test -p chrome`), the VM side of a test (rendezvous server, phone-like peer) running beside it through `spawnHybridUri`.

**Tech Stack:** Dart 3.13 / Flutter 3.47; `package:test` browser platform, `dart2wasm` (the app's target, as Nimrod's `flutter build web --wasm`) and `dart2js` (its fallback); `package:web` ^1.1 and `dart:js_interop`; `package:sodium` with `sodium.js`.

**Spec:** `docs/superpowers/specs/2026-12-02-webrtc-transport-design.md`, §4 "The layer" (Web build of the layer, Browser candidates) — as amended by Task 1.

**Where this plan stands among the five** (renumbered: the papers' text for Udi, plan 5 of plan 1's list, was done inside plan 3 under the rule "papers first"):
1. Rendezvous server: STUN and the WebSocket endpoint. *(done)*
2. The layer's WebRTC transport and the card. *(done)*
3. The GLP seam, with the papers' text for Udi. *(done)*
4. The layer in a browser. *(this plan)*
5. The GLP runtime and the app in a browser, from Nimrod's web build, then the live runs on Dan's VM.

## Global Constraints

- Dan, 2026-12-03: "Use as much as possible from Nimrod's code, change only what is necessary." In this plan: no file is put behind a conditional import, and no store or type is rewritten, unless a test in Chrome shows it must be. Every such change is named in the task's report with the failure that forced it.
- Work in the worktree `/Users/dbachar/git/technion/GLP-worktrees/webrtc-transport`, branch `webrtc-transport`. Stage explicit paths only; never `git add -A`/`.`/`commit -a`. Never stage `networking/ios/*`, `networking/android/gradle.properties`, any `analysis_options.yaml`, any `pubspec.lock`, or the uncommitted `glp_multiagent` files already in the tree. Don't push.
- Papers first (Task 1); the code says what the papers say.
- No legacy or compatibility code: a replaced type or file is replaced at every call site.
- The phone and headless profiles behave exactly as before: their full suites stay green (core 346, networking 646 with analyze at 93 issues, glue 29 + 1 baseline failure, runtime 2965).
- The browser target is `dart2wasm`; `dart2js` must compile, as Nimrod's JS fallback does ("the web app runs as WebAssembly … the change exists only so the JS fallback compiles").
- `networking/core` stays pure Dart and publishable: no Flutter dependency, and `package:web`/`dart:js_interop` only in files a VM program never imports (a separate library entry, `lib/browser.dart`).
- No relay, no TURN: the WebSocket carries only the browser's own session with the server (design, Anti-goals).
- Tests follow `networking/CLAUDE.md` rule 4: a test waits on the event it tests, a Completer the callback completes, `timeout: Timeout.none`; no clock, poll or deadline decides a test.

## Review Focus

1. A rendezvous server given as an IPv6 `[addr]:port`: the browser derives `wss://[addr]/rv` (bracketed host) — Task 2 test.
2. A remote host candidate that is a browser's `.local` name: the card is accepted, and the connection still forms over the srflx/host candidates the other side can reach (spec §4 "Browser candidates") — Task 3 test with a card carrying a `.local` host candidate.
3. `applyAnswer` given a malformed card: `FormatException`, the peer stays usable, as `WebRtcEngine` documents — Task 3 test.
4. The browser engine's channel closes when the other side closes: `closed` completes and `send` returns false afterwards — Task 3 test.
5. The browser layer's `send` to a peer it has no path to is queued, not thrown, as on the VM — Task 4 test.

---

### Task 1: Papers — the browser profile

**Files:**
- Modify (GNA, branch `webrtc-browsers` of `/Users/dbachar/git/technion/GLP-Networking-API`): `sections/implementation-notes.tex` — a paragraph "The browser profile" beside the phone and headless profiles' text.
- Modify: `docs/superpowers/specs/2026-12-02-webrtc-transport-design.md` §4 "Web build of the layer" and §5 "What has to change", "Reuse from Nimrod's branch".

**Interfaces:** Produces the text Tasks 2–4 and plan 5 implement.

- [ ] **Step 1:** In GNA implementation-notes, say: the browser runs the **browser profile**, its own profile beside the smartphone and headless ones, sharing the headless profile's pure-Dart code, with the WebSocket carrier to its rendezvous servers and the WebRTC carrier to peers, and no UDP, Bluetooth or DNS-SD; libsodium is `sodium.js`; it is compiled to WebAssembly; it keeps its identity seed, its known peers and its outbound queue in the browser's storage (the page's local storage and IndexedDB), cleared with the site's data; it sends the statement that it has no platform attestation (api.tex's attestation text, line ~152). Cite Sections `sec:ip-browser` and the attestation subsection by label.
- [ ] **Step 2:** In the design, replace (keeping the old text in `<!-- Replaced 2026-12-03 (Dan: "Use as much as possible from Nimrod's code, change only what is necessary"): … -->`) the plan "The 9 `dart:io`/FFI files go behind conditional imports, with web counterparts: identity and known peers in IndexedDB" and §5's "Each goes behind a conditional import with a web counterpart" by: the browser build takes Nimrod's approach — `dart:io` files stay as they are; his in-memory file system (`IOOverrides`) serves the programs and the agent's files, his `WebKept`/`WebBlobs` (local storage, IndexedDB) keep what must survive a reload; only what fails in a browser is changed. Record that the 11/7/11 counts were measured (core has 11 `dart:io` files, not 9: add `websocket_server_carrier.dart`, `stun_binding.dart`).
- [ ] **Step 3:** Build GNA (`latexmk` as in plan 3; 0 warnings), commit GNA on `webrtc-browsers` (`% Replaced` comments where existing text changes) and the design on `webrtc-transport`.

### Task 2: The core compiles and runs in Chrome

**Files:**
- Create: `networking/core/dart_test.yaml` (platforms `vm` default; a `browser` tag run with `-p chrome`), `networking/core/test/browser/browser_smoke_test.dart` (`@TestOn('browser')`), and the HTML template that loads `sodium.js` for browser tests (`custom_html_template_path`), with `sodium.js` obtained the way the `sodium`/`sodium_libs` packages document (their own download tool, not a hand-picked URL).
- Modify: only what the test shows must change. Expected, to be confirmed by the RED run: `lib/src/transport/address_utils.dart` (`AddressInfo.ip` is a `dart:io` `InternetAddress`, which throws in a browser) and its users; the barrel `lib/grassroots_networking_core.dart` if a web compiler refuses `dart:ffi` (`libsodium_loader.dart`).

**Interfaces:**
- Produces: if `InternetAddress` must go, `final class IpAddress` in `lib/src/transport/ip_address.dart` with `static IpAddress? tryParse(String)`, `String get address`, `IpAddressType get type` (`ipv4`, `ipv6`), `Uint8List get rawAddress`, `==`/`hashCode` by `rawAddress`; `AddressInfo(IpAddress ip, int port)`; the UDP and hole-punch code converts at the socket boundary (`InternetAddress.fromRawAddress(ip.rawAddress)`, and back). Every other public name unchanged.
- Produces: `bool get isBrowser` nowhere — no runtime platform switch; the browser simply never takes the UDP branch (`start()` already branches on `wanCarrier`).

- [ ] **Step 1: Write the failing test** `browser_smoke_test.dart`, run under both compilers:
  - `test('a browser layer starts on the WebSocket carrier and derives its rendezvous URL')`: `SodiumSumoInit.init(<sodium.js loader>)`; `HeadlessGrassrootsNetwork(identity: <fresh>, sodium: s, outboundQueueStore: MemoryOutboundQueueStore(), wanCarrier: WanCarrier.websocket)`; `expect(defaultRendezvousUrl('203.0.113.7:9516'), Uri.parse('wss://203.0.113.7/rv'))`; `expect(defaultRendezvousUrl('[2001:db8::7]:9516'), Uri.parse('wss://[2001:db8::7]/rv'))` (Review Focus 1); `await layer.start()` completes; `layer.getPublicAddress()` is null (GNA ip.tex:26: a browser has no address of its own).
- [ ] **Step 2: Run and record every failure:** `cd networking/core && dart test -p chrome --compiler dart2wasm -t browser` and `--compiler dart2js`. Record each compile or runtime failure verbatim in the report — these decide Step 3.
- [ ] **Step 3: Change only what Step 2 named.** For `InternetAddress`: the `IpAddress` type above, replacing `InternetAddress` in `AddressInfo`, `parseAddressString`, `isGloballyRoutable*`, `observedAddressString`, `headless_grassroots_network.dart:685`, and their tests. For a refused `dart:ffi` import: `libsodium_loader.dart` leaves the barrel and is imported by its VM users directly (`bin/`, glue's server, tests). For `sodium` under `dart2wasm`: if `SodiumSumoInit.init` from `sodium` 3.4.6 fails there (its JS init is selected by `dart.library.js`, which `dart2wasm` may not define), raise `sodium` to `^4.0.4` in core and `sodium_libs` to `^4.0.1` in `networking/` (both accept Dart 3.13; 4.1+ needs 3.14) and say so in the report. `ByteData.setUint64`/`getUint64` (`noise_session_manager.dart:1751-1769`, `platform_attestation.dart:63, 278, 314`): change only if `dart2js` refuses to compile them, then by Nimrod's `_jsNumbers` split (his `glp_runtime/lib/wire/codec.dart` at `549153f09`), credited.
- [ ] **Step 4: Run** the browser test under both compilers (GREEN), then core `dart test` (VM, 346 + new), networking `flutter test` (646) and `flutter analyze` (93), glue (29 + 1 baseline; exclude "invite_link on one phone"), with `LIBSODIUM_PATH` as before.
- [ ] **Step 5: Commit** `core runs in a browser: <the changes Step 2 forced>` (one commit per forced change if they are separable).

### Task 3: The browser's WebRTC engine

**Files:**
- Create: `networking/core/lib/src/transport/browser_webrtc_engine.dart` (`package:web`, `dart:js_interop`), `networking/core/lib/src/browser/browser_grassroots_network.dart`, `networking/core/lib/browser.dart` (exports both; the only entry that does), `networking/core/test/browser/browser_webrtc_engine_test.dart`.
- Modify: `networking/core/pubspec.yaml` (`web: ^1.1.0` in `dependencies`; pure Dart, publishable).

**Interfaces:**
- Consumes: `WebRtcEngine`, `WebRtcPeer`, `WebRtcChannel`, `WebRtcPeerState`, `WebRtcSelectedPair` (`lib/src/transport/webrtc_engine.dart`; the contract in their doc comments is binding: unordered, `maxRetransmits: 0`, channels opened before the offer, incoming messages buffered until listened, `applyAnswer` throws `FormatException` and leaves the peer usable, `selectedPair` and `close` never throw).
- Produces: `class BrowserGrassrootsNetwork extends HeadlessGrassrootsNetwork` — the browser profile: `BrowserGrassrootsNetwork({required GrassrootsIdentity identity, required SodiumSumo sodium, required OutboundQueueStore outboundQueueStore, HeadlessKnownPeersStore? knownPeersStore, Uri Function(String address) rendezvousUrl = defaultRendezvousUrl})`, passing `wanCarrier: WanCarrier.websocket`, `webRtcEngine: const BrowserWebRtcEngine()`, no server address, no attestation (GNA: a browser has none to offer); nothing else of its own. Its doc says it is the browser profile of GNA implementation-notes.
- Produces: `final class BrowserWebRtcEngine implements WebRtcEngine` (`const BrowserWebRtcEngine()`), over `RTCPeerConnection` with `iceServers: [{urls: stunUrls}]`. Follow `networking/lib/src/transport/flutter_webrtc_engine.dart` method by method (offer with gathered candidates, the trickled-candidate fallback, `getStats()` for the selected pair).

- [ ] **Step 1: Write the failing tests** (two engines in one page, as `webrtc_carrier_test.dart` does with `WebRtcDartEngine`):
  - `two browser peers open a channel each way and exchange a message`: A opens `gna`, offers; B opens `gna`, applies A's card as `WebRtcCard` does; both `states` reach `connected`; a message each way arrives on the other's incoming channel.
  - `a malformed answer throws FormatException and the peer still connects afterwards` (Review Focus 3).
  - `a card whose host candidate is a .local name is applied and the pair still connects` (Review Focus 2; the browser's own offer carries one when the page has no camera permission — assert that the card was cut from such an offer, and that the connection forms).
  - `closing one side completes the other's closed and send returns false` (Review Focus 4).
  - `the carrier opens a wan path over the browser engine`: `WebRtcCarrier(engine: const BrowserWebRtcEngine(), …)` on both sides, as the VM carrier test does, `pathOpened` for each.
- [ ] **Step 2: Run** `dart test -p chrome --compiler dart2wasm -t browser test/browser/browser_webrtc_engine_test.dart` — fails (no engine).
- [ ] **Step 3: Implement** `BrowserWebRtcEngine`.
- [ ] **Step 4: Run** GREEN under `dart2wasm` and `dart2js`; VM suite unchanged (the VM never imports `lib/browser.dart`).
- [ ] **Step 5: Commit** `core: the browser profile, BrowserGrassrootsNetwork, and BrowserWebRtcEngine, the browser's RTCPeerConnection behind WebRtcEngine`.

### Task 4: End to end — a browser layer and a phone-like layer connect through a rendezvous server

**Files:**
- Create: `networking/core/test/browser/browser_layer_test.dart` (`@TestOn('browser')`) and its VM half `networking/core/test/browser/hybrid/rendezvous_and_phone.dart` (run by `spawnHybridUri`).

**Interfaces:**
- Consumes: Task 3's `BrowserGrassrootsNetwork` (the browser layer of this test, with `rendezvousUrl` pointed at the hybrid's server); on the VM: `HeadlessGrassrootsNetwork(rendezvousServer: true, webSocketPort: 0)` as plan 1's tests run it, and a UDP layer with `WebRtcDartEngine` as plan 2's tests do; `wan.webRtcCard(pk)`, `wan.punchWebRtc(pk, card)`, `wan.putRendezvousServer`, `declarePeer`.
- The test plays `rv_agent.glp`'s part (that is GLP's, plan 5): it carries each side's card to the other over the hybrid channel. Nothing in the layer relays.

- [ ] **Step 1: Write the failing test** `a browser layer meets a phone-like layer: WebSocket session with the server, cards swapped, WebRTC with Noise inside, a message each way`:
  - The hybrid starts the server and the phone layer, and sends the test the server's key, `ws://127.0.0.1:<port>/rv`, and the phone's key.
  - The browser layer: `BrowserGrassrootsNetwork(…, rendezvousUrl: (_) => <that ws URL>)`; `putRendezvousServer`; waits on `onPeerConnected(server, wan)`.
  - Each side declares the other a peer, makes its card, sends it across; each calls `punchWebRtc` with the other's card.
  - Await `onPeerConnected(phone, wan)` in the browser and `(browser, wan)` on the phone; one message each way arrives.
  - Review Focus 5: before the cards, `send(phone, …)` from the browser is queued and delivered after the connection opens.
- [ ] **Step 2: Run** `dart test -p chrome --compiler dart2wasm -t browser test/browser/browser_layer_test.dart` — fails where Tasks 2–3 left a gap; if it passes at once, break the card swap to see it fail, then restore.
- [ ] **Step 3: Fix** what it exposes, in the file that owns it; name the owning task in the report.
- [ ] **Step 4: Run** GREEN under both compilers; the VM suites as in Task 2 Step 4.
- [ ] **Step 5: Commit** `End to end in a browser: a WebSocket session with the server, then WebRTC with Noise to a phone-like layer`.

---

## Out of scope (plan 5)

- The GLP runtime and the app in a browser: Nimrod's three runtime fixes, his `web_files.dart`, `main_web.dart`, `web/`; the browser's identity, known peers and queue in his `WebKept`/`WebBlobs`; `sodium_libs`' own loading of `sodium.js` in the Flutter web app.
- Deploying to Dan's VM and the live runs (browser to browser, browser to phone).
