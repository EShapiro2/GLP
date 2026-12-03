# The GLP runtime and the app in a browser — Implementation Plan (5 of 5)

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** The Grassroots App runs in a browser on the real networking layer: its agent boots under a key kept across reloads, runs the operating system's GLP programs, and reaches phones and other browsers directly, as plans 1–4 built, with no relay.

**Architecture:** Nimrod's web build (`nimrodtalmon/GLP-nimrod`, `app-web-relay`, at `58c529aec`; local ref `nimrod/app-web-relay`), taken by hand and credited, with one substitution: his relay and stub layer are replaced by the browser layer of plan 4. His runtime fixes (the path separator, 64-bit literals, 64-bit wire integers), his in-memory file system (`IOOverrides`), his `WebKept`/`WebBlobs` and his `main_web.dart` boot are kept; his described-apps renderer is not on `main` (his PRs #229, #230, #236 are open), so the app's interface on `main` (`AgentSurface`, `SuperAppScreens`, as `main_superapp.dart`) is drawn instead.

**Tech Stack:** Flutter 3.47 web, `flutter build web --wasm` (with its JS fallback); `package:file` (memory file system), `package:web`; `sodium_libs` on the web (it loads `sodium.js`).

**Spec:** `docs/superpowers/specs/2026-12-02-webrtc-transport-design.md` §5 "The GLP stack in a browser" and "Tests", as amended by plan 4 Task 1; GNA implementation-notes "The browser profile" (plan 4 Task 1).

## Global Constraints

- Dan, 2026-12-03: "Use as much as possible from Nimrod's code, change only what is necessary." His files are taken as they are; every change to one is named in the report with its reason (one of: his relay or stub layer, a file not on `main`, a failure the build or a run showed). Each taken file says at its head that it is his, from `549153f09` or `58c529aec`.
- Not his relay: `relayed_network.dart`, `relay_post*.dart`, `servers/relay/` and `relay.json` are not taken (design, Anti-goals: no server carries a message between two peers).
- The phone build behaves exactly as before: `flutter test` in `glp_multiagent` (251 pass, 3 MaterialIcons font failures as baseline), the runtime suite (2965), the REPL (694 / 0 / 20 known-red) stay green.
- Same git rules as plan 4 (explicit paths; never the iOS/Android/analysis_options/lock files or the uncommitted `glp_multiagent` files already in the tree; don't push). Commits end with `Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>`.
- Only Dan's VM (`136.108.40.104`, GCP `grassroots-492516`, `glp-rendezvous-ws`) is ever deployed to or used for live runs, and only after Dan says go (Task 5). Never Udi's VPS.
- No legacy code: no `kIsWeb` branches added to phone code where a web file can stand beside it.

## Review Focus

1. A reload: the agent comes back under the same key and its state (Nimrod's persistence on `visibilitychange`/`pagehide`) — Task 4 check.
2. `?as=<name>`: two people in one browser are kept apart (key, state, layer stores) — Task 4 check.
3. `?new`: everything of that person is cleared, the layer's known peers and queue included — Task 3 test.
4. The page in the background (mobile): the layer's WebSocket and WebRTC close; when the page is in front again, the layer reconnects (design §3 "Mobile browsers") — Task 5 play.
5. A browser whose network blocks UDP entirely: no WebRTC path forms; the two do not connect, and nothing relays (design, Anti-goals) — Task 5 play, recorded as expected failure.

---

### Task 1: The runtime — Nimrod's three web fixes

**Files:**
- Create: `glp_runtime/lib/runtime/path_sep.dart` (his, verbatim).
- Modify: every `Platform.pathSeparator` use he replaced (`primitive_layer.dart`, `program_linker.dart`, `glp_engine.dart`, `stored_program.dart`, `body_kernels.dart`, `dispatcher.dart`, `program_compilation.dart`), `body_kernels.dart` SplitMix64 constants (`_splitMixIncrement`, `_mixA`, `_mixB`, `_signBit`), `wire/codec.dart` (`_setI64`/`_getI64`, `_jsNumbers`, used by `WireWriter.i64`, `WireReader.i64`, `_f64Bits`).

**Interfaces:** Produces a runtime that `flutter build web --wasm` compiles (Task 4), unchanged on the VM.

- [ ] **Step 1: Write the failing tests** (VM): `wire i64 round-trips -2^63, -1, 0, 2^53+1 and 2^63-1` in the codec tests; `pathSep is the platform separator on the VM`. (The SplitMix change is covered by the existing `rated/2` tests, which must give the same values.)
- [ ] **Step 2: Run** `cd glp_runtime && dart test` on the new tests — the codec test passes already (it is a guard), `pathSep` fails (no file).
- [ ] **Step 3: Take his changes by hand** from `git show 549153f09 -- glp_runtime` (his commit mixes these with his relay, so no cherry-pick); our `body_kernels.dart` has moved since his base (the WebRTC kernels), so place each hunk by content.
- [ ] **Step 4: Run** `dart test` (2965 + new), the REPL suite.
- [ ] **Step 5: Commit** `runtime: the path separator, 64-bit literals and 64-bit wire integers on the web (Nimrod Talmon's 549153f09, by hand)`.

### Task 2: The app's web files from Nimrod

**Files:**
- Create from `nimrod/app-web-relay`: `glp_multiagent/web/` (`index.html`, `manifest.json`, `favicon.png`, `icons/`), `glp_multiagent/lib/web/web_files.dart`, `third_party/adaptive_number/` (his vendored copy, with its note), as they are.
- Modify: `glp_multiagent/pubspec.yaml` — his additions `file`, `web`, and his `dependency_overrides` of `adaptive_number` to the vendored copy (his note: under WebAssembly the original took its stub and threw); not `http` unless Task 3 needs it.

**Interfaces:** Produces `useMemoryFiles()`, `layOutBundle({progress})`, `WebKept` (`get`, `set`, `bytes`, `setBytes`, `clear`, scoped by `?as=`), `WebBlobs` (`get`, `put`), `WebStateStore` — his names and signatures.

- [ ] **Step 1:** Take the files; `flutter pub get`; `flutter analyze lib/web` has no new issue beyond the baseline count.
- [ ] **Step 2:** Run `flutter test` (VM): 251 pass / 3 baseline failures (nothing imports `lib/web` on the VM yet).
- [ ] **Step 3: Commit** `glp_multiagent: Nimrod Talmon's web files (web/, web_files.dart, the vendored adaptive_number), as they are`.

### Task 3: The browser's network — the real layer in place of the stub

**Files:**
- Create: `glp_multiagent/lib/web/web_network.dart` (the path of his stub, which is not taken), `glp_multiagent/test/web/web_network_test.dart` (`@TestOn('browser')`, run by `flutter test --platform chrome`).
- Modify: `glp_multiagent/pubspec.yaml` (`grassroots_networking_core`, and the glue package if not already a dependency).

**Interfaces:**
- Consumes: plan 4's browser layer (`HeadlessGrassrootsNetwork(wanCarrier: WanCarrier.websocket, webRtcEngine: const BrowserWebRtcEngine(), …)`, `package:grassroots_networking_core/browser.dart`); the glue's `HeadlessGlpNetwork(layer)`; his `WebKept`, `WebBlobs`.
- Produces: `Future<WebNetwork> openWebNetwork()` returning `WebNetwork {HeadlessGrassrootsNetwork layer; GlpNetwork network; PubKey key; Future<void> dispose()}`:
  - sodium: `SodiumSumoInit.init()` from `sodium_libs` (it loads `sodium.js` on the web);
  - identity: one 32-byte Ed25519 seed kept in `WebKept` (`grassroots.<as>.seed`), made with `Random.secure()` at the first start; the same seed gives the layer's `GrassrootsIdentity` and the agent's key pair (as `PhoneNetwork._identity` derives both from one seed);
  - known peers: `KeptKnownPeersStore implements HeadlessKnownPeersStore` over `WebKept` (synchronous, as the interface is), JSON as `FileKnownPeersStore`;
  - outbound queue: `BlobOutboundQueueStore implements OutboundQueueStore` over `WebBlobs`, JSON as `FileOutboundQueueStore`, refusing another owner's queue as it does;
  - `layer.start()`; the operating system's programs declare the rendezvous servers (`services.json`), as on the phone.

- [ ] **Step 1: Write the failing tests** (Chrome): `the seed is made once and kept`; `known peers survive a new store over the same WebKept`; `the queue store refuses another owner's queue`; `?new's WebKept.clear() removes seed, known peers and queue` (Review Focus 3).
- [ ] **Step 2: Run** `flutter test --platform chrome --wasm test/web/web_network_test.dart` — fails (no file). If `flutter test --platform chrome` cannot run here, say so and run the same assertions from the app in Task 4.
- [ ] **Step 3: Implement** `web_network.dart`.
- [ ] **Step 4: Run** GREEN; `flutter test` (VM) unchanged.
- [ ] **Step 5: Commit** `glp_multiagent: the browser's network is the real layer (WebSocket to the rendezvous server, WebRTC to peers), in place of Nimrod's stub and relay`.

### Task 4: `main_web.dart` — the app boots in a browser

**Files:**
- Create: `glp_multiagent/lib/main_web.dart` from his, changed only where named below; `glp_multiagent/web/README.md` from his, its build and serve text corrected for no relay.

**Interfaces:** Consumes Tasks 1–3 and `SuperAppHost` (as his `main_web.dart` and our `main_superapp.dart` use it).

- [ ] **Step 1: Take his `main_web.dart`** and change only: (a) the network — `openWebNetwork()` in place of `WebNetwork` + `RelayedGlpNetwork`, `relay.json` and `withServedBot`; (b) the screens — what `main_superapp.dart` draws over `host.ui` (`AgentSurface`, `SuperAppScreens`) in place of `AppHome`, `GrassrootsShell`, `CarriedDescriptions`, `RoutingRules` (not on `main`); (c) the agent's key — from `WebNetwork.key`'s seed, not a separate `generateKeyPair()`, so the agent and the layer are one identity. Keep his boot, `?as=`, `?new`, frame, progress, `Looks`, persistence hooks.
- [ ] **Step 2: Build** `bash tool/sync_glp_assets.sh && flutter build web --wasm --pwa-strategy=none --base-href /grassroots/ -t lib/main_web.dart`. Fix only what the build refuses (expected candidates: `debuglog/device.dart`'s `dart:ffi`, `PersonIdentity.forPersona`'s `Platform` calls if reached), each named in the report.
- [ ] **Step 3: Run it locally:** serve `build/web` under `/grassroots/` with `.wasm` as `application/wasm`; open it in the built-in browser; record: the app draws, the agent boots, the browser console shows the layer started on the WebSocket carrier; reload — the same key (Review Focus 1); `?as=bob` — a different key, and `?as=` without it the first again (Review Focus 2).
- [ ] **Step 4: Run** the VM suites (app 251/3, runtime 2965, REPL 694).
- [ ] **Step 5: Commit** `glp_multiagent: main_web.dart, Nimrod Talmon's web app on the real layer`.

### Task 5: On Dan's VM — browser to browser, browser to phone (Dan's go first)

**Files:**
- Modify: `networking/glue/deploy/staging/startup.sh` only if the deploy shows it must change; the web build's `services.json` names only Dan's VM.
- Create: `phones/plays/p3-browser-phone-wan.md` (beside `p2-two-phones-wan.md`), the play and its record.

- [ ] **Step 1: Ask Dan for go** (a deploy to his VM, and his phones for the play). Nothing in this task runs before his yes.
- [ ] **Step 2: Deploy** the branch's rendezvous server and the web build to `136.108.40.104` as `startup.sh` lays them out (`wss://136.108.40.104/rv`, `https://136.108.40.104/grassroots/`); confirm Caddy serves the IP certificate (plan 1's open item).
- [ ] **Step 3: Browser to browser:** two browsers on one network, then on two networks: A invites by link, B opens it; both befriend; a message each way. Chrome, Firefox and Safari as the design lists.
- [ ] **Step 4: Browser to phone:** a browser on one network redeems a phone's link on another; the same STUN check of each network as `p2-two-phones-wan.md`; befriend; a message each way; then the page backgrounded and foregrounded (Review Focus 4); a UDP-blocking network, expected not to connect (Review Focus 5).
- [ ] **Step 5: Record** each run in the play file (pass, fail, what was seen), commit.

---

## Out of scope

- Nimrod's described-apps renderer and apps (his open PRs): they land on their own; `main_web.dart` draws them once they are on `main`.
- The directory server accepting browsers; IPv6 on the rendezvous server (design, Non-goals).
- Production on Udi's VPS.
