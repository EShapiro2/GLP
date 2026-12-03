# Handoff: WebRTC transport, plans 4 and 5 (the browser)

Written 2026-12-03 by Claude for Dan, to continue in a cloud session.

## Where

- **GLP repo** (EShapiro2/GLP): branch `webrtc-transport`, worktree `/Users/dbachar/git/technion/GLP-worktrees/webrtc-transport` on Dan's Mac. Head: the commit that adds this file (see `git log -1 -- docs/handoff/2026-12-03-webrtc-plans-4-5.md`); the code is at `c613ed191`-and-after, plans 1–3 complete.
- **GNA repo** (EShapiro2/GLP-Networking-API, the networking paper): branch `webrtc-browsers`, local clone `/Users/dbachar/git/technion/GLP-Networking-API`. Head: `a6f3b55`.
- **Both branches are local only, not pushed** as of writing. A cloud session sees only what is pushed: push both branches first, or start the cloud session from a pushed ref.
- Plans: `docs/superpowers/plans/2026-12-03-webrtc-4-layer-in-browser.md` (plan 4), `docs/superpowers/plans/2026-12-03-webrtc-5-app-in-browser.md` (plan 5). Design: `docs/superpowers/specs/2026-12-02-webrtc-transport-design.md`.

## What changed and why

The goal of the whole work: a browser becomes a full Grassroots peer, reaching phones and other browsers directly over WebRTC, with the rendezvous server only as STUN and signalling, never a relay. Plans 1–3 are done (rendezvous server's WebSocket endpoint and STUN; the layer's WebRTC carrier and the card; the GLP seam `punch_webrtc/3` and `card/3`, with the papers' text for Udi). The original "plan 5, the papers for Udi" was done inside plan 3, so the browser work was re-split into a new plan 4 and plan 5.

This session, after plan 3:
- `a526043ca`, `c613ed191`: dropped the unused `encrypt` and `pointycastle` from `networking/pubspec.yaml` and untracked `networking/pubspec.lock` (Dan: "If you are sure they are not used, drop them", "Untrack it").
- `a0541b377`, `e1a109cfd`: plans 4 and 5. Dan's binding decisions, both 2026-12-03:
  - "Use as much as possible from Nimrod's code, change only what is necessary." Nimrod's web build (local ref `nimrod/app-web-relay`, his runtime fixes in commit `549153f09`) keeps `dart:io` files as they are and serves files from an in-memory file system (`IOOverrides`), with `WebKept` (local storage) and `WebBlobs` (IndexedDB). We take his code by hand, credited, and replace only his relay and stub layer with the real layer.
  - "Rename it as a browser profile, not headless": the browser runs the **browser profile**, `BrowserGrassrootsNetwork` in `networking/core/lib/browser.dart`, extending `HeadlessGrassrootsNetwork` (which stays the server's and the tests' profile), with the WebSocket carrier and a browser WebRTC engine fixed.
- **Plan 4, Task 1 (papers) — done**, the only task of plan 4 or 5 done:
  - GNA `b4209aa` and `a6f3b55` (Round 1): implementation-notes "The browser profile" paragraph (`sec:impl-browser`), and the text that said "both profiles"/"native libsodium" made true of three profiles.
  - Design `bc47d45a1`: §4 and §5 moved from "conditional imports in every `dart:io` file" to Nimrod's approach; Constraints bullet updated; old text kept in `<!-- Replaced … -->` comments.
  - Task 1 has **not been reviewed** yet (the process reviews every task; see Open question).

Next, in order: review plan 4 Task 1; plan 4 Tasks 2–4 (the core compiles and runs in Chrome under dart2wasm and dart2js; `BrowserWebRtcEngine` over `package:web` and the `BrowserGrassrootsNetwork` profile; an end-to-end browser test against a VM rendezvous server and phone-like layer via `spawnHybridUri`); plan 4's whole-branch review; then plan 5 Tasks 1–4 (Nimrod's three runtime fixes; his web files; `lib/web/web_network.dart` with the real layer; his `main_web.dart` on `AgentSurface`/`SuperAppScreens`; local build and run); plan 5 Task 5 (deploy to Dan's VM and live runs) **only after Dan says go**.

Rulings already made for plan 4 (the execution ledger is in a git-ignored directory, so they are copied here):
- sodium.js for browser tests: a committed script `networking/core/tool/fetch_sodium_js.sh`, pinned version and SHA-256 check, the file itself git-ignored — not a committed binary.
- If `sodium` 3.4.6 cannot start under dart2wasm (its JS init is chosen by `dart.library.js`), raise `sodium` to `^4.0.4` in core and `sodium_libs` to `^4.0.1` in `networking/` (4.0.x accepts our Dart 3.13; 4.1+ needs 3.14).
- Execution method: subagent-driven development (implementer per task, a reviewer per task, one whole-branch review, one fix wave), as plans 1–3.

Recon facts the plans rely on (measured this session):
- `networking/core/lib` has 11 `dart:io` files (design said 9; add `websocket_server_carrier.dart`, `stun_binding.dart`), one `dart:ffi` (`headless/libsodium_loader.dart`). `AddressInfo.ip` is a `dart:io` `InternetAddress` (throws in a browser) and reaches the store and models.
- `HeadlessGrassrootsNetwork.start()` already starts only the WebSocket client carrier when `wanCarrier == WanCarrier.websocket` (`headless_grassroots_network.dart:893`).
- `HeadlessKnownPeersStore` is synchronous (local storage fits); `OutboundQueueStore` is async.
- `ByteData.setUint64/getUint64` in `noise_session_manager.dart:1751-1769` and `platform_attestation.dart:63,278,314` do not run under dart2js.
- Nimrod's PRs #229, #230, #236 (described apps) are still open, so the browser app draws the interface on `main`.
- Chrome 158, Firefox, Safari are on Dan's Mac; Flutter 3.47.9, Dart 3.13.7.

## Reproduce

```bash
cd /Users/dbachar/git/technion/GLP-worktrees/webrtc-transport && git log --oneline 1e3c419c6..HEAD && git -C /Users/dbachar/git/technion/GLP-Networking-API log --oneline -3 webrtc-browsers
```

## Test state

Nothing in plan 4 or 5 touches code yet; the suites at this head (all measured this session, on Dan's Mac):
- `cd glp_runtime && dart test`: 2965 pass.
- `GLP_SECTIONS="RV SG G TY APPS" bash test/run_all_tests.sh` (repo root): 694 pass, 0 fail, 20 known-red.
- `cd networking && flutter test`: 646 pass; `flutter analyze`: 93 issues (baseline).
- `cd networking/core && LIBSODIUM_PATH=<libsodium dylib> dart test`: 346 pass.
- `cd networking/glue && LIBSODIUM_PATH=… flutter test`: 29 pass, 1 fail ("scripted directory", baseline); the test "invite_link on one phone" in `rendezvous_server_test.dart` hangs (baseline) — exclude it with `--name '^(?!.*invite_link on one phone)'`.
- `cd glp_multiagent && bash tool/sync_glp_assets.sh && flutter test`: 251 pass, 26 skipped, 3 fail (MaterialIcons font path, environment). Re-run `sync_glp_assets.sh` after any change under `programs/`, or the bundle test fails on stale git-ignored assets.
- On the Mac, `LIBSODIUM_PATH=/Users/dbachar/.pub-cache/hosted/pub.dev/sodium_libs-3.4.6+4/darwin/Libraries/libsodium.xcframework/macos-arm64_arm64e_x86_64/libsodium.framework/libsodium`; in the cloud, a system libsodium (`apt install libsodium23`) or the path to one.

## Open question

Plan 4 Task 1's paper text has not been reviewed: before any code task, have a reviewer check GNA `e8b6671..a6f3b55` and the design commit `bc47d45a1` against the plan's Task 1 and Dan's two decisions above, and fix what it finds. One sentence was knowingly left for that review: implementation-notes.tex ~:72 (fair delivery) says for every profile that the heartbeat reconnects to known peers at their recorded address, which a browser cannot dial. After that, the open technical question plan 4 Task 2 settles by test: what `dart test -p chrome` under dart2wasm and dart2js actually refuses in `networking/core` (the `dart:ffi` import? `dart:io`? `InternetAddress` at run time? `sodium` 3.4.6's init?) — change only that.

## Do not

- Do not push, merge into GLP `main`, or deploy without Dan asking. Only Code merges into GLP main. GNA pushes must then be pulled into Overleaf (the paper's working copy).
- Never use Udi's VPS (162.35.126.126 / peoplesweb.org). Only Dan's VM `136.108.40.104` (GCP `grassroots-492516`, `glp-rendezvous-ws`), and only after his go (plan 5 Task 5).
- Never stage with `git add -A`, `git add .` or `commit -a`; stage explicit paths. Never stage `networking/ios/*`, `networking/android/gradle.properties`, any `analysis_options.yaml`, any `pubspec.lock`, or the uncommitted `glp_multiagent` files in Dan's tree (`lib/debuglog/reporting_network.dart`, `macos/…`, several tests). Commits end with `Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>`.
- Papers first: any change the code needs in GNA, GLP-Spec or IGLP is made in the paper before the code.
- Do not delete prose in papers or docs: keep replaced text in a `% Replaced YYYY-MM-DD (…)` (LaTeX) or `<!-- Replaced … -->` (Markdown) comment.
- No legacy or compatibility code, no `dependency_overrides` shims in shipped packages (`networking/`, `networking/core` are meant for pub.dev someday; no test-only dependency in their `dependencies`). Nimrod's vendored `adaptive_number` override goes only in the app `glp_multiagent` (plan 5 Task 2).
- Do not take Nimrod's relay (`relayed_network.dart`, `relay_post*.dart`, `servers/relay/`, `relay.json`): no server may carry a message between two peers. No TURN.
- Tests in `networking/` wait on events (`timeout: Timeout.none`, a Completer); no clock, poll or deadline decides a test (`networking/CLAUDE.md` rule 4).
- Do not rename `HeadlessGrassrootsNetwork`: it stays the server's and tests' profile; the browser's is `BrowserGrassrootsNetwork`.
- Write in Dan's voice: plain, direct, every term defined at first use; they/them for anyone whose pronouns are not stated.
