# p4-vouched-browser: a browser vouched for by its guardian's phone, through Dan's rendezvous server

The browser design's device test (docs/superpowers/specs/2026-12-11-vouched-browser-design.md, "Test plan",
Devices; plan docs/superpowers/plans/2026-12-11-unattested-browsers.md, Task 11).  Pixel Alice, Pixel Bob and a
browser on the Mac.  Only Dan's VM is used: `136.108.40.104`, the rendezvous server at `wss://136.108.40.104/rv` and
UDP `136.108.40.104:9516`.  Never Udi's VPS, and never the `glp-rendezvous` VM.  The VM is not redeployed: the web
build is served from the Mac.

## Build

From the worktree of branch `claude/continue-previous-session-rl29ml`, with Flutter 3.47.9, two local changes made
for the test build only and restored byte for byte afterwards:

- `programs/social/graph/core/services.json` names only the VM's rendezvous server,
  `{"rendezvous":[{"key":"bbae7bb3ed031576123a8f562060c4395ec78d06a6cc1e787c39df86bd53eabc","address":"136.108.40.104:9516"}]}`,
  the key the VM's own web build names.  The repository's copy names Udi's VPS.
- The test expiry: home's act Make this browser my ward gives `ward(W, 120000)` in place of `ward(W, 3600000)`
  (`home.vglp` and its emitted `home.glp`, one number each), so a vouch lives 2 minutes, renewed every 40 s.

In `glp_multiagent`:

    flutter clean && bash tool/sync_glp_assets.sh && flutter build apk --profile -t lib/main_superapp.dart
    flutter build web --wasm --pwa-strategy=none -t lib/main_web.dart

The web build takes the assets of the APK's sync, with no second sync, so that the mini-apps' artefacts are the
same in both (each sync certifies them under a fresh key).  `web/sodium.js` is a local copy of the pinned
libsodium.js 0.7.14 (its SHA-256 as `networking/core/tool/fetch_sodium_js.sh` pins it).  The web build is served by
`python3 -m http.server 8090 --bind 127.0.0.1` from a copy of `build/web`, and opened at `http://127.0.0.1:8090/`
by a headless Chrome on the Mac driven by Playwright over the DevTools protocol.

Installed on each phone afresh: `pm clear`, `adb uninstall`, `adb install -g` (allowed by Dan, 2026-12-17).

## Script

The spec's device steps:

1. Pair the browser to Alice.  Before Bob knows Alice the browser is refused.  After, Alice introduces it and Bob sees
   the mark.
2. Messages flow both ways, and they befriend with Alice's consent.
3. A mini-app warranted `any` runs; the attested-only control is refused.
4. With the test expiry, turn Alice's phone off: the browser drops at expiry.
5. Retire the ward: Bob drops the browser at once.
6. Clear the browser's site data, then reload it as a new person with no guardian.  Bob redeems its invitation link,
   sees "nobody vouches", and they befriend.

How each is played here:

- **Pairing** follows the spec's "Pairing (Enter)", with no camera.  The browser shows its code under My code.  Alice
  enters the browser's key in home's form Make this browser my ward (typed with `adb shell input`) and sends it.  The
  browser takes Alice's key by Paste the phone's code (typed by Playwright).
- **Step 3** uses pingapp, the simplest messaging mini-app on the branch.  It is installed by Install any for the run
  (warranty `publish(Src, Cmp, any)`), and by Install for the attested-only control.
- **Step 4**: Alice's phone is not powered off.  Grassapp is stopped on it (`am force-stop com.eshapiro.grassapp`),
  so that her guardian renews nothing.  No phone's Wi-Fi, Bluetooth, mobile data or airplane mode is changed.

## Expectations

1. After pairing, the browser's link to Alice opens: the browser sends `ward(V)`, Alice signs and sends a vouch.
   Before Bob knows Alice, the browser's link to Bob is closed at its vouch, and Bob's agent is not told
   `known(W)`.  After
   Alice introduces it, Bob's card reads "Alice introduces her browser W", and on yes Bob's thread names the browser
   "browser, vouched for by Alice, unverified".
2. Messages each way over the link; Bob's befriending waits for Alice's yes on her card "Bob asks that he and your
   browser W befriend", and then the two are friends.
3. pingapp under Install any greets across the link; the attested-only control shows "is not available with W: it
   needs attested peers".
4. Within 2 minutes of Alice's app stopping, at the expiry of the last vouch she signed, Bob's link to the browser
   closes, and Bob is told `vouch_ended(W)`.
5. On Alice's retirement of W, Bob's link closes at once.
6. The browser, under a new key, is a stranger; Bob's card names it "browser, unverified, nobody vouches for her", and
   they befriend.

## Records

**2026-12-17, 20:33 to 20:42 UTC: step 1 fails at pairing; the test stopped there.**  Two Pixel 10 Pro: Alice
`55281FDCH002QK` (Android 16, 172.20.10.9), Bob `56261FDCH00B50` (Android 17, 172.20.10.10), both on the Wi-Fi
"Infinite Power".  The Mac on Ethernet (192.150.0.237, its default route) and by Wi-Fi on the phones' subnet
(172.20.10.3, router 172.20.10.1; its network's name not read).  Build a988d7951 with the two local changes above.  APK sha256
`67296018540e8a58e1bdbd26de371f35a1994a1480e008110604095c51c7538b`, its bundle naming `136.108.40.104` in
`services.json` and `162.35.126.126` nowhere (`peoplesweb.org` appears only as the invitation links' address
format); `home.glp` in both builds carries `ward(W?, 120000)`; pingapp's artefact the same in both builds (sha256
`45d5ccc4…`).  Chrome 159, headless.  Logs and screenshots are in the session's scratchpad, not committed.

Keys: Alice `2cfc4db7dac0bdc9f08bc15de73c0633cc775b4348c7a9a333dafddb54ad2160`, Bob
`d15e3771424512f0cc6bc869d7fb8b6a0a2a68b5bda8cecf37b8f3aee836c12c`, the browser
`0224ee062599a7cb17c64b7973a119325184c9a53905b46448449e10f2d9d082`, the smallest of the three.

- **Start.**  Each phone reached the server over UDP and completed its Noise session with it (`[rendezvous] Session
  established (bbae7bb3..., declared)`, Alice 20:36:38, Bob 20:36:40).  The browser reached it over its WebSocket
  (`[headless] over WebSockets to its rendezvous servers`, then `Peer updated: bbae7bb3... via wan` at 20:36:41 and
  every 10 s after).  Its agent started at 20:36:40, and the app told it `browser`.
- **Pairing 1: the browser shows its code.**  The browser's My code: "This browser's code, for your phone to scan", a
  QR code, `0224ee062599a7cb17c64b7973a119325184c9a53905b46448449e10f2d9d082`, "No guardian yet", "Scan the phone's
  code", "Paste the phone's code".  As expected.
- **Pairing 2 and 3: Alice takes the browser's key, the browser takes hers.**  Alice's My code: "My code, for a
  browser to scan", `2cfc4db7dac0bdc9f08bc15de73c0633cc775b4348c7a9a333dafddb54ad2160`, "Copy the code", "Scan a
  browser's code".  At 20:38:40 on Alice's Home: Make this browser my ward, the form "Make this browser my ward" with
  the field "Browser", the browser's key typed, Send; the form closed back to the request menu.  At 20:39:03 in the
  browser: Paste the phone's code, the dialog "Paste their code" (hint `gna1:{...}`), Alice's key typed, Use.  The
  browser's My code then read "Guardian: 2cfc4db7dac0bdc9f08bc15de73c0633cc775b4348c7a9a333dafddb54ad2160", and its
  console `AGENT > guardian(2cfc4db7…)`.  As expected.
- **Pairing 6: the channel is never made.  FAIL.**  The browser, the smaller key, made the channel to Alice at once:
  its console shows `[headless] Queued message 5a348060-… for 2cfc4db7…` and `Queued message 6f68c355-… for
  2cfc4db7…`, both at 20:39:03.  Neither was ever sent.  At 20:42:00 both were still queued, and the browser had
  opened no connection to Alice: its only peer was the server, heard every 10 s (33 lines).  Alice's log names the
  browser's key nowhere but in adb's own line for the typed key.  Neither Home shows anything below the request menu:
  no notice of the other known, so no `known(W)` at Alice and no `known(Alice)` at the browser.  So no vouch was
  signed, and the browser has none to show Bob.

| Step | Verdict |
|---|---|
| 1, pairing | **FAIL**: GnW Enter taken on both sides; the channel between the browser and Alice is never made |
| 1, refused before Bob knows Alice; introduced after, with the mark | NOT RUN: the browser has no vouch |
| 2 to 6 | NOT RUN: the test stops at a failure |

**The fault (Dart, the pairing).**  The screen text:

- Observed, 3 minutes after Use (20:42:00 UTC): Alice's Home and the browser's Home show the request menu and an
  empty thread.  The browser's My code shows "Guardian: 2cfc4db7…".
- Expected: Alice's thread names the browser as known, and marks it "browser, vouched for by" Alice, "unverified"
  (her own ward, Task 9's ruling).  The browser's thread names Alice as known.

Why, by reading:

- A browser's sessions with peers are only those whose WebRTC card GLP swapped.
  `networking/core/lib/src/browser/browser_grassroots_network.dart:20-21`: "so a LAN session is with a peer whose card
  GLP swapped, as every session of a browser is".
- The layer dials a peer that is not reachable by UDP alone, and a browser has none.
  `networking/core/lib/src/headless/headless_grassroots_network.dart:1365-1366`: "A peer is dialed by address over UDP
  alone." followed by `if (_udpService == null) return;`.  So a message to a peer with no session waits in the queue.
- GLP swaps cards in two places only:
  - an invitation link, registered or redeemed (`programs/social/graph/core/links.glp:126-129`, `:160-162`);
  - a friend's reconnection (`programs/social/graph/core/reconnect.glp:55-57`).

  Pairing is neither: Alice and her ward are not friends, and no link is opened.
- The pairing's codes carry a key alone: `glp_multiagent/lib/pairing.dart:29-30`, "a code here is a key alone, 64
  lowercase hex digits".  The spec's pairing step 2 says "This is the same exchange as GNA's demo".  GNA's demo
  exchanges connection codes that carry WebRTC cards (p3, 2026-12-08, later: "the browser's key and server, the
  phone's card, the browser's card").
- So nothing in the pairing makes a WebRTC path between the browser and its guardian's phone.  The channel's cold
  call waits for a path that no step makes.

Where the card swap belongs, in the pairing's codes (Dart) or in the operating system at GnW Enter (GLP), is the
designer's to decide.  Nothing was patched for this run.

**Not run:** steps 1 (after the pairing) to 6.  Nothing was stopped on either phone; Grassapp was left running on
both, freshly installed.
