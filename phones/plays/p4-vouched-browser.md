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

## Rerun after the pairing fix

**2026-12-17, 21:51 to 21:56 UTC: pairing only; the codes now carry the cards and each side hands the card it read
to its layer, but the connection is not made because both phones had no network.  Not a pass, not shown to be a fault in
the fix: BLOCKED until the phones are back on the Wi-Fi.**

The fix: commit `9957fb977` (Task 10b).  The pairing's codes are GNA's demo's connection codes (`gna1:` and JSON,
`networking/lib/connect_codes.dart`), and the exchange is its demo's: the browser's code (key), the phone's code (key
and card), the browser's next code (key and card), each card handed to the layer by `putKnownPeer`, `webRtcCard`
and `punchWebRtc`.  The phone gained "Paste a browser's code", as GNA's demo's phone has.

Build: as above, from `9957fb977`, with the same two local changes (`services.json` naming only the VM, key
`bbae7bb3…6eabc` read again from the VM's served bundle; `ward(W?, 120000)` in `home.vglp` and `home.glp`), both
restored afterwards (sha256 `f6aecb83…`, `8fbe05a6…`, `04adade9…`, as before them).  APK sha256
`5b64da2572442244dc6042bb2eb5385c981f13f1d38a2e34c9483e82e283476a`; its bundle and the web build's name
`136.108.40.104` in the services file and `162.35.126.126` nowhere; both carry `ward(W?, 120000)`.  Installed afresh
on Alice only (`pm clear`, `adb uninstall`, `adb install -g`); Bob was not used, since the introduction has no
network path yet (see Task 10b's report).  The browser: Playwright's Chromium (the Playwright MCP), at
`http://127.0.0.1:8090/?new`, served by `python3 -I -m http.server 8090 --bind 127.0.0.1`.

Keys: Alice `1f1a49749a3fc31783582eaea081d2722702accd1b911daa78cf29a93ce00575`, the browser
`0a35547c35cc6abd3ee84085e295a9aebea7e14a7337bbb043546f31d632f7a9` (the smaller).

- **Start.**  The browser reached the server over its WebSocket (`[headless] over WebSockets to its rendezvous
  servers`, `Peer updated: bbae7bb3... via wan` every 10 s) and told its agent `browser`.  Alice's app started, but
  logged at 21:51:16 `[rendezvous] Skipping declared for bbae7bb3... — no usable IPv4 route`.
- **Pairing 1, PASS.**  The browser's My code: "This browser's code, for your phone to scan",
  `gna1:{"k":"0a35547c…f7a9"}`, "Copy the code", "No guardian yet", "Scan the phone's code", "Paste the phone's code".
- **Pairing 2 and 3, PASS.**  Alice's My code: "My code, for a browser to scan", `gna1:{"k":"1f1a4974…0575"}`,
  "Scan a browser's code", "Paste a browser's code".  Paste a browser's code, the dialog "Paste their code", the
  browser's code typed by `adb shell input text`, Use; the dialog "Make this browser my ward" with the browser's key,
  Cancel / Yes; Yes at 21:53:01.  Alice's My code then read "My code, for this browser to scan" and
  `gna1:{"k":"1f1a4974…0575","c":"{\"u\":\"BMAN\",…}"}` (1091 characters), and "Show this code to the browser, then
  scan or paste its next code."  Her card's candidates were loopback only (`127.0.0.1`, `::1`), no Wi-Fi host and no
  server-reflexive candidate.
- **Pairing 2, the browser's side, PASS.**  Paste the phone's code, Alice's code typed by Playwright, Use (a first
  Use, 21:53:2x, read "That is not a phone's code."; the dialog's text field read back whole the second time, and
  the second Use took it: the first fill did not reach the field, a driver matter).  At 21:53:55 the browser read
  "This browser's next code, for your phone to scan, to finish",
  `gna1:{"k":"0a35547c…f7a9","c":"{\"u\":\"YeM0\",…}"}`, its card naming a `.local` host candidate and the
  server-reflexive `91.1.94.90:51301`, and "Guardian: 1f1a4974…0575"; its console `AGENT > guardian(1f1a4974…)` and
  two `[headless] Queued message … for 1f1a4974…`.
- **Pairing 4 of GNA's exchange, the phone's side, PASS as a hand-off.**  Alice: Paste a browser's code, the browser's
  next code typed, Use at 21:54:43.  The screen read "Connecting to the browser."; logcat: `Changing
  IceConnectionState new => checking` at 21:54:42.
- **Pairing 6: no connection.  BLOCKED.**  At 21:54:58 Alice's logcat: `Changing IceConnectionState checking =>
  failed`, `onConnectionChangeFAILED`.  The browser's two messages stayed queued.  Alice's Home shows the request
  menu and no notice.  No vouch was signed.

**Why: the phones were off the network.**  Read-only, at 21:55: Alice `ip -4 addr` shows only `127.0.0.1`, and
`dumpsys wifi`: `mWifiInfo SSID: <unknown ssid> … IP: null … Supplicant state: DISCONNECTED`, its last record a
`NETWORK_DISCONNECTION_EVENT` from "Infinite Power" at 23:16:57 phone time (21:16:57 UTC), before this run.  Bob the
same (`IP: null`, `DISCONNECTED`).  So Alice's card had no address the browser could reach, and Alice had no session
with the server either.  The phones' networks were not changed (Dan's rule).

| Step | Verdict |
|---|---|
| 1, pairing: the codes carry the cards, each side hands the card to its layer | PASS on screen (the phone's ICE checks began) |
| 1, pairing: the browser and Alice connect, Alice signs a vouch, the browser is told | NOT JUDGED: the phones had no network |
| 1, the rest; 2 to 6 | NOT RUN |

Left: Grassapp running on Alice with the browser as her ward (`ward(W, 120000)`); Bob untouched since the run above.
To rerun: the phones back on the Wi-Fi, then the same pairing within 2 minutes of the phone's card (GNA's card
lifetime).

## Rerun after the pairing fix's round 1, the phones back on the Wi-Fi

**2026-12-17, 22:17 to 22:21 UTC: pairing only.  The codes and the hand-offs passed again, but ICE failed: the
browser and the phones were on two networks, and no path between them was found.  Not a pass, and not shown to be a
fault in the fix: BLOCKED on the bench's networks.**

Build: from `c6b7feba1` (the fix and its round 1: the phone shows no code before it has read a browser's), with the
same two local changes, restored afterwards (sha256 as before them).  APK sha256
`aa6b0eb91def18caef91306941a09ea89e17ec49f0d74a6064c65283cf8255a3`.  In both bundles the services file names
`136.108.40.104`, `162.35.126.126` appears nowhere, and `home.glp` carries `ward(W?, 120000)`.  Installed afresh on
Alice only.  The browser: Playwright's Chromium at `http://127.0.0.1:8090/?as=r2`.  A first try, `?new`, did not
start: "Could not start: Bad state: grassroots.queue holds the queue of 0a35547c…, not of b752569e…".  The profile
kept the previous person's queue, and `?new` forgets it only after the layer has opened it.  That fault predates
this fix and is reported, not fixed.

Networks, read-only.  Alice `172.20.10.9` and Bob `172.20.10.10`, both on "Infinite Power" (`dumpsys wifi`).  The Mac
on `192.150.0.237` (en0) and `192.150.0.223` (en1), not associated with any Wi-Fi.  In p3 and in the run of
2026-12-17 20:33, the Mac was on the phones' Wi-Fi.

Keys: Alice `0154666346f63f6a8ebbdf9ca5a62e7e1744aed38a49cd6574809e25ae1a7512`, the smaller this time; the browser
`6c210f98b4d82245eb48abd559c91bf68cd3e73ecac9b4d935396ec0d6b30dcb`.

- **Start.**  Alice: `[rendezvous] Session established (bbae7bb3..., declared)` at 22:17:17, then the server
  reflected her address.  The browser reached the server over its WebSocket.
- **Alice's My code before any code is read, PASS (round 1):** "Scan or paste the browser's code.  This phone then
  shows its own code, for the browser.", "Scan a browser's code", "Paste a browser's code".  No QR code and no key.
- **Pairing 1, PASS.**  The browser's My code: "This browser's code, for your phone to scan",
  `gna1:{"k":"6c210f98…0dcb"}`, "No guardian yet".
- **Pairing 2 and 3, PASS.**  Alice: Paste a browser's code, the code typed, Use; "Make this browser my ward" with
  the browser's key; Yes at 22:18:59.
  - Alice: "My code, for this browser to scan", `gna1:{"k":"01546663…7512","c":…}` (2346 characters).  Her card
    names her Wi-Fi address `172.20.10.9:36702` and the server-reflexive `176.0.70.136:48466`.
  - Her logcat at 22:18:58: `6c210f98... is not reachable over any underlay; holding the message until it is`, and two
    `Queued message … for 6c210f98`: she, the smaller key, made the channel.
- **The browser's side, PASS.**  Paste the phone's code; Playwright's first fill again did not reach the field, and
  the second did (2346 characters).  Use.
  - The browser: "This browser's next code, for your phone to scan, to finish", its card naming a `.local` host and
    the server-reflexive `91.1.94.90:50248`, and "Guardian: 01546663…7512".
  - Its console: `AGENT > guardian(01546663…)`.
- **Alice takes the browser's next code, PASS as a hand-off.**  Paste a browser's code, typed, Use at 22:20:09.
  "Connecting to the browser."  Logcat at 22:20:08: `Changing IceConnectionState new => checking`.
- **The connection: FAIL on the bench.**  At 22:20:23: `IceConnectionState checking => failed`,
  `onConnectionChangeFAILED`.  Alice's two messages stay queued, and her Home shows only the request menu.  No vouch.

| Step | Verdict |
|---|---|
| 1, pairing: no phone code before a scan; codes with cards; each side hands its card to its layer | PASS |
| 1, pairing: the browser and Alice connect, Alice signs a vouch, the browser is told | NOT JUDGED: ICE found no path between the Mac's network and the phones' Wi-Fi |
| 1, the rest; 2 to 6 | NOT RUN |

Why, as far as can be read: the two sides are on two networks.  Their only candidates for each other are the
server-reflexive ones, `91.1.94.90` and `176.0.70.136`.  The second is the phones' hotspot uplink.  There is no TURN,
by GNA's design.  UNVERIFIED: the NAT types.  To rerun: put the Mac on "Infinite Power", as in p3 and the first run
(a change to the Mac's network, Dan's to make), or open the browser on a machine on that Wi-Fi.

Left: Grassapp on Alice with the browser `6c210f98…` as her ward (120000).  Bob untouched.

## Pairing over a message, and befriending a browser by link or QR code (Task 10c)

**2026-12-18, about 10:30 to 11:20 CET: not run.  BLOCKED on the bench: Alice's phone was not attached, Bob's phone
was off any Wi-Fi, and the Mac was not on "Infinite Power".  Nothing was changed on either phone or on the Mac.**

What was to be run: (a) the pairing, its channel made once Knowledge:2's request has come over the session the
pairing's cards make, and the vouch signed (commit `b835bbc4e`); and (b) a browser befriended by an invitation link,
shown and scanned as a QR code or pasted under My code, on the phone and in the browser, both ways, Bob seeing the
browser's mark "browser, unverified, nobody vouches for her", and a message each way (commits `73daf37d6` and `476c1b58e`).

What was seen, read-only:
- `adb devices -l`: Bob `56261FDCH00B50` only.  Alice `55281FDCH002QK` was not listed.
- Bob: `dumpsys wifi`, `mWifiInfo SSID: <unknown ssid>, ... Supplicant state: DISCONNECTED`.
- The Mac: `192.150.0.223` (en1) and `192.150.0.237` (en0), en1 "not associated with an AirPort network".  The
  dispatch expected en1 on "Infinite Power" at `172.20.10.3`.

To run: both phones attached and on one Wi-Fi with the Mac (Dan's to set; the rules forbid changing a phone's or
the Mac's network).  Then build the APK and the web app from the commits above, services.json set to Dan's VM only.
