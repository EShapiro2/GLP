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

## Device run after Task 10c (2026-12-18)

**2026-12-18, 13:38 to 14:30 UTC.  Steps 1 to 4 PASS.  Step 5 FAIL: the person's home offers no act to retire a
ward, so "Retire the ward" cannot be done from either screen.  The run stopped there (a failure stops the run), so
steps 6, 7 and 8 were not run.  One more fault, found off the script in step 3: an empty Artefact field aborts a
body kernel and the browser's home serves no request after it.**

Bench, read-only, and watched every 10 s from 14:13: Alice `55281FDCH002QK` at `172.20.10.9` and Bob
`56261FDCH00B50` at `172.20.10.10`, both on "Infinite Power"; the Mac's en1 at `172.20.10.3`.  Server: Dan's VM
only, `136.108.40.104:9516`, key `bbae7bb3…eabc`.  Nothing was changed on the phones' or the Mac's networks.

Build, from `4841a7a6f`, under the Flutter lock (13:38:15 to 13:43:33; 11 GB free).  Two local changes, both
restored afterwards, checked by `shasum -c`: `programs/social/graph/core/services.json` naming the VM only, and the
test lifetime `ward(W?, 120000)` in place of 3600000 in `home.vglp` and `home.glp`.  `flutter clean`, the asset step,
`flutter build apk --profile -t lib/main_superapp.dart` (APK sha256
`a7f7ce2a116cd68dcf377e30209354889f2cbf25ceaccd5a903a24a10e3b0866`) and `flutter build web --wasm
--pwa-strategy=none -t lib/main_web.dart`, both exit 0.  In both bundles the services file names `136.108.40.104`
only, `162.35.126.126` appears nowhere, and `ward(W?, 120000)` is there; the two asset trees are identical.  The
files Flutter rewrote (`analysis_options.yaml`, `android/gradle.properties`, `GeneratedPluginRegistrant.swift`) were
put back.  Installed afresh on both phones (`install -g`).  The browser: Playwright's Chromium 159, the web build
served from the Mac at `http://127.0.0.1:8090/?new`.  The gitignored `glp_multiagent/assets/glp/` still holds the
test build's services file and lifetime.

Three runs, each from fresh installs and a new browser person:
- **Run 1**, 13:50 to 14:06.  Alice `a458d469…`, Bob `32b8537f…`, the browser `c2dbdc5d…`.  Steps 1 and 2 passed,
  and a link test (below).  Step 3 stopped on the fault below.
- **Run 2**, about 14:08 to 14:12.  Alice `8d4ba73b…`, the browser `d12c931c…`.  The pairing connected at 14:09:58
  over IPv6.  Then Alice's phone joined another Wi-Fi by itself ("Villa Bernadotte", 14:10:08, back at 14:11:43),
  the session failed at 14:10:25 and was not remade.  Abandoned; not judged.
- **Run 3**, 14:13 to 14:30, the run below.  Alice
  `f49953276f18572a6fdbf9d40a9e36727fde395ee064d3725b4ef79f4f244b63`, Bob
  `3f912a05e4d586fff328da1e4a98bef6973d2f0e266780ebea0dc15671aebef6`, the browser
  `583b5de1655e490ff029c3b5095eee4bc16e3716562f39167b75eb1d3610a144`.

How it was driven: phones by `adb shell input` and `uiautomator dump`, the browser by Playwright; codes were pasted
as text, no camera.  Gboard turns "rport" into "report" when adb types a code, so codes were typed around that word.

### Step 1: pairing, vouch, Bob refuses before he knows Alice

- **Pairing, PASS (runs 1 and 3).**  Run 3: Alice pasted the browser's `gna1:{"k":…}` code, "Make this browser my
  ward", Yes at 14:15:19; the browser pasted Alice's code, Use at 14:15:36; Alice pasted the browser's next code, Use
  at 14:16:11; ICE connected at 14:16:11.  Run 1 the same, 13:52:01 to 13:53:12: the pair was Alice's
  `172.20.10.9` host and the Mac's `172.20.10.3`; Noise completed at 13:53:13.
- **The vouch, PASS.**  Alice's thread: "Unattested / Key 583b…, browser, vouched for by f499…, unverified /
  Voucher / Vouched / Key f499…" (shown twice), then "Known / Key 583b…, browser, vouched for by f499…,
  unverified".  The browser's My code: "Guardian: f499…".  The renewals settled in the browser every 40 s.
- **Bob before he knows Alice (run 1 only): not the case the spec names.**  Bob made an invitation link, the browser
  pasted it at 13:55:11, and a session formed at 13:55:18.  Bob's screen: "C2db…, browser, unverified, nobody vouches
  for her, wishes that you know each other." (yes/no).  So the browser cold-called by link, and Bob was told it as
  unvouched, though Alice vouched for it.  Bob answered no; the browser showed "Rejected".  The operating system's
  refusal of a vouch from a guardian Bob does not know was not exercised.

### Step 2: introduction, then befriending with the guardian's consent

- **Alice and Bob befriend, PASS.**  Open place on both, Bob's Nearby card, Befriend at 14:17:43, Alice Yes at
  14:17:54, "Connected".
- **Introduction, PASS.**  Alice's card "Ward introduction", Introduce at 14:18:07.  Bob: "F499… introduces her
  browser 583b…", yes at 14:18:20.  The browser: "F499… asks to introduce 3f91… to you.", yes at 14:18:29.  Bob's
  thread: "Unattested / 583b…, browser, vouched for by f499…, unverified / Voucher / Vouched / f499", then "Known
  …".  The browser: "Known 3f912a05…".
- **Befriending, PASS.**  Bob's Befriend on the browser's card at 14:18:59.  Alice: "3f912a05… asks that he and your
  browser 583b… befriend" (yes/no); the browser had no prompt (14:19:12).  Alice yes at 14:19:16; then the browser:
  "From Friend 3f912a05… Decision" (Yes/No), Yes at 14:19:23.  Both "Connected"; Bob's reads "Connected / Key 583b…,
  browser, vouched for by f499…, unverified".
- Run 1 passed the same way (13:59:07 to 14:00:26).

### Step 3: a mini-app with warranty `any`, and the attested-only control

- **`any`, PASS.**  Bob and the browser each trusted the compiler key
  `6d98614652b47a5962a1841c1998943f89308b35a06d85c37abf98dd43c68979` and used "Install any", App name `ping`,
  Artefact `pingapp.glpw` (the browser's ping tab at 14:20:45).  Bob: Invite, `ping`, Friend 583b…, Send at
  14:21:29.  The browser: "3f912a05… invites you to join her in a program." yes at 14:21:44.  The browser's console:
  `output([opened(3f912a05…), greeted(3f912a05…)])`; its ping tab lists 3f912a05…; Bob's ping tab lists 583b5de1…
  twice.
- **Attested-only control, PASS.**  Bob: "Install", App name `pinga`, Artefact `pingapp.glpw` (a pinga tab
  appeared); Invite, `pinga`, Friend 583b…, Send at 14:23:34.  Bob's card: "Not available / Mini app / pinga …
  pinga is not available with 583b5de1…, browser, vouched for by F49953276f…, unverified: it needs attested peers /
  Dismiss".  The browser received no invitation to pinga.

### Step 4: Alice's app stopped, the vouch lapses

- **PASS.**  `am force-stop com.eshapiro.grassapp` on Alice at 14:24:03 (the phone stayed on).  The last renewal
  settled in the browser at about 14:23:32.6, so the vouch ran to 14:25:32.6.  Bob sent to the browser twice at
  14:25:32.6, and his screen, read every 12 s, showed by 14:25:38 "Vouch ended / Key 583b…, browser, unverified,
  nobody vouches for her".  Within 2 minutes of the stop: 1 min 35 s.
- Grassapp restarted on Alice at 14:27:20.  Her key was the same (Bob's logcat recognized f4995327's presence), but
  she no longer knew Bob: `Noise IK message 1 from 3f912a05 refused by the trust level`, and no ward.  By reading,
  the agent's state is saved only when the app goes to the background (`glp_multiagent/lib/main_superapp.dart`,
  the listener at about line 270), and the force-stop came with the app in front, so what she did since the install
  was lost.  This is as the code says; whether a test of step 4 should first send the app to the background is for
  the spec's owner.

### Step 5: Retire the ward: FAIL

The person cannot retire a ward.  The agent takes `msg(person, Id, unward(W))`
(`programs/social/graph/core/agent.glp:397`), and `graph/self.glp:113` types it, but the home program, which draws
the person's requests, has no request that sends it.  Alice's Home offers: Trust, Install, Install any, Invite, Open
place, Close place, Invite link, Open link, List, List unlisted, Unlist, Acquaint, Make this browser my ward.

- **Failing goal:** the person's act Retire, `msg(person, Id, unward(W))`, for the ward W; no screen can make it.
- **Type and procedure declarations:** `programs/social/graph/core/home.vglp:130`, `Request ::= trust(CompilerKey) ;
  install(AppName, Artefact) ; install_any(AppName, Artefact) ; invite(AppName, Friend) ; open_place ; close_place ;
  invite_link ; open_link(Link) ; list(Email, Name) ; list_unlisted(Email, Name) ; unlist ; acquaint(Person) ;
  make_this_browser_my_ward(Browser).`  `procedure serve(Stream(Request)?, Key?, List(Key)?, List(Mark)?,
  AgentToUserStream?, Stream(UserInMsg), Stream(Opened)).` (`home.vglp:812`).
- **Suspected clause(s):** `home.vglp`'s `Request` type and its `serve/7` clauses: no `unward` alternative and no
  clause sending `unward(W)` to the agent (`grep -c unward` gives 0 in `home.vglp` and `home.glp`).  The spec's
  device step 5 needs it.

Steps 6, 7 and 8: NOT RUN, the run having stopped at step 5.

### Fault found in step 3 of run 1: an empty Artefact

In run 1 Playwright's fill left the browser's Artefact field empty, and the form sent `install_any(ping, )` at
14:04:37.  The console:
`[ABORT] _load_file/2:  is not resolved within the calling module's directory: a name is relative to it, has no
absolute form, and does not leave it`, then `ERROR: Body kernel _load_file/2 aborted`.  After it the browser's home
answered nothing: a correct `install_any(ping, pingapp.glpw)` at 14:05:49 gave no ping tab, while the vouch renewals
went on.  A fresh browser person, given the correct request, installed ping and opened it.

- **Failing goal:** `load_file("", C)`, from `serve([install_any(ping, "") | Reqs], Id, Cd, Mk, Outs, Cmds, Os)`.
- **Type and procedure declarations:** `procedure load_file(String?, Content).` with
  `load_file(N, C?) :- ground(N?) | '_load_file'(N?, C).` (`programs/self.glp:1085`); `procedure
  install_act(Content?, Constant?, Participants?, Key?, List(Key)?, List(Mark)?, Stream(Request)?,
  AgentToUserStream?, Stream(UserInMsg), Stream(Opened)).` (`home.vglp:1041`); `serve/7` as above.
- **Suspected clause(s):** `home.vglp:948-955`, the `install` and `install_any` clauses of `serve/7`: `load_file(Name?,
  C), install_act(C?, …, Reqs?, …)`.  The kernel aborts on the empty name
  (`glp_runtime/lib/runtime/body_kernels.dart:1355`), C is never bound, and `install_act`, which carries the rest
  of the request stream, waits on C for good.  UNVERIFIED on the device: whether the abort ends the agent's run or
  only leaves `install_act` waiting.

### Other observations

- Run 1: after Bob refused the link, his "Befriend intro ward" notice for the same browser still read "nobody vouches
  for her"; in run 3, with no refused link, it did not.
- Bob, after befriending the browser, was offered an "Introduction" card for f499… and 583b…: introducing the
  browser to its own guardian.
- Under My code, "Paste an invitation" opens a dialog titled "Paste their code" with the hint `gna1:{...}`, the
  browser-code hint, though it takes an invitation link.
- "Unattested … vouched for by …" is shown twice on Alice when the pairing completes.

| Step | Verdict |
|---|---|
| 1, pairing and the vouch | PASS (runs 1 and 3) |
| 1, Bob refuses a vouched browser before he knows Alice | NOT EXERCISED: by link the browser came as unvouched, and Bob was asked |
| 2, introduction and befriending with the guardian's consent | PASS |
| 3, a mini-app with warranty `any`; attested-only refused | PASS |
| 4, Alice's app stopped: Bob drops the browser at expiry | PASS (1 min 35 s after the stop) |
| 5, Retire the ward | FAIL: no Retire act in the person's home |
| 6, befriending a new browser by invitation link | NOT RUN |
| 7, an unvouched browser by a pasted link | NOT RUN |
| 8, an unvouched browser by the QR path | NOT RUN |
| Off script: an empty Artefact | FAIL: the browser's home serves nothing after it |

Left: Grassapp on both phones from this build (the 120000 test lifetime, the VM only); Alice restarted with her key
and no friends or wards; Bob with the browser 583b… as a friend, its vouch ended.  Nothing served on the Mac.

## Device run after the Retire act (2026-12-18, MoHo)

**2026-12-18, 16:02 to 16:28 UTC, from `32312c1ee` (the guardian's "Retire ward" card).  Steps 1 and 2 (setup)
PASS; step 5 PASS: Bob dropped the browser 2 s after Alice retired it, 86 s before its vouch would have lapsed; steps
6, 7 and 8 PASS.  Steps 3 and 4 were not repeated (passed in the run above).  For step 8, the QR images were
decoded on the Mac; no camera scan was exercised.**

Bench, read-only: Dan moved both phones and the Mac to the Wi-Fi "MoHo" himself.  Alice `55281FDCH002QK` at
`192.150.0.245`, Bob `56261FDCH00B50` at `192.150.0.244`, the Mac's en1 at `192.150.0.223`; checked every 10 s from
16:07 to 16:28, always "MoHo" on both phones.  Server: Dan's VM only, `136.108.40.104:9516`.  Nothing was changed on
the phones' or the Mac's networks or Bluetooth.

Build, under the Flutter lock (16:02:30 to 16:06:39; 6.3 GB free).  The same two local changes as before, restored
afterwards and checked by `shasum -c`: `services.json` naming the VM only, and `ward(W?, 120000)` in `home.vglp` and
`home.glp`.  No `GLP_DEBUGLOG`.  `flutter clean`, the default `sync_glp_assets.sh`, `flutter build apk --profile -t
lib/main_superapp.dart` (APK sha256 `66c4aa9d04beef96a971671480a2a380bf5b7972607cc02e262bf03d34760b5b`) and `flutter
build web --wasm --pwa-strategy=none -t lib/main_web.dart`, both exit 0.  The bundles' `build.txt` reads
`32312c1eed75f3f203e3e230924cab8e6c43d6ca-dirty` (the two local changes); its services file names `136.108.40.104`
only; `162.35.126.126` appears nowhere; `home.glp` carries `ward(W?, 120000)` and the card `retire_ward`; the APK's
and the web build's asset trees are identical.  The files Flutter rewrote were put back.  Both phones: the other
branch's Grassapp uninstalled, this APK installed (`install -g`).  The browser: Playwright's Chromium, the web build
served from the Mac on `127.0.0.1:8090` (steps 1 to 6) and `127.0.0.1:8091` (fresh profiles, steps 7 and 8).

Keys: Alice `4674e85332a30ce14c5be4f43c4b3dcaeafc88b347e183ae93dc6e870a340317`, Bob
`0acfa21e5c2170d5ee7d838e561f04f9c33afec3beada03cf65b6d45cf6bb998`, the browser W
`861ec5bc3451c3fd194078e41bec0bb045db946f827b4f08a7259d49ef4815b6`.

### Steps 1 and 2, as setup: PASS

- Pairing: Alice pasted W's code, "Make this browser my ward", Yes at 16:09:42; the browser pasted Alice's code, Use
  at 16:09:59; Alice pasted the browser's next code, Use at 16:11:03; ICE connected at 16:11:03.  Alice's thread:
  "Unattested / 861e…, browser, vouched for by 4674…, unverified / Voucher / Vouched" (twice), then "Known".
- The new card on Alice, at the top of her cards: "Ward retirement / Ward / 861ec5bc… / Retire your browser
  861ec5bc… / Retire ward".
- Alice and Bob: Open place on both, Alice's Befriend at 16:12:30, Bob's Yes at 16:12:49.  Ward introduction,
  Introduce at 16:13:08; Bob: "4674… introduces her browser 861e…", yes at 16:13:24; the browser: "4674… asks to
  introduce 0acf… to you.", yes at 16:13:34.  Bob's Befriend on W's card at 16:13:55; Alice: "0acf… asks that he
  and your browser 861e… befriend", and the browser had no prompt at 16:14:08; Alice yes at 16:14:11; the browser
  "From Friend 0acf… Decision", Yes at 16:14:21.  Bob: "Connected / Key 861e…, browser, vouched for by 4674…,
  unverified".

### Step 5: Retire the ward: PASS

- Alice tapped "Retire ward" at 16:14:56.1.  Her logcat: at 16:14:56.245 `Sending via BLE to 0acfa21e...` and at
  16:14:56.250 `Sending via WAN to 861ec5bc...`.  The card left her screen.
- Bob, at 16:14:58.2, sent to Alice and twice to the browser; his screen at 16:15:01, the first read after the tap:
  "Vouch ended / Key 861ec5bc…, browser, unverified, nobody vouches for her".  It stayed so through 16:16:02 (read
  every 5 s).
- The vouch's last renewal settled in the browser at 16:14:24.7, so it would have lapsed at 16:16:24.7: Bob dropped
  the browser about 86 s before expiry, "at once".
- The browser showed no notice of the retirement (as ruled for Task 5: the browser makes no change on unvouch).

### Step 6: the browser's site data cleared, a new person, Bob redeems its link: PASS

- The browser's site data for `http://127.0.0.1:8090` cleared through the DevTools protocol
  (`Storage.clearDataForOrigin`, all types), then the page reloaded without `?new` at 16:16:30.  My code: a new key
  `9bdf6db66a0d94a8e3f6b5f26808617970ff053cf19e27fa2327655a7ad4e070`, "No guardian yet".
- The browser: "Make an invitation link", a link `https://peoplesweb.org/i#209bdf6d…` of 681 characters, naming the
  VM's address.  Bob: My code, "Paste an invitation" (the dialog "Paste their code", hint `gna1:{...}`), the link
  typed and checked equal, Use at 16:17:42.  Bob's logcat: Noise over the WAN with 9bdf6db6 at 16:17:49,
  `[attest] 9bdf6db6 unattested: the peer's platform offers none`.
- The browser: "0acf… wishes that you know each other." (yes/no), yes at 16:18:34.  Bob's thread: "Unattested /
  9bdf…, browser, unverified, nobody vouches for her / Voucher / nobody", then "Known …, nobody vouches for her",
  and a card "Nearby / Friend / 9bdf… / Befriend".
- Bob's Befriend at 16:19:57; the browser: "From Friend 0acf… Decision", Yes at 16:20:07.  Bob: "Connected / Key
  9bdf…, browser, unverified, nobody vouches for her"; the browser: "Connected Key 0acf…".

### Step 7: a fresh browser profile, Bob's link pasted as text: PASS

- A new isolated Playwright context on `127.0.0.1:8091`: key
  `3d1b820aa5170dabfd8f72840b324dce51d7f741ec9627d54a5d41879f56bfa5`, "No guardian yet".  This is the direction
  opposite to step 6.
- Bob: "Make an invitation link", shown as a QR code and as text (681 characters).  The browser: "Paste an
  invitation" (the same dialog, hint `gna1:{...}`), the text pasted and checked equal, Use at 16:21:36.  The
  browser's console: `open_link(200acfa21e…)`, then `[attest] 0acfa21e attested: Application(…,
  com.eshapiro.grassapp, 1)`.
- Bob: "3d1b…, browser, unverified, nobody vouches for her, wishes that you know each other." (yes/no), yes at
  16:22:58; his thread: "Unattested / 3d1b…, browser, unverified, nobody vouches for her / Voucher / nobody".  Then
  the card "Nearby / Friend / 3d1b… / Befriend": Bob's Befriend at 16:23:59, the browser's "From Friend 0acf…
  Decision" Yes at 16:24:08.  Bob: "Connected / Key 3d1b…, browser, unverified, nobody vouches for her"; the browser
  "Connected Key 0acf…".

### Step 8: the QR path without a camera: PASS as far as driven

- Exercised: decoding the QR images on the Mac (Core Image's `CIDetector`, a 10-line Swift script in the scratch
  directory, not committed).
  - Bob's invitation QR, from `adb exec-out screencap`: decoded to exactly the link shown under it (681 characters,
    equal).
  - A second fresh profile on `127.0.0.1:8091` (key `876e7885d5a5c13dcbf9385a4b7aa9ebc8cead29d5241c93ece8b4957b81cf2c`):
    "Make an invitation link"; a full-page Playwright screenshot held two QR codes, the browser's code
    (`gna1:{"k":"876e…"}`) and the invitation link, both decoded; the link equal to the text shown.
  - The decoded browser link typed into Bob's "Paste an invitation", checked equal, Use at 16:26:26.  The browser:
    "0acf… wishes that you know each other.", yes at 16:26:41.  Bob: "Unattested / 876e…, browser, unverified,
    nobody vouches for her / Voucher / nobody"; Befriend at 16:27:24; the browser Yes at 16:27:32; Bob: "Connected /
    Key 876e…, browser, unverified, nobody vouches for her".
- Not exercised: "Scan an invitation" on the phone or in the browser (the camera), and a QR code read from one
  screen by another device.

### Observations

- "Paste an invitation" opens the dialog "Paste their code" with the hint `gna1:{...}` on both the phone and the
  browser, though it takes an invitation link (as in the run above).
- Bob's card "Nearby / Friend / 4674… / Befriend" for Alice stayed on his screen after they were connected, and he
  was again offered an "Introduction" card for Alice and her own browser 861e….
- Alice's "Unattested … vouched for by 4674…" was shown twice at pairing (as in the run above).

| Step | Verdict |
|---|---|
| 1, pairing and the vouch (setup) | PASS |
| 2, introduction and befriending with the guardian's consent (setup) | PASS |
| 3, 4 | not repeated (PASS in the run above) |
| 5, Retire the ward: Bob drops the browser at once | PASS (2 s after the tap; 86 s before expiry) |
| 6, site data cleared, a new person, Bob redeems its link, "nobody vouches", befriend | PASS |
| 7, a fresh profile, Bob's link pasted as text in the browser | PASS |
| 8, the QR path: images decoded on the Mac, the browser's decoded link redeemed by Bob | PASS as far as driven; no camera scan |

Left: Grassapp from this build on both phones (the 120000 test lifetime, the VM only); Alice with no ward (retired)
and Bob as a friend; Bob friends with Alice and the browsers 9bdf…, 3d1b… and 876e…, and the retired 861e… marked
"Vouch ended".  Nothing served on the Mac.

## Device run after the Retire fix (2026-12-18, MoHo)

**2026-12-18, 17:57 to 18:12 UTC, from `68397228b`.  Setup PASS.  5a PASS: after Alice's app was saved, stopped
and reopened, the Retire card for W was on her screen 4 s after the reopen, before W reconnected (W never did).  5
NOT JUDGED for "at once": W's link to Bob had already closed at the vouch's expiry, because W was not reconnected to
Alice after her restart; the Retire itself went to Bob at once over Bluetooth.  5b PASS: W paired again, a new
Retire card.**

Bench, read-only: the Wi-Fi "MoHo", Alice `192.150.0.245`, Bob `192.150.0.244`, the Mac's en1 `192.150.0.223`;
checked every 10 s, always "MoHo".  Server: Dan's VM only, `136.108.40.104:9516`.  Nothing was changed on the
phones' or the Mac's networks or Bluetooth.

Build, under the Flutter lock (17:57:53 to 18:00:43; 4.4 GB free before, 4.3 GB after), reusing the build folder (no
`flutter clean`): the default `sync_glp_assets.sh`, `flutter build apk --profile -t lib/main_superapp.dart` (APK
sha256 `4c57adfd89f6b405a87cfa84d633f18fe37556629d4a13b9753188371670f4c6`) and `flutter build web --wasm
--pwa-strategy=none -t lib/main_web.dart`, both exit 0.  The same two local changes as before (`services.json` the
VM only; `ward(W?, 120000)`), restored and checked by `shasum -c`; no `GLP_DEBUGLOG`.  `build.txt`:
`68397228bf74c689d2adc1b825b01e305c0f4dca-dirty`; the services file names `136.108.40.104` only; `162.35.126.126`
nowhere; `home.glp` carries `ward(W?, 120000)` and `retire_ward`; the APK's and the web build's asset trees
identical.  Both phones: the previous Grassapp uninstalled, this APK installed (`install -g`).  The browser:
Playwright's Chromium at `http://127.0.0.1:8090/?new`.

Keys: Alice `e2dac261fdfa84d6cdb696294ebdff19aba0ca9e3c03a2291e22a26ef7008b6b`, Bob
`71f2560d4519d70f4300bba8ff766a9eb8de0a7350f131df0b20e5bf99a22ac2`, the browser W
`251e6354727d02568f8b5ef3f03585d4c8d8c8a25144f96d664721cf4f8354c1`.

### Setup: PASS

- Pairing: Alice's Yes at 18:03:11, the browser's Use at 18:03:27, Alice's Use at 18:04:08; ICE connected at
  18:04:08.  Alice's card: "Ward retirement / Ward / 251e… / Retire your browser 251e… / Retire ward".
- Alice and Bob: Open place on both, Alice's Befriend at 18:05:14, Bob's Yes at 18:05:27.  Ward introduction,
  Introduce at 18:05:44; Bob's yes at 18:05:58; the browser's yes at 18:06:07.  Bob's Befriend on W's card at
  18:06:29; Alice: "71f2… asks that he and your browser 251e… befriend"; no prompt in the browser at 18:06:45;
  Alice's yes at 18:06:45; the browser's Yes at 18:06:53.  Bob: "Connected / Key 251e…, browser, vouched for by
  e2da…, unverified"; the browser: "Connected Key 71f2…".

### 5a: Alice's app saved, stopped and reopened: PASS

- Alice: Home at 18:07:20.7 (the app to the background, where it saves its state); `am force-stop` at 18:07:25.9
  (no process left); Grassapp launched again at 18:07:29.4.
- Her screen, read every 4.5 s from 18:07:33.8 to 18:08:05: the card "Ward retirement / … / Retire your browser
  251e… / Retire ward" each time.
- W had not reconnected: at 18:07:34.1 her logcat reads `251e6354... is not reachable over any underlay; holding the
  message until it is` and queues a message for W, and again at 18:08:14 (the renewals).  She rejoined Bob over
  Bluetooth and the LAN by 18:08:00.  The browser's console shows no contact from Alice after 18:07:24.
- W did not reconnect to Alice afterwards either.  The last renewal to reach W was sent at 18:06:49.9, so at
  18:08:49.9 Bob closed W's link at expiry: his screen at 18:08:59, "Vouch ended / Key 251e…, browser, unverified,
  nobody vouches for her" (his logcat: two sends to W at 18:08:49.98).

### 5: Retire: NOT JUDGED for "Bob drops the browser at once"

- Alice tapped "Retire ward" at 18:09:22.5.  Her logcat: at 18:09:22.643 `Sending via BLE to 71f2560d...` (Bob),
  and the message for W queued (W unreachable).  Bob sent to Alice over BLE at 18:09:22.544, before; nothing from
  Bob to W after the tap.  The card left Alice's screen.
- Bob's W was already "Vouch ended" (at expiry, above), so whether he drops the browser at once on Retire could not
  be seen in this run.  The run with `32312c1ee` above saw it: 2 s after the tap.

### 5b: W paired again: PASS

- Alice: Paste a browser's code, W's code, "Make this browser my ward", Yes at 18:09:55; the browser (still showing
  its guardian) pasted Alice's new code, Use at 18:10:10; Alice's Use at 18:10:49; ICE connected at 18:10:49.
- Alice's screen at 18:11:17: a new card "Ward retirement / Ward / 251e… / Retire your browser 251e… / Retire ward".
- Bob's link to W was not remade within 70 s (no line naming W in his logcat from 18:10:40 to 18:12:02; his screen
  still "Vouch ended").  Alice was offered no new Ward introduction card for W.

| Step | Verdict |
|---|---|
| Setup: pairing, introduction, befriending with Alice's consent | PASS |
| 5a: the Retire card after a saved stop and reopen, before W reconnects | PASS (shown 4 s after the reopen; W never reconnected) |
| 5: Retire: Bob drops the browser at once | NOT JUDGED (Bob had already dropped W at expiry); Alice's Retire reached Bob at once |
| 5b: W paired again: a new Retire card | PASS |

Left: Grassapp from this build on both phones (the 120000 test lifetime, the VM only); Alice with W her ward again,
connected to it; Bob friends with Alice and with W, W marked "Vouch ended".  Nothing served on the Mac.

## Device run after reconnection (2026-12-19)

**2026-12-19, 00:25 to 01:03 UTC, from `626ac5504` (A3: the browser re-signals its lost WebRTC path through the
rendezvous server's layer; B1: a fresh vouch makes the browser remake its links to those it met through its
guardian), the VM redeployed from the same commit.  Setup PASS.  R1 PASS: Alice's app saved, stopped and reopened;
the browser rang, Alice's phone answered, and the link was back 26.6 s after the reopen, with no re-pairing.  R2:
after a reload the browser's links to Alice and to Bob came back in about 19.5 s, but its agent started afresh, and
Bob dropped it at the vouch's expiry.  R3 PASS (with a second browser W2, since the reloaded W had forgotten Bob):
after expiry and Alice's reopen, Alice–W2 was back in 13.0 s and W2 remade its channel to Bob, vouch first; Bob's
screen showed W2 vouched again.  Step 5 PASS: Bob dropped W2 at once on Retire.  Step 9 PASS: a third browser W3,
by Bob's link, was introduced through Alice's card "… asks to meet ….  Introduce it?" and befriended.**

Bench, read-only: the Wi-Fi "MoHo", Alice `55281FDCH002QK` at `192.150.0.245`, Bob `56261FDCH00B50` at
`192.150.0.244`, the Mac's en1 at `192.150.0.223`; both phones' SSID read every 10 s from 00:32:25 to 01:02:59,
always "MoHo".  Server: Dan's VM only, `136.108.40.104:9516`; its served bundle's `build.txt` read `626ac5504…` (no
`-dirty`) before the run.  Nothing was changed on the phones' or the Mac's networks or Bluetooth.

Build, under the Flutter lock (00:25:04 to 00:28:54, two quiet minutes first; 5.5 GB free before, 5.3 GB after), no
`flutter clean`: the default `sync_glp_assets.sh`, `flutter build apk --profile -t lib/main_superapp.dart` (APK sha256
`ba0c2b181c3aa2db144e752a4f63ae1131eab9985fd78cc67d06b332f4e0282b`) and `flutter build web --wasm --pwa-strategy=none
-t lib/main_web.dart`, all exit 0.  The same two local changes as before (`services.json` naming the VM only;
`ward(W?, 120000)` in `home.vglp` and `home.glp`), restored and checked by `shasum -c`, with the files Flutter rewrote;
no `GLP_DEBUGLOG`.  `build.txt`: `626ac5504d3036b0f1fa404c09e2d36996ef5f34-dirty`; the services file names
`136.108.40.104` only; `162.35.126.126` appears nowhere; `ward(W?, 120000)` is in both bundles; the APK's and the web
build's asset trees are identical.  Fresh start on both phones (`pm clear`, `adb uninstall`, `adb install -g`).  The
browser: Playwright's Chromium, each browser a new isolated context (a fresh profile), the web build served from the
Mac by `python3 -I -m http.server 8090 --bind 127.0.0.1` and opened at `http://127.0.0.1:8090/`.  Nothing failed on an
old store.

Keys: Alice `00e40658d1e71d3663a20cc68feb6770c1e299054c7b10c02693d344a8edcde1` (the smallest), Bob
`675dda4b9850cf3787b57239678144d5be15722de18715c62f088f6a456fad33`, the browsers W
`f9cbfa42a0bcfb948237de6b24d8cfcf3a649a643a632751dfc869a2922dbea6`, W2
`d7095853048db51e4c2a49aeb06572f355a5e0fb5c30424bb1144ffdd0d3e48b` and W3
`16a2e59e146b14eb6150eb840c11925a1aba5ee87e7066513a18e3e2e92776a9`.

How it was driven: phones by `adb shell input` and `uiautomator dump`, the browsers by Playwright, codes pasted as
text (no camera).  The browser's console was read with the wall-clock time of each line.  Neither side logs a ring
or a card that succeeds: the ring is seen as the browser's "is not on the server" lines while the phone is down, and
the swap by the phone's ICE lines and the Noise handshake that follows.

### Setup: PASS

- Pairing W: Alice's "Make this browser my ward" Yes at 00:35:05; the browser's Use at 00:35:3x (its next code
  shown, "Guardian: 00e40658…", console `AGENT > guardian(00e40658…)`); Alice's Use at 00:36:56.6; ICE connected
  00:36:57.1, Noise 00:36:57.4.  Alice's card "Ward retirement / … / Retire your browser F9cbfa42… / Retire ward".
- Alice and Bob: Open place on both 00:37:38; Alice's Befriend 00:38:15; Bob's Yes 00:38:31.
- Ward introduction: Alice's Introduce 00:39:11; Bob: "00e40658… introduces her browser F9cbfa42…", yes 00:39:27;
  the browser: "00e40658… asks to introduce 675dda4b… to you.", yes at 00:39:38.  Bob's thread: "Unattested /
  f9cb…, browser, vouched for by 00e4…, unverified / Voucher / Vouched", then "Known".
- Befriending: Bob's Befriend on W's card 00:40:02; Alice: "675dda4b… asks that he and your browser F9cbfa42…
  befriend", yes 00:40:17; the browser "From Friend 675dda4b… Decision", Yes at 00:40:4x.  Bob: "Connected / Key
  f9cb…, browser, vouched for by 00e4…, unverified"; the browser "Connected Key 675dda4b…".
- Alice's renewals to W every 40 s (her logcat `Sending via WAN to f9cbfa42…` at 00:40:18, 00:40:58, 00:41:38).

### R1, A3: Alice's app saved, stopped and reopened: PASS

- Alice: Home at 00:41:47.3 (saved), `am force-stop` at 00:41:52.6 (no process left), Grassapp launched at
  00:41:56.1.  Her session with the server at 00:42:01.4.
- At 00:42:18.1 her renewal for W was queued (`f9cbfa42... is not reachable over any underlay`).  At 00:42:22.5
  (the browser's tick after its WebRTC path to her failed) her logcat: `IceConnectionState new => checking`,
  `checking => connected` at 00:42:22.66, `Noise handshake complete … with f9cbfa42` at 00:42:22.81, `[queue] Sent
  queued message e71e1597… to f9cbfa42 (0 remaining)` at 00:42:23.29.  The browser: `Peer updated: 00e40658... via
  wan` at 00:42:22.51, `[headless][attest] 00e40658 attested` at 00:42:22.85, two `settled` at 00:42:23.
- **Reopen to link open: 26.6 s.**  No pairing step was repeated; Alice's screen kept W's Retire card.
- Her renewals went on (00:42:58, 00:43:38, 00:44:18).  The last renewal before the stop was 00:41:38, so W's vouch
  at Bob would have lapsed at 00:43:38; at 00:44:30 Bob's screen still read "Connected / Key f9cb…, browser, vouched
  for by 00e4…, unverified", with no "Vouch ended".

### R2, A3: the browser reloaded (no site data cleared): links back, agent state lost

- W's page reloaded at 00:44:50.5.  Both phones logged `IceConnectionState connected => disconnected` at 00:44:51.
- The page started again under the same key (`[headless] over WebSockets to its rendezvous servers (f9cbfa42…)`),
  and its agent as at a first start: `AGENT > superapp(f9cbfa42…, [], [rendezvous(bbae7bb3…, 136.108.40.104:9516)])`,
  then `AGENT > browser` and `AGENT > guardian(00e40658…)` from the kept guardian.  No `PAGE left: saving` line was
  seen.
- **Bob:** ICE `checking => connected` at 00:45:09.78, Noise with f9cbfa42 at 00:45:09.85: **19.3 s** after the
  reload.  **Alice:** ICE connected at 00:45:10.03, Noise at 00:45:10.48, her queued renewal sent at 00:45:10.94:
  **19.6 s**.  No re-pairing.
- W's Home after the reload: the request menu only, with no notices and no cards (before the reload it showed
  "Known 00e40658…", the introduction and "Connected Key 675dda4b…").
- Bob's screen at 00:47:13: "Vouch ended / Key f9cb…, browser, unverified, nobody vouches for her"; Bob's logcat sent
  to W at 00:46:18.18, the expiry of the last vouch W forwarded before the reload (Alice's renewal of 00:44:18).
  Alice kept sending her renewals to W over the restored link (00:45:38, 00:46:18, 00:46:58), yet Bob closed W's
  channel at the old vouch's expiry, so no newer vouch reached his operating system; W's console shows no `settled`
  line after 00:45:10, where before the reload two came with each renewal.
- So the layer's links came back, while the browser's agent did not keep its friends or what it knew; the "direct"
  question in the B1 review did not arise, since the agent knew no peer at all.

| R2 | Observed |
|---|---|
| W comes back to Alice without re-pairing | yes, at the layer, 19.6 s; Alice's renewals sent on it |
| W's link to Bob | back at the layer, 19.3 s; Bob dropped W at the vouch's expiry, 88 s after the reload |
| W's agent | started afresh (first-start act); its Home empty |

### R3, B1: after expiry, Alice reopened: PASS (with W2)

The reloaded W no longer knew Bob, so R3 was run with a second browser, W2, in a new isolated context.

- Setup for W2, PASS: Alice's Yes at 00:48:56, the browser's Use at 00:49:11.9, Alice's Use at 00:49:44.6, ICE
  connected 00:49:45.1.  Alice's Introduce 00:50:11; Bob's yes 00:50:39; W2's yes 00:50:43.7.  Bob's Befriend
  00:51:05; Alice's yes 00:51:25; W2's Yes 00:51:26.9.  Bob: "Connected / Key d709…, browser, vouched for by 00e4…,
  unverified".
- Alice: Home at 00:51:44.4, `am force-stop` at 00:51:49.6.  Her last renewal to W2 at 00:51:06.0.
- W2, while Alice was stopped: `[headless][resignal] 00e40658 is not on the server; rung again at the next tick`
  every 10 s from 00:52:21.5 to 00:53:21.5.
- **Bob drops W2 at expiry:** his logcat sends to W2 at 00:53:06.0 (00:51:06.0 + 120 s); his screen at 00:53:10:
  "Vouch ended / Key d709…, browser, unverified, nobody vouches for her".  Bob's WebRTC session with W2 stayed up
  (`Peer updated: d7095853... via wan` every 10 s throughout).
- Alice's Grassapp launched at 00:53:23.6; her session with the server at 00:53:28.9; ICE to W2 connected at
  00:53:36.58, Noise at 00:53:36.68 (**13.0 s** after the reopen); her fresh vouch, queued at 00:53:28.8, sent at
  00:53:37.12.  The browser: `[headless][attest] 00e40658 attested` 00:53:36.74, three `settled` at 00:53:36.8.
- **W2 remakes its channel to Bob, vouch first:** Bob's logcat sends to W2 at 00:53:37.10 and 00:53:37.11 (13.5 s
  after the reopen); his thread then reads "Unattested / d709…, browser, vouched for by 00e4…, unverified / Voucher /
  Vouched", then "Known / Key d709…, browser, vouched for by 00e4…, unverified".  No re-introduction: Alice was
  offered no introduction card and no one answered a prompt.
- The renewals went on (Alice 00:54:08.8, 00:54:48.8; W2 `settled` lines at the same times).
- W, the reloaded browser, was also rung back to Alice at 00:53:40 (Noise with f9cbfa42).

### Step 5: Retire: PASS

- Alice tapped "Retire ward" on W2's card at 00:55:10.7.  Her logcat: `Sending via WAN to d7095853…` at 00:55:11.20,
  `Sending via BLE to 675dda4b…` at 00:55:11.20.  Bob's logcat sends to W2 at 00:55:11.22 and 00:55:11.25.
- Bob's screen at 00:55:13: "Vouch ended / Key d709…, browser, unverified, nobody vouches for her".  W2's last
  renewal was 00:54:48.8, so it would have lapsed at 00:56:48.8: Bob dropped W2 about 96 s before expiry.  W2's card
  left Alice's screen; W's stayed.

### Step 9 (Task 10e): a vouched browser asks, by Bob's link, to meet him: PASS

- W3 paired to Alice in a third isolated context: Alice's Yes 00:56:23, W3's Use 00:56:43.3, Alice's Use 00:57:16.3,
  Noise 00:57:17.1.  Alice already knows Bob, as a friend, so the "Introduce it?" card is the one expected.
- Bob: My code, "Make an invitation link", `https://peoplesweb.org/i#20675dda4b…` (681 characters).
- W3: "Paste an invitation", the link filled and checked equal, Use at 00:57:46.9.  W3's console: `AGENT > input(1, [],
  open_link(20675dda4b…))` and one message to Alice `settled` at 00:57:47.07.  W3 opened no session with Bob (Bob's
  logcat names 16a2e59e nowhere before the introduction): it did not redeem the link.
- Alice's card: "Your browser 16a2e59e… asks to meet 675dda4b….  Introduce it?" (yes/no); her thread "Ward intro /
  Key 16a2…, browser, vouched for by 00e4…, unverified / Key 675d…".  Her yes at 00:58:39.1; her logcat sends to W3
  (WAN) and twice to Bob (BLE) at 00:58:39.5.
- Bob: "Befriend intro ward / 00e4… / 16a2…" and the card "00e40658… introduces her browser 16a2e59e…" (yes/no),
  yes at 00:59:52.8.  W3: "00e40658… asks to introduce 675dda4b… to you.", yes at 00:59:56.7; W3's first session with
  Bob at 01:00:01.9 (`[headless][attest] 675dda4b attested`).  Bob's thread: "Unattested / 16a2…, browser, vouched
  for by 00e4…, unverified / Voucher / Vouched", then "Known".
- Bob's Befriend on W3's card at 01:02:18; Alice: "675dda4b… asks that he and your browser 16a2e… befriend", yes at
  01:02:31; W3's "From Friend 675dda4b… Decision", Yes at 01:02:35.7.  Bob: "Connected / Key 16a2…, browser, vouched
  for by 00e4…, unverified"; W3: "Connected Key 675dda4b…".

### Observations

- The browser offers a "Nearby / Friend / 00e40658… / Befriend" card for its own guardian (W, W3).
- Alice's logcat at each reopen (00:41:56.98, 00:53:24.49): `E/FlutterSecureStorage: EncryptedSharedPreferences
  initialization failed. Falling back to custom ciphers.` and `Could not decrypt key. decryption failed`.  Her key
  was the same after each reopen.
- Bob's cards accumulate: "Introduction" cards for Alice and her own browsers W and W2, and for W and W2; a card for
  W3's introduction was below them and had to be scrolled to.
- The browser's console at each start: `[CERTIFICATE REFUSED] core reaches the network or the person: …`, as in the
  runs of 2026-12-18.

| Step | Verdict |
|---|---|
| Setup: pairing, introduction, befriending with Alice's consent | PASS |
| R1, A3: Alice's app restarts; the browser's link back without re-pairing; renewals reach it; Bob keeps it past 2 min | PASS (26.6 s from the reopen) |
| R2, A3: the browser reloads | links to Alice and Bob back at the layer (19.6 s, 19.3 s), no re-pairing; its agent started afresh, and Bob dropped it at expiry |
| R3, B1: after expiry and Alice's reopen, the browser remakes its link to Bob, vouch first, with no re-introduction | PASS with W2 (Alice–W2 13.0 s, Bob's link 13.5 s after the reopen) |
| 5, Retire: Bob drops the browser at once | PASS (Bob's screen 2.3 s after the tap; 96 s before expiry) |
| 9, a vouched browser befriended through its guardian by Bob's link | PASS ("Introduce it?", Alice knowing Bob) |

Left: Grassapp from this build on both phones (the 120000 test lifetime, the VM only), the gitignored
`glp_multiagent/assets/glp/` with the same test files; Alice with W and W3 her wards and W2 retired; Bob friends with
Alice, W, W2 and W3, W and W2 marked "Vouch ended".  Nothing served on the Mac and no browser left open.

## Device run after the reload fix (2026-12-19)

**2026-12-19, 01:58 to 02:23 UTC, the web app from `141400fee` (Task 10h: the browser keeps the agent's state in its
localStorage, written at once; a state kept in the old form, in IndexedDB, refuses to start, naming `?new`), the
phones on the test build of `626ac5504` from the run above, the VM's server from `626ac5504`.  Setup PASS.  R2 PASS:
after a reload the browser's agent restored its saved state (no first start), its Home still showed Bob, its links
to Alice and to Bob came back in 19.5 s, and Bob kept it past the 2-minute lifetime.  R2b PASS: two reloads 5.9 s
apart, the same.  R4 PASS: a browser holding an old-form state showed "Could not start: … open the page with ?new to
start over", and `?new` started it afresh.**

Bench, read-only: the Wi-Fi "MoHo", Alice `55281FDCH002QK` at `192.150.0.245`, Bob `56261FDCH00B50` at
`192.150.0.244`, the Mac's en1 at `192.150.0.223`; both phones' SSID read every 10 s from 02:01:59 to 02:23:19, always
"MoHo".  Server: Dan's VM only, `136.108.40.104:9516`; its hosted web app's `build.txt` read `626ac5504…` (the old web
app, not used).  The VM was not redeployed.  Nothing was changed on the phones' or the Mac's networks or Bluetooth.

Build: the phones kept the APK of the run above (sha256 `ba0c2b18…282b` on both, read from `pm path`); Task 10h
changed only `glp_multiagent/lib/web/`.  The web app was built from `141400fee` under the Flutter lock (01:58:58 to
02:01:32; two quiet minutes first; 5.2 GB free before, 5.1 GB after), `flutter build web --wasm
--pwa-strategy=none -t lib/main_web.dart`, exit 0, no `flutter clean`.  Its GLP bundle is the APK's own (the
`bundle/`, `manifest.txt` and `build.txt` taken out of that APK and put in the gitignored `glp_multiagent/assets/glp/`
for the build, with no second sync), so that the browser and the phones carry the same assets: the services file
names only `136.108.40.104:9516` under key `bbae7bb3…eabc`, `home.glp` has `ward(W?, 120000)`, `162.35.126.126`
appears nowhere, and the web build's bundle is identical to the APK's (`diff -rq`); `build.txt` reads
`626ac5504…-dirty` for that reason.  No tracked file was changed; the gitignored bundle that was there (the
repository's, `build.txt` `5a874d8dd…`) was put back and checked by `shasum -c`, and `analysis_options.yaml`,
`GeneratedPluginRegistrant.swift` and `gradle.properties` were restored.  The build carries the fix: its
`main.dart.wasm` holds "is no longer read" from `web_files.dart:217`.  Fresh start: `pm clear com.eshapiro.grassapp`
on both phones (their location and nearby-devices prompts answered anew), and each browser a new isolated Playwright
context (an empty profile, checked: no cookies, no origins), the build served by `python3 -I -m http.server 8090
--bind 127.0.0.1` and opened at `http://127.0.0.1:8090/`.

Keys: Alice `7b02a34abf25655897b6e6f03c0d6e215ffc52adad0718fca7a7b7cd87e25f56`, Bob
`96bd64c6f341c0eff526178c579c32f20dbc08a5f41490b0cac377c861b5b936`, the browser W
`e2fffe37eca4d446d6830aa90d6d0e7f1adb1df6dd995596313a4fed21e670c8`; for R4, the browser `f3067c6b…` (after `?new`).

How it was driven: phones by `adb shell input` and `uiautomator dump`, the browser by Playwright.  The browser's
console was read with the wall-clock time of each line (the Mac's clock; the phones' logcat in UTC by their own).
Codes were typed into Alice's phone with the keyboard's composition broken before each space, so that no word is
autocorrected, and read back equal before Use.

### Setup: PASS

- Pairing W: Alice first sent home's form "Make this browser my ward" with W's key at 02:07:44.6 (a step off the
  script: the Retire card appeared at once); then by My code, Paste a browser's code, W's code, Use, and the card
  "Make this browser my ward" Yes at 02:08:44.8.  So Alice's thread shows two "Ward" notices for W.  The browser's
  Paste the phone's code, Use at 02:09:07.7 ("Guardian: 7b02a34a…"); Alice pasted W's next code, Use at 02:10:47.4;
  ICE connected 02:10:47.7, Noise 02:10:48.2.  Alice's thread: "Unattested / e2ff…, browser, vouched for by 7b02…,
  unverified / Voucher / Vouched" (twice), then "Known".
- Alice and Bob: Open place on both (Send at 02:12:20); Alice's Befriend 02:12:43; Bob's Yes 02:12:58.
- Ward introduction: Alice's Introduce 02:13:21; Bob: "7b02a34a… introduces her browser E2fffe37…", yes at 02:14:52;
  the browser: "7b02a34a… asks to introduce 96bd64c6… to you.", yes at 02:15:00.5; Bob's link to W, Noise at
  02:15:05.9.  Bob's thread: "Unattested / e2ff…, browser, vouched for by 7b02…, unverified / Voucher / Vouched",
  then "Known".
- Befriending: Bob's Befriend on W's card 02:15:26; Alice's yes on "96bd64c6… asks that he and your browser
  E2fff… befriend" 02:15:44; the browser's "From Friend 96bd64c6… Decision", Yes at 02:15:53.7.  Bob: "Connected /
  Key e2ff…, browser, vouched for by 7b02…, unverified"; the browser: "Connected Key 96bd64c6…".
- Messages both ways: Alice's renewals to W every 40 s (`Sending via WAN to e2fffe37…` at 02:15:29.2, 02:16:09.2),
  W's two `settled` lines with each, and Bob's sends to W 0.1 s after each.

### R2: the browser reloaded (no site data cleared, the tab not hidden first): PASS

- Before the reload, W's localStorage held `grassroots.guardian`, `.seed`, `.running` (`running`) and
  `.known_peers`, and no `grassroots.state`; IndexedDB held `grassroots.queue` and `grassroots.state.program`.  The
  page was visible.
- `page.reload()` at 02:16:15.4.  Both phones: `IceConnectionState … => disconnected` at 02:16:15.9.
- The browser: `[headless] over WebSockets to its rendezvous servers (e2fffe37…)` 02:16:19.5, `AGENT [INIT] Loaded
  GLP program` 02:16:22.3, **`AGENT [INIT] Restored the agent's saved state` 02:16:23.2**, then `AGENT > browser` and
  `AGENT > guardian(7b02a34a…)`.  No `AGENT > superapp(…)` first-start act and no crash line.  The same key.
  localStorage now held `grassroots.state`, 455,664 characters: the save at the reload was kept.
- **Bob:** ICE `new => checking => connected` 02:16:34.6, Noise with e2fffe37 at 02:16:34.74: **19.4 s** after the
  reload.  **Alice:** ICE connected 02:16:34.78, Noise 02:16:34.87: **19.5 s**.  The browser: `96bd64c6 attested`
  02:16:34.9, `7b02a34a attested` 02:16:35.2.  No re-pairing.
- W's Home at 02:17:00: the notices "Known 7b02…", "Befriend intro 7b02… 96bd…", "Known 96bd…", "Befriend 96bd…",
  "Connected Key 96bd64c6…", and the Nearby cards for Alice and Bob: Home still shows Bob.
- Renewals after the reload: Alice sent to W at 02:16:49.2, 02:17:29.2, 02:18:09.2, 02:18:49.2; W's two `settled`
  lines at each (02:16:49.0, 02:17:29.0, 02:18:08.9, 02:18:48.9); Bob's sends to W 0.1 s after each.  The last
  renewal before the reload was 02:16:09.2, so without a forwarded renewal Bob would have dropped W at 02:18:09.  At
  02:19:10 Bob's screen read "Connected / Key e2ff…, browser, vouched for by 7b02…, unverified", with no "Vouch
  ended".

| R2 | Observed |
|---|---|
| The browser log shows the saved state restored, not a first start | yes: "Restored the agent's saved state" 7.8 s after the reload; no `superapp(…)` act |
| Home still shows Bob | yes ("Connected Key 96bd64c6…") |
| W's links to Alice and Bob come back (A3) | yes, 19.5 s and 19.4 s, no re-pairing |
| Alice's renewals reach W, W forwards them, Bob keeps W past 2 min | yes; Bob "Connected" at 02:19:10, 61 s past the old vouch's expiry |

### R2b: two more reloads, 5.9 s apart: PASS

- Reload A at 02:19:27.5 (localStorage `state` 455,664 chars before, 462,932 after; the running mark cleared by the
  save); its page restored at 02:19:32.9 (`Restored the agent's saved state`, `AGENT > browser`, `AGENT >
  guardian(7b02a34a…)`).  Reload B at 02:19:33.4 (`state` 463,140 chars after); restored at 02:19:38.7.  No
  first-start act after either.
- Alice's renewal at 02:19:29.2, while W was away: `e2fffe37... is not reachable over any underlay; holding the message
  until it is`, queued (`3021f541…`, 1 pending).
- After reload B: Bob's Noise with e2fffe37 at 02:19:50.22 (**16.8 s**), Alice's at 02:19:50.80 (**17.4 s**).  The
  browser logged `Dropping payload fragment of 3021f541… unacknowledged: its session has not completed the
  attestation exchange` at 02:19:50.45; Alice retransmitted it (`Retransmitting 3021f541… fragment 0 (attempt 2)`
  02:19:51.21) and logged `[queue] Sent queued message 3021f541… to e2fffe37 (0 remaining)` at 02:19:51.28; W's two
  `settled` lines at 02:19:50.9 and 02:19:51.0, Bob's send to W at 02:19:51.28.
- Renewals went on (Alice 02:20:09, 02:20:49, 02:21:29, 02:22:09, 02:22:49; W's `settled` pairs at each).  W's Home at
  02:20:18 the same as before the reloads.  At 02:22:05 Bob's screen read "Connected / Key e2ff…, browser, vouched for
  by 7b02…, unverified", with no "Vouch ended": past 02:20:49 (the expiry of the last renewal W had before reload A)
  and 2.6 min after reload A.

### R4: a browser holding an old-form state: PASS

- A new isolated context.  At `http://127.0.0.1:8090/favicon.png` (the origin, the app not loaded), IndexedDB
  `grassroots` version 1, store `kv`, key `grassroots.state` was put by hand (8 bytes); the database then held only
  that key, and localStorage was empty.
- `http://127.0.0.1:8090/` at 02:22:25.5.  The page read: "Could not start: Bad state: this browser keeps the
  agent's state in the form before 2026-12-19, in its database, which is no longer read; open the page with ?new to
  start over", followed by a wasm stack trace.  The agent did not start.
- `http://127.0.0.1:8090/?new` at 02:22:45.1: a fresh start, `AGENT > superapp(f3067c6b…, [], [rendezvous(bbae7bb3…,
  136.108.40.104:9516)])` 02:22:53.3, then `AGENT > browser`, and the request menu shown.  IndexedDB then held only
  `grassroots.state.program`: the old `grassroots.state` was gone.

### Observations

- The refused page in R4 had already opened its network layer before the store refused: its console logged
  `[headless] over WebSockets to its rendezvous servers (71429935…)` at 02:22:34.3, under a seed it had just
  written to localStorage (`grassroots.seed`), and "Could not start" did not appear in the console, only on the page.
  `?new` then made another key (`f3067c6b…`).
- The page's "Could not start" text carries a wasm stack trace after the message.
- Alice's form "Make this browser my ward" sent with W's bare key adds the ward at once, with no pairing; the pairing
  by My code afterwards worked, and her thread shows the "Ward" notice twice.
- The browser offers a "Nearby / Friend / 7b02a34a… / Befriend" card for its own guardian, as in the run above.
- `[CERTIFICATE REFUSED] core reaches the network or the person: …` at each browser start, as before.

| Step | Verdict |
|---|---|
| Setup: pairing, introduction, befriending with Alice's consent, messages both ways | PASS |
| R2: the browser reloads; state restored, Home keeps Bob, links back (A3), renewals forwarded, Bob keeps W past 2 min | PASS (restored 7.8 s, links 19.4 s / 19.5 s; Bob "Connected" 61 s past the old expiry) |
| R2b: two reloads 5.9 s apart; the same | PASS (restored after each; links 16.8 s / 17.4 s after the second; queued renewal delivered; Bob "Connected" 2.6 min after) |
| R4: an old-form state refuses to start, naming `?new`; `?new` starts afresh | PASS |

Left: Grassapp from the `626ac5504` test build on both phones (the 120000 test lifetime, the VM only); Alice with W
her ward; Bob friends with Alice and W, W "Connected".  The gitignored `glp_multiagent/assets/glp/` holds the
repository's bundle (`5a874d8dd`), as before the run.  Nothing served on the Mac and no browser left open.

## Device run after the final review's fixes (2026-12-19)

**2026-12-19, 07:35 to 08:05 UTC, the phones on a test build of `1fcf268ab` (I2: once a phone closes a link,
nothing more from that channel reaches its agent; M1: a browser resends Noise message 1 over its WebRTC path; M2: a
refused page starts no layer), the browser on the web app hosted on Dan's VM, built from `605b3bb6f` (which differs
from `1fcf268ab` only in comments and the spec).  Setup PASS.  R1 PASS: Alice's app saved, stopped and reopened; the
link to W was back 25.8 s after the reopen, with no re-pairing, and Bob kept W past the 2-minute lifetime.  R2 PASS:
after a reload W restored its saved state in 9.1 s, its links to Alice and Bob came back in 20.0 s, and Bob kept it.
Expiry and B1 PASS: with Alice stopped, Bob ended W at the vouch's expiry ("Vouch ended"); 21.5 s after Alice's
reopen W's fresh vouch remade its link to Bob, once, with no re-introduction, and the renewals flowed again.  Retire
PASS: Bob dropped W within 0.1 s of Alice's retirement; nothing from W showed on Bob afterwards.  No `Retransmitting
handshake` from the browser.**

Bench, read-only: the Wi-Fi "MoHo", Alice `55281FDCH002QK` at `192.150.0.245`, Bob `56261FDCH00B50` at
`192.150.0.244`, the Mac's en1 at `192.150.0.223`; both phones' SSID read every 10 s from 07:39:56 to 08:04:35, always
"MoHo".  Server: Dan's VM only, `136.108.40.104:9516`, key `bbae7bb3…eabc`, redeployed earlier that day from
`605b3bb6f` (not redeployed for this run).  Nothing was changed on the phones' or the Mac's networks or Bluetooth.
Clocks: the phones' logcat runs about 0.5 s ahead of the Mac (Alice +0.52 s, Bob +0.49 s, measured at 08:04); the
intervals below are corrected for it, and the times quoted are each device's own.

Build, under the Flutter lock (07:35:33 to 07:39:00, two quiet minutes first; 4.7 GB free before and after), no
`flutter clean`: the default `sync_glp_assets.sh` (172 files, build `1fcf268ab…-dirty`) and `flutter build apk
--profile -t lib/main_superapp.dart`, both exit 0; no web build.  APK sha256
`1144cda6a3cf02a056d3f59dc6625507d14643d999ae69a87580d93a112d30e5`.  The same two local changes as before
(`services.json` naming only `136.108.40.104:9516` under key `bbae7bb3…eabc`; `ward(W?, 120000)` in `home.vglp` and
`home.glp`), restored and checked by `shasum -c`, with `analysis_options.yaml`, `GeneratedPluginRegistrant.swift`
and `gradle.properties`; no `GLP_DEBUGLOG`.  Read from the APK: `services.json` as above, `ward(W?, 120000)`,
`162.35.126.126` nowhere, `channels.glp` with `watch_out/3`.  The gitignored `glp_multiagent/assets/glp/` that was
there (the deploy's, `605b3bb6f…-dirty`) was put back after the build and checked by `shasum -c`.  The hosted web
app: `build.txt` `605b3bb6f…`, its `services.json` the same as the APK's, its `channels.glp` identical to the APK's,
its `home.glp` with `ward(W?, 3600000)` (the guardian's act sets the lifetime, so the phones' 120000 is the one that
applies).  Fresh start on both phones: `pm clear`, `adb uninstall`, `adb install -g`, `pm clear` again; the location
and nearby-devices prompts answered in the app.  The browser: Playwright's Chromium, a new isolated context (checked
empty: no cookies, no origins), at `https://136.108.40.104/grassroots/`.

Keys: Alice `880c558f7495cbec4b251c4e877872b61650eee7f2d9f91f8bfba05a98bb86fa`, Bob
`98961e750dae455819bda0bcb3ad60e8d9ac842d87620484b281e844b1aad801`, the browser W
`391c116b118a03c54d8495e8f971ce70083eec63bbee7841ccedd53ccc801e6a` (the smallest).

How it was driven: phones by `adb shell input` and `uiautomator dump`, the browser by Playwright, codes pasted as
text (no camera), typed into Alice's phone with the keyboard's composition broken before each space and read back
equal before Use.

### Setup: PASS

- Pairing W: Alice's Paste a browser's code with W's first code, Use, and "Make this browser my ward" Yes at
  07:43:35.7; W's Paste the phone's code, Use at 07:44:1x ("Guardian: 880c558f…"); Alice pasted W's next code, Use at
  07:45:14.1; ICE connected 07:45:14.55, Noise 07:45:14.99 (Alice's clock).  Alice's thread: "Ward", "Unattested /
  391c…, browser, vouched for by 880c…, unverified / Voucher / Vouched" (twice), then "Known".
- Alice and Bob: Open place on both (Send 07:46:05, 07:46:08); Alice's Befriend 07:48:00; Bob's Yes 07:48:16; both
  "Connected".
- Ward introduction: Alice's Introduce 07:50:06; Bob: "880c558f… introduces her browser 391c116b…", yes at 07:50:21;
  W: "880c558f… asks to introduce 98961e75… to you.", yes at 07:50:26; Bob's link to W, Noise at 07:50:31.88.  Bob's
  thread: "Befriend intro ward", "Unattested / 391c…, browser, vouched for by 880c…, unverified / Voucher /
  Vouched", then "Known".
- Befriending: Bob's Befriend on W's card 07:50:54; Alice's yes on "98961e75… asks that he and your browser 391c116b…
  befriend" 07:51:10; W's "From Friend 98961e75… Decision", Yes at 07:51:18.8.  Bob: "Connected / Key 391c…, browser,
  vouched for by 880c…, unverified"; W: "Connected Key 98961e75…".
- Messages both ways: W↔Alice, the pairing's messages, then Alice's renewals to W every 40 s (`Sending via WAN to
  391c116b…`) with W's `settled` lines; W↔Bob, Bob's befriend request on W's screen and W's Yes on Bob's, and W's
  forwarded vouches (`settled`) with Bob's sends to W 0.1 s after each.

### R1, A3: Alice's app saved, stopped and reopened: PASS

- Alice: Home at 07:51:45.1, `am force-stop` at 07:51:50.3 (no process left), Grassapp launched at 07:51:53.7 (Mac).
  Her last renewal before the stop: 07:51:15.7 (her clock).
- Her session with the server at 07:51:59.5; her renewal for W queued at 07:51:59.4 (`391c116b... is not reachable
  over any underlay`).  ICE `new => checking => connected` 07:52:19.76, Noise with 391c116b 07:52:19.94 (her clock).
  W: `Peer updated: 880c558f... via wan` 07:52:19.47, `880c558f attested` 07:52:19.87.
- **Reopen to link open: 25.8 s.**  No re-pairing.
- The queued renewal: W dropped its first fragment once (`Dropping payload fragment of b5fb7d11… unacknowledged: its
  session has not completed the attestation exchange` 07:52:19.48), Alice retransmitted it (`attempt 2` 07:52:20.36)
  and sent it (`Sent queued message b5fb7d11… (0 remaining)` 07:52:20.40); W's two `settled`, Bob's send to W at
  07:52:20.42.
- Renewals went on (07:52:39, 07:53:19).  The vouch W held before the stop lapsed at 07:53:15.7; at 07:53:50 Bob's
  screen read "Connected / Key 391c…, browser, vouched for by 880c…, unverified", with no "Vouch ended".

### R2, A3: the browser reloaded (no site data cleared, the tab not hidden first): PASS

- Before the reload W's localStorage held `grassroots.guardian`, `.seed`, `.running` and `.known_peers`; the page was
  visible.  `page.reload()` at 07:53:57.9.  Both phones: ICE `… => disconnected` at 07:53:59.0.
- W: `[headless] over WebSockets to its rendezvous servers (391c116b…)` 07:54:03.1, `AGENT [INIT] Loaded GLP program`
  07:54:06.1, **`AGENT [INIT] Restored the agent's saved state` 07:54:07.0** (9.1 s), then `AGENT > browser` and
  `AGENT > guardian(880c558f…)`; no first-start act.  Its Home afterwards: "Known 880c…", "Befriend intro", "Known
  98961e75…", "Befriend 98961e75…", "Connected Key 98961e75…".
- **Bob:** Noise with 391c116b at 07:54:18.37 (his clock): **20.0 s** after the reload.  **Alice:** Noise at 07:54:18.41
  (her clock): **20.0 s**.  W: `880c558f attested` 07:54:18.33, `98961e75 attested` 07:54:18.60.  No re-pairing.
- Alice's renewal of 07:53:59.5, queued while W was away, was dropped once by W before attestation (07:54:17.96),
  retransmitted, and sent at 07:54:19.16; W's two `settled`, Bob's send to W at 07:54:19.19.
- Renewals went on (07:54:39, 07:55:19, each with W's `settled` pair and Bob's send).  The last renewal before the
  reload was 07:53:19.5, so without a forwarded one Bob would have ended W at 07:55:19.5; at 07:55:51 Bob's screen
  still read "Connected / Key 391c…", with no "Vouch ended".
- Two taps on W during R2 sent nothing: Befriend on Bob's card (already a friend: `AGENT > input(4, [2], befriend)`,
  then `withdraw(4)`, no message) and Acquaint with Bob's key (`AGENT > input(1, [], acquaint(98961e75…))`, no
  message, no card on Bob).

### Expiry, then B1: Alice stopped past the lifetime, then reopened: PASS

- Alice: Home at 07:56:14.4, `am force-stop` at 07:56:19.6.  Her last renewal 07:55:59.47 (her clock); W forwarded it
  (`settled` 07:55:59.08, 07:55:59.19).
- W, while Alice was stopped: `[headless][resignal] 880c558f is not on the server; rung again at the next tick` every
  10 s, 07:56:43.2 to 07:59:13.2.
- **Bob ends W at expiry:** his logcat sends to W three times at 07:57:59.64 (his clock), 120.2 s after Alice's last
  renewal; his screen at 07:58:43: "Vouch ended / Key 391c…, browser, unverified, nobody vouches for her".  W logged
  five `settled` at 07:57:59.13 to 07:57:59.21 (Mac), that is at the same moment, to within the 0.1 s the clocks allow;
  Alice was down, so these were to Bob or the server.  Nothing of them showed on Bob: no notice after "Vouch ended"
  until the remade link below.  W's own screen showed no change.
- Alice's Grassapp launched at 07:59:08.2 (Mac); her session with the server at 07:59:14.0; her fresh vouch queued at
  07:59:13.96.  ICE to W connected 07:59:29.57, Noise 07:59:29.71 (her clock): **21.0 s** after the reopen.  W dropped
  the queued vouch's first fragment once before attestation (07:59:29.24); Alice retransmitted it and sent it at
  07:59:30.17 (**21.4 s**).
- **B1, W remakes its link to Bob, vouch first:** W's three `settled` at 07:59:29.69 to 07:59:29.74; Bob's sends to W
  twice at 07:59:30.22 (his clock), **21.5 s** after the reopen.  Bob's thread after "Vouch ended": "Unattested
  / 391c…, browser, vouched for by 880c…, unverified / Voucher / Vouched", then "Known / Key 391c…, browser, vouched
  for by 880c…, unverified", once each.  No re-introduction: no one was offered a card or answered a prompt.  Bob's
  WebRTC session with W stayed up throughout (`Peer updated: 391c116b... via wan` every 10 s).
- **Messages flow again:** Alice's renewals at 07:59:54, 08:00:34, 08:01:14, 08:01:54 (her clock), each forwarded by
  W (`settled` pair) and followed by Bob's send to W 0.1 s later.  The fresh vouch of 07:59:30 would have lapsed at
  08:01:30; at 08:02:02 Bob's thread still ended "Unattested … / Known …", with no second "Vouch ended" and no third
  "Unattested" (I2's RED showed the old channel's end closing the remade link and the channel made a third time).
- After the remade link, Bob's thread reads "Known" for W, not "Connected" as before the expiry.

### Retire: PASS

- Alice tapped "Retire ward" on W's card by 08:02:24.15 (Mac; the time the tap command returned).  Her logcat:
  `Sending via BLE to 98961e75…` 08:02:24.65 and `Sending via WAN to 391c116b…` 08:02:24.65 (her clock).
- **Bob drops W at once:** his logcat sends to W five times from 08:02:24.72 (his clock), within 0.1 s of Alice's send
  once the clocks are corrected; his screen at 08:02:30: "Vouch ended / Key 391c…, browser, unverified, nobody vouches
  for her".  W's last renewal was 08:01:54, so it would have lapsed at 08:03:54: Bob dropped W about 90 s before
  expiry.
- W logged six `settled` at 08:02:24.27 to 08:02:24.34 (Mac), within 0.1 s after Bob's first send to W (08:02:24.23 on
  the Mac's clock).  Nothing of them showed on Bob.
- **W's later attempts:** Acquaint with Bob's key at 08:02:51.4 (`AGENT > input(1, [], acquaint(98961e75…))`, and no
  message sent); a page reload at 08:03:01.7, after which W restored its state (`Restored the agent's saved state`
  08:03:08.0) and its layer reopened a session with Bob (his `[handshake] ik message from 391c116b … session
  established=true`, Noise 08:03:19.80, `391c116b unattested: the peer's platform offers none`), but W sent nothing
  over it (no `settled` line after the reload).  Bob's screen at 08:03:50 and 08:04:29: the last notice for W is still
  "Vouch ended"; no card names W.

### After each close (step 7)

| Close | Bob's last notices for W after it | What W sent after it |
|---|---|---|
| Expiry, 07:57:59.6 (Bob's clock) | "Vouch ended", then only the remade link's "Unattested … / Known …" (07:59:30) | five `settled` at the moment of the close; then, after Alice's reopen, the fresh vouch over the remade link |
| Retirement, 08:02:24.7 (Bob's clock) | "Vouch ended", nothing after it to 08:04:29 | six `settled` at the moment of the close; nothing after, through an Acquaint and a reload |

The stock web app does not let W write to Bob after a close, so the late messages I2 stops (the plays `rogue_ward`
and `rogue_ward_fresh` in Section SG) were not made here; the messages W sent at each close came within 0.1 s of it,
and Bob's screen showed none of them.

### Handshake retransmissions and reconnection times

- The browser logged no `Retransmitting handshake` (0 lines in its console from 07:42:13 to 08:04:42).
- The phones: Alice retransmitted her handshake to Bob over `bleDirect` 11 times (07:46:11 to 07:52:17).  Bob
  retransmitted his to Alice over `wan` 186 times and over `bleDirect` once, from 07:52:03 to 08:04:17, three attempts
  every 10 s after Alice's first reopen, while his LAN and Bluetooth sessions with her held.  No handshake to W was
  retransmitted by either phone.  The same pattern is in run 6's log (Bob 302 times over `wan` to Alice), from a build
  before M1, and M1 changed only the browser's path.

| Reconnection | From | To | Time |
|---|---|---|---|
| R1, Alice–W | Alice's reopen 07:51:53.7 (Mac) | Noise 07:52:19.94 (Alice) | 25.8 s |
| R2, W–Bob | W's reload 07:53:57.9 (Mac) | Noise 07:54:18.37 (Bob) | 20.0 s |
| R2, W–Alice | W's reload 07:53:57.9 (Mac) | Noise 07:54:18.41 (Alice) | 20.0 s |
| B1, Alice–W | Alice's reopen 07:59:08.2 (Mac) | Noise 07:59:29.71 (Alice) | 21.0 s |
| B1, W–Bob (channel remade) | Alice's reopen 07:59:08.2 (Mac) | Bob's first send 07:59:30.22 (Bob) | 21.5 s |
| After Retire, W–Bob (layer only) | W's reload 08:03:01.7 (Mac) | Noise 08:03:19.80 (Bob) | 17.6 s |

### Observations

- At each reconnection a message queued for W lost its first fragment once ("its session has not completed the
  attestation exchange") and was delivered on the transport's retransmission 0.4 s later, as in the run above.
- Alice's logcat at each reopen (07:51:55.1, 07:59:09.6): `E/FlutterSecureStorage: EncryptedSharedPreferences initialization
  failed. Falling back to custom ciphers.` and `Could not decrypt key. decryption failed`; her key was the same.
- `[CERTIFICATE REFUSED] core reaches the network or the person: …` at each browser start, as before.
- W offers a "Nearby / Friend / 880c558f… / Befriend" card for its own guardian; Bob shows an "Introduction" card for
  Alice and W.

| Step | Verdict |
|---|---|
| Setup: pairing, introduction, befriending with Alice's consent, messages both ways | PASS |
| R1, A3: Alice's app restarts; link back without re-pairing; Bob keeps W past 2 min | PASS (25.8 s) |
| R2, A3: the browser reloads; state restored; links back; Bob keeps W | PASS (restored 9.1 s; links 20.0 s) |
| Expiry and B1: Bob ends W at expiry; after Alice's reopen the fresh vouch remakes W's link to Bob, once; renewals flow | PASS (expiry 120.2 s after the last renewal; link remade 21.5 s after the reopen) |
| Retire: Bob drops W; nothing from W shown on Bob afterwards | PASS (within 0.1 s; 90 s before expiry); the stock app made no late message to drop |

Left: Grassapp from this test build on both phones (the 120000 test lifetime, the VM only); Alice with no ward (W
retired); Bob friends with Alice, W marked "Vouch ended".  The gitignored `glp_multiagent/assets/glp/` holds the
deploy's bundle (`605b3bb6f…-dirty`), as before the run.  No browser left open.

## Device run 9: same router and statuses (2026-12-19)

**2026-12-19, 11:07 to 11:39 UTC, the phones on a test build of `ecfd9ffd8` (decision 52: where the layer runs the
LAN, no dial of a known peer goes over the WAN to the agent's own reflected public IP, `d29695676`..`845b53adc`; each
person's status on Home, `a32247011`..`ecfd9ffd8`), the browser on the web app hosted on Dan's VM, built from
`605b3bb6f` (the status list is the phones' only; W shows none).  Setup PASS.  Same router PASS: both phones were
reflected the same public IP; after each of Alice's two reopenings Bob never dialled her over the WAN (0
`Associating 12726d2e`, 0 `Retransmitting handshake … over wan`, against run 8's 186), though his layer held her
public address; their messages went over LAN and Bluetooth.  Statuses on Bob's Home PASS at every step: (a) Alice
"Not connected" while she was stopped, "Connected" after she returned; (b) at the vouch's expiry W "Reachable, no
link · Vouch ended"; (c) after Alice's return W "Connected", Vouch ended cleared, still Friend; (d) after the
retirement W "Reachable, no link · Vouch ended".**

Bench, read-only: the Wi-Fi "MoHo", Alice `55281FDCH002QK` at `192.150.0.245`, Bob `56261FDCH00B50` at
`192.150.0.244`, both on BSSID `e4:75:dc:32:9c:8f`, their SSID read every 10 s for the whole run, always "MoHo";
Bluetooth on on both, as found (it was not changed).  Server: Dan's VM only, `136.108.40.104:9516`, key
`bbae7bb3…eabc`, not redeployed.  Nothing was changed on the phones' or the Mac's networks or Bluetooth.  Clocks: the
phones' logcat runs about 0.62 s ahead of the Mac (both phones, measured at 11:38); logcat prints local time (UTC+2),
given below in UTC; intervals are corrected for the offset.

Build, under the Flutter lock (11:07:29 to 11:10:57, two quiet minutes first; `df -h /` 4.7 GB free before, 4.6 GB
after), no `flutter clean`: the default `sync_glp_assets.sh` (172 files, build `ecfd9ffd8…-dirty`) and `flutter build
apk --profile -t lib/main_superapp.dart`, both exit 0.  APK sha256
`2eca1bdc84b8aa970ad34c61360f5f8d78fd48a7e9e8d53a57a3bb3cf95627d5`.  The same two local changes as before
(`services.json` naming only `136.108.40.104:9516` under key `bbae7bb3…eabc`; `ward(W?, 120000)` in `home.vglp` and
`home.glp`), made for the sync only and restored right after it, before the APK build, checked by `shasum -c`;
`analysis_options.yaml`, `GeneratedPluginRegistrant.swift` and `gradle.properties` restored after the build; the
gitignored `glp_multiagent/assets/glp/` (`ecfd9ffd8…`) put back and checked file by file.  No `GLP_DEBUGLOG`.  Read
from the APK: `services.json` as above, `ward(W?, 120000)`, `162.35.126.126` nowhere.  Fresh start on both phones:
`pm clear`, `adb uninstall`, `adb install -g`, `pm clear` again; the nearby-devices and location prompts answered in
the app.  The browser: Playwright's Chromium, a new isolated context, at `https://136.108.40.104/grassroots/`.

Keys: Alice `12726d2ec7955b112995fb2c4b5e97865f6e277440618c7389f3f9797c46efe9`, Bob
`8e0a25da2aefdbc5f911c7fbd6cc08824091be28b24e9352e73d1d2151f5e750`, the browser W
`9368100f795ad2494d37661db546a9edb34de17619c680053730e36abf46ebe4`.

### Setup: PASS

- Pairing W: Alice's Paste a browser's code with W's first code, Use, "Make this browser my ward" Yes at 11:15:01.9;
  W's Paste the phone's code, Use at 11:15:44 ("Guardian: 12726d2e…"); Alice pasted W's next code, Use at 11:16:46.3;
  W `12726d2e attested` 11:16:47.36.
- Alice and Bob: Open place on both (Send 11:17:23, 11:17:25); Alice's Befriend 11:17:52; Bob's Yes 11:18:05.
- Ward introduction: Alice's Introduce 11:18:41; Bob's yes 11:18:55; W's yes 11:19:03; Bob's Noise with W 11:19:07.9.
- Befriending: Bob's Befriend on W's card 11:20:33; Alice's yes 11:20:46; W's Yes 11:20:51.
- Bob's Home at 11:21:16 (screenshot `bob-0-setup.png`):
  - `12726d2e… · Friend · Connected`
  - `9368100f… · Friend, vouched by 12726d2e… · Connected`

### Same router (decision 52): PASS

- Public addresses as reflected by the server: Alice `91.1.94.90:49069` (11:13:22.7), then `91.1.94.90:46090` after
  her first reopen (11:22:48.1) and `91.1.94.90:44944` after her second (11:34:44.0); Bob `91.1.94.90:53505`
  (11:13:49.2), unchanged.  One public IP.
- Bob's layer held Alice's public address: at 11:34:43.6 it logged `Ignoring inbound reachability observation for
  lan/12726d2e…: peer advertised=91.1.94.90:46090, observed=(ip: IpAddress(192.150.0.245), port: 44944)`.
- Over the whole run (11:12 to 11:39): Bob's `[udp-send] Associating` lines name the server only (1), none Alice; Bob
  logged 0 `Retransmitting handshake … over wan` (his handshake retransmissions to Alice: 6 over `bleDirect`, 1 over
  `lan`); Alice logged no `Associating` but the server's, and 0 over `wan` (1 over `lan` to Bob).  No `behind our own
  public IP` line on either: the heartbeat's sweep skips silently, and no send dialled Alice over the WAN.  Run 8 had
  186 such retransmissions from Bob, from Alice's first reopen on.
- Messages after each reopen: at 11:22:48.1 Alice `Sending via LAN to 8e0a25da…` and Bob `Sending via LAN to
  12726d2e…` (11:22:48.1), and again at 11:34:44.0 and 11:34:44.5.  Sent by hand: Bob's Introduce on his Introduction
  card (Alice and W) at 11:29:44, `Sending via BLE to 12726d2e…` 11:29:44.7, which reached Alice as "8e0a25da… asks to
  introduce 9368100f…"; Alice's no to it at 11:30:04, `Sending via BLE to 8e0a25da…` 11:30:04.9.  The layer chose
  Bluetooth for these two, not the LAN; nothing went over the WAN.

### Statuses on Bob's Home: PASS

Read from the screen by `uiautomator dump`, a screenshot at each read (not committed).

| Step | Time (UTC) | Alice on Bob's Home | W on Bob's Home |
|---|---|---|---|
| Setup | 11:21:16 | Friend · Connected | Friend, vouched by 12726d2e… · Connected |
| (a) Alice Home 11:21:40.1, force-stop 11:21:44.4 | 11:21:57 | Friend · Connected | as before |
| (a) Bob's LAN session with her ends 11:22:05.2 | 11:22:11, 11:22:24, 11:22:38 | **Friend · Not connected** | Friend, vouched by 12726d2e… · Connected |
| (a) Alice reopened 11:22:42.8; LAN 11:22:47.8 | 11:22:54 to 11:23:44 | **Friend · Connected** | Friend, vouched by 12726d2e… · Connected |
| (b) Alice Home 11:30:13.8, force-stop 11:30:18.0 (her last renewal 11:30:07.7) | 11:30:52 to 11:31:53 | Friend · Not connected | Friend, vouched by 12726d2e… · Connected |
| (b) Bob ends W at expiry, 11:32:07.7, 120.0 s after the last renewal | 11:32:13 to 11:33:55 | Friend · Not connected | **Friend, vouched by 12726d2e… · Reachable, no link · Vouch ended** |
| (c) Alice reopened 11:34:38.6 | 11:34:55 to 11:36:38 | Friend · Connected | **Friend, vouched by 12726d2e… · Connected** |
| (d) Alice's Retire ward 11:36:50 | 11:37:06 to 11:38:41 | Friend · Connected | **Friend, vouched by 12726d2e… · Reachable, no link · Vouch ended** |

- (a) While Alice was down W stayed Connected on Bob (their WebRTC session and link are their own).  W rang Alice
  through the server every 10 s (`[headless][resignal] 12726d2e is not on the server`) and had her back at 11:23:02.8:
  Alice's Noise with W 11:23:02.3, 19.5 s after the reopen.
- (b) Bob's send to W at the expiry 11:32:07.7 (his clock 13:32:08.35 local).  W kept its WebRTC session with Bob,
  hence "Reachable, no link".
- (c) B1: Alice–W Noise 11:34:52.2 (13.6 s after the reopen); W `12726d2e attested` 11:34:52.66; Alice's fresh vouch
  queued and sent 11:34:52.6; Bob's sends to W 11:34:52.86 (14.2 s): W's link to Bob remade, vouch first.  Renewals
  after: 11:35:23.5, 11:36:03.5, 11:36:43.6, each followed by Bob's send to W.  Through 11:36:38 no second "Vouch
  ended".
- (d) Alice `Sending via BLE to 8e0a25da…` and `Sending via WAN to 9368100f…` 11:36:50.9; Bob's sends to W 11:36:51.0,
  within 0.1 s; the last renewal was 11:36:43.6, so the vouch would have lapsed at 11:38:43.6: Bob dropped W about
  112 s before expiry.
- Alice's own Home, for comparison: before the retirement `9368100f… · Ward, unvouched · Connected` (11:17:40, and
  through the run), after it `9368100f… · Known, unvouched · Connected` (11:38:28); `8e0a25da… · Friend · Connected`.

### Observations

- On Bob, W's row keeps "vouched by 12726d2e…" beside "Vouch ended", after the expiry and after the retirement (in run
  8 Bob's thread then named W "nobody vouches for her").  On Alice, her own ward reads "unvouched" throughout, though
  her thread names it "browser, vouched for by 12726d2e…".  Recorded only; whether the mark in `status/5` should
  follow the vouch is not judged here.
- ping, installed by Install any on both phones (compiler key `c0d085b5…13e0`, trusted after the install), stayed
  "Opening ping…" on both, and Alice's Invite of Bob to ping sent nothing.  Not pursued: not part of this run.
- `Retransmitting handshake` from the browser: none (its console, 11:12 to 11:39).

| Check | Verdict |
|---|---|
| Setup: pairing, introduction, befriending with Alice's consent | PASS |
| Same router: no WAN dial or WAN handshake retransmission between Alice and Bob over two reopenings; messages each way | PASS (0 and 0; one public IP) |
| (a) Alice stopped: Not connected; back: Connected | PASS |
| (b) Vouch expiry: W Reachable, no link · Vouch ended | PASS (120.0 s after the last renewal) |
| (c) Alice back, B1: W Connected, Vouch ended cleared, still Friend | PASS (14.2 s after the reopen) |
| (d) Retire: W Reachable, no link · Vouch ended | PASS (within 0.1 s; about 112 s before expiry) |

### Part B, the tester's harness: NOT RUN (merge conflict)

At 11:41 UTC, on a temporary branch off `cce1c61a6`, `git merge --no-ff --no-edit claude/phones-tester-harness` (at
`bd0f938a0`) stopped on a content conflict in `glp_multiagent/test/helpers/air.dart`, in `AirNetwork`: this branch's
`observedPeerAddress` returns `ObservedAddress?` and it adds `webRtcCard` and `punchWebRtc`; the harness branch's
returns `String?` from a recording map and records `putRendezvousServer`.  The merge was aborted, the temporary branch
deleted, and nothing was resolved by hand.  So the tester's app was not built, and none of `p2-networking-acts`,
`p2-two-phones-wan` or `p2-fair-delivery` was run.  Had the merge gone through, `p2-two-phones-wan` (Bob on another
network) and `p2-fair-delivery` (Bluetooth off on both), as well as `p2-networking-acts`' step 6 (Bob's Wi-Fi off) and
its Bluetooth-off precondition, need a change to a phone's network or Bluetooth.  The phones stay on this run's
regular build (APK `2eca1bdc…`).

## Device run 10: the tester's harness (2026-12-19)

Part B of run 9, run on its own after the merge conflict was resolved (Dan, 2026-12-19: "Yes Of course, you can fix
the merge conflict.").  Times are the phones' clock (IST, UTC+2; the Mac's clock plus one hour).  Logs are kept
outside the repository.

### The merge, on the local branch `phone-harness-tmp`

- `git switch -c phone-harness-tmp` off `619cfdb46`, then `git merge --no-ff --no-edit claude/phones-tester-harness`
  (`bd0f938a0`).  One conflict, in `glp_multiagent/test/helpers/air.dart`, `AirNetwork`.  Resolved so both sides'
  members stand: `observedPeerAddress` keeps this branch's type, `ObservedAddress?` (the interface,
  `glp_runtime/lib/multiagent/glp_network.dart:414`), and reads the harness side's recording map `observed`, an
  `ip:port` told as `ObservedAddress.ip(...)`, `null` where none; this branch's `webRtcCard` and `punchWebRtc` stay;
  the harness side's `putRendezvousServer` recording into `serversPut` stays.  No other conflict.
- Merge commit `60415e66f` (parents `619cfdb46`, `bd0f938a0`), local only, not pushed; the branch is kept.
- Checks before building, under the Flutter lock: `flutter analyze` of the eight Dart files the merge changed: no
  error or warning, one `info` (`prefer_const_constructors`, `lib/glp_sources.dart:110`, the same line as on
  `619cfdb46`).  `flutter test test/helpers`: the directory holds no `_test` file, and Flutter ran the whole package:
  362 passed, 3 failed, each failing on the missing font
  `/opt/homebrew/share/flutter/bin/cache/artifacts/material_fonts/MaterialIcons-Regular.otf` (`coins_screen_test`,
  `superapp_screen_test`, `village_market_screens_test`, in their `_loadFonts`).  The five tests that import
  `air.dart` (`people_home_wiring`, `scripted_build`, `superapp_apps`, `superapp_nearby`, `tester_harness`): 25 passed,
  0 failed; `tester_harness_test` alone, 9 of 9.

### Builds and bench

- Builds as before: `services.json` set to Dan's VM only (`bbae7bb3…` at `136.108.40.104:9516`) and
  `ward(W?, 120000)` in `home.vglp`/`home.glp` for the sync only, restored byte for byte (`shasum -c`); no
  `GLP_DEBUGLOG`; no `phones/tools/build.sh` (it defines `GLP_DEBUGLOG`), its `tester` mode followed by hand.  Each
  bundle read from its APK: VM-only `services.json`, 120000, `162.35.126.126` nowhere.
  - Tester, on `phone-harness-tmp`: `bash tool/sync_glp_assets.sh --tester`, `flutter build apk --profile
    -t lib/main_tester.dart --dart-define=GLP_KNOWN=<the other's key>`.  Alice's (`GLP_KNOWN` Bob's key) APK
    `cbb1d744…`, Bob's (`GLP_KNOWN` Alice's) `e73a3f41…`; the manifest holds `programs/phones/harness/self.glp`.
    Installed by `adb install -r` (the key pair kept: Alice `12726d2e…`, Bob `8e0a25da…`, as run 9), then
    `run-as … rm -rf files/agents`.
  - Regular, on `companion-webrtc-merge` at `619cfdb46`: `bash tool/sync_glp_assets.sh`, `flutter build apk
    --profile -t lib/main_superapp.dart`, APK `329da223…`.  Installed by `pm clear`, `uninstall`, `install -g`,
    `pm clear`.  The regular-app plays ran on it, and it is what both phones hold at the end (checked by
    `sha256sum` of the installed `base.apk`).
- Phones at the start: both on "MoHo" (Alice 192.150.0.245, Bob 192.150.0.244), Wi-Fi on, Bluetooth on, no SIM.
  The plays toggled only the phones' Wi-Fi and Bluetooth, by `adb shell svc wifi …` and `adb shell cmd
  bluetooth_manager …`; each phone's state was read every 10 s throughout.  At the end both are back on "MoHo",
  Wi-Fi on, Bluetooth on.  Nothing of the Mac's network or Bluetooth was touched.

### p2-networking-acts (tester build; Bluetooth off on both from 17:20:00)

Alice `12726d2e…` is the lower key, so Alice is the LAN initiator here (in the play's record of 2026-12-18 Bob was).

1. **PASS.**  Opened 17:20:10.  Both screens by 17:20:13: `tester(<own key>)`, `public_address(none)`,
   `network(attached('7eb0544b…'))`, `reach(connected(bbae7bb3…))`, `public_address(address('91.1.94.90:…'))`,
   `nearby(lan, seen(<other>))`.  Alice: `[rendezvous] Session established` 17:20:11.153, `[lan] recognized known
   peer 8e0a25da at 192.150.0.244:44208` and `UDP peer connected: lan/8e0a25da…` 17:20:12.40, `[attest] 8e0a25da
   attested` 17:20:12.57.  Bob the same by 17:20:12.62.
2. **PASS.**  My address at 17:21:25: `public_address(address('91.1.94.90:33172'))` and
   `network(attached('7eb0544b…'))` by 17:21:30, the layer's last reports (17:20:11.535 and 17:20:10.782).
3. **PASS.**  Peer app at 17:21:42: `peer_app('8e0a25da…', app('8f9d56e9…', 'com.eshapiro.grassapp', 1))` by 17:21:46.
4. **OPEN, recorded.**  Peer address at 17:21:54: `peer_address('8e0a25da…', address('192.150.0.244:44208'))` by
   17:21:58, Bob's LAN address, as in the play's last record.
5. **FAIL, as in the play's last record.**  Declare place at 17:22:11, Home 17:22:23, back 17:22:54, Remove place
   17:23:04: nothing told until 17:23:53, three seconds after the next layer event (Alice's LAN disconnect of step
   6), when `place_declared(home, 100)`, `place_removed(home)`, `nearby(lan, gone('8e0a25da…'))`,
   `place_closed(home)` came together; no `place_event`.  Same Failing goal / declarations / suspected clauses as the
   record of 2026-12-18 (no `PlaceGeofenceBackend` in the phone build; `_layerCall` catches `UnsupportedError` only).
6. **FAIL.**  Bob's Wi-Fi off 17:23:25.  Bob `UDP peer disconnected: lan/12726d2e…` 17:23:26.38; Alice `[udp-stale]
   … disconnecting stale session` 17:23:50.80 (25 s).  Peer app 17:24:05: `peer_app('8e0a25da…', none)` by 17:24:10.
   Bob's Wi-Fi on 17:24:25: **not connected over `lan` within 60 s, nor by 17:33** (8.5 min).
   - Bob restarted his UDP transport twice at 17:24:28.6 (ports 38621, then 57947) and re-advertised his LAN token
     under the names `be3c62d42321f343 (2)` and `(3)`.  Both phones: `[lan] unmatched instance be3c62d42321f343 (2)
     ignored (lan trust=closed)`, and `(3)` the same.
   - Bob recognized Alice (`192.150.0.245:33172`, 17:24:28.965) and logged `deterministic initiator is 12726d2e;
     waiting for its dial`.  Alice kept a path to Bob's old port: `UDP peer connected/disconnected: lan/8e0a25da…`
     every 30 s with `[noise] Retransmitting handshake to 8e0a25da over lan`, attempts 1 to 3, unanswered.
   - At the next token slot Bob advertised `baf28f202d8ddd3a` (17:30:01) and Alice logged `[lan] recognized known
     peer 8e0a25da at 192.150.0.244:57947` (17:30:02.111) but dialed nothing new: the retransmissions to the old
     path went on to 17:33.
   - **Failing goal:** Alice's LAN session with Bob after Bob's Wi-Fi returns.  **Declarations / layer:**
     `matchLanToken(String token, Iterable<Uint8List> knownKeys)` (`networking/lib/src/transport/lan_discovery_service.dart:161`),
     `_tryLanContact(String token, String address)` (`networking/lib/src/grassroots_network.dart:2401`).
     **Suspected clause(s)** (from reading the code, UNVERIFIED): (a) the token is matched as the whole instance name,
     so an mDNS name with a collision suffix, `<token> (2)`, matches no known key (`lan_discovery_service.dart:163-166`);
     (b) once matched, `if (session != null && _hasIpPath(session, pubkeyHex)) return;`
     (`grassroots_network.dart:2421-2422`) returns early because the stale path to the old port still stands, so the
     initiator never dials the new address.
   - Recovery, outside the play, so that steps 8 to 10 had their setup: after step 7, Alice Home 17:35:13,
     force-stop 17:35:18, open 17:35:22; `[lan] recognized known peer 8e0a25da at 192.150.0.244:57947` and the
     session at 17:35:23.2, attested 17:35:23.41.  No `[rendezvous]` dial after this restart either.
7. **PASS.**  Remove rendezvous at 17:34:14 (after the chip `rv bbae7bb3`): `[udp] Ending the sessions with bbae7bb3:
   it is no longer a declared rendezvous server` 17:34:17.41, `rendezvous_removed(bbae7bb3…)` and
   `reach(lost(bbae7bb3…))` by 17:34:18.  My address at 17:34:59: `public_address(address('91.1.94.90:33172'))`, the
   last known.  No `[rendezvous]` or `bbae7bb3` line on Alice from 17:34:18 to the end of the play, across two
   restarts.
8. **PASS for what this pairing exercises.**  Forget at 17:35:57: `[udp] Ending the sessions with 8e0a25da: its key
   was removed`, `UDP peer disconnected: lan/8e0a25da…` 17:35:59.93; `forgotten('8e0a25da…')` and
   `nearby(lan, gone(…))` by 17:36:01.  Bob: `[udp-stale] … disconnecting stale session` 17:36:21.40.  Peer app at
   17:36:40: `peer_app('8e0a25da…', none)`.  "His dials refused" not exercised: Bob, the higher key, never dials on
   the LAN, and logged `waiting for its dial`; no `refused by the trust level` line appeared.
9. **PASS.**  Home 17:36:55, force-stop 17:37:00, open 17:37:03.  Alice: `[lan] unmatched instance baf28f202d8ddd3a
   ignored (lan trust=closed)` 17:37:05.16; no `[rendezvous]` dial; screen `public_address(none)`,
   `network(attached('7eb0544b…'))`.  Peer app at 17:37:44: `peer_app('8e0a25da…', none)` by 17:37:53.  The
   `INIT: N standing declarations` line is the runtime's transcript, not in logcat: not observed.
10. **PASS.**  Remember at 17:38:00: `[lan] recognized known peer 8e0a25da at 192.150.0.244:57947`, `UDP peer
    connected: lan/8e0a25da…` 17:38:03.43, `Noise handshake complete` 17:38:03.78, attested 17:38:03.86; Bob attested
    17:38:04.09; `remembered('8e0a25da…')` by 17:38:05.  Here the initiator is the one that remembers; the case of the
    last record's FAIL (the non-initiator remembers, the initiator having recognized it while refused) is not
    exercised by this key order.

Verdicts beside the last record (2026-12-18, first run / rerun): 1 PASS (PASS / PASS), 2 PASS (PASS), 3 PASS (PASS),
4 OPEN (OPEN, the same LAN address), 5 FAIL (FAIL), 6 FAIL (PASS: reconnected in 3 s on "Infinite Power"), 7 PASS
(PASS), 8 PASS (PASS / PASS), 9 PASS (FAIL / PASS), 10 PASS (FAIL / FAIL).

### The regular app: Alice and Bob befriended over the LAN

Bluetooth off on both.  Open place on both, Alice's Befriend on Bob's Nearby card 17:45:56, Bob's Yes 17:46:10; both
"Friend · Connected"; Close place on both.  Keys: Alice `e8e309b8…`, Bob `b3b52bc0…` (for p2-lan-loss).  For
p2-fair-delivery both were cleared (`pm clear`) and befriended again the same way at 17:53: Alice `7aba8ce6…`, Bob
`af24df45…`.  In both pairings Bob is the lower key, the LAN initiator.

### p2-lan-loss (regular app; Bluetooth off on both)

No earlier record of this play.  Both force-stopped after Home and opened at 17:47:08.

1. **PASS.**  `UDP peer connected: lan/…` on both by 17:47:14.05, attested by 17:47:14.26 (6 s).
2. **FAIL (one clause).**  Bob's Wi-Fi off 17:47:49.  Bob: `[local-network] 7eb0544be8791ccf5548c18eb09fd3e9 ->
   aa9b2454890c2bcdbbb81fac6e38e7d7 (prefixes: 127.0.0.0/24, ::/64, fe80::/64)` 17:47:49.866, so the layer called
   `onNetworkChanged(7eb0544b…, aa9b2454…)`, not `(7eb0544b…, null)`.  Bob's public address went to null (his next
   reflection reads `null → 91.1.94.90:35101`); the callback itself is not in logcat.  Bob `UDP peer disconnected:
   lan/e8e309b8…` 17:47:49.88 (at once); Alice `[udp-stale]` and `UDP peer disconnected: lan/b3b52bc0…` 17:48:09.36
   (20 s).  `lan.onPeerLost` not in logcat.  No runtime error in logcat.
   - **Failing goal:** `onNetworkChanged(N, null)` when Wi-Fi is turned off.  **Declarations / layer:**
     `readLocalNetwork()` (`networking/core/lib/src/transport/local_network.dart:172`) lists interfaces with
     `includeLoopback: true, includeLinkLocal: true`; `localNetworkFromPrefixes` returns `LocalNetwork.none` only for
     no prefix at all (`:249`).  **Suspected clause(s):** with Wi-Fi off a phone still has loopback and link-local
     prefixes, so the fingerprint is never null on a phone; the code follows GNA's Implementation Notes ("Loopback
     and link-local addresses are included …"), so the play and those notes disagree: a question for GNA.
3. **FAIL (the same clause), reconnection PASS.**  Wi-Fi on 17:48:49.  Bob `[local-network] aa9b2454… ->
   7eb0544b…` 17:48:52.26 (3 s; the same N, but from `aa9b2454…`, not from null); `Public address updated via
   reflection: null → 91.1.94.90:35101` 17:49:00.36 (11 s).  LAN: Bob recognized Alice and both `UDP peer connected:
   lan/…` by 17:48:52.63, attested 17:48:52.80 (3.6 s); a second transport restart on Bob at 17:48:57 dropped and
   remade it by 17:48:57.78.
4. **PASS.**  Bob Home 17:50:01, force-stop 17:50:05; Alice `UDP peer disconnected: lan/b3b52bc0…` 17:50:29.36 (24 s).
5. **PASS.**  Bob opened 17:51:05; both `UDP peer connected: lan/…` 17:51:10.87, attested 17:51:11.16 (6 s); both
   Homes "Friend · Connected".

### p2-fair-delivery (regular app; Bluetooth off on both)

No earlier record of this play.  Setup: Trust of compiler key
`400c5b329d8e7ae7898df1016924ef9942cc5694a7bcec6038feca391a713a72` (the key `sync_glp_assets.sh` printed for this
build's `pingapp.glpw`, "certified under …"; the play's `7743be72…` was another build's) on both, then Install, App name
`ping`, Artefact `pingapp.glpw`, on both (17:57 to 17:58); both ping tabs showed "Ping".  On the first pairing, ping
installed by Install any before any Trust stayed "Opening ping…" (as in run 9); trusted first, it opened.

1. **PASS.**  Connected over `lan` since 17:53:55.2 (attested 17:53:55.46).
2. **PASS.**  Bob Home 17:59:21, force-stop 17:59:25; Alice `UDP peer disconnected: lan/af24df45…` 17:59:47.41 (22 s).
   Alice then reopened a path to Bob's old port every 30 s with unanswered handshakes, disconnecting it again each
   time (17:59:57 to 18:02:27); the runtime was not told of it.
3. **PASS.**  Alice's Invite (App name `ping`, Friend `af24df45…`) at 18:01:08, 81 s after the disconnect (late by my
   form driving: the first attempt at 18:00:25 was not sent).  18:01:08.417 `af24df45... is not reachable over any
   underlay; holding the message until it is` and `[queue] Queued message 5292f624-eeda-4f97-a4d8-e806bea52ccb for
   af24df45 (1 pending)`; nothing sent.
4. **PASS.**  Alice Home 18:01:51, force-stop 18:01:55, open 18:01:57: `[queue] Queued message 5292f624… (1 pending)`
   18:01:58.87.  Recorded: a second message, `596af8a9-dfc3-4a9f-b5a9-530eda6bfc44`, was queued at 18:02:03.88
   (2 pending); after Bob's restart in step 7 Bob queued one to Alice the same way (`19a37d92…`, 18:05:25.07).
5. **PASS, but for one clause not observable.**  Bob opened 18:02:46.  LAN session 18:02:51.69, attested 18:02:51.86
   (5 s).  Bob dropped the first fragment of `5292f624…` (`Dropping payload fragment … unacknowledged: its session has
   not completed the attestation exchange`, 18:02:51.92); Alice retransmitted it (attempt 2, 18:02:52.26) and logged
   `[queue] Sent queued message 5292f624… (1 remaining)` 18:02:52.34 and `596af8a9… (0 remaining)` 18:02:52.36.
   Bob's Home showed "7aba8ce6… invites you to join her in a program." with yes/no.  Bob's `onMessageReceived` and
   its `senderMessageId` are not in logcat: not observed.
6. **PASS.**  Bob's yes 18:04:14; ping tabs on both by 18:04:34; at 18:04:49 Alice's ping tab lists `af24df45…`
   twice and Bob's `7aba8ce6…` twice (opened and greeted, as the browser's ping tab showed them in run 1).
7. **PASS.**  Bob Home 18:05:11, force-stop 18:05:16, open 18:05:19; LAN again 18:05:39.  No second sending of
   `5292f624…` on Alice; no second invitation card on Bob.
- Recorded: after each restart the restarted phone's Home had no ping tab (Bob at 18:02:46 and 18:05:19, Alice at
  18:01:57), though its agent still had ping (the invitation was told to Bob, which `tell_invited/3` (`programs/social/graph/core/agent.glp:1618`) does only for an
  installed mini-app); the tab came back after the join on both.

### p2-ble-loss (regular app; Wi-Fi off on both from 18:06:32, Bluetooth on)

No earlier record of this play.

1. **PASS.**  Opened 18:06:42.  `[stage 4] Noise handshake complete: GATT link …` on both 18:06:50.97 (8 s); attested
   18:06:51.79 / 18:06:52.09; `[stage 6] Link settled …: GATT links central:… and peripheral:…, under the pair's PAN
   session` on both 18:06:54.5 (two legs, 12 s).
2. **PASS (`pan.onPeerLost` not observable).**  Bob's Bluetooth off 18:07:49; Alice `BLE Peer disconnected:
   af24df45...` twice (both legs) 18:07:50.32 and .36 (1 s).  No `onPeerLost` line exists in logcat.
3. **PASS.**  Bluetooth on 18:08:50; handshake on both 18:08:54.63, two legs settled 18:08:55.73 / .84 (5 s).
4. **PASS.**  Bob Home 18:09:53, force-stop 18:09:58; Alice `BLE Peer disconnected: af24df45...` 18:10:02.69 (5 s),
   one line only.
5. **PASS.**  Bob opened 18:10:58; handshake 18:11:03.84, two legs 18:11:04.3 / .4 (6 s); both Homes "Friend ·
   Connected".

### p2-two-phones-wan: not run

Its network needs Bob on a second network.  The phones have no SIM (`gsm.sim.state` `ABSENT`), so turning a phone's
Wi-Fi off gives it no other network, and no second Wi-Fi was in reach of the bench.

### Same router, seen during these plays

With Alice and Bob behind one public address (91.1.94.90), a phone dialed the other over the WAN after a network
change, before its own public address was reflected again: Bob after his Wi-Fi came back in p2-lan-loss
(`[udp-send] Associating e8e309b8 at 91.1.94.90:47325` 17:48:52.26 and 17:48:57.31, then `Retransmitting handshake to
e8e309b8 over wan` to 17:49:14; his reflection came at 17:49:00.36), and both when Wi-Fi was restored at the end
(Alice `Associating af24df45 at 91.1.94.90:41254` 18:11:59.09 and 18:12:04.12, `… :45890` 18:12:13.01; Bob
`Associating 7aba8ce6 at 91.1.94.90:42176` 18:11:59.64 and `… :44485` 18:12:04.68; their reflections at
18:12:03.50 / 18:12:13.50 and 18:12:10.16).  The LAN carried the session each time.  Recorded only: decision 52's
skip needs the agent's own public address, which is null in that window.

| Play | Expectations | Last record |
|---|---|---|
| p2-networking-acts | 1-3 PASS, 4 OPEN, 5 FAIL, 6 FAIL, 7-10 PASS | 2026-12-18: 5, 9, 10 FAIL; rerun 10 FAIL |
| p2-lan-loss | 1 PASS, 2 FAIL (null network id), 3 FAIL (same clause; LAN back in 3.6 s), 4-5 PASS | none |
| p2-fair-delivery | 1-7 PASS (5: `senderMessageId` not observable) | none |
| p2-ble-loss | 1-5 PASS (2: `onPeerLost` not observable) | none |
| p2-two-phones-wan | not run (no second network) | none |

## Device run 11: the LAN comes back (2026-12-19)

The rerun of p2-networking-acts step 6, after `dbf607272` and `a741c29f1` (Bob withdraws the DNS-SD registrations of
ports he has left, even when the stop came before Android finished registering; Alice sends each handshake message to
every cached LAN address of the peer).  Regular app, Bluetooth off on both.  Times are the phones' clock (the Mac's
clock plus one hour).  Logs are kept outside the repository.

### Build and bench

- Regular app from `a741c29f1`: `bash tool/sync_glp_assets.sh`, `flutter build apk --profile -t lib/main_superapp.dart`,
  APK `937dc619409dae9cb93af752a9dcfae98c2621fa8d139e0f968845bb262a3b08`, the same `base.apk` on both phones at the end.
  `services.json` named Dan's VM only (`bbae7bb3…` at `136.108.40.104:9516`) and `ward(W?, 120000)` stood in
  `home.vglp`/`home.glp` for the sync only, both restored byte for byte (`shasum -c`); no `GLP_DEBUGLOG`.  The bundle
  read from the APK: the VM-only `services.json`, 120000, `162.35.126.126` nowhere.  `df -h /` 4.5 GB before the build.
- Installed by `pm clear`, `uninstall`, `install -g`, `pm clear`.  Phones at the start: both on "MoHo" (Alice
  192.150.0.245, Bob 192.150.0.244), Wi-Fi on, Bluetooth on.  Bluetooth off on both from 21:42:00.
- Keys: Alice `391b9330…`, Bob `e8178660…`, befriended over the LAN (Open place, Alice's Befriend 21:51:46, Bob's Yes
  21:51:57, Close place).  Alice is the lower key, the LAN initiator, as in run 10.  To get that order both phones were
  cleared again twice (`pm clear`): once because the first pair had Bob the lower key, and once after my own slip (an
  `adb` Back key, sent to close the keyboard, left Alice's app and lost her friendship with Bob).
- ping trusted (compiler key `f0c7a42d…`, which `sync_glp_assets.sh` printed for this build's `pingapp.glpw`) and
  installed on both; Alice invited Bob, and Bob joined.  The message each way is an Invite to ping (App name `ping`,
  Friend the other's key), sent during the outage, so it is queued and goes when the session returns.  "Sent" below is
  the sender's `[queue] Sent queued message … to <peer>` (settled on the link).  The receiver answered within 0.1 to
  0.4 s each time (its own `Sending via LAN to <sender>`), and the first invitation showed on the other's Home ("…
  invites you to join her in a program.").

### Bob's Wi-Fi off 60 s, then on, three times

| | Wi-Fi off → on (Bob's clock) | Bob back on the network | Alice's LAN session with Bob | Alice → Bob sent | Bob → Alice sent |
|---|---|---|---|---|---|
| 1 | 21:59:51.07 → 22:01:06.37 (75 s, my script ran late) | +2.7 s | 22:01:13.005, **+6.6 s** | `9650b62e…` +7.3 s | none queued (my script found no Invite button on Bob) |
| 2 | 22:07:48.53 → 22:08:49.50 | +2.8 s | 22:08:58.567, **+9.1 s** | `bce52a37…` +9.7 s | `1cf77442…` +9.4 s |
| 3 | 22:13:29.58 → 22:14:30.32 | +2.7 s | **FAIL: none by 22:32:23** (18 min), when step 4 began | not sent | not sent |

- **Cycle 1, PASS.**  Bob restarted his UDP transport twice on the return (ports 52273, then 55242); Bob logged
  `withdrawing 65f4d22d518ac435 on port 52273: it registered after its stop` 22:01:09.981, the same for port 47561
  22:01:10.001, and `withdrawing 69b3ed210090256c on port 47561: …` 22:01:10.059.  Alice resolved `65f4d22d518ac435
  (2)` at :52273 (22:01:09.971, before its withdrawal) and `(3)` at :55242 (22:01:10.977).  Alice's dials:
  `dialing e8178660 at 192.150.0.244:51876` (22:00:18, 22:00:48, no other address cached).  Her retransmission at
  22:01:12.859, the first after :55242 was cached, reached Bob there: his reply opened the path from :55242 and the
  session completed 22:01:13.005.
- **Cycle 2, PASS.**  Withdrawals: port 40393 (the `(2)`) 22:08:53.136, port 52625 22:08:53.314.  Alice resolved
  `(3)` at :53237 (22:08:53.247), nothing at a withdrawn port.  Her dials, 22:08:18 and 22:08:48: `at
  192.150.0.244:55242; its handshake also to 192.150.0.244:51876, 192.150.0.244:52273`.  :53237 was resolved while
  that dial was in flight, and the session came at the next round, 5.3 s later.
- **Cycle 3, FAIL.**  Bob: transport on ports 43066, then 38335; `(3)` on 38335 and `(2)` on 43066; `withdrawing
  65f4d22d518ac435 on port 43066: …` 22:14:33.891 and `… on port 41479: …` 22:14:33.943.  Alice: `[lan] resolved
  instance 65f4d22d518ac435 at 192.150.0.244:41479` 22:14:34.012, 69 ms after its withdrawal line (Alice's platform
  received its goodbye at 22:14:36.076), and no other instance of Bob's after it, neither `(3)` at :38335 nor Bob's
  next slot tokens `2671a92720518d99` (22:15:01) and `191cf67cd9e97d31` (22:30:01), which the Mac's `dns-sd -B`
  listed.  Her dials, every 30 to 40 s to 22:32: `at 192.150.0.244:41479; its handshake also to 52273, 55242, 53237`
  (and 51876 at first): all dead ports, never 38335.  Bob logged `deterministic initiator is 391b9330; waiting for its
  dial`.  The queued invites (`c6cb9cf6…`, `93fe5b02…`, `7ac7a3db…`) waited.
  - **Failing goal:** Alice's LAN session with Bob after Bob's Wi-Fi returns (cycle 3).
  - **Declarations / layer:** `_startBrowsing()` (`networking/lib/src/transport/lan_discovery_service.dart:85`):
    a found service is resolved (`unawaited(service.resolve(discovery.serviceResolver))`, `:92`), a resolved one goes
    to `_handleResolved`, and every other event is dropped (`default: break`, `:95`).  bonsoir_android 7.1.4,
    `BonsoirServiceDiscovery.resolveService` (`BonsoirServiceDiscovery.kt:234`): one resolver for the process
    (`isResolverBusy`, `:53`; `resolveQueue`, `:58`); a resolution waits in the queue while another runs (`:310`), and
    the next starts only when the running one calls back (`resolveNextInQueue`, `:320`).
  - **Suspected clause(s)**, from Alice's `dumpsys servicediscovery` at 22:31 (the mechanism UNVERIFIED beyond it):
    (a) Alice's platform found Bob's `65f4d22d518ac435 (2)` on 43066 at 22:14:33.996 and its goodbye 3 ms later; the
    layer's resolution of it started at 22:14:34.014 and never called back (`ResolutionListener serviceName=65f4d22d518ac435
    (2)`, `foundServices 0`, still pending at 22:31).  No `RESOLVE_SERVICE_SUCCEEDED` follows 22:14:33.999: each later
    found instance, Bob's included, waits behind it in bonsoir's queue.  (b) Bob's live `(3)` moved from :53237 to
    :38335 and reached Alice's platform as an update (`updatedCb: 2`, 22:14:33.789), not as a new instance; the layer
    drops bonsoir's `discoveryServiceUpdated` at `default: break`.  (c) Bob still puts two registrations on the link at
    each return (two transport restarts within 20 ms), which is what makes the `(2)` that is withdrawn as it is found.
- Recovery, outside step 3: none by itself through the 22:30 slot turn.  The LAN came back only in step 4, when Alice's
  own network change restarted her discovery.

### Alice's Wi-Fi off 60 s, then on (step 4)

Started from cycle 3's state: no LAN session.  Wi-Fi off 22:32:23.30, on 22:33:24.36 (Alice's clock).  Alice back on
the network 22:33:26.84 (+2.5 s).  She resolved Bob's current `191cf67cd9e97d31` at :38335 at 22:33:27.018, dialed
`at 192.150.0.244:38335` (no other address), and the session came at 22:33:27.214, **+2.9 s**.  Alice → Bob:
`c6cb9cf6…` (cycle 3's) and `41bab186…` sent 22:33:27.409/.435 (+3.1 s).  Bob → Alice: `93fe5b02…`, `7ac7a3db…` and
`5eb76bf1…` sent 22:33:27.506 to .536 (+3.2 s).  Alice's second transport restart (22:33:31.888, port 37578) dropped
the session and remade it at 22:33:32.014 (+7.7 s).  Alice logged `the responder renamed f7a092d149136430 on port
43525 to f7a092d149136430 (2)` and `withdrawing f7a092d149136430 on port 54293: it registered after its stop`
(22:33:27.658).  Bob resolved Alice's `(2)` at :43525 (22:33:27.918, before she left it) and nothing at a port she had
left.

### Same router

As in run 10, the phone that came back dialed the other over the WAN before its own public address was reflected again:
Alice `[udp-send] Associating e8178660 at 91.1.94.90:53237` 22:33:26.857 (Bob's public port of cycle 2) and `… :38335`
22:33:31.917, with handshake retransmissions over `wan` until `[udp-stale] No WAN traffic from e8178660…` 22:33:58.
Her reflections came at 22:33:28.987 and 22:33:38.992.  The LAN carried the session.  In Bob's three returns no WAN
dial to Alice appeared.

### Verdict

| Expectation | Verdict |
|---|---|
| LAN back within about the next heartbeat after Bob's Wi-Fi returns | cycles 1 and 2 PASS (6.6 s, 9.1 s); cycle 3 FAIL (none in 18 min) |
| No stale registration of Bob served after its withdrawal line | cycles 1 and 2 PASS; cycle 3 FAIL (:41479 resolved 69 ms after its withdrawal line) |
| Alice's Wi-Fi off and on, the same | PASS (2.9 s) |

At the end both phones are on "MoHo" with Wi-Fi and Bluetooth on, as at the start, and hold the regular app from
`a741c29f1` (APK `937dc619…`); Alice and Bob are friends, ping installed and joined.

## Device run 12: the LAN comes back, with the stall fix (2026-12-19)

The rerun of p2-networking-acts step 6 after `e8cb299ed` and `3de6327a9`: a browser whose instance is lost while its
resolution is outstanding is stopped and a new one started (`[lan] instance <name> lost while its resolution is
outstanding; browsing afresh`); a resolved instance that moves is followed (`[lan] instance <name> moved to <ip:port>`);
a failed browser start is retried at the heartbeat.  Regular app, Bluetooth off on both.  Times are the phones' clock
(the Mac's clock plus one hour; it passed midnight, so the run is on the phones' 2026-12-20); Bob's clock reads about
0.1 s ahead of Alice's.  Logs are kept outside the repository.

### Build and bench

- Regular app from `3de6327a9`: `bash tool/sync_glp_assets.sh`, `flutter build apk --profile -t lib/main_superapp.dart`,
  APK `4f87ebf58e953acb40c3486e10c4e5ad9466ecf23ad655165e553465071cebfa`, the same `base.apk` on both phones at the end.
  `services.json` named Dan's VM only (`bbae7bb3…` at `136.108.40.104:9516`) and `ward(W?, 120000)` stood in
  `home.vglp`/`home.glp` for the sync only, both restored byte for byte (`shasum -c`); no `GLP_DEBUGLOG`.  The bundle
  read from the APK: `build.txt` `3de6327a9…-dirty`, the VM-only `services.json`, 120000, `162.35.126.126` nowhere.
  `df -h /` 5.5 GB before the build.  The build's changes to three tracked files were undone by `git checkout`, the
  gitignored `assets/glp/` was put back to its pre-build tree (346 sha256 sums), and `glp_multiagent/build/app` was
  deleted after the install.
- Installed by `pm clear`, `uninstall`, `install -g`, `pm clear`.  Phones at the start: both on "MoHo" (Alice
  192.150.0.245, Bob 192.150.0.244), Wi-Fi on, Bluetooth on.  Bluetooth off on both from 00:18:34.
- Keys: Alice `436d0462…`, Bob `6876a937…`, befriended over the LAN (Open place, Alice's Befriend 00:21:38, Bob's Yes
  00:22:38, Close place).  Alice is the lower key, the LAN initiator, as in runs 10 and 11.  To get that order Alice was
  cleared twice more (her first keys `758d3b83…` and `99cb044c…` were higher than Bob's); Bob keeps them as known peers
  and retries them over the LAN throughout, which is noise only.
- ping trusted (compiler key `9f3163ad…`, which `sync_glp_assets.sh` printed for this build's `pingapp.glpw`) and
  installed on both; Alice invited Bob, and Bob joined (each ping tab lists the other).  The message each way is an
  Invite to ping (App name `ping`, Friend the other's key), queued at +41 to +42 s of each outage.  "Sent" below is the
  sender's `[queue] Sent queued message … to <peer>` for that message.  "LAN session" is Alice's `[session] Noise
  handshake complete on lan … with 6876a937`.
- After each cycle, 150 s after the Wi-Fi came back, the `ResolutionListener` entries under the app's client in the
  Active clients of `adb shell dumpsys servicediscovery` were counted on the phone that stayed on (Alice in cycles 1 to
  6, Bob in 7 and 8); and before each cycle too.

### Eight returns

| | Wi-Fi off → on (the toggled phone's clock) | LAN session | Alice → Bob sent | Bob → Alice sent | ResolutionListener before / after |
|---|---|---|---|---|---|
| Bob 1 | 00:29:06.428 → 00:30:06.337 | 00:30:10.644, **+4.3 s** | `65275d67…` +4.9 s | `14c21d3a…` +4.7 s | Alice 0 / 0 |
| Bob 2 | 00:33:05.653 → 00:34:05.157 | 00:34:09.796, **+4.6 s** | `639b40d6…` +5.3 s | `a0c42552…` +5.1 s | Alice 0 / 0 |
| Bob 3 | 00:36:56.254 → 00:37:56.225 | 00:38:01.525, **+5.3 s** | `3dc0b480…` +5.5 s | `fd52b314…` +5.6 s | Alice 0 / 0 |
| Bob 4 | 00:40:47.297 → 00:41:47.352 | 00:41:51.491, **+4.1 s** | `95d92616…` +4.7 s | `7baee9e4…` +4.5 s | Alice 0 / 0 |
| Bob 5 | 00:44:38.550 → 00:45:38.331 | 00:45:42.265, **+3.9 s** | `f8f4193e…` +4.5 s | `79da6a12…` +4.4 s | Alice 0 / 0 |
| Bob 6 | 00:48:29.432 → 00:49:29.433 | 00:49:35.196, **+5.8 s** | `a8597ffc…` +6.4 s | `6ff2f625…` +6.2 s | Alice 0 / 0 |
| Alice 7 | 00:52:28.055 → 00:53:27.089 | 00:53:29.886, **+2.8 s** | `071a8be8…` +3.1 s | `c0fe6d53…` +3.5 s | Bob 0 / 0 |
| Alice 8 | 00:56:18.244 → 00:57:18.099 | 00:57:21.949, **+3.8 s** | `c22440e1…` +4.1 s | `1c16aec6…` +4.6 s | Bob 0 / 0 |

- The returning phone logged `Network changed` 2.4 to 2.9 s after its Wi-Fi came on, and restarted its UDP transport
  twice within 20 ms, as in run 11.
- **Restart lines (Alice):** `[lan] instance d5c20acb1d6a303f (2) lost while its resolution is outstanding; browsing
  afresh` at 00:34:08.835 (cycle 2) and at 00:38:00.052 (cycle 3).  After each, Bob's live instance was resolved within
  0.06 s: `d5c20acb1d6a303f (3) at 192.150.0.244:40284` 00:34:08.889; `(3) at :45788` 00:38:00.087.  No other
  `browsing` line (afresh failed, failed, is off, starting again) in either log.
- **`moved to` lines.**  Alice: `[lan] instance d5c20acb1d6a303f (3) moved to 192.150.0.244:45788` 00:37:59.856 (cycle
  3), `… (3) moved to 192.150.0.244:36666` 00:41:51.283 (cycle 4), `[lan] instance 4edeb36beb9c401d (3) moved to
  192.150.0.244:40766` 00:49:34.091 (cycle 6); each was the port the session then came on.  Bob, of Alice's instance:
  `417f6c725bc383fb moved to 192.150.0.245:57760` 00:53:30.599 (cycle 7) and `… to 192.150.0.245:38741` 00:57:21.839
  (cycle 8), each a port Alice had withdrawn 0.2 s before.  Bob also logged his own instance's move, `d5c20acb1d6a303f
  (3) moved to 192.150.0.244:36666` 00:41:51.367.
- **ResolutionListener:** 0 before and after every cycle on the phone counted, and 0 on both at the end.  Every
  `Register a ResolutionListener` since the install in the dumps' histories (41 on Alice, 19 on Bob) is followed by
  `RESOLVE_SERVICE_SUCCEEDED`: no platform resolution hung.
- **Withdrawals and ` (n)` names, Bob's returns** (Bob's log; then what Alice resolved):
  - 1: `(2)` on 39222, `(3)` on 57882; withdrawn 39222, 52311 (`d5c20acb…`) and 52311 (`4714b0c4…`, the previous slot
    token).  Alice: `(2)` :39222, `(3)` :57882, `d5c20acb…` :52311, `4714b0c4…` :52311.
  - 2: `(2)` on 51348, `(3)` on 40284; withdrawn 51348, 45031.  Alice: the `(2)` lost (browsing afresh), `d5c20acb…`
    :45031, `(3)` :40284.
  - 3: `(3)` on 45788, `(2)` on 60634; withdrawn 49506, 60634.  Alice: `(3)` moved to :45788, `d5c20acb…` :49506, the
    `(2)` lost (browsing afresh), `(3)` :45788.
  - 4: `(2)` on 45944, `(3)` on 36666; withdrawn 45944, 51420.  Alice: `(2)` :45944, `(3)` moved to :36666,
    `d5c20acb…` :51420.
  - 5 (Bob's slot token turned to `4edeb36beb9c401d` at 00:45): `(2)` on 33412, `(3)` on 51843; withdrawn 52441
    (`4edeb36b…`), 33412, 52441 (`d5c20acb…`).  Alice: `4edeb36b…` :52441, `(2)` :33412, `d5c20acb…` :52441, `(3)`
    :51843.
  - 6: `(2)` on 47110, `(3)` on 40766; withdrawn 35854, 47110.  Alice: `4edeb36b…` :35854, `(2)` :47110, `(3)` moved
    to :40766.
- **Alice's returns** (Alice's log; then what Bob resolved): 7: `417f6c725bc383fb (2)` on 54354, withdrawn 57760; Bob:
  `(2)` :54354, moved to :57760, then :50027 after Alice's second restart.  8: `(2)` on 43254, withdrawn 38741; Bob:
  moved to :38741, `(2)` :43254, then :40968.
- **Alice's handshake addresses** (`[lan] dialing 6876a937 at A; its handshake also to …`).  After each of Bob's
  returns she dialed the first instance she resolved, and every earlier address of Bob's: cycle 1 `:39222` also
  `:53249`; 2 `:45031` also 53249, 39222, 57882, 52311; 6 `:35854` also twelve earlier ports.  In cycles 3, 4 and 5 no dial line
  came after the Wi-Fi returned (the last was the heartbeat's, 0.9 to 10.1 s before the session), and the session came
  on the port just resolved (`:45788`, `:36666`, `:51843`).  In cycles 7 and 8: `:40766` alone, twice (once per
  transport restart).  The list of Bob's addresses grows by one or two dead ports every return (twelve besides the
  dialed one at cycle 6); only 53249 and 52311 left it, at cycle 5, after Bob's slot token turned.
- **Alice's second transport restart dropped the session** in both of her returns, and it was remade at once: 7:
  dropped 00:53:34.536, remade 00:53:34.706 (+7.6 s); 8: dropped 00:57:25.761, remade 00:57:25.926 (+7.8 s).  As in
  run 11, she also dialed Bob over the WAN (`[udp-send] Associating 6876a937 at 91.1.94.90:40766` 00:53:34.568), with
  handshake retransmissions over `wan` until `[udp-stale] No WAN traffic from 6876a937…` 00:54:01.400.
- **Resolved within 0.2 s after a withdrawal line.**  Alice resolved Bob's withdrawn ports `:52311` (1), `:45031`
  (2), `:49506` (3), `:51420` (4), `:52441` twice (5) and `:35854` (6) 0.0 to 0.2 s after Bob's withdrawal line,
  within the clocks' 0.1 s offset and the goodbye's flight.  None hung, and none delayed the session.

### Verdict

| Expectation | Verdict |
|---|---|
| The LAN back within about the next heartbeat in every return | PASS: 3.9 to 5.8 s in Bob's six returns, 2.8 and 3.8 s in Alice's two |
| No return stalls | PASS: every queued message went 3.1 to 6.4 s after the Wi-Fi came on |
| ResolutionListener count grows by at most one per restart line | PASS: two restart lines, the count stayed 0 |

At the end both phones are on "MoHo" with Wi-Fi and Bluetooth on, as at the start (Bluetooth on again at 01:00:42),
and hold the regular app from `3de6327a9` (APK `4f87ebf5…`); Alice and Bob are friends, ping installed and joined.

## Device run 13: no network with Wi-Fi off, and one restart per return (2026-12-20)

p2-lan-loss in full, then p2-networking-acts step 6's returns again, after `9c9d40488`, `171ea1522` and `c0966c7a6`: the
fingerprint leaves out loopback and link-local, so with Wi-Fi off and no SIM it is null and the layer reports no
network; a Wi-Fi return restarts UDP once.  Regular app, Bluetooth off on both from 02:23:57 to 03:12:57.  Times are
the phones' clock (the Mac's plus one hour); Bob's clock reads about 0.14 s ahead of Alice's.  Logs are kept outside the
repository.

### Build and bench

- Regular app from `c0966c7a6`, built as in run 12: `bash tool/sync_glp_assets.sh`, `flutter build apk --profile -t
  lib/main_superapp.dart`, APK `a78c6c14862ba36c97c23f437a04b9ecf689e2b13c327bc9965f206bf3258051`, the same `base.apk`
  on both phones at the end.  `services.json` named Dan's VM only and `ward(W?, 120000)` stood for the sync only, both
  restored byte for byte (`shasum -c`); no `GLP_DEBUGLOG`.  The bundle read from the APK: `build.txt`
  `c0966c7a6…-dirty`, the VM-only `services.json`, 120000, `162.35.126.126` nowhere.  `df -h /` 5.2 GB before the build
  and 3.8 GB right after it, 5.0 GB once `glp_multiagent/build/app` was deleted after the install.  The build's three
  tracked changes undone by `git checkout`, `assets/glp/` put back (346 sha256 sums).
- Installed by `pm clear`, `uninstall`, `install -g`, `pm clear`.  Phones at the start: both on "MoHo" (Alice
  192.150.0.245, Bob 192.150.0.244), Wi-Fi on, Bluetooth on, no SIM.
- Keys: Alice `12b32962…`, Bob `7814ca8d…`; Alice the lower key, the LAN initiator (Alice cleared twice more for it: her
  keys `80694b36…` and `eff9df57…` were higher).  Befriended over the LAN (Alice's Befriend 02:27:15, Bob's Yes
  02:28:00), ping trusted (compiler key `139dac28…`, printed by this build's sync for `pingapp.glpw`) and installed on
  both, Alice's Invite and Bob's "yes" on the "invites you" card (02:35:48); each ping tab then listed the other.
- Two slips of mine at setup, neither sending an act the run relied on: Bob's tap at 02:32:19 on the Invite button of
  the Invitation card sent Alice one message (its content is not in the log) and joined nothing; Bob's tap at 02:34:36 landed on a screen already
  scrolled past the yes button and did nothing.

### p2-lan-loss, first attempt: void (my bench)

My script pressed Home and force-stopped both apps 50 ms apart (02:37:02.15 and 02:37:02.20), before the app's save
on going to the background (the runtime saves only then, `agent_runtime.dart:1238`); both agents opened at 02:37:08
with no friend and no ping, and each ignored the other's instance (`[lan] unmatched instance … ignored (lan
trust=closed)`), so no LAN session formed and Home showed no people card.  Not a fault of the code: the keys were kept
(the identity store), the person's state was never saved.  Its "no network" lines stand and agree with the second
attempt: Bob's Wi-Fi off 02:38:05.635, `Network lost — UDP connections will fail` 02:38:06.484, `[local-network]
80a06dbf… -> null (prefixes: 127.0.0.0/24, ::/64, fe80::/64)` 02:38:06.488; on 02:39:05.348, `[local-network] null ->
80a06dbf…` 02:39:07.778 (+2.4 s), one `Disposing UDP transport`, reflection `null → 91.1.94.90:54379` 02:39:09.787.
Alice and Bob were befriended again (02:45:46 / 02:45:59), ping trusted, installed, invited and joined again
(02:49:53).

### p2-lan-loss, second attempt

"Go Home, then close the app" waited for the save: Home, then force-stop 4.4 s later, both at 02:51:08 to 02:51:12 and
Bob's at step 4.  Home's people card was read every 3 s on both phones.

1. **PASS.**  Opened 02:51:16.0 (Alice) and 02:51:16.6 (Bob).  Alice `[lan] recognized known peer 7814ca8d at
   192.150.0.244:50035` and `UDP peer connected: lan/7814ca8d…` 02:51:20.805, handshake 21.309, `[attest] 7814ca8d
   attested` 21.535; Bob `recognized known peer 12b32962` 21.434, handshake 21.439, attested 21.579 (5.5 s).  Under
   closed trust: Bob's `[lan] unmatched instance a40fb8e9b697207f ignored (lan trust=closed)` 02:51:20.308, the same
   instance recognized as Alice's 1.1 s later.  Home "Friend · Connected" on both from 02:51:22.
2. **PASS.**  Bob's Wi-Fi off 02:52:13.403.  Bob at once: `Network lost — UDP connections will fail` 02:52:14.286 and
   `[local-network] 80a06dbfd7130b854964b67548da0d8e -> null (prefixes: 127.0.0.0/24, ::/64, fe80::/64)` 02:52:14.288
   (+0.9 s): `onNetworkChanged(80a06dbf…, null)`, called just after that log (`grassroots_network.dart:2118`);
   `onConnectivityStatusChanged(91.1.94.90:50035, null)` is not logged, and is read from the code: "Network lost"
   follows `_clearDiscoveredPublicConnectivity`, which calls it where an address stood (`:2218`, `:2253-2257`).  No UDP
   restart.  Bob `[udp-stale] No LAN traffic from 12b32962… for 20s` and `UDP peer disconnected: lan/12b32962…`
   02:52:27.202 (+13.8 s); Alice the same of Bob 02:52:36.539 (+23.1 s).  `lan.onPeerLost` is not in logcat.  No runtime
   error.  Home: Bob "Friend · Not connected" from 02:52:28, Alice from 02:52:38; Home shows nothing else of the network
   (no banner; the status bar's Wi-Fi icon goes).
3. **PASS.**  Bob's Wi-Fi on 02:53:13.377.  Bob `Network changed: [ConnectivityResult.wifi] … — restarting UDP
   transport` 02:53:15.941, `[local-network] null -> 80a06dbf…` 02:53:15.943 (+2.6 s, the same N), one `Disposing UDP
   transport` (02:53:15.951), `Public address updated via reflection: null → 91.1.94.90:41341` 02:53:17.764 (+4.4 s).
   Alice recognized Bob at :41341 02:53:17.037, handshake 17.393, attested 17.512 (+4.1 s); Bob attested Alice
   17.763 (+4.4 s).  Home "Friend · Connected" again at 02:53:16 (Alice) and 02:53:19 (Bob).
4. **PASS.**  Bob Home 02:54:13.424, force-stop 02:54:17.832.  Alice `[udp-stale]` and `UDP peer disconnected:
   lan/7814ca8d…` 02:54:46.539 (28.7 s after the close); Home "Not connected" from 02:54:46.
5. **PASS.**  Bob opened 02:55:13.451.  Both `[session] Noise handshake complete on lan` 02:55:26.6 to 26.75, attested
   02:55:26.775 and 02:55:27.028 (13.3 to 13.6 s); Home "Friend · Connected" at 02:55:25 (Alice) and 02:55:29 (Bob).  The ping tab is not drawn
   on either Home after a restart (as in run 10), though the agents hold ping.

### Bob's Wi-Fi three times, Alice's once (Bluetooth off; a message queued each way in each outage)

| | Wi-Fi off → on | LAN session (Alice's handshake) | Alice → Bob sent | Bob → Alice sent | UDP restarts on the returning phone | ResolutionListener before / after |
|---|---|---|---|---|---|---|
| Bob 1 | 02:56:52.539 → 02:57:52.453 | 02:57:56.822, **+4.4 s** | `2079bc86…` +4.9 s | `3577660a…` +4.9 s | 1 | Alice 0 / 0 |
| Bob 2 | 03:00:33.604 → 03:01:33.259 | 03:01:37.518, **+4.3 s** | `e01b7c07…` +4.9 s | `3a34f8c1…` +4.7 s | 1 | Alice 0 / 0 |
| Bob 3 | 03:04:14.375 → 03:05:14.353 | 03:05:18.622, **+4.3 s** | `de18b90f…` +4.9 s | `58991401…` +4.7 s | 1 | Alice 0 / 0 |
| Alice 4 | 03:07:55.323 → 03:08:55.205 | 03:08:58.144, **+2.9 s** | `4cce7cf4…` +3.3 s | `531e609b…` +3.7 s | 1 | Bob 0 / 0 |

- Each message is an Invite to ping queued at +41 to +42 s of the outage; "sent" is the sender's `[queue] Sent queued
  message <id>`, the same id as its `Queued` line in the outage.
- Each return: `Network changed: [ConnectivityResult.wifi] … — restarting UDP transport` 2.3 to 2.9 s after Wi-Fi on,
  `[local-network] null -> 80a06dbf…` within 0.03 s of it, and one `Disposing UDP transport`; no `Local network
  changed … restarting` line.  Each Wi-Fi off: `Network lost` and `… -> null` 0.8 to 1.0 s after it, and no restart.
- No ` (n)` name in either log all run; no `withdrawing` line.  One `browsing afresh` in the whole run, at an app start,
  not a return: Alice `[lan] instance c20b58d9c3ee7c37 lost while its resolution is outstanding; browsing afresh`
  02:51:19.600, the same instance resolved at Bob's live port 1.2 s later.  Run 12 had two in its six returns of Bob's.
- `moved to`: Alice of Bob's instance in each of Bob's returns, at the port the session came on (:53701, :46714,
  :37951); in Alice's return, both phones logged Alice's instance `86d5eef85fa9ecf6` moved to :40231, her new port.
- Alice's return kept its session: with one restart it was not dropped and remade, as it was in run 12.
- ResolutionListener under the app's client: 0 on both before the cycles, 0 on the phone that stayed on before and
  150 s after each cycle, 0 on both at the end; every one of the 40 registrations in the dumps' histories ended
  `RESOLVE_SERVICE_SUCCEEDED`.
- As in runs 10 to 12, the returning phone dialed the other over the WAN (`[udp-send] Associating … at
  91.1.94.90:<port>`) until `No WAN traffic … for 20s`; the LAN carried the session.

### Verdict

| Expectation | Verdict |
|---|---|
| p2-lan-loss 1 to 5 (second attempt) | PASS, all five; the "no network" clause of 2 and 3 now holds: `N -> null` 0.9 s after Wi-Fi off, `null -> N` 2.6 s after it came back, the same N |
| One UDP restart per return | PASS: one in each of the four returns, and in the lan-loss return |
| `browsing afresh` rarer than run 12 | PASS: none in the four returns (run 12: two in six); one at an app start |
| The LAN back within about the next heartbeat | PASS: 4.3 to 4.4 s for Bob's returns, 2.9 s for Alice's |

At the end both phones are on "MoHo" with Wi-Fi and Bluetooth on, as at the start, and hold the regular app from
`c0966c7a6` (APK `a78c6c14…`); Alice and Bob are friends, ping installed and joined (its tab not drawn since the
restarts).

## Device run 14: dead LAN addresses dropped, a new address dialled at once (2026-12-20)

p2-lan-loss in full, then p2-networking-acts step 6's returns again, after `b7f6fd9c0` and `9fc248676`: a LAN address
is dropped after 3 handshake rounds in a row reach it unanswered, any datagram from it clearing the count, and a newly
resolved address of a peer with no session is sent the handshake at once.  Regular app built from `9fc248676`;
Bluetooth off on both from 16:49:47 to 17:32:45.  Times are Alice's phone clock (the Mac's plus one hour); Bob's clock
reads 0.295 s ahead of hers, and his times below are converted to hers unless marked "Bob's clock".  Logs are kept
outside the repository.

### Build and bench

- Regular app from `9fc248676`, built as in run 13: `bash tool/sync_glp_assets.sh`, `flutter build apk --profile -t
  lib/main_superapp.dart`, APK `6b005d8ca2d4e4a1f89deb33611858e585b2c6691d32d0e2ff5acc9b0fd4abed`, the same
  `base.apk` on both phones after the install and at the end.  `services.json` named Dan's VM only and
  `ward(W?, 120000)` stood for the sync only, both restored byte for byte (`shasum -c`); no `GLP_DEBUGLOG`.  The bundle
  read from the APK: `build.txt` `9fc248676…-dirty`, the VM-only `services.json` (bundle/0152), 120000 and no 3600000
  in `home.glp` (bundle/0145), `162.35.126.126` nowhere.  `df -h /` 4.2 GB before the build, 2.8 GB right after it,
  4.0 GB once `glp_multiagent/build/app` was deleted after the install.  The build's three tracked changes undone by
  `git checkout`, `assets/glp/` put back (346 sha256 sums).
- Installed by `pm clear`, `uninstall`, `install -g`, `pm clear`.  Phones at the start: both on "MoHo" (Alice
  192.150.0.245, Bob 192.150.0.244), Wi-Fi on, Bluetooth on, no SIM.
- Keys: Alice `b7d6ba94…`, Bob `e70adfc0…`; Alice the lower key, the LAN initiator (both phones cleared again until
  she was).  Befriended over the LAN (Alice's Befriend 16:59:15, Bob's Yes 16:59:36), Close place, ping trusted
  (compiler key `28d86bba…`, printed by this build's sync for `pingapp.glpw`) and installed on both, Alice's Invite
  (17:02:38) and Bob's "yes" on the "invites you" card (17:03:08); each ping tab then listed the other.
- Before the first force-stop both apps went Home and saved: `person.state` written 17:03:53.26 (Alice) and
  17:03:53.55 (Bob's clock), force-stops at 17:03:57.27 and 17:03:57.59.

### p2-lan-loss

1. **PASS.**  Opened 17:04:00.742 (Alice) and 17:04:01.27.  Both first logged the other's instance `unmatched … ignored
   (lan trust=closed)`, then `recognized known peer`.  Alice dialed Bob at :56364 (his port before the restart, still
   resolved) 17:04:05.584; his instance resolved at :59032 at 05.638 and Alice logged `e70adfc0 resolved at
   192.150.0.244:59032 while its handshake is in flight at 192.150.0.244:56364; sent there at once`; `Noise handshake
   complete on lan 192.150.0.244:59032` 17:04:06.038 (+5.3 s from her opening), attested 06.249; Bob's session
   17:04:06.04, attested 06.18.
2. **PASS.**  Bob's Wi-Fi off 17:04:58.07.  Bob `Network lost` and `[local-network] 80a06dbf… -> null (prefixes:
   127.0.0.0/24, ::/64, fe80::/64)` at 17:04:58.85 (+0.8 s); `onConnectivityStatusChanged` is not logged (as in run
   13).  No restart.  Bob's `UDP peer disconnected: lan/b7d6ba94…` 17:05:11.86 (+13.8 s), Alice's of Bob 17:05:21.290
   (+23.2 s).  `lan.onPeerLost` not in logcat.  No runtime error (Bob only `Send failed … Network is unreachable` and
   `[auto-udp] Proactive UDP connection … failed`).  Home: Bob "Friend · Not connected" by 17:05:16, Alice from 17:05:26.
3. **PASS.**  Wi-Fi on 17:05:57.535.  Bob `Network changed … restarting UDP transport` 17:06:00.35 (+2.8 s),
   `null -> 80a06dbf…` (the same N), one `Disposing UDP transport`, reflection `null → 91.1.94.90:60572` 17:06:02.30
   (+4.8 s).  Alice: Bob's instance `moved to 192.150.0.244:60572` 17:06:01.247, dialed at 01.248, session 01.469
   (+3.9 s), attested 01.559; Bob's session +3.8 s.  Home "Connected" at 17:06:00 (Bob) and 17:06:05 (Alice).
4. **PASS.**  Bob Home 17:06:57.53, force-stop 17:07:02.01.  Alice `UDP peer disconnected: lan/e70adfc0…` 17:07:21.290
   (19.3 s after the close); Home "Not connected" from 17:07:21.
5. **PASS.**  Bob opened 17:07:57.82.  Alice resolved his new instance at :42977 at 17:07:59.430 and sent the handshake
   in the same millisecond (`[lan] dialing e70adfc0 at 192.150.0.244:42977`, an ordinary dial: the path to his old port
   :60572 had been dropped at 17:07:56.307, so none stood, and the "at once" line had nothing to bypass).  Session
   17:08:02.604: 3.2 s after the resolution, 4.8 s after his opening (run 13: about 12 s late).  The 3.2 s are Bob's:
   his layer dropped Alice's IK first message twice, `refused by the trust level`, at 17:08:01.33, until it recognized
   her at 17:08:02.45 and completed at once.  Home "Friend · Connected" at 17:08:04 (Alice) and 17:08:06 (Bob); the
   friendship is intact on both screens.  The ping tab is not drawn after the restarts (as in runs 10 and 13).

### Bob's Wi-Fi four times, Alice's once (Bluetooth off; a message queued each way in each outage)

| | Wi-Fi off → on | Alice's LAN session | Alice → Bob sent | Bob → Alice sent | Handshake to the new address | Dropped |
|---|---|---|---|---|---|---|
| Bob 1 | 17:09:20.354 → 17:10:19.645 | 17:10:23.235, **+3.6 s** | none queued (my bench) | `648b22fa…` +3.9 s | at once, 43 ms before the session | :42977, dead |
| Bob 2 | 17:13:00.748 → 17:14:00.476 | 17:14:04.242, **+3.8 s** | `f3506fb6…` +4.5 s | `9a9e66b9…` +4.1 s | at once, 64 ms before | :59386, dead |
| Bob 3 | 17:16:41.605 → 17:17:41.565 | 17:17:45.572, **+4.0 s** | `ec4193d7…` +4.5 s | `0019934b…` +4.4 s | dial on resolving (no path stood), 0.2 s before | :49264, in the outage |
| Bob 4 | 17:20:22.597 → 17:21:22.455 | 17:21:25.901, **+3.4 s** | `50541a1f…` +4.0 s | `f984c795…` +3.8 s | at once, 48 ms before | :59796, dead |
| Alice 5 | 17:24:03.631 → 17:25:03.413 | 17:25:06.342, **+2.9 s** | `02f5a125…` +3.1 s | `b3d3263d…` +3.1 s | dial on resolving, 0.2 s before | none |
| Bob 6 | 17:28:02.698 → 17:29:02.572 | 17:29:06.188, **+3.6 s** | `c2e4fcef…` +4.2 s | `406202a1…` +3.9 s | at once, 50 ms before | :53572, dead |

- Each message is an Invite to ping queued in the outage; "sent" is the sender's `[queue] Sent queued message <id>`.
  In Bob 1 my Home poller's screen dumps and swipes upset both invite scripts: Alice's refused to send, and Bob's tap
  landed on the Invitation card's Invite button, which queued one message to Alice (`648b22fa…`).  Bob 6 was added so
  that four of Bob's returns carry a message each way.
- `its handshake also to …`: one line in the whole run, Alice's heartbeat dial in lan-loss step 2 (17:05:31.288, at
  :59032, also to :56364: one address).  Every dial in the six returns and in lan-loss steps 3 and 5 named one address
  and no other.  The list did not grow (run 12: to 12 addresses).
- `[lan] e70adfc0 did not answer at … 3 handshakes in a row; dropped`, all on Alice, none on Bob: :56364 17:05:46.308
  (Bob's port before his app's restart at 17:04:01; dead); :59032 17:05:56.305 (Bob's port while his Wi-Fi was off; he
  closed it 4.1 s later at his UDP restart); :60572 17:07:56.307 (Bob's app closed; dead); :42977 17:10:23.235, :59386
  17:14:04.242, :59796 17:21:25.901 and :53572 17:29:06.189 (each Bob's port before a return, closed 0.9 to 1.2 s
  before the drop; dead); :49264 17:17:36.305 (Bob's port while his Wi-Fi was off; he closed it 8.0 s later).  No
  address Bob answered at afterward was dropped.
- Each return restarted UDP once on the returning phone (Bob six `Disposing UDP transport` in six returns, Alice one in
  one).  No ` (n)` name, `browsing afresh`, `withdrawing` or `renamed` line from 17:04 on.  ResolutionListener under the
  app's client: 0 before and 150 s after each cycle on the phone that stayed on.

### Verdict

| Expectation | Verdict |
|---|---|
| p2-lan-loss 1 to 5 | PASS, all five |
| Step 5: the handshake to Bob's new address at once | PASS: sent in the same millisecond as the resolution, by the ordinary dial (the dead path had already been dropped); the session 3.2 s later, held by Bob's start (run 13: about 12 s) |
| The handshake's address list no longer grows across returns | PASS: one address in every dial, one extra once in the run |
| Dead addresses dropped after 3 unanswered rounds | PASS: eight drops, each of a port Bob had left or could not be reached at; no live address dropped |
| The LAN and the messages back within about the next heartbeat | PASS: session +3.4 to 4.0 s for Bob's returns, +2.9 s for Alice's; messages +3.1 to 4.5 s |

At the end both phones are on "MoHo" with Wi-Fi and Bluetooth on, as at the start, and hold the regular app from
`9fc248676` (APK `6b005d8c…`); Alice and Bob are friends, ping installed and joined (its tab not drawn since the
restarts).  `7afc89931`, committed on the branch during this run, changes the count (a peer answering nowhere keeps
every address); it was not built or run here.

## Device run 15: a kill keeps the friends, the tab comes back, the silent peer's addresses kept (2026-12-20)

Three changes tested on phones: the agent's state saved after each cycle that changes it (`6b83b9511`, `87dc12b19`;
audit issue #322, pending Udi); Home showing each installed mini-app's tab after a restart (`45dced7de`, `7ef3ebea7`,
`2bd58b7cb`); a peer answering nowhere keeping every cached LAN address (`7afc89931`).  Regular app built from
`87dc12b19`.  Times are Alice's phone clock (the Mac's plus one hour); Bob's clock reads 0.34 s ahead of hers, and his
times below are converted to hers unless marked "Bob's clock".  Logs are kept outside the repository.

### Build and bench

- Regular app from `87dc12b19`: `bash tool/sync_glp_assets.sh`, `flutter build apk --profile -t lib/main_superapp.dart`
  under the Flutter lock, APK `20350c73a287704f23ac9f5109742d1761b3772e10b1129bf889ac30041be53a`, the same `base.apk` on
  both phones after the install and at the end.  `services.json` named Dan's VM only and `ward(W?, 120000)` stood for
  the sync only, both restored byte for byte (`shasum -c`); no `GLP_DEBUGLOG`.  The bundle read from the APK:
  `build.txt` `87dc12b19…-dirty`, the VM-only `services.json` (bundle/0152), 120000 and no 3600000 in `home.glp`
  (bundle/0145), `162.35.126.126` nowhere.  `df -h /` 4.1 GB before the build, 2.7 GB right after it, 4.1 GB once
  `glp_multiagent/build` was deleted after the install.  ping's compiler key, printed by this build's sync:
  `c05c56a9…`.
- Installed by `pm clear`, `uninstall`, `install -g`, `pm clear`.  Phones at the start: both on "MoHo" (Alice
  192.150.0.245, Bob 192.150.0.244), Wi-Fi on, Bluetooth on, no SIM.
- Three pairs of keys, each from a fresh start: `c14ee217…`/`f3e09a25…` (Alice/Bob) for the kill, `4588a3f8…`/
  `979e96a8…` for ping, `0c53d58a…`/`7719e5da…` for the silent peer; Alice the lower key each time.

### The kill keeps the friends

_Since 2026-12-24 this result no longer holds: Dan withdrew audit issue #322, and `6b83b9511` and `87dc12b19` are reverted.
The state is saved when the app goes to the background and at no other time (IGLP, "Persistence"), so what was done
since the last save is lost at a kill in the foreground.  The record below stands as run._

Alice's Befriend over the LAN; Bob's Yes 20:39:36.8.  `person.state` written 20:39:37.260 (Alice) and 20:39:37.21
(Bob), with no Home press.  Both screens showed "· Friend ·" at the first screen read after the Yes (finished
20:39:39.43 and 39.33); `am force-stop` of both, in the foreground, 0.1 and 0.2 s later (Alice 20:39:39.54, Bob
20:39:39.53): 2.8 s after the Yes.  Restarted 20:39:56: both Homes "Friend · Connected", the LAN session at 20:40:02.2.
**PASS.**  No save line is in logcat (no `SAVED` or `INIT:` line all run); the save is read from `person.state`'s time.

### Ping and its tab

Ping trusted and installed on both; Alice's Invite 20:53:55.19, sent at once (`Sending via BLE` 20:53:55.297); Bob's
"yes" 20:54:43.7; each ping tab then listed the other.  `person.state` written 20:54:45.48 and 20:54:45.04; force-stop
of both in the foreground 20:55:20.91 (Alice) and 20:55:20.96 (Bob); restarted 20:55:28.5.

- The ping tab is on Home on both after the restart.  **PASS** (runs 10, 13 and 14: missing).
- Its thread on both: "Opening ping…" and nothing else (20:56:01 and 20:56:05), as expected.
- Alice's Invite again (20:56:56.95; the Invite form offered no "ping" chip, so the name was typed): her state written
  20:56:57.09, and no message sent: no `[queue]` or `Sending via` line on either phone through 20:58:50, no "invites
  you" card on Bob.  The thread does not fill.  **FAIL.**
- The same after every restart seen in this run: after the kill above (ping installed after the restart; Alice's
  Invite 20:43:31 and 20:45:41, Bob's 20:47:46.6: nothing sent by either phone from the restart to 20:48:50); after a
  restart from the save at Home (running mark cleared; Alice's Invite 21:00:47.68: nothing sent); and Bob after his
  restart below (his Invites 21:20:31.2 and 21:23:57.3: nothing queued).  Before a restart every Invite was sent at
  once.  In run 14 (`9fc248676`) Invites after a restart were queued and sent.

Failing goal: on an agent restored at a restart, the person's act `invite(ping, Friend)` (home.glp, `serve/8` →
`invite_act/10` → `msg(person, Id, invite(App, Friend))`) is expected to reach agent.glp's `invite_admitted(yes, …)`
and `send_os(msg(Friend, invite(Src, InvSig, Theirs)), Outs, Outs1)`; nothing reaches the layer.  Type and procedure
declarations: `procedure invite_step(AppLookup?, Key?, Constant?, Key?, UserInStream?, NetInStream?, OutputsList?,
Host?).`; `procedure invite_admitted(Decision?, Module?, Key?, Constant?, Key?, UserInStream?, NetInStream?,
OutputsList?, Host?).`; core/self.glp `procedure app_filter(Constant?, Stream(AppEvent)?, PersonIn(Opaque),
Stream(AppDraw), Stream(AppEvent)).` and `split_grants/4`'s refresh clause (`45dced7de`).  Suspected clause(s):
UNVERIFIED; not traced in the REPL.  Candidates: `invite_step(missing, …)`, where `app_module/4` does not find ping in
the restored agent (consistent with the missing "ping" chip after a restart, not with the kill pair, where ping was
installed after the restart); or the person's commands not reaching the restored agent's `UserIn`.  The restored
agent does send on network events (Bob, 21:20:36.24 Bob's clock, after Alice's Invite arrived).

### The silent peer

Bluetooth off on both from 21:14:57 to 21:27:23.  The LAN session stood at Bob's 192.150.0.244:43994.  Bob's app force-stopped
21:15:34.1 (his Wi-Fi on), restarted 21:18:34.50.

- Alice: `udp-stale` 21:15:49.711; her heartbeat dialled :43994 at 21:15:59.707, 21:16:29.711, 21:17:09.707,
  21:17:39.706 and 21:18:09.707, each with three retransmissions, none answered; no `dropped` line.  At Bob's return
  she dialled his new :48386 with `its handshake also to 192.150.0.244:43994`: the address kept.  **PASS.**
- Bob's return: Alice resolved :48386 at 21:18:36.516 and dialled in the same millisecond; Bob refused her IK message 1
  three times by trust at 21:18:38.69, until his known peers were loaded; the session 21:18:40.980: 6.5 s after his
  restart, 4.5 s after the resolution.

| | Wi-Fi off → on (Bob) | Alice's LAN session | Alice → Bob sent | Bob → Alice | Dial at the return |
|---|---|---|---|---|---|
| 1 | 21:19:27.155 → 21:20:31.391 | 21:20:35.299, **+3.9 s** | `1f520820…` 21:20:35.890, +4.5 s | not queued (above) | :33137, also :43994, :48386 |
| 2 | 21:23:17.728 → 21:24:17.532 | 21:24:21.454, **+3.9 s** | `941d0975…` 21:24:22.410, +4.9 s | not queued (above) | at once to :56704, 58 ms before the session |

- Outage 1 lasted 64 s, not 60 (my bench: the invite scripts ran long); both Invites were made in the outage.
- The one `dropped` line of the run: Alice, 21:24:21.454, `7719e5da did not answer at 192.150.0.244:43994 3
  handshakes in a row; dropped`.  :43994 was Bob's port before his app's force-stop, dead since 21:15:34.  It was
  dropped after the third round Bob answered at another address (21:18:40, 21:20:35, 21:24:21); the five rounds he
  answered nowhere and the two outage dials counted nothing.  No live address was dropped.
- The handshake's extra addresses: one at Bob's return, two in each Wi-Fi cycle (:43994 and :48386, both dead); no
  dial came after the drop.

### Verdict

| Expectation | Verdict |
|---|---|
| A kill 2.8 s after the befriend, in the foreground, keeps the friendship on both | PASS |
| The ping tab on Home after a restart | PASS on both; the thread "Opening ping…" |
| After a restart, Alice's Invite again fills the thread | FAIL: no Invite is sent by an agent restored at a restart |
| A peer answering nowhere keeps its address | PASS: five unanswered rounds in 3 min, :43994 kept |
| Bob's return after 3 min | session 6.5 s after his restart, 4.5 s after the resolution |
| The two Wi-Fi returns | session +3.9 s each; Alice's messages +4.5 and +4.9 s; Bob's not queued |
| Dropped addresses | one, :43994, dead; no live address dropped |

At the end both phones are on "MoHo" with Wi-Fi and Bluetooth on, as at the start, and hold the regular app from
`87dc12b19` (APK `20350c73…`); Alice `0c53d58a…` and Bob `7719e5da…` are friends, ping installed and joined.
