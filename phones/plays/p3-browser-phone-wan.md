# p3-browser-phone-wan: browsers and a phone meet over WebRTC, through Dan's rendezvous server

WebRTC transport plan 5, Task 5, 2026-12-04.  A browser runs the Grassroots App (`glp_multiagent/lib/main_web.dart`) on
the networking layer's browser profile: a WebSocket to the rendezvous server and a WebRTC data channel to each peer.
The rendezvous server swaps the two sides' cards and carries no message between them (WebRTC design, Anti-goals).
Only Dan's VM is used: `glp-rendezvous-ws`, `136.108.40.104`, the app at `https://136.108.40.104/grassroots/`, the
server at `wss://136.108.40.104/rv` and UDP `136.108.40.104:9516`.  Never Udi's VPS.

## Deploy

From the repository's root, on a machine where gcloud is logged in to `grassroots-492516`, with Flutter 3.47.9:

    bash networking/glue/deploy/staging/deploy.sh

It reads the server's key from the VM, builds the server, the programs and the web app (its `services.json` naming
only this VM, and no directory), uploads them to the bucket `startup.sh` reads, and resets the VM.  Then check:
`https://136.108.40.104/grassroots/` loads, and its console shows `[headless] over WebSockets to its rendezvous
servers`.

## Browsers to use

Chrome, Firefox and Safari, as the design lists.  Each person is a page: `?as=alice`, `?as=bob`; `?new` starts that
person over.

## Script

1. **Two browsers, one network.**  A opens `?as=alice`, B opens `?as=bob`, on two machines on one Wi-Fi.  Alice:
   Invite link; the link goes to Bob by any channel; Bob: Open link with it.  Both befriend.  A message each way.
2. **Two browsers, two networks.**  The same, B on a phone's hotspot or another network.
3. **Browser to phone.**  A browser on one network opens a link the phone made, the phone on another network
   (cellular).  Befriend; a message each way.  The phone must run a build whose `services.json` names this VM (the
   repository's names Udi's VPS); until such a build is on the phone, this step waits.
4. **Background (Review Focus 4).**  On a phone's browser, the page to the background for a minute, then to the
   front: the layer reconnects, and a message each way goes through.
5. **UDP blocked (Review Focus 5).**  One side on a network that blocks UDP: no WebRTC path forms, the two do not
   connect, and nothing relays.  Expected not to connect.

## Expectations

1, 2 and 3: each side's console shows the WebSocket to `wss://136.108.40.104/rv`, the card swapped, the peer
connected (on the LAN in step 1, the selected pair joining the two sides' own addresses; on the WAN in steps 2
and 3), the befriending committed on both, and each message received once.  4: after the page comes back, the peer
connected again and the message received.  5: no connection, and no message delivered by any server.

## Records

<!-- Replaced 2026-12-08 (the first records): None yet. -->

**2026-12-08, Dan's VM, two Pixel 10 Pro (Android 16 and 17) on one Wi-Fi, Chrome (Playwright) on a Mac on the same
Wi-Fi.**  Server: the build of 0b3a5cfc0.  Phones: profile builds of `lib/main_superapp.dart` with `services.json`
naming only this VM and no debug-log reporter, a fresh person on each.

- **Two phones, one network (the step 1 script, two phones in place of two browsers).**  Each phone reaches the
  server over UDP, and the server verifies each phone's Android key attestation (`com.eshapiro.grassapp`, 1).  Invite
  link on one, Open link on the other: the two connect over the LAN, the WAN and Bluetooth and attest each other, the
  acquaint request is shown and answered yes, and then neither is told `known`: `self_app/2` assigned `none` on
  Android, and `channels.glp` closed the channel at its version step.  Fault: the Android runner answered no
  `grassroots/app_identity` (EShapiro2/GLP#238).  With the fix (#239), both are told `known`, and after Befriend and
  yes, `connected`.  No message each way was sent.
- **Browser to phone (step 3, both on one network).**  Before d595f9deb the phone never answered the browser: its
  card was refused, "card has more than 32 candidates", flutter_webrtc's offer asking for audio and video beside the
  data channel.  With d595f9deb: the browser opens the phone's link, the phone makes its card and completes the
  WebRTC connection, the browser is attested `unattested`, and the acquaint request is shown on the phone and
  answered yes; `peer_app/2` assigns `unattested` and the channel is closed (`adopt_step(no, unattested, ...)`), as
  GSA's paper has it ("the operating system adopts the channel only where the layer reports the peer attested").
  Not known, so no befriending and no message.  GSA's change for unattested peers is drafted, not decided.
- **Not run:** step 2 (two networks: neither phone has cellular service), step 3 across two networks, step 4
  (background) and step 5 (UDP blocked).

**2026-12-08, later: the GNA demo application, browser to phone (one network, the WAN carrier).**  The demo in a
browser (`https://136.108.40.104/gna/`, 855abf5c6 and ee3488770) and the demo on a Pixel 10 Pro connect by
connection codes, pasted: the browser's key and server, the phone's card, the browser's card.  Two faults found on the
way: a card pending more than 120 s is dropped, so the three hand-offs must fit in two minutes from the phone's card;
and the phone's attestation, made on 2026-11-11, held a certificate valid 2026-11-08 to 2026-11-22, so the browser
refused it and tore the session down.  With the producer's fix (GNA ec2fcf3, the key generated again once a
certificate of its chain has expired), the browser verifies the phone, `com.example.grassroots_networking`, 1, the
session is "connected over the WAN", and a message goes each way: the browser's, queued since the refusal, settled
on the phone, and the phone's shown in the browser.  Both were on one Wi-Fi; two networks wait for a phone on another.

**2026-12-09, the Grassroots App, two phones on two networks (step 2, two phones in place of two browsers).**  Both
Pixel 10 Pro, each with a fresh person and Bluetooth off, running a build of edc4b9b6d (`services.json` naming only
this VM).  Pixel 1 was on an iPhone's hotspot, public 176.0.90.220, and Pixel 2 on a Wi-Fi behind a UniFi
Security Gateway, public 84.164.48.162.<!-- Replaced 2026-12-09 (the network is not a hotel's): "on a hotel Wi-Fi
behind a UniFi Security Gateway". -->  Pixel 1 made the Invite link, and Pixel 2 opened it.

- **The introduction works.**  Each phone reached the server over UDP, and the server reflected its address:
  Pixel 1's port 48003 seen as 176.0.90.220:32656, and Pixel 2's 38318 seen as 84.164.48.162:38318.  Pixel 2
  redeemed the link, and the server told each phone the other's key and address.  Each punched toward the other
  (`[punch-udp] Punch complete: sent 10 packets`).
- **No packet crossed.**  Neither Noise handshake was answered (`Retransmitting handshake to … over wan (attempt
  3)`), and every 20 s each phone dropped the attempt (`[udp-stale] No WAN traffic from … for 20s`).  Pixel 2's
  acquaint request stayed queued, so there was no befriending and no message.
<!-- Replaced 2026-12-09 (the nc probes did not bind the port asked, so they showed nothing of the mapping):
- **Why.**  The hotspot changes the port: 48003 left as 32656.  STUN probes from Pixel 1 saw a different public
  port for each destination (Google and Cloudflare, two runs), so the hotspot's NAT is symmetric.  The port Pixel 1
  uses toward Pixel 2 is therefore not the one the server reported, and the gateway drops what arrives from that
  other port.  The gateway kept Pixel 2's port (38318 both ways).  The same probes from Pixel 2 also showed changing
  ports, but they may not have bound the local port asked of `nc`.  So the gateway's mapping is not established.
-->
<!-- Replaced 2026-12-09 (the hotspot measured since):
- **Why, so far.**  A probe that binds one port (a Go program, one socket, five STUN servers) found the gateway
  maps endpoint-independently: from port 40404 every server saw 84.164.48.162:40404, and from a second phone on
  the same port every server saw 84.164.48.162:1024.  Requests asking the servers to answer from another address or
  port got no answer, which fits a gateway that filters by address and port.  But it does not prove that, because
  no network here shows the servers honour such a request.  The hotspot changed the app's port (48003 left as
  32656), but its mapping has not been measured.  The punch fails if it is symmetric, and the cause stays open
  until it is.
-->
- **Why.**  A probe that binds one port (a Go program, one socket, four STUN servers that answered) measured
  both networks, twice each, on 2026-12-09.
  - The gateway maps endpoint-independently.  From port 40404 every server saw 84.164.48.162:40404, and from 41717
    every server saw :41717.  A second phone on port 40404 got :1024 from every server.
  - The hotspot is symmetric: a different public port for every server.  From port 40404 it got 41828, 41641,
    41609 and 41734, and in a later run 41842, 41598, 41625 and 41684, at 176.0.31.108.
  - So the port Pixel 1 uses toward Pixel 2 is not the one the server reported (32656).  Pixel 2's punch goes to a
    port the hotspot has opened for the server alone.  The gateway, if it filters by address and port as Linux
    gateways do by default, takes nothing from the port Pixel 1 actually sends from.  A punch does not cross a
    symmetric NAT facing such a gateway without a relay, which the design excludes.
  - Filtering is not established on either network.  Requests asking the servers to answer from another address
    or port got no answer on both, and no network here shows that the servers honour such a request.
- **Not run:** messages, the reconnection after a loss, and steps 3 to 5 across two networks.  IPv6 was no way
  around it: Pixel 2's Wi-Fi gave it no global IPv6 address.

**2026-12-09, later: the same two networks, with a port forwarded on the gateway.**  The two Pixel 10 Pro, data
kept, Bluetooth off, running a build of 9d2a1e660 with the agent's trace to the platform log (`--dart-define=GLP_TRACE=true`,
`lib/main_superapp.dart`, not committed); `services.json` naming only this VM.  Pixel 1 on the iPhone's hotspot,
public 176.4.44.199; Pixel 2 on the gateway's Wi-Fi, 192.150.0.236, public 84.164.48.162.  Times are UTC.

- **Opening a link.**  Pasted into Open link with its `https://peoplesweb.org/i#` prefix, the link is refused on the
  phone: `signature/2` answers `unsigned`, `open/7` takes its otherwise clause, `rejected(open_link)`, and nothing
  reaches the server.  The field takes the text after the `#`; a tapped link is stripped by the app
  (`invitation_link.dart`).  Handed to the app as a tapped link, Pixel 2 redeemed it; the first time the server
  answered `rejected`, Pixel 1 having been dropped by the server 1.5 min before ("silent for two intervals"), its
  hotspot gone.
- **A link handed to a long-running app.**  At 21:08:53 the link was handed to Pixel 2's app, running since 13:51; no
  reduction followed in the trace, nor for a tap on Open link.  Restarted with the link as its launch address, the
  app opened it.  The cause is not established.
- **The introduction.**  The server answered both with `punch`: Pixel 2 told 176.4.44.199:23603, Pixel 1 told
  84.164.48.162:48332, the app's port on Pixel 2, which the gateway kept.  Each punched; neither handshake was
  answered, as before.  Pixel 1 went on retrying toward 84.164.48.162:48332 every 20 s, through an hour off line.
- **The forward.**  On the gateway, UDP 48332 forwarded to 192.150.0.236:48332.  At 22:35:23 Pixel 1, back on the
  hotspot, sent its handshake; it reached Pixel 2 from 176.4.44.199:23605, and Pixel 2 answered it there.  In the
  same millisecond Pixel 1 saw its network change and restarted its UDP transport (`Local network changed ...
  restarting UDP transport`), so the answer went to a closed port.  At 22:36:03 Pixel 1 sent again from its new
  port, seen as 176.4.44.199:23574; at 22:36:06 the handshake completed, each phone attesting the other
  (`com.eshapiro.grassapp`, 1), and Pixel 2 sent the acquaint request it had queued.  Four ports the hotspot gave
  Pixel 1 that evening, 23603, 23605, 23574 and 23623 (toward the server), bear out its symmetric mapping.
- **Knowing, not befriending.**  The acquaint request (Knowledge:2) was shown on Pixel 1 and answered yes at
  22:49:30; the answer crossed the direct path, and Pixel 2's agent reduced `await_answer(knows, ..., yes, ...)` and
  told its operating system `known(<Pixel 1's key>)`.  The two know each other; they are not friends.  Befriend is
  offered only on a person nearby (`home.glp`, `befriend_pick/4`), so two phones on two networks have no way to
  befriend: reported to GSA through the audit (`papers/GSA.pdf.md`, finding 1).
- **So:** a symmetric NAT on one side and a filtering gateway on the other are crossed with no relay once the
  gateway forwards the app's port, the symmetric side sending first.  The app binds a new random port at every
  start, so the forward holds only until Pixel 2's app restarts.
- **Not run:** befriending and a message each way, the reconnection after a loss, and steps 3 to 5 across two
  networks.

**2026-12-15, the Grassroots App, two phones on two networks with Bluetooth off (step 2, two phones in place of two
browsers: a message each way and the reconnection after a loss).**  The two Pixel 10 Pro of the p5 runs that day,
friends since then (befriended by Open place over Bluetooth), running `companion-on-main` 659554b42 (APK sha256
`1b6fbe92…`), `services.json` naming only this VM.  P1 (`56261FDCH00B50`, key `f3452219…`) on an iPhone's hotspot,
172.20.10.10, public 176.0.63.176; P2 (`55281FDCH002QK`, key `cadd0f2e…`) on a Wi-Fi behind the same gateway as on
2026-12-09, 192.150.0.222, public 84.164.48.162.  A message each way is a 1-for-1 Coins swap started on each phone,
the offer one way and the approval back, as in p5.  Approved by Dan: Bluetooth off on both for the run, four swaps of
1 for 1, and P1's Wi-Fi off for 30 s.  Times are P1's clock (IST); P2's runs about 1 s behind.  Logs are in the
session's scratchpad and are not committed.

- **Before the forward, no packet crossed.**  P1 joined the hotspot at about 19:47 and reached the server at
  19:47:51, Bluetooth still on.  Each phone held the other's WAN address with only Bluetooth between them, and dialed
  it: P2 to 176.0.63.176:39885 from 19:48:01, P1 to 84.164.48.162:55224 from 19:48:21, each again every 10 to 40 s.  How
  each learned the other's address is not traced.  Neither handshake was answered, as on 2026-12-09: the hotspot is
  symmetric, and the gateway takes nothing from the ports P1 actually sends from.
- **The app's port moves.**  P2's app was bound to IPv4 45742 until 19:48:01, when its local network changed (`Local
  network changed`, on the same Wi-Fi) and it restarted its UDP transport on 55224.  A forward holds only until the
  next such restart.
- **The forward.**  Dan forwarded UDP 55224 to 192.150.0.222:55224 on the gateway.  At 19:51:31 (P2's clock) the
  handshake completed from 176.0.63.176:40015, each phone attesting the other (`com.eshapiro.grassapp`, 1).
- **Bluetooth off** on both at 19:52:07–08: both GATT links dropped, and the WAN session held.

| Round | What | Result |
|---|---|---|
| 1, two networks | P1's swap at 19:53:22 (1 of its own for 1 of P2's): the card on P2 at the first look, 2 s after Send; Yes 19:53:33; "Swap done" on both.  P2's swap at 19:54:29 (1 of P1's for 1 of its own): the card on P1 at the first look; Yes 19:54:37 | PASS |
| 2, loss | P1's Wi-Fi off from 19:54:56 to 19:55:28.  P1 dropped its WAN sessions at once (local network changed, UDP transport restarted); P2 dropped P1 at 19:55:11 (its clock) after 20 s with no traffic, and redialed the old address, 176.0.63.176:40015, unanswered.  On rejoining the hotspot P1 restarted its transport three times as its network settled, at 19:55:32, :33 and :41, each on a new port; after each it dialed P2's recorded address, 84.164.48.162:55224, at once, and the session completed within 1 s, the first at 19:55:33, 5 s after the Wi-Fi came on, attested on both.  P1's own redial through the forward did it, with no rendezvous: P1's session with the server came back only at 19:55:51.  Swaps at 19:56:37 and 19:57:33, each card at the first look; Yes 19:56:43 and 19:57:42 | PASS |

- Every app message after Bluetooth went off, 18 on the two phones, went "Sending via WAN"; none went over BLE or the
  LAN.  Holdings at the end are as at the start: P1 5 own and 4 of P2's, P2 1 own and 5 of P1's.
- **Seen in passing.**  While joining the hotspot, at 19:47:37, P1 ran a Noise handshake with its own key over the
  LAN (`[handshake] xx message from f3452219 on lan`), until its transport restarted at 19:47:41.  Not traced.
- **Not run: browser to phone (step 3).**  Build 659554b42 has no WebRTC transport: no `flutter_webrtc`,
  `RTCPeerConnection` or `wss://` in `networking/`, `glp_multiagent/lib` or `glp_multiagent/pubspec.yaml`, and
  d595f9deb, the phone's WebRTC offer, is not in it.  A browser has no path to these phones until they run a build
  with that transport.  Steps 4 and 5 were not run either.
