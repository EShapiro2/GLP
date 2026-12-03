# WebRTC transport for browsers: design

2026-12-02.  Status: approved by Dan, 2026-12-02.  Branch `webrtc-transport` of EShapiro2/GLP, from `b2b73a039`.

## Terms

- **GNA**: the GLP Networking API, EShapiro2/GLP-Networking-API (read at `382ad79`).  The layer under madGLP; this repo's `networking/`.
- **Underlay**: GNA's pan (Bluetooth), lan (local network) and wan (Internet).  A **transport** is the mechanism that carries packets on an underlay; today UDP carries lan and wan.
- **Noise**: the handshake by which two layers authenticate each other's Ed25519 keys and open an encrypted session.  GNA uses two patterns (api.tex:132): **IK** where the initiator expects a specific key (a known peer, a rendezvous server, every WAN connection), and **XX** for an unrecognized first contact under Open trust; on the WAN, except on a rendezvous server, a responder answers no XX first message.  Every session in the layer is one of the two.
- **Rendezvous server**: a headless layer under its own key running the GLP program `programs/examples/rendezvous/rv_agent.glp`.  It tells two parties each other's address so they can punch (GNA, Section "Rendezvous Server").
- **Punch**: both parties send to each other's public address at about the same time, so that each NAT lets the other's packets in.
- **WebRTC data channel**: the only way two browser pages can exchange packets directly.  It runs ICE (tries pairs of candidate addresses until one works), then DTLS (an encrypted channel authenticated by certificate fingerprint), then SCTP (message framing).
- **STUN**: a one-packet request by which a host learns the public address its NAT gave it.  A **candidate** is an address a host can be reached at: **host** (its own interface), **srflx** (its NAT's public mapping, learned by STUN).
- **Card**: what one side of a WebRTC pair must give the other once: its ICE user name and password, its DTLS certificate fingerprint and its candidates.  Cut from the side's own WebRTC offer; a few hundred bytes of text.
- **TURN**: a server that relays the packets of two hosts that cannot reach each other.  Not used here.

## Why

A browser cannot open a UDP socket, so today it cannot be a GNA peer at all.  The aim is that anyone can reach the Grassroots network from a browser, peer to peer, under the same identity, session and rendezvous model as a phone, without a relay.  Dan, verbatim: "This is making GNA be usable by browsers, not only Nimrod, Udi, or myself."

Nimrod's web build (`nimrodtalmon/GLP-nimrod`, branch `app-web-relay`) replaces the layer with a store-and-forward HTTP relay (`servers/relay/bin/relay.dart`): every message passes through his server, signed but not encrypted end to end.  That breaks GNA's direct-delivery principle.  This design replaces it.

## Goals

1. A browser runs the whole GLP stack, the runtime, a madGLP agent, the operating system's GLP programs and the layer, and connects to phones and to other browsers directly, over a WebRTC data channel.  A person in a browser can Invite by link, Open link and befriend, as on a phone.
2. Inside the data channel, the same Noise session as over UDP, IK or XX by GNA's same rules, between the same Ed25519 keys.  DTLS stays underneath, unauthenticated as far as the layer is concerned.
3. The rendezvous server is the browser's STUN server and its signalling channel, and matches parties exactly as today: Invite by link and Reconnection.  (Anonymous Meet is not in `rv_agent.glp`, whose requests are only `present`, `register` and `redeem`; it takes `card/3` when it is built.)
4. Phones gain WebRTC (package `flutter_webrtc`) so they can answer a browser.
5. Chrome, Firefox and Safari, desktop and mobile.

## Non-goals

- Phone-to-phone over WebRTC.  Two parties that can both take UDP stay on plain UDP and Noise, as today.  WebRTC is used only towards a party that can't take UDP.
- Bluetooth (pan) in a browser: browsers have no peripheral role.
- Local-network discovery (DNS-SD) in a browser: a page can't browse mDNS.  A browser reaches a peer only by key, through a rendezvous server.
<!-- Superseded 2026-12-02 by Dan's "Whole GLP stack": - The Grassroots App's web interface.  Nimrod's `main_web.dart` and UI work can sit on top of this layer later; this design ends at the layer, the server, the GLP programs and a test page. -->
- New web interface work.  My call: the browser runs the app's existing Flutter interface, built for the web as it is; Nimrod's interface work (`described.dart`, `routing.dart`, Chess, Chat, the bot; his PRs #229, #230, #236) is his and lands on its own.
- The directory server (`gds_agent.glp`, 9518) accepting browsers.  My call: rendezvous server only for now; a browser can redeem a link but not list itself.
- IPv6 on the rendezvous server (EShapiro2/GLP#227).  Independent of this, though it helps WebRTC as much as UDP.

## Anti-goals: failure even if it works

- Any server carrying a message between two peers: no TURN, no WebSocket relay, no fallback to Nimrod's relay.  Where no candidate pair connects, the two do not connect, as GNA already says of UDP: "Where no punch opens a path between the two, they do not connect, having no common peer to relay".
- A second identity: a DTLS certificate, an origin or a cookie standing in for the key.
- A layer-level side channel that lets any session party send signalling to any other, bypassing GLP.  Who may meet whom stays the rendezvous agent's decision, in GLP.
- Changing phone-to-phone behaviour or wire format.

## Constraints

- **GNA is the authority** for the layer, and GLP-Spec and IGLP for the seam predicates (`glp_runtime/lib/runtime/body_kernels.dart:1394`).  Every change to the seam or to the rendezvous contract below is a change to those papers first.  The papers' working copy is Overleaf; Udi merges.
- **No legacy code**: replace, don't wrap; no tolerance for old wire forms.
- **The layer is the mechanism, GLP decides** (`glp_network.dart:409`): the layer makes and applies cards, the rendezvous agent decides who gets whose.
<!-- Replaced 2026-12-03 (Dan: "Use as much as possible from Nimrod's code, change only what is necessary"): "- `networking/core` is pure Dart and today imports `dart:io` or FFI in 9 files (`headless_grassroots_network.dart`, `known_peers_persistence.dart`, `identity_file.dart`, `libsodium_loader.dart`, `outbound_queue_store.dart`, `udp_transport_service.dart`, `local_network.dart`, `hole_punch_service.dart`, `address_utils.dart`).  A web build must not import them." The count was 9; measured, it is 11, and under Nimrod's approach the web build imports them as they are (Section 4, "Web build of the layer"). -->
- `networking/core` is pure Dart and today imports `dart:io` in 11 files, measured 2026-12-03 (`grep -rl "import 'dart:io'" networking/core/lib`): `headless_grassroots_network.dart`, `known_peers_persistence.dart`, `identity_file.dart`, `libsodium_loader.dart` (also FFI), `outbound_queue_store.dart`, `udp_transport_service.dart`, `local_network.dart`, `hole_punch_service.dart`, `address_utils.dart`, `websocket_server_carrier.dart` and `stun_binding.dart`.  A browser has no file system, no UDP socket and no native library: the web build keeps the files as they are and changes only what fails in a browser (Section 4, "Web build of the layer").
- A browser has no secure element: its peers see it as **unattested**.  GNA leaves to the operating system "what an attested or unattested peer may be used for" (introduction.tex:5), so this is allowed; the app decides.

## Approaches considered

How the two sides of a WebRTC pair swap what they need, given that the only channel between them before they connect is the rendezvous server.

- **A. One card each, swapped once at the server's match.**  Each side makes its normal WebRTC offer, cuts its card from it, and sends the card through the server.  On the other's card, each side builds the remote half itself: a synthesized answer, with the DTLS roles fixed by "the smaller key initiates".  One message each way, no back-and-forth.
- **B. Ordinary offer/answer and trickled candidates, relayed by the server** for as long as the pair negotiates.  The textbook way; many messages through the server per pair, the server in the loop for seconds.
- **C. A layer-level swap**: the server's layer relays cards between its sessions without GLP.  Fast, but the server's layer would decide who may signal whom, which is the anti-goal above.

**Picked: A** (Dan, "A" and "Do as you offered").  Fallback to B if A failed in a browser.

**The spike** (throwaway, 2026-12-02, Chrome, Firefox and Safari on one Mac, a Node card exchange standing in for the server): 12 of 12 directed pairs opened a channel and exchanged a message, each engine as DTLS client and as server, with no edit of any browser's own offer.  Cards carried host, srflx IPv4 and srflx IPv6 candidates.  Not yet tested: two different networks, and `flutter_webrtc` on a phone.

## Decided

Dan's decisions:
1. WebRTC is a second transport for lan and wan, not a new underlay.
<!-- Settled 2026-12-03: 2. Noise runs inside the data channel.  (Dan said "Noise XX"; read as "our Noise session", which per GNA is IK towards an expected key and XX only for an Open-trust first contact.  To confirm.) -->
2. Noise runs inside the data channel: the session of GNA Section 2.5, which on the WAN is always IK, since the layer connects over the WAN only to a key GLP declared.  A WebRTC connection is always made towards a declared key (the key in `card/3`), and a browser has no PAN and no LAN discovery, so XX, GNA's pattern for an Open-trust first contact, never arises in a browser.  (Dan had said "Noise XX"; read as "our Noise session", and written so into GNA, branch `webrtc-browsers`, Section 4.2.)
3. Phones add `flutter_webrtc`.
4. WebRTC only towards parties that can't take UDP; phone-to-phone stays UDP.
5. Approach A, the one-shot card swap.
6. **Card freshness: the server asks at the match.**  A card is good only while its NAT mappings last, about 30 s to 2 min, but a link can wait an hour between registration and redemption, and a Reconnection present can wait longer.  So a waiting party never hands in a card early; the server asks it for a fresh one when the match happens.
7. **The browser runs the whole GLP stack**, not only the layer (Dan, "Whole GLP stack").
8. **The server keeps its IP address for now**, going by name later (Dan).
<!-- Superseded 2026-12-02 by Dan ("let's do websockets"): 9. **A browser reaches the rendezvous server by WebRTC straight to the server, over UDP**, not a WebSocket (Dan). -->
9. **A browser reaches the rendezvous server by a WebSocket over TLS** (Dan).

## The design

### 1. The match, in GLP

Today, at a match, `rv_agent.glp` reads each party's address with `peer_address/2` and answers each `punch(Key, Address)`.

New: `peer_address/2` also answers `webrtc` for a party whose session with this server runs over the browser connection of Section 3, the server having no UDP address for it.  At the match:

- both `address(S)`: `punch(Key, Address)` to each, as today;
- either `webrtc`: to A, `card(B_pk, CardB?, CardA)`; to B, `card(A_pk, CardA?, CardB)`.  CardA is a variable A's layer binds to A's fresh card, read by B; CardB likewise.

The server does not wait for or look at the cards: it cross-wires two variables in the two replies.  madGLP carries a variable inside an assignment to another agent (the globalise tables, `glp_runtime/lib/multiagent/global_writers_table.dart`), so this is one incomplete message per party, not a new request.  Both cards are made at the match, so both are fresh, whichever party waited.  This covers register/redeem and present/present alike.

My call: both sides make a card even when one is a phone, because the phone, too, is reached through WebRTC once the other is a browser.

### 2. The seam predicate

A new seam predicate, `punch_webrtc(Key?, Theirs?, Mine)`: the layer makes a WebRTC peer connection towards Key, binds Mine to its card, and when Theirs is bound, completes the connection; the Noise session then runs inside it as over UDP, IK or XX by GNA's rules, the smaller key initiating both DTLS and Noise.  It is `punch_udp/1`'s counterpart.  The operating system's programs (`links.glp`'s `registered/2` and `redeemed/5`, and `reconnect.glp`'s `presented/2`) take `card(K, Theirs, Mine)` as they take `punch(K, Addr)`: declare the peer, then `punch_webrtc`.

This is a change to GLP-Spec's catalogue, IGLP's seam predicates and GNA's Section 5, and to `body_kernels.dart`, `root_scope.dart`, `certification.dart`, `GlpNetwork` and `SimulationNetwork`.

### 3. The rendezvous server

- **STUN on its existing UDP port.**  The server answers STUN Binding requests on 9516 with the address it sees.  A STUN packet carries the fixed value `0x2112A442` at bytes 4 to 7 and starts with two zero bits, so the server tells it from a layer packet without a new port.  The browser lists the server as its only STUN server, `stun:<host>:9516`.  No authentication, like any public STUN server.
<!-- Superseded 2026-12-02 by Dan ("webrtc straight to the server over udp"): - **A browser connection.**  A browser reaches the server over a WebSocket on TLS, `wss://<host>:9516/`, TCP port 9516 beside UDP 9516.  Inside it, the same packets as over UDP: the Noise IK handshake to the server's key, then the session.  TLS only gets the page past the browser's rules; the key is authenticated by Noise.  The WebSocket carries only the browser's own session with the server, never another peer's traffic. -->
<!-- Superseded 2026-12-02 by Dan ("by name eventually, but for now IP"): - **Host name.**  TLS needs a certificate, so a browser needs the server by a DNS name.  My call: the server's address in `services.json` and in links becomes `peoplesweb.org:9516` rather than `162.35.126.126:9516`, and the layer resolves names.  (Alternatively an IP-address certificate; Let's Encrypt issues short-lived ones.) -->
<!-- Superseded 2026-12-02 by Dan ("webrtc straight to the server over udp"): - **Address and certificate.**  For now the server keeps its IP address, `162.35.126.126:9516`, in `services.json` and in links, unchanged, and TLS uses a certificate for that IP address: Let's Encrypt issues them since 2026-01-15, valid about six days, renewed automatically over http-01 or tls-alpn-01.  Later the server goes by name (Dan); that is then a certificate swap and a change to GNA's "fixed public ip:port" (rendezvous.tex:11), not to the browser protocol. -->
<!-- Superseded 2026-12-02 by Dan ("let's do websockets"): - **A browser connection: WebRTC straight to the server, over UDP** (Dan).  The server is a fixed WebRTC endpoint, as libp2p's "WebRTC Direct" is: it publishes a fixed card, its UDP address and its DTLS certificate fingerprint, with an ICE user name and password fixed by the protocol.  The browser builds the server's half from that card, as in the spike, and dials; the server answers as an ICE-lite endpoint (it answers checks and never sends its own), takes the browser's DTLS handshake as the DTLS server, accepting any browser certificate, and opens the data channel.  Inside it, the same packets as over UDP: the Noise IK handshake to the server's key, then the session; Noise, not DTLS, authenticates the server.  The channel carries only the browser's own session with the server, the browser being a client of the rendezvous service and nothing else: never another peer's traffic.  No CA certificate and no name are needed. -->
<!-- Superseded 2026-12-02 by Dan ("let's do websockets"): - **The fingerprint travels with the address.**  A browser cannot dial without the server's fingerprint, so wherever a rendezvous server is declared at an address, `services.json` and the link's `RvAddr`, its fingerprint goes too.  My call: `RvAddr` stays one string, the address followed by the fingerprint, which a phone ignores; the server's certificate is self-signed and long-lived, so the fingerprint changes only when the operator replaces it.  This changes the link's text and GNA's declaration of a server. -->
<!-- Superseded 2026-12-02 by Dan ("let's do websockets"): - **Address.**  For now the server keeps its IP address, `162.35.126.126:9516` (Dan: "by name eventually, but for now IP").  With no TLS certificate, going by name later is only GNA's "fixed public ip:port" (rendezvous.tex:11) and the layer resolving names. -->
<!-- Superseded 2026-12-02 by Dan ("let's do websockets"): - **The server's WebRTC stack.**  There is no pure-Dart ICE, DTLS and SCTP stack that I know of (UNVERIFIED); the builder picks one, a native library under the headless layer (e.g. libdatachannel by FFI) or a sidecar process (e.g. one on pion), and whether it shares UDP 9516 with layer packets and STUN, told apart by first byte (RFC 7983: 0 to 3 STUN, 20 to 63 DTLS, provided no layer packet starts in those ranges), or takes a port of its own, published in its card. -->
<!-- Superseded 2026-12-02 by Dan ("let's do websockets"): - **Before building: a second spike.**  One report says WebRTC Direct dials fail in Firefox (js-waku issue 20, undated); none found for Safari.  A throwaway fixed-card endpoint dialled from Chrome, Firefox and Safari settles it before the design is built on. -->
- **A browser connection: a WebSocket over TLS** (Dan).  Inside it, the same packets as over UDP: the Noise IK handshake to the server's key, then the session.  TLS only gets the page past the browser's rules (a page served over https may open only `wss://`); the key is authenticated by Noise.  The WebSocket carries only the browser's own session with the server, the browser being a client of the rendezvous service and nothing else: never another peer's traffic.  Dart's standard library serves WebSockets, so the server stays pure Dart.
<!-- Superseded 2026-12-03 (the staging server is Dan's VM): - **Port.**  My call: TCP 443, behind the VPS's Caddy (`servers/peoplesweb/deploy/Caddyfile`), which terminates TLS and passes the path `/rv` to the rendezvous process: `wss://162.35.126.126/rv`. -->
- **Port.**  My call: TCP 443, behind a Caddy on the server's host, which terminates TLS and passes the path `/rv` to the rendezvous process: `wss://<ip>/rv`.  443 passes networks that block other ports (corporate and hotel Wi-Fi, some carriers).  The browser derives the URL from the server's declared `ip:port`, the host and the path being fixed by the protocol, so `services.json` and links are unchanged.
<!-- Superseded 2026-12-03 (the staging server is Dan's VM): - **Address and certificate.**  For now the server keeps its IP address, `162.35.126.126:9516` (Dan: "by name eventually, but for now IP"), and TLS uses a Let's Encrypt certificate for that IP address: ... -->
- **Address and certificate.**  For now the server keeps its IP address (Dan: "by name eventually, but for now IP"), and TLS uses a Let's Encrypt certificate for that IP address: issued since 2026-01-15, valid about six days, renewed automatically over http-01 or tls-alpn-01.  Going by name later is a certificate swap and the layer resolving names; it is not a change to GNA (Dan: a host name in place of the static ip:port "does not count as a change to GNA"), nor to the browser protocol.
<!-- Superseded 2026-12-03 by Dan ("only my VM should be used"): - **Staging and production.**  Staging is Dan's VM `glp-rendezvous-ws` in his GCP project `grassroots-492516` (e2-micro, us-east1-b, Debian 12, static IP `136.108.40.104`), set up by `networking/glue/deploy/staging/startup.sh`: the rendezvous server on UDP 9516 under its own key, `wss://136.108.40.104/rv`, and a web build of the app at `https://136.108.40.104/grassroots/` (today Nimrod's, without its relay).  Every browser test runs there.  Production is the rendezvous server on Udi's VPS (`162.35.126.126:9516`, `peoplesweb.org`), which takes the WebSocket endpoint, the STUN responder and the web app only once the seam changes of plan 3 and the papers are merged; until then nothing here touches it. -->
- **The server.**  Only Dan's VM is used: `glp-rendezvous-ws` in his GCP project `grassroots-492516` (e2-micro, us-east1-b, Debian 12, static IP `136.108.40.104`), set up by `networking/glue/deploy/staging/startup.sh`: the rendezvous server on UDP 9516 under its own key, `wss://136.108.40.104/rv`, and the web build of the app at `https://136.108.40.104/grassroots/` (today Nimrod's, without its relay).  Every test of this work runs there, and nothing of it is deployed to Udi's VPS (`162.35.126.126`, `peoplesweb.org`).
- **Mobile browsers.**  Every mobile browser supports it.  A page in the background or on a locked phone, iOS above all, has its connections closed, WebSocket and WebRTC alike; the browser leaves the server and its peers until the page is in front again.  Only the installed app keeps running in the background.

### 4. The layer

<!-- Superseded 2026-12-03: - **Transport.**  `TransportType` gains `webrtc`; a `WebRtcTransportService` implements the transport interface over one pre-negotiated data channel per peer (`negotiated: true, id: 0`), using `flutter_webrtc` on phones and in the browser alike (it has a web implementation).  My call: unordered, no retransmission, so the layer above sees the same delivery as over UDP. -->
<!-- Superseded 2026-12-03: - **Transport.**  `TransportType` gains `webrtc`; a `WebRtcTransportService` implements the transport interface over one data channel per direction and peer, using `flutter_webrtc` on phones and in the browser alike (it has a web implementation).  Each side opens its own channel labelled `gna` (unordered, no retransmission) before it makes its offer, sends on its own channel and receives on the channel the other side opens; the channels are not pre-negotiated, because `webrtc_dart` has no `negotiated` option.  My call: unordered, no retransmission, so the layer above sees the same delivery as over UDP. -->
- **Transport.**  No new `TransportType` and no `WebRtcTransportService`: a `WebRtcCarrier` carries the layer's IP sessions over WebRTC data channels, beside the UDP carrier and the WebSocket carriers, its paths keyed `lan/<peer>` or `wan/<peer>` as UDP's are; each profile hands it the WebRTC implementation its platform has (`flutter_webrtc` on phones).  One data channel per direction and peer: each side opens its own channel labelled `gna` (unordered, no retransmission) before it makes its offer, sends on its own channel and receives on the channel the other side opens; the channels are not pre-negotiated, because `webrtc_dart` has no `negotiated` option.  My call: unordered, no retransmission, so the layer above sees the same delivery as over UDP.
- **The card.**  Cut from the side's own offer and applied as a synthesized answer, as in the spike (`answerFrom` there: `a=setup:active` in the remote half when the remote is the DTLS client, `passive` otherwise).  Encoded as text for GLP.
- **Underlay of a WebRTC session.**  lan where the selected candidate pair is two host candidates on the same local network, wan otherwise; `onPeerConnected` reports it so.  The remote's candidate type comes from its own card, so it decides nothing alone: the pair is the LAN's only where the remote candidate's address, as the engine reports it, lies on this device's local network by the rule of the UDP sessions, and the profile runs the LAN; an address not reported, or not an IP address, is the WAN's.
- **Browser candidates.**  Browsers hide their host address behind a random `.local` name; two browsers on one network resolve each other's, a phone may not.  Where it doesn't, the srflx candidates remain.
<!-- Replaced 2026-12-03 (Dan: "Use as much as possible from Nimrod's code, change only what is necessary"; and "Rename it as a browser profile, not headless"): "- **Web build of the layer.**  The 9 `dart:io`/FFI files go behind conditional imports, with web counterparts: identity and known peers in IndexedDB; libsodium from `sodium_libs`' web build; no UDP, Bluetooth or DNS-SD transport.  A browser runs the WebSocket transport to its rendezvous servers (Section 3) and the WebRTC transport to peers." -->
- **Web build of the layer: the browser profile.**  A browser runs the **browser profile** (Dan, 2026-12-03: "Rename it as a browser profile, not headless"), its own profile beside the smartphone and headless ones, built on the headless profile's pure-Dart code: `BrowserGrassrootsNetwork` in `networking/core/lib/browser.dart`, extending `HeadlessGrassrootsNetwork`, which stays the server's and the tests' profile.  It runs the WebSocket carrier to its rendezvous servers (Section 3) and the WebRTC carrier to peers, and no UDP, Bluetooth or DNS-SD; its libsodium is `sodium.js`, libsodium compiled for the browser; it is compiled to WebAssembly (dart2wasm), with a JavaScript fallback; it has no platform attestation and sends the statement that it has none (GNA api.tex, Session Establishment, "a browser, which runs no application its platform attests").  The web build takes Nimrod's approach (Dan, 2026-12-03: "Use as much as possible from Nimrod's code, change only what is necessary"; his commit `549153f09`, `glp_multiagent/lib/web/web_files.dart`): the `dart:io` files stay as they are; his in-memory file system (`IOOverrides.global` over `package:file`'s `MemoryFileSystem`) serves the files they open; his `WebKept` (the page's local storage) and `WebBlobs` (IndexedDB) keep what must survive a reload, the identity seed, the known peers and the outbound queue, cleared with the site's data; and only what fails in a browser is changed.  The layer has 11 `dart:io` files, not 9 as first counted: `websocket_server_carrier.dart` and `stun_binding.dart` are the two more (Constraints).
- **Phones.**  The Flutter package adds `flutter_webrtc` and runs both transports; UDP stays preferred wherever the other side has an address.

### 5. The GLP stack in a browser

<!-- Replaced 2026-12-03 (Dan: "Use as much as possible from Nimrod's code, change only what is necessary"): "Besides the layer's 9 files" became "Besides the layer's 11 files", and "Each goes behind a conditional import with a web counterpart: files and the agent's state in IndexedDB, program sources from assets bundled with the build, the identity key in IndexedDB." became the sentences on Nimrod's approach and the measured counts. -->
- **What has to change.**  Besides the layer's 11 files, `dart:io` is imported by 11 files of `glp_runtime/lib` (`compiler/primitive_layer.dart`, `compiler/program_linker.dart`, `engine/glp_engine.dart`, `multiagent/agent_runtime.dart`, `multiagent/agent_state_store.dart`, `multiagent/identity.dart`, `multiagent/stored_program.dart`, `runtime/body_kernels.dart`, `runtime/module_hierarchy.dart`, `vglp/dispatcher.dart`, `vglp/program_compilation.dart`) and 7 of `glp_multiagent/lib` (`debuglog/app_reporting.dart`, `debuglog/device.dart`, `debuglog/reporter.dart`, `glp_sources.dart`, `main_described.dart`, `superapp_host.dart`, `ui_runtime/look.dart`; `debuglog/device.dart` also FFI).  The counts, 11, 11 and 7, were measured 2026-12-03 with `grep -rl "import 'dart:io'"` over each `lib`.  The browser build takes Nimrod's approach, as the layer does (Section 4): the `dart:io` files stay as they are; his in-memory file system (`IOOverrides`) serves the programs, laid out from the assets bundled with the build at the paths the engine reads (his `layOutBundle`), and the agent's files; his `WebKept` and `WebBlobs` (the page's local storage, IndexedDB) keep what must survive a reload, the identity key and the agent's state; only what fails in a browser is changed.
<!-- Superseded 2026-12-03 (his branch moved on): - **Reuse from Nimrod's branch** (`nimrodtalmon/GLP-nimrod`, `app-web-relay`), by cherry-pick or by rewriting, credited: his web fixes to `primitive_layer.dart`, `program_linker.dart`, `glp_engine.dart`, `stored_program.dart` and `body_kernels.dart`, `runtime/path_sep.dart`, and `glp_multiagent/lib/web/web_files.dart`, and the shape of `main_web.dart` and `web/index.html`.  Not his relay: `relayed_network.dart`, `relay_post*.dart`, `web/web_network.dart` and `servers/relay/` are replaced by the real layer.  His branch is 3 commits behind `main` at merge base `a2afc2293`; what has moved on `main` since decides cherry-pick or rewrite. -->
<!-- Replaced 2026-12-03 (Dan: "Use as much as possible from Nimrod's code, change only what is necessary"): "by rewriting, credited." became "taken as he wrote it wherever it serves and changed only where necessary, credited; his `web_files.dart` (the in-memory file system, `WebKept`, `WebBlobs`) is the browser build's file system and storage (Sections 4 and 5)." -->
- **Reuse from Nimrod's branch** (`nimrodtalmon/GLP-nimrod`, `app-web-relay`, at `58c529aec`, 2026-12-01), taken as he wrote it wherever it serves and changed only where necessary, credited; his `web_files.dart` (the in-memory file system, `WebKept`, `WebBlobs`) is the browser build's file system and storage (Sections 4 and 5).  His branch is 27 commits ahead of GLP `main` and 4 behind (merge base `a2afc2293`), and the 4 touch none of his files.  His web fixes to the runtime (64-bit integers and the path separator: `primitive_layer.dart`, `program_linker.dart`, `glp_engine.dart`, `stored_program.dart`, `body_kernels.dart`, `runtime/path_sep.dart`, `vglp/dispatcher.dart`, `vglp/program_compilation.dart`, `wire/codec.dart`) sit in one commit, `549153f09`, together with his relay, so they are taken by hand, not cherry-picked; so are `glp_multiagent/lib/web/web_files.dart` and the shape of `main_web.dart` and `web/index.html`.  His `main_web.dart` draws the app with his renderer of described apps (`ui_runtime/described.dart`, `routing.dart`), which is in his open PRs #229, #230 and #236, not on `main`; plan 4 builds on whatever of those has merged by then, and otherwise on the app's interface on `main` (Non-goals).  Not his relay: `relayed_network.dart`, `relay_post*.dart`, `web/web_network.dart` and `servers/relay/` are replaced by the real layer.
- **The browser's network.**  `main_web.dart` binds the real `GlpNetwork` (the layer's web build) where Nimrod's binds `RelayedGlpNetwork`.
<!-- Superseded 2026-12-03 by Dan ("only my VM should be used"): - **Opening a link.**  In a browser, `https://peoplesweb.org/i#<link>` opens the web app itself, which reads the link from the fragment and opens it as Open link does (GNA, "Invitation links": "the link's text follows the #, so it is not sent to the site").  My call: the web app is served from `peoplesweb.org`; on a phone with the app installed, the address still opens the app.  On staging, the web app is at `https://136.108.40.104/grassroots/` and reads the link from its own fragment the same way. -->
- **Opening a link.**  In a browser, a link opens the web app itself, which reads the link from the fragment and opens it as Open link does (GNA, "Invitation links": "the link's text follows the #, so it is not sent to the site").  The web app is served from Dan's VM, `https://136.108.40.104/grassroots/`, and reads the link from its own fragment; the links GNA prints under `peoplesweb.org` are Udi's site and are not touched by this work.

### 6. Papers

A change for Udi, proposed in the GNA repo (EShapiro2/GLP-Networking-API), GLP-Spec and IGLP:
- the browser profile: wan, and lan by key only; no pan; unattested;
- the rendezvous server's STUN responder and its WebSocket endpoint;
- `peer_address/2`'s `webrtc` answer, the `card/3` reply and `punch_webrtc/3`.

## Tests

- Unit: STUN demultiplexing and the Binding answer; the card's cut and synthesized answer; `rv_agent_test.glp` with a `webrtc` party in register/redeem and in present/present.
<!-- Superseded 2026-12-03 by Dan ("only my VM should be used"): - Browser to browser: the spike's three engines against a staging rendezvous server under its own key and port (on a server Dan provides, not Udi's VPS, until the seam changes merge), on one network and on two. -->
- Browser to browser: the spike's three engines against the rendezvous server on Dan's VM (`136.108.40.104`), on one network and on two.
- The web build: the app built for the web loads, boots its agent under a key kept across reloads, and runs `links.glp` (an Invite by link registered at the staging server).
- Browser to phone: a new play under `phones/plays/`, a browser on one network redeeming a phone's link on another, with the same STUN check of each network as `p2-two-phones-wan.md`.

## Left to the builder

- Card encoding, and how a card in GLP is typed (a String is enough).
- Gathering: wait for complete, or a time limit (the spike used 4 s).
- What the layer does on a card that never comes: a time limit, then the connection fails as a punch does.
- Splitting the web build's files, and how `flutter_webrtc` is wrapped behind the transport interface.
- The order of work, except that the papers' text goes to Udi before the seam changes merge.
