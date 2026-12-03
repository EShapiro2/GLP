# Rendezvous server: browser endpoint — Implementation Plan (1 of 5)

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** A rendezvous server a browser can use: it answers STUN on its UDP port, and it accepts a layer session over a WebSocket, beside its UDP sessions; and the headless layer can be the client of such a server over a WebSocket.

**Architecture:** Two new carriers beside `UdpTransportService` in `networking/core`: a server-side WebSocket carrier (`dart:io`, behind Caddy's TLS) and a client-side one (`package:web_socket_channel`, no `dart:io`, so the browser build of plan 4 reuses it). `HeadlessGrassrootsNetwork` sends every packet through one dispatcher that picks the carrier holding the peer's path, so the Noise session, the message transport and the agent above are the same over UDP and over a WebSocket. A STUN Binding responder sits in the UDP receive path of a rendezvous server.

**Tech Stack:** Dart 3.5, `dart:io` `HttpServer`/`WebSocketTransformer`, `web_socket_channel` ^3.0.0, `package:test`.

**Spec:** `docs/superpowers/specs/2026-12-02-webrtc-transport-design.md`, Section 3 ("The rendezvous server").

**The five plans** (each ends in working, tested software; this is the first):
1. Rendezvous server: STUN and the WebSocket endpoint; the headless layer as a WebSocket client. *(this plan)*
2. The layer's WebRTC transport and the card (`flutter_webrtc`, phones and headless test peers).
3. GLP: `peer_address/2`'s `webrtc` answer, `card/3` in `rv_agent.glp`, the `punch_webrtc/3` seam predicate, `links.glp` and `reconnect.glp`.
4. The web build: runtime, agent host, layer and app in a browser.
5. The papers' text for Udi (GNA, GLP-Spec, IGLP), written alongside 3.

## Global Constraints

- Work in the worktree `/Users/dbachar/git/technion/GLP-worktrees/webrtc-transport`, branch `webrtc-transport`.  Stage explicit paths only; never `git add -A` or `git add .`.
- No legacy or compatibility code: no tolerance for an old wire form, no wrappers kept "for compatibility".
- The WebSocket carries only the client's own session with the server, never another peer's traffic (spec, Anti-goals).
- One WebSocket binary frame carries exactly one layer packet, at most `UdpTransportService.maxDatagramBytes` (1200) bytes, so the message transport fragments exactly as over UDP.
- `websocket_client_carrier.dart` imports no `dart:io` (it is reused in the browser in plan 4).
- The server listens for WebSockets on loopback only; TLS is Caddy's (`wss://<server-ip>/rv`, path `/rv`).
- Unverified, to settle on the staging server Dan provides: that Caddy obtains and renews a Let's Encrypt certificate for an IP address.

## Review Focus

1. **Unidentified WebSocket connections pile up** (a client that connects and never completes a handshake): expect them closed after the same 2 minutes as UDP temp paths. Test in Task 2.
2. **A first frame that is not ANNOUNCE or a Noise handshake, a text frame, or a frame over 1200 bytes**: expect the connection closed, no per-connection state kept. Tests in Task 2.
3. **A browser's socket drops mid-session** (tab backgrounded): expect the server to report the peer disconnected promptly from the close, not after the 20 s silence sweep. Test in Task 4.
4. **A UDP client and a WebSocket client on one server at once**: expect both sessions to stand and neither to disturb the other (transport independence). Test in Task 4.
5. **A STUN-shaped layer packet**: a layer packet whose bytes happen to look like STUN must never be answered as STUN and swallowed. Test in Task 1 (ANNOUNCE and fragment packets are not requests).

---

### Task 1: STUN Binding responder on the rendezvous server's UDP port

**Files:**
- Create: `networking/core/lib/src/transport/stun_binding.dart`
- Modify: `networking/core/lib/src/transport/udp_transport_service.dart` (constructor; `_handleDatagram`, line ~603)
- Modify: `networking/core/lib/src/headless/headless_grassroots_network.dart` (`start()`, line ~703)
- Modify: `networking/core/lib/grassroots_networking_core.dart` (export)
- Test: `networking/core/test/stun_binding_test.dart`, `networking/core/test/headless_stun_test.dart`

**Interfaces:**
- Produces:
  - `abstract final class StunBinding { static const int magicCookie = 0x2112A442; static bool isRequest(Uint8List datagram); static Uint8List successResponse(Uint8List request, InternetAddress ip, int port); }`
  - `UdpTransportService({..., bool answerStun = false})`

- [ ] **Step 1: Write the failing unit tests** in `stun_binding_test.dart`:
  - `crc32 of "123456789" is 0xCBF43926` (test the private CRC through a `@visibleForTesting static int crc32(List<int> bytes)`).
  - `isRequest` is true for `[0x00,0x01, 0x00,0x00, 0x21,0x12,0xA4,0x42, <12 txid bytes>]`.
  - `isRequest` is false for: 19 bytes; type `0x0101`; cookie `0x2112A443`; length field 8 with no attributes; an ANNOUNCE packet built with `GrassrootsPacket(type: PacketType.announce, payload: <98 bytes>).serialize()`; a `PacketType.fragment` packet; `PunchPacket.magic`.
  - `successResponse(req, InternetAddress('192.0.2.1'), 54321)`: bytes 0–1 `0x0101`; bytes 4–7 the cookie; bytes 8–19 the request's transaction ID; first attribute type `0x0020`, length 8, family `0x01`, port `54321 ^ 0x2112`, address `0xC0000201 ^ 0x2112A442`; last attribute `0x8028` (FINGERPRINT), length 4, value `crc32(response up to the attribute) ^ 0x5354554E`; bytes 2–3 equal `length - 20`.
  - The same for `InternetAddress('2001:db8::1')`: family `0x02`, address XORed with cookie ‖ transaction ID, attribute length 20.

- [ ] **Step 2: Run them to verify they fail**

Run: `cd networking/core && dart test test/stun_binding_test.dart`
Expected: FAIL, `stun_binding.dart` not found.

- [ ] **Step 3: Implement `StunBinding`** (RFC 8489).  `isRequest`: length ≥ 20, type `0x0001`, bytes 2–3 equal `length - 20` and a multiple of 4, cookie at 4–7.  The response carries XOR-MAPPED-ADDRESS and FINGERPRINT and nothing else; CRC-32 is IEEE (reflected polynomial `0xEDB88320`), table-driven.

- [ ] **Step 4: Run the unit tests to verify they pass** — same command, expected PASS.

- [ ] **Step 5: Write the failing integration test** in `headless_stun_test.dart` (self-skips without libsodium, as `headless_rendezvous_servers_test.dart` does):
  - `a rendezvous server answers a STUN Binding request with the address it sees`: start a server as that test's `rendezvousServer(fill)` does; from a `RawDatagramSocket` bound on `127.0.0.1:0` send a Binding request to the server's port; within 2 s the response decodes to `127.0.0.1` and the socket's own port.
  - `an agent that is not a rendezvous server does not answer STUN`: the same against a layer with `rendezvousServer: false`; nothing within 1 s.

- [ ] **Step 6: Run it to verify it fails**

Run: `cd networking/core && dart test test/headless_stun_test.dart`
Expected: FAIL, no response within 2 s.

- [ ] **Step 7: Wire it.**  `UdpTransportService._handleDatagram` checks `answerStun && StunBinding.isRequest(data)` first, sends `successResponse` from the socket of the datagram's address family to the datagram's source, and returns.  `HeadlessGrassrootsNetwork.start()` passes `answerStun: rendezvousServer`.  Export `stun_binding.dart` from the core library.

- [ ] **Step 8: Run both test files and the existing headless suite**

Run: `cd networking/core && dart test test/stun_binding_test.dart test/headless_stun_test.dart test/headless_rendezvous_servers_test.dart test/headless_e2e_test.dart`
Expected: all PASS.

- [ ] **Step 9: Commit**

```bash
git add networking/core/lib/src/transport/stun_binding.dart networking/core/lib/src/transport/udp_transport_service.dart networking/core/lib/src/headless/headless_grassroots_network.dart networking/core/lib/grassroots_networking_core.dart networking/core/test/stun_binding_test.dart networking/core/test/headless_stun_test.dart
git commit -m "networking: a rendezvous server answers STUN on its UDP port"
```

### Task 2: The server-side WebSocket carrier

**Files:**
- Create: `networking/core/lib/src/transport/websocket_server_carrier.dart`
- Modify: `networking/core/lib/src/transport/transport_service.dart` (`TransportType` gains `websocket`)
- Modify: `networking/core/lib/grassroots_networking_core.dart` (export)
- Test: `networking/core/test/websocket_server_carrier_test.dart`

**Interfaces:**
- Produces:
  ```dart
  class WebSocketServerCarrier {
    WebSocketServerCarrier({required int port, String path = '/rv',
        Duration tempExpiry = const Duration(minutes: 2)});
    Future<bool> start();            // binds InternetAddress.loopbackIPv4
    int? get boundPort;
    Future<void> stop();             // closes every connection
    void Function(String peerId, Uint8List data)? onData;
    void Function(String peerId)? onClosed;
    Future<bool> sendToPeer(String peerId, Uint8List data);
    bool hasPath(String peerId);
    String mapIncomingConnectionToPubkey(String peerId, String pubkeyHex);
  }
  ```
  Temporary peer IDs are `ws:<n>`, `n` counting connections from 1; an identified path is `UdpTransportService.pathId(PeerTransport.wan, pubkeyHex)`, i.e. `wan/<hex>`, so `parsePathId` and the Noise session manager read it unchanged.

- [ ] **Step 1: Write the failing tests**, each with a `dart:io` `WebSocket.connect('ws://127.0.0.1:$port/rv')` as the client:
  - `a handshake frame from a new connection reaches onData as ws:1`: send a binary frame whose first byte is `PacketType.noiseHandshake.value`; `onData` gets `('ws:1', bytes)`.
  - `sendToPeer reaches the client, under the temp ID and then under the pubkey`: after `mapIncomingConnectionToPubkey('ws:1', hex)` returns `'wan/$hex'`, `sendToPeer('wan/$hex', b)` arrives and `hasPath('ws:1')` is false.
  - `another path than /rv is refused`: `WebSocket.connect('.../x')` throws `WebSocketException`.
  - `a first frame that is neither ANNOUNCE nor a handshake closes the connection`: first byte `PacketType.fragment.value`; the client's `done` completes within 1 s, `onData` never called.
  - `a text frame closes the connection`.
  - `a frame over 1200 bytes closes the connection`, and `sendToPeer` of 1201 bytes returns false.
  - `a connection that is not identified within tempExpiry is closed`: `tempExpiry: Duration(milliseconds: 300)`; send one handshake frame, never map; `done` completes within 1 s.
  - `a client's close reports onClosed with the identified ID`: map to `wan/$hex`, close the client; `onClosed('wan/$hex')` within 1 s.

- [ ] **Step 2: Run them to verify they fail**

Run: `cd networking/core && dart test test/websocket_server_carrier_test.dart`
Expected: FAIL, file not found.

- [ ] **Step 3: Implement `WebSocketServerCarrier`** on `HttpServer.bind(InternetAddress.loopbackIPv4, port)`, upgrading requests to `path` with `WebSocketTransformer.upgrade` and answering others 404.  Add `websocket` to `TransportType` with a doc line ("a layer session with a rendezvous server over a WebSocket, for browsers").

- [ ] **Step 4: Run the tests to verify they pass** — same command, expected PASS.

- [ ] **Step 5: Commit**

```bash
git add networking/core/lib/src/transport/websocket_server_carrier.dart networking/core/lib/src/transport/transport_service.dart networking/core/lib/grassroots_networking_core.dart networking/core/test/websocket_server_carrier_test.dart
git commit -m "networking: the rendezvous server's WebSocket carrier"
```

### Task 3: The client-side WebSocket carrier

**Files:**
- Modify: `networking/core/pubspec.yaml` (add `web_socket_channel: ^3.0.0`, with a comment: the browser's session with its rendezvous servers, the spec's Section 3)
- Create: `networking/core/lib/src/transport/websocket_client_carrier.dart`
- Modify: `networking/core/lib/grassroots_networking_core.dart` (export)
- Test: `networking/core/test/websocket_client_carrier_test.dart`

**Interfaces:**
- Consumes: `WebSocketServerCarrier` (Task 2), in the test only.
- Produces:
  ```dart
  class WebSocketClientCarrier {
    Future<bool> connect(String pubkeyHex, Uri url);   // path ID 'wan/<hex>'
    void Function(String peerId, Uint8List data)? onData;
    void Function(String peerId)? onClosed;
    Future<bool> sendToPeer(String peerId, Uint8List data);
    bool hasPath(String peerId);
    Future<void> close(String peerId);
    Future<void> dispose();
  }
  ```

- [ ] **Step 1: Write the failing tests** against a `WebSocketServerCarrier` on loopback:
  - `connect opens wan/<hex> and frames cross both ways` (the client's first frame a handshake-type packet; the server maps `ws:1` to the client's hex and answers).
  - `connect to a port nothing listens on returns false` within 5 s.
  - `the server's stop reports onClosed('wan/<serverHex>') on the client`.
  - `sendToPeer of 1201 bytes returns false`.
  - `the carrier imports no dart:io`: read `lib/src/transport/websocket_client_carrier.dart` and expect it not to contain `dart:io`.

- [ ] **Step 2: Run them to verify they fail**

Run: `cd networking/core && dart pub get && dart test test/websocket_client_carrier_test.dart`
Expected: FAIL, file not found.

- [ ] **Step 3: Implement `WebSocketClientCarrier`** on `WebSocketChannel.connect(url)`, awaiting `channel.ready`; binary frames only.

- [ ] **Step 4: Run the tests to verify they pass** — same command, expected PASS.

- [ ] **Step 5: Commit**

```bash
git add networking/core/pubspec.yaml networking/core/pubspec.lock networking/core/lib/src/transport/websocket_client_carrier.dart networking/core/lib/grassroots_networking_core.dart networking/core/test/websocket_client_carrier_test.dart
git commit -m "networking: the client's WebSocket carrier, with no dart:io"
```

### Task 4: The headless layer over UDP and WebSockets

**Files:**
- Modify: `networking/core/lib/src/headless/headless_grassroots_network.dart`
- Test: `networking/core/test/headless_websocket_test.dart`

**Interfaces:**
- Consumes: `WebSocketServerCarrier`, `WebSocketClientCarrier` (Tasks 2, 3).
- Produces (used by plan 4's browser build and by Task 5):
  ```dart
  enum WanCarrier { udp, websocket }
  HeadlessGrassrootsNetwork({..., WanCarrier wanCarrier = WanCarrier.udp,
      Uri Function(String address) rendezvousUrl = defaultRendezvousUrl,
      int? webSocketPort});
  Uri defaultRendezvousUrl(String address);  // 'wss://<ip>/rv', IPv6 bracketed
  int? get webSocketBoundPort;
  ```
  `webSocketPort` is a rendezvous server's only (`ArgumentError` otherwise); `wanCarrier: websocket` is a client's only and binds no UDP socket.

- [ ] **Step 1: Write the failing tests** (self-skipping without libsodium), a server with `webSocketPort: 0` and a client with `wanCarrier: WanCarrier.websocket, rendezvousUrl: (_) => Uri.parse('ws://127.0.0.1:${server.webSocketBoundPort}/rv')`, the client declaring the server by `wan.putRendezvousServer(serverPk, '127.0.0.1:<server UDP port>')`:
  - `a WebSocket client and the server each report the other connected` within 10 s, on `Underlay.wan`.
  - `a message crosses both ways` by `send(recipientPubkey, payload)`, delivered to `onMessageReceived` on the other side.
  - `the server observes no address for a WebSocket client`: `server.wan.observedPeerAddress(clientPk)` is null while connected.
  - `the client's close is reported by the server within 2 s` (dispose the client).
  - `a UDP client and a WebSocket client hold sessions with one server at once`, each exchanging a message, and disposing one leaves the other connected.
  - `defaultRendezvousUrl('162.35.126.126:9516')` is `wss://162.35.126.126/rv`; `defaultRendezvousUrl('[2001:db8::1]:9516')` is `wss://[2001:db8::1]/rv`.
  - `webSocketPort on an agent that is not a rendezvous server throws ArgumentError`.

- [ ] **Step 2: Run them to verify they fail**

Run: `cd networking/core && dart test test/headless_websocket_test.dart`
Expected: FAIL, unknown named parameters.

- [ ] **Step 3: Route every send through one dispatcher.**  Add `Future<bool> _sendRaw(String peerId, Uint8List bytes)`: the server carrier if it `hasPath(peerId)`, else the client carrier if it does, else `_udpService`.  Replace every `sendToPeer` call on `_udpService`/`udp` in the file with it, and every `mapIncomingConnectionToPubkey` call (lines ~1155, ~1196, ~1217) with `_mapIncoming(peerId, hex)`, which asks the carrier that holds `peerId`.

Run: `cd networking/core && rg -n 'udp(Service)?\??\.(sendToPeer|mapIncomingConnectionToPubkey)' lib/src/headless/headless_grassroots_network.dart`
Expected: matches only inside `_sendRaw` and `_mapIncoming`.

- [ ] **Step 4: Receive and close.**  Both carriers' `onData` feed `_enqueueRx` and `_messageRouter.processPacket(packet, transport: PeerTransport.wan, udpPeerId: peerId)` as `_setupUdpCallbacks` does; their `onClosed` does what the UDP disconnect listener does (reset the Noise session, `onPeerDisconnected`, `_onRendezvousSessionsEnded`).

- [ ] **Step 5: Start and dial.**  `start()`: with `wanCarrier: websocket`, no `UdpTransportService` and no hole-punch services, the heartbeat as before; with `webSocketPort`, start the server carrier beside UDP.  `_holdRendezvousSessions`/`_dial`: with `wanCarrier: websocket`, `connect(hex, rendezvousUrl(server.address))` in place of the UDP path, then the IK handshake as now.  Every other `_udpService == null` early return still means "no UDP", and is checked to mean that.  `stop()` and `dispose()` close the carriers.

- [ ] **Step 6: Run the new tests and the whole core suite**

Run: `cd networking/core && dart test`
Expected: all PASS (libsodium-dependent tests may self-skip only where libsodium is absent; none newly failing).

- [ ] **Step 7: Commit**

```bash
git add networking/core/lib/src/headless/headless_grassroots_network.dart networking/core/test/headless_websocket_test.dart
git commit -m "networking: the headless layer holds sessions over WebSockets beside UDP"
```

### Task 5: The server process and its deployment

**Files:**
- Modify: `networking/glue/bin/rendezvous_server.dart` (option `--websocket-port`; the doc comment's Run and Prints paragraphs)
- Create: `networking/glue/deploy/Caddyfile.rendezvous` (the site block to add to the server's Caddyfile)
- Test: `networking/glue/test/rendezvous_server_websocket_test.dart`

**Interfaces:**
- Consumes: `HeadlessGrassrootsNetwork(webSocketPort:)`, `webSocketBoundPort` (Task 4).
- Produces: the process prints `WEBSOCKET <port>` after `READY <port> <key-hex>` when `--websocket-port` is given (the `READY` line is unchanged: `glue/test/headless_glp_network_test.dart:621` parses it).

- [ ] **Step 1: Write the failing test**, compiling and running the process as the glue's existing process tests do: with `--websocket-port 0` the process prints `WEBSOCKET <n>`, and a headless client with `wanCarrier: websocket` and `rendezvousUrl` to `ws://127.0.0.1:<n>/rv` reaches it: the process prints `CONNECTED <client-hex>` within 15 s.

- [ ] **Step 2: Run it to verify it fails**

Run: `cd networking/glue && dart test test/rendezvous_server_websocket_test.dart`
Expected: FAIL, unknown option `websocket-port`.

- [ ] **Step 3: Add `--websocket-port`** (optional; help: "Listen for browsers' WebSocket sessions on 127.0.0.1 at this port, behind a TLS proxy") and pass it as `webSocketPort`; print `WEBSOCKET ${layer.webSocketBoundPort}` after `READY`.

- [ ] **Step 4: Run the test to verify it passes** — same command, expected PASS.

- [ ] **Step 5: Write `Caddyfile.rendezvous`**: a site block for the server's IP address that obtains its certificate from Let's Encrypt's IP-address issuance and reverse-proxies `/rv` to `127.0.0.1:9517`, with a header comment: what it is for (spec Section 3), that `rendezvous.service` must pass `--websocket-port 9517`, and that IP-certificate issuance is unverified until the staging server.  Do not edit `servers/peoplesweb/deploy/Caddyfile` (Udi's live server).

- [ ] **Step 6: Commit**

```bash
git add networking/glue/bin/rendezvous_server.dart networking/glue/deploy/Caddyfile.rendezvous networking/glue/test/rendezvous_server_websocket_test.dart
git commit -m "networking: the rendezvous server listens for browsers behind TLS"
```

- [ ] **Step 7 (on Dan's staging server, when he provides it; not on Udi's VPS):** deploy the server with `--websocket-port 9517` and the Caddy block; check from a laptop that `wss://<staging-ip>/rv` completes TLS and that a STUN request to `<staging-ip>:9516` is answered.  Record the outcome in the plan.

  Outcome, 2026-12-03: deployed on the GCE VM `glp-rendezvous-ws` (e2-micro, us-east1-b, Debian 12, static IP 136.108.40.104) by `networking/glue/deploy/staging/startup.sh`, the server built at 965453dde.  From a laptop: a STUN Binding request to 136.108.40.104:9516 got a success response (0x0101) with XOR-MAPPED-ADDRESS and FINGERPRINT; `https://136.108.40.104` presented a Let's Encrypt certificate (issuer YE2, SAN `IP Address:136.108.40.104`, valid 2026-12-03 05:47 to 2026-12-09 21:47 UTC, the shortlived profile) with no SNI sent; the WebSocket upgrade on `/rv` answered 101.  Both held after a reset of the VM.  Caddy 2.11.9.
