import 'dart:async';
import 'dart:convert';
import 'dart:io';
import 'dart:typed_data';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:test/test.dart';

final hex =
    List.generate(32, (i) => (i * 7 % 256).toRadixString(16).padLeft(2, '0'))
        .join();

Uint8List frame(int type, [int length = 8]) {
  final bytes = Uint8List(length);
  bytes[0] = type;
  return bytes;
}

/// A started carrier on an ephemeral port, recording its callbacks.
class Harness {
  final WebSocketServerCarrier carrier;
  final data = <(String, Uint8List)>[];
  final closed = <String>[];
  final dataArrived = <Completer<void>>[];
  final closedEvent = Completer<String>();

  Harness({Duration? tempExpiry})
      : carrier = tempExpiry == null
            ? WebSocketServerCarrier(port: 0)
            : WebSocketServerCarrier(port: 0, tempExpiry: tempExpiry) {
    carrier.onData = (peerId, bytes) {
      data.add((peerId, bytes));
      if (dataArrived.isNotEmpty) dataArrived.removeAt(0).complete();
    };
    carrier.onClosed = (peerId) {
      closed.add(peerId);
      if (!closedEvent.isCompleted) closedEvent.complete(peerId);
    };
  }

  /// Completes when the next frame has reached onData.
  Future<void> nextData() {
    final c = Completer<void>();
    dataArrived.add(c);
    return c.future;
  }

  /// Frames the client received.
  final messages = StreamController<List<int>>.broadcast();

  /// A client that reads its stream, so it sees the server's frames and close.
  Future<WebSocket> connect([String path = '/rv']) async {
    final client =
        await WebSocket.connect('ws://127.0.0.1:${carrier.boundPort}$path');
    client.listen((m) {
      if (m is List<int>) messages.add(m);
    });
    return client;
  }
}

void main() {
  late Harness h;

  Future<void> start([Duration? tempExpiry]) async {
    h = Harness(tempExpiry: tempExpiry);
    expect(await h.carrier.start(), isTrue);
  }

  tearDown(() => h.carrier.stop());

  test('a handshake frame from a new connection reaches onData as ws:1',
      () async {
    await start();
    final client = await h.connect();
    final arrived = h.nextData();
    final bytes = frame(PacketType.noiseHandshake.value);
    client.add(bytes);
    await arrived;
    expect(h.data.single.$1, 'ws:1');
    expect(h.data.single.$2, bytes);
    await client.close();
  }, timeout: Timeout.none);

  test('sendToPeer reaches the client, under the temp ID and then the pubkey',
      () async {
    await start();
    final client = await h.connect();
    final arrived = h.nextData();
    client.add(frame(PacketType.announce.value));
    await arrived;

    final first = Uint8List.fromList([1, 2, 3]);
    final firstGot = h.messages.stream.first;
    expect(await h.carrier.sendToPeer('ws:1', first), isTrue);
    expect(await firstGot, first);

    final id = h.carrier.mapIncomingConnectionToPubkey('ws:1', hex);
    expect(id, UdpTransportService.pathId(PeerTransport.wan, hex));
    expect(id, 'wan/$hex');
    expect(UdpTransportService.parsePathId(id)?.pubkeyHex, hex);
    expect(h.carrier.hasPath('ws:1'), isFalse);
    expect(h.carrier.hasPath(id), isTrue);

    final second = Uint8List.fromList([4, 5]);
    final secondGot = h.messages.stream.first;
    expect(await h.carrier.sendToPeer(id, second), isTrue);
    expect(await secondGot, second);
    expect(await h.carrier.sendToPeer('ws:1', first), isFalse);
    await client.close();
  }, timeout: Timeout.none);

  test('another path than /rv is refused', () async {
    await start();
    await expectLater(h.connect('/x'), throwsA(isA<WebSocketException>()));
  }, timeout: Timeout.none);

  test('a first frame that is neither ANNOUNCE nor a handshake closes it',
      () async {
    await start();
    final client = await h.connect();
    final done = client.done;
    client.add(frame(PacketType.fragment.value));
    await done;
    expect(await h.closedEvent.future, 'ws:1');
    expect(h.data, isEmpty);
  }, timeout: Timeout.none);

  test('a text frame closes the connection', () async {
    await start();
    final client = await h.connect();
    final done = client.done;
    client.add('hello');
    await done;
    expect(h.data, isEmpty);
  }, timeout: Timeout.none);

  test('a frame over 1200 bytes closes the connection, and is not sent',
      () async {
    await start();
    final client = await h.connect();
    final arrived = h.nextData();
    client.add(frame(PacketType.announce.value));
    await arrived;
    expect(await h.carrier.sendToPeer('ws:1', Uint8List(1201)), isFalse);
    final done = client.done;
    client.add(Uint8List(1201)..[0] = PacketType.announce.value);
    await done;
    expect(h.data, hasLength(1));
    // Refused by the frame parser from the frame's declared length, a
    // protocol error, before the frame is assembled: the carrier's own check
    // would have closed it as a policy violation.
    expect(client.closeCode, WebSocketStatus.protocolError);
  }, timeout: Timeout.none);

  test('a client offering permessage-deflate is answered without it',
      () async {
    await start();
    final http = HttpClient();
    addTearDown(() => http.close(force: true));
    final request = await http.get('127.0.0.1', h.carrier.boundPort!, '/rv');
    request.headers
      ..set(HttpHeaders.connectionHeader, 'Upgrade')
      ..set(HttpHeaders.upgradeHeader, 'websocket')
      ..set('Sec-WebSocket-Version', '13')
      ..set('Sec-WebSocket-Key',
          base64.encode(List.generate(16, (i) => i)))
      ..set('Sec-WebSocket-Extensions',
          'permessage-deflate; client_max_window_bits');
    final response = await request.close();
    expect(response.statusCode, HttpStatus.switchingProtocols);
    expect(response.headers.value('Sec-WebSocket-Extensions'), isNull);
    (await response.detachSocket()).destroy();
  }, timeout: Timeout.none);

  test('a connection that is not identified within tempExpiry is closed',
      () async {
    await start(const Duration(milliseconds: 300));
    final client = await h.connect();
    final arrived = h.nextData();
    client.add(frame(PacketType.noiseHandshake.value));
    await arrived;
    await client.done;
    expect(await h.closedEvent.future, 'ws:1');
  }, timeout: Timeout.none);

  test('a client close reports onClosed with the identified ID', () async {
    await start();
    final client = await h.connect();
    final arrived = h.nextData();
    client.add(frame(PacketType.noiseHandshake.value));
    await arrived;
    final id = h.carrier.mapIncomingConnectionToPubkey('ws:1', hex);
    await client.close();
    expect(await h.closedEvent.future, id);
    expect(h.carrier.hasPath(id), isFalse);
  }, timeout: Timeout.none);

  test('close ends the identified connection, and reports no onClosed',
      () async {
    await start();
    final client = await h.connect();
    var arrived = h.nextData();
    client.add(frame(PacketType.noiseHandshake.value));
    await arrived;
    final id = h.carrier.mapIncomingConnectionToPubkey('ws:1', hex);

    await h.carrier.close(id);
    await client.done;
    expect(h.carrier.hasPath(id), isFalse);
    expect(await h.carrier.sendToPeer(id, Uint8List.fromList([1])), isFalse);

    // A later connection's close is the first onClosed reported: the closed
    // connection reported none.
    final other = hex.replaceRange(0, 2, 'ff');
    final second = await h.connect();
    arrived = h.nextData();
    second.add(frame(PacketType.noiseHandshake.value));
    await arrived;
    final otherId = h.carrier.mapIncomingConnectionToPubkey('ws:2', other);
    await second.close();
    expect(await h.closedEvent.future, otherId);
    expect(h.closed, [otherId]);
  }, timeout: Timeout.none);

  test('a reconnect under the same identity replaces the earlier connection',
      () async {
    await start();
    final first = await h.connect();
    var arrived = h.nextData();
    first.add(frame(PacketType.noiseHandshake.value));
    await arrived;
    final id = h.carrier.mapIncomingConnectionToPubkey('ws:1', hex);
    final second = await h.connect();
    arrived = h.nextData();
    second.add(frame(PacketType.noiseHandshake.value));
    await arrived;
    expect(h.carrier.mapIncomingConnectionToPubkey('ws:2', hex), id);
    await first.done;
    final reached = h.messages.stream.first;
    expect(await h.carrier.sendToPeer(id, Uint8List.fromList([9])), isTrue);
    expect(await reached, [9]);
    expect(h.closed, isEmpty);
    await second.close();
    expect(await h.closedEvent.future, id);
  }, timeout: Timeout.none);
}
