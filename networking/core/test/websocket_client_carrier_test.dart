import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:test/test.dart';

final clientHex =
    List.generate(32, (i) => (i * 7 % 256).toRadixString(16).padLeft(2, '0'))
        .join();
final serverHex =
    List.generate(32, (i) => (i * 11 % 256).toRadixString(16).padLeft(2, '0'))
        .join();

Uint8List frame(int type, [int length = 8]) {
  final bytes = Uint8List(length);
  bytes[0] = type;
  return bytes;
}

void main() {
  late WebSocketServerCarrier server;
  late WebSocketClientCarrier client;

  Future<void> startServer() async {
    server = WebSocketServerCarrier(port: 0);
    expect(await server.start(), isTrue);
  }

  Uri serverUrl() => Uri.parse('ws://127.0.0.1:${server.boundPort}/rv');

  setUp(() {
    client = WebSocketClientCarrier();
  });

  tearDown(() async {
    await client.dispose();
    await server.stop();
  });

  test('connect opens wan/<hex> and frames cross both ways', () async {
    await startServer();
    final serverGot = Completer<(String, Uint8List)>();
    server.onData = (peerId, data) => serverGot.complete((peerId, data));
    final clientGot = Completer<(String, Uint8List)>();
    client.onData = (peerId, data) => clientGot.complete((peerId, data));

    expect(await client.connect(serverHex, serverUrl()), isTrue);
    final path = 'wan/$serverHex';
    expect(client.hasPath(path), isTrue);

    final handshake = frame(PacketType.noiseHandshake.value);
    expect(await client.sendToPeer(path, handshake), isTrue);
    final (tempId, received) = await serverGot.future;
    expect(tempId, 'ws:1');
    expect(received, handshake);

    final identified = server.mapIncomingConnectionToPubkey(tempId, clientHex);
    expect(identified, 'wan/$clientHex');
    final answer = frame(PacketType.noiseHandshake.value, 12);
    expect(await server.sendToPeer(identified, answer), isTrue);
    final (clientPeer, clientReceived) = await clientGot.future;
    expect(clientPeer, path);
    expect(clientReceived, answer);
  });

  test('connect to a port nothing listens on returns false', () async {
    await startServer();
    final dead = server.boundPort!;
    await server.stop();
    expect(
        await client.connect(serverHex, Uri.parse('ws://127.0.0.1:$dead/rv')),
        isFalse);
    expect(client.hasPath('wan/$serverHex'), isFalse);
  }, timeout: Timeout.none);

  test("the server's stop reports onClosed('wan/<serverHex>') on the client",
      () async {
    await startServer();
    final closed = Completer<String>();
    client.onClosed = closed.complete;
    expect(await client.connect(serverHex, serverUrl()), isTrue);
    await server.stop();
    expect(await closed.future, 'wan/$serverHex');
    expect(client.hasPath('wan/$serverHex'), isFalse);
  }, timeout: Timeout.none);

  test('sendToPeer of 1201 bytes returns false', () async {
    await startServer();
    expect(await client.connect(serverHex, serverUrl()), isTrue);
    final path = 'wan/$serverHex';
    expect(
        await client.sendToPeer(path, frame(PacketType.announce.value, 1201)),
        isFalse);
    expect(
        await client.sendToPeer(path, frame(PacketType.announce.value, 1200)),
        isTrue);
  });

  test('sendToPeer to an unknown path returns false', () async {
    await startServer();
    expect(
        await client.sendToPeer(
            'wan/$serverHex', frame(PacketType.announce.value)),
        isFalse);
  });

  test('close ends the path without reporting onClosed', () async {
    await startServer();
    final serverClosed = Completer<String>();
    server.onClosed = serverClosed.complete;
    var clientClosedCalls = 0;
    client.onClosed = (_) => clientClosedCalls++;
    final serverGot = Completer<String>();
    server.onData = (peerId, _) => serverGot.complete(peerId);
    expect(await client.connect(serverHex, serverUrl()), isTrue);
    await client.sendToPeer('wan/$serverHex', frame(PacketType.announce.value));
    final tempId = await serverGot.future;
    await client.close('wan/$serverHex');
    expect(client.hasPath('wan/$serverHex'), isFalse);
    expect(await serverClosed.future, tempId);
    expect(clientClosedCalls, 0);
  }, timeout: Timeout.none);

  test('the carrier imports no dart:io', () {
    final source = File('lib/src/transport/websocket_client_carrier.dart')
        .readAsStringSync();
    expect(source, isNot(contains('dart:io')));
  });
}
