import 'dart:async';
import 'dart:convert';
import 'dart:io';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_runtime/multiagent/glp_network.dart' as glp;
import 'package:sodium/sodium_sumo.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';

/// The rendezvous server process listens for browsers (WebRTC transport
/// design, Section 3): given `--websocket-port`, `bin/rendezvous_server.dart`
/// accepts WebSocket sessions on 127.0.0.1, at the port, behind a TLS proxy,
/// beside its UDP ones, and prints `WEBSOCKET <port>` after `READY`.  A
/// headless client whose WAN carrier is the WebSocket, dialing that port,
/// holds a session with the process: the process prints `CONNECTED <key>`.
///
/// The executable is built as `rendezvous_server_test.dart` builds it, with
/// `dart build cli`.  The wait is on the line the process prints, with no
/// clock (networking/CLAUDE.md, rule 4).  Needs a native libsodium; self-skips
/// when absent.
void main() {
  SodiumSumo? sodium;
  String? sodiumUnavailable;
  late Directory dir;
  late String serverExecutable;
  final glpRoot = Directory('../../programs').absolute.path;
  final rootSelfGlpPath = '$glpRoot/self.glp';
  final rvAgentPath = '$glpRoot/examples/rendezvous/rv_agent.glp';

  setUpAll(() async {
    try {
      sodium = await initHeadlessSodium();
    } on Object catch (e) {
      sodiumUnavailable = 'libsodium unavailable, skipping the server: $e';
      return;
    }
    dir = Directory.systemTemp.createTempSync('rendezvous_server_ws_');
    addTearDown(() => dir.deleteSync(recursive: true));
    final build = await Process.run(_dartExecutable(), [
      'build',
      'cli',
      '-t',
      'bin/rendezvous_server.dart',
      '-o',
      dir.path,
    ]);
    if (build.exitCode != 0) {
      fail('dart build cli failed: ${build.stdout}\n${build.stderr}');
    }
    serverExecutable = '${dir.path}/bundle/bin/rendezvous_server';
  });

  Future<GrassrootsIdentity> identityFromSeed(Uint8List seed) async =>
      GrassrootsIdentity.create(
          keyPair: await Ed25519().newKeyPairFromSeed(seed));

  test(
      'with --websocket-port the process prints WEBSOCKET and a WebSocket '
      'client reaches it', () async {
    if (sodiumUnavailable != null) {
      markTestSkipped(sodiumUnavailable!);
      return;
    }
    final probe = await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
    final udpPort = probe.port;
    probe.close();
    final serverSeed = Uint8List.fromList(List.filled(32, 0x91));
    final identityFile = File('${dir.path}/rv-identity.json')
      ..writeAsStringSync(jsonEncode({'seed': _hex(serverSeed)}));
    final serverKey =
        glp.PubKey.fromList((await identityFromSeed(serverSeed)).publicKey);

    final server = await Process.start(serverExecutable, [
      '--identity',
      identityFile.path,
      '--port',
      '$udpPort',
      '--public-address',
      '127.0.0.1:$udpPort',
      '--websocket-port',
      '0',
      '--outbound-queue-file',
      '${dir.path}/rv-queue.json',
      '--state-file',
      '${dir.path}/rv-state',
      '--program',
      rvAgentPath,
      '--root-self',
      rootSelfGlpPath,
    ]);
    addTearDown(() async {
      server.kill(ProcessSignal.sigterm);
      await server.exitCode;
    });
    final lines = <String>[];
    final line = StreamController<String>.broadcast();
    server.stdout
        .transform(utf8.decoder)
        .transform(const LineSplitter())
        .listen((l) {
      lines.add(l);
      line.add(l);
    });
    final err = StringBuffer();
    server.stderr.transform(utf8.decoder).listen(err.write);
    addTearDown(() =>
        printOnFailure('the server said ${lines.join(' | ')}; stderr: $err'));
    // The process's exit is an event too: a server that ends before it
    // prints the line fails the wait.
    final exited = server.exitCode.then<String>((code) => throw StateError(
        'the server exited with $code before the line: ${lines.join(' | ')}; '
        'stderr: $err'));
    Future<String> fromServer(bool Function(String) test) {
      for (final l in lines) {
        if (test(l)) return Future.value(l);
      }
      return Future.any([line.stream.firstWhere(test), exited]);
    }

    final ready = (await fromServer((l) => l.startsWith('READY '))).split(' ');
    expect(ready, ['READY', '$udpPort', serverKey.hex]);
    final webSocket =
        (await fromServer((l) => l.startsWith('WEBSOCKET '))).split(' ');
    expect(webSocket, hasLength(2));
    final webSocketPort = int.parse(webSocket[1]);
    expect(webSocketPort, greaterThan(0),
        reason: 'port 0 asks for an ephemeral port; the line says which');
    expect(lines.indexOf(webSocket.join(' ')),
        greaterThan(lines.indexOf(ready.join(' '))),
        reason: 'WEBSOCKET follows READY');

    final clientIdentity =
        await identityFromSeed(Uint8List.fromList(List.filled(32, 0x92)));
    final client = HeadlessGrassrootsNetwork(
      identity: clientIdentity,
      wanCarrier: WanCarrier.websocket,
      rendezvousUrl: (_) => Uri.parse('ws://127.0.0.1:$webSocketPort/rv'),
      sodium: sodium!,
      outboundQueueStore: MemoryOutboundQueueStore(),
    );
    addTearDown(client.dispose);
    expect(await client.start(), isTrue);
    client.wan.putRendezvousServer(serverKey.bytes, '127.0.0.1:$udpPort');

    final clientKey = glp.PubKey.fromList(clientIdentity.publicKey);
    expect(await fromServer((l) => l.startsWith('CONNECTED ')),
        'CONNECTED ${clientKey.hex}');
  }, timeout: Timeout.none);
}

String _hex(List<int> bytes) =>
    bytes.map((b) => b.toRadixString(16).padLeft(2, '0')).join();

/// The Dart that builds the server (see `rendezvous_server_test.dart`).
String _dartExecutable() {
  final root = Platform.environment['FLUTTER_ROOT'];
  if (root != null) {
    final dart = File('$root/bin/dart');
    if (dart.existsSync()) return dart.path;
  }
  return 'dart';
}
