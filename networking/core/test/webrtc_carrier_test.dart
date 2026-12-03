import 'dart:async';
import 'dart:typed_data';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:test/test.dart';

import 'support/fake_webrtc_engine.dart';
import 'support/webrtc_dart_engine.dart';

/// The smaller key: its carrier is the DTLS client.
final aHex = List.filled(32, '11').join();
final bHex = List.filled(32, '22').join();

Uint8List packet(int length, int seed) =>
    Uint8List.fromList(List.generate(length, (i) => (i * 31 + seed) % 256));

/// A carrier's callbacks as completers and lists, so that a test waits on
/// the event it tests.
class Watched {
  Watched(this.carrier) {
    carrier.onOpened = (path) {
      opened.add(path);
      for (final wait in _openWaits.toList()) {
        _openWaits.remove(wait);
        wait.complete(path);
      }
    };
    carrier.onClosed = (path) {
      closed.add(path);
      for (final wait in _closeWaits.toList()) {
        _closeWaits.remove(wait);
        wait.complete(path);
      }
    };
    carrier.onData = (path, data) {
      for (final wait in _dataWaits.toList()) {
        _dataWaits.remove(wait);
        wait.complete((path, data));
      }
    };
  }

  final WebRtcCarrier carrier;
  final List<String> opened = [];
  final List<String> closed = [];
  final List<Completer<String>> _openWaits = [];
  final List<Completer<String>> _closeWaits = [];
  final List<Completer<(String, Uint8List)>> _dataWaits = [];

  /// The next path opened.
  Future<String> nextOpened() {
    final wait = Completer<String>();
    _openWaits.add(wait);
    return wait.future;
  }

  /// The next path closed.
  Future<String> nextClosed() {
    final wait = Completer<String>();
    _closeWaits.add(wait);
    return wait.future;
  }

  /// The next packet received.
  Future<(String, Uint8List)> nextData() {
    final wait = Completer<(String, Uint8List)>();
    _dataWaits.add(wait);
    return wait.future;
  }
}

void main() {
  group('two carriers over webrtc_dart', () {
    late Watched a;
    late Watched b;

    WebRtcCarrier carrier(String ownHex) => WebRtcCarrier(
          ownPubkeyHex: ownHex,
          engine: WebRtcDartEngine(),
          stunUrls: () => const [],
          runsLan: false,
        );

    setUp(() {
      a = Watched(carrier(aHex));
      b = Watched(carrier(bHex));
    });

    tearDown(() async {
      await a.carrier.dispose();
      await b.carrier.dispose();
    });

    /// Makes both cards, swaps them, and waits until both paths are open.
    Future<void> connect() async {
      final aOpened = a.nextOpened();
      final bOpened = b.nextOpened();
      final cardA = await a.carrier.makeCard(bHex);
      final cardB = await b.carrier.makeCard(aHex);
      await a.carrier.complete(bHex, cardB);
      await b.carrier.complete(aHex, cardA);
      expect(await aOpened, 'wan/$bHex');
      expect(await bOpened, 'wan/$aHex');
    }

    test('two carriers connect from swapped cards and carry a packet each way',
        () async {
      await connect();
      expect(a.carrier.hasPath('wan/$bHex'), isTrue);
      expect(b.carrier.hasPath('wan/$aHex'), isTrue);

      final toB = packet(GrassrootsPacket.maxIpPacketBytes, 1);
      final bGot = b.nextData();
      expect(await a.carrier.sendToPeer('wan/$bHex', toB), isTrue);
      final (bPath, bData) = await bGot;
      expect(bPath, 'wan/$aHex');
      expect(bData, toB);

      final toA = packet(GrassrootsPacket.maxIpPacketBytes, 2);
      final aGot = a.nextData();
      expect(await b.carrier.sendToPeer('wan/$aHex', toA), isTrue);
      final (aPath, aData) = await aGot;
      expect(aPath, 'wan/$bHex');
      expect(aData, toA);
    }, timeout: Timeout.none);

    test("a's close is reported by b from the channel's close", () async {
      await connect();
      final bClosed = b.nextClosed();
      await a.carrier.close('wan/$bHex');
      expect(await bClosed, 'wan/$aHex');
      expect(b.carrier.hasPath('wan/$aHex'), isFalse);
    }, timeout: Timeout.none);

    test("a's own close is not reported to a", () async {
      await connect();
      final bClosed = b.nextClosed();
      await a.carrier.close('wan/$bHex');
      expect(a.carrier.hasPath('wan/$bHex'), isFalse);
      await bClosed;
      // The close has crossed to b and back; a reported nothing for it.
      expect(a.closed, isEmpty);
    }, timeout: Timeout.none);

    test(
        'a second card for the same peer replaces the first connection, and '
        "the first one's close is not reported", () async {
      await connect();
      final bClosed = b.nextClosed();
      final aOpened = a.nextOpened();
      final bOpened = b.nextOpened();
      final cardA = await a.carrier.makeCard(bHex);
      expect(a.carrier.hasPath('wan/$bHex'), isFalse);
      expect(await bClosed, 'wan/$aHex');
      final cardB = await b.carrier.makeCard(aHex);
      await a.carrier.complete(bHex, cardB);
      await b.carrier.complete(aHex, cardA);
      expect(await aOpened, 'wan/$bHex');
      expect(await bOpened, 'wan/$aHex');

      // The second connection carries a packet; the first one's close was
      // never reported by a.
      final toB = packet(64, 3);
      final bGot = b.nextData();
      expect(await a.carrier.sendToPeer('wan/$bHex', toB), isTrue);
      expect((await bGot).$2, toB);
      expect(a.closed, isEmpty);
      expect(a.opened, ['wan/$bHex', 'wan/$bHex']);
    }, timeout: Timeout.none);

    test('a card for which no card was made is a StateError', () async {
      final cardB = await b.carrier.makeCard(aHex);
      await expectLater(
          a.carrier.complete(bHex, cardB), throwsA(isA<StateError>()));
    }, timeout: Timeout.none);

    test(
        'a malformed card is a FormatException and the pending connection '
        'still completes with the right card afterwards', () async {
      final aOpened = a.nextOpened();
      final bOpened = b.nextOpened();
      final cardA = await a.carrier.makeCard(bHex);
      final cardB = await b.carrier.makeCard(aHex);
      await expectLater(a.carrier.complete(bHex, 'not a card'),
          throwsA(isA<FormatException>()));
      await expectLater(a.carrier.complete(bHex, '{"u":"x"}'),
          throwsA(isA<FormatException>()));
      await a.carrier.complete(bHex, cardB);
      await b.carrier.complete(aHex, cardA);
      expect(await aOpened, 'wan/$bHex');
      expect(await bOpened, 'wan/$aHex');
    }, timeout: Timeout.none);

    test(
        'a packet of 1201 bytes, or any packet before the channel opens, is '
        'refused', () async {
      final aOpened = a.nextOpened();
      final bOpened = b.nextOpened();
      final cardA = await a.carrier.makeCard(bHex);
      final cardB = await b.carrier.makeCard(aHex);
      final early = packet(64, 4);
      expect(await a.carrier.sendToPeer('wan/$bHex', early), isFalse);
      await a.carrier.complete(bHex, cardB);
      expect(await a.carrier.sendToPeer('wan/$bHex', early), isFalse);
      await b.carrier.complete(aHex, cardA);
      await aOpened;
      await bOpened;

      expect(
          await a.carrier.sendToPeer(
              'wan/$bHex', packet(GrassrootsPacket.maxIpPacketBytes + 1, 5)),
          isFalse);
      // Nothing refused was queued: the first packet b receives is the one
      // sent after the open.
      final late = packet(64, 6);
      final bGot = b.nextData();
      expect(await a.carrier.sendToPeer('wan/$bHex', late), isTrue);
      expect((await bGot).$2, late);
    }, timeout: Timeout.none);
  });

  group('the carrier over a fake engine', () {
    late FakeWebRtcEngine engine;
    late DateTime clock;
    late List<String> stunUrls;
    late Watched watched;

    WebRtcCarrier carrier({required String ownHex, bool runsLan = false}) =>
        WebRtcCarrier(
          ownPubkeyHex: ownHex,
          engine: engine,
          stunUrls: () => stunUrls,
          runsLan: runsLan,
          now: () => clock,
        );

    setUp(() {
      engine = FakeWebRtcEngine();
      clock = DateTime.utc(2026, 12, 3);
      stunUrls = const [];
    });

    tearDown(() => watched.carrier.dispose());

    test(
        'a dispose while the peer is made leaves no connection, and makeCard '
        'throws', () async {
      watched = Watched(carrier(ownHex: aHex));
      final entered = Completer<void>();
      final gate = Completer<void>();
      engine.createGate = () {
        entered.complete();
        return gate.future;
      };
      final made = watched.carrier.makeCard(bHex);
      await entered.future;
      await watched.carrier.dispose();
      gate.complete();
      await expectLater(made, throwsA(isA<StateError>()));
      expect(engine.peers.single.isClosed, isTrue);
      expect(watched.carrier.hasPath('wan/$bHex'), isFalse);
      expect(watched.carrier.debugSweepScheduled, isFalse);

      // After the dispose, neither a card nor an answer is made.
      await expectLater(
          watched.carrier.makeCard(bHex), throwsA(isA<StateError>()));
      expect(engine.stunUrlsAtCreate, hasLength(1));
      await expectLater(
          watched.carrier
              .complete(bHex, WebRtcCard.cut(FakeWebRtcPeer.offer).encode()),
          throwsA(isA<StateError>()));
      expect(engine.peers.single.answers, isEmpty);
    }, timeout: Timeout.none);

    test(
        'closePeer on a pending card leaves no connection, no path and no '
        'sweep, and is not reported', () async {
      watched = Watched(carrier(ownHex: aHex));
      final card = await watched.carrier.makeCard(bHex);
      final peer = engine.peers.single;
      expect(watched.carrier.debugSweepScheduled, isTrue);

      await watched.carrier.closePeer(bHex);
      expect(peer.isClosed, isTrue);
      expect(watched.carrier.hasPath('wan/$bHex'), isFalse);
      expect(watched.carrier.debugSweepScheduled, isFalse);
      expect(watched.closed, isEmpty);
      // No connection is left for the peer's card to complete.
      await expectLater(
          watched.carrier.complete(bHex, card), throwsA(isA<StateError>()));
      expect(peer.answers, isEmpty);
    }, timeout: Timeout.none);

    test(
        'a pending card older than 120 s is closed by the sweep and leaves no '
        'path', () async {
      watched = Watched(carrier(ownHex: aHex));
      final card = await watched.carrier.makeCard(bHex);
      final peer = engine.peers.single;
      expect(watched.carrier.debugSweepScheduled, isTrue);

      clock = clock.add(const Duration(seconds: 120));
      watched.carrier.debugSweepPending();
      expect(peer.isClosed, isFalse);

      clock = clock.add(const Duration(seconds: 1));
      watched.carrier.debugSweepPending();
      expect(peer.isClosed, isTrue);
      expect(watched.carrier.hasPath('wan/$bHex'), isFalse);
      expect(watched.carrier.debugSweepScheduled, isFalse);
      expect(watched.closed, isEmpty);
      await expectLater(
          watched.carrier.complete(bHex, card), throwsA(isA<StateError>()));
      expect(peer.answers, isEmpty);
    }, timeout: Timeout.none);

    test(
        'the side with the smaller key answers with a=setup:passive for the '
        'remote, the other with active', () async {
      watched = Watched(carrier(ownHex: aHex));
      final b = carrier(ownHex: bHex);
      addTearDown(b.dispose);
      final cardA = await watched.carrier.makeCard(bHex);
      final cardB = await b.makeCard(aHex);
      await watched.carrier.complete(bHex, cardB);
      await b.complete(aHex, cardA);
      final [aPeer, bPeer] = engine.peers;
      expect(aPeer.answers.single, contains('a=setup:passive\r\n'));
      expect(bPeer.answers.single, contains('a=setup:active\r\n'));
    }, timeout: Timeout.none);

    test('the ICE servers are stunUrls() at createPeer', () async {
      watched = Watched(carrier(ownHex: aHex));
      stunUrls = const ['stun:one.example:3478'];
      await watched.carrier.makeCard(bHex);
      stunUrls = const ['stun:two.example:3478', 'stun:three.example:3478'];
      await watched.carrier.makeCard(bHex);
      expect(engine.stunUrlsAtCreate, [
        ['stun:one.example:3478'],
        ['stun:two.example:3478', 'stun:three.example:3478'],
      ]);
    }, timeout: Timeout.none);

    /// Makes a's card, completes it, and opens both channels with [pair] as
    /// the selected pair; returns the path a reports.
    Future<String> openWith(WebRtcSelectedPair? pair,
        {required bool runsLan}) async {
      watched = Watched(carrier(ownHex: aHex, runsLan: runsLan));
      final opened = watched.nextOpened();
      final card = await watched.carrier.makeCard(bHex);
      await watched.carrier.complete(bHex, card);
      final peer = engine.peers.single;
      peer.pair = pair;
      peer.ownChannels.single.open();
      peer.deliverChannel(FakeWebRtcChannel()..open());
      return opened;
    }

    const hostHost = WebRtcSelectedPair(localType: 'host', remoteType: 'host');

    test('a host/host pair on a carrier that runs the LAN is lan', () async {
      expect(await openWith(hostHost, runsLan: true), 'lan/$bHex');
      expect(watched.carrier.hasPath('lan/$bHex'), isTrue);
      expect(watched.carrier.hasPath('wan/$bHex'), isFalse);
    }, timeout: Timeout.none);

    test('a host/host pair on a carrier that does not run the LAN is wan',
        () async {
      expect(await openWith(hostHost, runsLan: false), 'wan/$bHex');
    }, timeout: Timeout.none);

    test('a pair with a srflx candidate is wan', () async {
      expect(
          await openWith(
              const WebRtcSelectedPair(localType: 'srflx', remoteType: 'host'),
              runsLan: true),
          'wan/$bHex');
    }, timeout: Timeout.none);

    test('an unknown pair is wan', () async {
      expect(await openWith(null, runsLan: true), 'wan/$bHex');
    }, timeout: Timeout.none);

    test(
        'a packet before the channel opens is refused and not handed to the '
        'channel', () async {
      watched = Watched(carrier(ownHex: aHex));
      final card = await watched.carrier.makeCard(bHex);
      await watched.carrier.complete(bHex, card);
      final peer = engine.peers.single;
      peer.ownChannels.single.open();
      expect(await watched.carrier.sendToPeer('wan/$bHex', packet(64, 7)),
          isFalse);
      expect(peer.ownChannels.single.sent, isEmpty);
    }, timeout: Timeout.none);
  });
}
