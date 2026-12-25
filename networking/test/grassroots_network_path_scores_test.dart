import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:flutter_test/flutter_test.dart';
import 'package:sodium_libs/sodium_libs_sumo.dart';

import 'package:grassroots_networking/grassroots_networking.dart';
import 'package:grassroots_networking_core/src/paths/path_record.dart';
import 'package:grassroots_networking_core/src/transport/local_network.dart';

import 'helpers/linked_pair.dart';
import 'helpers/sodium_test_bootstrap.dart';

/// The layer keeps a record of each path to a peer, with a delivery score by
/// one rule on the PAN, the LAN and the WAN, and reports the peer's WAN
/// addresses by `wan.onPeerAddress` (GNA, decision 45).  The arithmetic and
/// the rules of what counts are the core's (`path_record_test.dart`,
/// `path_scores_test.dart`); here, that the layer feeds them.
void main() {
  TestWidgetsFlutterBinding.ensureInitialized();

  late SodiumSumo sodium;
  setUpAll(() async {
    sodium = await initTestSodium();
  });
  setUp(mockPlatformChannels);

  List<(String, String, PeerAddressStatus)> reportsOf(
      GrassrootsNetwork layer) {
    final reports = <(String, String, PeerAddressStatus)>[];
    layer.wan!.onPeerAddress = (pk, address, status) =>
        reports.add((hexOf(pk), address, status));
    return reports;
  }

  PathRecord recordOf(
          GrassrootsNetwork layer, Uint8List pk, Underlay underlay) =>
      layer.pathRecords(pk).singleWhere((r) => r.underlay == underlay);

  test(
      'one record per path, the PAN\'s without an address, each raised by its '
      'session; a WAN address GLP did not supply is reported answered, a LAN '
      'one never', () async {
    final pair = await LinkedPair.start(sodium, 0x21, 0x22);
    if (pair == null) return;
    final atDialer = reportsOf(pair.dialer);
    final atCallee = reportsOf(pair.callee);
    await pair.connectAll();
    // The callee has heard the dialer on each path once it reports it
    // reachable there.
    expect(
        pair.dialer
            .pathRecords(pair.calleePk)
            .map((r) => (r.underlay, r.address, r.source)),
        [
          (Underlay.pan, null, null),
          (Underlay.lan, pair.lanAddressOf(pair.callee), PathSource.dnsSd),
          (Underlay.wan, pair.wanAddressOf(pair.callee), PathSource.glp),
        ]);
    expect(
        pair.callee
            .pathRecords(pair.dialerPk)
            .map((r) => (r.underlay, r.address, r.source)),
        [
          (Underlay.pan, null, null),
          (Underlay.lan, pair.lanAddressOf(pair.dialer), PathSource.session),
          (Underlay.wan, pair.wanAddressOf(pair.dialer), PathSource.session),
        ]);
    for (final record in [
      ...pair.dialer.pathRecords(pair.calleePk),
      ...pair.callee.pathRecords(pair.dialerPk),
    ]) {
      expect(record.score, 70,
          reason: '50 raised by one completed session, on $record');
      expect(record.lastAnsweredAt, isNotNull);
    }

    expect(atDialer, isEmpty, reason: 'the WAN address is GLP\'s own');
    expect(atCallee, [
      (
        hexOf(pair.dialerPk),
        pair.wanAddressOf(pair.dialer),
        PeerAddressStatus.answered
      ),
    ]);
  }, timeout: Timeout.none);

  test(
      'the fragments acknowledged fill the windows of the path that carried '
      'them, over the PAN and over IP alike', () async {
    final pair = await LinkedPair.start(sodium, 0x23, 0x24);
    if (pair == null) return;
    await pair.connectPan();
    await pair.connectWan();

    // More than a window of fragments on either carrier.
    final payload = List.filled(60 * 1024, 7);
    (double, int, int) deliveriesOver(Underlay underlay) {
      final record = recordOf(pair.dialer, pair.calleePk, underlay);
      return (record.score, record.sent, record.acked);
    }

    // How much of it is acknowledged before its retransmission is due is the
    // machine's to decide; that the path's own record holds it is not.
    final (pan, wan) =
        (deliveriesOver(Underlay.pan), deliveriesOver(Underlay.wan));
    expect(await pair.deliver(payload), Underlay.pan);
    await pair.settled();
    final panAfter = deliveriesOver(Underlay.pan);
    expect(panAfter, isNot(pan));
    expect(deliveriesOver(Underlay.wan), wan,
        reason: 'nothing of the message went over the WAN');

    pair.dialer.debugExhaustIpAttempts(Underlay.pan, pair.calleePk);
    await pair.until(Underlay.pan, reachable: false);
    expect(await pair.deliver(payload), Underlay.wan);
    await pair.settled();
    expect(deliveriesOver(Underlay.wan), isNot(wan));
  }, timeout: Timeout.none);

  test(
      'a WAN address that answers no dial while the peer is heard elsewhere '
      'counts a failure each time, and is reported unanswered at the third, '
      'once', () async {
    final pair = await LinkedPair.start(sodium, 0x31, 0x32);
    if (pair == null) return;
    await pair.connectPan();
    final reports = <(String, String, PeerAddressStatus)>[];
    final reported = Completer<void>();
    pair.dialer.wan!.onPeerAddress = (pk, address, status) {
      reports.add((hexOf(pk), address, status));
      if (!reported.isCompleted) reported.complete();
    };
    final deaf = await _DeafPort.bind(InternetAddress(pair.wanHost));
    final address = deaf.address;

    PathRecord wan() => recordOf(pair.dialer, pair.calleePk, Underlay.wan);
    pair.dialer.wan!.putPeerAddress(pair.calleePk, address);
    expect((wan().address, wan().source, wan().misses),
        (address, PathSource.glp, 0));
    for (var dial = 1; dial <= 4; dial++) {
      final reached = deaf.nextDatagram();
      final swept = pair.dialer.debugSweepKnownPeers();
      // The peer is heard elsewhere once the dial has begun.
      await reached;
      expect(await pair.deliver([dial]), Underlay.pan);
      await swept;
      expect(wan().misses, dial);
      if (dial < PathScoring.missesToReport) {
        expect(reports, isEmpty);
      } else {
        await reported.future;
      }
    }
    expect(await pair.deliver([5]), Underlay.pan);
    expect(reports,
        [(hexOf(pair.calleePk), address, PeerAddressStatus.unanswered)]);
    expect(wan().score, closeTo(50 * 0.6 * 0.6 * 0.6 * 0.6, 1e-9));
  }, timeout: Timeout.none);

  test(
      'a LAN address that answers no dial while the peer is heard elsewhere '
      'counts a failure each time, and is not reported', () async {
    final pair = await LinkedPair.start(sodium, 0x25, 0x26);
    if (pair == null) return;
    await pair.connectWan();
    final reports = reportsOf(pair.dialer);
    final deaf = await _DeafPort.bind(InternetAddress.loopbackIPv4);
    final address = deaf.address;

    PathRecord lan() => recordOf(pair.dialer, pair.calleePk, Underlay.lan);
    for (var dial = 1; dial <= 4; dial++) {
      final reached = deaf.nextDatagram();
      final ended = Completer<void>();
      pair.dialer.debugOnLanRoundClosed = (_) => ended.complete();
      if (dial == 1) {
        pair.dialer.debugResolveLanInstance(pair.calleeId.lanToken, address);
        expect((lan().address, lan().source, lan().misses),
            (address, PathSource.dnsSd, 0));
      } else {
        await pair.dialer.debugDropIpPath(Underlay.lan, pair.calleePk);
        unawaited(pair.dialer.debugSweepKnownPeers());
      }
      await reached;
      expect(await pair.deliver([dial]), Underlay.wan);
      await ended.future;
      expect(lan().misses, dial);
    }
    expect(reports, isEmpty);
    expect(lan().score, closeTo(50 * 0.6 * 0.6 * 0.6 * 0.6, 1e-9));
  }, timeout: Timeout.none);

  test(
      'a LAN address that three handshakes in a row reach unanswered, the peer '
      'answering at another, has three failures as the layer drops it',
      () async {
    final pair = await LinkedPair.start(sodium, 0x2d, 0x2e);
    if (pair == null) return;
    final reports = reportsOf(pair.dialer);
    final deaf =
        await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
    addTearDown(deaf.close);
    final dead = '127.0.0.1:${deaf.port}';
    final live = pair.lanAddressOf(pair.callee);
    PathRecord at(String address) => pair.dialer
        .pathRecords(pair.calleePk)
        .singleWhere((r) => r.address == address);

    // Dialed at the dead port, resolved first, and at the live one, which
    // answers before the handshake is sent again.
    pair.dialer.debugResolveLanInstance(pair.calleeId.lanToken, dead);
    await pair.connectLan();
    for (var round = 2; round <= 3; round++) {
      expect(at(dead).misses, 0);
      await pair.dialer.debugDropIpPath(Underlay.lan, pair.calleePk);
      await pair.until(Underlay.lan, reachable: false);
      await pair.dialer.debugSweepKnownPeers();
      await pair.until(Underlay.lan, reachable: true);
    }
    expect(pair.dialer.debugLanAddressesOf(pair.calleePk), [live]);
    expect(at(dead).misses, PathScoring.missesToReport);
    expect(at(live).misses, 0);
    expect(reports, isEmpty);
  }, timeout: Timeout.none);

  test(
      'an exception the application throws at a report is its own, and the '
      'session reported stands', () async {
    final thrown = Completer<Object>();
    final pair = await runZonedGuarded(
        () => LinkedPair.start(sodium, 0x2f, 0x30), (error, _) {
      if (!thrown.isCompleted) thrown.complete(error);
    })!;
    if (pair == null) return;
    final mistake = StateError('the application\'s mistake');
    pair.callee.wan!.onPeerAddress =
        (pk, address, status) => throw mistake;
    await pair.connectWan();
    expect(await thrown.future, same(mistake));
  }, timeout: Timeout.none);

  test(
      'a session given up as silent counts a failure where the peer was heard '
      'elsewhere since', () async {
    final pair = await LinkedPair.start(sodium, 0x27, 0x28);
    if (pair == null) return;
    await pair.connectLan();
    await pair.connectWan();
    final [earlier, later] = [
      for (final underlay in [Underlay.lan, Underlay.wan])
        recordOf(pair.dialer, pair.calleePk, underlay),
    ]..sort((a, b) => a.lastAnsweredAt!.compareTo(b.lastAnsweredAt!));

    // Every session has been silent for longer than no time at all.
    pair.dialer.debugRemoveStalePeers(staleThreshold: Duration.zero);
    final failed = recordOf(pair.dialer, pair.calleePk, earlier.underlay);
    final last = recordOf(pair.dialer, pair.calleePk, later.underlay);
    expect((failed.misses, failed.score), (1, earlier.score * 0.6));
    expect((last.misses, last.score), (0, later.score),
        reason: 'heard nowhere after its last packet there');
  }, timeout: Timeout.none);

  test(
      'a change of the agent\'s own network starts the IP scores afresh and '
      'keeps the addresses and the PAN\'s score', () async {
    var network = loopbackIsLan;
    final pair = await LinkedPair.start(sodium, 0x29, 0x2a,
        dialerNetwork: () async => network);
    if (pair == null) return;
    await pair.connectAll();
    expect(pair.dialer.pathRecords(pair.calleePk).map((r) => r.score),
        [70, 70, 70],
        reason: 'the first read of the local network is no change of it');
    final addresses =
        pair.dialer.pathRecords(pair.calleePk).map((r) => r.address).toList();

    network = localNetworkFromPrefixes([
      localPrefixOf(InternetAddress('127.0.0.1')),
      localPrefixOf(InternetAddress('198.51.100.7')),
    ]);
    await pair.dialer.debugRefreshLocalNetwork();
    expect(pair.dialer.pathRecords(pair.calleePk).map((r) => r.score),
        [70, 50, 50]);
    expect(pair.dialer.pathRecords(pair.calleePk).map((r) => r.address),
        addresses);
  }, timeout: Timeout.none);

  test('a removed peer keeps no record', () async {
    final pair = await LinkedPair.start(sodium, 0x2b, 0x2c);
    if (pair == null) return;
    await pair.connectAll();
    pair.dialer.removeKnownPeer(pair.calleePk);
    expect(pair.dialer.pathRecords(pair.calleePk), isEmpty);
  }, timeout: Timeout.none);
}

/// A port that takes datagrams and answers none.
class _DeafPort {
  _DeafPort._(this._socket) {
    _socket.listen((event) {
      if (event != RawSocketEvent.read) return;
      while (_socket.receive() != null) {
        _next?.complete();
        _next = null;
      }
    });
  }

  static Future<_DeafPort> bind(InternetAddress host) async {
    final socket = await RawDatagramSocket.bind(host, 0);
    addTearDown(socket.close);
    return _DeafPort._(socket);
  }

  final RawDatagramSocket _socket;
  Completer<void>? _next;

  String get address => '${_socket.address.address}:${_socket.port}';

  /// Completes at the next datagram that arrives here.
  Future<void> nextDatagram() => (_next = Completer<void>()).future;
}
