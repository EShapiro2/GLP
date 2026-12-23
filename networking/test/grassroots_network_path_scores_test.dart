import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:flutter_test/flutter_test.dart';
import 'package:sodium_libs/sodium_libs_sumo.dart';

import 'package:grassroots_networking/src/grassroots_network.dart';
import 'package:grassroots_networking_core/src/models/underlay.dart';
import 'package:grassroots_networking_core/src/paths/path_record.dart';
import 'package:grassroots_networking_core/src/paths/path_scores.dart';
import 'package:grassroots_networking_core/src/transport/local_network.dart';

import 'helpers/linked_pair.dart';
import 'helpers/sodium_test_bootstrap.dart';

/// The layer keeps a record of each path to a peer, with a delivery score by
/// one rule on the PAN, the LAN and the WAN, and reports the peer's addresses
/// by `onPeerAddress` (GNA, decision 45).  The arithmetic and the rules of
/// what counts are the core's (`path_record_test.dart`,
/// `path_scores_test.dart`); here, that the layer feeds them.
void main() {
  TestWidgetsFlutterBinding.ensureInitialized();

  late SodiumSumo sodium;
  setUpAll(() async {
    sodium = await initTestSodium();
  });
  setUp(mockPlatformChannels);

  List<(String, Underlay, String, PeerAddressStatus)> reportsOf(
      GrassrootsNetwork layer) {
    final reports = <(String, Underlay, String, PeerAddressStatus)>[];
    layer.onPeerAddress = (pk, underlay, address, status) =>
        reports.add((hexOf(pk), underlay, address, status));
    return reports;
  }

  PathRecord recordOf(
          GrassrootsNetwork layer, Uint8List pk, Underlay underlay) =>
      layer.pathRecords(pk).singleWhere((r) => r.underlay == underlay);

  test(
      'one record per path, the PAN\'s without an address, each raised by its '
      'session; the addresses GLP did not supply are reported answered, on '
      'both sides', () async {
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

    final calleeHex = hexOf(pair.calleePk);
    final dialerHex = hexOf(pair.dialerPk);
    expect(atDialer, [
      (
        calleeHex,
        Underlay.lan,
        pair.lanAddressOf(pair.callee),
        PeerAddressStatus.answered
      ),
    ], reason: 'the WAN address is GLP\'s own, and the PAN has none');
    expect(atCallee, [
      (
        dialerHex,
        Underlay.lan,
        pair.lanAddressOf(pair.dialer),
        PeerAddressStatus.answered
      ),
      (
        dialerHex,
        Underlay.wan,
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
    final before = recordOf(pair.dialer, pair.calleePk, Underlay.wan);
    expect(await pair.deliver(payload), Underlay.pan);
    await pair.settled();
    expect(recordOf(pair.dialer, pair.calleePk, Underlay.pan).score,
        greaterThan(70));
    final wan = recordOf(pair.dialer, pair.calleePk, Underlay.wan);
    expect((wan.score, wan.sent, wan.acked),
        (before.score, before.sent, before.acked),
        reason: 'nothing of the message went over the WAN');

    pair.dialer.debugExhaustIpAttempts(Underlay.pan, pair.calleePk);
    await pair.until(Underlay.pan, reachable: false);
    expect(await pair.deliver(payload), Underlay.wan);
    await pair.settled();
    expect(recordOf(pair.dialer, pair.calleePk, Underlay.wan).score,
        greaterThan(70));
  }, timeout: Timeout.none);

  test(
      'an address that answers no dial while the peer is heard elsewhere '
      'counts a failure each time, and is reported unanswered at the third, '
      'once', () async {
    final pair = await LinkedPair.start(sodium, 0x25, 0x26);
    if (pair == null) return;
    await pair.connectWan();
    final reports = reportsOf(pair.dialer);
    // A port that takes datagrams and answers none.
    final deaf =
        await RawDatagramSocket.bind(InternetAddress.loopbackIPv4, 0);
    addTearDown(deaf.close);
    final address = '127.0.0.1:${deaf.port}';

    PathRecord lan() => recordOf(pair.dialer, pair.calleePk, Underlay.lan);
    for (var dial = 1; dial <= 4; dial++) {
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
      expect(await pair.deliver([dial]), Underlay.wan);
      await ended.future;
      expect(lan().misses, dial);
      expect(reports, [
        if (dial >= PathScoring.missesToReport)
          (
            hexOf(pair.calleePk),
            Underlay.lan,
            address,
            PeerAddressStatus.unanswered
          ),
      ]);
    }
    expect(lan().score, closeTo(50 * 0.6 * 0.6 * 0.6 * 0.6, 1e-9));
  }, timeout: Timeout.none);

  test(
      'a session given up as silent counts a failure where the peer was heard '
      'elsewhere since', () async {
    final pair = await LinkedPair.start(sodium, 0x27, 0x28);
    if (pair == null) return;
    await pair.connectLan();
    await pair.connectWan();
    final lanBefore = recordOf(pair.dialer, pair.calleePk, Underlay.lan);
    final wanBefore = recordOf(pair.dialer, pair.calleePk, Underlay.wan);
    expect(wanBefore.lastAnsweredAt!.isAfter(lanBefore.lastAnsweredAt!), isTrue,
        reason: 'the WAN session is the later');

    // Every session has been silent for longer than no time at all.
    pair.dialer.debugRemoveStalePeers(staleThreshold: Duration.zero);
    final lan = recordOf(pair.dialer, pair.calleePk, Underlay.lan);
    final wan = recordOf(pair.dialer, pair.calleePk, Underlay.wan);
    expect((lan.misses, lan.score), (1, lanBefore.score * 0.6));
    expect((wan.misses, wan.score), (0, wanBefore.score),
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
