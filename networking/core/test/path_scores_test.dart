import 'dart:typed_data';

import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:grassroots_networking_core/src/paths/path_record.dart';
import 'package:grassroots_networking_core/src/paths/path_scores.dart';

/// The rules of what counts toward a path's score, and when (GNA, decision
/// 45), driven with times passed in: no clock and no network.
void main() {
  const peer = 'aa';
  const home = '192.168.7.5:4000';
  const office = '192.168.7.6:4000';
  const public = '203.0.113.7:4000';

  const heartbeat = Duration(seconds: 10);

  final t0 = DateTime.utc(2026, 1, 1);
  DateTime at(int seconds) => t0.add(Duration(seconds: seconds));

  Uint8List session(int n) => Uint8List.fromList([n]);

  late Set<String> kept;
  late List<(String, PeerAddressStatus)> reported;
  late PathScores scores;

  setUp(() {
    kept = {peer};
    reported = [];
    scores = PathScores(
      keeps: kept.contains,
      onPeerAddress: (peerHex, address, status) =>
          reported.add((address, status)),
    );
  });

  PathRecord? recordAt(String? address, [Underlay? underlay]) => scores
      .recordsOf(peer)
      .where((r) =>
          r.address == address && (underlay == null || r.underlay == underlay))
      .firstOrNull;

  void answered(Underlay underlay, String? address, int sessionId, int when) =>
      scores.answered(peer, underlay,
          address: address, session: session(sessionId), at: at(when));

  /// Sends one fragment and settles it, [acknowledged] or not.
  Future<void> transmission(Underlay underlay, String? address,
      {required bool acknowledged, required int when}) async {
    final fragment = Object();
    await scores.transmit(fragment, peer, underlay,
        address: address, at: at(when), send: () async => true);
    acknowledged
        ? scores.acknowledged(fragment)
        : scores.unanswered(fragment);
  }

  /// A dial toward [addresses], whose handshake went to each [times] times
  /// and ended without a session.
  void unansweredDial(Underlay underlay, List<String> addresses,
      {required int from, required int to, int times = 4}) {
    final dial = scores.dialStarted(peer, underlay, at: at(from));
    for (var i = 0; i < times; i++) {
      for (final address in addresses) {
        scores.handshakeSent(peer, underlay, address: address);
      }
    }
    scores.dialEnded(dial, made: false);
  }

  group('sessions', () {
    test('a session is credited once, on its first authenticated packet', () {
      answered(Underlay.wan, public, 1, 0);
      expect(recordAt(public)!.score, closeTo(70, 1e-9));
      answered(Underlay.wan, public, 1, 5);
      expect(recordAt(public)!.score, closeTo(70, 1e-9));
      expect(recordAt(public)!.lastAnsweredAt, at(5));
      answered(Underlay.wan, public, 2, 6);
      expect(recordAt(public)!.score, closeTo(82, 1e-9));
    });

    test('a packet that comes late under an ended session credits it no more',
        () {
      answered(Underlay.wan, public, 1, 0);
      scores.sessionEnded(peer, Underlay.wan);
      answered(Underlay.wan, public, 1, 1);
      expect(recordAt(public)!.score, closeTo(70, 1e-9));
      expect(recordAt(public)!.lastAnsweredAt, at(1));
      // Its path may be closed by then, and have no address any more.
      answered(Underlay.wan, null, 1, 2);
      expect(scores.recordsOf(peer).single.lastAnsweredAt, at(2));
      scores.release(peer);
      kept.remove(peer);
      scores.release(peer);
      expect(scores.recordsOf(peer), isEmpty,
          reason: 'it opened no session');
    });

    test('a session whose packets come now at an address and now at none is '
        'credited once to each', () {
      for (var i = 0; i < 3; i++) {
        answered(Underlay.wan, null, 1, 2 * i);
        answered(Underlay.wan, public, 1, 2 * i + 1);
      }
      expect(recordAt(null)!.score, closeTo(70, 1e-9));
      expect(recordAt(public)!.score, closeTo(70, 1e-9));
      expect(scores.liveRecord(peer, Underlay.wan).address, public);
      expect(reported, hasLength(1));
    });

    test('a path without an address has one record on its underlay', () {
      answered(Underlay.pan, null, 1, 0);
      answered(Underlay.pan, null, 2, 1);
      final record = scores.recordsOf(peer).single;
      expect((record.underlay, record.address, record.source),
          (Underlay.pan, null, null));
      expect(record.score, closeTo(82, 1e-9));
      expect(reported, isEmpty, reason: 'there is no address to report');
    });

    test('the records come PAN, LAN, WAN, and cannot be changed', () {
      answered(Underlay.wan, public, 1, 0);
      answered(Underlay.lan, home, 2, 0);
      answered(Underlay.pan, null, 3, 0);
      final records = scores.recordsOf(peer);
      expect(records.map((r) => r.underlay), Underlay.values);
      expect(records.clear, throwsUnsupportedError);
      expect(scores.recordsOf('bb'), isEmpty);
    });
  });

  group('transmissions', () {
    test('30 transmissions close a window at the address they were sent to',
        () async {
      answered(Underlay.wan, public, 1, 0);
      for (var i = 0; i < 30; i++) {
        await transmission(Underlay.wan, public, acknowledged: true, when: 1);
      }
      expect(recordAt(public)!.score, closeTo(82, 1e-9));
      expect(recordAt(public)!.sent, 0);
    });

    test('a transmission counts once its outcome is known, not when sent',
        () async {
      answered(Underlay.wan, public, 1, 0);
      final fragment = Object();
      await scores.transmit(fragment, peer, Underlay.wan,
          address: public, at: at(1), send: () async => true);
      expect(recordAt(public)!.sent, 0);
      scores.acknowledged(fragment);
      expect((recordAt(public)!.sent, recordAt(public)!.acked), (1, 1));
      scores.acknowledged(fragment);
      expect(recordAt(public)!.sent, 1, reason: 'one outcome per sending');
    });

    test('an unanswered one waits until the peer is heard again, on any path',
        () async {
      answered(Underlay.lan, home, 1, 0);
      answered(Underlay.wan, public, 2, 0);
      await transmission(Underlay.lan, home, acknowledged: false, when: 1);
      expect(recordAt(home)!.sent, 0,
          reason: 'the peer may be asleep: nothing was heard from it since');
      answered(Underlay.wan, public, 2, 2);
      expect((recordAt(home)!.sent, recordAt(home)!.acked), (1, 0));
      await transmission(Underlay.lan, home, acknowledged: false, when: 1);
      expect(recordAt(home)!.sent, 2,
          reason: 'the peer was heard after it was sent: it counts at once');
    });

    test('ones sent after the peer\'s last packet are left out', () async {
      answered(Underlay.wan, public, 1, 0);
      for (var i = 0; i < 12; i++) {
        await transmission(Underlay.wan, public, acknowledged: false, when: 1);
      }
      scores.sessionEnded(peer, Underlay.wan);
      expect(recordAt(public)!.score, closeTo(70, 1e-9));
      // Nor do they count once the peer is back, there or elsewhere.
      answered(Underlay.pan, null, 2, 600);
      expect((recordAt(public)!.score, recordAt(public)!.sent), (70, 0));
      answered(Underlay.wan, public, 3, 601);
      expect(recordAt(public)!.score, closeTo(82, 1e-9));
      expect(recordAt(public)!.sent, 0);
    });

    test('one the carrier refused is no transmission', () async {
      answered(Underlay.wan, public, 1, 0);
      final fragment = Object();
      final sent = await scores.transmit(fragment, peer, Underlay.wan,
          address: public, at: at(1), send: () async => false);
      expect(sent, isFalse);
      answered(Underlay.wan, public, 1, 2);
      scores.unanswered(fragment);
      expect(recordAt(public)!.sent, 0);
    });

    test('the carrier is called at once, in the caller\'s own step', () {
      var called = false;
      scores.transmit(Object(), peer, Underlay.wan, address: public, at: t0,
          send: () async {
        called = true;
        return true;
      });
      expect(called, isTrue);
    });

    test('an outcome counts at the address the fragment was sent to', () async {
      answered(Underlay.wan, public, 1, 0);
      final fragment = Object();
      await scores.transmit(fragment, peer, Underlay.wan,
          address: '203.0.113.8:1', at: at(1), send: () async => true);
      scores.acknowledged(fragment);
      expect(recordAt(public)!.sent, 0,
          reason: 'no session stands at the address it went to');
    });

    test('a partial window counts at its session\'s end, from 10 on',
        () async {
      answered(Underlay.wan, public, 1, 0);
      for (var i = 0; i < 10; i++) {
        await transmission(Underlay.wan, public, acknowledged: true, when: 1);
      }
      scores.sessionEnded(peer, Underlay.wan);
      expect(recordAt(public)!.score, closeTo(82, 1e-9));

      answered(Underlay.wan, public, 2, 2);
      expect(recordAt(public)!.score, closeTo(89.2, 1e-9));
      for (var i = 0; i < 9; i++) {
        await transmission(Underlay.wan, public, acknowledged: true, when: 3);
      }
      // A session that replaces another ends it.
      answered(Underlay.wan, public, 3, 4);
      expect(recordAt(public)!.score, closeTo(93.52, 1e-9),
          reason: 'the new session alone is a sample');
      expect(recordAt(public)!.sent, 0);
    });

    test('one in flight when its session ends has no outcome', () async {
      answered(Underlay.wan, public, 1, 0);
      final fragment = Object();
      await scores.transmit(fragment, peer, Underlay.wan,
          address: public, at: at(1), send: () async => true);
      answered(Underlay.wan, public, 2, 2);
      scores.unanswered(fragment);
      expect(recordAt(public)!.sent, 0);
    });
  });

  group('failures', () {
    test('a dial unanswered counts only if the peer was heard elsewhere since',
        () {
      scores.addressLearned(peer, Underlay.wan, public, PathSource.glp);
      unansweredDial(Underlay.wan, [public], from: 0, to: 5);
      expect(recordAt(public)!.misses, 0, reason: 'heard nowhere');

      answered(Underlay.pan, null, 1, 6);
      unansweredDial(Underlay.wan, [public], from: 7, to: 12);
      expect(recordAt(public)!.misses, 0, reason: 'not heard since the dial');

      final dial = scores.dialStarted(peer, Underlay.wan, at: at(13));
      scores.handshakeSent(peer, Underlay.wan, address: public);
      scores.handshakeSent(peer, Underlay.wan, address: public);
      answered(Underlay.pan, null, 1, 14);
      scores.dialEnded(dial, made: false);
      expect(recordAt(public)!.misses, 1);
      expect(recordAt(public)!.score, closeTo(30, 1e-9));
    });

    test('a LAN dial counts the addresses that did not answer, not the one '
        'that did nor one that merely lost the race', () {
      for (final address in [home, office]) {
        scores.addressLearned(peer, Underlay.lan, address, PathSource.dnsSd);
      }
      final race = scores.dialStarted(peer, Underlay.lan, at: at(0));
      scores.handshakeSent(peer, Underlay.lan, address: home);
      scores.handshakeSent(peer, Underlay.lan, address: office);
      answered(Underlay.lan, office, 1, 0);
      scores.dialEnded(race, made: true, address: office);
      expect(recordAt(home)!.misses, 0,
          reason: 'its one handshake had no time to be answered');
      scores.sessionEnded(peer, Underlay.lan);

      final dial = scores.dialStarted(peer, Underlay.lan, at: at(10));
      for (var i = 0; i < 2; i++) {
        scores.handshakeSent(peer, Underlay.lan, address: home);
        scores.handshakeSent(peer, Underlay.lan, address: office);
      }
      answered(Underlay.lan, office, 2, 12);
      scores.dialEnded(dial, made: true, address: office);
      expect(recordAt(home)!.misses, 1);
      expect(recordAt(office)!.misses, 0);
    });

    test('the address of a session made is no failure, though no packet has '
        'authenticated on it yet', () {
      answered(Underlay.pan, null, 1, 0);
      final dial = scores.dialStarted(peer, Underlay.wan, at: at(0));
      for (var i = 0; i < 2; i++) {
        scores.handshakeSent(peer, Underlay.wan, address: public);
      }
      scores.dialEnded(dial, made: true, address: public);
      expect(recordAt(public)!.misses, 0);
      expect(recordAt(public)!.score, 50, reason: 'nor is it a sample yet');
    });

    test('a silent session counts only if the peer was heard elsewhere an '
        'interval after its last packet here', () {
      answered(Underlay.lan, home, 1, 0);
      answered(Underlay.wan, public, 2, 1);
      // Both paths go quiet together: the peer sleeps.
      scores.sessionSilent(peer, Underlay.lan, interval: heartbeat);
      expect(recordAt(home)!.misses, 0);

      answered(Underlay.lan, home, 3, 20);
      answered(Underlay.wan, public, 2, 30);
      scores.sessionSilent(peer, Underlay.lan, interval: heartbeat);
      expect(recordAt(home)!.misses, 1);
    });

    test('a session whose attempts ran out counts once, its window first',
        () async {
      answered(Underlay.lan, home, 1, 0);
      answered(Underlay.wan, public, 2, 0);
      for (var i = 0; i < 10; i++) {
        await transmission(Underlay.lan, home, acknowledged: false, when: 1);
      }
      answered(Underlay.wan, public, 2, 25);
      scores.attemptsExhausted(peer, Underlay.lan,
          at: at(31), interval: heartbeat);
      // 70, the window's 0 of 10, then the failure.
      expect(recordAt(home)!.score, closeTo(70 * 0.6 * 0.6, 1e-9));
      expect(recordAt(home)!.misses, 1);
      scores.sessionSilent(peer, Underlay.lan, interval: Duration.zero);
      scores.sessionEnded(peer, Underlay.lan);
      expect(recordAt(home)!.misses, 1);
    });

    test('attempts that ran out with the peer heard on this path alone count '
        'a failure: it is awake, and the path does not deliver', () {
      answered(Underlay.wan, public, 1, 0);
      answered(Underlay.wan, public, 1, 25);
      scores.attemptsExhausted(peer, Underlay.wan,
          at: at(31), interval: heartbeat);
      expect(recordAt(public)!.misses, 1);
      expect(recordAt(public)!.score, closeTo(70 * 0.6, 1e-9));
    });

    test('attempts that ran out with the peer heard nowhere lately count no '
        'failure', () {
      answered(Underlay.wan, public, 1, 0);
      scores.attemptsExhausted(peer, Underlay.wan,
          at: at(31), interval: heartbeat);
      expect(recordAt(public)!.misses, 0);
    });

    test('nor do attempts that ran out on a peer that fell asleep as they '
        'began', () {
      answered(Underlay.lan, home, 1, 0);
      // The first attempt is made at 1; the last of the peer comes elsewhere.
      answered(Underlay.wan, public, 2, 2);
      scores.attemptsExhausted(peer, Underlay.lan,
          at: at(31), interval: heartbeat);
      expect(recordAt(home)!.misses, 0);
    });

    test('a LAN address the layer drops as unanswered has the failures in a '
        'row that dropped it, those of the races it lost with them', () {
      for (final address in [home, office]) {
        scores.addressLearned(peer, Underlay.lan, address, PathSource.dnsSd);
      }
      final dial = scores.dialStarted(peer, Underlay.lan, at: at(0));
      scores.handshakeSent(peer, Underlay.lan, address: home);
      scores.handshakeSent(peer, Underlay.lan, address: office);
      answered(Underlay.lan, office, 1, 0);
      scores.dialEnded(dial, made: true, address: office);
      expect(recordAt(home)!.misses, 0);

      scores.lanAddressDropped(peer, home);
      expect(recordAt(home)!.misses, PathScoring.missesToReport);
      expect(recordAt(home)!.score, closeTo(50 * 0.6 * 0.6 * 0.6, 1e-9));
      scores.lanAddressDropped(peer, home);
      expect(recordAt(home)!.misses, PathScoring.missesToReport);
      expect(reported, isEmpty);
    });
  });

  group('the agent\'s own network', () {
    test('a change resets the IP records, keeps their addresses, and leaves '
        'the PAN alone', () async {
      answered(Underlay.pan, null, 1, 0);
      answered(Underlay.lan, home, 2, 0);
      answered(Underlay.wan, public, 3, 0);
      await transmission(Underlay.wan, public, acknowledged: true, when: 0);
      final inFlight = Object();
      await scores.transmit(inFlight, peer, Underlay.wan,
          address: public, at: at(0), send: () async => true);

      scores.networkChanged(at(1));

      for (final address in [home, public]) {
        final record = recordAt(address)!;
        expect(record.score, 50);
        expect(record.sent, 0);
        expect(record.lastAnsweredAt, at(0));
      }
      expect(recordAt(null, Underlay.pan)!.score, closeTo(70, 1e-9));
      scores.acknowledged(inFlight);
      expect(recordAt(public)!.sent, 0,
          reason: 'it was sent on the network left');
    });

    test('a failure that began before the change counts for nothing', () {
      scores.addressLearned(peer, Underlay.wan, public, PathSource.glp);
      final dial = scores.dialStarted(peer, Underlay.wan, at: at(0));
      for (var i = 0; i < 2; i++) {
        scores.handshakeSent(peer, Underlay.wan, address: public);
      }
      scores.networkChanged(at(1));
      answered(Underlay.pan, null, 1, 2);
      scores.dialEnded(dial, made: false);
      expect(recordAt(public)!.misses, 0);
    });

    test('nor does a session not heard in since the change', () {
      answered(Underlay.pan, null, 1, 0);
      answered(Underlay.lan, home, 2, 0);
      answered(Underlay.wan, public, 3, 0);
      scores.networkChanged(at(3));
      answered(Underlay.pan, null, 1, 25);
      scores.sessionSilent(peer, Underlay.wan, interval: heartbeat);
      scores.attemptsExhausted(peer, Underlay.lan,
          at: at(31), interval: heartbeat);
      for (final address in [home, public]) {
        expect((recordAt(address)!.misses, recordAt(address)!.score), (0, 50));
      }
    });

    test('attempts that ran out soon after the change count, the peer having '
        'been heard since it', () {
      answered(Underlay.wan, public, 1, 0);
      scores.networkChanged(at(25));
      answered(Underlay.wan, public, 1, 28);
      scores.attemptsExhausted(peer, Underlay.wan,
          at: at(31), interval: heartbeat);
      expect(recordAt(public)!.misses, 1);
    });
  });

  group('addresses', () {
    test('the latest WAN address replaces the earlier, but not the one a '
        'session stands at', () {
      scores.addressLearned(peer, Underlay.wan, public, PathSource.glp);
      scores.addressLearned(
          peer, Underlay.wan, '203.0.113.8:1', PathSource.glp);
      expect(scores.recordsOf(peer).map((r) => r.address), ['203.0.113.8:1']);

      answered(Underlay.wan, public, 1, 0);
      expect(scores.recordsOf(peer).map((r) => r.address), [public]);
      scores.addressLearned(
          peer, Underlay.wan, '203.0.113.9:1', PathSource.glp);
      expect(scores.recordsOf(peer).map((r) => r.address),
          unorderedEquals([public, '203.0.113.9:1']));
    });

    test('a peer has four LAN records at most: the lowest score goes, then '
        'the oldest answer, and never a session\'s', () {
      answered(Underlay.lan, '10.0.0.1:1', 1, 0);
      scores.sessionEnded(peer, Underlay.lan);
      answered(Underlay.lan, '10.0.0.2:1', 2, 5);
      scores.sessionEnded(peer, Underlay.lan);
      for (final address in ['10.0.0.3:1', '10.0.0.4:1']) {
        scores.addressLearned(peer, Underlay.lan, address, PathSource.dnsSd);
      }
      answered(Underlay.lan, '10.0.0.3:1', 3, 6);
      scores.addressLearned(peer, Underlay.lan, '10.0.0.5:1', PathSource.dnsSd);
      expect(recordAt('10.0.0.4:1'), isNull, reason: 'the lowest score');
      answered(Underlay.lan, '10.0.0.5:1', 4, 7);
      scores.sessionEnded(peer, Underlay.lan);
      answered(Underlay.lan, '10.0.0.3:1', 5, 8);
      scores.addressLearned(peer, Underlay.lan, '10.0.0.6:1', PathSource.dnsSd);
      expect(recordAt('10.0.0.1:1'), isNull,
          reason: 'of equal scores, the oldest answer');
      expect(scores.recordsOf(peer), hasLength(4));
    });

    test('a dial that reaches more than four LAN addresses leaves four, the '
        'one that answered among them', () {
      final dial = scores.dialStarted(peer, Underlay.lan, at: at(0));
      for (var i = 1; i <= 9; i++) {
        scores.handshakeSent(peer, Underlay.lan, address: '10.0.0.$i:1');
      }
      answered(Underlay.lan, '10.0.0.7:1', 1, 1);
      scores.dialEnded(dial, made: true, address: '10.0.0.7:1');
      expect(scores.recordsOf(peer), hasLength(PathScoring.maxLanAddresses));
      expect(recordAt('10.0.0.7:1'), isNotNull);
    });

    test('an address the layer comes to classify under the other IP underlay '
        'moves there with its record', () {
      scores.addressLearned(peer, Underlay.wan, home, PathSource.glp);
      answered(Underlay.lan, home, 1, 0);
      final record = scores.recordsOf(peer).single;
      expect((record.underlay, record.source), (Underlay.lan, PathSource.glp));
    });

    test('a dial records an address nothing else is known of as dialed', () {
      unansweredDial(Underlay.wan, [public], from: 0, to: 5);
      expect(recordAt(public)!.source, PathSource.dialed);
      scores.addressLearned(peer, Underlay.wan, public, PathSource.glp);
      expect(recordAt(public)!.source, PathSource.glp);
      scores.addressLearned(peer, Underlay.wan, public, PathSource.dnsSd);
      expect(recordAt(public)!.source, PathSource.glp,
          reason: 'what GLP supplied stays GLP\'s');
    });

    test('a peer neither kept nor in session has no records', () {
      const stranger = 'bb';
      scores.answered(stranger, Underlay.lan,
          address: home, session: session(1), at: t0);
      expect(scores.recordsOf(stranger), hasLength(1));
      scores.sessionEnded(stranger, Underlay.lan);
      expect(scores.recordsOf(stranger), isEmpty);

      final dial = scores.dialStarted(stranger, Underlay.lan, at: t0);
      scores.handshakeSent(stranger, Underlay.lan, address: home);
      scores.dialEnded(dial, made: false);
      expect(scores.recordsOf(stranger), isEmpty);

      answered(Underlay.wan, public, 1, 0);
      scores.sessionEnded(peer, Underlay.wan);
      expect(scores.recordsOf(peer), hasLength(1));
      kept.remove(peer);
      scores.release(peer);
      expect(scores.recordsOf(peer), isEmpty);
    });

    test('the record of the live path is the one its session stands on', () {
      scores.addressLearned(peer, Underlay.lan, office, PathSource.dnsSd);
      answered(Underlay.lan, home, 1, 0);
      expect(scores.liveRecord(peer, Underlay.lan).address, home);
      final none = scores.liveRecord(peer, Underlay.pan);
      expect((none.underlay, none.score), (Underlay.pan, 50));
    });
  });

  group('onPeerAddress', () {
    /// One dial unanswered while the peer is heard on the PAN.
    void miss(int from,
        {Underlay underlay = Underlay.wan, String address = public}) {
      final dial = scores.dialStarted(peer, underlay, at: at(from));
      for (var i = 0; i < 4; i++) {
        scores.handshakeSent(peer, underlay, address: address);
      }
      answered(Underlay.pan, null, 9, from + 1);
      scores.dialEnded(dial, made: false);
    }

    test('tells an address GLP did not supply answered, once', () {
      answered(Underlay.wan, public, 1, 0);
      answered(Underlay.wan, public, 1, 1);
      answered(Underlay.wan, public, 2, 2);
      expect(reported, [(public, PeerAddressStatus.answered)]);
    });

    test('does not tell one GLP supplied answered', () {
      scores.addressLearned(peer, Underlay.wan, public, PathSource.glp);
      answered(Underlay.wan, public, 1, 0);
      expect(reported, isEmpty);
    });

    test('tells the third counted failure in a row unanswered, once, and the '
        'next session answered, whoever supplied the address', () {
      scores.addressLearned(peer, Underlay.wan, public, PathSource.glp);
      miss(0);
      miss(10);
      expect(reported, isEmpty);
      miss(20);
      expect(reported, [(public, PeerAddressStatus.unanswered)]);
      miss(30);
      miss(40);
      miss(50);
      expect(reported, hasLength(1));
      answered(Underlay.wan, public, 1, 60);
      expect(reported.last, (public, PeerAddressStatus.answered));
      expect(reported, hasLength(2));
    });

    test('an answer in between starts the count afresh', () {
      scores.addressLearned(peer, Underlay.wan, public, PathSource.glp);
      miss(0);
      miss(10);
      answered(Underlay.wan, public, 1, 20);
      scores.sessionEnded(peer, Underlay.wan);
      miss(30);
      miss(40);
      expect(reported, isEmpty);
    });

    test('tells nothing of a LAN address, whose record holds it all the '
        'same', () {
      for (var i = 0; i < PathScoring.missesToReport; i++) {
        miss(10 * i, underlay: Underlay.lan, address: home);
      }
      expect(recordAt(home)!.misses, PathScoring.missesToReport);
      answered(Underlay.lan, home, 1, 60);
      expect(recordAt(home)!.misses, 0);
      expect(reported, isEmpty);
    });

    test('tells an address that was the LAN\'s once it is the WAN\'s', () {
      answered(Underlay.lan, home, 1, 0);
      scores.sessionEnded(peer, Underlay.lan);
      answered(Underlay.wan, home, 2, 1);
      expect(recordAt(home)!.underlay, Underlay.wan);
      expect(reported, [(home, PeerAddressStatus.answered)]);
    });

    test('may itself supply an address or remove the peer', () {
      scores = PathScores(
        keeps: kept.contains,
        onPeerAddress: (peerHex, address, status) {
          reported.add((address, status));
          scores.addressLearned(
              peer, Underlay.wan, '203.0.113.9:1', PathSource.glp);
          kept.remove(peer);
          scores.release(peer);
        },
      );
      const other = '203.0.113.8:4000';
      for (var i = 0; i < 3; i++) {
        final dial = scores.dialStarted(peer, Underlay.wan, at: at(10 * i));
        for (var j = 0; j < 2; j++) {
          scores.handshakeSent(peer, Underlay.wan, address: public);
          scores.handshakeSent(peer, Underlay.wan, address: other);
        }
        answered(Underlay.pan, null, 1, 10 * i + 1);
        scores.dialEnded(dial, made: false);
      }
      expect(reported.map((r) => r.$1), [public, other]);
      expect(reported.map((r) => r.$2).toSet(),
          {PeerAddressStatus.unanswered});
    });
  });

  test(
      'a server declared at several addresses has a record at each, and a '
      'session at any of them is no news to GLP; a further declaration '
      'replaces them (GNA §4.2, Declare server)', () {
    const second = '203.0.113.8:4000';
    const third = '203.0.113.9:4000';
    scores.serverDeclared(
        peer, [(Underlay.wan, public), (Underlay.wan, second)]);
    expect(scores.recordsOf(peer).map((r) => (r.address, r.source)),
        [(public, PathSource.glp), (second, PathSource.glp)]);
    answered(Underlay.wan, second, 1, 1);
    expect(recordAt(public), isNotNull);
    expect(reported, isEmpty);
    scores.sessionEnded(peer, Underlay.wan);

    scores.serverDeclared(peer, [(Underlay.wan, third)]);
    expect(scores.recordsOf(peer).map((r) => r.address), [third]);
  });
}
