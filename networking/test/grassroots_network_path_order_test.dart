import 'package:flutter_test/flutter_test.dart';
import 'package:sodium_libs/sodium_libs_sumo.dart';

import 'package:grassroots_networking_core/src/models/underlay.dart';
import 'package:grassroots_networking_core/src/paths/path_order.dart';
import 'package:grassroots_networking_core/src/paths/path_record.dart';

import 'helpers/linked_pair.dart';
import 'helpers/sodium_test_bootstrap.dart';

/// The order in which the layer offers a message to the paths to its
/// recipient is one policy, given at construction (GNA, decision 45): by
/// default the PAN, then the LAN, then the WAN, whatever the scores say.
void main() {
  TestWidgetsFlutterBinding.ensureInitialized();

  late SodiumSumo sodium;
  setUpAll(() async {
    sodium = await initTestSodium();
  });
  setUp(mockPlatformChannels);

  test(
      'by default a message rides the PAN, and with the PAN gone the LAN, and '
      'with the LAN gone the WAN', () async {
    final pair = await LinkedPair.start(sodium, 0x11, 0x12);
    if (pair == null) return;
    await pair.connectAll();
    expect(await pair.deliver([1]), Underlay.pan);

    pair.dialer.debugExhaustIpAttempts(Underlay.pan, pair.calleePk);
    await pair.until(Underlay.pan, reachable: false);
    expect(await pair.deliver([2]), Underlay.lan);

    await pair.dialer.debugDropIpPath(Underlay.lan, pair.calleePk);
    await pair.until(Underlay.lan, reachable: false);
    expect(await pair.deliver([3]), Underlay.wan);
  }, timeout: Timeout.none);

  test(
      'a message whose attempts run out on the PAN is handed to the LAN in '
      'the same send', () async {
    final pair = await LinkedPair.start(sodium, 0x13, 0x14);
    if (pair == null) return;
    await pair.connectAll();

    pair.gatt.silent = true;
    final lost = pair.gatt.nextLost();
    expect(
        await pair.deliver([1], whileSending: () async {
          await lost;
          pair.dialer.debugExhaustIpAttempts(Underlay.pan, pair.calleePk);
        }),
        Underlay.lan);
  }, timeout: Timeout.none);

  /// Connect the pair on all three, let the PAN fail once while the peer is
  /// heard over the LAN, and bring the PAN up again, its score now the
  /// lowest.
  Future<LinkedPair?> withThePanScoredLowest(
      int seedA, int seedB, PathOrder order) async {
    final pair = await LinkedPair.start(sodium, seedA, seedB, order: order);
    if (pair == null) return null;
    await pair.connectAll();
    pair.dialer.debugExhaustIpAttempts(Underlay.pan, pair.calleePk);
    await pair.until(Underlay.pan, reachable: false);
    await pair.connectPan();
    final scores = {
      for (final record in pair.dialer.pathRecords(pair.calleePk))
        record.underlay: record.score,
    };
    expect(scores.keys, Underlay.values);
    expect(scores[Underlay.pan], lessThan(scores[Underlay.lan]!));
    expect(scores[Underlay.pan], lessThan(scores[Underlay.wan]!));
    return pair;
  }

  test('the default order does not read the scores', () async {
    final pair =
        await withThePanScoredLowest(0x15, 0x16, const UnderlayOrder());
    if (pair == null) return;
    expect(await pair.deliver([1]), Underlay.pan);
  }, timeout: Timeout.none);

  test(
      'another policy given at construction decides: ordered by score, the '
      'message rides the path with the best one', () async {
    final order = _ByScore();
    final pair = await withThePanScoredLowest(0x17, 0x18, order);
    if (pair == null) return;
    order.asked.clear();
    final best = order.bestOf(pair.dialer.pathRecords(pair.calleePk));
    expect(await pair.deliver([1]), best);
    expect(best, isNot(Underlay.pan));

    expect(order.asked, hasLength(1), reason: 'asked once for the message');
    expect(order.asked.single.map((c) => c.underlay), Underlay.values,
        reason: 'one candidate for each underlay the layer runs');
    expect(order.asked.single.every((c) => c.isLive), isTrue);
    expect(
        order.asked.single.map((c) => c.record!.address),
        [
          null,
          pair.lanAddressOf(pair.callee),
          pair.wanAddressOf(pair.callee),
        ],
        reason: 'each with the record of its path');
  }, timeout: Timeout.none);
}

/// Tries the paths from the best score to the worst: a policy for the test
/// alone.
class _ByScore implements PathOrder {
  /// The candidates of each call.
  final List<List<PathCandidate>> asked = [];

  @override
  List<Underlay> order(List<PathCandidate> candidates) {
    asked.add(candidates);
    final live = [
      for (final candidate in candidates)
        if (candidate.record case final record?) record,
    ]..sort((a, b) => b.score.compareTo(a.score));
    return [for (final record in live) record.underlay];
  }

  /// The underlay of the best of [records].
  Underlay bestOf(List<PathRecord> records) =>
      records.reduce((a, b) => b.score > a.score ? b : a).underlay;
}
