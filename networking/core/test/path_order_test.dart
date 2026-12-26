import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';
import 'package:grassroots_networking_core/src/paths/path_order.dart';
import 'package:grassroots_networking_core/src/paths/path_record.dart';

/// The order in which the paths to a peer are tried, as the layer decides it.
void main() {
  PathCandidate candidate(Underlay underlay, double score) => PathCandidate(
      underlay: underlay,
      record: PathRecord(underlay: underlay, score: score));

  test('the default order is PAN, LAN, WAN, whatever the scores', () {
    const PathOrder order = UnderlayOrder();
    expect(
      order.order([
        candidate(Underlay.wan, 100),
        candidate(Underlay.lan, 50),
        candidate(Underlay.pan, 0),
      ]),
      [Underlay.pan, Underlay.lan, Underlay.wan],
    );
  });

  test('the default order names an underlay with no live path in its place', () {
    expect(
      const UnderlayOrder().order([
        const PathCandidate(underlay: Underlay.pan),
        candidate(Underlay.wan, 90),
      ]),
      [Underlay.pan, Underlay.lan, Underlay.wan],
      reason: 'a path that comes up before its turn is still tried',
    );
  });

  group('offerInOrder', () {
    /// Offers a message along [order], [live] being the underlays with a live
    /// path, which [onOffer] may change, and [takes] those that take it;
    /// returns the underlays it was offered on, the one that took it, and
    /// whether it was tried.
    Future<List<Object?>> offer({
      PathOrder order = const UnderlayOrder(),
      required Set<Underlay> live,
      Set<Underlay> takes = const {},
      void Function(Underlay underlay)? onOffer,
    }) async {
      final offered = <Underlay>[];
      final result = await offerInOrder(
        order,
        [
          for (final underlay in Underlay.values)
            PathCandidate(
              underlay: underlay,
              record: live.contains(underlay)
                  ? PathRecord(underlay: underlay)
                  : null,
            ),
        ],
        isLive: (underlay) => live.contains(underlay),
        offer: (underlay) async {
          offered.add(underlay);
          onOffer?.call(underlay);
          return takes.contains(underlay);
        },
      );
      return [offered, result.taken, result.tried];
    }

    test('by default the PAN takes it, else the LAN, else the WAN', () async {
      const all = {Underlay.pan, Underlay.lan, Underlay.wan};
      expect(await offer(live: all, takes: all),
          [[Underlay.pan], Underlay.pan, true]);
      expect(await offer(live: all, takes: {Underlay.lan, Underlay.wan}),
          [[Underlay.pan, Underlay.lan], Underlay.lan, true]);
      expect(await offer(live: all, takes: {Underlay.wan}),
          [Underlay.values, Underlay.wan, true]);
      expect(await offer(live: all), [Underlay.values, null, true]);
      expect(await offer(live: {Underlay.lan, Underlay.wan}, takes: all),
          [[Underlay.lan], Underlay.lan, true]);
      expect(await offer(live: {}, takes: all), [isEmpty, null, false]);
    });

    test('each path is looked for when its turn comes, and only then', () async {
      final live = {Underlay.pan};
      expect(
        await offer(
            live: live,
            takes: {Underlay.lan},
            onOffer: (_) => live.add(Underlay.lan)),
        [[Underlay.pan, Underlay.lan], Underlay.lan, true],
        reason: 'the LAN came up while the PAN was tried',
      );
      final later = {Underlay.lan, Underlay.wan};
      expect(
        await offer(
            live: later,
            onOffer: (_) => later
              ..add(Underlay.pan)
              ..remove(Underlay.wan)),
        [[Underlay.lan], null, true],
        reason: 'the turn of the PAN had passed, and the WAN went down '
            'before its own',
      );
    });

    test('an underlay the policy does not name is not tried', () async {
      expect(
        await offer(
            order: const _Only(Underlay.wan),
            live: {Underlay.pan, Underlay.wan}),
        [[Underlay.wan], null, true],
      );
    });
  });
}

class _Only implements PathOrder {
  const _Only(this.underlay);

  final Underlay underlay;

  @override
  List<Underlay> order(List<PathCandidate> candidates) => [underlay];
}
