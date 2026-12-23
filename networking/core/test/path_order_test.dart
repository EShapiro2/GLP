import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';

/// The order in which the paths to a peer are tried, as the layer decides it
/// when it is given no other policy.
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
}
