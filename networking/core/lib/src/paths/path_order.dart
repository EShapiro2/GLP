/// The order in which a message is offered to the paths to its recipient, as
/// one policy of the layer's own (GNA, decision 45), replaced here and not by
/// an application.
library;

import '../models/underlay.dart';
import 'path_record.dart';

/// An underlay the layer runs, as a [PathOrder] sees it when a message is
/// about to be sent: whether a path to the recipient is live on it, and that
/// path's record.
class PathCandidate {
  const PathCandidate({required this.underlay, this.record});

  final Underlay underlay;

  /// The record of the live path, the one an attested session stands on, or
  /// null when none is live on [underlay] now.  One may come up before its
  /// turn, while the message is tried on another, and it is then used.
  final PathRecord? record;

  bool get isLive => record != null;
}

/// Decides the order in which the paths to a peer are tried with a message.
/// The layer asks it once per message, with one candidate for each underlay
/// it runs, and tries the message on each underlay named, in turn, until one
/// takes it; an underlay with no live path when its turn comes is passed over,
/// and so is one that is not named.
abstract interface class PathOrder {
  /// The underlays to try, first to last, each at most once.
  List<Underlay> order(List<PathCandidate> candidates);
}

/// The layer's order: the PAN, then the LAN, then the WAN.  It does not read
/// the scores.
class UnderlayOrder implements PathOrder {
  const UnderlayOrder();

  @override
  List<Underlay> order(List<PathCandidate> candidates) =>
      const [Underlay.pan, Underlay.lan, Underlay.wan];
}

/// Offer a message along [order] of [candidates]: on each underlay named, in
/// turn, whose path [isLive] when its turn comes, by [offer], until one takes
/// it.  Answers the underlay that took it, or null, and whether it was tried
/// on any.
Future<({Underlay? taken, bool tried})> offerInOrder(
  PathOrder order,
  List<PathCandidate> candidates, {
  required bool Function(Underlay underlay) isLive,
  required Future<bool> Function(Underlay underlay) offer,
}) async {
  var tried = false;
  for (final underlay in order.order(candidates)) {
    if (!isLive(underlay)) continue;
    tried = true;
    if (await offer(underlay)) return (taken: underlay, tried: true);
  }
  return (taken: null, tried: tried);
}
