/// The order in which a message is offered to the paths to its recipient, as
/// one replaceable policy (GNA, decision 45).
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

/// The layer's order unless it is given another: the PAN, then the LAN, then
/// the WAN.  It does not read the scores.
class UnderlayOrder implements PathOrder {
  const UnderlayOrder();

  @override
  List<Underlay> order(List<PathCandidate> candidates) =>
      const [Underlay.pan, Underlay.lan, Underlay.wan];
}
