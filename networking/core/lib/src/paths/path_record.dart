/// The record of one path to a peer, and the arithmetic of its delivery score
/// (GNA, decision 45: a peer's addresses are scored).  Pure values: time is
/// passed in, and each change returns a new record.  The rules of what counts
/// and when are `PathScores`'s (`path_scores.dart`).
library;

import '../models/underlay.dart';

/// The constants of the delivery score.  They are starting values, taken from
/// the survey `docs/research/2026-12-23-address-scoring.md` (the window and
/// the weight are a setting published for sensor radios), and none of them has
/// been measured on phones.
abstract final class PathScoring {
  /// The score a path starts at, on a scale of 0 to 100.
  static const double initialScore = 50;

  /// The weight of a new sample: `score += weight * (sample - score)`.
  static const double sampleWeight = 0.4;

  /// The sample of a completed session.
  static const double sessionSample = 100;

  /// The sample of a counted failure.
  static const double missSample = 0;

  /// How many transmissions close a delivery window, whose sample is the
  /// percentage of them acknowledged.
  static const int windowSize = 30;

  /// How many transmissions a window still open at its session's end needs to
  /// count as a sample.
  static const int minPartialWindow = 10;

  /// How many counted failures in a row report a WAN address `unanswered`.
  static const int missesToReport = 3;

  /// How often a dial sends its handshake to an address before the address
  /// can count as unanswered: at the second transmission the first has gone
  /// its interval without a reply.  A LAN dial reaches several addresses at
  /// once, and one that merely lost the race to another has not failed.
  static const int minHandshakesUnanswered = 2;

  /// How many LAN addresses a peer has records for.
  static const int maxLanAddresses = 4;
}

/// Where the layer has a path's address from.
enum PathSource {
  /// GLP supplied it, by `putPeerAddress` or `putRendezvousServer`.
  glp,

  /// The layer observed it on an authenticated session with the peer.
  session,

  /// A DNS-SD instance of the peer resolved to it.
  dnsSd,

  /// The layer dialed it and none of the above is known of it: a recorded
  /// address read back after a restart, which is stored without its source,
  /// or the address a stranger's ANNOUNCE came from.
  dialed,
}

/// One path to a peer: on the LAN and the WAN one per address, on the PAN one
/// per peer, a Bluetooth address being no lasting one.  Immutable; held in
/// memory only.
///
/// The arithmetic is the same on every underlay, so that scores compare
/// across them.  What it is fed is not quite: a PAN transmission is a GATT
/// write of a smaller fragment, which the radio link itself acknowledges and
/// repeats, and it goes unacknowledged only after 2 s, the first interval of
/// `MessageTransportSender.gatt`, against 0.4 s for an IP datagram, which
/// nothing below the message transport repeats.  So a PAN window tends to
/// read higher than an IP one over a link that loses as much, and a slow IP
/// path can read as a lossy one.
class PathRecord {
  const PathRecord({
    required this.underlay,
    this.address,
    this.source,
    this.lastAnsweredAt,
    this.misses = 0,
    this.score = PathScoring.initialScore,
    this.sent = 0,
    this.acked = 0,
  });

  final Underlay underlay;

  /// The peer's `ip:port`, or null on a path that has none the layer knows:
  /// a PAN path, and a WebRTC or WebSocket one.
  final String? address;

  /// Where [address] is from; null with it.
  final PathSource? source;

  /// When the last packet that authenticated under the peer's key came over
  /// this path, or null when none has.
  final DateTime? lastAnsweredAt;

  /// The counted failures in a row; an authenticated packet clears them.
  final int misses;

  /// How well the path delivers, from 0 to 100.
  final double score;

  /// The open delivery window: the transmissions counted, retransmissions
  /// included, and how many of them were acknowledged.
  final int sent;
  final int acked;

  /// A packet that authenticates under the peer's key came over the path at
  /// [at].
  PathRecord withAnswer(DateTime at) => _with(lastAnsweredAt: at, misses: 0);

  /// A session with the peer completed on the path.
  PathRecord withSessionCompleted() =>
      _with(score: _sampled(PathScoring.sessionSample));

  /// A failure on the path counted.
  PathRecord withMiss() =>
      _with(score: _sampled(PathScoring.missSample), misses: misses + 1);

  /// The outcome of one transmission on the path is known; the
  /// [PathScoring.windowSize]th closes the window.
  PathRecord withTransmission({required bool acknowledged}) {
    final counted =
        _with(sent: sent + 1, acked: acknowledged ? acked + 1 : acked);
    return counted.sent < PathScoring.windowSize
        ? counted
        : counted._withWindowClosed();
  }

  /// The session on the path ended: its open window is a sample if it is
  /// long enough, and is dropped if not.
  PathRecord withWindowEnded() => sent < PathScoring.minPartialWindow
      ? _with(sent: 0, acked: 0)
      : _withWindowClosed();

  /// The agent's own network changed: what was measured says nothing of the
  /// path from the new one, and the address and its last answer stand.
  PathRecord withReset() =>
      _with(score: PathScoring.initialScore, misses: 0, sent: 0, acked: 0);

  /// The same address, now from [source].
  PathRecord withSource(PathSource source) => _with(source: source);

  /// The same address, which the layer now classifies as [underlay]'s.
  PathRecord withUnderlay(Underlay underlay) => _with(underlay: underlay);

  PathRecord _withWindowClosed() =>
      _with(score: _sampled(100 * acked / sent), sent: 0, acked: 0);

  double _sampled(double sample) =>
      score + PathScoring.sampleWeight * (sample - score);

  PathRecord _with({
    Underlay? underlay,
    PathSource? source,
    DateTime? lastAnsweredAt,
    int? misses,
    double? score,
    int? sent,
    int? acked,
  }) =>
      PathRecord(
        underlay: underlay ?? this.underlay,
        address: address,
        source: source ?? this.source,
        lastAnsweredAt: lastAnsweredAt ?? this.lastAnsweredAt,
        misses: misses ?? this.misses,
        score: score ?? this.score,
        sent: sent ?? this.sent,
        acked: acked ?? this.acked,
      );

  @override
  String toString() => 'PathRecord(${underlay.name}, ${address ?? '-'}, '
      '${source?.name ?? '-'}, score ${score.toStringAsFixed(1)}, '
      'misses $misses, window $acked/$sent, '
      'answered ${lastAnsweredAt?.toIso8601String() ?? 'never'})';
}
