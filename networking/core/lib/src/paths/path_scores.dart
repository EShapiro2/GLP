/// The delivery scores of the paths to the peers (GNA, decision 45): which
/// events count toward a path's score, and at which address.
library;

import 'dart:typed_data';

import '../models/underlay.dart';
import '../models/underlay_api.dart';
import '../platform/compat.dart';
import 'path_record.dart';

/// The records of the paths to every peer, fed by the layer that owns the
/// sessions, the Flutter one or the headless one, with what happens on them.
/// It holds no timer and reads no clock, and decides nothing: a time an event
/// needs is passed in, and what a record is used for is its reader's.
///
/// What counts (`docs/research/2026-12-23-address-scoring.md`, "Score
/// update"):
///
///  * A completed session counts once, on the first evidence that the peer
///    itself is at the other end: a handshake message that proves it, or the
///    first packet that authenticates in the session ([answered]).  An IK
///    first message proves nothing, since it can be replayed.
///  * A transmission counts at the address it was sent to, once its outcome
///    is known: acknowledged, or its retransmission due.  One that went
///    unanswered counts only when the peer is heard after it was sent, over
///    whatever path, while its session stands: a peer that sleeps until its
///    session is given up loses nothing.  One that wakes before that has
///    lost what was sent to it meanwhile, which looks no different from a
///    path that carried nothing for a while.
///  * A dial unanswered and a session gone silent count as a failure only if
///    the peer was heard over another path meanwhile, and a session whose
///    attempts ran out if it was heard over any, this one among them: a peer
///    heard on the path a message cannot be delivered on is awake, and the
///    path is at fault.  A LAN address the layer drops as unanswered, by a
///    rule of its own, has the failures that dropped it ([lanAddressDropped]).
///  * A change of the agent's own network starts the IP records afresh and
///    keeps their addresses ([networkChanged]).
///
/// A peer is named by its public key in hex.
class PathScores {
  PathScores({required this.keeps, this.onPeerAddress});

  /// Whether a peer's records outlive its sessions: whether it is a known
  /// peer or a declared rendezvous server.  Another peer's records go with
  /// its last session, so that strangers leave nothing behind.
  final bool Function(String peerHex) keeps;

  /// Called when what there is to report of a WAN address changes, once per
  /// change; never for a path that has no address.
  final void Function(
      String peerHex, String address, PeerAddressStatus status)? onPeerAddress;

  final Map<String, _Peer> _peers = {};

  /// The transmissions whose outcome is awaited, by the fragment sent: an
  /// entry goes with its fragment, whatever becomes of the message.
  final Expando<_Transmission> _inFlight = Expando('transmissions in flight');

  /// When the agent's own network last changed.
  DateTime? _networkChangedAt;

  // ===== Reading =====

  /// The records of [peerHex]'s paths, those of the PAN first, then the
  /// LAN's and the WAN's: a copy, which later events do not change.
  List<PathRecord> recordsOf(String peerHex) {
    final paths = _peers[peerHex]?.paths ?? const [];
    return List.unmodifiable([
      for (final underlay in Underlay.values)
        for (final path in paths)
          if (path.record.underlay == underlay) path.record,
    ]);
  }

  /// The record of the path [peerHex]'s session on [underlay] stands on; a
  /// new one where nothing has authenticated on it yet.
  PathRecord liveRecord(String peerHex, Underlay underlay) =>
      _openSession(peerHex, underlay)?.path.record ??
      PathRecord(underlay: underlay);

  // ===== Addresses =====

  /// [address] became known as [peerHex]'s on [underlay].  On the WAN the
  /// latest address replaces the earlier, as it does in the dial book.
  void addressLearned(
    String peerHex,
    Underlay underlay,
    String address,
    PathSource source,
  ) {
    final peer = _peers.putIfAbsent(peerHex, _Peer.new);
    final path = _pathAt(peer, underlay, address, source);
    // GLP's word stays, whoever else names the address.
    if (source == PathSource.glp ||
        path.record.source == PathSource.dialed) {
      path.record = path.record.withSource(source);
    }
    release(peerHex);
  }

  /// GLP declared [peerHex] a rendezvous server at [addresses], one or
  /// several, each with the underlay it is dialed on (GNA §4.2, Declare
  /// server).  Each keeps its record while the declaration stands, and a
  /// further declaration replaces them all.
  void serverDeclared(String peerHex, List<(Underlay, String)> addresses) {
    final peer = _peers.putIfAbsent(peerHex, _Peer.new);
    peer.declared = {for (final (_, address) in addresses) address};
    for (final (underlay, address) in addresses) {
      addressLearned(peerHex, underlay, address, PathSource.glp);
    }
  }

  // ===== Sessions =====

  /// A message that authenticates under [peerHex]'s key came over its path on
  /// [underlay] at [address], null for a path without one, in the session
  /// whose handshake hash is [session].
  void answered(
    String peerHex,
    Underlay underlay, {
    required String? address,
    required Uint8List session,
    required DateTime at,
  }) {
    final peer = _peers.putIfAbsent(peerHex, _Peer.new);
    // The peer is awake: what it left unanswered until now was lost.
    for (final other in peer.sessions.values) {
      other.countUnanswered();
    }
    peer.heardAt = at;

    final standing = peer.sessions[underlay];
    final sameSession =
        standing != null && listEquals(standing.hash, session);
    if (sameSession && standing.ended) {
      // A packet that came late, under a session already given up.
      standing.path.record = standing.path.record.withAnswer(at);
      return;
    }
    final path = _pathAt(
        peer, underlay, address, address == null ? null : PathSource.session);
    final opened = !sameSession || standing.path != path;
    if (opened) {
      standing?.end();
      // A session's path may have an address now and none now: before the
      // local network is read.  It completed once at each.
      final credited = sameSession ? standing.credited : <_Path>{};
      peer.sessions[underlay] = _Session(session, path, credited);
      if (credited.add(path)) {
        path.record = path.record.withSessionCompleted();
      }
      // The address of the session it replaced may be a WAN one that the
      // latest replaces.
      _dropEarlierWan(peer, path);
    }
    path.record = path.record.withAnswer(at);
    if (opened) _reportAnswered(peerHex, path);
  }

  /// [peerHex]'s session on [underlay] ended, for no failure of its path.
  void sessionEnded(String peerHex, Underlay underlay) {
    _openSession(peerHex, underlay)?.end();
    release(peerHex);
  }

  /// [peerHex]'s session on [underlay] is given up, nothing having come on it
  /// for too long.  It counts as a failure if the peer was heard elsewhere
  /// [interval], the heartbeat's, after its last packet here: when a peer
  /// goes to sleep all its paths go quiet within one heartbeat, in any order.
  void sessionSilent(
    String peerHex,
    Underlay underlay, {
    required Duration interval,
  }) =>
      _sessionFailed(peerHex, underlay,
          since: (session) =>
              session.path.record.lastAnsweredAt!.add(interval));

  /// [peerHex]'s session on [underlay] is given up at [at], a message's
  /// attempts having run out on it.  It counts as a failure if the peer was
  /// heard within the last [interval], the heartbeat's, here or elsewhere: one
  /// that fell asleep as the attempts began was not.
  void attemptsExhausted(
    String peerHex,
    Underlay underlay, {
    required DateTime at,
    required Duration interval,
  }) =>
      _sessionFailed(peerHex, underlay,
          since: (_) => at.subtract(interval), heardHere: true);

  void _sessionFailed(
    String peerHex,
    Underlay underlay, {
    required DateTime Function(_Session session) since,
    bool heardHere = false,
  }) {
    final session = _openSession(peerHex, underlay);
    if (session == null) return;
    session.end();
    final path = session.path;
    // Not heard on it since the agent's own network changed: that is no
    // failure of the peer's address.
    if (!_beforeNetworkChange(path, path.record.lastAnsweredAt!)) {
      _countMiss(peerHex, path, since(session), heardHere: heardHere);
    }
    release(peerHex);
  }

  // ===== Transmissions =====

  /// Hand [fragment] to the carrier by [send], and await its outcome,
  /// [acknowledged] or [unanswered], as a transmission to [address], where
  /// [peerHex]'s path on [underlay] stands at [at], the moment of sending.
  /// [send] is called in the caller's own synchronous step; a fragment it
  /// refuses was not transmitted.
  ///
  /// A fragment sent into a session in which the peer has not been heard yet
  /// is not counted: nothing shows that the peer is there.
  Future<bool> transmit(
    Object fragment,
    String peerHex,
    Underlay underlay, {
    required String? address,
    required DateTime at,
    required Future<bool> Function() send,
  }) async {
    final session = _openSession(peerHex, underlay);
    _inFlight[fragment] =
        session == null || session.path.record.address != address
            ? null
            : _Transmission(_peers[peerHex]!, session, at);
    final sent = await send();
    if (!sent) _inFlight[fragment] = null;
    return sent;
  }

  /// The peer acknowledged [fragment], last sent by [transmit].
  void acknowledged(Object fragment) =>
      _settled(fragment)?.session.count(acknowledged: true);

  /// [fragment], last sent by [transmit], was not acknowledged by the time its
  /// retransmission is due.
  void unanswered(Object fragment) {
    final transmission = _settled(fragment);
    if (transmission == null) return;
    final session = transmission.session;
    session.unanswered++;
    if (!transmission.peer.heardAt.isBefore(transmission.sentAt)) {
      session.countUnanswered();
    }
  }

  /// The transmission of [fragment] whose outcome is now known, if it still
  /// says something of its path: its session stands, on the network it was
  /// sent from.
  _Transmission? _settled(Object fragment) {
    final transmission = _inFlight[fragment];
    _inFlight[fragment] = null;
    if (transmission == null || transmission.session.ended) return null;
    return _beforeNetworkChange(
            transmission.session.path, transmission.sentAt)
        ? null
        : transmission;
  }

  // ===== Dials =====

  /// A handshake toward [peerHex] on [underlay] is initiated at [at]; the
  /// dial returned is ended by [dialEnded].
  PathDial dialStarted(
    String peerHex,
    Underlay underlay, {
    required DateTime at,
  }) =>
      _peers.putIfAbsent(peerHex, _Peer.new).dials[underlay] =
          PathDial._(peerHex, underlay, at);

  /// The first message of the dial in flight toward [peerHex] on [underlay],
  /// if there is one, was sent to [address].
  void handshakeSent(
    String peerHex,
    Underlay underlay, {
    required String? address,
  }) {
    final peer = _peers[peerHex];
    final dial = peer?.dials[underlay];
    if (peer == null || dial == null) return;
    final path = _pathAt(
        peer, underlay, address, address == null ? null : PathSource.dialed);
    dial._reached.update(path, (times) => times + 1, ifAbsent: () => 1);
  }

  /// [dial] has ended, a session [made], its path at [address], or not.  Each
  /// address it reached at least [PathScoring.minHandshakesUnanswered] times
  /// that has not answered since it started counts a failure, if the peer was
  /// heard elsewhere since.
  void dialEnded(PathDial dial, {required bool made, String? address}) {
    final peer = _peers[dial.peerHex];
    if (peer == null || !identical(peer.dials[dial.underlay], dial)) return;
    peer.dials.remove(dial.underlay);
    for (final MapEntry(key: path, value: times)
        in dial._reached.entries.toList()) {
      if (times < PathScoring.minHandshakesUnanswered) continue;
      if (made && path.record.address == address) continue;
      if (peer.standsOn(path)) continue;
      if (_beforeNetworkChange(path, dial.startedAt)) continue;
      final answeredAt = path.record.lastAnsweredAt;
      if (answeredAt != null && !answeredAt.isBefore(dial.startedAt)) continue;
      _countMiss(dial.peerHex, path, dial.startedAt);
    }
    // While it ran, every address it reached was in use.
    _dropLanOverLimit(peer);
    release(dial.peerHex);
  }

  /// The layer drops the LAN address [address] of [peerHex], having found it
  /// unanswered [PathScoring.missesToReport] times in a row while the peer
  /// answered at another.  Of those failures, the ones not counted yet are
  /// counted: a dial leaves out an address that another one outran, since one
  /// race lost does not tell a port that was left from one that is slower.
  void lanAddressDropped(String peerHex, String address) {
    final peer = _peers.putIfAbsent(peerHex, _Peer.new);
    final path = _pathAt(peer, Underlay.lan, address, PathSource.dialed);
    while (path.record.misses < PathScoring.missesToReport) {
      path.record = path.record.withMiss();
    }
    release(peerHex);
  }

  // ===== The agent's own network, and the peers kept =====

  /// The agent's own network changed at [at]: the IP records start afresh,
  /// their addresses kept.  The PAN is no part of it.
  void networkChanged(DateTime at) {
    _networkChangedAt = at;
    for (final peer in _peers.values) {
      for (final path in peer.paths) {
        if (path.record.underlay == Underlay.pan) continue;
        path.record = path.record.withReset();
      }
      for (final session in peer.sessions.values) {
        if (session.path.record.underlay == Underlay.pan) continue;
        session.unanswered = 0;
      }
    }
  }

  /// Forget [peerHex]'s records if nothing keeps them: no session stands with
  /// it, no dial of it is in flight, and [keeps] is false of it.
  void release(String peerHex) {
    final peer = _peers[peerHex];
    if (peer == null || peer.dials.isNotEmpty || keeps(peerHex)) return;
    if (peer.sessions.values.any((session) => !session.ended)) return;
    _peers.remove(peerHex);
  }

  // ===== Internals =====

  _Session? _openSession(String peerHex, Underlay underlay) {
    final session = _peers[peerHex]?.sessions[underlay];
    return session == null || session.ended ? null : session;
  }

  /// [peer]'s path on [underlay] at [address], made, from [source], if it has
  /// none.  An address is one IP underlay's at a time, as the layer classifies
  /// it now: a record of it under the other, on which nothing stands, moves.
  _Path _pathAt(
    _Peer peer,
    Underlay underlay,
    String? address,
    PathSource? source,
  ) {
    for (final path in peer.paths) {
      if (path.record.underlay == underlay && path.record.address == address) {
        return path;
      }
    }
    _Path? path;
    if (address != null) {
      path = peer.paths
          .where((p) => p.record.address == address && !peer.uses(p))
          .firstOrNull;
      path?.record = path.record.withUnderlay(underlay);
    }
    if (path == null) {
      path = _Path(PathRecord(
          underlay: underlay, address: address, source: source));
      peer.paths.add(path);
    }
    _dropEarlierWan(peer, path);
    _dropLanOverLimit(peer, latest: path);
    return path;
  }

  /// "The latest replaces the earlier": of [peer]'s WAN addresses, only
  /// [latest], those in use and a server's declared ones keep a record.  A
  /// path without an address replaces none.
  void _dropEarlierWan(_Peer peer, _Path latest) {
    if (latest.record.underlay != Underlay.wan) return;
    if (latest.record.address == null) return;
    peer.paths.removeWhere((path) =>
        path != latest &&
        path.record.underlay == Underlay.wan &&
        path.record.address != null &&
        !peer.declared.contains(path.record.address) &&
        !peer.uses(path));
  }

  /// Of [peer]'s LAN addresses beyond the limit, the ones with the lowest
  /// scores lose their records, of equal scores the one that answered longest
  /// ago first; never [latest], nor one in use.  Only the records go: which
  /// addresses are dialed is not decided here.
  void _dropLanOverLimit(_Peer peer, {_Path? latest}) {
    final addressed = [
      for (final path in peer.paths)
        if (path.record.underlay == Underlay.lan &&
            path.record.address != null)
          path,
    ];
    final over = addressed.length - PathScoring.maxLanAddresses;
    if (over <= 0) return;
    final never = DateTime.fromMillisecondsSinceEpoch(0);
    final idle = [
      for (final path in addressed)
        if (path != latest && !peer.uses(path)) path,
    ]..sort((a, b) {
        final byScore = a.record.score.compareTo(b.record.score);
        return byScore != 0
            ? byScore
            : (a.record.lastAnsweredAt ?? never)
                .compareTo(b.record.lastAnsweredAt ?? never);
      });
    idle.take(over).forEach(peer.paths.remove);
  }

  /// Whether [moment] was on a network the agent has left since, for a
  /// [path] its network carries.
  bool _beforeNetworkChange(_Path path, DateTime moment) {
    final changed = _networkChangedAt;
    return changed != null &&
        path.record.underlay != Underlay.pan &&
        moment.isBefore(changed);
  }

  /// Count a failure on [path] if the peer was heard from [since] on over
  /// another path, or, with [heardHere], over any.
  void _countMiss(String peerHex, _Path path, DateTime since,
      {bool heardHere = false}) {
    final heard = _peers[peerHex]?.paths.any((other) {
          final at = other.record.lastAnsweredAt;
          return (heardHere || other != path) &&
              at != null &&
              !at.isBefore(since);
        }) ??
        false;
    if (!heard) return;
    path.record = path.record.withMiss();
    _reportUnanswered(peerHex, path);
  }

  void _reportUnanswered(String peerHex, _Path path) {
    final address = path.wanAddress;
    if (address == null ||
        path.record.misses < PathScoring.missesToReport ||
        path.reported == PeerAddressStatus.unanswered) {
      return;
    }
    path.reported = PeerAddressStatus.unanswered;
    onPeerAddress?.call(peerHex, address, PeerAddressStatus.unanswered);
  }

  void _reportAnswered(String peerHex, _Path path) {
    final address = path.wanAddress;
    if (address == null || path.reported == PeerAddressStatus.answered) return;
    // An address GLP supplied is news only after it was reported unanswered.
    final news = path.record.source != PathSource.glp ||
        path.reported == PeerAddressStatus.unanswered;
    path.reported = PeerAddressStatus.answered;
    if (!news) return;
    onPeerAddress?.call(peerHex, address, PeerAddressStatus.answered);
  }
}

/// A handshake this side initiated toward a peer on one underlay, from
/// [PathScores.dialStarted] to [PathScores.dialEnded].
class PathDial {
  PathDial._(this.peerHex, this.underlay, this.startedAt);

  final String peerHex;
  final Underlay underlay;
  final DateTime startedAt;

  /// How often its first message was sent over each path.
  final Map<_Path, int> _reached = {};
}

/// What is held of one peer.
class _Peer {
  final List<_Path> paths = [];

  /// The last session heard on each underlay, ended or not: an ended one is
  /// held so that a packet that comes late under it is not a new session's.
  final Map<Underlay, _Session> sessions = {};

  /// The dial in flight on each underlay.
  final Map<Underlay, PathDial> dials = {};

  /// The addresses GLP declared of a rendezvous server; none of another peer.
  Set<String> declared = const {};

  /// When the peer was last heard, over whatever path.
  DateTime heardAt = DateTime.fromMillisecondsSinceEpoch(0);

  /// Whether a session stands on [path].
  bool standsOn(_Path path) => sessions.values
      .any((session) => !session.ended && session.path == path);

  /// Whether a session stands on [path] or a dial in flight reached it.
  bool uses(_Path path) =>
      standsOn(path) ||
      dials.values.any((dial) => dial._reached.containsKey(path));
}

/// A path and its record as it now stands.
class _Path {
  _Path(this.record);

  PathRecord record;

  /// Its address, where that is one to report to GLP: the WAN's.  Which LAN
  /// addresses a peer has is the layer's own concern.
  String? get wanAddress =>
      record.underlay == Underlay.wan ? record.address : null;

  /// What was last reported of its [wanAddress], or would have been had GLP
  /// not supplied it.
  PeerAddressStatus? reported;
}

/// A session in which the peer has been heard, and the path it stands on.
class _Session {
  _Session(this.hash, this.path, this.credited);

  final Uint8List hash;
  final _Path path;

  /// The paths the session has counted as completed on.
  final Set<_Path> credited;
  bool ended = false;

  /// The unanswered transmissions the peer has not been heard after.
  int unanswered = 0;

  void count({required bool acknowledged}) => path.record =
      path.record.withTransmission(acknowledged: acknowledged);

  void countUnanswered() {
    for (; unanswered > 0; unanswered--) {
      count(acknowledged: false);
    }
  }

  void end() {
    if (ended) return;
    ended = true;
    // Nothing was heard after these, and nothing will be in this session.
    unanswered = 0;
    path.record = path.record.withWindowEnded();
  }
}

class _Transmission {
  _Transmission(this.peer, this.session, this.sentAt);

  final _Peer peer;
  final _Session session;
  final DateTime sentAt;
}
