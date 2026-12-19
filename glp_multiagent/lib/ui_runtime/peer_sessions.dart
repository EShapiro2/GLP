/// The networking layer's sessions with each person, read on the Flutter
/// side: the one seam by which Home's list of persons learns the network part
/// of each person's link status (the browser design, "Screens", "Each
/// person's status", Link, the network first: "Not connected while the
/// networking layer holds no session with that person on any underlay; once
/// it holds one, Connected while the operating system holds an open GLP link
/// to that person, and Reachable, no link otherwise").
///
/// It stands only until GLP's `reachable(S)`, which reports WAN sessions
/// alone (GLP-Spec, "Networking seam"), covers every underlay (proposed in
/// udi-shapiro/Grassroots-Audit#305; Dan, 2026-12-19, option 2): the network
/// state then moves into the agent, and this seam goes.
///
/// The host feeds it from the runtime's connectivity callbacks, which carry
/// the layer's sessions per underlay (`AgentRuntime.onPeerConnected` and
/// `onPeerDisconnected`; superapp_host.dart), and [AgentSurface] puts it
/// above the constructs it draws ([PeerSessionsScope]).
///
/// It holds again what the runtime's context already records of the same
/// callbacks (`MadContext._peerSessions`, glp_runtime mad_context.dart),
/// which is private to the runtime; as a named seam that goes with
/// Grassroots-Audit#305, the copy is kept here rather than the runtime
/// opened for it (review M6, 2026-12-19).
library;

import 'package:flutter/widgets.dart';

/// The underlays on which the layer holds a session with each person, by the
/// person's key as the agent's program writes it, 64 hex digits.
class PeerSessions extends ChangeNotifier {
  final Map<String, Set<String>> _underlays = {};

  /// The layer reports a session with [key] on [underlay].
  void connected(String key, String underlay) {
    if ((_underlays[key] ??= <String>{}).add(underlay)) notifyListeners();
  }

  /// The layer reports the session with [key] on [underlay] gone.
  void disconnected(String key, String underlay) {
    final s = _underlays[key];
    if (s == null || !s.remove(underlay)) return;
    if (s.isEmpty) _underlays.remove(key);
    notifyListeners();
  }

  /// Whether the layer holds a session with [key] on any underlay.
  bool hasSession(String key) => _underlays.containsKey(key);
}

/// A person's link status, the network first.
enum LinkStatus { notConnected, reachableNoLink, connected }

/// The link status of a person with whom the layer holds a session or not,
/// [session], and to whom the operating system holds an open GLP link or not,
/// [glpLinkOpen]: no session, Not connected, whatever the GLP link (a GLP
/// link stands without the network, the layer queuing what is written to it);
/// a session and the link open, Connected; a session and no link, Reachable,
/// no link.
LinkStatus linkStatus({required bool session, required bool glpLinkOpen}) =>
    !session
        ? LinkStatus.notConnected
        : glpLinkOpen
            ? LinkStatus.connected
            : LinkStatus.reachableNoLink;

/// The words of a [LinkStatus], as the design names them.
String linkStatusWords(LinkStatus s) => switch (s) {
      LinkStatus.notConnected => 'Not connected',
      LinkStatus.reachableNoLink => 'Reachable, no link',
      LinkStatus.connected => 'Connected',
    };

/// The [PeerSessions] above a construct, which its widgets read and are drawn
/// again by when it changes.
class PeerSessionsScope extends InheritedNotifier<PeerSessions> {
  const PeerSessionsScope(
      {super.key, required PeerSessions sessions, required super.child})
      : super(notifier: sessions);

  /// The sessions above [context], or null where none is.
  static PeerSessions? of(BuildContext context) =>
      context.dependOnInheritedWidgetOfExactType<PeerSessionsScope>()?.notifier;
}
