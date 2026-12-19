/// A [WebRtcEngine] that records what the carrier asks of it and completes
/// nothing unless the test tells it to, or, [link]ed to another, connects
/// its peers to that one's in memory.
library;

import 'dart:async';
import 'dart:typed_data';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';

class FakeWebRtcEngine implements WebRtcEngine {
  /// The ICE servers of each [createPeer], in order.
  final List<List<String>> stunUrlsAtCreate = [];

  /// Every peer made, in order.
  final List<FakeWebRtcPeer> peers = [];

  /// When set, [createPeer] calls it and waits for what it returns before
  /// it makes the peer.
  Future<void> Function()? createGate;

  /// What [WebRtcPeer.selectedPair] reports on each peer made from now on.
  WebRtcSelectedPair? pair;

  /// The engine whose peers this engine's peers connect to ([link]).
  FakeWebRtcEngine? _linked;

  /// When set, each message a channel of this engine's peers sends is given
  /// to it first, and where it returns true the message is lost, as an
  /// unreliable data channel loses one (`ordered: false, maxRetransmits: 0`,
  /// `browser_webrtc_engine.dart`): kept in [lost] and in the channel's
  /// [FakeWebRtcChannel.sent], and not delivered.  The final review's M1
  /// (2026-12-19).
  bool Function(Uint8List data)? lose;

  /// Every message [lose] lost, in order.
  final List<Uint8List> lost = [];

  /// Links this engine and [other] both ways: a peer of one and a peer of
  /// the other connect once each has applied the answer made from the other's
  /// card, each receiving on the channel the other opened, and a message sent
  /// on a channel is delivered to the other side.  Each peer's offer carries
  /// an ICE username fragment of its own, which the answer made from its card
  /// names.
  void link(FakeWebRtcEngine other) {
    _linked = other;
    other._linked = this;
  }

  @override
  Future<WebRtcPeer> createPeer({required List<String> stunUrls}) async {
    stunUrlsAtCreate.add(List.of(stunUrls));
    await createGate?.call();
    final peer = FakeWebRtcPeer._(this, 'fake${peers.length}')..pair = pair;
    peers.add(peer);
    return peer;
  }
}

class FakeWebRtcPeer implements WebRtcPeer {
  FakeWebRtcPeer._(this._engine, this.ufrag);

  /// The offer of a fake peer, with `fake` as its ICE username fragment:
  /// enough of an offer to cut a card from.  Each peer's own offer carries
  /// its [ufrag] in place of `fake`.
  static const String offer = 'v=0\r\n'
      'o=- 1 1 IN IP4 0.0.0.0\r\n'
      's=-\r\n'
      't=0 0\r\n'
      'm=application 9 UDP/DTLS/SCTP webrtc-datachannel\r\n'
      'a=ice-ufrag:fake\r\n'
      'a=ice-pwd:fakefakefakefakefakefake\r\n'
      'a=fingerprint:sha-256 AB:CD\r\n'
      'a=setup:actpass\r\n'
      'a=mid:0\r\n'
      'a=candidate:1 1 udp 2130706431 192.0.2.1 50000 typ host\r\n';

  final FakeWebRtcEngine _engine;

  /// This peer's ICE username fragment, unique among its engine's peers.
  final String ufrag;

  /// The channels this side opened, in order.
  final List<FakeWebRtcChannel> ownChannels = [];

  /// The SDP of each [applyAnswer], in order.
  final List<String> answers = [];

  /// What [selectedPair] reports.
  WebRtcSelectedPair? pair;

  /// When set, what [selectedPair] throws, an engine breaking its contract.
  Object? pairError;

  /// Whether the next [applyAnswer] is rejected, as an implementation
  /// rejects an answer it cannot apply: [FormatException], nothing applied.
  bool rejectNextAnswer = false;

  bool isClosed = false;

  final Completer<void> _whenClosed = Completer();

  /// Completes when the carrier closes this peer.
  Future<void> get whenClosed => _whenClosed.future;

  /// The linked engine's peer the last answer applied here names.
  FakeWebRtcPeer? _answeredTo;

  final StreamController<WebRtcChannel> _incoming = StreamController();
  final StreamController<WebRtcPeerState> _states = StreamController();

  /// Hands [channel] to the carrier as the channel the other side opened.
  void deliverChannel(FakeWebRtcChannel channel) => _incoming.add(channel);

  /// Reports the connection's state as [state], as the engine does when it
  /// changes.
  void emitState(WebRtcPeerState state) => _states.add(state);

  @override
  WebRtcChannel openChannel(String label) {
    final channel = FakeWebRtcChannel(_engine);
    ownChannels.add(channel);
    return channel;
  }

  @override
  Stream<WebRtcChannel> get incomingChannels => _incoming.stream;

  @override
  Future<String> createOfferAndGather({required Duration limit}) async =>
      offer.replaceFirst('a=ice-ufrag:fake\r\n', 'a=ice-ufrag:$ufrag\r\n');

  /// Records [sdp]; with the engine linked, connects to the linked engine's
  /// peer whose fragment [sdp] names once that peer has applied an answer
  /// naming this one's.
  @override
  Future<void> applyAnswer(String sdp) async {
    if (rejectNextAnswer) {
      rejectNextAnswer = false;
      throw const FormatException('the answer is rejected');
    }
    answers.add(sdp);
    final linked = _engine._linked;
    if (linked == null) return;
    final named = RegExp(r'^a=ice-ufrag:(\S+)', multiLine: true)
        .firstMatch(sdp)
        ?.group(1);
    FakeWebRtcPeer? remote;
    for (final peer in linked.peers) {
      if (peer.ufrag == named && !peer.isClosed) remote = peer;
    }
    if (remote == null) return;
    _answeredTo = remote;
    if (remote._answeredTo != this) return;
    final mine = ownChannels.single.._crossed = true;
    final theirs = remote.ownChannels.single.._crossed = true;
    deliverChannel(theirs);
    remote.deliverChannel(mine);
    mine.open();
    theirs.open();
  }

  @override
  Future<WebRtcSelectedPair?> selectedPair() async {
    final error = pairError;
    if (error != null) throw error;
    return pair;
  }

  @override
  Stream<WebRtcPeerState> get states => _states.stream;

  @override
  Future<void> close() async {
    isClosed = true;
    for (final channel in ownChannels) {
      channel.close();
    }
    if (!_whenClosed.isCompleted) _whenClosed.complete();
  }
}

class FakeWebRtcChannel implements WebRtcChannel {
  /// A channel; opened by a peer of [_engine], it loses what that engine's
  /// [FakeWebRtcEngine.lose] picks.
  FakeWebRtcChannel([this._engine]);

  final FakeWebRtcEngine? _engine;

  /// Every message sent, in order, those lost included.
  final List<Uint8List> sent = [];

  bool isOpen = false;

  /// Whether the channel crosses to a linked peer, which receives on it what
  /// is sent on it.
  bool _crossed = false;

  final Completer<void> _opened = Completer();
  final Completer<void> _closed = Completer();
  final StreamController<Uint8List> _messages = StreamController();

  /// Opens the channel.
  void open() {
    isOpen = true;
    _opened.complete();
  }

  @override
  Stream<Uint8List> get messages => _messages.stream;

  @override
  Future<void> get opened => _opened.future;

  @override
  Future<void> get closed => _closed.future;

  @override
  bool send(Uint8List data) {
    if (!isOpen) return false;
    sent.add(data);
    final engine = _engine;
    final lose = engine?.lose;
    if (engine != null && lose != null && lose(data)) {
      engine.lost.add(data);
      return true;
    }
    if (_crossed) _messages.add(data);
    return true;
  }

  @override
  void close() {
    isOpen = false;
    if (!_closed.isCompleted) _closed.complete();
  }
}
