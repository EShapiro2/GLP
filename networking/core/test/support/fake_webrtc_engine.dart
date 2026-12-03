/// A [WebRtcEngine] that records what the carrier asks of it and completes
/// nothing unless the test tells it to.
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

  @override
  Future<WebRtcPeer> createPeer({required List<String> stunUrls}) async {
    stunUrlsAtCreate.add(List.of(stunUrls));
    await createGate?.call();
    final peer = FakeWebRtcPeer();
    peers.add(peer);
    return peer;
  }
}

class FakeWebRtcPeer implements WebRtcPeer {
  /// The offer every fake peer makes: enough of an offer to cut a card from.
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

  /// The channels this side opened, in order.
  final List<FakeWebRtcChannel> ownChannels = [];

  /// The SDP of each [applyAnswer], in order.
  final List<String> answers = [];

  /// What [selectedPair] reports.
  WebRtcSelectedPair? pair;

  bool isClosed = false;

  final StreamController<WebRtcChannel> _incoming = StreamController();
  final StreamController<WebRtcPeerState> _states = StreamController();

  /// Hands [channel] to the carrier as the channel the other side opened.
  void deliverChannel(FakeWebRtcChannel channel) => _incoming.add(channel);

  @override
  WebRtcChannel openChannel(String label) {
    final channel = FakeWebRtcChannel();
    ownChannels.add(channel);
    return channel;
  }

  @override
  Stream<WebRtcChannel> get incomingChannels => _incoming.stream;

  @override
  Future<String> createOfferAndGather({required Duration limit}) async => offer;

  @override
  Future<void> applyAnswer(String sdp) async => answers.add(sdp);

  @override
  Future<WebRtcSelectedPair?> selectedPair() async => pair;

  @override
  Stream<WebRtcPeerState> get states => _states.stream;

  @override
  Future<void> close() async {
    isClosed = true;
    for (final channel in ownChannels) {
      channel.close();
    }
  }
}

class FakeWebRtcChannel implements WebRtcChannel {
  /// Every message sent, in order.
  final List<Uint8List> sent = [];

  bool isOpen = false;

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
    return true;
  }

  @override
  void close() {
    isOpen = false;
    if (!_closed.isCompleted) _closed.complete();
  }
}
