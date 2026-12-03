/// The [WebRtcEngine] of the headless tests: webrtc_dart's pure-Dart
/// RTCPeerConnection, so that two carriers connect in one test process.
library;

import 'dart:async';
import 'dart:typed_data';

import 'package:grassroots_networking_core/grassroots_networking_core.dart'
    show
        WebRtcChannel,
        WebRtcEngine,
        WebRtcPeer,
        WebRtcPeerState,
        WebRtcSelectedPair;
import 'package:webrtc_dart/webrtc_dart.dart'
    show
        DataChannelState,
        IceGatheringState,
        IceServer,
        PeerConnectionState,
        RTCPeerConnection,
        RTCSessionDescription,
        RtcConfiguration;

class WebRtcDartEngine implements WebRtcEngine {
  @override
  Future<WebRtcPeer> createPeer({required List<String> stunUrls}) async {
    final pc = RTCPeerConnection(RtcConfiguration(iceServers: [
      for (final url in stunUrls) IceServer(urls: [url])
    ]));
    // A channel can be opened only once the connection's transport is up.
    await pc.waitForReady();
    return _DartPeer(pc);
  }
}

class _DartPeer implements WebRtcPeer {
  _DartPeer(this._pc) {
    _subscriptions
      ..add(_pc.onDataChannel.listen((channel) {
        final wrapped = _DartChannel(channel);
        _channels.add(wrapped);
        _incoming.add(wrapped);
      }))
      ..add(_pc.onIceCandidate.listen((c) => _gathered.add(c.candidate)))
      ..add(_pc.onConnectionStateChange.listen((state) {
        _states.add(switch (state) {
          PeerConnectionState.new_ ||
          PeerConnectionState.connecting ||
          PeerConnectionState.disconnected =>
            WebRtcPeerState.connecting,
          PeerConnectionState.connected => WebRtcPeerState.connected,
          PeerConnectionState.failed => WebRtcPeerState.failed,
          PeerConnectionState.closed => WebRtcPeerState.closed,
        });
      }));
  }

  final RTCPeerConnection _pc;
  final List<StreamSubscription<Object?>> _subscriptions = [];
  final List<_DartChannel> _channels = [];

  /// The candidates trickled so far; webrtc_dart does not put them in the
  /// local description.
  final List<String> _gathered = [];

  final StreamController<WebRtcChannel> _incoming = StreamController();
  final StreamController<WebRtcPeerState> _states = StreamController();

  @override
  WebRtcChannel openChannel(String label) {
    final channel = _DartChannel(
        _pc.createDataChannel(label, ordered: false, maxRetransmits: 0));
    _channels.add(channel);
    return channel;
  }

  @override
  Stream<WebRtcChannel> get incomingChannels => _incoming.stream;

  @override
  Future<String> createOfferAndGather({required Duration limit}) async {
    final gathered = Completer<void>();
    final subscription = _pc.onIceGatheringStateChange.listen((state) {
      if (state == IceGatheringState.complete && !gathered.isCompleted) {
        gathered.complete();
      }
    });
    await _pc.setLocalDescription(await _pc.createOffer());
    if (_pc.iceGatheringState == IceGatheringState.complete &&
        !gathered.isCompleted) {
      gathered.complete();
    }
    await gathered.future.timeout(limit, onTimeout: () {});
    await subscription.cancel();
    final sdp = _pc.localDescription!.sdp;
    return [
      sdp.trimRight(),
      for (final candidate in _gathered)
        if (!sdp.contains(candidate)) 'a=$candidate',
      '',
    ].join('\r\n');
  }

  @override
  Future<void> applyAnswer(String sdp) =>
      _pc.setRemoteDescription(RTCSessionDescription(type: 'answer', sdp: sdp));

  /// Always null: webrtc_dart 0.25.3 keeps the nominated pair private (the
  /// ICE connection's `nominated` is reachable only through
  /// RTCPeerConnection's private fields), and its getStats builds no
  /// `candidate-pair` stats. The carrier then keys the path `wan/`.  This
  /// engine is test support alone, for the carrier's tests and the headless
  /// profile's, whose sessions are all the WAN's.
  @override
  Future<WebRtcSelectedPair?> selectedPair() async => null;

  @override
  Stream<WebRtcPeerState> get states => _states.stream;

  @override
  Future<void> close() async {
    // The channels first, so that their stream resets reach the other side
    // before the connection goes.
    for (final channel in _channels) {
      await channel.closeNow();
    }
    await _pc.close();
    for (final subscription in _subscriptions) {
      await subscription.cancel();
    }
    unawaited(_incoming.close());
    unawaited(_states.close());
  }
}

/// A webrtc_dart data channel: an RTCDataChannel, or the
/// ProxyRTCDataChannel that createDataChannel returns before the SCTP
/// association is up (the same members, no common type), hence `dynamic`.
class _DartChannel implements WebRtcChannel {
  _DartChannel(this._channel) {
    // Listened to now, when the channel object appears: webrtc_dart's
    // message stream is a broadcast stream, which drops a message that
    // arrives while nothing listens. The messages wait in [_messages] until
    // the carrier listens.
    _subscriptions
      ..add((_channel.onMessage as Stream<dynamic>).listen((message) {
        if (message is Uint8List) _messages.add(message);
      }))
      ..add((_channel.onStateChange as Stream<DataChannelState>)
          .listen(_onState, onDone: _onClosed));
    _onState(_channel.state as DataChannelState);
  }

  final dynamic _channel;
  final List<StreamSubscription<Object?>> _subscriptions = [];
  final StreamController<Uint8List> _messages = StreamController();
  final Completer<void> _opened = Completer();
  final Completer<void> _closed = Completer();

  void _onState(DataChannelState state) {
    if (state == DataChannelState.open && !_opened.isCompleted) {
      _opened.complete();
    } else if (state == DataChannelState.closed) {
      _onClosed();
    }
  }

  void _onClosed() {
    if (_closed.isCompleted) return;
    _closed.complete();
    for (final subscription in _subscriptions) {
      unawaited(subscription.cancel());
    }
    unawaited(_messages.close());
  }

  @override
  Stream<Uint8List> get messages => _messages.stream;

  @override
  Future<void> get opened => _opened.future;

  @override
  Future<void> get closed => _closed.future;

  @override
  bool send(Uint8List data) {
    // Checked here: the proxy channel would keep a message sent before the
    // open and send it later.
    if (_channel.state != DataChannelState.open) return false;
    (_channel.sendBinary(data) as Future<void>).ignore();
    return true;
  }

  @override
  void close() => unawaited(closeNow());

  Future<void> closeNow() async {
    if (_closed.isCompleted) return;
    await (_channel.close() as Future<void>);
  }
}
