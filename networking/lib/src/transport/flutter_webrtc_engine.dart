/// The [WebRtcEngine] of a phone: flutter_webrtc's RTCPeerConnection, the
/// platform's own WebRTC.
library;

import 'dart:async';
import 'dart:typed_data';

import 'package:flutter_webrtc/flutter_webrtc.dart';
import 'package:grassroots_networking_core/src/transport/webrtc_engine.dart';

class FlutterWebRtcEngine implements WebRtcEngine {
  const FlutterWebRtcEngine();

  @override
  Future<WebRtcPeer> createPeer({required List<String> stunUrls}) async =>
      _FlutterPeer(await createPeerConnection({
        'iceServers': [
          for (final url in stunUrls) {'urls': url},
        ],
        'sdpSemantics': 'unified-plan',
      }));
}

class _FlutterPeer implements WebRtcPeer {
  _FlutterPeer(this._pc) {
    _pc
      ..onDataChannel = (channel) {
        // Wrapped now, when the channel object appears: its message stream
        // is a synchronous broadcast stream, which drops a message that
        // arrives while nothing listens.
        final wrapped = _FlutterChannel(Future.value(channel), channel);
        _channels.add(wrapped);
        _incoming.add(wrapped);
      }
      ..onIceCandidate = (candidate) {
        final line = candidate.candidate;
        if (line != null && line.isNotEmpty) _gathered.add(line);
      }
      ..onIceGatheringState = (state) {
        if (state == RTCIceGatheringState.RTCIceGatheringStateComplete &&
            !_gatheringComplete.isCompleted) {
          _gatheringComplete.complete();
        }
      }
      ..onConnectionState = (state) {
        if (_states.isClosed) return;
        _states.add(switch (state) {
          RTCPeerConnectionState.RTCPeerConnectionStateNew ||
          RTCPeerConnectionState.RTCPeerConnectionStateConnecting ||
          RTCPeerConnectionState.RTCPeerConnectionStateDisconnected =>
            WebRtcPeerState.connecting,
          RTCPeerConnectionState.RTCPeerConnectionStateConnected =>
            WebRtcPeerState.connected,
          RTCPeerConnectionState.RTCPeerConnectionStateFailed =>
            WebRtcPeerState.failed,
          RTCPeerConnectionState.RTCPeerConnectionStateClosed =>
            WebRtcPeerState.closed,
        });
      };
  }

  final RTCPeerConnection _pc;
  final List<_FlutterChannel> _channels = [];

  /// The candidates trickled so far, each `candidate:...`.
  final List<String> _gathered = [];

  final Completer<void> _gatheringComplete = Completer();
  final StreamController<WebRtcChannel> _incoming = StreamController();
  final StreamController<WebRtcPeerState> _states = StreamController();

  @override
  WebRtcChannel openChannel(String label) {
    final channel = _FlutterChannel(
      _pc.createDataChannel(
        label,
        RTCDataChannelInit()
          ..ordered = false
          ..maxRetransmits = 0,
      ),
      null,
    );
    _channels.add(channel);
    return channel;
  }

  @override
  Stream<WebRtcChannel> get incomingChannels => _incoming.stream;

  @override
  Future<String> createOfferAndGather({required Duration limit}) async {
    // The offer carries the m-line of the channels opened before it.
    for (final channel in _channels) {
      await channel._channel;
    }
    final offer = await _pc.createOffer();
    await _pc.setLocalDescription(offer);
    if (_pc.iceGatheringState ==
            RTCIceGatheringState.RTCIceGatheringStateComplete &&
        !_gatheringComplete.isCompleted) {
      _gatheringComplete.complete();
    }
    await _gatheringComplete.future.timeout(limit, onTimeout: () {});
    final sdp = (await _pc.getLocalDescription())?.sdp ?? offer.sdp ?? '';
    return [
      sdp.trimRight(),
      for (final candidate in _gathered)
        if (!sdp.contains(candidate)) 'a=$candidate',
      '',
    ].join('\r\n');
  }

  @override
  Future<void> applyAnswer(String sdp) =>
      _pc.setRemoteDescription(RTCSessionDescription(sdp, 'answer'));

  /// The `candidate-pair` report whose `nominated` or `selected` is true and
  /// whose `state` is `succeeded`, by the `candidateType` of the
  /// `local-candidate` and `remote-candidate` reports it points at; null
  /// when there is none.
  @override
  Future<WebRtcSelectedPair?> selectedPair() async {
    final reports = await _pc.getStats();
    final byId = {for (final report in reports) report.id: report};
    String? typeOf(Object? id, String reportType) {
      final report = byId[id];
      if (report == null || report.type != reportType) return null;
      final type = report.values['candidateType'];
      return type is String ? type : null;
    }

    for (final report in reports) {
      if (report.type != 'candidate-pair') continue;
      final values = report.values;
      if (values['state'] != 'succeeded') continue;
      if (values['nominated'] != true && values['selected'] != true) continue;
      final local = typeOf(values['localCandidateId'], 'local-candidate');
      final remote = typeOf(values['remoteCandidateId'], 'remote-candidate');
      if (local != null && remote != null) {
        return WebRtcSelectedPair(localType: local, remoteType: remote);
      }
    }
    return null;
  }

  @override
  Stream<WebRtcPeerState> get states => _states.stream;

  @override
  Future<void> close() async {
    for (final channel in _channels) {
      await channel.closeNow();
    }
    await _pc.close();
    unawaited(_incoming.close());
    unawaited(_states.close());
  }
}

/// A flutter_webrtc data channel: this side's, which createDataChannel makes
/// asynchronously, or the other side's, there when it is wrapped.
class _FlutterChannel implements WebRtcChannel {
  _FlutterChannel(this._channel, RTCDataChannel? now) {
    if (now != null) {
      _attach(now);
    } else {
      _channel.then(_attach, onError: (Object _) => _onClosed());
    }
  }

  final Future<RTCDataChannel> _channel;
  RTCDataChannel? _attached;
  final List<StreamSubscription<Object?>> _subscriptions = [];
  final StreamController<Uint8List> _messages = StreamController();
  final Completer<void> _opened = Completer();
  final Completer<void> _closed = Completer();

  void _attach(RTCDataChannel channel) {
    _attached = channel;
    // The messages wait in [_messages] until the carrier listens.
    _subscriptions
      ..add(channel.messageStream.listen((message) {
        if (message.isBinary) _messages.add(message.binary);
      }))
      ..add(channel.stateChangeStream.listen(_onState, onDone: _onClosed));
    final state = channel.state;
    if (state != null) _onState(state);
  }

  void _onState(RTCDataChannelState state) {
    if (state == RTCDataChannelState.RTCDataChannelOpen &&
        !_opened.isCompleted) {
      _opened.complete();
    } else if (state == RTCDataChannelState.RTCDataChannelClosed) {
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
    final channel = _attached;
    if (channel == null ||
        channel.state != RTCDataChannelState.RTCDataChannelOpen) {
      return false;
    }
    channel.send(RTCDataChannelMessage.fromBinary(data)).ignore();
    return true;
  }

  @override
  void close() => unawaited(closeNow());

  Future<void> closeNow() async {
    if (_closed.isCompleted) return;
    final channel = await _channel;
    await channel.close();
    _onClosed();
  }
}
