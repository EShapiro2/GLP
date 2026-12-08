/// The [WebRtcEngine] of a phone: flutter_webrtc's RTCPeerConnection, the
/// platform's own WebRTC.
///
/// flutter_webrtc throws bare Strings for a platform failure ("Unable to
/// RTCPeerConnection::setRemoteDescription: ..."); this engine throws
/// [StateError] for them, keeping their text, and [FormatException] for an
/// answer the platform rejects, as [WebRtcEngine] says.
library;

import 'dart:async';

import 'package:flutter/foundation.dart';
import 'package:flutter_webrtc/flutter_webrtc.dart';
import 'package:grassroots_networking_core/src/transport/webrtc_engine.dart';

class FlutterWebRtcEngine implements WebRtcEngine {
  const FlutterWebRtcEngine() : _connect = createPeerConnection;

  /// An engine whose peer connections [connect] makes, in place of
  /// flutter_webrtc's platform ones.
  @visibleForTesting
  const FlutterWebRtcEngine.over(this._connect);

  final Future<RTCPeerConnection> Function(Map<String, dynamic> configuration)
      _connect;

  @override
  Future<WebRtcPeer> createPeer({required List<String> stunUrls}) async =>
      _FlutterPeer(await _platform(() => _connect({
            'iceServers': [
              for (final url in stunUrls) {'urls': url},
            ],
            'sdpSemantics': 'unified-plan',
          })));
}

/// [call], a call into the platform, with any failure but an [Error] thrown
/// as a [StateError] that keeps its text.  An [Error] is a defect, and is
/// thrown as it is.
Future<T> _platform<T>(Future<T> Function() call) async {
  try {
    return await call();
  } on Error {
    rethrow;
  } on Object catch (e) {
    throw StateError('$e');
  }
}

/// The constraints of an offer that carries the data channel alone, as a
/// browser's does.  flutter_webrtc's default asks to receive audio and
/// video, which adds two m-lines whose candidates are gathered on every
/// interface: on a Pixel 10 Pro (Android 16) the card then held more than
/// the 32 a card admits (WebRtcCard.maxCandidates) and was refused.
@visibleForTesting
const Map<String, dynamic> dataOnly = {
  'mandatory': {
    'OfferToReceiveAudio': false,
    'OfferToReceiveVideo': false,
  },
  'optional': [],
};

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
      await _platform(() => channel._channel);
    }
    final offer = await _platform(() => _pc.createOffer(dataOnly));
    await _platform(() => _pc.setLocalDescription(offer));
    if (_pc.iceGatheringState ==
            RTCIceGatheringState.RTCIceGatheringStateComplete &&
        !_gatheringComplete.isCompleted) {
      _gatheringComplete.complete();
    }
    await _gatheringComplete.future.timeout(limit, onTimeout: () {});
    final sdp =
        (await _platform(_pc.getLocalDescription))?.sdp ?? offer.sdp ?? '';
    return [
      sdp.trimRight(),
      for (final candidate in _gathered)
        if (!sdp.contains(candidate)) 'a=$candidate',
      '',
    ].join('\r\n');
  }

  /// A rejection of the answer is a [FormatException] keeping the
  /// platform's text: libwebrtc leaves the connection as it was, awaiting
  /// an answer still.
  @override
  Future<void> applyAnswer(String sdp) async {
    try {
      await _pc.setRemoteDescription(RTCSessionDescription(sdp, 'answer'));
    } on Error {
      rethrow;
    } on Object catch (e) {
      throw FormatException('$e');
    }
  }

  /// The selected `candidate-pair` report, by the `candidateType` of the
  /// `local-candidate` and `remote-candidate` reports it points at, with the
  /// remote one's `address` (or, where the platform names it so, `ip`); null
  /// when there is none, or when the stats cannot be read.  The selected pair
  /// is the one the `transport` report names by `selectedCandidatePairId`,
  /// which is set once DTLS has run over it, so by the time a data channel
  /// opens; else the pair whose `nominated` or `selected` is true and whose
  /// `state` is `succeeded`, which libwebrtc may not have marked yet on one
  /// side when the channel opens (the browser engine, 2026-12-04: one run in
  /// four in Chrome).
  @override
  Future<WebRtcSelectedPair?> selectedPair() async {
    final List<StatsReport> reports;
    try {
      reports = await _pc.getStats();
    } on Object catch (e) {
      // flutter_webrtc throws a String for a platform failure.
      debugPrint('[webrtc] getStats failed: $e');
      return null;
    }
    final byId = {for (final report in reports) report.id: report};
    StatsReport? candidate(Object? id, String reportType) {
      final report = byId[id];
      return report == null || report.type != reportType ? null : report;
    }

    String? typeOf(StatsReport? report) {
      final type = report?.values['candidateType'];
      return type is String ? type : null;
    }

    String? addressOf(StatsReport report) {
      final address = report.values['address'] ?? report.values['ip'];
      return address is String && address.isNotEmpty ? address : null;
    }

    WebRtcSelectedPair? pairOf(StatsReport report) {
      final values = report.values;
      final local =
          typeOf(candidate(values['localCandidateId'], 'local-candidate'));
      final remoteReport =
          candidate(values['remoteCandidateId'], 'remote-candidate');
      final remote = typeOf(remoteReport);
      if (local == null || remote == null) return null;
      return WebRtcSelectedPair(
        localType: local,
        remoteType: remote,
        remoteAddress: addressOf(remoteReport!),
      );
    }

    for (final report in reports) {
      if (report.type != 'transport') continue;
      final selected =
          candidate(report.values['selectedCandidatePairId'], 'candidate-pair');
      final pair = selected == null ? null : pairOf(selected);
      if (pair != null) return pair;
    }
    for (final report in reports) {
      if (report.type != 'candidate-pair') continue;
      final values = report.values;
      if (values['state'] != 'succeeded') continue;
      if (values['nominated'] != true && values['selected'] != true) continue;
      final pair = pairOf(report);
      if (pair != null) return pair;
    }
    return null;
  }

  @override
  Stream<WebRtcPeerState> get states => _states.stream;

  /// Releases the channels' subscriptions, then disposes the connection:
  /// flutter_webrtc's dispose closes the data channels, then the connection,
  /// and releases the platform's side of both, which a close alone leaves
  /// behind.
  @override
  Future<void> close() async {
    for (final channel in _channels) {
      channel._onClosed();
    }
    try {
      await _pc.dispose();
    } on Object catch (e) {
      debugPrint('[webrtc] dispose failed: $e');
    }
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

  /// Closes the channel; a channel whose making failed is closed already.
  Future<void> closeNow() async {
    if (_closed.isCompleted) return;
    try {
      await (await _channel).close();
    } on Object catch (e) {
      debugPrint('[webrtc] closing a data channel failed: $e');
    } finally {
      _onClosed();
    }
  }
}
