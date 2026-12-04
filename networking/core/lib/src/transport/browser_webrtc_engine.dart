/// The [WebRtcEngine] of a browser: the browser's own `RTCPeerConnection`,
/// through `package:web` (WebRTC transport design, Section 4; GNA
/// implementation notes, "The browser profile").
///
/// It follows the phone's engine, `FlutterWebRtcEngine` in the Flutter
/// package, method by method: the offer with every gathered candidate in it,
/// the trickled candidates added where the description lacks them, the
/// selected pair from `getStats()`.  A promise the browser rejects is thrown
/// as [StateError], keeping its text, and an answer it rejects as
/// [FormatException], as [WebRtcEngine] says.
///
/// This file imports `package:web` and `dart:js_interop`, so only a browser
/// program imports it, through `package:grassroots_networking_core/browser.dart`.
library;

import 'dart:async';
import 'dart:js_interop';
import 'dart:js_interop_unsafe';
import 'dart:typed_data';

import 'package:web/web.dart' as web;

import '../platform/compat.dart';
import 'webrtc_engine.dart';

final class BrowserWebRtcEngine implements WebRtcEngine {
  const BrowserWebRtcEngine();

  @override
  Future<WebRtcPeer> createPeer({required List<String> stunUrls}) async {
    try {
      return _BrowserPeer(web.RTCPeerConnection(web.RTCConfiguration(
        iceServers: [
          for (final url in stunUrls) web.RTCIceServer(urls: url.toJS),
        ].toJS,
      )));
    } on Error {
      rethrow;
    } on Object catch (e) {
      throw StateError(_text(e));
    }
  }
}

/// The text of [e], a failure the browser reported: a `DOMException`'s
/// name and message where it is one.
String _text(Object e) {
  if (e is JSObject) {
    final name = e.getProperty<JSAny?>('name'.toJS);
    final message = e.getProperty<JSAny?>('message'.toJS);
    if (message.isA<JSString>()) {
      return name.isA<JSString>()
          ? '${(name as JSString).toDart}: ${(message as JSString).toDart}'
          : (message as JSString).toDart;
    }
  }
  return '$e';
}

/// [call], a call into the browser, with any failure but an [Error] thrown as
/// a [StateError] that keeps its text.  An [Error] is a defect, and is thrown
/// as it is.
Future<T> _platform<T>(Future<T> Function() call) async {
  try {
    return await call();
  } on Error {
    rethrow;
  } on Object catch (e) {
    throw StateError(_text(e));
  }
}

class _BrowserPeer implements WebRtcPeer {
  _BrowserPeer(this._pc) {
    _pc
      ..ondatachannel = ((web.RTCDataChannelEvent event) {
        // Wrapped now, when the channel appears, so that its messages are
        // kept from that moment on.
        final wrapped = _BrowserChannel(event.channel);
        _channels.add(wrapped);
        _incoming.add(wrapped);
      }).toJS
      ..onicecandidate = ((web.RTCPeerConnectionIceEvent event) {
        final candidate = event.candidate;
        if (candidate == null) {
          // The end of the candidates.
          _gatheringDone();
          return;
        }
        final line = candidate.candidate;
        if (line.isNotEmpty) _gathered.add(line);
      }).toJS
      ..onicegatheringstatechange = ((web.Event _) {
        if (_pc.iceGatheringState == 'complete') _gatheringDone();
      }).toJS
      ..onconnectionstatechange = ((web.Event _) {
        if (_states.isClosed) return;
        final state = switch (_pc.connectionState) {
          'connected' => WebRtcPeerState.connected,
          'failed' => WebRtcPeerState.failed,
          'closed' => WebRtcPeerState.closed,
          _ => WebRtcPeerState.connecting,
        };
        _states.add(state);
      }).toJS;
  }

  final web.RTCPeerConnection _pc;
  final List<_BrowserChannel> _channels = [];

  /// The candidates trickled so far, each `candidate:...`.
  final List<String> _gathered = [];

  final Completer<void> _gatheringComplete = Completer();
  final StreamController<WebRtcChannel> _incoming = StreamController();
  final StreamController<WebRtcPeerState> _states = StreamController();
  bool _closed = false;

  void _gatheringDone() {
    if (!_gatheringComplete.isCompleted) _gatheringComplete.complete();
  }

  @override
  WebRtcChannel openChannel(String label) {
    final channel = _BrowserChannel(_pc.createDataChannel(
      label,
      web.RTCDataChannelInit(ordered: false, maxRetransmits: 0),
    ));
    _channels.add(channel);
    return channel;
  }

  @override
  Stream<WebRtcChannel> get incomingChannels => _incoming.stream;

  @override
  Future<String> createOfferAndGather({required Duration limit}) async {
    final offer = await _platform(() => _pc.createOffer().toDart);
    await _platform(() => _pc.setLocalDescription(
            web.RTCLocalSessionDescriptionInit(type: offer!.type, sdp: offer.sdp))
        .toDart);
    if (_pc.iceGatheringState == 'complete') _gatheringDone();
    await _gatheringComplete.future.timeout(limit, onTimeout: () {});
    final sdp = _pc.localDescription?.sdp ?? offer!.sdp;
    return [
      sdp.trimRight(),
      for (final candidate in _gathered)
        if (!sdp.contains(candidate)) 'a=$candidate',
      '',
    ].join('\r\n');
  }

  /// A rejection of the answer is a [FormatException] keeping the browser's
  /// text: the browser leaves the connection as it was, awaiting an answer
  /// still.
  @override
  Future<void> applyAnswer(String sdp) async {
    try {
      await _pc
          .setRemoteDescription(
              web.RTCSessionDescriptionInit(type: 'answer', sdp: sdp))
          .toDart;
    } on Error {
      rethrow;
    } on Object catch (e) {
      throw FormatException(_text(e));
    }
  }

  /// The selected `candidate-pair` report, by the `candidateType` of the
  /// `local-candidate` and `remote-candidate` reports it points at, with the
  /// remote one's `address` (or, where the browser names it so, `ip`); null
  /// when there is none, or when the stats cannot be read.  The selected pair
  /// is the one the `transport` report names by `selectedCandidatePairId`,
  /// which is set once DTLS has run over it, so by the time a data channel
  /// opens; else, where a browser reports no such id, the pair whose
  /// `nominated` or `selected` is true and whose `state` is `succeeded`,
  /// which Chrome may not have marked yet on one side when the channel opens
  /// (review of the browser's LAN path, 2026-12-04: one run in four).
  @override
  Future<WebRtcSelectedPair?> selectedPair() async {
    final Map<String, JSObject> byId = {};
    try {
      final report = await _pc.getStats().toDart;
      (report as _Maplike).forEach(((JSObject value, JSAny? key, JSAny? _) {
        final id = _string(value, 'id');
        if (id != null) byId[id] = value;
      }).toJS);
    } on Object catch (e) {
      debugPrint('[webrtc] getStats failed: ${_text(e)}');
      return null;
    }
    JSObject? candidate(String? id, String reportType) {
      final report = id == null ? null : byId[id];
      return report == null || _string(report, 'type') != reportType
          ? null
          : report;
    }

    String? addressOf(JSObject report) {
      final address = _string(report, 'address') ?? _string(report, 'ip');
      return address == null || address.isEmpty ? null : address;
    }

    WebRtcSelectedPair? pairOf(JSObject report) {
      final local = candidate(
          _string(report, 'localCandidateId'), 'local-candidate');
      final remote = candidate(
          _string(report, 'remoteCandidateId'), 'remote-candidate');
      final localType = local == null ? null : _string(local, 'candidateType');
      final remoteType =
          remote == null ? null : _string(remote, 'candidateType');
      if (localType == null || remoteType == null) return null;
      return WebRtcSelectedPair(
        localType: localType,
        remoteType: remoteType,
        remoteAddress: addressOf(remote!),
      );
    }

    for (final report in byId.values) {
      if (_string(report, 'type') != 'transport') continue;
      final id = _string(report, 'selectedCandidatePairId');
      final selected = id == null ? null : byId[id];
      if (selected == null ||
          _string(selected, 'type') != 'candidate-pair') {
        continue;
      }
      final pair = pairOf(selected);
      if (pair != null) return pair;
    }
    for (final report in byId.values) {
      if (_string(report, 'type') != 'candidate-pair') continue;
      if (_string(report, 'state') != 'succeeded') continue;
      if (!_true(report, 'nominated') && !_true(report, 'selected')) continue;
      final pair = pairOf(report);
      if (pair != null) return pair;
    }
    return null;
  }

  @override
  Stream<WebRtcPeerState> get states => _states.stream;

  /// Closes the channels, then the connection.  The browser's close does
  /// not report the state `closed` through `connectionstatechange`, so it is
  /// reported here.
  @override
  Future<void> close() async {
    if (_closed) return;
    _closed = true;
    for (final channel in _channels) {
      channel.close();
    }
    try {
      _pc.close();
    } on Object catch (e) {
      debugPrint('[webrtc] close failed: ${_text(e)}');
    }
    if (!_states.isClosed) _states.add(WebRtcPeerState.closed);
    unawaited(_incoming.close());
    unawaited(_states.close());
  }
}

/// A JS map-like object, as `RTCStatsReport` is.
extension type _Maplike(JSObject _) implements JSObject {
  external void forEach(JSFunction callback);
}

String? _string(JSObject object, String name) {
  final value = object.getProperty<JSAny?>(name.toJS);
  return value.isA<JSString>() ? (value as JSString).toDart : null;
}

bool _true(JSObject object, String name) {
  final value = object.getProperty<JSAny?>(name.toJS);
  return value.isA<JSBoolean>() && (value as JSBoolean).toDart;
}

/// A browser data channel, this side's or the other side's, wrapped when it
/// appears.
class _BrowserChannel implements WebRtcChannel {
  _BrowserChannel(this._channel) {
    _channel
      ..binaryType = 'arraybuffer'
      ..onopen = ((web.Event _) {
        if (!_opened.isCompleted) _opened.complete();
      }).toJS
      ..onclose = ((web.Event _) => _onClosed()).toJS
      ..onmessage = ((web.MessageEvent event) {
        // The messages wait in [_messages] until the carrier listens.
        final data = event.data;
        if (data.isA<JSArrayBuffer>() && !_messages.isClosed) {
          _messages.add((data as JSArrayBuffer).toDart.asUint8List());
        }
      }).toJS;
    if (_channel.readyState == 'open') _opened.complete();
    if (_channel.readyState == 'closed') _onClosed();
  }

  final web.RTCDataChannel _channel;
  final StreamController<Uint8List> _messages = StreamController();
  final Completer<void> _opened = Completer();
  final Completer<void> _closed = Completer();

  void _onClosed() {
    if (_closed.isCompleted) return;
    _closed.complete();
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
    if (_closed.isCompleted || _channel.readyState != 'open') return false;
    try {
      _channel.send(data.toJS);
      return true;
    } on Object catch (e) {
      debugPrint('[webrtc] send failed: ${_text(e)}');
      return false;
    }
  }

  @override
  void close() {
    if (_closed.isCompleted) return;
    try {
      _channel.close();
    } on Object catch (e) {
      debugPrint('[webrtc] closing a data channel failed: ${_text(e)}');
    } finally {
      _onClosed();
    }
  }
}
