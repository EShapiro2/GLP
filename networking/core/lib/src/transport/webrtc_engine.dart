import 'dart:async';
import 'dart:typed_data';

/// The seam between [WebRtcCarrier] and a WebRTC implementation: the
/// carrier asks for a peer connection, and every profile hands it the
/// implementation its platform has (a pure-Dart one in the headless tests,
/// flutter_webrtc on a phone, the browser's own in the browser build).
///
/// This file imports nothing from the VM-only io library, so it compiles for
/// the browser too.
abstract interface class WebRtcEngine {
  /// A new peer connection whose ICE servers are exactly [stunUrls] (no
  /// TURN), ready for [WebRtcPeer.openChannel].
  ///
  /// The engine's calls throw [StateError] for a failure of the platform
  /// (keeping the platform's text), and [WebRtcPeer.applyAnswer]
  /// [FormatException] for an answer the implementation rejects; nothing
  /// else, whatever the platform throws.
  Future<WebRtcPeer> createPeer({required List<String> stunUrls});
}

/// One WebRTC peer connection, made from an offer of its own and an answer
/// synthesized from the other side's card.
abstract interface class WebRtcPeer {
  /// Opens this side's data channel [label], unordered and with
  /// `maxRetransmits: 0`; called before [createOfferAndGather], so that the
  /// offer carries the data channel's m-line.
  WebRtcChannel openChannel(String label);

  /// The channels the other side opens, each as soon as it appears, its
  /// messages kept from that moment on until they are listened to.
  Stream<WebRtcChannel> get incomingChannels;

  /// Makes the offer, sets it as the local description, waits for gathering
  /// to complete (at most [limit]) and returns the offer with every gathered
  /// candidate in it as an `a=candidate:` line.
  Future<String> createOfferAndGather({required Duration limit});

  /// Sets [sdp] as the remote description, an answer.  Throws
  /// [FormatException] when the implementation rejects the answer, the
  /// connection then left as it was, so that another answer can still be
  /// applied; [StateError] for any other failure of the platform.
  Future<void> applyAnswer(String sdp);

  /// The selected ICE candidate pair, or null when the engine cannot tell.
  /// Never throws: a failure to read it is null.
  Future<WebRtcSelectedPair?> selectedPair();

  /// The connection's state as it changes.
  Stream<WebRtcPeerState> get states;

  /// Closes the connection and its channels.  Never throws: a failure of the
  /// platform's close still completes it.
  Future<void> close();
}

/// One data channel. One message carries one layer packet.
abstract interface class WebRtcChannel {
  /// The messages received on the channel, none lost before the first
  /// listener.
  Stream<Uint8List> get messages;

  /// Completes when the channel opens.
  Future<void> get opened;

  /// Completes when the channel closes, by either side.
  Future<void> get closed;

  /// Sends [data] as one message; false when the channel is not open. A
  /// message that is refused is not kept to be sent later.
  bool send(Uint8List data);

  /// Closes the channel.
  void close();
}

/// The state of a [WebRtcPeer]'s connection.
enum WebRtcPeerState { connecting, connected, failed, closed }

/// The selected ICE pair: its candidates' types, `host`, `srflx`, `prflx`
/// or `relay`, and the remote candidate's address.
final class WebRtcSelectedPair {
  final String localType;
  final String remoteType;

  /// The remote candidate's IP address as the engine reports it, or null
  /// where it reports none.  It may be a name (a browser's `.local` host
  /// candidate) rather than an address.
  final String? remoteAddress;

  const WebRtcSelectedPair({
    required this.localType,
    required this.remoteType,
    required this.remoteAddress,
  });
}
