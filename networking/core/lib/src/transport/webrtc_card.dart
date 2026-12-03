import 'dart:convert';

/// What one peer tells the other so that a WebRTC data channel opens between
/// them without an offer/answer exchange: the ICE credentials, the DTLS
/// certificate fingerprint and the ICE candidates of its own offer.
///
/// Each side makes an offer, cuts a card from it, sends the card through GLP
/// (or a rendezvous server), and builds the other side's answer from the
/// other side's card with [answerSdp]. No SDP crosses the wire, so a peer
/// cannot hand us one to parse.
///
/// A card from a peer is untrusted input, and [answerSdp] pastes its fields
/// into SDP lines. Every field is therefore checked against an allow-list
/// before a card exists, in [decode] and in [cut] alike: a field that could
/// carry a line break, a space where none belongs, or any other character
/// outside what SDP allows for it never reaches an SDP line.  A card is also
/// bounded ([maxCandidates], [maxCandidateLength], [maxEncodedLength]), and
/// names no relay candidate: there is no TURN, ever.
final class WebRtcCard {
  /// The remote's ICE username fragment (`a=ice-ufrag`).
  final String ufrag;

  /// The remote's ICE password (`a=ice-pwd`).
  final String pwd;

  /// The hash algorithm of [fingerprint], as SDP writes it, e.g. `sha-256`.
  final String fingerprintAlgorithm;

  /// The remote's DTLS certificate fingerprint: hex pairs joined by `:`.
  final String fingerprint;

  /// The remote's ICE candidates, each as the value of an `a=candidate:` line
  /// without the `a=`, in the order the offer had them. At least one, and at
  /// most [maxCandidates].
  final List<String> candidates;

  /// The most candidates a card holds.
  static const int maxCandidates = 32;

  /// The longest candidate a card holds, in characters.
  static const int maxCandidateLength = 256;

  /// The longest card, as text ([encode]), in characters.
  static const int maxEncodedLength = 4096;

  const WebRtcCard({
    required this.ufrag,
    required this.pwd,
    required this.fingerprintAlgorithm,
    required this.fingerprint,
    required this.candidates,
  });

  /// ice-char of RFC 8839 §5.4: the characters of a ufrag and a password.
  static final RegExp _iceChars = RegExp(r'^[A-Za-z0-9+/]+$');
  static final RegExp _algorithm = RegExp(r'^[A-Za-z0-9-]+$');
  static final RegExp _hexPairs = RegExp(r'^[0-9A-Fa-f]{2}(:[0-9A-Fa-f]{2})*$');

  /// A candidate line is printable ASCII (space to tilde) and nothing else;
  /// in particular it holds no line break.
  static final RegExp _candidate = RegExp(r'^candidate:[\x20-\x7E]*$');

  /// A relay candidate (RFC 8839 §5.1: `typ relay`), which a card never
  /// names.
  static final RegExp _relay = RegExp(r' typ relay( |$)');

  static const Set<String> _keys = {'u', 'p', 'a', 'f', 'c'};

  /// Cuts the card from [offerSdp], an offer whose candidates are in it as
  /// `a=candidate:` lines (gathering has finished). Lines may end in CRLF or
  /// LF, and an offer without a trailing line break is accepted.
  ///
  /// Throws [FormatException] if the ICE username fragment, the ICE password
  /// or the fingerprint is missing, if the offer holds no candidate, or if
  /// any of them fails the validation [decode] applies, so a card that is cut
  /// always decodes.
  static WebRtcCard cut(String offerSdp) {
    String? ufrag;
    String? pwd;
    String? fingerprintLine;
    final candidates = <String>[];
    for (final raw in const LineSplitter().convert(offerSdp)) {
      final line = raw.trimRight();
      if (ufrag == null && line.startsWith('a=ice-ufrag:')) {
        ufrag = line.substring('a=ice-ufrag:'.length);
      } else if (pwd == null && line.startsWith('a=ice-pwd:')) {
        pwd = line.substring('a=ice-pwd:'.length);
      } else if (fingerprintLine == null && line.startsWith('a=fingerprint:')) {
        fingerprintLine = line.substring('a=fingerprint:'.length);
      } else if (line.startsWith('a=candidate:')) {
        candidates.add(line.substring(2));
      }
    }
    if (ufrag == null) throw const FormatException('offer has no a=ice-ufrag');
    if (pwd == null) throw const FormatException('offer has no a=ice-pwd');
    if (fingerprintLine == null) {
      throw const FormatException('offer has no a=fingerprint');
    }
    final space = fingerprintLine.indexOf(' ');
    if (space < 0) throw const FormatException('malformed a=fingerprint');
    return _validated(
      ufrag: ufrag,
      pwd: pwd,
      fingerprintAlgorithm: fingerprintLine.substring(0, space),
      fingerprint: fingerprintLine.substring(space + 1),
      candidates: candidates,
    );
  }

  /// The card as text: JSON `{"u":..,"p":..,"a":..,"f":..,"c":[..]}`.
  String encode() => jsonEncode({
        'u': ufrag,
        'p': pwd,
        'a': fingerprintAlgorithm,
        'f': fingerprint,
        'c': candidates,
      });

  /// The inverse of [encode]. Throws [FormatException] on anything that is
  /// not a card: text longer than [maxEncodedLength] (refused before it is
  /// parsed), text that is not JSON, a JSON value that is not an object with
  /// exactly the five keys, a field of the wrong type, or a field that fails
  /// its allow-list or its bound.
  static WebRtcCard decode(String text) {
    if (text.length > maxEncodedLength) {
      throw const FormatException(
          'card is longer than $maxEncodedLength characters');
    }
    final json = jsonDecode(text);
    if (json is! Map<String, dynamic>) {
      throw const FormatException('card is not a JSON object');
    }
    if (json.length != _keys.length || !json.keys.every(_keys.contains)) {
      throw const FormatException('card does not have exactly u, p, a, f, c');
    }
    final u = json['u'];
    final p = json['p'];
    final a = json['a'];
    final f = json['f'];
    final c = json['c'];
    if (u is! String || p is! String || a is! String || f is! String) {
      throw const FormatException('card field u, p, a or f is not a string');
    }
    if (c is! List || !c.every((e) => e is String)) {
      throw const FormatException('card field c is not a list of strings');
    }
    return _validated(
      ufrag: u,
      pwd: p,
      fingerprintAlgorithm: a,
      fingerprint: f,
      candidates: List<String>.unmodifiable(c.cast<String>()),
    );
  }

  static WebRtcCard _validated({
    required String ufrag,
    required String pwd,
    required String fingerprintAlgorithm,
    required String fingerprint,
    required List<String> candidates,
  }) {
    if (!_iceChars.hasMatch(ufrag)) {
      throw const FormatException('ice-ufrag outside [A-Za-z0-9+/]');
    }
    if (!_iceChars.hasMatch(pwd)) {
      throw const FormatException('ice-pwd outside [A-Za-z0-9+/]');
    }
    if (!_algorithm.hasMatch(fingerprintAlgorithm)) {
      throw const FormatException('fingerprint algorithm outside [A-Za-z0-9-]');
    }
    if (!_hexPairs.hasMatch(fingerprint)) {
      throw const FormatException('fingerprint is not hex pairs joined by ":"');
    }
    if (candidates.isEmpty) {
      throw const FormatException('card has no candidate');
    }
    if (candidates.length > maxCandidates) {
      throw const FormatException(
          'card has more than $maxCandidates candidates');
    }
    for (final candidate in candidates) {
      if (candidate.length > maxCandidateLength) {
        throw const FormatException(
            'candidate is longer than $maxCandidateLength characters');
      }
      if (!_candidate.hasMatch(candidate)) {
        throw const FormatException(
            'candidate does not start with "candidate:" or holds a character '
            'outside printable ASCII');
      }
      if (_relay.hasMatch(candidate)) {
        throw const FormatException('candidate is a relay candidate');
      }
    }
    final card = WebRtcCard(
      ufrag: ufrag,
      pwd: pwd,
      fingerprintAlgorithm: fingerprintAlgorithm,
      fingerprint: fingerprint,
      candidates: candidates,
    );
    // Within the bound as text too, so that a card cut always decodes.
    if (card.encode().length > maxEncodedLength) {
      throw const FormatException(
          'card is longer than $maxEncodedLength characters');
    }
    return card;
  }

  /// The answer SDP that this card, the remote's, makes to [localOfferSdp],
  /// our own offer. Setting it as the remote description opens the channel
  /// with no answer ever sent over the wire.
  ///
  /// The answer names the mid of [localOfferSdp] (the answer must), and says
  /// `a=setup:active` when the remote is the DTLS client and `a=setup:passive`
  /// when it is the server. Every line ends in CRLF.
  ///
  /// Throws [FormatException] if [localOfferSdp] has no `a=mid:`.
  String answerSdp({
    required String localOfferSdp,
    required bool remoteIsDtlsClient,
  }) {
    final mid = RegExp(r'^a=mid:(\S+)', multiLine: true)
        .firstMatch(localOfferSdp)
        ?.group(1);
    if (mid == null) throw const FormatException('local offer has no a=mid');
    return [
      'v=0',
      'o=- 1 1 IN IP4 0.0.0.0',
      's=-',
      't=0 0',
      'a=group:BUNDLE $mid',
      'a=msid-semantic: WMS',
      'm=application 9 UDP/DTLS/SCTP webrtc-datachannel',
      'c=IN IP4 0.0.0.0',
      'a=ice-ufrag:$ufrag',
      'a=ice-pwd:$pwd',
      'a=fingerprint:$fingerprintAlgorithm $fingerprint',
      'a=setup:${remoteIsDtlsClient ? 'active' : 'passive'}',
      'a=mid:$mid',
      'a=sctp-port:5000',
      'a=max-message-size:262144',
      for (final c in candidates) 'a=$c',
      'a=end-of-candidates',
      '',
    ].join('\r\n');
  }

  @override
  bool operator ==(Object other) =>
      other is WebRtcCard &&
      other.ufrag == ufrag &&
      other.pwd == pwd &&
      other.fingerprintAlgorithm == fingerprintAlgorithm &&
      other.fingerprint == fingerprint &&
      _sameList(other.candidates, candidates);

  @override
  int get hashCode => Object.hash(ufrag, pwd, fingerprintAlgorithm, fingerprint,
      Object.hashAll(candidates));

  static bool _sameList(List<String> a, List<String> b) {
    if (a.length != b.length) return false;
    for (var i = 0; i < a.length; i++) {
      if (a[i] != b[i]) return false;
    }
    return true;
  }

  @override
  String toString() => 'WebRtcCard($ufrag, $fingerprintAlgorithm, '
      '${candidates.length} candidates)';
}
