import 'dart:typed_data';

/// The kind of an agent's layer (GNA §2.6, "Versions"): "The layer of a
/// smartphone and the layer of a server are versioned independently."
enum LayerKind {
  smartphone(0x01),
  server(0x02);

  final int value;
  const LayerKind(this.value);
}

/// A layer's version declaration (GNA §2.6, "Versions"): its kind, its
/// version, its earliest compatible version, "the earliest version of its
/// kind as which it can still talk", and the version of the other's kind that
/// it works with.  A peer may be of either kind, and its kind is not known
/// before its own declaration, so the version of each kind is declared.
///
/// It opens every message of a handshake, and is in every ANNOUNCE.  Its
/// form is the same in every version, so that two layers of any two versions
/// read each other's.
///
/// The versions so far.  Until version 9 both kinds had one version, and a
/// layer refused a peer on any other.
///
/// 3 since 2026-07-12, for the Message Protocol (spec §Message Protocol): self-contained, session-encrypted fragments over UDP datagrams and GATT writes, acknowledged per fragment, and the self-ordering handshake.
///
/// 4 since 2026-08-02, for the attestation exchange of §Session
/// Establishment. It bumps rather than rides version 3 because it changes
/// what session establishment REQUIRES: a version-4 agent waits for an
/// attestation a version-3 agent never sends, so the peer never becomes
/// reachable and the session dies by timeout with nothing saying why. That
/// silent divergence is what this check exists to refuse loudly.
///
/// 5 since 2026-08-03, for the two-step exchange §Session Establishment now
/// specifies: attest the key once over a challenge naming the identity key,
/// and sign the per-session digest with it. Two independent reasons, either
/// sufficient. The SHAPE changes — version 4 carries an attestation alone,
/// version 5 an attestation and a signature, and this layer's decoders do
/// not tolerate a missing field. And the MEANING changes, which is worse: a
/// version-4 attestation is over the SESSION digest, a version-5 one over
/// `pk` and long-lived, so a version-4 verifier handed a version-5
/// attestation would check it against the session digest, find it INVALID,
/// and tear the session down — a spurious hard security failure with a
/// misleading reason rather than a decode error.
///
/// 6 since 2026-10-11, for the attestation exchange riding the Message
/// Protocol (spec §Session Establishment, §Message Protocol): the
/// attestation travels as the fragments of a message, acknowledged and
/// retransmitted, where version 5 sent it as one packet. The SHAPE changes —
/// a version-5 peer's single attestation packet is not a fragment, and this
/// layer's fragment decoder does not tolerate it — so a mixed pair would
/// wait on an exchange neither side can read. Refused here instead.
///
/// 7 since 2026-10-21, for Noise IK whenever the initiator expects the
/// responder's key, ANNOUNCE inside the session, and the final handshake
/// message retransmitted until the attestation arrives (GNA §2.5, §2.6,
/// "Protocol version 7, version 6 refused at the handshake"). The SHAPE
/// changes: a version-6 peer opens contact with a clear ANNOUNCE and an XX
/// handshake whose envelope this version does not read, and reads none of
/// this version's IK. Since a version-7 handshake is not preceded by
/// ANNOUNCE, the refusal is at the handshake, whose envelope opens with the
/// version; ANNOUNCE refuses another version too.
///
/// 8 since 2026-10-23, for the version number in the attestation exchange
/// (GNA §2.6, "H("glp attest" | pk | v | h), where v is the application's
/// version number"): the attestation message carries v, and the
/// per-session signature is over a digest naming it. The SHAPE changes: a
/// version-7 attestation message carries no version number, and its
/// signature is over a digest this version does not compute, so a mixed
/// pair would tear every session down at the exchange. Refused at the
/// handshake instead.
///
/// 9 since 2026-11-08, for the acknowledgment of a message's last fragment
/// only once the receiver has reassembled and saved the message, and no
/// whole-message acknowledgment (GNA, 2026-11-08: a message whose fragments
/// are all acknowledged is settled). The SHAPE changes — the ACK packet
/// types are gone, and this version drops them as unknown — and so does
/// the MEANING of the last fragment acknowledgment: a version-8 receiver
/// acknowledges every fragment before it saves the message, so a
/// version-9 sender would settle a message its recipient may lose; and a
/// version-8 sender, waiting for a whole-message acknowledgment a version-9
/// receiver never sends, would send every message again forever. Refused at
/// the handshake instead.
///
/// 10 since 2026-12-29, of both kinds, for this declaration, which a layer of
/// version 9 does not read.  From here on the version of each kind rises by
/// itself.  A new version is the version of its kind that a layer declares
/// that it works with only once the layers of that kind that run have it.
class LayerVersions {
  final LayerKind kind;
  final int version;
  final int earliest;

  /// The version of a smartphone's layer that this layer works with.
  final int withSmartphone;

  /// The version of a server's layer that this layer works with.
  final int withServer;

  const LayerVersions({
    required this.kind,
    required this.version,
    required this.earliest,
    required this.withSmartphone,
    required this.withServer,
  });

  /// The declaration of the layer of a smartphone, the Flutter profile.
  static const LayerVersions smartphone = LayerVersions(
    kind: LayerKind.smartphone,
    version: 10,
    earliest: 10,
    withSmartphone: 10,
    withServer: 10,
  );

  /// The declaration of the layer of a server, the headless profile.
  static const LayerVersions server = LayerVersions(
    kind: LayerKind.server,
    version: 10,
    earliest: 10,
    withSmartphone: 10,
    withServer: 10,
  );

  /// The first version that has a declaration.
  static const int firstDeclared = 10;

  /// The length of an encoded declaration.
  static const int length = 9;

  /// The version of [other] that this layer works with.
  int worksWith(LayerKind other) => switch (other) {
        LayerKind.smartphone => withSmartphone,
        LayerKind.server => withServer,
      };

  /// The version as which this layer talks to [peer], the version of this
  /// kind that [peer] works with, or null where this layer cannot talk as it.
  int? talksAs(LayerVersions peer) {
    final asked = peer.worksWith(kind);
    return earliest <= asked && asked <= version ? asked : null;
  }

  /// Whether both checks pass: "Each peer checks that the version the other
  /// works with lies between its own earliest compatible version and its own
  /// version; where both checks pass the session is established ... and
  /// otherwise the connection is refused."  Each side has both declarations,
  /// so each makes both checks, and neither holds a session that the other
  /// refuses.
  bool agreesWith(LayerVersions peer) =>
      talksAs(peer) != null && peer.talksAs(this) != null;

  /// [version(2) + kind(1) + earliest(2) + withSmartphone(2) + withServer(2)],
  /// each number big-endian.  The version is first, as in the messages of
  /// version 9 and before, so that a layer of one of them reads it there and
  /// refuses it.
  Uint8List encode() => (ByteData(length)
        ..setUint16(0, version)
        ..setUint8(2, kind.value)
        ..setUint16(3, earliest)
        ..setUint16(5, withSmartphone)
        ..setUint16(7, withServer))
      .buffer
      .asUint8List();

  /// The declaration at the start of [data].  Throws [FormatException] where
  /// there is none, a layer of version 9 or before having sent it.
  static LayerVersions decode(Uint8List data) {
    if (data.length < 2) {
      throw const FormatException('Version declaration is truncated');
    }
    final view = ByteData.sublistView(data);
    final version = view.getUint16(0);
    if (version < firstDeclared) {
      throw FormatException(
          'A layer of version $version declares no versions; refused');
    }
    if (data.length < length) {
      throw const FormatException('Version declaration is truncated');
    }
    final kind = LayerKind.values.firstWhere(
      (k) => k.value == data[2],
      orElse: () => throw FormatException('Unknown layer kind ${data[2]}'),
    );
    return LayerVersions(
      kind: kind,
      version: version,
      earliest: view.getUint16(3),
      withSmartphone: view.getUint16(5),
      withServer: view.getUint16(7),
    );
  }

  /// Throws [FormatException], naming both declarations, unless this layer
  /// and [peer] agree ([agreesWith]).
  void requireAgreement(LayerVersions peer) {
    if (agreesWith(peer)) return;
    throw FormatException('Versions do not agree, ours $this, theirs $peer; '
        'refused');
  }

  @override
  String toString() => '${kind.name} $version, from $earliest, with '
      'smartphone $withSmartphone and server $withServer';
}
