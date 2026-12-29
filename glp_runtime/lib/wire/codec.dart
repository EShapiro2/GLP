/// GLP wire-format codec — primitives, terms, and assignment/serializer
/// messages.
///
/// Normative source: the IGLP paper appendix `app:code-format`
/// (`/Users/udi/Grassroots/IGLP/sections/code-format-fragment.tex`),
/// §§cf-primitives and cf-terms. This library is the byte-level realisation of
/// the canonical encoding e: an injective function from globalized terms and
/// assignment messages to byte strings.
///
/// The codec is pure bytes. It does not interpret an agent's content (a public
/// key in the current realisation, a UTF-8 symbolic name in the simulation
/// realisation); agents are raw byte strings here, and the String<->bytes
/// choice belongs to the realisation that drives the codec.
library;

import 'dart:convert';
import 'dart:typed_data';

import 'package:glp_runtime/runtime/terms.dart' show Nil, nil;

// ============================================================================
// Wire term model (§cf-terms)
// ============================================================================

/// A constant payload (§cf-terms, the constant node's u8 subtag and payload).
sealed class WireConst {
  const WireConst();
}

/// 0 nil — the empty list.
class WNil extends WireConst {
  const WNil();
  @override
  bool operator ==(Object other) => other is WNil;
  @override
  int get hashCode => 0;
}

/// 1 integer — i64.
class WInt extends WireConst {
  final int value;
  const WInt(this.value);
  @override
  bool operator ==(Object other) => other is WInt && other.value == value;
  @override
  int get hashCode => value.hashCode;
}

/// 2 float — f64.
class WFloat extends WireConst {
  final double value;
  const WFloat(this.value);
  @override
  bool operator ==(Object other) =>
      other is WFloat && _f64Bits(other.value) == _f64Bits(value);
  @override
  int get hashCode => _f64Bits(value).hashCode;
}

/// 3 string — UTF-8 string.
class WString extends WireConst {
  final String value;
  const WString(this.value);
  @override
  bool operator ==(Object other) => other is WString && other.value == value;
  @override
  int get hashCode => value.hashCode;
}

/// 4 boolean.
class WBool extends WireConst {
  final bool value;
  const WBool(this.value);
  @override
  bool operator ==(Object other) => other is WBool && other.value == value;
  @override
  int get hashCode => value.hashCode;
}

/// 5 bytes — raw byte string, used only in the runtime's own vocabulary (the
/// 32-byte hashes of §cf-handshake) — never in application terms.
class WBlob extends WireConst {
  final Uint8List value;
  WBlob(this.value);
  @override
  bool operator ==(Object other) =>
      other is WBlob && bytesEqual(other.value, value);
  @override
  int get hashCode => Object.hashAll(value);
}

/// 6 module — the artefact bytes of §cf-artefact, decoding to the Module
/// constant: the form in which compiled programs ship.
class WModule extends WireConst {
  final Uint8List artefactBytes;
  WModule(this.artefactBytes);
  @override
  bool operator ==(Object other) =>
      other is WModule && bytesEqual(other.artefactBytes, artefactBytes);
  @override
  int get hashCode => Object.hashAll(artefactBytes);
}

/// A globalized term (§cf-terms).
sealed class WireTerm {
  const WireTerm();
}

/// 1 constant.
class WConst extends WireTerm {
  final WireConst constant;
  const WConst(this.constant);
  @override
  bool operator ==(Object other) =>
      other is WConst && other.constant == constant;
  @override
  int get hashCode => constant.hashCode;
}

/// 2 variable — a global name per Definition Globalize: polarity (writer
/// `_w(p,i)` / reader `_r(p,i)`), agent p (raw bytes), index i.
class WVar extends WireTerm {
  /// false = writer `_w(p,e,i)`, true = reader `_r(p,e,i)` (the polarity u8).
  final bool isReader;
  final Uint8List agent;

  /// The incarnation of the agent at the allocation, a clen after the agent (IGLP
  /// db0a117, §cf-terms, tag 2; new in code-format version 4): 0 for the
  /// serializer, `_w(q, 0, 0)`.
  final int incarnation;
  final int index;
  WVar(
      {required this.isReader,
      required this.agent,
      required this.incarnation,
      required this.index});

  /// Build a variable whose agent is a UTF-8 symbolic name (simulation
  /// realisation).
  WVar.symbolic(
      {required this.isReader,
      required String agent,
      required this.incarnation,
      required this.index})
      : agent = Uint8List.fromList(utf8.encode(agent));

  /// The agent decoded as a UTF-8 symbolic name (simulation realisation).
  String get agentString => utf8.decode(agent);

  @override
  bool operator ==(Object other) =>
      other is WVar &&
      other.isReader == isReader &&
      other.incarnation == incarnation &&
      other.index == index &&
      bytesEqual(other.agent, agent);
  @override
  int get hashCode =>
      Object.hash(isReader, incarnation, index, Object.hashAll(agent));
}

/// 3 structure — functor, arity n, then n arguments in order.
class WStruct extends WireTerm {
  final String functor;
  final List<WireTerm> args;
  const WStruct(this.functor, this.args);
  @override
  bool operator ==(Object other) =>
      other is WStruct &&
      other.functor == functor &&
      _listEqual(other.args, args);
  @override
  int get hashCode => Object.hash(functor, Object.hashAll(args));
}

/// An assignment message `G := T↑` (§cf-terms, Messages). G is a global name;
/// the message carries G's polarity, agent, incarnation and index, then the
/// encoding of T.
///
/// A message to `_w(q,0)` is a serializer (cold-call) message and carries a
/// [serial] after the index, and no other message does: "polarity 0, agent q,
/// incarnation 0, index 0, clen serial, then the encoding of the list cell"
/// (§cf-terms, Messages; the serial new in code-format version 3, the incarnation
/// in version 4).
class WireAssignment {
  /// Polarity of G: false = writer `_w`, true = reader `_r`.
  final bool gIsReader;
  final Uint8List gAgent;

  /// The incarnation in G, the anchor's at the allocation; 0 for the serializer.
  final int gIncarnation;
  final int gIndex;
  final WireTerm value;

  /// The serial of a serializer message: "an index the sender allocates from
  /// its global-name counter, so the pair of the sender, which the layer
  /// authenticates, and the serial names the cold call for the whole run"
  /// (§cf-terms, Messages).  Present exactly when G is `_w(q,0)`.
  final int? serial;

  WireAssignment(
      {required this.gIsReader,
      required this.gAgent,
      required this.gIncarnation,
      required this.gIndex,
      required this.value,
      this.serial}) {
    if (isSerializer != (serial != null)) {
      throw ArgumentError(isSerializer
          ? 'a serializer message _w(q,0) := ... carries a serial '
              '(code format, Messages)'
          : 'only a serializer message _w(q,0) := ... carries a serial '
              '(code format, Messages)');
    }
  }

  /// Whether G is `_w(q,0)`, so that the message is a serializer message.
  bool get isSerializer => isSerializerName(gIsReader, gIndex);

  /// Whether the global name of polarity [isReader] and index [index] is a
  /// serializer writer `_w(q,0)`.
  static bool isSerializerName(bool isReader, int index) =>
      !isReader && index == 0;

  /// The serializer (cold-call) message to agent q: the assignment
  /// `_w(q,0) := [T↑ | _w(q,0)]` under the sender's [serial]. G is the writer
  /// `_w(q,0)`; the value is the list cell whose head is T and whose tail is
  /// the variable `_w(q,0)`.
  factory WireAssignment.serializer(
      {required Uint8List agent,
      required WireTerm head,
      required int serial}) {
    final tail = WVar(isReader: false, agent: agent, incarnation: 0, index: 0);
    return WireAssignment(
      gIsReader: false,
      gAgent: agent,
      gIncarnation: 0,
      gIndex: 0,
      value: WStruct('.', [head, tail]),
      serial: serial,
    );
  }

  @override
  bool operator ==(Object other) =>
      other is WireAssignment &&
      other.gIsReader == gIsReader &&
      other.gIncarnation == gIncarnation &&
      other.gIndex == gIndex &&
      other.serial == serial &&
      other.value == value &&
      bytesEqual(other.gAgent, gAgent);
  @override
  int get hashCode => Object.hash(
      gIsReader, gIncarnation, gIndex, serial, value, Object.hashAll(gAgent));
}

// ============================================================================
// Message kinds (§cf-terms, Messages) — code-format versions 2 and 4
// ============================================================================

/// Message kind byte: every message opens with a u8 kind.
const int wireMsgKindValue = 0;
const int wireMsgKindRequest = 1;
const int wireMsgKindAcknowledgement = 2;
const int wireMsgKindGone = 3;

/// A madGLP message (§cf-terms, Messages). Opens with a u8 kind: 0 value,
/// 1 request, 2 acknowledgement, 3 gone; then the clen incarnation of the sender,
/// [senderIncarnation], "the incarnation its sender is in when it sends it" (IGLP
/// cec4682, Definition "madGLP Local State", the paragraph after it).  The
/// kind byte is new in code-format version 2, the sender's incarnation and the
/// kind gone in version 4, the receiver's incarnation in version 5.
sealed class WireMessage {
  /// The incarnation of the sender when it sends the message.
  final int senderIncarnation;

  /// The incarnation of the receiver that the message is addressed to, 0 where
  /// it is addressed to none (IGLP 0e14c4a, §cf-terms, Messages: "The clen
  /// incarnation of the receiver that the message is addressed to follows, 0
  /// if it is addressed to none").
  final int receiverIncarnation;
  const WireMessage(
      {required this.senderIncarnation, this.receiverIncarnation = 0});
}

/// Kind 0 — a value `G := T↑`.
class WireValueMessage extends WireMessage {
  final WireAssignment assignment;
  const WireValueMessage(this.assignment,
      {required super.senderIncarnation, super.receiverIncarnation});
  @override
  bool operator ==(Object other) =>
      other is WireValueMessage &&
      other.senderIncarnation == senderIncarnation &&
      other.receiverIncarnation == receiverIncarnation &&
      other.assignment == assignment;
  @override
  int get hashCode => Object.hash(senderIncarnation, receiverIncarnation, assignment);
}

/// A message naming a link and carrying no term: a request `req(G)`, an
/// acknowledgement `ack(G)` or a `gone(G)`, which "continues: u8 polarity of
/// G, agent of G, clen incarnation of G, clen index of G; no term follows"
/// (§cf-terms, Messages).
sealed class WireLinkMessage extends WireMessage {
  /// The polarity of G: a request and an acknowledgement carry a reader name,
  /// `_r(p, e, i)`; a gone carries the name of the end lost, of either
  /// polarity.
  final bool isReader;
  final Uint8List agent;
  final int incarnation;
  final int index;
  WireLinkMessage(
      {required this.isReader,
      required this.agent,
      required this.incarnation,
      required this.index,
      required super.senderIncarnation,
      super.receiverIncarnation});

  String get agentString => utf8.decode(agent);

  /// The u8 kind of this message.
  int get kind;

  @override
  bool operator ==(Object other) =>
      other is WireLinkMessage &&
      other.kind == kind &&
      other.isReader == isReader &&
      other.incarnation == incarnation &&
      other.index == index &&
      other.senderIncarnation == senderIncarnation &&
      other.receiverIncarnation == receiverIncarnation &&
      bytesEqual(other.agent, agent);
  @override
  int get hashCode =>
      Object.hash(kind, isReader, incarnation, index,
          senderIncarnation, receiverIncarnation, Object.hashAll(agent));
}

/// Kind 1 — a request `req(G)`. G is a reader name `_r(p,e,i)`.
class WireRequestMessage extends WireLinkMessage {
  WireRequestMessage(
      {required super.agent,
      required super.incarnation,
      required super.index,
      required super.senderIncarnation,
      super.receiverIncarnation})
      : super(isReader: true);

  /// Build with a UTF-8 symbolic agent name (simulation realisation).
  WireRequestMessage.symbolic(
      {required String agent,
      required int incarnation,
      required int index,
      required int senderIncarnation,
      int receiverIncarnation = 0})
      : this(
            agent: Uint8List.fromList(utf8.encode(agent)),
            incarnation: incarnation,
            index: index,
            senderIncarnation: senderIncarnation,
            receiverIncarnation: receiverIncarnation);

  @override
  int get kind => wireMsgKindRequest;
}

/// Kind 2 — an acknowledgement `ack(G)`. G is a reader name `_r(p,e,i)`.
class WireAckMessage extends WireLinkMessage {
  WireAckMessage(
      {required super.agent,
      required super.incarnation,
      required super.index,
      required super.senderIncarnation,
      super.receiverIncarnation})
      : super(isReader: true);

  /// Build with a UTF-8 symbolic agent name (simulation realisation).
  WireAckMessage.symbolic(
      {required String agent,
      required int incarnation,
      required int index,
      required int senderIncarnation,
      int receiverIncarnation = 0})
      : this(
            agent: Uint8List.fromList(utf8.encode(agent)),
            incarnation: incarnation,
            index: index,
            senderIncarnation: senderIncarnation,
            receiverIncarnation: receiverIncarnation);

  @override
  int get kind => wireMsgKindAcknowledgement;
}

/// Kind 3 — a `gone(G)`, "which answers traffic for an end its receiver lost"
/// (IGLP db0a117, "Requests and Acknowledgements"): G names the end, of
/// either polarity.  New in code-format version 4.
class WireGoneMessage extends WireLinkMessage {
  WireGoneMessage(
      {required super.isReader,
      required super.agent,
      required super.incarnation,
      required super.index,
      required super.senderIncarnation,
      super.receiverIncarnation});

  /// Build with a UTF-8 symbolic agent name (simulation realisation).
  WireGoneMessage.symbolic(
      {required bool isReader,
      required String agent,
      required int incarnation,
      required int index,
      required int senderIncarnation,
      int receiverIncarnation = 0})
      : this(
            isReader: isReader,
            agent: Uint8List.fromList(utf8.encode(agent)),
            incarnation: incarnation,
            index: index,
            senderIncarnation: senderIncarnation,
            receiverIncarnation: receiverIncarnation);

  @override
  int get kind => wireMsgKindGone;
}

/// Thrown when a byte string is not a valid canonical encoding.
class WireFormatException implements Exception {
  final String message;
  WireFormatException(this.message);
  @override
  String toString() => 'WireFormatException: $message';
}

// ============================================================================
// Primitive writer (§cf-primitives)
// ============================================================================

/// Primitive encoder: u8 one byte; i64 and f64 eight bytes, little-endian;
/// clen a big-endian compact length in its shortest form; string and bytes
/// clen-prefixed; hash 32 raw bytes.
class WireWriter {
  final BytesBuilder _b = BytesBuilder(copy: false);

  void u8(int v) {
    if (v < 0 || v > 0xFF) {
      throw WireFormatException('u8 out of range: $v');
    }
    _b.addByte(v);
  }

  void i64(int v) {
    final d = ByteData(8);
    d.setInt64(0, v, Endian.little);
    _b.add(d.buffer.asUint8List());
  }

  void f64(double v) {
    final d = ByteData(8);
    d.setFloat64(0, v, Endian.little);
    _b.add(d.buffer.asUint8List());
  }

  /// Compact length: shortest of 1, 2, or 4 bytes; value below 2^30.
  void clen(int v) {
    if (v < 0 || v >= (1 << 30)) {
      throw WireFormatException('clen out of range: $v');
    }
    if (v < 128) {
      _b.addByte(v);
    } else if (v < 16384) {
      _b.addByte(0x80 | (v >> 8));
      _b.addByte(v & 0xFF);
    } else {
      _b.addByte(0xC0 | (v >> 24));
      _b.addByte((v >> 16) & 0xFF);
      _b.addByte((v >> 8) & 0xFF);
      _b.addByte(v & 0xFF);
    }
  }

  void string(String s) {
    final raw = utf8.encode(s);
    clen(raw.length);
    _b.add(raw);
  }

  void bytes(List<int> raw) {
    clen(raw.length);
    _b.add(raw);
  }

  /// 32 raw bytes — SHA-256 of the hashed content. No length prefix.
  void hash(List<int> h) {
    if (h.length != 32) {
      throw WireFormatException('hash must be 32 bytes, got ${h.length}');
    }
    _b.add(h);
  }

  Uint8List toBytes() => _b.toBytes();
}

// ============================================================================
// Primitive reader (§cf-primitives)
// ============================================================================

/// Primitive decoder, the inverse of [WireWriter]: i64 and f64 little-endian,
/// clen big-endian. Rejects longer-than-necessary clen forms (one value, one
/// encoding).
class WireReader {
  final Uint8List data;
  int _off;

  WireReader(this.data) : _off = 0;

  int get offset => _off;
  bool get atEnd => _off >= data.length;

  void _need(int n) {
    if (_off + n > data.length) {
      throw WireFormatException('unexpected end of input');
    }
  }

  int u8() {
    _need(1);
    return data[_off++];
  }

  int i64() {
    _need(8);
    final v =
        ByteData.sublistView(data, _off, _off + 8).getInt64(0, Endian.little);
    _off += 8;
    return v;
  }

  double f64() {
    _need(8);
    final v =
        ByteData.sublistView(data, _off, _off + 8).getFloat64(0, Endian.little);
    _off += 8;
    return v;
  }

  int clen() {
    _need(1);
    final first = data[_off];
    if (first < 0x80) {
      _off += 1;
      return first;
    } else if (first < 0xC0) {
      _need(2);
      final v = ((first & 0x3F) << 8) | data[_off + 1];
      if (v < 128) {
        throw WireFormatException('over-long clen: $v in 2-byte form');
      }
      _off += 2;
      return v;
    } else {
      _need(4);
      final v = ((first & 0x3F) << 24) |
          (data[_off + 1] << 16) |
          (data[_off + 2] << 8) |
          data[_off + 3];
      if (v < 16384) {
        throw WireFormatException('over-long clen: $v in 4-byte form');
      }
      _off += 4;
      return v;
    }
  }

  String string() {
    final n = clen();
    _need(n);
    final s = utf8.decode(data.sublist(_off, _off + n));
    _off += n;
    return s;
  }

  Uint8List bytes() {
    final n = clen();
    _need(n);
    final out = Uint8List.sublistView(data, _off, _off + n);
    _off += n;
    return Uint8List.fromList(out);
  }

  Uint8List hash() {
    _need(32);
    final out = Uint8List.fromList(data.sublist(_off, _off + 32));
    _off += 32;
    return out;
  }

  /// Verify the input is fully consumed (no trailing bytes).
  void expectEnd() {
    if (!atEnd) {
      throw WireFormatException(
          'trailing bytes: ${data.length - _off} unconsumed');
    }
  }
}

// ============================================================================
// Constant payload (§cf-terms) — reused by instruction operands
// ============================================================================

/// Write a constant payload: u8 constant tag, then its payload. No leading
/// term tag — this is the form an instruction `constant` operand uses.
void encodeConstantPayload(WireWriter w, WireConst c) {
  switch (c) {
    case WNil():
      w.u8(0);
    case WInt(:final value):
      w.u8(1);
      w.i64(value);
    case WFloat(:final value):
      w.u8(2);
      w.f64(value);
    case WString(:final value):
      w.u8(3);
      w.string(value);
    case WBool(:final value):
      w.u8(4);
      w.u8(value ? 1 : 0);
    case WBlob(:final value):
      w.u8(5);
      w.bytes(value);
    case WModule(:final artefactBytes):
      w.u8(6);
      w.bytes(artefactBytes);
  }
}

/// Map a runtime constant value (the `Object?` an instruction or ConstTerm
/// carries) to a [WireConst]: the empty list, the runtime's [nil], to constant
/// tag 0 nil, and a string, `'nil'` among them, to tag 3 (IGLP code format,
/// Terms).  Until 2026-10-07 the runtime held [] as the string 'nil' and the
/// string 'nil' went out as tag 0.
WireConst wireConstFromValue(Object? v) {
  if (v is Nil) return const WNil();
  if (v is int) return WInt(v);
  if (v is double) return WFloat(v);
  if (v is String) return WString(v);
  if (v is bool) return WBool(v);
  if (v is Uint8List) return WBlob(v);
  if (v is List<int>) return WBlob(Uint8List.fromList(v));
  throw WireFormatException('cannot encode constant of type ${v.runtimeType}');
}

/// Inverse of [wireConstFromValue].
Object? valueOfWireConst(WireConst c) {
  switch (c) {
    case WNil():
      return nil;
    case WInt(:final value):
      return value;
    case WFloat(:final value):
      return value;
    case WString(:final value):
      return value;
    case WBool(:final value):
      return value;
    case WBlob(:final value):
      return value;
    case WModule():
      // A module constant travels in terms (§cf-terms tag 6); it is never an
      // instruction operand — no compiler embeds an artefact in code.
      throw WireFormatException(
          'module constant not valid as an instruction operand');
  }
}

WireConst decodeConstantPayload(WireReader r) {
  final tag = r.u8();
  switch (tag) {
    case 0:
      return const WNil();
    case 1:
      return WInt(r.i64());
    case 2:
      return WFloat(r.f64());
    case 3:
      return WString(r.string());
    case 4:
      final b = r.u8();
      if (b != 0 && b != 1) {
        throw WireFormatException('boolean payload not 0/1: $b');
      }
      return WBool(b == 1);
    case 5:
      return WBlob(r.bytes());
    case 6:
      return WModule(r.bytes());
    default:
      throw WireFormatException('unknown constant tag: $tag');
  }
}

// ============================================================================
// Term encoding (§cf-terms)
// ============================================================================

/// Write the encoding of [t]: a tagged node, and after a structure's node its
/// arguments' encodings in order (§cf-terms, "Terms").
///
/// The walk keeps a stack of its own and writes the nodes in the order the
/// recursion it replaces wrote them, depth first and left to right, so the
/// bytes are the same.  Until 2026-10-02 it recursed once a structure
/// argument and overflowed the Dart stack on a long list.
void encodeTerm(WireWriter w, WireTerm t) {
  final pending = <WireTerm>[t];
  while (pending.isNotEmpty) {
    switch (pending.removeLast()) {
      case WConst(:final constant):
        w.u8(1);
        encodeConstantPayload(w, constant);
      case WVar(:final isReader, :final agent, :final incarnation, :final index):
        w.u8(2);
        w.u8(isReader ? 1 : 0);
        w.bytes(agent);
        w.clen(incarnation);
        w.clen(index);
      case WStruct(:final functor, :final args):
        w.u8(3);
        w.string(functor);
        w.clen(args.length);
        // The first argument is written next, so it goes on the stack last.
        for (var i = args.length - 1; i >= 0; i--) {
          pending.add(args[i]);
        }
    }
  }
}

/// Read one term's encoding (§cf-terms, "Terms").
///
/// The reading keeps a stack of its own, a frame for each structure whose
/// arguments are still being read, and reads the nodes in the order the
/// recursion it replaces read them; until 2026-10-02 it recursed once a
/// structure argument and overflowed the Dart stack on a long list.
WireTerm decodeTerm(WireReader r) {
  // Each frame: a structure being read --- its functor, its arity, and its
  // arguments read so far.
  final frames = <(String, int, List<WireTerm>)>[];
  while (true) {
    final tag = r.u8();
    WireTerm node;
    switch (tag) {
      case 1:
        node = WConst(decodeConstantPayload(r));
      case 2:
        final pol = r.u8();
        if (pol != 0 && pol != 1) {
          throw WireFormatException('variable polarity not 0/1: $pol');
        }
        final agent = r.bytes();
        final incarnation = r.clen();
        final index = r.clen();
        node = WVar(isReader: pol == 1, agent: agent, incarnation: incarnation, index: index);
      case 3:
        final functor = r.string();
        final arity = r.clen();
        if (arity > 0) {
          frames.add((functor, arity, <WireTerm>[]));
          continue;
        }
        node = WStruct(functor, <WireTerm>[]);
      default:
        throw WireFormatException('unknown term tag: $tag');
    }
    // The node read is its parent's next argument, and completes the parent,
    // and the parent's parent, as far as each is complete.
    while (true) {
      if (frames.isEmpty) return node;
      final (functor, arity, args) = frames.last;
      args.add(node);
      if (args.length < arity) break;
      frames.removeLast();
      node = WStruct(functor, args);
    }
  }
}

Uint8List encodeTermToBytes(WireTerm t) {
  final w = WireWriter();
  encodeTerm(w, t);
  return w.toBytes();
}

WireTerm decodeTermFromBytes(Uint8List b) {
  final r = WireReader(b);
  final t = decodeTerm(r);
  r.expectEnd();
  return t;
}

// ============================================================================
// Message encoding (§cf-terms, Messages)
// ============================================================================

/// Encode an assignment: polarity, agent, incarnation, index, then — for a
/// serializer message `_w(q,0) := ...` alone — the clen serial, then the term
/// (§cf-terms, Messages; the serial is new in code-format version 3, the
/// incarnation in version 4).
void encodeAssignment(WireWriter w, WireAssignment a) {
  w.u8(a.gIsReader ? 1 : 0);
  w.bytes(a.gAgent);
  w.clen(a.gIncarnation);
  w.clen(a.gIndex);
  if (a.isSerializer) w.clen(a.serial!);
  encodeTerm(w, a.value);
}

WireAssignment decodeAssignment(WireReader r) {
  final pol = r.u8();
  if (pol != 0 && pol != 1) {
    throw WireFormatException('assignment polarity not 0/1: $pol');
  }
  final agent = r.bytes();
  final incarnation = r.clen();
  final index = r.clen();
  final serial =
      WireAssignment.isSerializerName(pol == 1, index) ? r.clen() : null;
  final value = decodeTerm(r);
  return WireAssignment(
      gIsReader: pol == 1,
      gAgent: agent,
      gIncarnation: incarnation,
      gIndex: index,
      value: value,
      serial: serial);
}

Uint8List encodeAssignmentToBytes(WireAssignment a) {
  final w = WireWriter();
  encodeAssignment(w, a);
  return w.toBytes();
}

WireAssignment decodeAssignmentFromBytes(Uint8List b) {
  final r = WireReader(b);
  final a = decodeAssignment(r);
  r.expectEnd();
  return a;
}

/// Encode a message with its opening u8 kind and the clen incarnation of its
/// sender and that of the receiver it is addressed to (§cf-terms, Messages;
/// code-format versions 2, 4 and 5): 0 value, then
/// the assignment, a serializer message's serial among it (version 3); 1
/// request / 2 acknowledgement / 3 gone, then polarity, agent, clen incarnation,
/// clen index — no term.
void encodeMessage(WireWriter w, WireMessage m) {
  switch (m) {
    case WireValueMessage(:final assignment):
      w.u8(wireMsgKindValue);
      w.clen(m.senderIncarnation);
      w.clen(m.receiverIncarnation);
      encodeAssignment(w, assignment);
    case WireLinkMessage(
        :final kind,
        :final isReader,
        :final agent,
        :final incarnation,
        :final index
      ):
      w.u8(kind);
      w.clen(m.senderIncarnation);
      w.clen(m.receiverIncarnation);
      w.u8(isReader ? 1 : 0);
      w.bytes(agent);
      w.clen(incarnation);
      w.clen(index);
  }
}

WireMessage decodeMessage(WireReader r) {
  final kind = r.u8();
  final senderIncarnation = r.clen();
  final receiverIncarnation = r.clen();
  switch (kind) {
    case wireMsgKindValue:
      return WireValueMessage(decodeAssignment(r),
          senderIncarnation: senderIncarnation,
          receiverIncarnation: receiverIncarnation);
    case wireMsgKindRequest:
    case wireMsgKindAcknowledgement:
    case wireMsgKindGone:
      final pol = r.u8();
      if (pol != 0 && pol != 1) {
        throw WireFormatException('link message polarity not 0/1: $pol');
      }
      if (kind != wireMsgKindGone && pol != 1) {
        throw WireFormatException(
            'request/acknowledgement polarity must be 1 (reader), got $pol');
      }
      final agent = r.bytes();
      final incarnation = r.clen();
      final index = r.clen();
      return switch (kind) {
        wireMsgKindRequest => WireRequestMessage(
            agent: agent,
            incarnation: incarnation,
            index: index,
            senderIncarnation: senderIncarnation,
            receiverIncarnation: receiverIncarnation),
        wireMsgKindAcknowledgement => WireAckMessage(
            agent: agent,
            incarnation: incarnation,
            index: index,
            senderIncarnation: senderIncarnation,
            receiverIncarnation: receiverIncarnation),
        _ => WireGoneMessage(
            isReader: pol == 1,
            agent: agent,
            incarnation: incarnation,
            index: index,
            senderIncarnation: senderIncarnation,
            receiverIncarnation: receiverIncarnation),
      };
    default:
      throw WireFormatException('unknown message kind: $kind');
  }
}

/// The message [payload] with the incarnations of its opening rewritten where
/// given: its sender's to [sender], and its receiver's to [receiver], 0 for
/// none, as a value pending on a link is addressed again to another holder.
Uint8List messageWithIncarnations(Uint8List payload,
    {int? sender, int? receiver}) {
  final r = WireReader(payload);
  final kind = r.u8();
  final wasSender = r.clen();
  final wasReceiver = r.clen();
  return _messageOpening(
      kind, sender ?? wasSender, receiver ?? wasReceiver, payload, r.offset);
}

/// The message [payload] of code-format version 4, which names no incarnation
/// of its receiver, as one of this version, addressed to none: what an agent
/// saved before version 5 holds unsent or pending.
Uint8List messageOfFormat4(Uint8List payload) {
  final r = WireReader(payload);
  final kind = r.u8();
  final sender = r.clen();
  return _messageOpening(kind, sender, 0, payload, r.offset);
}

Uint8List _messageOpening(
    int kind, int sender, int receiver, Uint8List payload, int rest) {
  final w = WireWriter()
    ..u8(kind)
    ..clen(sender)
    ..clen(receiver);
  return (BytesBuilder(copy: false)
        ..add(w.toBytes())
        ..add(Uint8List.sublistView(payload, rest)))
      .toBytes();
}

Uint8List encodeMessageToBytes(WireMessage m) {
  final w = WireWriter();
  encodeMessage(w, m);
  return w.toBytes();
}

WireMessage decodeMessageFromBytes(Uint8List b) {
  final r = WireReader(b);
  final m = decodeMessage(r);
  r.expectEnd();
  return m;
}

// ============================================================================
// Helpers
// ============================================================================

int _f64Bits(double v) =>
    (ByteData(8)..setFloat64(0, v, Endian.big)).getInt64(0, Endian.big);

/// Whether [a] and [b] are the same bytes.
bool bytesEqual(List<int> a, List<int> b) {
  if (a.length != b.length) return false;
  for (var i = 0; i < a.length; i++) {
    if (a[i] != b[i]) return false;
  }
  return true;
}

bool _listEqual(List<Object?> a, List<Object?> b) {
  if (a.length != b.length) return false;
  for (var i = 0; i < a.length; i++) {
    if (a[i] != b[i]) return false;
  }
  return true;
}
