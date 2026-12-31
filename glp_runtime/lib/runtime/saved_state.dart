/// The bytes of an agent's saved state: the codec the runtime writes its local
/// state with when its application goes to the background, and reads it back
/// with at restart (IGLP d70ec2e, Definition "Restart", madglp-spec.tex;
/// Implementation Notes,
/// "Persistence": "In the meantime the runtime keeps it by a store the host
/// gives it, beside the layer's queue").
///
/// The heap is no array (IGLP app:in-heap, Variable pairs): a cell is reached
/// from a goal, a suspension, a table or another cell.  So the state is
/// written from its roots --- the goals, the tables, the records --- and every
/// cell they reach is written once, named by its serial number
/// ([HeapCell.id], unique for the run), as are the suspension records the
/// cells share, the module constants and the mutual references.  Read back,
/// each cell is made again under its serial number with its tag, its pointer,
/// its paired reader and its suspension list in order, so the restarted agent
/// holds the same graph, and its next reduction, activation and Send are the
/// ones it would have made.
///
/// The format: the magic `GLPS`, a version byte, the header (the program's
/// identity, the agent's name and key), then four tables --- module
/// constants, suspension records, mutual references, cells --- and the roots,
/// each section written by its owner in a fixed order and read back in it.
/// Integers are unsigned or zigzag LEB128; a string is UTF-8 behind its byte
/// count.  Terms are written iteratively, so a list of any length is written
/// and read in constant Dart stack depth.
library;

import 'dart:convert';
import 'dart:typed_data';

import 'package:glp_runtime/wire/artefact.dart' show Artefact;

import 'heap_fcp.dart';
import 'machine_state.dart';
import 'suspension.dart';
import 'terms.dart';

/// The saved state is not one this reader can read: corrupt, truncated, or
/// of another format version.  At a restart such a state is lost, reported,
/// and the agent starts afresh under the key pair the store keeps (IGLP
/// db0a117, Implementation Notes, "Persistence", Failure: "If the runtime
/// cannot read or cannot restore the saved state, as one written under an
/// earlier format of the store, ..., the state is lost").
class SavedStateFormatException implements Exception {
  final String message;
  SavedStateFormatException(this.message);
  @override
  String toString() => 'SavedStateFormatException: $message';
}

/// The four magic bytes, `GLPS`, and the format version.  Version 2
/// (2026-11-02) writes a global name in the place of a variable, a
/// [GlobalNameTerm] in a held assignment's value, under a term tag of its own;
/// version 1 wrote it as the structure `'_w'(p, i)`, which no longer stands
/// for a name, so a version-1 state is not read.  Version 3 (2026-11-05)
/// numbers the outgoing messages' kinds without the agent message that no
/// code constructed, and writes the reader a global_send goal watches once,
/// where version 2 wrote it twice (GLP #11 Cowork, Code_inbox 2026-11-03
/// 16:40 UTC, item 9); a version-2 state is not read.  Version 4
/// (2026-11-07) writes the nearby declarations after the places, each with its
/// stream's tail writer (GLP-Spec 210cee1, "Networking seam": nearby(U, S));
/// a version-3 state is not read.  Version 5 (2026-11-08) writes the
/// declarations made to the networking layer that stand after the nearby
/// declarations, so that a restart makes each to the new layer again (IGLP
/// 0c77e47, Implementation Notes, "Persistence"); a version-4 state is not
/// read.  Version 6 (2026-11-08) writes the reachable declaration after the
/// nearby declarations, with its stream's tail writer (GLP-Spec cb9df43,
/// "Networking seam": reachable(S)); a version-5 state is not read.  Version
/// 7 (2026-11-10) writes each global name with its incarnation, `_w(p, e, i)`, the
/// agent's incarnation and its known incarnations, the incarnation each link end records of the
/// agent at its other end, the serializer's appended cold calls as (sender,
/// incarnation, serial), and the ends retired (IGLP db0a117, Definitions "Incarnation",
/// "Global Variable Name" and "madGLP Local State"; Persistence, "What is
/// saved"); a version-6 state is not read.  Version 8 (2026-11-10) writes the
/// public-address and network declarations after the reachable declaration,
/// each with its stream's tail writer, and among the standing declarations
/// (the GLP paper f265fec, "Networking seam": public_address(S) and
/// network(S); IGLP 07a2b00, "Persistence", What is saved: "the nearby,
/// reachable, public-address and network declarations"); a version-7 state is
/// not read.  Version 9 (2026-12-26) writes, with each stream of the seam, the
/// agents it was given and that were not taken off it since
/// ([PlaceStreams.present]; audit issue 339); a version-8 state is read, with
/// none.  Version 10 (2026-12-29) writes, with each goal waiting on a timer,
/// the deadline of its wait on the machine's clock, or none where the timer
/// had fired and its firing was not yet applied, so that a restart sets the
/// timer again (audit issue 287; [GlpRuntime.rearmRestoredWaits]); a state of
/// version 8 or 9 is read, and each wait in it is due at the restart, since
/// its deadline was not kept.  Version 11 (2026-12-29) holds messages of
/// code-format version 5, which name the incarnation of the receiver they are
/// addressed to, and with each requester recorded for a link the incarnation
/// its request carried (IGLP 0e14c4a, "madGLP Local States and Transitions"); a
/// message of a state before it is read as addressed to none.  In a state of version 11
/// the reachable stream was given `lost(K)` for each declared peer without a
/// session; a restart from an earlier one gives it them
/// ([MadContext.takeOffPresent]; audit issue 305).  Version 12 (2026-12-29) writes the recorded
/// holders of each link with its goal or its pending value, each reader end
/// that is held, with the assignment retained for it, and each report not yet
/// answered with what it is of (IGLP, Definition "madGLP Local State", H_p);
/// a state of version 8 to 11 is read, its recorded requesters as holders.  A
/// state of an earlier version is
/// lost at the restart, and the agent starts afresh (IGLP db0a117,
/// "Persistence", Failure; [SavedStateFormatException]).
const List<int> savedStateMagic = [0x47, 0x4C, 0x50, 0x53];
const int savedStateVersion = 12;

/// The earliest format version still read.
const int earliestSavedStateVersion = 8;

// Term tags.
const int _tVar = 0;
const int _tConst = 1;
const int _tStruct = 2;
const int _tMutualRef = 3;
const int _tModule = 4;
const int _tGlobalName = 5;

// Constant tags.
const int _cNil = 0;
const int _cInt = 1;
const int _cFloat = 2;
const int _cString = 3;
const int _cBool = 4;
const int _cNull = 5;
const int _cBytes = 6;

// Cell content tags.
const int _kNull = 0;
const int _kPointer = 1;
const int _kWriter = 2;
const int _kTerm = 3;

/// Bytes written in sequence, into one buffer that doubles when it is full.
/// Until 2026-12-31 they went into a [BytesBuilder] that does not copy, which
/// makes a list for each byte added: it took most of the time of a save.
class _Out {
  Uint8List _b = Uint8List(256);
  int _n = 0;

  void _room(int more) {
    final needed = _n + more;
    if (needed <= _b.length) return;
    var size = _b.length * 2;
    while (size < needed) {
      size *= 2;
    }
    _b = Uint8List(size)..setRange(0, _n, _b);
  }

  void u8(int v) {
    if (_n == _b.length) _room(1);
    _b[_n++] = v;
  }

  /// Unsigned LEB128.
  void uint(int v) {
    if (v < 0) throw ArgumentError('uint of a negative number: $v');
    _room(9);
    while (v >= 0x80) {
      _b[_n++] = (v & 0x7F) | 0x80;
      v >>= 7;
    }
    _b[_n++] = v;
  }

  /// Zigzag LEB128, of every 64-bit integer: the zigzag of an integer of
  /// magnitude 2^62 or more has its top bit set, so its seven-bit groups are
  /// taken with the unsigned shift.
  void sint(int v) {
    _room(10);
    var z = (v << 1) ^ (v >> 63);
    while ((z & ~0x7F) != 0) {
      _b[_n++] = (z & 0x7F) | 0x80;
      z >>>= 7;
    }
    _b[_n++] = z;
  }

  void f64(double v) {
    _room(8);
    ByteData.sublistView(_b).setFloat64(_n, v, Endian.little);
    _n += 8;
  }

  void bytes(List<int> raw) {
    uint(raw.length);
    _room(raw.length);
    _b.setRange(_n, _n + raw.length, raw);
    _n += raw.length;
  }

  /// The UTF-8 bytes of [s], preceded by their number.
  void str(String s) {
    final n = s.length;
    if (n < 0x80) {
      // Characters of one byte each, the most common case, are written at
      // once; the number of bytes is one byte.
      _room(n + 1);
      final at = _n + 1;
      var i = 0;
      while (i < n) {
        final c = s.codeUnitAt(i);
        if (c >= 0x80) break;
        _b[at + i++] = c;
      }
      if (i == n) {
        _b[_n] = n;
        _n = at + n;
        return;
      }
    }
    bytes(utf8.encode(s));
  }

  /// The bytes written; the buffer is given away, and this is empty.
  Uint8List take() {
    final out = Uint8List.sublistView(_b, 0, _n);
    _b = Uint8List(256);
    _n = 0;
    return out;
  }
}

/// Takes what is written and keeps none of it: the output of a scan, which
/// reads which cells the state reaches and saves nothing ([StateWriter.scan]).
class _NoOut extends _Out {
  @override
  void u8(int v) {}
  @override
  void uint(int v) {}
  @override
  void sint(int v) {}
  @override
  void f64(double v) {}
  @override
  void bytes(List<int> raw) {}
  @override
  void str(String s) {}
}

/// Bytes read in sequence.
class _In {
  final Uint8List _d;
  int _o = 0;
  _In(this._d);

  bool get atEnd => _o >= _d.length;

  void _need(int n) {
    if (_o + n > _d.length) {
      throw SavedStateFormatException('the saved state ends early');
    }
  }

  int u8() {
    _need(1);
    return _d[_o++];
  }

  int uint() {
    var v = 0;
    var shift = 0;
    while (true) {
      final b = u8();
      v |= (b & 0x7F) << shift;
      if (b < 0x80) return v;
      shift += 7;
      if (shift > 63) {
        throw SavedStateFormatException('an integer runs past 64 bits');
      }
    }
  }

  int sint() {
    final z = uint();
    return (z >>> 1) ^ -(z & 1);
  }

  double f64() {
    _need(8);
    final v = ByteData.sublistView(_d, _o, _o + 8).getFloat64(0, Endian.little);
    _o += 8;
    return v;
  }

  Uint8List bytes() {
    final n = uint();
    _need(n);
    final out = Uint8List.fromList(Uint8List.sublistView(_d, _o, _o + n));
    _o += n;
    return out;
  }

  String str() => utf8.decode(bytes());
}

/// Writes an agent's state.  Its owners write their parts in a fixed order
/// through the methods below ([u8] to [goalRef]), the roots; [finish] then
/// writes every cell, record, module constant and mutual reference those parts
/// reached, and returns the bytes.
class StateWriter {
  final _Out _roots;
  final _Out _cells;

  final Uint8List programIdentity;
  final String agentName;
  final Uint8List agentKey;

  /// The module constant of the agent's own program, written as a reference:
  /// at restart the program is compiled again, and its constant is the one the
  /// restarted engine holds, its compiled identity checked against this one's.
  final ModuleTerm? appModule;

  /// Cells reached and not yet written, and those reached at all.
  final List<HeapCell> _pending = [];
  final Set<HeapCell> _reached = {};

  final Map<SuspensionRecord, int> _records = Map.identity();
  final Map<ModuleTerm, int> _modules = Map.identity();
  final Map<MutualRefTerm, int> _mutualRefs = Map.identity();

  StateWriter({
    required this.programIdentity,
    required this.agentName,
    required this.agentKey,
    this.appModule,
  })  : _roots = _Out(),
        _cells = _Out(),
        _sought = null,
        _occurred = null,
        exceptGoal = null;

  /// A writer that saves nothing and records which cells of [sought] the
  /// state reaches by an occurrence ([occurrences]): every cell a root or a
  /// term names, a cell a bound writer's chain or value reaches, and none
  /// reached by pairing alone --- a writer's paired reader, an unbound
  /// writer's pointer to it, and an unbound reader's pointer to its writer.
  /// `widowed_writer/1 and widowed_reader/1` asks it whether a variable's pair
  /// occurs in the agent's state ([GlpRuntime.cellOccurs]); [exceptGoal], the
  /// goal being reduced, is left out of the scan ("the goal being reduced not
  /// counted", the GLP paper f577e20, appendix-guards.tex, the guard table).
  StateWriter.scan(Set<HeapCell> sought, {this.exceptGoal})
      : _roots = _NoOut(),
        _cells = _NoOut(),
        programIdentity = Uint8List(0),
        agentName = '',
        agentKey = Uint8List(0),
        appModule = null,
        _sought = sought,
        _occurred = <HeapCell>{};

  /// The cells a scan looks for, or null in a writer that saves a state.
  final Set<HeapCell>? _sought;

  final Set<HeapCell>? _occurred;

  /// The goal a scan leaves out, or null.
  final int? exceptGoal;

  /// The cells looked for that the roots written reach by an occurrence, in a
  /// writer made by [StateWriter.scan]: every cell they reach is visited, as
  /// [finish] visits it, and nothing is saved.
  Set<HeapCell> occurrences() {
    final occurred = _occurred;
    if (occurred == null) {
      throw StateError('occurrences of a writer that saves a state');
    }
    while (_pending.isNotEmpty) {
      _cell(_pending.removeLast());
    }
    return occurred;
  }

  /// The cell a wait watches: written as [cell] writes it, and in a scan
  /// neither an occurrence nor a way to one, the wait being no goal and no
  /// link end.  Bound since, it leads to its value, which would then occur in
  /// a wait that nothing else holds.
  void watchedCell(HeapCell c) {
    if (_occurred == null) _cellRef(_roots, c, pairing: true);
  }

  void u8(int v) => _roots.u8(v);
  void uint(int v) => _roots.uint(v);
  void sint(int v) => _roots.sint(v);
  void boolean(bool v) => _roots.u8(v ? 1 : 0);
  void str(String s) => _roots.str(s);
  void optStr(String? s) {
    boolean(s != null);
    if (s != null) str(s);
  }

  void bytes(List<int> raw) => _roots.bytes(raw);

  /// A cell, by its serial number; the cell is written in [finish].
  void cell(HeapCell c) => _cellRef(_roots, c);

  void optCell(HeapCell? c) {
    boolean(c != null);
    if (c != null) cell(c);
  }

  void optSint(int? v) {
    boolean(v != null);
    if (v != null) sint(v);
  }

  void term(Term t) => _term(_roots, t);

  void goalRef(GoalRef g) {
    _roots.uint(g.id);
    _roots.uint(g.pc);
  }

  /// A module constant, or none.
  void module(ModuleTerm? m) {
    boolean(m != null);
    if (m != null) _roots.uint(_moduleIndex(m));
  }

  void _cellRef(_Out o, HeapCell c, {bool pairing = false}) {
    o.uint(c.id);
    if (!pairing && _sought != null && _sought.contains(c)) _occurred!.add(c);
    if (_reached.add(c)) _pending.add(c);
  }

  int _moduleIndex(ModuleTerm m) =>
      _modules.putIfAbsent(m, () => _modules.length);

  int _recordIndex(SuspensionRecord r) =>
      _records.putIfAbsent(r, () => _records.length);

  int _mutualRefIndex(MutualRefTerm m) {
    final known = _mutualRefs[m];
    if (known != null) return known;
    final i = _mutualRefs.length;
    _mutualRefs[m] = i;
    // Its tail writer is a cell like any other.
    if (_reached.add(m.currentWriterAddr)) _pending.add(m.currentWriterAddr);
    return i;
  }

  void _term(_Out o, Term t) {
    final stack = <Term>[t];
    while (stack.isNotEmpty) {
      final x = stack.removeLast();
      if (x is StructTerm) {
        o.u8(_tStruct);
        o.str(x.functor);
        o.uint(x.args.length);
        for (var i = x.args.length - 1; i >= 0; i--) {
          stack.add(x.args[i]);
        }
      } else if (x is VarRef) {
        o.u8(_tVar);
        _cellRef(o, x.addr);
      } else if (x is ConstTerm) {
        o.u8(_tConst);
        _const(o, x.value);
      } else if (x is MutualRefTerm) {
        o.u8(_tMutualRef);
        o.uint(_mutualRefIndex(x));
      } else if (x is ModuleTerm) {
        o.u8(_tModule);
        o.uint(_moduleIndex(x));
      } else if (x is GlobalNameTerm) {
        o.u8(_tGlobalName);
        o.u8(x.isReader ? 1 : 0);
        o.str(x.agent);
        o.uint(x.incarnation);
        o.uint(x.index);
      } else {
        throw StateError('a term of kind ${x.runtimeType} has no saved form');
      }
    }
  }

  static void _const(_Out o, Object? v) {
    if (v is Nil) {
      o.u8(_cNil);
    } else if (v is int) {
      o.u8(_cInt);
      o.sint(v);
    } else if (v is double) {
      o.u8(_cFloat);
      o.f64(v);
    } else if (v is String) {
      o.u8(_cString);
      o.str(v);
    } else if (v is bool) {
      o.u8(_cBool);
      o.u8(v ? 1 : 0);
    } else if (v == null) {
      o.u8(_cNull);
    } else if (v is Uint8List) {
      o.u8(_cBytes);
      o.bytes(v);
    } else {
      throw StateError('a constant of kind ${v.runtimeType} has no saved form');
    }
  }

  /// Whether [writer] is unbound and paired with [reader]: it points at
  /// [reader], or holds it with the goals suspended on it.
  static bool _unboundWriterOf(HeapCell writer, HeapCell reader) {
    final content = writer.content;
    if (content is Pointer) return identical(content.targetAddr, reader);
    if (content is WriterContent) return identical(content.readerAddr, reader);
    return false;
  }

  void _cell(HeapCell c) {
    final o = _cells;
    o.uint(c.id);
    o.u8(c.tag.index);
    final paired = c.pairedReader;
    if (paired == null) {
      o.u8(0);
    } else {
      o.u8(1);
      _cellRef(o, paired, pairing: true);
    }
    final content = c.content;
    if (content == null) {
      o.u8(_kNull);
    } else if (content is Pointer) {
      o.u8(_kPointer);
      // An unbound writer points to its paired reader, and an unbound reader
      // to its writer, which points back at it or, with goals suspended on
      // it, holds it in its [WriterContent]: a pairing, and no occurrence of
      // the other.
      final target = content.targetAddr;
      final pairing = (c.tag == CellTag.WrtTag && identical(target, c.pairedReader)) ||
          (c.tag == CellTag.RoTag &&
              target.tag == CellTag.WrtTag &&
              identical(target.pairedReader, c) &&
              _unboundWriterOf(target, c));
      _cellRef(o, target, pairing: pairing);
    } else if (content is WriterContent) {
      o.u8(_kWriter);
      _cellRef(o, content.readerAddr, pairing: true);
      // The suspension list, head first, each node naming its shared record.
      final nodes = <int>[];
      for (var n = content.suspensions; n != null; n = n.next) {
        nodes.add(_recordIndex(n.record));
      }
      o.uint(nodes.length);
      for (final i in nodes) {
        o.uint(i);
      }
    } else if (content is Term) {
      o.u8(_kTerm);
      _term(o, content);
    } else {
      throw StateError('cell ${c.id} holds ${content.runtimeType}, which has '
          'no saved form');
    }
  }

  /// Write every cell the roots reached, and the tables; return the bytes.
  Uint8List finish() {
    var cellCount = 0;
    while (_pending.isNotEmpty) {
      _cell(_pending.removeLast());
      cellCount++;
    }
    final out = _Out();
    for (final b in savedStateMagic) {
      out.u8(b);
    }
    out.u8(savedStateVersion);
    out.bytes(programIdentity);
    out.str(agentName);
    out.bytes(agentKey);

    // Module constants: the agent's own program by its compiled identity, any
    // other by its artefact's bytes and name.  Until 2026-12-31 the agent's own
    // was written whole, though the store keeps it apart from the state: for
    // the Childhood app 500 of 590 KB, whose encoding took nearly all the time
    // of a save.
    final modules = _modules.keys.toList();
    out.uint(modules.length);
    for (final m in modules) {
      if (identical(m, appModule)) {
        out.u8(2);
        out.bytes((m.artefact as Artefact).compiledIdentity);
      } else {
        if (m.hasDeclaredTypes || m.directory != null) {
          throw StateError('module ${m.name} was compiled by the engine and is '
              'not the agent\'s program; its declared types have no saved form');
        }
        out.u8(0);
        out.bytes(_artefactBytes(m));
        out.str(m.name);
      }
    }

    // Suspension records: the goal, or none where disarmed, and the PC.
    final records = _records.keys.toList();
    out.uint(records.length);
    for (final r in records) {
      final g = r.goalId;
      out.uint(g == null ? 0 : g + 1);
      out.uint(r.resumePC);
    }

    // Mutual references: their own id and their tail writer.
    final refs = _mutualRefs.keys.toList();
    out.uint(refs.length);
    for (final m in refs) {
      out.uint(m.id);
      out.uint(m.currentWriterAddr.id);
    }

    out.uint(cellCount);
    final cells = _cells.take();
    out.uint(cells.length);
    final head = out.take();
    final roots = _roots.take();
    final all = BytesBuilder(copy: false)
      ..add(head)
      ..add(cells)
      ..add(roots);
    return all.takeBytes();
  }

  static Uint8List _artefactBytes(ModuleTerm m) =>
      (m.artefact as Artefact).toBytes();
}

/// Reads an agent's state back: the header first ([programIdentity],
/// [agentName], [agentKey]); then, once [readTables] has made the cells, the
/// roots, in the order they were written, through the methods below.
class StateReader {
  final _In _in;

  /// The format version the state was written under.
  late final int version;

  late final Uint8List programIdentity;
  late final String agentName;
  late final Uint8List agentKey;

  final Map<int, HeapCell> _cellsById = {};
  final Set<int> _defined = {};
  late final List<SuspensionRecord> _records;
  late final List<ModuleTerm> _modules;
  late final List<MutualRefTerm> _mutualRefs;

  /// Where the state is restored under another version of the program than
  /// the one it was saved under (IGLP 61f3283, Termination and Restart: "The
  /// local state is then restored under the new version"), the program
  /// counter in the new version's code of a goal [goalId] whose program
  /// counter in the code the state was saved under is [pc], applied to every
  /// goal and suspension record read; a disarmed record's [goalId] is null.
  /// Null where the state is restored under the code it was saved under.
  final int Function(int? goalId, int pc)? programCounter;

  StateReader(Uint8List bytes, {this.programCounter}) : _in = _In(bytes) {
    for (final b in savedStateMagic) {
      if (_in.u8() != b) {
        throw SavedStateFormatException('no saved agent state (bad magic)');
      }
    }
    version = _in.u8();
    if (version < earliestSavedStateVersion || version > savedStateVersion) {
      throw SavedStateFormatException('saved state version $version; this '
          'runtime reads $earliestSavedStateVersion to $savedStateVersion');
    }
    programIdentity = _in.bytes();
    agentName = _in.str();
    agentKey = _in.bytes();
  }

  /// Read the tables and make every cell.  [appModule] is the restarted
  /// engine's module constant of the agent's program, which stands for the
  /// saved one; any other module constant is made again from its artefact's
  /// bytes.  Throws where the saved program's compiled identity is not
  /// [savedAppModule]'s, which is [appModule]'s unless the state is restored
  /// under a new version of the program ([programCounter]): then it is the
  /// identity of the version the state was saved under, and [appModule], the
  /// new version's, stands for it (IGLP 61f3283, Termination and Restart).
  void readTables(
      {required ModuleTerm? appModule, Uint8List? savedAppModule}) {
    final moduleCount = _in.uint();
    _modules = [];
    for (var i = 0; i < moduleCount; i++) {
      // 0: a module; 2: the agent's own program, by its compiled identity; 1:
      // that program whole, as it was written until 2026-12-31 ([finish]).
      final kind = _in.u8();
      if (kind > 2) {
        throw SavedStateFormatException('a module constant of kind $kind');
      }
      final bytes = _in.bytes();
      if (kind != 0) {
        if (appModule == null) {
          throw StateError('the saved state holds the agent\'s program as a '
              'value, and the restarted engine has none');
        }
        if (!_equal(
            kind == 2 ? bytes : Artefact.compiledIdentityOf(bytes),
            savedAppModule ??
                (appModule.artefact as Artefact).compiledIdentity)) {
          throw StateError('the saved state holds another compilation of the '
              'agent\'s program than the restarted engine compiled');
        }
        _modules.add(appModule);
      } else {
        final artefact = Artefact.fromBytes(bytes);
        _modules.add(ModuleTerm(artefact, name: _in.str()));
      }
    }

    final recordCount = _in.uint();
    _records = [];
    for (var i = 0; i < recordCount; i++) {
      final g = _in.uint();
      final goal = g == 0 ? null : g - 1;
      final pc = _in.uint();
      _records.add(SuspensionRecord(goal, _pc(goal, pc)));
    }

    final refCount = _in.uint();
    _mutualRefs = [];
    for (var i = 0; i < refCount; i++) {
      final id = _in.uint();
      final writer = _cellOf(_in.uint());
      _mutualRefs.add(MutualRefTerm.restored(writer, id));
    }

    final cellCount = _in.uint();
    final cellsLength = _in.uint();
    final cellsEnd = _in._o + cellsLength;
    for (var i = 0; i < cellCount; i++) {
      _readCell();
    }
    if (_in._o != cellsEnd) {
      throw SavedStateFormatException('the cell table is not its stated length');
    }
    for (final id in _cellsById.keys) {
      if (!_defined.contains(id)) {
        throw SavedStateFormatException('cell $id is referred to and not saved');
      }
    }
  }

  HeapCell _cellOf(int id) =>
      _cellsById.putIfAbsent(id, () => HeapCell(null, CellTag.WrtTag, id));

  void _readCell() {
    final c = _cellOf(_in.uint());
    if (!_defined.add(c.id)) {
      throw SavedStateFormatException('cell ${c.id} is saved twice');
    }
    final tag = _in.u8();
    if (tag >= CellTag.values.length) {
      throw SavedStateFormatException('cell ${c.id} has tag $tag');
    }
    c.tag = CellTag.values[tag];
    if (_in.u8() == 1) c.pairedReader = _cellOf(_in.uint());
    switch (_in.u8()) {
      case _kNull:
        c.content = null;
      case _kPointer:
        c.content = Pointer(_cellOf(_in.uint()));
      case _kWriter:
        final reader = _cellOf(_in.uint());
        final n = _in.uint();
        SuspensionListNode? head;
        SuspensionListNode? last;
        for (var i = 0; i < n; i++) {
          final node = SuspensionListNode(_record(_in.uint()));
          if (head == null) {
            head = node;
          } else {
            last!.next = node;
          }
          last = node;
        }
        c.content = WriterContent(reader, head);
      case _kTerm:
        c.content = _term();
      default:
        throw SavedStateFormatException('cell ${c.id} has a bad content tag');
    }
  }

  SuspensionRecord _record(int i) {
    if (i >= _records.length) {
      throw SavedStateFormatException('suspension record $i is not saved');
    }
    return _records[i];
  }

  Term _term() {
    final frames = <(String, int, List<Term>)>[];
    while (true) {
      final tag = _in.u8();
      Term done;
      switch (tag) {
        case _tStruct:
          final f = _in.str();
          final n = _in.uint();
          if (n > 0) {
            frames.add((f, n, <Term>[]));
            continue;
          }
          done = StructTerm(f, <Term>[]);
        case _tVar:
          done = VarRef(_cellOf(_in.uint()));
        case _tConst:
          done = ConstTerm(_const());
        case _tMutualRef:
          final i = _in.uint();
          if (i >= _mutualRefs.length) {
            throw SavedStateFormatException('mutual reference $i is not saved');
          }
          done = _mutualRefs[i];
        case _tModule:
          final i = _in.uint();
          if (i >= _modules.length) {
            throw SavedStateFormatException('module constant $i is not saved');
          }
          done = _modules[i];
        case _tGlobalName:
          done = GlobalNameTerm(
              isReader: _in.u8() == 1,
              agent: _in.str(),
              incarnation: _in.uint(),
              index: _in.uint());
        default:
          throw SavedStateFormatException('a term has the bad tag $tag');
      }
      while (true) {
        if (frames.isEmpty) return done;
        final (f, n, args) = frames.last;
        args.add(done);
        if (args.length < n) break;
        frames.removeLast();
        done = StructTerm(f, args);
      }
    }
  }

  Object? _const() {
    switch (_in.u8()) {
      case _cNil:
        return nil;
      case _cInt:
        return _in.sint();
      case _cFloat:
        return _in.f64();
      case _cString:
        return _in.str();
      case _cBool:
        return _in.u8() == 1;
      case _cNull:
        return null;
      case _cBytes:
        return _in.bytes();
      default:
        throw SavedStateFormatException('a constant has a bad tag');
    }
  }

  int u8() => _in.u8();
  int uint() => _in.uint();
  int sint() => _in.sint();
  int? optSint() => boolean() ? sint() : null;
  bool boolean() => _in.u8() == 1;
  String str() => _in.str();
  String? optStr() => boolean() ? str() : null;
  Uint8List bytes() => _in.bytes();
  HeapCell cell() => _cellOf(_in.uint());
  HeapCell? optCell() => boolean() ? cell() : null;
  Term term() => _term();
  GoalRef goalRef() {
    final id = _in.uint();
    return GoalRef(id, _pc(id, _in.uint()));
  }

  int _pc(int? goal, int pc) {
    final map = programCounter;
    return map == null ? pc : map(goal, pc);
  }

  ModuleTerm? module() {
    if (!boolean()) return null;
    final i = _in.uint();
    if (i >= _modules.length) {
      throw SavedStateFormatException('module constant $i is not saved');
    }
    return _modules[i];
  }

  /// Every root has been read.
  void expectEnd() {
    if (!_in.atEnd) {
      throw SavedStateFormatException(
          'the saved state has ${_in._d.length - _in._o} bytes past its roots');
    }
  }

  static bool _equal(List<int> a, List<int> b) {
    if (a.length != b.length) return false;
    for (var i = 0; i < a.length; i++) {
      if (a[i] != b[i]) return false;
    }
    return true;
  }
}
