part of 'runner.dart';

/// The choice of clause by a graph of tests.
///
/// IGLP's Implementation Notes, "Clause try", define the choice: the first
/// clause whose head matches with an empty suspension set and whose guards
/// hold is selected; a clause that meets a mismatch fails, whatever it
/// suspended on; and where no clause is selected the goal suspends on the
/// readers of the clauses that suspended, or fails where there are none.  A
/// [ClauseGraph] makes that choice for one procedure with each argument, and
/// each position of a term a head looks into, dereferenced and tested once for
/// all the clauses, as the FCP compiler's decision graph does (EShapiro2/FCP,
/// Savannah/Logix/system/ndg/phase1/decision_graph.cp).
///
/// The graph is made by the engine from the procedure's own instructions, so
/// the instruction format has nothing of it.  The instructions of each clause
/// are read back to its head's patterns and its guards ([_ClauseReader]).  A
/// node of the graph is a test and the clauses still in question; it is made
/// when a goal first comes to it ([_successor]), so the graph has the nodes
/// that goals came to and no other, and two ways to one state share its node.
///
/// What the graph does not express it leaves to the instructions:
///
/// - A clause with a guard that is no pure test (`wait`, `when_idle`, a
///   widowed guard), or whose head repeats a writer, is tested as far as its
///   head's patterns allow, and then its own instructions run, from its
///   `clause_try` ([_run]); the graph goes on after it where it is not
///   selected.
/// - A goal with an argument or a subterm of a form that no node expects, as an
///   unbound writer where the head has a writer, is tried by the instructions
///   from the first clause ([bail]).  No test of the graph changes the goal or
///   the heap, so this is always the choice the instructions make.
///
/// Patterns.  A head's argument or a position under it.
sealed class _Pattern {
  const _Pattern();
}

final class _VarPattern extends _Pattern {
  final int varIndex;
  final bool isReader;
  const _VarPattern(this.varIndex, this.isReader);
}

final class _VoidPattern extends _Pattern {
  const _VoidPattern();
}

/// An occurrence of a writer the head repeats, which its instructions match
/// against the others ([_matchRepeatedWriter]): no test of the graph fails it.
final class _RepeatedPattern extends _Pattern {
  const _RepeatedPattern();
}

final class _ConstPattern extends _Pattern {
  final Object? value;
  final ConstTerm term;
  _ConstPattern(this.value) : term = ConstTerm(value);
}

final class _StructPattern extends _Pattern {
  final String functor;
  final List<_Pattern> args;
  const _StructPattern(this.functor, this.args);
}

/// A position of the goal: argument [index] of the goal where [parent] is -1,
/// and else of the structure at the position [parent].  Its number [id]
/// indexes [ChoiceRegisters.values].
final class _Position {
  final int id;
  final int parent;
  final int index;
  _Position(this.id, this.parent, this.index);
}

/// A guard's operand: a position's term, a constant, or a structure of them.
/// [unknown] stands for a clause variable under a reader the clause suspends
/// on, which may be any term.
final class _Operand {
  static const int position = 0, constant = 1, structure = 2, unknown = 3;
  final int kind;
  final _Position? at;
  final ConstTerm? term;
  final String functor;
  final List<_Operand> args;
  final String key;
  _Operand.ofPosition(_Position this.at)
      : kind = position,
        term = null,
        functor = '',
        args = const [],
        key = 'p${at.id}';
  _Operand.ofConstant(ConstTerm this.term)
      : kind = constant,
        at = null,
        functor = '',
        args = const [],
        key = 'c${term.value.runtimeType}:${term.value.toString().length}:${term.value}';
  _Operand.ofStructure(this.functor, this.args)
      : kind = structure,
        at = null,
        term = null,
        key = 's${functor.length}:$functor(${args.map((a) => a.key).join(',')})';
  _Operand.ofUnknown()
      : kind = unknown,
        at = null,
        term = null,
        functor = '',
        args = const [],
        key = '?';

  bool get hasUnknown => kind == unknown || args.any((a) => a.hasUnknown);
  bool get hasStructure => kind == structure;

  void positions(void Function(_Position) f) {
    final p = at;
    if (p != null) f(p);
    for (final a in args) {
      a.positions(f);
    }
  }

  /// This operand where the positions [skipped] says so are unknown.
  _Operand withUnknown(bool Function(_Position) skipped) => switch (kind) {
        position => skipped(at!) ? _Operand.ofUnknown() : this,
        structure => _Operand.ofStructure(
            functor, [for (final a in args) a.withUnknown(skipped)]),
        _ => this,
      };
}

/// A guard of a clause as a test of the graph.  Guards with one [key] are
/// decided by one node, and each reads its own answer off the node's outcome
/// ([_answer]).
final class _GuardTest {
  static const int compare = 0, type = 1, ground = 2, noReaders = 3, equal = 4,
      call = 5, otherwise = 6;
  final int kind;
  final String name;
  final List<_Operand> operands;
  final String key;
  _GuardTest(this.kind, this.name, this.operands)
      : key = '$kind${kind == call ? name : ''}'
            '(${operands.map((o) => o.key).join(',')})';
}

/// The answer of a guard, or of a head's pattern, for one clause.
enum _Answer { holds, fails, suspends }

/// One clause as the graph sees it.
final class _GraphClause {
  final int number;

  /// The byte offset of its `clause_try`, and of the instruction after its
  /// `commit`.
  final int tryAt;
  final int bodyAt;
  final List<_Pattern> head;
  final List<_GuardTest> guards;

  /// Whether its own instructions decide it once its patterns do not fail.
  final bool runs;

  /// The place of each position of its head in the order of its instructions.
  final Map<int, int> places;

  /// The place among its guards of each that suspended, by the guard's slot.
  final Map<int, int> guardPlaces = {};
  _GraphClause(this.number, this.tryAt, this.bodyAt, this.head, this.guards,
      this.places, this.runs);
}

/// A pattern to be tested at a position.
final class _HeadTest {
  final _Position at;
  final _Pattern pattern;
  const _HeadTest(this.at, this.pattern);
}

/// A clause still in question at a node: the tests it has left, the positions
/// where its head gives an unbound writer of the goal a term ([written]), and
/// what it suspends on ([waits]: a position's reader as the position's number,
/// and a guard's readers as -1 less the guard's slot), in the order in which its
/// instructions suspend.
final class _Live {
  final _GraphClause clause;
  final List<_HeadTest> head;
  final List<_GuardTest> guards;
  final List<int> written;
  final List<int> waits;
  _Live(this.clause, this.head, this.guards, this.written, this.waits);

  /// [waits] with the reader of the head's position [at] among them.
  List<int> waitsAt(int at) {
    final place = clause.places[at]!;
    var i = 0;
    while (i < waits.length && waits[i] >= 0 && clause.places[waits[i]]! < place) {
      i++;
    }
    return [...waits.take(i), at, ...waits.skip(i)];
  }

  /// [among] with the readers of the guard at [place] among the clause's
  /// guards, left in [slot], among them.
  List<int> waitsOf(int slot, int place, List<int> among) {
    clause.guardPlaces[slot] = place;
    var i = 0;
    while (i < among.length &&
        (among[i] >= 0 || clause.guardPlaces[-1 - among[i]]! < place)) {
      i++;
    }
    return [...among.take(i), -1 - slot, ...among.skip(i)];
  }

  late final String key = '${clause.number}'
      ':${head.map((h) => h.at.id).join(',')}'
      ':${guards.map((g) => g.key).join('&')}'
      ':${written.join(',')}:${waits.join(',')}';
}

/// What the graph knows at a node: the clauses in question in their order, the
/// readers of the clauses before them that suspended, and whether some clause
/// before them suspended, or may have, its own instructions having run.
final class _State {
  final List<_Live> live;
  final List<int> waits;
  final bool suspended;
  final bool ran;
  _State(this.live, this.waits, this.suspended, this.ran);
  late final String key = '${live.map((l) => l.key).join(';')}'
      '|${waits.join(',')}|$suspended|$ran';
}

/// A step of the selected clause's head: a clause variable loaded, or a writer
/// of the goal assigned.
final class _HeadStep {
  static const int load = 0, cell = 1, assignConst = 2, assignStruct = 3,
      assignVar = 4, bindVar = 5;
  final int kind;

  /// The position it concerns ([_Position.id]).
  final int at;
  final int varIndex;
  final _ConstPattern? constant;
  final _StructPattern? struct;
  _HeadStep(this.kind, _Position at,
      {this.varIndex = -1, this.constant, this.struct})
      : at = at.id;
}

/// A node of the graph.
final class _Node {
  static const int select = 0, modes = 1, guard = 2, commit = 3, end = 4,
      run = 5, dynamicOtherwise = 6, bail = 7;
  final int kind;
  final _State? state;
  _Node(this.kind, this.state);

  // select: the position, the constants and structures its clauses test for,
  // and the successor for each outcome: a constant's or a structure's by its
  // place in the list, and then those of [_otherConst] and on.
  int id = -1;
  int parent = -1;
  int index = 0;
  List<Object?> constants = _noTerms;
  List<String> functors = _noNames;
  List<int> arities = _noNumbers;
  Map<Object?, int>? constantIndex;
  Map<String, List<int>>? functorIndex;
  bool testsConstants = false;
  late List<_Node?> constantNext;
  late List<_Node?> functorNext;

  // The successors of an outcome by its number: of a guard, and of a select
  // where the term is none of its constants and structures.
  List<_Node?> next = _noNodes;

  // modes: the positions whose variable patterns are tested, and what each
  // needs: an unbound writer of the goal ([wantsWriter]), or a term or a
  // reader, which a clause variable holds ([wantsTerm]) or none does
  // ([wantsNone]), or what no test decides ([wantsNothing]).
  static const int wantsNone = 0, wantsTerm = 1, wantsWriter = 2,
      wantsNothing = 3;
  List<int> modeIds = _noNumbers;
  List<int> modeParents = _noNumbers;
  List<int> modeIndexes = _noNumbers;
  List<int> modeWants = _noNumbers;

  // guard: the test, its slot, and its name for a call.
  _GuardTest? test;
  int slot = -1;

  // commit, run: the clause.  end, run: the readers to suspend on.
  _GraphClause? clause;
  List<_HeadStep> steps = _noSteps;
  List<int> waits = _noNumbers;

  // Every list of a node is of a fixed length, one class of list, which the
  // compiler then reads with no call.
  static final List<Object?> _noTerms = List.filled(0, null);
  static final List<String> _noNames = List.filled(0, '');
  static final List<int> _noNumbers = List.filled(0, 0);
  static final List<_Node?> _noNodes = List.filled(0, null);
  static final List<_HeadStep> _noSteps = List.of(const [], growable: false);
}

/// The registers of a choice, in the goal's [RunnerContext].
final class ChoiceRegisters {
  /// The term at each position of the graph a node came to, dereferenced
  /// there and nowhere after; an unbound reader or writer as the occurrence
  /// the goal holds.
  List<Object?> values = List<Object?>.filled(16, null);
  int _used = 0;

  /// The readers each guard suspended on, by the guard's slot.
  final List<CellSet> guardReaders = <CellSet>[];

  /// Set while an operand is evaluated: it has no value in any instance.
  bool undefined = false;

  /// Where the graph goes on after a clause whose instructions ran.
  _Node? _resume;

  bool get resumes => _resume != null;

  /// The goal goes on to another procedure.
  void leave() => _resume = null;

  void clear() {
    _resume = null;
    final v = values;
    for (var i = 0; i < _used; i++) {
      v[i] = null;
    }
    _used = 0;
  }

  CellSet _readersOf(int slot) {
    while (guardReaders.length <= slot) {
      guardReaders.add(CellSet());
    }
    return guardReaders[slot];
  }

  void _reserve(int positions) {
    if (values.length < positions) {
      values = List<Object?>.filled(2 * positions, null);
    }
    if (positions > _used) _used = positions;
  }
}

/// The operands of the instruction at a byte offset, as the byte loop has them
/// decoded ([ByteRunner.decodedOperandsAt]).
typedef DecodedAt = ({int op, int next, int a, int b, bool pol, Object? k})
    Function(int pc);

/// Reads a clause's instructions back to its patterns and guards.
class _ClauseReader {
  final ClauseGraph graph;
  final DecodedAt at;
  final int arity;
  int pc;
  _ClauseReader(this.graph, this.at, this.arity, this.pc);

  // Nested deeper than this, a clause is left to its instructions.
  static const int _depthLimit = 60;

  /// Pure guards decided by the engine's evaluator as they are
  /// ([_evaluateGuard]).
  static const Set<String> _called = {'@<'};
  static const Set<String> _types = {
    'integer', 'number', 'real', 'string', 'constant', 'compound', 'list',
    'module', 'is_mutual_ref', 'known',
  };

  /// The clause at [pc], its `clause_try`; null where the instructions of its
  /// head are none the compiler makes, and nothing is known of it.
  _GraphClause? read(int number, Set<int>? repeated) {
    final tryAt = pc;
    pc = at(pc).next;
    var runs = false;
    final head = List<_Pattern?>.filled(arity, null);
    for (var i = 0; i < arity; i++) {
      final ins = at(pc);
      switch (ins.op) {
        case Opcode.getVariable:
        case Opcode.getValue:
          if (ins.b != i) return null;
          head[i] = _VarPattern(ins.a, ins.pol);
          pc = ins.next;
        case Opcode.headConstant:
          if (ins.a != i || !_plain(ins.k)) return null;
          head[i] = _ConstPattern(ins.k);
          pc = ins.next;
        case Opcode.headNil:
          if (ins.a != i) return null;
          head[i] = _ConstPattern(nil);
          pc = ins.next;
        case Opcode.headStructure:
          if (ins.b != i) return null;
          pc = ins.next;
          final args = _elements(ins.a, 0);
          if (args == null) return null;
          head[i] = _StructPattern(ins.k as String, args);
        default:
          return null;
      }
    }
    final patterns = [for (final p in head) p!];

    // Each clause variable: the position of its writer among the head's.
    final writers = <int, _Position>{};
    final readers = <int>{};
    final places = <int, int>{};
    void walk(_Pattern p, _Position at) {
      places[at.id] = places.length;
      if (p is _VarPattern) {
        if (p.isReader) {
          if (!readers.add(p.varIndex)) runs = true;
        } else if (writers.containsKey(p.varIndex)) {
          runs = true;
        } else {
          writers[p.varIndex] = at;
        }
      } else if (p is _StructPattern) {
        for (var i = 0; i < p.args.length; i++) {
          walk(p.args[i], graph._position(at.id, i));
        }
      }
    }

    for (var i = 0; i < arity; i++) {
      walk(patterns[i], graph._position(-1, i));
    }
    if (repeated != null) {
      runs = true;
      _Pattern open(_Pattern p) => switch (p) {
            _VarPattern(isReader: false) when repeated.contains(p.varIndex) =>
              const _RepeatedPattern(),
            _StructPattern() =>
              _StructPattern(p.functor, [for (final a in p.args) open(a)]),
            _ => p,
          };
      for (var i = 0; i < arity; i++) {
        patterns[i] = open(patterns[i]);
      }
    }

    final guards = <_GuardTest>[];
    final slots = <int, _Operand>{};
    _Operand? variable(int v) {
      final w = writers[v];
      return w == null ? null : _Operand.ofPosition(w);
    }

    while (!runs) {
      final ins = at(pc);
      if (ins.op == Opcode.commit) {
        return _GraphClause(
            number, tryAt, ins.next, patterns, guards, places, false);
      }
      switch (ins.op) {
        case Opcode.otherwise:
          guards.add(_GuardTest(_GuardTest.otherwise, 'otherwise', const []));
          pc = ins.next;
        case Opcode.ground:
        case Opcode.known:
        case Opcode.noReaders:
          final v = variable(ins.a);
          if (v == null) {
            runs = true;
            break;
          }
          guards.add(switch (ins.op) {
            Opcode.ground => _GuardTest(_GuardTest.ground, 'ground', [v]),
            Opcode.known => _GuardTest(_GuardTest.type, 'known', [v]),
            _ => _GuardTest(_GuardTest.noReaders, 'no_readers', [v]),
          });
          pc = ins.next;
        case Opcode.groundEqual:
          final x = variable(ins.a), y = variable(ins.b);
          if (x == null || y == null) {
            runs = true;
            break;
          }
          guards.add(_GuardTest(_GuardTest.equal, '=?=', [x, y]));
          pc = ins.next;
        case Opcode.guard:
          final name = ins.k as String;
          final operands = <_Operand>[];
          for (var i = 0; i < ins.a; i++) {
            final o = slots[i];
            if (o != null) operands.add(o);
          }
          slots.clear();
          final test =
              operands.length == ins.a ? _guardTest(name, operands) : null;
          if (test == null) {
            runs = true;
            break;
          }
          guards.add(test);
          pc = ins.next;
        default:
          final slot = _operand(slots, variable);
          if (!slot) runs = true;
      }
    }
    return _GraphClause(
        number, tryAt, -1, patterns, const [], places, true);
  }

  static _GuardTest? _guardTest(String name, List<_Operand> operands) {
    final n = operands.length;
    if (n == 2) {
      if (_arithmeticComparisons.contains(name)) {
        return _GuardTest(_GuardTest.compare, name, operands);
      }
      if (name == '=?=' || name == '=?\\=') {
        return _GuardTest(_GuardTest.equal, name, operands);
      }
      if (_called.contains(name)) {
        return _GuardTest(_GuardTest.call, name, operands);
      }
      return null;
    }
    if (n != 1 || operands[0].kind != _Operand.position) return null;
    if (name == 'ground') return _GuardTest(_GuardTest.ground, name, operands);
    if (name == 'no_readers') {
      return _GuardTest(_GuardTest.noReaders, name, operands);
    }
    if (_types.contains(name)) return _GuardTest(_GuardTest.type, name, operands);
    return null;
  }

  static bool _plain(Object? k) => k is num || k is String || k is Nil;

  /// The [n] patterns of a structure's positions; null where the instructions
  /// are none the compiler makes for them.
  List<_Pattern>? _elements(int n, int depth) {
    if (depth > _depthLimit) return null;
    final args = <_Pattern>[];
    while (args.length < n) {
      final ins = at(pc);
      switch (ins.op) {
        case Opcode.unifyVariable:
          args.add(_VarPattern(ins.a, ins.pol));
          pc = ins.next;
        case Opcode.unifyVoid:
          for (var i = 0; i < ins.a; i++) {
            args.add(const _VoidPattern());
          }
          pc = ins.next;
        case Opcode.unifyConstant:
          if (!_plain(ins.k)) return null;
          args.add(_ConstPattern(ins.k));
          pc = ins.next;
        case Opcode.push:
          final register = ins.a;
          final open = at(ins.next);
          if (open.op != Opcode.unifyStructure) return null;
          pc = open.next;
          final inner = _elements(open.a, depth + 1);
          if (inner == null) return null;
          final pop = at(pc);
          if (pop.op != Opcode.pop || pop.a != register) return null;
          final place = at(pop.next);
          if (place.op != Opcode.unifyVariable ||
              place.a != register ||
              place.pol) {
            return null;
          }
          pc = place.next;
          args.add(_StructPattern(open.k as String, inner));
        default:
          return null;
      }
    }
    return args.length == n ? args : null;
  }

  /// Read a guard's operand into its slot; false where the instruction at [pc]
  /// begins none.
  bool _operand(Map<int, _Operand> slots, _Operand? Function(int) variable) {
    final ins = at(pc);
    switch (ins.op) {
      case Opcode.putVariable:
        final v = variable(ins.a);
        if (v == null || !ins.pol) return false;
        slots[ins.b] = v;
        pc = ins.next;
        return true;
      case Opcode.putBoundConst:
        if (!_plain(ins.k)) return false;
        slots[ins.a] = _Operand.ofConstant(ConstTerm(ins.k));
        pc = ins.next;
        return true;
      case Opcode.putBoundNil:
        slots[ins.a] = _Operand.ofConstant(ConstTerm(nil));
        pc = ins.next;
        return true;
      case Opcode.putStructure:
        final o = _built(variable, 0);
        if (o == null) return false;
        slots[ins.b] = o;
        return true;
      default:
        return false;
    }
  }

  _Operand? _built(_Operand? Function(int) variable, int depth) {
    if (depth > _depthLimit) return null;
    final open = at(pc);
    pc = open.next;
    final args = <_Operand>[];
    while (args.length < open.a) {
      final ins = at(pc);
      switch (ins.op) {
        case Opcode.unifyVariable:
        case Opcode.setVariable:
          final v = variable(ins.a);
          if (v == null || !ins.pol) return null;
          args.add(v);
          pc = ins.next;
        case Opcode.unifyConstant:
        case Opcode.setConstant:
          if (!_plain(ins.k)) return null;
          args.add(_Operand.ofConstant(ConstTerm(ins.k)));
          pc = ins.next;
        case Opcode.putStructure:
          final o = _built(variable, depth + 1);
          if (o == null) return null;
          args.add(o);
        default:
          return null;
      }
    }
    return _Operand.ofStructure(open.k as String, args);
  }
}

/// The graph of one procedure.
final class ClauseGraph {
  /// What [choose] returns where no clause is selected: the goal suspends on
  /// the readers in its suspension set, or fails where there are none
  /// ([undecided]); or the instructions make the choice ([bail]).
  static const int undecided = -1, bail = -2;

  /// Of a [select] node, the outcomes after its constants and structures, and
  /// of a guard node its own.
  static const int _otherConst = 0, _otherStruct = 1, _reader = 2, _writer = 3;
  static const int _less = 0, _equalTo = 1, _greater = 2, _unordered = 3,
      _undefinedValue = 4, _waiting = 5, _waitingUnknown = 6;
  static const int _integer = 0, _double = 1, _string = 2, _nil = 3,
      _constant = 4, _cell = 5, _compound = 6, _atomStruct = 7, _module = 8,
      _mutualRef = 9, _typeWaiting = 10;
  static const int _true = 0, _false = 1, _suspended = 2;

  /// A graph of more nodes than this makes no more: a goal that needs another
  /// is tried by the instructions.
  static const int _nodeLimit = 4000;

  final List<_Position> _positions = [];
  final Map<(int, int), _Position> _positionAt = {};
  final Map<String, int> _slots = {};
  final Map<String, _Node> _nodes = {};
  final _Node _bailNode = _Node(_Node.bail, null);
  late final _Node? _root;

  /// The graph of the procedure whose clauses' `clause_try` are at [tries]; it
  /// has no root, and is no graph ([usable]), where a clause cannot be read
  /// back or the procedure has nothing to choose by.
  ClauseGraph(DecodedAt at, int arity, List<int> tries,
      Set<int>? Function(int tryAt) repeatedWriters) {
    if (arity < 0) {
      _root = null;
      return;
    }
    final live = <_Live>[];
    for (final tryAt in tries) {
      final clause = _ClauseReader(this, at, arity, tryAt)
          .read(live.length, repeatedWriters(tryAt));
      if (clause == null) {
        _root = null;
        return;
      }
      final tests = <_HeadTest>[];
      for (var i = 0; i < arity; i++) {
        tests.add(_HeadTest(_position(-1, i), clause.head[i]));
      }
      live.add(_Live(clause, tests, clause.guards, const [], const []));
    }
    _root = live.every((l) => l.clause.runs)
        ? null
        : _nodeOf(_State(live, const [], false, false));
  }

  bool get usable => _root != null;

  _Position _position(int parent, int index) =>
      _positionAt[(parent, index)] ??= () {
        final p = _Position(_positions.length, parent, index);
        _positions.add(p);
        return p;
      }();

  // ===== Making the graph =====

  /// The node of [state], after what is known without a test is taken out of
  /// it: the clauses that have suspended, or that cannot be selected.
  _Node _nodeOf(_State state) {
    var s = state;
    while (true) {
      if (s.live.isEmpty) {
        return _made(_Node.end, s, (n) => n.waits = _fixed(s.waits));
      }
      final first = s.live.first;
      final clause = first.clause;
      if (first.head.isNotEmpty) return _headNode(s, first);
      if (clause.runs) {
        return _made(_Node.run, s, (n) {
          n.clause = clause;
          n.waits = _fixed(s.waits);
          n.next = List.filled(1, null);
        });
      }
      if (first.guards.isNotEmpty) {
        final guard = first.guards.first;
        if (guard.kind == _GuardTest.otherwise) {
          // It holds where every clause before failed.
          if (s.suspended) {
            s = _State(s.live.sublist(1), s.waits, s.suspended, s.ran);
            continue;
          }
          if (s.ran) {
            return _made(_Node.dynamicOtherwise, s, (n) => n.next = List.filled(2, null));
          }
          s = _State([_afterGuard(first, first.waits), ...s.live.skip(1)],
              s.waits, s.suspended, s.ran);
          continue;
        }
        final asked = _asked(first, guard);
        if (asked == null) {
          // Its instructions decide it: a guard over a variable the head
          // itself makes, or over one under a reader it suspends on, of a
          // form no node decides.
          final runs = _Live(
              _GraphClause(clause.number, clause.tryAt, -1, clause.head,
                  const [], clause.places, true),
              const [], const [], first.written, const []);
          s = _State([runs, ...s.live.skip(1)], s.waits, s.suspended, s.ran);
          continue;
        }
        if (identical(asked, _passed)) {
          s = _State([_afterGuard(first, first.waits), ...s.live.skip(1)],
              s.waits, s.suspended, s.ran);
          continue;
        }
        return _made(_Node.guard, s, (n) {
          n.test = asked;
          n.slot = _slots[asked.key] ??= _slots.length;
          n.next = List<_Node?>.filled(11, null);
        });
      }
      if (first.waits.isNotEmpty) {
        s = _State(
            s.live.sublist(1),
            [
              ...s.waits,
              for (final w in first.waits)
                if (!s.waits.contains(w)) w
            ],
            true,
            s.ran);
        continue;
      }
      return _made(_Node.commit, _State([first], const [], false, false), (n) {
        n.clause = clause;
        n.steps = _fixed(_stepsOf(first));
      });
    }
  }

  _Node _made(int kind, _State state, void Function(_Node) fill) {
    final key = '$kind#${state.key}';
    final known = _nodes[key];
    if (known != null) return known;
    if (_nodes.length >= _nodeLimit) return _bailNode;
    final node = _Node(kind, state);
    fill(node);
    _nodes[key] = node;
    return node;
  }

  static List<T> _fixed<T>(List<T> list) => List<T>.of(list, growable: false);

  static _Live _afterGuard(_Live l, List<int> waits) =>
      _Live(l.clause, l.head, l.guards.sublist(1), l.written, waits);

  static final _GuardTest _passed =
      _GuardTest(_GuardTest.otherwise, 'passed', const []);

  /// Whether [at] lies under a position [l] suspends on.
  bool _isSkipped(_Live l, _Position at) {
    for (var p = at.parent; p >= 0; p = _positions[p].parent) {
      if (l.waits.contains(p)) return true;
    }
    return false;
  }

  bool _isWritten(_Live l, _Position at) {
    for (var p = at.id; p >= 0; p = _positions[p].parent) {
      if (l.written.contains(p)) return true;
    }
    return false;
  }

  /// The test that decides [guard] for [l]: the guard, or, where one of its
  /// operands is unknown, what is left to ask of the other; [_passed] where
  /// nothing is, and null where a node decides it in no way.
  _GuardTest? _asked(_Live l, _GuardTest guard) {
    var made = false, unknown = false;
    for (final o in guard.operands) {
      o.positions((p) {
        if (_isWritten(l, p)) made = true;
        if (_isSkipped(l, p)) unknown = true;
      });
    }
    if (made) return null;
    if (!unknown) return guard;
    switch (guard.kind) {
      case _GuardTest.type:
      case _GuardTest.ground:
      case _GuardTest.noReaders:
        return _passed;
      case _GuardTest.compare:
        // It fails where an operand has no value in any instance, and else
        // waits.
        final operands = [
          for (final o in guard.operands) o.withUnknown((p) => _isSkipped(l, p))
        ];
        bool settled(_Operand o) =>
            o.kind == _Operand.unknown ||
            o.kind == _Operand.constant && o.term!.value is num;
        if (operands.every(settled)) return _passed;
        return _GuardTest(_GuardTest.compare, guard.name, operands);
      case _GuardTest.equal:
        final operands = [
          for (final o in guard.operands) o.withUnknown((p) => _isSkipped(l, p))
        ];
        bool settled(_Operand o) =>
            o.kind == _Operand.unknown || o.kind == _Operand.constant;
        if (operands.every(settled)) return _passed;
        // An unknown variable against a term of the goal.
        if (operands.any((o) => o.kind == _Operand.structure)) return null;
        return _GuardTest(_GuardTest.equal, guard.name, operands);
      default:
        return null;
    }
  }

  /// The node that tests the head of [first]: the position with a constant or
  /// a structure that the most clauses test, the first of them on a tie; and
  /// once none is left, the positions of its variables together.
  _Node _headNode(_State s, _Live first) {
    _HeadTest? best;
    var bestCount = 0;
    for (final t in first.head) {
      if (t.pattern is! _ConstPattern && t.pattern is! _StructPattern) continue;
      var count = 0;
      for (final l in s.live) {
        for (final u in l.head) {
          if (u.at.id == t.at.id &&
              (u.pattern is _ConstPattern || u.pattern is _StructPattern)) {
            count++;
          }
        }
      }
      if (count > bestCount) {
        best = t;
        bestCount = count;
      }
    }
    if (best != null) {
      final at = best.at;
      return _made(_Node.select, s, (n) {
        n.id = at.id;
        n.parent = at.parent;
        n.index = at.index;
        final constants = <Object?>[];
        final functors = <String>[];
        final arities = <int>[];
        for (final l in s.live) {
          for (final u in l.head) {
            if (u.at.id != at.id) continue;
            final p = u.pattern;
            if (p is _ConstPattern) {
              n.testsConstants = true;
              if (!constants.contains(p.value)) constants.add(p.value);
            } else if (p is _StructPattern) {
              var known = false;
              for (var i = 0; i < functors.length; i++) {
                if (functors[i] == p.functor && arities[i] == p.args.length) {
                  known = true;
                }
              }
              if (!known) {
                functors.add(p.functor);
                arities.add(p.args.length);
              }
            }
          }
        }
        n.constants = _fixed(constants);
        n.functors = _fixed(functors);
        n.arities = _fixed(arities);
        if (constants.length > 6) {
          n.constantIndex = {
            for (var i = 0; i < constants.length; i++) constants[i]: i
          };
        }
        if (functors.length > 4) {
          final byName = <String, List<int>>{};
          for (var i = 0; i < functors.length; i++) {
            (byName[functors[i]] ??= []).add(i);
          }
          n.functorIndex = byName;
        }
        n.constantNext = List<_Node?>.filled(constants.length, null);
        n.functorNext = List<_Node?>.filled(functors.length, null);
        n.next = List<_Node?>.filled(4, null);
      });
    }
    return _made(_Node.modes, s, (n) {
      n.modeIds = _fixed([for (final t in first.head) t.at.id]);
      n.modeParents = _fixed([for (final t in first.head) t.at.parent]);
      n.modeIndexes = _fixed([for (final t in first.head) t.at.index]);
      n.modeWants = _fixed([
        for (final t in first.head)
          switch (t.pattern) {
            _VarPattern(isReader: true) => _Node.wantsWriter,
            _VarPattern() => _Node.wantsTerm,
            _RepeatedPattern() => _Node.wantsNothing,
            _ => s.live.any((l) => l.head.any((u) =>
                    u.at.id == t.at.id && u.pattern is _VarPattern))
                ? _Node.wantsTerm
                : _Node.wantsNone,
          }
      ]);
      n.next = List.filled(1, null);
    });
  }

  /// [l] after a test at [at]: [answer] gives the answer for its pattern
  /// there, and where that is a structure matched ([entered]) its positions
  /// are to be tested.  Null where it failed.
  _Live? _afterHead(_Live l, int at, _Answer Function(_Pattern) answer,
      {bool entered = false, bool written = false}) {
    final i = l.head.indexWhere((t) => t.at.id == at);
    if (i < 0) return l;
    final pattern = l.head[i].pattern;
    final rest = <_HeadTest>[];
    for (var j = 0; j < l.head.length; j++) {
      if (j != i) {
        rest.add(l.head[j]);
      } else if (entered && pattern is _StructPattern) {
        for (var k = 0; k < pattern.args.length; k++) {
          rest.add(_HeadTest(_position(at, k), pattern.args[k]));
        }
      }
    }
    switch (answer(pattern)) {
      case _Answer.fails:
        return null;
      case _Answer.holds:
        final gives =
            written && (pattern is _ConstPattern || pattern is _StructPattern);
        return _Live(l.clause, rest, l.guards,
            gives ? [...l.written, at] : l.written, l.waits);
      case _Answer.suspends:
        return _Live(l.clause, rest, l.guards, l.written, l.waitsAt(at));
    }
  }

  _Node _advance(_State s, _Live? Function(_Live) step) => _nodeOf(_State([
        for (final l in s.live)
          if (step(l) case final after?) after
      ], s.waits, s.suspended, s.ran));

  /// The successor of the select node [n] at a constant ([constant] its
  /// place), a structure ([functor] its place), or another outcome ([other]).
  _Node _selected(_Node n, {int constant = -1, int functor = -1, int other = -1}) {
    _Answer answer(_Pattern p) {
      if (p is _RepeatedPattern) return _Answer.holds;
      if (p is _VarPattern) {
        return p.isReader == (other == _writer) ? _Answer.holds : _Answer.fails;
      }
      if (p is _VoidPattern) {
        return other == _writer ? _Answer.fails : _Answer.holds;
      }
      if (other == _reader) return _Answer.suspends;
      if (other == _writer) return _Answer.holds;
      final bool same;
      if (p is _ConstPattern) {
        same = constant >= 0 && n.constants[constant] == p.value;
      } else {
        p as _StructPattern;
        same = functor >= 0 &&
            n.functors[functor] == p.functor &&
            n.arities[functor] == p.args.length;
      }
      return same ? _Answer.holds : _Answer.fails;
    }

    return _advance(
        n.state!,
        (l) => _afterHead(l, n.id, answer,
            entered: functor >= 0, written: other == _writer));
  }

  /// The successor of the modes node [n], each of its positions having what
  /// its first clause's variable needs.
  _Node _moded(_Node n) {
    return _advance(n.state!, (l) {
      _Live? after = l;
      for (var i = 0; i < n.modeIds.length && after != null; i++) {
        final writer = n.modeWants[i] == _Node.wantsWriter;
        final at = n.modeIds[i];
        final test = after.head.where((t) => t.at.id == at).firstOrNull;
        if (test == null) continue;
        if (n.modeWants[i] == _Node.wantsNothing) {
          if (test.pattern is _RepeatedPattern) {
            after = _afterHead(after, at, (_) => _Answer.holds);
          }
          continue;
        }
        // What a constant or a structure meets there is not known, but where
        // the goal has a writer.
        if (!writer &&
            (test.pattern is _ConstPattern || test.pattern is _StructPattern)) {
          continue;
        }
        after = _afterHead(after, at, (p) {
          if (p is _VarPattern) {
            return p.isReader == writer ? _Answer.holds : _Answer.fails;
          }
          if (p is _VoidPattern) {
            return writer ? _Answer.fails : _Answer.holds;
          }
          return _Answer.holds;
        }, written: writer);
      }
      return after;
    });
  }

  /// The successor of the guard node [n] at [outcome].
  _Node _guarded(_Node n, int outcome) {
    final asked = n.test!;
    final slot = n.slot;
    final s = n.state!;
    return _advance(s, (l) {
      List<_GuardTest>? rest;
      var waits = l.waits;
      for (var i = 0; i < l.guards.length; i++) {
        final g = l.guards[i];
        // The first clause's first guard is the one asked, whatever part of it
        // was left to ask.
        final isAsked = identical(l, s.live.first)
            ? i == 0 || g.key == asked.key
            : g.key == asked.key;
        if (!isAsked) {
          rest?.add(g);
          continue;
        }
        rest ??= l.guards.sublist(0, i);
        switch (_answer(g, outcome)) {
          case _Answer.fails:
            return null;
          case _Answer.holds:
            break;
          case _Answer.suspends:
            if (!waits.contains(-1 - slot)) {
              waits = l.waitsOf(slot, l.clause.guards.indexOf(g), waits);
            }
        }
      }
      return rest == null
          ? l
          : _Live(l.clause, l.head, rest, l.written, waits);
    });
  }

  /// What [outcome] of its node is for the guard [g].
  static _Answer _answer(_GuardTest g, int outcome) {
    bool holds;
    switch (g.kind) {
      case _GuardTest.compare:
        if (outcome == _undefinedValue) return _Answer.fails;
        if (outcome >= _waiting) return _Answer.suspends;
        holds = switch (g.name) {
          '<' => outcome == _less,
          '>' => outcome == _greater,
          '=<' => outcome == _less || outcome == _equalTo,
          '>=' => outcome == _greater || outcome == _equalTo,
          '=:=' => outcome == _equalTo,
          _ => outcome != _equalTo,
        };
      case _GuardTest.type:
        if (outcome == _typeWaiting) return _Answer.suspends;
        holds = switch (g.name) {
          'integer' => outcome == _integer,
          'number' => outcome == _integer || outcome == _double,
          'real' => outcome == _double,
          'string' => outcome == _string || outcome == _nil,
          'constant' => outcome <= _nil || outcome == _module,
          'compound' => outcome == _cell || outcome == _compound,
          'list' => outcome == _nil || outcome == _cell,
          'module' => outcome == _module,
          'is_mutual_ref' => outcome == _mutualRef,
          _ => true, // known
        };
      default:
        if (outcome == _suspended) return _Answer.suspends;
        holds = outcome == _true;
        if (g.kind == _GuardTest.equal && g.name != '=?=') holds = !holds;
    }
    return holds ? _Answer.holds : _Answer.fails;
  }

  /// What the head of the selected clause [l] does once it is selected, in the
  /// order of its instructions.
  List<_HeadStep> _stepsOf(_Live l) {
    final steps = <_HeadStep>[];
    final set = <int>{};
    void inStructure(_Pattern p) {
      if (p is _VarPattern) set.add(p.varIndex);
      if (p is _StructPattern) p.args.forEach(inStructure);
    }

    void walk(_Pattern p, _Position at) {
      switch (p) {
        case _VoidPattern():
        case _RepeatedPattern():
          break;
        case _VarPattern():
          final first = set.add(p.varIndex);
          steps.add(_HeadStep(
              p.isReader
                  ? (first ? _HeadStep.cell : _HeadStep.assignVar)
                  : (first ? _HeadStep.load : _HeadStep.bindVar),
              at,
              varIndex: p.varIndex));
        case _ConstPattern():
          if (l.written.contains(at.id)) {
            steps.add(_HeadStep(_HeadStep.assignConst, at, constant: p));
          }
        case _StructPattern():
          if (l.written.contains(at.id)) {
            steps.add(_HeadStep(_HeadStep.assignStruct, at, struct: p));
            inStructure(p);
          } else {
            for (var i = 0; i < p.args.length; i++) {
              walk(p.args[i], _position(at.id, i));
            }
          }
      }
    }

    for (var i = 0; i < l.clause.head.length; i++) {
      walk(l.clause.head[i], _position(-1, i));
    }
    return steps;
  }

  // ===== Choosing a clause =====

  /// Choose a clause for the goal of [cx], from the root or, where a clause's
  /// instructions ran and did not select it, from where the graph goes on:
  /// the byte offset to go on at --- the selected clause's body, its head and
  /// commit done, or the `clause_try` of a clause whose instructions are to
  /// decide it, [ChoiceRegisters.resumes] then set ---, or [undecided] or
  /// [bail].
  int choose(RunnerContext cx) {
    final registers = cx.choice;
    var n = registers._resume;
    if (n == null) {
      registers._reserve(_positions.length);
      n = _root!;
    } else {
      registers._resume = null;
    }
    final heap = cx.rt.heap;
    final env = cx.env;
    while (true) {
      final node = n!;
      switch (node.kind) {
        case _Node.select:
          final values = registers.values;
          final Object? t = node.parent < 0
              ? env.arg(node.index)
              : (values[node.parent] as StructTerm).args[node.index];
          final Object? v;
          if (t is VarRef) {
            final cell = t.addr;
            if (cell.tag == CellTag.ValueTag) {
              // [OpExecutors.execHeadConstant] and execUnifyConstant do not
              // look into a value cell.
              if (node.testsConstants) return bail;
              v = cell.content;
            } else {
              v = heap.derefAddr(cell);
            }
            if (v is VarRef) {
              final int outcome;
              if (cell.tag != CellTag.WrtTag) {
                outcome = _reader;
              } else if (identical(v.addr, cell)) {
                outcome = _writer;
              } else {
                return bail;
              }
              values[node.id] = t;
              n = node.next[outcome] ??= _selected(node, other: outcome);
              continue;
            }
          } else {
            v = t;
          }
          values[node.id] = v;
          if (v is StructTerm) {
            final functors = node.functors;
            final functor = v.functor;
            final arity = v.args.length;
            var found = -1;
            final index = node.functorIndex;
            if (index == null) {
              for (var i = 0; i < functors.length; i++) {
                if (functors[i] == functor && node.arities[i] == arity) {
                  found = i;
                  break;
                }
              }
            } else {
              final places = index[functor];
              if (places != null) {
                for (final i in places) {
                  if (node.arities[i] == arity) found = i;
                }
              }
            }
            n = found < 0
                ? node.next[_otherStruct] ??= _selected(node, other: _otherStruct)
                : node.functorNext[found] ??= _selected(node, functor: found);
          } else if (v is ConstTerm) {
            final value = v.value;
            final constants = node.constants;
            var found = -1;
            final index = node.constantIndex;
            if (index == null) {
              for (var i = 0; i < constants.length; i++) {
                if (constants[i] == value) {
                  found = i;
                  break;
                }
              }
            } else {
              found = index[value] ?? -1;
            }
            n = found < 0
                ? node.next[_otherConst] ??= _selected(node, other: _otherConst)
                : node.constantNext[found] ??= _selected(node, constant: found);
          } else {
            // A module, a mutual reference, or no argument.
            return bail;
          }
          continue;

        case _Node.modes:
          final values = registers.values;
          final ids = node.modeIds;
          for (var i = 0; i < ids.length; i++) {
            final parent = node.modeParents[i];
            final Object? t = parent < 0
                ? env.arg(node.modeIndexes[i])
                : (values[parent] as StructTerm).args[node.modeIndexes[i]];
            final wants = node.modeWants[i];
            if (wants == _Node.wantsWriter) {
              if (t is! VarRef || !_isUnboundWriterCell(cx, t.addr)) {
                return bail;
              }
              values[ids[i]] = t;
            } else if (wants == _Node.wantsNothing) {
              continue;
            } else if (t is VarRef) {
              final cell = t.addr;
              // A writer where the clause has one: unbound it fails the
              // clause, and bound it stands for its value.
              if (cell.tag == CellTag.WrtTag) return bail;
              if (wants == _Node.wantsTerm) {
                if (cell.tag == CellTag.ValueTag) {
                  values[ids[i]] = cell.content;
                } else {
                  final v = heap.derefAddr(cell);
                  values[ids[i]] = v is VarRef ? t : v;
                }
              }
            } else if (t == null) {
              return bail;
            } else {
              values[ids[i]] = t;
            }
          }
          n = node.next[0] ??= _moded(node);
          continue;

        case _Node.guard:
          final outcome = _decide(cx, node);
          if (outcome < 0) return bail;
          n = node.next[outcome] ??= _guarded(node, outcome);
          continue;

        case _Node.commit:
          _match(cx, node.steps);
          _commit(cx);
          return node.clause!.bodyAt;

        case _Node.end:
          _addWaits(cx, node.waits);
          return undecided;

        case _Node.run:
          _addWaits(cx, node.waits);
          registers._resume = node.next[0] ??= _nodeOf(_State(
              node.state!.live.sublist(1),
              const [],
              node.state!.suspended,
              true));
          return node.clause!.tryAt;

        case _Node.dynamicOtherwise:
          final s = node.state!;
          n = cx.U.isEmpty
              ? node.next[0] ??= _nodeOf(_State([
                  _afterGuard(s.live.first, s.live.first.waits),
                  ...s.live.skip(1)
                ], s.waits, false, true))
              : node.next[1] ??= _nodeOf(_State(
                  s.live.sublist(1), s.waits, s.suspended, true));
          continue;

        default:
          return bail;
      }
    }
  }

  /// Add to the goal's suspension set the readers of [waits] ([_Live.waits]).
  void _addWaits(RunnerContext cx, List<int> waits) {
    final registers = cx.choice;
    for (var i = 0; i < waits.length; i++) {
      final w = waits[i];
      if (w >= 0) {
        final cell = (registers.values[w] as VarRef).addr;
        // An argument's reader is the last of its chain, and a subterm's the
        // reader the term holds, as the instructions have them.
        cx.U.add(
            _positions[w].parent < 0 ? _finalUnboundVar(cx, cell) : cell);
      } else {
        cx.U.addCells(registers.guardReaders[-1 - w]);
      }
    }
  }

  /// Do the head steps of the selected clause: its variables loaded, and the
  /// goal's writers assigned in σ̂w.
  static void _match(RunnerContext cx, List<_HeadStep> steps) {
    final heap = cx.rt.heap;
    final vars = cx.clauseVars;
    final values = cx.choice.values;
    for (var i = 0; i < steps.length; i++) {
      final step = steps[i];
      final t = values[step.at];
      switch (step.kind) {
        case _HeadStep.load:
          vars[step.varIndex] = t;
        case _HeadStep.cell:
          vars[step.varIndex] = (t as VarRef).addr;
        case _HeadStep.assignConst:
          cx.sigmaHat[(t as VarRef).addr] = step.constant!.term;
        case _HeadStep.assignStruct:
          _build(cx, (t as VarRef).addr, step.struct!);
        case _HeadStep.assignVar:
          final held = vars[step.varIndex];
          cx.sigmaHat[(t as VarRef).addr] = held is VarRef
              ? (heap.isWriter(held.addr)
                  ? VarRef(heap.pairedReaderAddr(held.addr))
                  : held)
              : held is HeapCell
                  ? VarRef(heap.pairedReaderAddr(held))
                  : held;
        case _HeadStep.bindVar:
          final held = vars[step.varIndex];
          cx.sigmaHat[held is VarRef ? held.addr : held as HeapCell] = t;
      }
    }
  }

  /// Assign the goal's writer [writer] the structure of [pattern], in σ̂w.
  static void _build(RunnerContext cx, HeapCell writer, _StructPattern pattern) {
    // Its place in σ̂w is before those of the variables made in it.
    final at = cx.sigmaHat.length;
    cx.sigmaHat[writer] = pattern;
    cx.sigmaHat.setValueAt(at, _built(cx, pattern));
  }

  static final Term _hole = ConstTerm(null);

  static StructTerm _built(RunnerContext cx, _StructPattern pattern) {
    final args = pattern.args;
    final n = args.length;
    final terms = List<Term>.filled(n, _hole);
    for (var i = 0; i < n; i++) {
      final p = args[i];
      terms[i] = switch (p) {
        _VarPattern() => _placed(cx, p.varIndex, p.isReader),
        _VoidPattern() ||
        _RepeatedPattern() =>
          VarRef(cx.rt.heap.allocateVariable().$1),
        _ConstPattern() => p.term,
        _StructPattern() => _built(cx, p),
      };
    }
    return StructTerm(pattern.functor, terms);
  }

  /// An occurrence of a clause variable in a structure the head gives the
  /// goal, as [OpExecutors._unifyVariableWriteHead] places it.
  static Term _placed(RunnerContext cx, int varIndex, bool isReader) {
    final heap = cx.rt.heap;
    var held = cx.clauseVars[varIndex];
    if (held == null) {
      final (writer, reader) = heap.allocateVariable();
      cx.clauseVars[varIndex] = VarRef(writer);
      return VarRef(isReader ? reader : writer);
    }
    if (held is VarRef) {
      final cell = held.addr;
      if (cell.tag == CellTag.ValueTag) {
        held = cell.content;
      } else if (isReader && cell.tag == CellTag.WrtTag) {
        return VarRef(heap.pairedReaderAddr(cell));
      } else if (!isReader && cell.tag == CellTag.RoTag) {
        return VarRef(heap.tryWriterForReader(cell)!);
      } else {
        return held;
      }
    } else if (held is HeapCell) {
      return VarRef(isReader ? heap.pairedReaderAddr(held) : held);
    }
    if (!isReader) return held as Term;
    final (writer, reader) = heap.allocateVariable();
    cx.sigmaHat[writer] = held;
    return VarRef(reader);
  }

  /// Commit to the selected clause, as [OpExecutors.execCommit] does.
  static void _commit(RunnerContext cx) {
    final rt = cx.rt;
    rt.releaseWait(cx.goal);
    final sigmaHat = cx.sigmaHat;
    if (sigmaHat.isNotEmpty) {
      final woken = CommitOps.applyBindings(rt.heap, sigmaHat);
      for (var i = 0; i < woken.length; i++) {
        rt.enqueueReactivatedGoal(woken[i]);
      }
      sigmaHat.clear();
    }
    cx.inBody = true;
  }

  // ===== The guards =====

  /// Decide the guard node [n]: its outcome, or -1 where the instructions are
  /// to decide.  The readers it suspends on are left in its slot.
  int _decide(RunnerContext cx, _Node n) {
    final g = n.test!;
    final readers = cx.choice._readersOf(n.slot);
    if (readers.isNotEmpty) readers.clear();
    final operands = g.operands;
    final int outcome;
    switch (g.kind) {
      case _GuardTest.compare:
        cx.choice.undefined = false;
        final a = _number(cx, operands[0], readers);
        final b = _number(cx, operands[1], readers);
        if (a != null && b != null) {
          return a < b
              ? _less
              : a == b
                  ? _equalTo
                  : a > b
                      ? _greater
                      : _unordered;
        }
        if (cx.choice.undefined) return _undefinedValue;
        if (readers.isEmpty) return _waitingUnknown;
        outcome = _waiting;
      case _GuardTest.type:
        final v = cx.choice.values[operands[0].at!.id];
        if (v is ConstTerm) {
          final value = v.value;
          if (value is int) return _integer;
          if (value is String) return _string;
          if (value is Nil) return _nil;
          if (value is double) return _double;
          return _constant;
        }
        if (v is StructTerm) {
          if (v.args.length == 2 && v.functor == '.') return _cell;
          return v.args.isEmpty ? _atomStruct : _compound;
        }
        if (v is VarRef) {
          if (!cx.rt.heap.isReader(v.addr)) return -1;
          readers.add(v.addr);
          outcome = _typeWaiting;
          break;
        }
        if (v is ModuleTerm) return _module;
        return v is MutualRefTerm ? _mutualRef : -1;
      case _GuardTest.ground:
      case _GuardTest.noReaders:
        final t = cx.choice.values[operands[0].at!.id];
        final ground = g.kind == _GuardTest.ground;
        if (groundTestObserver == null) {
          if (t is ConstTerm || t is StructTerm && t.groundMark) return _true;
        }
        final vars = _termVariables(cx, t, mark: ground);
        if (ground) {
          groundTestObserver?.call(vars.structures);
          if (vars.writer || vars.mutualRef) return _false;
        }
        if (vars.readers.isEmpty) return _true;
        readers.addCells(vars.readers);
        outcome = _suspended;
      case _GuardTest.equal:
        final x = operands[0], y = operands[1];
        if (x.kind != _Operand.unknown && y.kind != _Operand.unknown) {
          final a = _operandTerm(cx, x), b = _operandTerm(cx, y);
          if (a is ConstTerm && b is ConstTerm) {
            return a.value == b.value ? _true : _false;
          }
          final (decision, met) = _decideGroundEquality(a, b, cx);
          if (decision == _GroundEquality.equal) return _true;
          if (decision == _GroundEquality.never) return _false;
          readers.addCells(met);
        } else {
          final known = x.kind == _Operand.unknown ? y : x;
          final v = _operandTerm(cx, known);
          if (v is VarRef) {
            if (!cx.rt.heap.isReader(v.addr)) return _false;
            readers.add(v.addr);
          } else if (v is! ConstTerm) {
            return -1;
          }
        }
        outcome = _suspended;
      default:
        final args = [
          for (final o in operands)
            _dereferenceWithTracking(_operandTerm(cx, o), cx, readers)
        ];
        readers.clear();
        final result = _evaluateGuard(g.name, args, cx);
        if (result == GuardResult.success) return _true;
        if (result == GuardResult.failure) return _false;
        readers.addCells(cx.Si);
        cx.Si.clear();
        outcome = _suspended;
    }
    // A reader whose writer is among the goal's own arguments: the head may
    // assign it, and the guard then sees what it is assigned.
    return _goalWrites(cx, readers) ? -1 : outcome;
  }

  /// Whether some of [readers] is of a variable whose unbound writer the goal
  /// holds at a position of the graph or as an argument.
  bool _goalWrites(RunnerContext cx, CellSet readers) {
    final heap = cx.rt.heap;
    final env = cx.env;
    final values = cx.choice.values;
    for (var i = 0; i < readers.length; i++) {
      final end = heap.derefAddr(readers.cellAt(i));
      if (end is! VarRef) continue;
      final writer = end.addr;
      for (var j = 0; j < env.slots; j++) {
        final a = env.arg(j);
        if (a is VarRef && identical(a.addr, writer)) return true;
      }
      for (var j = 0; j < _positions.length; j++) {
        final a = values[j];
        if (a is VarRef && identical(a.addr, writer)) return true;
      }
    }
    return false;
  }

  static Term _operandTerm(RunnerContext cx, _Operand o) {
    switch (o.kind) {
      case _Operand.position:
        return cx.choice.values[o.at!.id] as Term;
      case _Operand.constant:
        return o.term!;
      default:
        return StructTerm(
            o.functor, [for (final a in o.args) _operandTerm(cx, a)]);
    }
  }

  /// The number [o] evaluates to, as [_GuardOperands.evaluateNumeric] has it:
  /// null where a reader blocks it, added to [readers], where it has no value
  /// ([ChoiceRegisters.undefined] then set), or where it is unknown.
  num? _number(RunnerContext cx, _Operand o, CellSet readers) {
    switch (o.kind) {
      case _Operand.position:
        final v = cx.choice.values[o.at!.id];
        if (v is ConstTerm) {
          final value = v.value;
          if (value is num) return value;
        } else if (v is VarRef) {
          if (cx.rt.heap.isReader(v.addr)) {
            readers.add(v.addr);
            return null;
          }
        } else if (v is StructTerm) {
          return _evaluated(cx, v, readers);
        }
        cx.choice.undefined = true;
        return null;
      case _Operand.constant:
        final value = o.term!.value;
        if (value is num) return value;
        cx.choice.undefined = true;
        return null;
      case _Operand.unknown:
        return null;
      default:
        final args = o.args;
        if (args.length == 2) {
          final f = o.functor;
          if (f == '+' || f == '-' || f == '*') {
            final a = _number(cx, args[0], readers);
            final b = _number(cx, args[1], readers);
            if (a == null || b == null) return null;
            return f == '+' ? a + b : (f == '-' ? a - b : a * b);
          }
        }
        if (o.hasUnknown) return _numberOfUnknown(cx, o, readers);
        return _evaluated(cx, _operandTerm(cx, o), readers);
    }
  }

  /// An expression with an unknown operand under an operator other than `+`,
  /// `-` and `*`: it has no value where an operand has none, or where it is a
  /// quotient or a remainder whose known operands give none.
  num? _numberOfUnknown(RunnerContext cx, _Operand o, CellSet readers) {
    final f = o.functor;
    final args = o.args;
    if (args.length == 2 && (f == '/' || f == '//' || f == 'mod')) {
      final a = _number(cx, args[0], readers);
      final b = _number(cx, args[1], readers);
      if (b == 0 || f != '/' && (a is double || b is double)) {
        cx.choice.undefined = true;
      }
      return null;
    }
    if (!isExpFunction(f, args.length)) {
      cx.choice.undefined = true;
      return null;
    }
    for (final a in args) {
      _number(cx, a, readers);
    }
    return null;
  }

  static num? _evaluated(RunnerContext cx, Term t, CellSet readers) {
    final operands = _GuardOperands(cx);
    final v = operands.evaluateNumeric(t);
    if (operands.undefinedInEveryInstance) cx.choice.undefined = true;
    readers.addCells(operands.blockedReaders);
    return v;
  }
}
