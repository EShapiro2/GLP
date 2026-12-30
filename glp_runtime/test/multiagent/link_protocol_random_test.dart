/// The link protocol of madGLP in random runs (IGLP, Definitions "Globalize",
/// "Localize" and "madGLP Send Transaction"; "Requests and Acknowledgements";
/// "Held Links").
///
/// Agents make variable pairs, send their ends to each other in cold calls and
/// inside values, join them, and assign the writers, while the messages are
/// delivered in any order, some of them twice, and each report of a held link
/// is authorised after a while; and now and then an agent terminates and is
/// restarted from its saved state ("Graceful Exit, Crash and Restart").  When all is delivered and authorised, every
/// reader has the value of its writer, wherever the two went, and no agent has
/// an entry, a record, a goal, a pending value or anything held.
library;

import 'dart:math';
import 'dart:typed_data';

import 'package:glp_runtime/multiagent/mad_context.dart';
import 'package:glp_runtime/runtime/body_kernels.dart' show deepDeref;
import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/saved_state.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:test/test.dart';

/// An end of the pair [id] that an agent has.
class _End {
  final int id;
  final bool isWriter;
  final Term term;
  _End(this.id, this.isWriter, this.term);

  Term get labelled =>
      StructTerm(isWriter ? 'w' : 'r', [ConstTerm(id), term]);
}

class _Agent {
  final GlpRuntime rt = GlpRuntime();
  late final MadContext ctx;
  final List<_End> ends = [];
  late Term input; // the network input stream not yet read

  _Agent(String id) {
    ctx = MadContext(agentId: id, runtime: rt);
    final (w, r) = rt.heap.allocateVariable();
    ctx.wp.initializeSerializerEntry(w);
    input = VarRef(r);
  }

  /// The agent [a] restarted from its saved state, with the ends it has.
  _Agent.restarted(_Agent a) {
    final w = StateWriter(
        programIdentity: Uint8List(0),
        agentName: a.ctx.agentId,
        agentKey: Uint8List(0));
    a.rt.saveState(w);
    a.ctx.saveState(w);
    w.term(a.input);
    for (final e in a.ends) {
      w.term(e.term);
    }
    final r = StateReader(w.finish())..readTables(appModule: null);
    ctx = MadContext(agentId: a.ctx.agentId, runtime: rt);
    rt.restoreState(r);
    ctx.restoreState(r);
    input = r.term();
    for (final e in a.ends) {
      ends.add(_End(e.id, e.isWriter, r.term()));
    }
    r.expectEnd();
  }
}

class _Run {
  final Random rng;
  final Map<String, _Agent> agents;
  final List<({String from, String to, List<int> payload})> messages = [];

  /// The value given to each pair: its own number, or the pair whose reader its
  /// writer was assigned.
  final Map<int, int> valueOf = {};
  final Map<int, int> read = {};
  int pairs = 0;
  int joins = 0;

  _Run(int seed, List<String> names)
      : rng = Random(seed),
        agents = {for (final n in names) n: _Agent(n)} {
    agents.values.forEach(connect);
  }

  void connect(_Agent a) {
    a.ctx.onMessageReady = (to, m) =>
        messages.add((from: a.ctx.agentId, to: to, payload: m.payload));
    a.ctx.traceSink = (line) {
      if (line.contains('joined with')) joins++;
    };
  }

  void restart(String name) {
    final a = _Agent.restarted(agents[name]!);
    agents[name] = a;
    connect(a);
  }

  T pick<T>(List<T> xs) => xs[rng.nextInt(xs.length)];

  /// The end of an event: the callbacks a restart put back, and the messages.
  void end(_Agent a) {
    a.rt.heap.fireRestoredCallbacks();
    a.ctx.flushMessages();
    look(a);
  }

  /// The program of [a] reads its network input and each reader that has a
  /// value, and has the ends that they carry.
  void look(_Agent a) {
    while (true) {
      final cell = deepDeref(a.rt, a.input);
      if (cell is! StructTerm) break;
      a.input = cell.args[1];
      final m = cell.args[0];
      if (m is StructTerm && m.functor == 'm') take(a, m.args.toList());
    }
    var found = true;
    while (found) {
      found = false;
      for (final e in a.ends.toList()) {
        if (e.isWriter) continue;
        final v = deepDeref(a.rt, e.term);
        if (v is! StructTerm) continue;
        a.ends.remove(e);
        expect(read.containsKey(e.id), isFalse);
        read[e.id] = (v.args[0] as ConstTerm).value as int;
        take(a, v.args.sublist(1));
        found = true;
      }
    }
  }

  void take(_Agent a, List<Term> labelled) {
    for (final t in labelled.cast<StructTerm>()) {
      a.ends.add(_End((t.args[0] as ConstTerm).value as int, t.functor == 'w',
          t.args[1]));
    }
  }

  void makePair(_Agent a) {
    final (w, r) = a.rt.heap.allocateVariable();
    final id = pairs++;
    a.ends
      ..add(_End(id, true, VarRef(w)))
      ..add(_End(id, false, VarRef(r)));
  }

  List<_End> some(_Agent a, bool Function(_End) which) {
    final from = a.ends.where(which).toList()..shuffle(rng);
    final taken = from.take(rng.nextInt(3)).toList();
    taken.forEach(a.ends.remove);
    return taken;
  }

  void send(_Agent a) {
    final taken = some(a, (_) => true);
    if (taken.isEmpty) return;
    final to = pick(agents.keys.toList());
    a.ctx.send(
        deepDeref(a.rt, StructTerm('m', [for (final e in taken) e.labelled])),
        true, to, 0, 0, to);
    end(a);
  }

  /// Assign a writer of [a]: a value with ends of later pairs, so that no value
  /// is in itself, or the reader of a later pair.
  void assign(_Agent a, {bool ground = false}) {
    final writers = a.ends.where((e) => e.isWriter).toList();
    if (writers.isEmpty) return;
    final e = pick(writers);
    a.ends.remove(e);
    final w = (e.term as VarRef).addr;
    final readers =
        a.ends.where((x) => !x.isWriter && x.id > e.id).toList();
    if (!ground && readers.isNotEmpty && rng.nextInt(4) == 0) {
      final r = pick(readers);
      a.ends.remove(r);
      valueOf[e.id] = r.id;
      a.rt.heap.bindVariable(w, deepDeref(a.rt, r.term));
    } else {
      final carried = ground ? <_End>[] : some(a, (x) => x.id > e.id);
      valueOf[e.id] = e.id;
      a.rt.heap.bindVariable(w,
          StructTerm('v', [ConstTerm(e.id), for (final x in carried) x.labelled]));
    }
    end(a);
  }

  void deliver() {
    if (messages.isEmpty) return;
    final i = rng.nextInt(messages.length);
    final m = messages[i];
    if (rng.nextInt(8) != 0) messages.removeAt(i); // else once more, later
    final a = agents[m.to]!;
    a.ctx.handleIncomingPayload(payload: m.payload, fromAgent: m.from);
    end(a);
  }

  void authorise(_Agent a) {
    final reports = a.ctx.reportedLinks.toList();
    if (reports.isEmpty) return;
    a.ctx.answerLink(pick(reports).$1, true);
    end(a);
  }

  bool get idle =>
      messages.isEmpty &&
      agents.values.every((a) =>
          a.ctx.reportedLinkCount == 0 && !a.ends.any((e) => e.isWriter));

  void run(int steps) {
    for (var i = 0; i < steps; i++) {
      if (rng.nextInt(30) == 0) restart(pick(agents.keys.toList()));
      final a = pick(agents.values.toList());
      switch (rng.nextInt(10)) {
        case 0:
          makePair(a);
        case 1 || 2 || 3:
          send(a);
        case 4:
          assign(a);
        case 5:
          authorise(a);
        default:
          deliver();
      }
    }
    for (var i = 0; !idle; i++) {
      if (i == 20000) throw StateError('the run does not end');
      switch (rng.nextInt(4)) {
        case 0:
          assign(pick(agents.values.toList()), ground: true);
        case 1:
          authorise(pick(agents.values.toList()));
        default:
          deliver();
      }
    }
  }

  int valueFor(int id) => valueOf[id] == id ? id : valueFor(valueOf[id]!);

  void check() {
    final assigned = {for (final id in valueOf.values) id};
    for (var id = 0; id < pairs; id++) {
      if (assigned.contains(id) && valueOf.entries.any((e) => e.value == id && e.key != id)) {
        continue; // its reader is the value of another writer
      }
      expect(read[id], valueFor(id), reason: 'the reader of pair $id');
    }
    for (final MapEntry(key: name, value: a) in agents.entries) {
      final c = a.ctx;
      expect(a.ends, isEmpty, reason: name);
      expect(c.wp.globalizeEntryCount, 0,
          reason: '$name: globalizeEntryCount');
      expect(c.wp.localizeEntryCount, 0,
          reason: '$name: localizeEntryCount');
      expect(c.up.count, 0,
          reason: '$name: count');
      expect(c.globalSendRegistry.pendingCount, 0,
          reason: '$name: pendingCount');
      expect(c.pendingReaderValueCount, 0,
          reason: '$name: pendingReaderValueCount');
      expect(c.heldRequestCount, 0,
          reason: '$name: heldRequestCount');
      expect(c.heldAssignmentCount, 0,
          reason: '$name: heldAssignmentCount');
      expect(c.retainedAssignmentCount, 0,
          reason: '$name: retainedAssignmentCount');
      expect(c.earlyAssignmentCount, 0,
          reason: '$name: earlyAssignmentCount');
      expect(c.mp.totalLength, 0,
          reason: '$name: totalLength');
    }
  }
}

void main() {
  for (final names in [
    ['p'],
    ['p', 'q'],
    ['p', 'q', 'r'],
    ['p', 'q', 'r', 's'],
  ]) {
    test('${names.length} agents: every reader has the value of its writer, '
        'and nothing is left', () {
      var joins = 0;
      for (var seed = 0; seed < 1500; seed++) {
        final run = _Run(seed, names);
        try {
          run.run(100);
          run.check();
        } catch (e, s) {
          fail('seed $seed: $e\n$s');
        }
        joins += run.joins;
      }
      expect(joins, greaterThan(100), reason: 'ends met');
    });
  }
}
