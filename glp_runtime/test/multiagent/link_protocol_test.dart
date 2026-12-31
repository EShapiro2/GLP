/// The link protocol of madGLP, each rule by itself (IGLP, Definitions
/// "Globalize", "Localize" and "madGLP Send Transaction"; "Requests and
/// Acknowledgements"; "Held Links"): the one index of the two names of a pair,
/// the join of its two ends at an agent, the renewed request, the request of a
/// recorded holder, the assignment held with an end, the reports of one name,
/// and a state saved before the holders were recorded apart.
/// Random runs of all of them are in link_protocol_random_test.dart.
library;

import 'dart:convert';
import 'dart:typed_data';

import 'package:glp_runtime/multiagent/mad_context.dart';
import 'package:glp_runtime/multiagent/mad_helpers.dart';
import 'package:glp_runtime/runtime/body_kernels.dart' show deepDeref;
import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/saved_state.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:glp_runtime/wire/payload_codec.dart';
import 'package:test/test.dart';

class _Agent {
  final GlpRuntime rt = GlpRuntime();
  late final MadContext ctx;
  late Term input; // the network input stream not yet read

  /// The `(G, S)` of the reports read, G by its text.
  final List<(String, String)> reports = [];

  _Agent(String id) {
    ctx = MadContext(agentId: id, runtime: rt);
    final (w, r) = rt.heap.allocateVariable();
    ctx.wp.initializeSerializerEntry(w);
    input = VarRef(r);
  }

  _Agent.restored(String id, Uint8List saved) {
    final r = StateReader(saved)..readTables(appModule: null);
    ctx = MadContext(agentId: id, runtime: rt);
    rt.restoreState(r);
    ctx.restoreState(r);
    input = r.term();
    r.expectEnd();
  }

  Uint8List saved() {
    final w = StateWriter(
        programIdentity: Uint8List(0),
        agentName: ctx.agentId,
        agentKey: Uint8List(0));
    rt.saveState(w);
    ctx.saveState(w);
    w.term(input);
    return w.finish();
  }

  /// A pair: its writer and its reader.
  (VarRef, VarRef) pair() {
    final (w, r) = rt.heap.allocateVariable();
    return (VarRef(w), VarRef(r));
  }

  /// The arguments of the next cold call on the network input stream.
  List<Term> next() {
    while (true) {
      final cell = deepDeref(rt, input);
      if (cell is! StructTerm) fail('${ctx.agentId} has no cold call');
      input = cell.args[1];
      final m = cell.args[0] as StructTerm;
      if (m.functor == 'm') return m.args;
      final g = m.args[0] as StructTerm;
      reports.add((
        '${g.functor}(${g.args.map((a) => (a as ConstTerm).value).join(',')})',
        (m.args[1] as ConstTerm).value as String
      ));
    }
  }

  /// The value of [t], or null where it is a variable.
  Object? value(Term t) => switch (deepDeref(rt, t)) {
        ConstTerm(:final value) => value,
        _ => null,
      };
}

class _Net {
  final Map<String, _Agent> agents = {};
  final List<({String from, String to, List<int> payload})> queue = [];

  _Net(List<String> names) {
    for (final n in names) {
      connect(n, _Agent(n));
    }
  }

  _Agent operator [](String n) => agents[n]!;

  void connect(String n, _Agent a) {
    agents[n] = a;
    a.ctx.onMessageReady =
        (to, m) => queue.add((from: n, to: to, payload: m.payload));
  }

  /// Agent [n] restarted from its saved state.
  void restart(String n) => connect(n, _Agent.restored(n, this[n].saved()));

  void end(_Agent a) {
    a.rt.heap.fireRestoredCallbacks();
    a.ctx.flushMessages();
  }

  /// [from] sends [to] the cold call m([terms]).
  void send(String from, String to, List<Term> terms) {
    this[from].ctx.send(StructTerm('m', terms), true, to, 0, 0, to);
    end(this[from]);
  }

  void bind(String n, Term writer, Term value) {
    this[n].rt.heap.bindVariable((writer as VarRef).addr, value);
    end(this[n]);
  }

  /// Answer the first report of agent [n], of the link [i] of [anchor].
  void answer(String n, String anchor, int i, bool yes, {bool writer = false}) {
    final name =
        writer ? GlobalName.writer(anchor, i) : GlobalName.reader(anchor, i);
    expect(this[n].ctx.hasReportedLink(name), isTrue,
        reason: '$n has a report of $name');
    this[n].ctx.answerLink(name, yes);
    end(this[n]);
  }

  /// Deliver the messages to [to], those queued now, in order.
  void deliver(String to) {
    final now = queue.where((m) => m.to == to).toList();
    queue.removeWhere((m) => m.to == to);
    now.forEach(handOver);
  }

  void handOver(({String from, String to, List<int> payload}) m) {
    this[m.to].ctx.handleIncomingPayload(payload: m.payload, fromAgent: m.from);
    end(this[m.to]);
  }

  void settle() {
    while (queue.isNotEmpty) {
      handOver(queue.removeAt(0));
    }
  }

  /// No agent has an entry, a record, a goal, a value or a report of a link.
  void expectNothingLeft() {
    expect(queue, isEmpty);
    for (final MapEntry(key: n, value: a) in agents.entries) {
      final c = a.ctx;
      expect({
        'entries': c.wp.globalizeEntryCount + c.wp.localizeEntryCount,
        'records': c.up.count,
        'goals': c.globalSendRegistry.pendingCount,
        'pending values': c.pendingReaderValueCount,
        'holders and requests': c.recordedRequestPairCount,
        'held': c.heldAssignmentCount + c.earlyAssignmentCount + c.mp.heldCount,
        'reports': c.reportedLinkCount,
      }.entries.where((e) => e.value != 0).map((e) => '$e'), isEmpty,
          reason: 'at $n');
    }
  }

  /// The names of links in the last message queued: of a cold call, all but
  /// the name of its receiver's network input stream.
  List<String> get lastNames => [
        for (final n in extractGlobalNames(
            PayloadCodec.deserializeGlobalSendPayload(queue.last.payload).$2))
          if (n.index > 0) '$n'
      ];

  int reportsAt(String n) => this[n].ctx.reportedLinkCount;
}

/// p's reader goes by q to r, and each of r and p authorises it: r is a
/// recorded holder of the link.  The pair of p, and the reader at r.
({VarRef w, Term atR}) _readerAtR(_Net net) {
  final (w, r) = net['p'].pair();
  net.send('p', 'q', [r]);
  net.deliver('q');
  net.send('q', 'r', net['q'].next());
  net.deliver('r');
  net.answer('r', 'p', 1, true);
  net.deliver('p');
  net.answer('p', 'p', 1, true);
  return (w: w, atR: net['r'].next().single);
}

void main() {
  group('Globalize gives the names of the two ends of a pair one index', () {
    test('in one term', () {
      final net = _Net(['p', 'q']);
      final (w, r) = net['p'].pair();
      final (w2, r2) = net['p'].pair();
      net.send('p', 'q', [w, r, r2, w2]);
      expect(net.lastNames,
          ['_w(p, 1, 1)', '_r(p, 1, 1)', '_r(p, 1, 2)', '_w(p, 1, 2)']);
    });

    for (final writerFirst in [true, false]) {
      test('in two messages, the ${writerFirst ? 'writer' : 'reader'} first',
          () {
        final net = _Net(['p', 'q', 'r']);
        final (w, r) = net['p'].pair();
        net.send('p', 'q', [writerFirst ? w : r]);
        final first = net.lastNames.single;
        net.send('p', 'r', [writerFirst ? r : w]);
        expect([first, net.lastNames.single],
            writerFirst ? ['_w(p, 1, 1)', '_r(p, 1, 1)'] : ['_r(p, 1, 1)', '_w(p, 1, 1)']);
      });
    }

    for (final to in ['q', 'r']) {
      test('but Y has a new index where p exported V? and then assigned V := Y?, '
          'the name being of the pair of V: Y goes to $to', () {
        final net = _Net(['p', 'q', 'r']);
        final (v, vr) = net['p'].pair();
        final (y, yr) = net['p'].pair();
        net.send('p', 'q', [vr]);
        expect(net.lastNames, ['_r(p, 1, 1)']);
        net.bind('p', v, yr);
        net.send('p', to, [y]);
        expect(net.lastNames, isNot(['_w(p, 1, 1)']));
        net.settle();
        final atQ = net['q'].next().single;
        net.bind(to, net[to].next().single, ConstTerm(7));
        net.settle();
        expect(net['q'].value(atQ), 7);
        net.expectNothingLeft();
      });
    }

    test('an end that came back, and is exported again while the other end is '
        'away, has its name again', () {
      final net = _Net(['p', 'q', 'r', 's']);
      final (w, r) = net['p'].pair();
      net.send('p', 'q', [w]);
      net.send('p', 'r', [r]);
      net.settle();
      net.send('q', 'p', net['q'].next());
      net.settle();
      net.send('p', 's', net['p'].next());
      expect(net.lastNames, ['_w(p, 1, 1)']);
      net.settle();
      net.bind('s', net['s'].next().single, ConstTerm(7));
      net.settle();
      expect(net['r'].value(net['r'].next().single), 7);
      net.expectNothingLeft();
    });
  });

  group('Localize joins the two ends of a pair', () {
    test('that come in one term', () {
      final net = _Net(['p', 'q']);
      final (w, r) = net['p'].pair();
      net.send('p', 'q', [w, r]);
      net.settle();
      net.expectNothingLeft();
      final [atW, atR] = net['q'].next();
      net.bind('q', atW, ConstTerm(7));
      expect(net['q'].value(atR), 7);
      expect(net.queue, isEmpty, reason: 'the value goes to no agent');
    });

    for (final writerFirst in [true, false]) {
      test('that come in two messages, the '
          '${writerFirst ? 'writer (case ib)' : 'reader (case ia)'} first', () {
        final net = _Net(['p', 'q']);
        final (w, r) = net['p'].pair();
        net.send('p', 'q', [writerFirst ? w : r]);
        net.send('p', 'q', [writerFirst ? r : w]);
        net.deliver('q');
        expect(net.queue.map((m) => m.to), ['p', 'p'],
            reason: 'gone, of each of the two names, to the anchor');
        net.settle();
        net.expectNothingLeft();
        final first = net['q'].next().single;
        final second = net['q'].next().single;
        net.bind('q', writerFirst ? first : second, ConstTerm(7));
        expect(net['q'].value(writerFirst ? second : first), 7);
        expect(net.queue, isEmpty, reason: 'the value goes to no agent');
      });

      test('at their anchor, the ${writerFirst ? 'writer' : 'reader'} having '
          'come back', () {
        final net = _Net(['p', 'q']);
        final (w, r) = net['p'].pair();
        net.send('p', 'q', [writerFirst ? w : r]);
        net.settle();
        net.send('q', 'p', net['q'].next());
        net.settle();
        net.expectNothingLeft();
        final back = net['p'].next().single;
        net.bind('p', writerFirst ? back : w, ConstTerm(7));
        expect(net['p'].value(writerFirst ? r : back), 7);
        net.expectNothingLeft();
      });
    }

    test('one of them held and reported: the answer has no effect', () {
      final net = _Net(['p', 'q', 'r']);
      final (w, r) = net['p'].pair();
      net.send('p', 'r', [r]);
      net.settle();
      net.send('r', 'q', net['r'].next());
      net.settle();
      expect(net.reportsAt('q'), 1);
      net.send('p', 'q', [w]);
      net.settle();
      net.expectNothingLeft();
      final atR = net['q'].next().single;
      final atW = net['q'].next().single;
      expect(net['q'].reports, [('_r(p,1,1)', 'r')]);
      net['q'].ctx.answerLink(GlobalName.reader('p', 1), false);
      net.bind('q', atW, ConstTerm(7));
      expect(net['q'].value(atR), 7);
      net.expectNothingLeft();
    });

    for (final authorised in [false, true]) {
      test('a request that is ${authorised ? 'authorised and not yet sent '
          'stays' : 'held is removed'}', () {
        final net = _Net(['p', 'q', 'r']);
        final (w, r) = net['p'].pair();
        net.send('p', 'r', [r]);
        net.settle();
        net.send('r', 'q', net['r'].next());
        net.settle();
        net.send('p', 'q', [w]);
        if (authorised) net['q'].ctx.answerLink(GlobalName.reader('p', 1), true);
        net.deliver('q');
        expect(net.queue.length, authorised ? 3 : 2,
            reason: 'gone, of each of the two names, and the request');
        net.settle();
        final atR = net['q'].next().single;
        final atW = net['q'].next().single;
        net.bind('q', atW, ConstTerm(7));
        expect(net['q'].value(atR), 7);
        net.expectNothingLeft();
      });
    }
  });

  group('Requests', () {
    test('a value that came before the name, which its receiver had forwarded '
        'before, is requested again, and the request is not held', () {
      // The writer is at s, so the reader has its name again.
      final net = _Net(['p', 'q', 's']);
      final (w, r) = net['p'].pair();
      net.send('p', 's', [w]);
      net.send('p', 'q', [r]);
      net.settle();
      net.send('q', 'p', net['q'].next());
      net.settle();
      net.send('p', 'q', net['p'].next());
      expect(net.lastNames, ['_r(p, 1, 1)']);
      final name = net.queue.removeLast();
      net.bind('s', net['s'].next().single, ConstTerm(7));
      net.settle();
      expect(net['q'].ctx.earlyAssignmentCount, 0, reason: 'q dropped it');
      expect(net['p'].ctx.pendingReaderValueCount, 1);
      net.handOver(name);
      expect(net.reportsAt('q'), 0);
      net.settle();
      expect(net['q'].value(net['q'].next().single), 7);
      expect(net['p'].reports, isEmpty);
      net.expectNothingLeft();
    });

    test('of a recorded holder are not held, and a pending value is sent to it '
        'again', () {
      final net = _Net(['p', 'q', 'r', 's']);
      final (:w, :atR) = _readerAtR(net);
      net.bind('p', w, ConstTerm(7));
      net.send('r', 's', [atR]);
      net.settle(); // r drops the value, having forwarded the reader
      expect(net['p'].ctx.pendingReaderValueCount, 1);
      net.send('s', 'r', net['s'].next());
      net.settle();
      expect(net['r'].value(net['r'].next().single), isNull);
      net.answer('r', 'p', 1, true);
      net.settle();
      expect(net.reportsAt('p'), 0, reason: 'p authorised r before');
      expect(net['p'].ctx.pendingReaderValueCount, 0);
      expect(net['p'].ctx.recordedRequestPairCount, 0);
    });
  });

  group('An end is held, and an assignment that comes for it', () {
    /// r has the reader again, from s, and the value has come to it.
    (_Net, Term) heldWithValue() {
      final net = _Net(['p', 'q', 'r', 's']);
      final (:w, :atR) = _readerAtR(net);
      net.send('r', 's', [atR]);
      net.settle();
      net.send('s', 'r', net['s'].next());
      net.settle();
      net.bind('p', w, ConstTerm(7));
      net.settle();
      final again = net['r'].next().single;
      expect(net['r'].ctx.retainedAssignmentCount, 1);
      expect(net['r'].value(again), isNull);
      expect(net['p'].ctx.pendingReaderValueCount, 1, reason: 'no ack yet');
      return (net, again);
    }

    test('is applied and acknowledged when the end is authorised', () {
      final (net, again) = heldWithValue();
      net.answer('r', 'p', 1, true);
      net.settle();
      expect(net['r'].value(again), 7);
      expect(net['r'].ctx.retainedAssignmentCount, 0);
      expect(net['p'].ctx.pendingReaderValueCount, 0);
    });

    test('is kept with it when the agent is restarted', () {
      final (net, _) = heldWithValue();
      net.restart('r');
      expect(net['r'].ctx.retainedAssignmentCount, 1);
      net.answer('r', 'p', 1, true);
      net.settle();
      expect(net['r'].ctx.retainedAssignmentCount, 0);
      expect(net['p'].ctx.pendingReaderValueCount, 0);
    });

    test('is dropped when the end is refused', () {
      final (net, again) = heldWithValue();
      net.answer('r', 'p', 1, false);
      net.settle();
      expect(net['r'].value(again), isNull);
      expect(net['r'].ctx.retainedAssignmentCount, 0);
      expect(net['r'].ctx.wp.localizeEntryCount, 0);
    });

    test('is dropped when the reader is forwarded, and the next holder has the '
        'value from the anchor', () {
      final (net, again) = heldWithValue();
      net.send('r', 'q', [again]);
      net.settle();
      expect(net['r'].ctx.retainedAssignmentCount, 0);
      net.answer('q', 'p', 1, true);
      net.settle();
      expect(net['q'].value(net['q'].next().single), 7);
      expect(net['p'].ctx.pendingReaderValueCount, 0);
    });
  });

  test('a name that comes twice is reported twice, with the agent it came from, '
      'and an answer is to the first report', () {
    final net = _Net(['p', 'q', 'r', 's']);
    final (w, r) = net['p'].pair();
    net.send('p', 'q', [r]);
    net.settle();
    net.send('q', 'r', net['q'].next());
    net.settle();
    net.send('r', 's', net['r'].next());
    net.settle();
    net.send('s', 'r', net['s'].next());
    net.settle();
    final atR = net['r'].next().single;
    expect(net['r'].ctx.reportedLinks.map((x) => x.$2), ['q', 's']);
    net['r'].ctx.answerLink(GlobalName.reader('p', 1), true);
    expect(net['r'].ctx.reportedLinks.map((x) => x.$2), ['s']);
    net['r'].ctx.answerLink(GlobalName.reader('p', 1), true);
    net.end(net['r']);
    net.settle();
    net.answer('p', 'p', 1, true);
    net.bind('p', w, ConstTerm(7));
    net.settle();
    expect(net['r'].value(atR), 7);
  });

  test('a state of version 11 is read: the requester authorised is a recorded '
      'holder, and the held ends, requests and values are as they were', () {
    // Agent p, saved by the runtime of GLP 3c99abbae: q forwarded to r the
    // readers of A, link 1, and B, link 2; r's request for A is authorised, and
    // that for B, whose value is pending, is held; r's value for D, link 4, is
    // held; and the reader of s that q forwarded to p is held.  p's program has
    // the writer of A and the reader of D.
    final saved = base64Decode(
    'R0xQUwsAAXAAAAAAEooCAQEAAQAAAgEBAwIBLgICDHBlbmRpbmdfbGluawICAl9yAwED'
    'AXABAQIBAQIBAwFyAAkJAQABCAgCAQkDAgEuAgIMcGVuZGluZ19saW5rAgICX3IDAQMB'
    'cAEBAgEBBAEDAXIACwsBAAEKCgIBCwMCAS4CAgxwZW5kaW5nX2xpbmsCAgJfdwMBAwFw'
    'AQECAQEIAQMBcgANDQEAAQwMAgENAwIBLgICAW0BAA8AEREBAAEQEAIBEQMCAS4CAgxw'
    'ZW5kaW5nX2xpbmsCAgJfcgMBAwFzAQECAQECAQMBcQATEwEAARIPAQABDgcBAAEGAgAB'
    'AwEDAwEAAQIOAAEPAQ8GAAEHAQcSAAETARMBFAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA'
    'AAAAAAECAXIBAXEBAAAGARIBAXEBAwEEBgFxAQEBDgFzAQEAAQFzAQEIAQEBAQFzAQEB'
    'AAFzAQEBAQIAAXABAQFyAQEBAXIBAQICAAEAAXABAgwAAQABAXABAgEDAWIBcQAAAAAB'
    'AQFwAQQBAwFkAXIBAAFwAQIBAXIBAgABcAEBAQFyAAFwAQIBAXIDAAFwAQIBcgEBcAEE'
    'AXIAAXMBAQFxAgEuAgIBbQIAAgAHAAE=');
    expect(saved[4], 11);
    final net = _Net(['q', 'r', 's']);
    net.connect('p', _Agent.restored('p', saved));
    final p = net['p'];
    final [a, d] = p.next();
    expect(p.ctx.reportedLinks.map((x) => '${x.$1} ${x.$2}'),
        ['_r(p, 1, 2) r', '_w(p, 1, 4) r', '_r(s, 1, 1) q']);
    expect(p.ctx.recordedRequestPairCount, 2);
    final sent = net.queue;

    // The value of A goes to r, the recorded holder.
    net.bind('p', a, ConstTerm('a'));
    expect(sent.map((m) => m.to), contains('r'));
    sent.clear();
    // r's request for B, authorised, is performed: the value goes to r.
    net.answer('p', 'p', 2, true);
    expect(sent.map((m) => m.to), ['r']);
    sent.clear();
    // The value for D is applied.
    expect(p.value(d), isNull);
    net.answer('p', 'p', 4, true, writer: true);
    expect(p.value(d), 'd');
    // The request for the reader of s is released.
    sent.clear();
    net.answer('p', 's', 1, true);
    expect(sent.map((m) => m.to), ['s']);
    expect(p.ctx.reportedLinkCount, 0);
    expect(p.ctx.mp.heldCount, 0);
  });
}
