/// Negative cases of the madGLP machinery: a message that matches no entry, an
/// entry made twice, a reader known before its goal is registered, and an entry
/// removed twice.  Until 2026-12-29 the five were named here with no body and
/// skipped.
///
/// See: IGLP Section "Requests and Acknowledgements", Implementation Notes,
/// "Early messages", and Definitions Globalize and Localize.
library;

import 'package:test/test.dart';
import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:glp_runtime/multiagent/mad_context.dart';
import 'package:glp_runtime/multiagent/mad_helpers.dart';

void main() {
  late GlpRuntime runtime;
  late MadContext ctx;

  setUp(() {
    runtime = GlpRuntime();
    ctx = MadContext(agentId: 'p', runtime: runtime);
  });

  Object? valueAt(dynamic writer) {
    final t = runtime.heap.derefAddr(writer);
    return t is ConstTerm ? t.value : null;
  }

  group('Error Handling', () {
    // IGLP, "Requests and Acknowledgements": "A value, request, or
    // acknowledgement matching no entry and no pending value is stale, and is
    // dropped", and a writer name's entry is made before the name is sent.
    test('a value for a writer name with no GlobalizeEntry changes nothing',
        () {
      final (x, _) = runtime.heap.allocateVariable();
      final i = ctx.wp.addGlobalizeEntry(x, 'q');
      ctx.handleMadAssignment(
          globalName: GlobalName.writer('p', i + 1),
          value: ConstTerm(42),
          fromAgent: 'q');
      expect(ctx.wp.lookupByIndex(i), isNotNull);
      expect(ctx.wp.globalizeEntryCount, 1);
      expect(valueAt(x), isNull);
    });

    // Implementation Notes, "Early messages": "the runtime holds such an early
    // assignment, keyed by its global name, and applies it when localization
    // creates the entry".
    test('an early value for a reader name is held until its entry exists', () {
      final name = GlobalName.reader('q', 5);
      ctx.handleMadAssignment(
          globalName: name, value: ConstTerm(42), fromAgent: 'q');
      expect(ctx.wp.findByRemote(name), isNull);

      final (x, _) = runtime.heap.allocateVariable();
      final i = ctx.wp.addGlobalizeEntry(x, 'q');
      ctx.handleMadAssignment(
          globalName: GlobalName.writer('p', i),
          value: StructTerm('f', [name.toTerm()]),
          fromAgent: 'q');
      final f = runtime.heap.derefAddr(x) as StructTerm;
      expect(valueAt((f.args.single as VarRef).addr), 42);
      expect(ctx.wp.findByRemote(name), isNull,
          reason: 'the entry is removed when its value is applied');
    });

    // A name is allocated once, "indices are never reused", so an entry made
    // twice for one name is a fault of the runtime.
    test('a second LocalizeEntry for one name is refused', () {
      final name = GlobalName.reader('q', 5);
      final (x, _) = runtime.heap.allocateVariable();
      final (y, _) = runtime.heap.allocateVariable();
      ctx.wp.addLocalizeEntry(x, name);
      expect(() => ctx.wp.addLocalizeEntry(y, name), throwsArgumentError);
      expect(ctx.wp.localizeEntryCount, 1);
      expect(ctx.wp.findByRemote(name)!.writerAddr, x);
    });

    test('global_send on a reader known already sends its value, once', () {
      final (x, xr) = runtime.heap.allocateVariable();
      final sent = <String>[];
      ctx.onMessageReady = (to, _) => sent.add(to);
      runtime.heap.bindVariable(x, ConstTerm(1));
      final g = globalize(
        variables: [TermVar.reader(xr, writerAddr: x)],
        localAgent: 'p',
        localIncarnation: 1,
        remoteAgent: 'q',
        table: ctx.wp,
        records: ctx.up,
        goals: ctx.globalSendRegistry,
      );
      ctx.registerGlobalSendSpawns(g.spawns);
      ctx.flushMessages();
      expect(sent, ['q']);
      ctx.flushMessages();
      expect(sent, ['q']);
    });

    test('removing an entry that is not there changes nothing', () {
      final (x, _) = runtime.heap.allocateVariable();
      final (y, _) = runtime.heap.allocateVariable();
      final i = ctx.wp.addGlobalizeEntry(x, 'q');
      ctx.wp.addLocalizeEntry(y, GlobalName.reader('q', 5));
      ctx.wp.removeGlobalizeEntry(i + 1);
      ctx.wp.removeLocalizeEntry(GlobalName.reader('q', 6));
      expect(ctx.wp.globalizeEntryCount, 1);
      expect(ctx.wp.localizeEntryCount, 1);
      ctx.wp.removeGlobalizeEntry(i);
      ctx.wp.removeGlobalizeEntry(i);
      expect(ctx.wp.globalizeEntryCount, 0);
    });
  });
}
