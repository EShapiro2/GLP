/// End-to-End madGLP Scenario Tests
///
/// Validates the complete madGLP implementation with realistic multi-agent
/// scenarios.  Their group names number the sections of the retired
/// madGLP-spec.md; the client-monitor and friend-mediated introduction
/// scenarios and both ends of a pair exported are IGLP app:madglp-trace
/// (Detailed madGLP Example Traces) and Lemma Both Ends Exported.

import 'package:test/test.dart';
import 'package:glp_runtime/runtime/runtime.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:glp_runtime/multiagent/mad_context.dart';
import 'package:glp_runtime/multiagent/mad_helpers.dart';

void main() {
  group('Section 10.1: Direct Communication (Client-Monitor)', () {
    test('p sends stream X to q, p assigns X := [add|Xs1], q receives', () {
      // Corrected definitions:
      // p sends Xs? (reader) to q. p assigns Xs, gs fires, q receives.
      // Globalize reader Xs? → spawn gs(Xs?, _r(p,1), q), no entry
      // Localize _r(p,1) at q → entry (Z_q, p, 1), use Z_q? (reader)

      final runtimeP = GlpRuntime();
      final runtimeQ = GlpRuntime();
      final ctxP = MadContext(agentId: 'p', runtime: runtimeP);
      final ctxQ = MadContext(agentId: 'q', runtime: runtimeQ);

      // p creates stream variable (Xs, Xs?)
      final (writerXs, readerXs) = runtimeP.heap.allocateVariable();
      // p also creates Xs1 for the tail
      final (writerXs1, readerXs1) = runtimeP.heap.allocateVariable();

      // Globalize Xs? (reader) at p for q:
      // - spawns global_send(Xs?, _r(p,1), q)
      // - no entry
      final globalizeResult = globalize(
        variables: [TermVar.reader(readerXs, writerAddr: writerXs)],
        localAgent: 'p',
        localIncarnation: 1,
        remoteAgent: 'q',
        table: ctxP.wp,
        records: ctxP.up,
        goals: ctxP.globalSendRegistry,
      );
      expect(globalizeResult.spawns.length, 1); // spawn for reader
      expect(ctxP.wp.globalizeEntryCount, 0); // no entry
      ctxP.registerGlobalSendSpawns(globalizeResult.spawns);

      // q localizes _r(p,1)
      // - entry (Z_q, p, 1)
      // - returns Z_q? (reader)
      final localizeResult = localize(
        globalNames: globalizeResult.globalNames,
        localAgent: 'q',
        fromAgent: 'p',
        table: ctxQ.wp,
        records: ctxQ.up,
        goals: ctxQ.globalSendRegistry,
        localIncarnation: 1,
        freshAddrAllocator: () => runtimeQ.heap.allocateVariable(),
      );
      expect(localizeResult.useReader[0], true); // q gets reader
      final writerZq = localizeResult.freshPairs[0].writerAddr;

      // Message routing: p -> q
      ctxP.onMessageReady = (dest, msg) {
        if (dest == 'q') {
          // q receives _r(p,1) := [add|Xs1]
          ctxQ.handleMadAssignment(
            globalName: globalizeResult.globalNames[0], // _r(p,1)
            value: StructTerm('.', [ConstTerm('add'), VarRef(readerXs1)]),
            fromAgent: 'p',
          );
        }
      };

      // p assigns Xs := [add|Xs1] (represented as cons cell)
      final streamValue = StructTerm('.', [ConstTerm('add'), VarRef(readerXs1)]);
      runtimeP.heap.bindVariable(writerXs, streamValue);

      // Trigger the global_send goal
      ctxP.onWriterBound(writerXs, streamValue);
      ctxP.flushMessages();

      // Verify q received [add|...]
      final derefed = runtimeQ.heap.derefAddr(writerZq);
      expect(derefed, isA<StructTerm>());
      final list = derefed as StructTerm;
      expect(list.functor, '.');
      expect(list.args[0], isA<ConstTerm>());
      expect((list.args[0] as ConstTerm).value, 'add');
    });
  });

  group('Section 10.2: Return Value Scenario', () {
    test('p sends [value(V?)|...] to q, q assigns V_q := Sum, p receives Sum', () {
      // Corrected definitions:
      // p sends V (writer) to q. q assigns V_q, gs fires, p receives.
      // Globalize writer V → entry (V, q) at index 1, no spawn
      // Localize _w(p,1) at q → spawn gs(V_q?, _w(p,1), p), use V_q (writer)

      final runtimeP = GlpRuntime();
      final runtimeQ = GlpRuntime();
      final ctxP = MadContext(agentId: 'p', runtime: runtimeP);
      final ctxQ = MadContext(agentId: 'q', runtime: runtimeQ);

      // p creates V (for return value)
      final (writerV, readerV) = runtimeP.heap.allocateVariable();

      // p globalizes V (writer) - creates entry, no spawn
      final globalizeResult = globalize(
        variables: [TermVar.writer(writerV, readerAddr: readerV)],
        localAgent: 'p',
        localIncarnation: 1,
        remoteAgent: 'q',
        table: ctxP.wp,
        records: ctxP.up,
        goals: ctxP.globalSendRegistry,
      );

      expect(ctxP.wp.lookupByIndex(1), isNotNull); // Entry at index 1
      expect(globalizeResult.spawns, isEmpty); // No spawn for writer

      // q localizes _w(p,1) - gets writer, spawns global_send
      final localizeResult = localize(
        globalNames: globalizeResult.globalNames,
        localAgent: 'q',
        fromAgent: 'p',
        table: ctxQ.wp,
        records: ctxQ.up,
        goals: ctxQ.globalSendRegistry,
        localIncarnation: 1,
        freshAddrAllocator: () => runtimeQ.heap.allocateVariable(),
      );
      ctxQ.registerGlobalSendSpawns(localizeResult.spawns);

      expect(localizeResult.useReader[0], false); // q gets writer
      final writerVq = localizeResult.freshPairs[0].writerAddr;

      // Message routing: q -> p
      ctxQ.onMessageReady = (dest, msg) {
        if (dest == 'p') {
          ctxP.handleMadAssignment(
            globalName: globalizeResult.globalNames[0], // _w(p,1)
            value: ConstTerm(100), // Sum = 100
            fromAgent: 'q',
          );
        }
      };

      // q assigns V_q := 100 (the sum)
      runtimeQ.heap.bindVariable(writerVq, ConstTerm(100));

      // Trigger the global_send goal at q
      ctxQ.onWriterBound(writerVq, ConstTerm(100));
      ctxQ.flushMessages();

      // Verify p received the return value
      final derefed = runtimeP.heap.derefAddr(writerV);
      expect(derefed, isA<ConstTerm>());
      expect((derefed as ConstTerm).value, 100);
    });
  });

  group('Section 10.3: Friend-Mediated Introduction', () {
    test('Bob forwards X from Alice to Charlie, Charlie assigns, Alice receives', () {
      // Corrected scenario per spec Section 10.3:
      // - Bob creates (X, X?)
      // - Bob sends X? (reader) to Alice → gs at Bob, entry at Alice
      // - Bob sends X (writer) to Charlie → entry at Bob, gs at Charlie
      // - Charlie assigns X_c := T
      // - Charlie's gs fires → sends _w(bob,1) := T to Bob
      // - Bob binds X, X? becomes known
      // - Bob's gs fires → sends _r(bob,2) := T to Alice
      // - Alice binds Z, Z? becomes known

      final runtimeAlice = GlpRuntime();
      final runtimeBob = GlpRuntime();
      final runtimeCharlie = GlpRuntime();
      final ctxAlice = MadContext(agentId: 'alice', runtime: runtimeAlice);
      final ctxBob = MadContext(agentId: 'bob', runtime: runtimeBob);
      final ctxCharlie = MadContext(agentId: 'charlie', runtime: runtimeCharlie);

      // Bob creates X
      final (writerXBob, readerXBob) = runtimeBob.heap.allocateVariable();

      // === Bob -> Alice: Bob globalizes X? (reader) ===
      // Corrected: reader → spawn gs(X?, _r(bob,1), alice), no entry
      final bobToAliceGlobal = globalize(
        variables: [TermVar.reader(readerXBob, writerAddr: writerXBob)],
        localAgent: 'bob',
        localIncarnation: 1,
        remoteAgent: 'alice',
        table: ctxBob.wp,
        records: ctxBob.up,
        goals: ctxBob.globalSendRegistry,
      );
      expect(bobToAliceGlobal.spawns.length, 1); // gs for reader
      expect(ctxBob.wp.globalizeEntryCount, 0); // no entry
      ctxBob.registerGlobalSendSpawns(bobToAliceGlobal.spawns);

      // Alice localizes _r(bob,1) → entry (Z_a, bob, 1), gets Z_a? (reader)
      final aliceFromBob = localize(
        globalNames: bobToAliceGlobal.globalNames,
        localAgent: 'alice',
        fromAgent: 'bob',
        table: ctxAlice.wp,
        records: ctxAlice.up,
        goals: ctxAlice.globalSendRegistry,
        localIncarnation: 1,
        freshAddrAllocator: () => runtimeAlice.heap.allocateVariable(),
      );
      expect(aliceFromBob.useReader[0], true); // Alice gets reader
      expect(aliceFromBob.spawns, isEmpty); // no spawn for _r
      final writerZAlice = aliceFromBob.freshPairs[0].writerAddr;

      // === Bob -> Charlie: Bob globalizes X (writer) ===
      // Corrected: writer → entry (X, charlie) at index 2, no spawn
      final bobToCharlieGlobal = globalize(
        variables: [TermVar.writer(writerXBob, readerAddr: readerXBob)],
        localAgent: 'bob',
        localIncarnation: 1,
        remoteAgent: 'charlie',
        table: ctxBob.wp,
        records: ctxBob.up,
        goals: ctxBob.globalSendRegistry,
      );
      expect(bobToCharlieGlobal.spawns, isEmpty); // No spawn for writer
      expect(ctxBob.wp.globalizeEntryCount, 1); // entry at index 2

      // Charlie localizes _w(bob,2) → spawn gs(Y_c?, _w(bob,2), bob), gets Y_c (writer)
      final charlieFromBob = localize(
        globalNames: bobToCharlieGlobal.globalNames,
        localAgent: 'charlie',
        fromAgent: 'bob',
        table: ctxCharlie.wp,
        records: ctxCharlie.up,
        goals: ctxCharlie.globalSendRegistry,
        localIncarnation: 1,
        freshAddrAllocator: () => runtimeCharlie.heap.allocateVariable(),
      );
      ctxCharlie.registerGlobalSendSpawns(charlieFromBob.spawns);

      expect(charlieFromBob.useReader[0], false); // Charlie gets writer
      expect(charlieFromBob.spawns.length, 1); // Spawn for _w(bob,2)
      final writerYCharlie = charlieFromBob.freshPairs[0].writerAddr;

      // === Message routing ===
      // Charlie -> Bob: _w(bob,2) := T
      // Bob -> Alice: _r(bob,1) := T (after Bob's gs fires)

      ctxCharlie.onMessageReady = (dest, msg) {
        if (dest == 'bob') {
          // Bob receives _w(bob,2) := T → GlobalizeEntry lookup
          ctxBob.handleMadAssignment(
            globalName: bobToCharlieGlobal.globalNames[0], // _w(bob,2)
            value: ConstTerm('hello_from_charlie'),
            fromAgent: 'charlie',
          );
          // handleMadAssignment binds writerXBob
          // Now Bob's global_send(X?, _r(bob,1), alice) should fire
          ctxBob.onWriterBound(writerXBob, ConstTerm('hello_from_charlie'));
          ctxBob.flushMessages();
        }
      };

      ctxBob.onMessageReady = (dest, msg) {
        if (dest == 'alice') {
          // Alice receives _r(bob,1) := T → LocalizeEntry search
          ctxAlice.handleMadAssignment(
            globalName: bobToAliceGlobal.globalNames[0], // _r(bob,1)
            value: ConstTerm('hello_from_charlie'),
            fromAgent: 'bob',
          );
        }
      };

      // Charlie assigns Y_c := 'hello_from_charlie'
      runtimeCharlie.heap.bindVariable(writerYCharlie, ConstTerm('hello_from_charlie'));
      ctxCharlie.onWriterBound(writerYCharlie, ConstTerm('hello_from_charlie'));
      ctxCharlie.flushMessages();

      // Verify Alice received the value
      final derefed = runtimeAlice.heap.derefAddr(writerZAlice);
      expect(derefed, isA<ConstTerm>());
      expect((derefed as ConstTerm).value, 'hello_from_charlie');
    });
  });

  group('Section 5.4: Both Ends Exported', () {
    // p exports X to q and X? to r (the end of the proof of Lemma "Both Ends
    // Exported"): "the value of X goes through the pair of p. It comes to the
    // entry of p, so X? becomes known at p. Then the goal global_send of p
    // sends the value on."  Both names go to q in anchored_links_test and
    // writer_forwarding_test, where q joins them.
    test('p exports X to q and X? to r, q assigns Y_q := T, T flows to r '
        'through p', () {
      final runtimeP = GlpRuntime();
      final runtimeQ = GlpRuntime();
      final runtimeR = GlpRuntime();
      final ctxP = MadContext(agentId: 'p', runtime: runtimeP);
      final ctxQ = MadContext(agentId: 'q', runtime: runtimeQ);
      final ctxR = MadContext(agentId: 'r', runtime: runtimeR);
      final contexts = {'p': ctxP, 'q': ctxQ, 'r': ctxR};
      for (final MapEntry(key: from, value: ctx) in contexts.entries) {
        ctx.onMessageReady = (dest, msg) => contexts[dest]!
            .handleIncomingPayload(payload: msg.payload, fromAgent: from);
      }

      final (writerX, readerX) = runtimeP.heap.allocateVariable();
      GlobalName export(TermVar v, String to) {
        final result = globalize(
          variables: [v],
          localAgent: 'p',
          localIncarnation: 1,
          remoteAgent: to,
          table: ctxP.wp,
          records: ctxP.up,
          goals: ctxP.globalSendRegistry,
        );
        ctxP.registerGlobalSendSpawns(result.spawns);
        return result.globalNames.single;
      }

      FreshPair import(MadContext ctx, GlobalName name) {
        final result = localize(
          globalNames: [name],
          localAgent: ctx.agentId,
          fromAgent: 'p',
          table: ctx.wp,
          records: ctx.up,
          goals: ctx.globalSendRegistry,
          localIncarnation: 1,
          freshAddrAllocator: () => ctx.runtime.heap.allocateVariable(),
        );
        ctx.registerGlobalSendSpawns(result.spawns);
        return result.freshPairs.single;
      }

      // "So the names of the two ends of a pair that p has exported have one
      // index" (Definition "Globalize").
      final w = export(TermVar.writer(writerX, readerAddr: readerX), 'q');
      final r = export(TermVar.reader(readerX, writerAddr: writerX), 'r');
      expect(w, GlobalName.writer('p', 1));
      expect(r, GlobalName.reader('p', 1));
      final yq = import(ctxQ, w);
      final zr = import(ctxR, r);

      runtimeQ.heap.bindVariable(yq.writerAddr, ConstTerm('value_from_q'));
      for (var i = 0; i < 3; i++) {
        for (final ctx in contexts.values) {
          ctx.flushMessages();
        }
      }

      expect((runtimeP.heap.derefAddr(writerX) as ConstTerm).value,
          'value_from_q');
      expect((runtimeR.heap.derefAddr(zr.readerAddr) as ConstTerm).value,
          'value_from_q');
      expect(ctxP.wp.globalizeEntryCount, 0);
      expect(ctxP.globalSendRegistry.pendingCount, 0);
      expect(ctxP.pendingReaderValueCount, 0);
      expect(ctxR.wp.localizeEntryCount, 0);
    });
  });
}
