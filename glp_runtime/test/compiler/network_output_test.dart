/// A program sends to other agents by the output stream of its network channel
/// (TGLP modules.tex, "Type-Compatible Attestation Between Agents": "A program
/// sends a cold call only by writing msg(Q, T) on the output stream of this
/// channel: it has no goal of send_to_net or global_send.  The type of the
/// output stream is a subtype of the type of the input stream"; IGLP
/// madglp-spec.tex, Held Links: "the type of the network input stream has the
/// alternative pending_link(GlobalName, Key)").
@Timeout.none
library;

import 'dart:io';

import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/runtime/scheduler.dart' show ExecutionStatus;
import 'package:test/test.dart';

GlpEngine _engine() =>
    GlpEngine(rootSelfGlpPath: File('../programs/self.glp').absolute.path);

/// A program whose agent/2 has the network channel ([input], [output]).
String _agent(String input, String output) => '''
Msg   ::= ping ; pong.
Other ::= other.

exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel($input, $output)?).
agent(ch(_, []), ch(_, [])).
''';

Matcher _refused(List<String> parts) => throwsA(predicate(
    (e) => parts.every('$e'.contains), 'an error with each of $parts'));

void main() {
  group('a goal of the two predicates of the runtime is refused', () {
    for (final (sig, clause, goal) in [
      ('send_to_net/1', 'procedure p.\np :- send_to_net([]).\n',
          'send_to_net([])'),
      ('global_send/3', 'procedure p(Constant?, GlobalName?, Key?).\n'
          'p(X, N, K) :- global_send(X?, N?, K?).\n', 'global_send(1, 2, b)'),
    ]) {
      test('$sig in a clause', () {
        expect(
            () => _engine().loadSource(clause, filename: 'program'),
            _refused([sig, 'output stream of its network channel']));
      });

      test('$sig at the prompt', () async {
        final r = await _engine().runGoal(goal);
        expect(r.status, isNot(ExecutionStatus.succeeded));
        expect('${r.error}', contains('$sig is called by the runtime'));
      });
    }

    test('a procedure of the program that has the name send_to_net/1 is '
        'another procedure', () {
      expect(
          _engine().loadSource(
              'procedure send_to_net(Constant?).\nsend_to_net(_).\n'
              'procedure p.\np :- send_to_net(a).\n',
              filename: 'program'),
          isTrue);
    });
  });

  group('the network channel of agent/2', () {
    test('an input with pending_link, and an output that is a subtype of it',
        () {
      expect(
          _engine().loadSource(
              _agent('Stream(NetIn(Msg))', 'Stream(NetMsg(Msg))'),
              filename: 'program'),
          isTrue);
    });

    test('an input with no pending_link is refused', () {
      expect(
          () => _engine().loadSource(
              _agent('Stream(NetMsg(Msg))', 'Stream(NetMsg(Msg))'),
              filename: 'program'),
          _refused(['pending_link(GlobalName, Key)']));
    });

    test('an output that is no subtype of the input is refused', () {
      expect(
          () => _engine().loadSource(
              _agent('Stream(NetIn(Msg))', 'Stream(NetMsg(Other))'),
              filename: 'program'),
          _refused(['subtype']));
    });
  });
}
