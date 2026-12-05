/// The REPL's :exit, :crash and :restart.
///
/// IGLP eb40e65, Implementation Notes, "Simulation realisation": "Under
/// :boot the agents run until the next :boot or :quit, and the REPL does
/// each of these while they run, the agents being quiescent before its
/// prompt returns.  ...  The commands :exit P, :crash P and :restart P end
/// the agent P by a graceful exit, end it by a crash, and restart it."
/// Alice and bob each declare reachable(S) and tell their person each reach;
/// alice says `up` when she boots.  The pair of alice and bob is added to the
/// WAN relation, so alice's end and restart show in bob's lines, and her
/// restart from her saved state, or afresh, in hers.
@Timeout.none
library;

import 'dart:convert';
import 'dart:io';

import 'package:test/test.dart';

const _boot = '''
procedure boot.
boot :- agent(ch(_?, _), ch(_?, _))@alice, say(alice, ch(_?, _))@alice, agent(ch(_?, _), ch(_?, _))@bob, say(bob, ch(_?, _))@bob.
exported procedure say(Constant?, Channel(Stream(Constant), Stream(Constant))?).
say(P, ch(_, [P?])).
''';

const _program = '''
EcMsg ::= poke.

exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetMsg(EcMsg)), Stream(NetMsg(EcMsg)))?).
agent(ch(In, []), ch(_, [])) :- start(In?).

procedure start(Stream(Constant)?).
start([alice | _]) :- send_to_user([up]), declare(reachable(S)), watch(S?).
start([bob | _]) :- declare(reachable(S)), watch(S?).
start([]).

procedure watch(Stream(Reach)?).
watch([R | S]) :- ground(R?) | send_to_user([R?]), watch(S?).
watch([]).
''';

/// Run the REPL on [input], returning what it printed.
Future<String> _repl(String input) async {
  final repl = await Process.start(
      Platform.resolvedExecutable, ['bin/glp_repl.dart']);
  repl.stdin.write(input);
  await repl.stdin.close();
  final err = repl.stderr.transform(utf8.decoder).join();
  final out = await repl.stdout.transform(utf8.decoder).join();
  await repl.exitCode;
  return '$out${await err}';
}

void main() {
  late String bootPath;

  setUp(() {
    final dir = Directory('../programs/tests').createTempSync('glp_repl_ecr_');
    addTearDown(() {
      if (dir.existsSync()) dir.deleteSync(recursive: true);
    });
    Directory('${dir.path}/wan').createSync();
    File('${dir.path}/wan/self.glp').writeAsStringSync(_program);
    bootPath = File('${dir.path}/wan_boot.glp').absolute.path;
    File(bootPath).writeAsStringSync(_boot);
  });

  test(':exit, :crash and :restart act on an agent of the running boot, the '
      'agents quiescent before the prompt returns', () async {
    final out = await _repl(':exit alice\n'
        ':boot $bootPath\n'
        ':wan alice bob\n'
        ':exit alice\n'
        ':exit alice\n'
        ':restart alice\n'
        ':crash alice\n'
        ':restart alice\n'
        ':restart alice\n'
        ':crash zed\n'
        ':quit\n');

    int at(String s, [int from = 0]) {
      final i = out.indexOf(s, from);
      expect(i, isNonNegative, reason: 'missing "$s" after $from in:\n$out');
      return i;
    }

    final noBoot =
        at('No boot is running: :exit acts on the agents of a :boot');
    final booted = at('✓ Boot settled: 2 agents (alice, bob)', noBoot);
    final added = at('✓ WAN pair alice, bob added; settled', booted);
    final lost = at('[bob] lost(alice)', added);
    final exited = at('✓ alice exited gracefully, its state saved; settled', lost);
    final twice = at(':exit failed: Bad state: agent alice has ended already',
        exited);
    final back = at('[bob] connected(alice)', twice);
    final restarted = at('✓ alice restarted; settled', back);
    expect(out.substring(twice, restarted), isNot(contains('[alice] up')),
        reason: 'restarted from her saved state, alice is not booted again');
    final lost2 = at('[bob] lost(alice)', restarted);
    final crashed = at('✓ alice crashed; settled', lost2);
    final up = at('[alice] up', crashed);
    final restarted2 = at('✓ alice restarted; settled', up);
    final running = at(':restart failed: Bad state: agent alice runs',
        restarted2);
    at('No agent zed in the running boot', running);
    expect('[alice] up'.allMatches(out).length, 2,
        reason: 'booted at the boot and afresh after the crash');
    at('Goodbye!', running);
  }, timeout: Timeout.none);
}
