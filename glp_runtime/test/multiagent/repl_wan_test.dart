/// The REPL's :boot, :wan and :unwan.
///
/// IGLP, Implementation Notes, "Simulation realisation", working copy
/// 73c9e12 of the revision Udi approved on 2026-12-04 06:46 UTC: "Under
/// :boot the agents run until the next :boot or :quit, and the REPL does
/// each of these meanwhile, the agents quiescent before its prompt returns.
/// :wan P Q and :unwan P Q add and remove the pair of P and Q".  Alice
/// declares reachable(S) at her start and tells her person each reach, with
/// what peer_address/2 answers for bob, so each :wan and :unwan shows in her
/// lines before the REPL reports it settled.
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
RwMsg ::= poke.
RwNote ::= note(Reach, PeerAddress).

exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetMsg(RwMsg)), Stream(NetMsg(RwMsg)))?).
agent(ch(In, []), ch(_, [])) :- start(In?).

procedure start(Stream(Constant)?).
start([alice | _]) :- declare(reachable(S)), watch(S?).
start([bob | _]).
start([]).

procedure watch(Stream(Reach)?).
watch([R | S]) :- ground(R?) | peer_address(bob, B), send_to_user([note(R?, B?)]), watch(S?).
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
    final dir = Directory('../programs/tests').createTempSync('glp_repl_wan_');
    addTearDown(() {
      if (dir.existsSync()) dir.deleteSync(recursive: true);
    });
    Directory('${dir.path}/wan').createSync();
    File('${dir.path}/wan/self.glp').writeAsStringSync(_program);
    bootPath = File('${dir.path}/wan_boot.glp').absolute.path;
    File(bootPath).writeAsStringSync(_boot);
  });

  test(':wan and :unwan act on the running boot, which runs until the next '
      ':boot or :quit, the agents quiescent before the prompt returns',
      () async {
    final out = await _repl(':wan alice bob\n'
        ':boot $bootPath\n'
        ':wan alice bob\n'
        ':unwan bob alice\n'
        ':wan alice zed\n'
        ':wan alice\n'
        ':boot $bootPath\n'
        ':unwan alice bob\n'
        ':wan alice bob\n'
        ':quit\n');

    int at(String s, [int from = 0]) {
      final i = out.indexOf(s, from);
      expect(i, isNonNegative, reason: 'missing "$s" after $from in:\n$out');
      return i;
    }

    final noBoot = at('No boot is running: :wan acts on the agents of a :boot');
    final booted = at('✓ Boot settled: 2 agents (alice, bob)', noBoot);
    final connected = at('[alice] note(connected(bob), address(bob))', booted);
    final added = at('✓ WAN pair alice, bob added; settled', connected);
    final lost = at('[alice] note(lost(bob), none)', added);
    final removed = at('✓ WAN pair bob, alice removed; settled', lost);
    final noAgent = at('No agent zed in the running boot', removed);
    final usage = at('Usage: :wan <agent> <agent>', noAgent);
    final booted2 = at('✓ Boot settled: 2 agents (alice, bob)', usage);
    final removed2 = at('✓ WAN pair alice, bob removed; settled', booted2);
    expect(out.substring(booted2, removed2), isNot(contains('note(')),
        reason: 'the new boot starts with the WAN relation empty, so the '
            'removal of a pair not in it reports nothing');
    final connected2 =
        at('[alice] note(connected(bob), address(bob))', removed2);
    at('✓ WAN pair alice, bob added; settled', connected2);
    at('Goodbye!', connected2);
    expect(out, isNot(contains('failed')), reason: out);
  }, timeout: Timeout.none);
}
