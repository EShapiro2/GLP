/// The REPL's :boot, :wan and :unwan.
///
/// IGLP, Implementation Notes, "Simulation realisation", working copy
/// 73c9e12 of the revision Udi approved on 2026-12-04 06:46 UTC: "Under
/// :boot the agents run until the next :boot or :quit, and the REPL does
/// each of these meanwhile, the agents quiescent before its prompt returns.
/// :wan P Q and :unwan P Q add and remove the pair of P and Q".  Alice
/// declares reachable(S) at her start and tells her person each reach, with
/// what peer_address/2 answers for bob: address(bob) while the two are a pair
/// of the WAN relation.  Bob is adjacent to alice, so a pair added is a second
/// session with him and no reach (IGLP 7a3a34b, the paragraph after
/// Definition "Seam Predicates"; audit issue 305); :crash carol and
/// :restart carol end carol's session with her and make it again, so each
/// shows in her lines, with bob's address as :wan and :unwan left the
/// relation, before the REPL reports it settled.
@Timeout.none
library;

import 'dart:convert';
import 'dart:io';

import 'package:test/test.dart';

const _boot = '''
procedure boot.
boot :- agent(ch(_?, _), ch(_?, _))@alice, say(alice, ch(_?, _))@alice, agent(ch(_?, _), ch(_?, _))@bob, say(bob, ch(_?, _))@bob, agent(ch(_?, _), ch(_?, _))@carol, say(carol, ch(_?, _))@carol.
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
start([P | _]) :- otherwise | quiet(P?).
start([]).

procedure quiet(Constant?).
quiet(_).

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
    const cycle = ':crash carol\n:restart carol\n';
    final out = await _repl(':wan alice bob\n'
        ':boot $bootPath\n'
        ':wan alice bob\n$cycle'
        ':unwan bob alice\n$cycle'
        ':wan alice zed\n'
        ':wan alice\n'
        ':boot $bootPath\n'
        ':unwan alice bob\n$cycle'
        ':wan alice bob\n$cycle'
        ':quit\n');

    var from = 0;
    void then(String s) {
      final i = out.indexOf(s, from);
      expect(i, isNonNegative, reason: 'missing "$s" after $from in:\n$out');
      from = i + s.length;
    }

    void cycled(String address) {
      then('[alice] note(lost(carol), $address)');
      then('✓ carol crashed; settled');
      then('[alice] note(connected(carol), $address)');
      then('✓ carol restarted; settled');
    }

    then('No boot is running: :wan acts on the agents of a :boot');
    then('[alice] note(connected(bob), none)');
    then('✓ Boot settled: 3 agents (alice, bob, carol)');
    then('✓ WAN pair alice, bob added; settled');
    cycled('address(bob)');
    then('✓ WAN pair bob, alice removed; settled');
    cycled('none');
    then('No agent zed in the running boot');
    then('Usage: :wan <agent> <agent>');
    then('[alice] note(connected(bob), none)');
    then('✓ Boot settled: 3 agents (alice, bob, carol)');
    // The new boot starts with the WAN relation empty.
    then('✓ WAN pair alice, bob removed; settled');
    cycled('none');
    then('✓ WAN pair alice, bob added; settled');
    cycled('address(bob)');
    then('Goodbye!');
    // One connected(bob) at each boot: a pair added or removed is no reach.
    expect('note(connected(bob)'.allMatches(out).length, 2, reason: out);
    expect(out, isNot(contains('note(lost(bob)')), reason: out);
    expect(out, isNot(contains('failed')), reason: out);
  }, timeout: Timeout.none);
}
