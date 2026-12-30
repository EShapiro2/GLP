/// The type checker refuses programs/tests/mad_w_clean.glp, so an agent of it
/// does not start.
///
/// Its goal bob_consumer(ch(S?, closed)) writes a constant at the Out of a
/// channel, which bob_consumer gives: mode inversions occur at most once on a
/// path that ends at a constant (TGLP, Definition "Well-Typed Clause",
/// condition 4).  Until condition 4 the program ran, and bob_consumer's first
/// clause failed on the constant against its head reader Out?.
/// mad_w_probe_test.dart is the same file with a writer at Out, and matches.
@Timeout.none
library;

import 'package:flutter_test/flutter_test.dart';

import 'isolate_agents.dart';
import 'programs_dir.dart';

void main() {
  test('an agent whose program writes a constant at the Out of a channel is '
      'refused by the type checker', () async {
    final programs = programsDir();
    final agents = IsolateAgents();
    addTearDown(agents.dispose);
    await agents.spawn(
        'bob', '$programs/tests/mad_w_clean.glp', '$programs/self.glp');
    await agents.ready();
    agents.start('bob');
    await expectLater(agents.settle(), throwsStateError);
    expect(agents.faults, hasLength(1));
    expect(agents.faults.single, contains('a second mode inversion at closed'));
    expect(agents.out['bob'], everyElement(isNot(contains('Started agent'))),
        reason: 'no goal of the program runs');
  });
}
