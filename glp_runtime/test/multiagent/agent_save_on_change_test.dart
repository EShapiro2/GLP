/// The agent's state is also saved after a cycle that changed it, where the
/// host asks for it ([AgentRuntime.saveOnChange]), besides the save on going
/// to the background, which is as it was.  This implements the proposal of
/// audit issue udi-shapiro/Grassroots-Audit#322, pending Udi's ruling on it
/// for IGLP (Dan, 2026-12-20): IGLP's Implementation Notes, "Persistence",
/// save the state "when the application goes to the background ... and at no
/// other time", and a phone killed 50 ms after Home lost both its friendships
/// (device run 13).
///
/// What a save keeps is the state the Persistence note lists, the bytes of
/// [AgentRuntime]'s snapshot; a cycle changed it where the snapshot taken at
/// its end differs from the last one handed to the store.  Saves never
/// overlap: one asked for while one runs is folded into one more save after
/// it.  A failed save is as today: the store keeps the state saved before it,
/// and the failure is reported on onLog as `[ERROR]`.
///
/// Every wait here is on an event: a completer the test's store completes, or
/// [AgentRuntime.stored]; no clock decides a test.
@Timeout.none
library;

import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:test/test.dart';
import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart' show PubKey;
import 'package:glp_runtime/multiagent/simulation_network.dart';
import 'package:glp_runtime/runtime/terms.dart';

/// `k` keeps the people its person befriends, each act a name, and shows them
/// on `refresh`, which the runtime grants at a restart from the store.
const String _people = r'''
Shown ::= friends(List(Constant)).

exported procedure agent(Channel(Stream(Constant), Stream(Shown))?, Channel(Stream(NetMsg(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(In, []), ch(_, [])) :- people(In?, []).

procedure people(Stream(Constant)?, List(Constant)?).
people([refresh | In], Fs) :- ground(Fs?) | send_to_user([friends(Fs?)]), people(In?, Fs?).
people([bob | In], Fs) :- people(In?, [bob | Fs?]).
people([carol | In], Fs) :- people(In?, [carol | Fs?]).
people([dave | In], Fs) :- people(In?, [dave | Fs?]).
people([], _).
''';

/// A store in memory that counts the saves asked of it and the most running
/// at once, completes [nextCall] when a save is asked of it, and, while
/// [gated], holds each save until the test completes its gate.
class _TestStore extends MemoryAgentStateStore {
  /// The saves asked of the store, kept or not.
  int calls = 0;
  int _running = 0;

  /// The most saves running at once.
  int mostAtOnce = 0;

  bool gated = false;

  /// The gate of each save asked while [gated], in order.
  final List<Completer<void>> gates = [];

  Completer<void> _called = Completer<void>();

  /// Completes when the next save is asked of the store.
  Future<void> get nextCall => _called.future;

  /// Told when a save asked of the store has been kept.
  void Function()? onKept;

  @override
  Future<void> save(Uint8List state) async {
    calls++;
    _running++;
    if (_running > mostAtOnce) mostAtOnce = _running;
    final called = _called;
    _called = Completer<void>();
    try {
      final gate = Completer<void>();
      if (gated) gates.add(gate);
      called.complete();
      if (gated) await gate.future;
      await super.save(state);
      onKept?.call();
    } finally {
      _running--;
    }
  }
}

void main() {
  late Directory dir;
  late String people;
  late String root;

  setUpAll(() {
    // Under the root, so the program's scope holds the root self.glp
    // (agent_restart_test.dart).
    dir = Directory('../programs/tests').createTempSync('glp_save_change_');
    people = '${dir.path}/people.glp';
    File(people).writeAsStringSync(_people);
    root = File('../programs/self.glp').absolute.path;
  });
  tearDownAll(() => dir.deleteSync(recursive: true));

  final out = <String>[];
  final logs = <String>[];
  setUp(() {
    out.clear();
    logs.clear();
  });

  AgentRuntime host(AgentStateStore store, ({PubKey pub, Uint8List priv}) kp,
      {bool saveOnChange = true}) {
    final agent = AgentRuntime(
      agentId: 'k',
      program: people,
      rootSelfGlpPath: root,
      keyPair: kp,
      stateStore: store,
      saveOnChange: saveOnChange,
    );
    agent.onOutput = out.add;
    agent.onLog = (_, m) => logs.add(m);
    agent.onSendMadMessage = (to, payload) async {};
    return agent;
  }

  /// What the agent last showed its person.
  List<String> shown() => [for (final l in out) if (l.startsWith('< ')) l];

  test('a befriending is kept once its cycle ends: a restart from the store, '
      'with no going to the background, shows it', () async {
    final kp = generateKeyPair();
    final store = _TestStore();
    final k1 = host(store, kp);
    await k1.initialize();
    await k1.injectUserInput(ConstTerm('bob'));
    await k1.stored;
    expect(store.saves, greaterThan(0),
        reason: 'the cycle that befriended bob asked for a save');
    // The application is killed: no save on going to the background.
    k1.dispose();

    final k2 = host(store, kp);
    await k2.initialize();
    expect(k2.firstStart, isFalse,
        reason: 'the agent goes on from the state the store holds');
    expect(shown(), ['< friends([bob])'],
        reason: 'the refresh granted at the restart shows bob');
  });

  test('a burst of changing cycles while a save runs is folded into one more '
      'save after it, and the cycles do not wait for the save', () async {
    final kp = generateKeyPair();
    final store = _TestStore()..gated = true;
    final k1 = host(store, kp);
    final first = store.nextCall;
    await k1.initialize();
    await first;
    expect(store.calls, 1, reason: 'the boot changed the state');

    // Three changing cycles, each complete while the first save is held.
    await k1.injectUserInput(ConstTerm('bob'));
    await k1.injectUserInput(ConstTerm('carol'));
    await k1.injectUserInput(ConstTerm('dave'));
    expect(store.calls, 1, reason: 'no save starts while one runs');

    expect(k1.snapshots, 1,
        reason: 'no cycle that ends while a save runs serializes the state '
            '(fix round 1, review I2)');

    final second = store.nextCall;
    store.gates[0].complete();
    await second;
    expect(store.calls, 2,
        reason: 'the three are folded into one more save');
    expect(k1.snapshots, 2,
        reason: 'one snapshot, taken between cycles once the first save '
            'ended, holds all three');
    store.gates[1].complete();
    await k1.stored;
    expect(store.calls, 2, reason: 'a burst costs at most two writes');
    expect(store.saves, 2);
    expect(store.mostAtOnce, 1, reason: 'saves never overlap');
    k1.dispose();

    store.gated = false;
    final k2 = host(store, kp, saveOnChange: false);
    await k2.initialize();
    expect(shown(), ['< friends([dave, carol, bob])'],
        reason: 'the one more save holds the last cycle of the burst');
  });

  test('a cycle that changes nothing writes nothing', () async {
    final kp = generateKeyPair();
    final store = _TestStore();
    final k1 = host(store, kp);
    await k1.initialize();
    await k1.injectUserInput(ConstTerm('bob'));
    await k1.stored;
    final before = store.calls;
    expect(before, greaterThan(0));

    // A message the agent cannot read: its cycle reports it and changes
    // nothing.
    await k1.onMadMessageReceived('j', Uint8List.fromList([0, 1, 2]),
        messageId: 'unreadable');
    await k1.stored;
    expect(logs.where((l) => l.startsWith('MAD_ERROR')), isNotEmpty,
        reason: 'the cycle was taken');
    expect(store.calls, before, reason: 'nothing changed, nothing written');

    // The next cycle that changes the state is saved.
    await k1.injectUserInput(ConstTerm('carol'));
    await k1.stored;
    expect(store.calls, before + 1);
  });

  test('without saveOnChange the state is saved on going to the background '
      'alone, as before', () async {
    final store = _TestStore();
    final k1 = host(store, generateKeyPair(), saveOnChange: false);
    await k1.initialize();
    await k1.injectUserInput(ConstTerm('bob'));
    await k1.stored;
    expect(store.calls, 0);
    expect(await k1.save(), isTrue);
    expect(store.calls, 1);
  });

  test('a save asked for after a change that fails is as a failed save today: '
      'reported as [ERROR], the store keeping the state saved before it; the '
      'next change is saved', () async {
    final kp = generateKeyPair();
    final store = _TestStore();
    final k1 = host(store, kp);
    await k1.initialize();
    await k1.injectUserInput(ConstTerm('bob'));
    await k1.stored;
    final kept = Uint8List.fromList((await store.load())!);
    final saves = store.saves;

    store.failNextSaves = 1;
    await k1.injectUserInput(ConstTerm('carol'));
    await k1.stored;
    expect(logs.where((l) => l.startsWith('[ERROR]')), hasLength(1));
    expect(store.saves, saves);
    expect(await store.load(), kept,
        reason: 'the store keeps the state saved before it');

    await k1.injectUserInput(ConstTerm('dave'));
    await k1.stored;
    expect(store.saves, saves + 1);
    k1.dispose();

    final k2 = host(store, kp, saveOnChange: false);
    await k2.initialize();
    expect(shown(), ['< friends([dave, carol, bob])']);
  });

  test('the save on going to the background waits for a save running after a '
      'change, never overlapping it, and keeps the latest state', () async {
    final kp = generateKeyPair();
    final store = _TestStore()..gated = true;
    final k1 = host(store, kp);
    final first = store.nextCall;
    await k1.initialize();
    await first;
    await k1.injectUserInput(ConstTerm('bob'));

    final second = store.nextCall;
    final saving = k1.save();
    store.gates[0].complete();
    await second;
    expect(store.mostAtOnce, 1);
    store.gates[1].complete();
    expect(await saving, isTrue);
    await k1.stored;
    expect(store.calls, 2,
        reason: 'the save on going to the background supersedes the one '
            'folded');
    expect(store.running, isFalse,
        reason: 'the save on going to the background clears the running mark');
    k1.dispose();

    store.gated = false;
    final k2 = host(store, kp, saveOnChange: false);
    await k2.initialize();
    expect(k2.restartedAfterCrash, isFalse);
    expect(shown(), ['< friends([bob])']);
  });

  // Fix round 1 (review of 6b83b9511).

  test('a save that fails while changes wait is followed by one more save '
      'of the latest state (review M8)', () async {
    final kp = generateKeyPair();
    final store = _TestStore()..gated = true;
    final k1 = host(store, kp);
    final first = store.nextCall;
    await k1.initialize();
    await first;
    await k1.injectUserInput(ConstTerm('bob'));
    store.failNextSaves = 1;
    final second = store.nextCall;
    store.gates[0].complete();
    await second;
    expect(logs.where((l) => l.startsWith('[ERROR]')), hasLength(1));
    store.gates[1].complete();
    await k1.stored;
    expect(store.calls, 2);
    expect(store.saves, 1);
    await k1.dispose();

    store.gated = false;
    final k2 = host(store, kp, saveOnChange: false);
    await k2.initialize();
    expect(shown(), ['< friends([bob])']);
  });

  test('dispose waits for the save running and starts none after it: the '
      'write lands before dispose completes (review M1)', () async {
    final kp = generateKeyPair();
    final store = _TestStore()..gated = true;
    final order = <String>[];
    final k1 = host(store, kp);
    final first = store.nextCall;
    await k1.initialize();
    await first;
    await k1.injectUserInput(ConstTerm('bob'));

    store.onKept = () => order.add('written');
    final gone = k1.dispose().then((_) => order.add('disposed'));
    store.gates[0].complete();
    await gone;
    expect(order, ['written', 'disposed'],
        reason: 'the save running lands before dispose completes');
    expect(store.calls, 1,
        reason: 'no save starts after dispose: the change waiting is dropped');

    store.gated = false;
    final k2 = host(store, kp, saveOnChange: false);
    await k2.initialize();
    expect(shown(), ['< friends([])'],
        reason: 'the store holds the state the save running wrote');
  });

  test('the save on going to the background writes no state the store already '
      'holds, and still clears the running mark (review M3)', () async {
    final kp = generateKeyPair();
    final store = _TestStore();
    final k1 = host(store, kp);
    await k1.initialize();
    await k1.injectUserInput(ConstTerm('bob'));
    await k1.stored;
    final calls = store.calls;
    expect(store.running, isTrue);

    expect(await k1.save(), isTrue);
    expect(store.calls, calls, reason: 'the store holds this state already');
    expect(store.running, isFalse);
    await k1.dispose();

    final k2 = host(store, kp, saveOnChange: false);
    await k2.initialize();
    expect(k2.restartedAfterCrash, isFalse);
    expect(shown(), ['< friends([bob])']);
  });
}
