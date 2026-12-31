/// The runtime's host over a network it is given (GLP #3 Cowork,
/// 2026-10-11 12:59 UTC, "01:05"): `AgentRuntime` takes a
/// `GlpNetwork`, and builds the simulation's only when it is given none
/// (IGLP, Implementation Notes, "Networking Seam", One interface: "transport
/// integration is a backend swap").  Over a given network an agent is named by
/// its key (IGLP, Remark "Agent Names": "Over a real network, the name of an
/// agent p is its public key, held by the networking layer"), and no key is
/// made up for a name.
///
/// The host runs two agents, each over its own network, and a cold call and
/// an assignment cross between them, as GNA's adapter test has them cross
/// between two runtimes over two headless layers (networking/core/test/
/// glp_adapter_test.dart): the caller cold-calls the callee, naming it by its
/// key, with a writer; the callee assigns the writer, and the assignment
/// crosses back.  The networks are fakes that carry payloads between keys, in
/// one isolate.  `IsolateManager` boots a simulation alone (IGLP,
/// Implementation Notes, "Boot"), and until 2026-11-02 it ran over given
/// layers too.
@Timeout.none
library;

import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:test/test.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart';
import 'package:glp_runtime/multiagent/identity.dart' show PersonIdentity;
import 'package:glp_runtime/multiagent/simulation_network.dart';
import 'package:glp_runtime/runtime/seam_declarations.dart';
import 'package:glp_runtime/runtime/terms.dart' show ConstTerm, StructTerm;

/// The agents' one program: GNA's adapter test's, each agent started from
/// agent(ch(_?,_),ch(_?,_)), every agent's initial goal (GLP-Spec maglp.tex,
/// Definition "Multiagent GLP"; IGLP, Implementation Notes, "Boot": "a
/// deployed agent is spawned by its application with the same initial
/// goal"), the caller's person naming the callee by its key, call(Key), and
/// the callee's telling its agent to answer.
const String _play = r'''
GnIn  ::= call(Key) ; answer.
GnOut ::= answered(Constant) ; called(Key).
GnMsg ::= ask(Constant?).

exported procedure agent(Channel(Stream(GnIn), Stream(GnOut))?, Channel(Stream(NetIn(GnMsg)), Stream(NetMsg(GnMsg)))?).
agent(ch(In, []), ch(N, Out?)) :- start(In?, N?, Out).

procedure start(Stream(GnIn)?, Stream(NetIn(GnMsg))?, Stream(NetMsg(GnMsg))).
start([call(Callee) | _], _, [msg(Callee?, ask(Answer))]) :- ground(Callee?) |
    answered(Answer?).
start([answer | In], [pending_link(_, _) | N], Out?) :- start([answer | In?], N?, Out).
start([answer | _], [msg(Me, ask(A?)) | _], []) :-
    send_to_user([called(Me?)]),
    answer(A).
start([], _, []).

procedure answered(Constant?).
answered(forty_two) :- send_to_user([answered(forty_two)]).

procedure answer(Constant).
answer(forty_two).
''';

/// An agent that cold-calls itself, its person telling it its key, with a
/// writer, and answers the call: the value comes back to it.  Once idle, it
/// says so.
const String _selfCaller = r'''
SfIn ::= call(Key).
SfMsg ::= ask(Constant?).

exported procedure agent(Channel(Stream(SfIn), Stream(Constant))?, Channel(Stream(NetIn(SfMsg)), Stream(NetMsg(SfMsg)))?).
agent(ch(In, []), ch(N, Out?)) :- start(In?, N?, Out).

procedure start(Stream(SfIn)?, Stream(NetIn(SfMsg))?, Stream(NetMsg(SfMsg))).
start([call(Me) | _], N, [msg(Me?, ask(A))]) :- ground(Me?) |
    answered(A?), serve(N?), rest.
start([], _, []).

procedure answered(Constant?).
answered(A) :- ground(A?) | send_to_user([answered(A?)]).

procedure serve(Stream(NetIn(SfMsg))?).
serve([msg(_, ask(forty_two)) | _]).
serve([pending_link(_, _) | N]) :- serve(N?).
serve([]).

procedure rest.
rest :- when_idle | send_to_user([idle]).
''';

/// An agent that cold-calls the peer its person names: `bob` in the tests, a
/// readable name, which over a network stands for no key (IGLP 670d36a,
/// Remark "Agent Names").
const String _symbolic = r'''
exported procedure agent(Channel(Stream(Key), Stream(Constant))?, Channel(Stream(NetIn(Constant)), Stream(NetMsg(Constant)))?).
agent(ch([P | _], []), ch(_, [msg(P?, ping)])).
agent(ch([], []), ch(_, [])).
''';

/// An agent that declares a place and tells its person when it is entered.
const String _placer = r'''
exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetIn(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(_, []), ch(_, [])) :- declare(place(home, 50, E)), watch(E?).

procedure watch(Stream(PlaceEvent)?).
watch([E|_]) :- ground(E?) | send_to_user([E?]).
watch([]).
''';

/// An agent that declares a watch on the agents nearby over the PAN and
/// tells its person each presence (GLP-Spec 210cee1, "Networking seam":
/// nearby(U, S), Presence ::= seen(Key) ; gone(Key)).
const String _watcher = r'''
exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetIn(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(_, []), ch(_, [])) :- declare(nearby(pan, S)), watch(S?).

procedure watch(Stream(Presence)?).
watch([P|S]) :- ground(P?) | send_to_user([P?]), watch(S?).
watch([]) :- send_to_user([closed]).
''';

/// An agent that makes a declaration of each kind a layer function takes ---
/// a peer, its address, a rendezvous server, both underlays' trust levels and
/// a place --- and tells its person each event of the place (GLP-Spec
/// appendix-guards, "Networking seam"; IGLP 0c77e47, Definition "Seam
/// Predicates").  PEER and SERVER are replaced by keys.
const String _declarer = r'''
exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetIn(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(_, []), ch(_, [])) :-
    declare(peer("PEER")), declare(address("PEER", "192.0.2.1:4000")),
    declare(rendezvous("SERVER", "192.0.2.2:4000")),
    declare(trust(pan, open)), declare(trust(lan, closed)),
    declare(place(home, 50, E)), watch(E?).

procedure watch(Stream(PlaceEvent)?).
watch([E | S]) :- ground(E?) | send_to_user([E?]), watch(S?).
watch([]).
''';

/// An agent that declares a watch on the agents reachable, over any underlay,
/// when its person says `watch`, and tells its person each reach (IGLP
/// 7a3a34b, Definition "Seam Predicates": reachable(S), Reach ::=
/// connected(Key) ; lost(Key)).
const String _reacher = r'''
exported procedure agent(Channel(Stream(Constant), Stream(Constant))?, Channel(Stream(NetIn(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(In, []), ch(_, [])) :- go(In?).

procedure go(Stream(Constant)?).
go([watch | _]) :- declare(reachable(S)), watch(S?).
go([]).

procedure watch(Stream(Reach)?).
watch([R | S]) :- ground(R?) | send_to_user([R?]), watch(S?).
watch([]) :- send_to_user([closed]).
''';

/// An agent that declares and retires peers, and declares a watch on the
/// agents reachable, each at its person's word.
const String _peerReacher = r'''
RcIn ::= watch ; peer(Key) ; retired(Key).

exported procedure agent(Channel(Stream(RcIn), Stream(Constant))?, Channel(Stream(NetIn(Constant)), Stream(NetMsg(Constant)))?).
agent(ch(In, []), ch(_, [])) :- go(In?).

procedure go(Stream(RcIn)?).
go([watch | In]) :- declare(reachable(S)), watch(S?), go(In?).
go([peer(K) | In]) :- ground(K?) | declare(peer(K?)), go(In?).
go([retired(K) | In]) :- ground(K?) | retire(peer(K?)), go(In?).
go([]).

procedure watch(Stream(Reach)?).
watch([R | S]) :- ground(R?) | send_to_user([R?]), watch(S?).
watch([]) :- send_to_user([closed]).
''';

/// The lines of [out] an agent told its person.
List<String> shown(_Lines out) =>
    [for (final l in out) if (l.startsWith('< ')) l];

typedef _KeyPair = ({PubKey pub, Uint8List priv});

/// A program that calls the layer on its person's word, and then tells the
/// person and an agent.
const String _failer = r'''
FaLayer ::= peer ; retire ; address ; trust ; place ; observed ; punch.
FaIn ::= do(FaLayer, Key).
FaOut ::= done(FaLayer).
FaMsg ::= hello.

exported procedure agent(Channel(Stream(FaIn), Stream(FaOut))?, Channel(Stream(NetIn(FaMsg)), Stream(NetMsg(FaMsg)))?).
agent(ch(In, []), ch(_, Out?)) :- acts(In?, Out).

procedure acts(Stream(FaIn)?, Stream(NetMsg(FaMsg))).
acts([do(L, K) | In], [msg(K?, hello) | Out?]) :- ground(L?), ground(K?) |
    call(L?, K?),
    send_to_user([done(L?)]),
    acts(In?, Out).
acts([], []).

procedure call(FaLayer?, Key?).
call(peer, K) :- declare(peer(K?)).
call(retire, K) :- retire(peer(K?)).
call(address, K) :- declare(address(K?, '1.2.3.4:5')).
call(trust, _) :- declare(trust(lan, open)).
call(place, _) :- declare(place(home, 100, _)), remove(place(home)).
call(observed, K) :- peer_address(K?, _).
call(punch, _) :- punch_udp('1.2.3.4:5').
''';

// =============================================================================
// AgentRuntime's network: a wire between keys, in one isolate
// =============================================================================

/// Carries payloads between the [_WireNetwork]s joined to it, by key, each
/// delivery in a later turn of the event loop, as a layer delivers.
class _Wire {
  final Map<String, _WireNetwork> _at = {};
  int _next = 0;

  /// Each payload carried, as `<from-hex> > <to-hex>`.
  final List<String> carried = [];

  /// Carry [payload], and return the id the sender's `send` gives it, which
  /// the recipient receives as its senderMessageId.
  String carry(PubKey from, PubKey to, Uint8List payload) {
    carried.add('${from.hex} > ${to.hex}');
    final n = _next++;
    final id = 'w$n';
    final sent = 's$n';
    Timer.run(() => _at[to.hex]
        ?.onMessageReceived
        ?.call(from, payload, id, sent, Underlay.wan));
    return sent;
  }
}

/// A [GlpNetwork] on a [_Wire], instantiated with its key pair.
class _WireNetwork extends GlpNetwork {
  final _KeyPair keyPair;
  final _Wire wire;

  /// Places declared, in order.
  final List<String> declared = [];

  /// How many sends still to refuse, as a layer refuses a message it cannot
  /// save (GNA, Section 2.9: send "fails if the message cannot be saved").
  int refuse = 0;

  /// The sends refused, by destination key.
  final List<String> refused = [];

  /// The messageIds the runtime acknowledged, in order, each an event a test
  /// waits on ([_Lines.lineWhere]).
  final _Lines acknowledged = _Lines();

  _WireNetwork(this.keyPair, this.wire) {
    wire._at[keyPair.pub.hex] = this;
  }

  @override
  PubKey getIdentity() => keyPair.pub;

  @override
  Future<String> send(PubKey pk, Uint8List payload) {
    if (refuse > 0) {
      refuse--;
      refused.add(pk.hex);
      return Future.error(StateError('the message could not be saved'));
    }
    return Future.value(wire.carry(keyPair.pub, pk, payload));
  }

  @override
  void acknowledge(String messageId) => acknowledged.add(messageId);

  /// The device's location, which the layer registers a place about where
  /// the runtime gives no centre.
  static const here = PlaceCentre(latitude: 51.5, longitude: -0.12);

  @override
  Future<PlaceCentre?> declarePlace(
      String place, PlaceCentre? centre, double radiusMetres) {
    declared.add(place);
    return Future.value(centre ?? here);
  }

  @override
  Future<void> removePlace(String place) => Future.value();

  // --- Not exercised here ---

  @override
  void putKnownPeer(PubKey pk) {}
  @override
  void removeKnownPeer(PubKey pk) {}
  @override
  bool isPeerReachable(PubKey pk) => wire._at.containsKey(pk.hex);
  @override
  List<Underlay> peerUnderlays(PubKey pk) => const [Underlay.wan];
  @override
  // The layer holds the private key and signs: the runtime signs by it, for
  // the certificate its compiler writes and sign/3 (the GLP paper f265fec,
  // "Identity and signature").
  Uint8List sign(Uint8List message) =>
      PersonIdentity(keyPair.pub, keyPair.priv).sign(message);
  @override
  bool verify(PubKey signer, Uint8List message, Uint8List signature) =>
      PersonIdentity.verify(signer, message, signature);
  @override
  List<DiscoveredPeer> getPeers() => const [];
  @override
  void setTrustLevel(ProximityUnderlay underlay, TrustLevel level) {}
  @override
  String? getPublicAddress() => null;
  @override
  String? networkIdentity() => null;
  @override
  void putPeerAddress(PubKey pk, String address) {}
  @override
  String? observedPeerAddress(PubKey pk) => null;
  @override
  void punchUdp(String address) {}
  @override
  void putRendezvousServer(PubKey pk, String address) {}
  @override
  void removeRendezvousServer(PubKey pk) {}
}

/// A [_WireNetwork] that keeps a message to its own key, as a layer does: a
/// device is not a peer of itself.
class _OwnKeyKept extends _WireNetwork {
  _OwnKeyKept(super.keyPair, super.wire);
  int kept = 0;

  @override
  Future<String> send(PubKey pk, Uint8List payload) {
    if (pk.hex != keyPair.pub.hex) return super.send(pk, payload);
    kept++;
    return Future.value('kept$kept');
  }
}

/// A [_WireNetwork] that writes each declaration it is given into [log], as
/// `layer: <function>(<arguments>)`, so a test can see what the layer was
/// told and in what order with what the agent did.
class _RecordingNetwork extends _WireNetwork {
  final List<String> log;

  _RecordingNetwork(super.keyPair, super.wire, this.log);

  @override
  void putKnownPeer(PubKey pk) => log.add('layer: putKnownPeer(${pk.hex})');
  @override
  void removeKnownPeer(PubKey pk) =>
      log.add('layer: removeKnownPeer(${pk.hex})');
  @override
  void putPeerAddress(PubKey pk, String address) =>
      log.add('layer: putPeerAddress(${pk.hex}, $address)');
  @override
  void putRendezvousServer(PubKey pk, String address) =>
      log.add('layer: putRendezvousServer(${pk.hex}, $address)');
  @override
  void setTrustLevel(ProximityUnderlay underlay, TrustLevel level) =>
      log.add('layer: setTrustLevel(${underlay.name}, ${level.name})');
  @override
  Future<PlaceCentre?> declarePlace(
      String place, PlaceCentre? centre, double radiusMetres) {
    final about =
        centre == null ? 'null' : '${centre.latitude},${centre.longitude}';
    log.add('layer: declarePlace($place, $about, $radiusMetres)');
    return super.declarePlace(place, centre, radiusMetres);
  }
}

/// A [_WireNetwork] whose other functions fail with an error that is no
/// [UnsupportedError], as a layer built with no geofencing binding does (GLP
/// issue 220).
class _FailingNetwork extends _WireNetwork {
  _FailingNetwork(super.keyPair, super.wire);

  static Never _fail() => throw StateError('the layer has no binding');

  @override
  void putKnownPeer(PubKey pk) => _fail();
  @override
  void removeKnownPeer(PubKey pk) => _fail();
  @override
  void putPeerAddress(PubKey pk, String address) => _fail();
  @override
  void setTrustLevel(ProximityUnderlay underlay, TrustLevel level) => _fail();
  @override
  Future<PlaceCentre?> declarePlace(
          String place, PlaceCentre? centre, double radiusMetres) =>
      _fail();
  @override
  Future<void> removePlace(String place) => _fail();
  @override
  String? observedPeerAddress(PubKey pk) => _fail();
  @override
  void punchUdp(String address) => _fail();
}

/// An agent's transcript, AgentRuntime.onOutput's lines, or the messageIds a
/// layer is told are acknowledged, which a test waits on one by one: on the
/// event, a line's arrival, and on no clock.  Until
/// 2026-11-02 a test polled the lines every 50 ms until a deadline of sixty
/// seconds, so its verdict depended on how loaded the machine was (IGLP-coop).
/// A line the agent reports as an error, `[ERROR] ...`, fails every wait.
class _Lines extends Iterable<String> {
  final List<String> _lines = [];
  final List<(bool Function(String), Completer<String>)> _waits = [];

  @override
  Iterator<String> get iterator => _lines.iterator;

  void add(String line) {
    _lines.add(line);
    if (line.startsWith('[ERROR]')) {
      for (final (_, c) in _waits) {
        c.completeError(StateError('the agent reported an error: $line'));
      }
      _waits.clear();
      return;
    }
    _waits.removeWhere((w) {
      final (test, c) = w;
      if (!test(line)) return false;
      c.complete(line);
      return true;
    });
  }

  /// The first line [test] accepts: one already written, or the next.
  Future<String> lineWhere(bool Function(String) test) {
    for (final l in _lines) {
      if (test(l)) return Future.value(l);
    }
    final c = Completer<String>();
    _waits.add((test, c));
    return c.future;
  }
}

void main() {
  late Directory dir;
  late String root;
  late String play;
  late String symbolic;
  late String placer;
  late String watcher;
  late String declarer;
  late String reacher;
  late String failer;
  late String selfCaller;
  late String peerReacher;
  final declaredPeer = generateKeyPair().pub;
  final declaredServer = generateKeyPair().pub;

  setUpAll(() {
    // Written under the root, programs/ (TGLP modules.tex, "Scope
    // construction": "A program lies at or below the root"), as
    // agent_runtime_test.dart writes its play.
    dir = Directory('../programs/tests').createTempSync('glp_given_network_');
    play = '${dir.path}/play.glp';
    File(play).writeAsStringSync(_play);
    symbolic = '${dir.path}/symbolic.glp';
    selfCaller = '${dir.path}/self_caller.glp';
    File(selfCaller).writeAsStringSync(_selfCaller);
    File(symbolic).writeAsStringSync(_symbolic);
    placer = '${dir.path}/placer.glp';
    File(placer).writeAsStringSync(_placer);
    watcher = '${dir.path}/watcher.glp';
    File(watcher).writeAsStringSync(_watcher);
    failer = '${dir.path}/failer.glp';
    File(failer).writeAsStringSync(_failer);
    peerReacher = '${dir.path}/peer_reacher.glp';
    File(peerReacher).writeAsStringSync(_peerReacher);
    reacher = '${dir.path}/reacher.glp';
    File(reacher).writeAsStringSync(_reacher);
    declarer = '${dir.path}/declarer.glp';
    File(declarer).writeAsStringSync(_declarer
        .replaceAll('PEER', declaredPeer.hex)
        .replaceAll('SERVER', declaredServer.hex));
    root = File('../programs/self.glp').absolute.path;
  });
  tearDownAll(() => dir.deleteSync(recursive: true));

  group('AgentRuntime over a given network', () {
    // Body kernels "either succeed or abort" (the GLP paper, appendix-guards,
    // "Body kernel predicates"), and on each event the agent "reduces until
    // quiescent ... and then performs its Sends" (IGLP, Implementation Notes,
    // "Persistence").  Until 2026-12-29 an error of the layer ended the cycle
    // at the kernel, and what the act had begun waited for the next event.
    for (final act in [
      'peer',
      'retire',
      'address',
      'trust',
      'place',
      'observed',
      'punch'
    ]) {
      test('an error of the layer aborts its kernel, and the act\'s cycle goes '
          'on to its end: $act', () async {
        final wire = _Wire();
        final kp = generateKeyPair();
        final other = generateKeyPair().pub;
        final agent = AgentRuntime(
          agentId: 'a',
          program: failer,
          rootSelfGlpPath: root,
          network: _FailingNetwork(kp, wire),
        );
        addTearDown(agent.dispose);
        final out = <String>[];
        final log = <String>[];
        agent.onOutput = out.add;
        agent.onLog = (_, m) => log.add(m);
        await agent.initialize();
        await agent.injectUserInput(
            StructTerm('do', [ConstTerm(act), ConstTerm(other.hex)]));
        expect(out.where((l) => l.startsWith('< ')), ['< done($act)'],
            reason: 'in the cycle of the act, no other event following it');
        expect(wire.carried, ['${kp.pub.hex} > ${other.hex}'],
            reason: 'the cycle makes its Sends');
        expect(log.where((m) => m.startsWith('RUN ERROR')), isEmpty);
      });
    }

    test('a cold call and an assignment cross between two agents, each named '
        'by its key', () async {
      final wire = _Wire();
      final callerKp = generateKeyPair();
      final calleeKp = generateKeyPair();
      final caller = AgentRuntime(
        agentId: 'caller',
        program: play,
        rootSelfGlpPath: root,
        keyPair: callerKp,
        network: _WireNetwork(callerKp, wire),
      );
      final callee = AgentRuntime(
        agentId: 'callee',
        program: play,
        rootSelfGlpPath: root,
        keyPair: calleeKp,
        network: _WireNetwork(calleeKp, wire),
      );
      final out = {'caller': _Lines(), 'callee': _Lines()};
      caller.onOutput = out['caller']!.add;
      callee.onOutput = out['callee']!.add;
      // A given network delivers its own messages: the coordinator's channel
      // carries nothing.
      final viaCoordinator = <String>[];
      caller.onSendMadMessage = (to, _) async => viaCoordinator.add(to);
      callee.onSendMadMessage = (to, _) async => viaCoordinator.add(to);

      expect(caller.name, callerKp.pub.hex,
          reason: 'over a given network the agent is named by its key');
      expect(callee.name, calleeKp.pub.hex);

      await callee.initialize();
      await caller.initialize();
      // Each person tells its agent what to do: the callee's to answer, the
      // caller's to call the callee, by its key.
      await callee.injectUserInput(ConstTerm('answer'));
      await caller.injectUserInput(
          StructTerm('call', [ConstTerm(calleeKp.pub.hex)]));

      // The cold call crosses: the callee's program receives it on its
      // network input, addressed to its own name, its key.
      final called =
          await out['callee']!.lineWhere((l) => l.startsWith('< called('));
      expect(called, contains(calleeKp.pub.hex));

      // The assignment crosses back: the caller's writer, assigned by the
      // callee, reaches the caller's program.
      final answered =
          await out['caller']!.lineWhere((l) => l.startsWith('< answered('));
      expect(answered, contains('forty_two'));

      expect(wire.carried, contains('${callerKp.pub.hex} > ${calleeKp.pub.hex}'),
          reason: 'the cold call left through the caller\'s network');
      expect(wire.carried, contains('${calleeKp.pub.hex} > ${callerKp.pub.hex}'),
          reason: 'the assignment left through the callee\'s network');
      expect(viaCoordinator, isEmpty);
    });

    test('a delivered message is acknowledged to the layer once the cycle '
        'that applied it is complete', () async {
      // GNA 776016c, Section 2.9: acknowledge(messageId) "Confirm[s] that the
      // message delivered under messageId has been applied and saved by the
      // runtime"; IGLP, Implementation Notes, "Persistence": "a delivered
      // message acknowledged to the layer, only from a state the store holds",
      // and with no store once its cycle is complete.
      final wire = _Wire();
      final callerKp = generateKeyPair();
      final calleeKp = generateKeyPair();
      final callerNet = _WireNetwork(callerKp, wire);
      final calleeNet = _WireNetwork(calleeKp, wire);
      final caller = AgentRuntime(
        agentId: 'caller',
        program: play,
        rootSelfGlpPath: root,
        keyPair: callerKp,
        network: callerNet,
      );
      final callee = AgentRuntime(
        agentId: 'callee',
        program: play,
        rootSelfGlpPath: root,
        keyPair: calleeKp,
        network: calleeNet,
      );
      final out = _Lines();
      caller.onOutput = out.add;
      // Over a given network the layer is told, and the coordinator is not.
      final toCoordinator = <String>[];
      caller.onDelivered = toCoordinator.add;
      callee.onDelivered = toCoordinator.add;
      await callee.initialize();
      await caller.initialize();
      // Each person tells its agent what to do: the callee's to answer, the
      // caller's to call the callee, by its key.
      await callee.injectUserInput(ConstTerm('answer'));
      await caller.injectUserInput(
          StructTerm('call', [ConstTerm(calleeKp.pub.hex)]));
      await out.lineWhere((l) => l.startsWith('< answered('));
      // The cold call was the wire's first message, w0, the assignment back
      // its second, w1; each is acknowledged by the agent that applied it.
      await calleeNet.acknowledged.lineWhere((id) => id == 'w0');
      await callerNet.acknowledged.lineWhere((id) => id == 'w1');
      expect(calleeNet.acknowledged, ['w0']);
      expect(callerNet.acknowledged, ['w1']);
      expect(toCoordinator, isEmpty);
    });

    test('a message of an agent to itself is applied at once, in the cycle '
        'that sends it, and is not handed to the layer', () async {
      // IGLP, Definition "madGLP Send Transaction": "If p = q the transaction
      // is unary, and both changes are made to one state".  Until 2026-12-31
      // the layer had the message, and a phone's layer kept it for ever.
      final kp = generateKeyPair();
      final wire = _Wire();
      final net = _OwnKeyKept(kp, wire);
      final agent = AgentRuntime(
        agentId: 'a',
        program: selfCaller,
        rootSelfGlpPath: root,
        keyPair: kp,
        network: net,
      );
      final out = _Lines();
      agent.onOutput = out.add;
      await agent.initialize();
      await agent
          .injectUserInput(StructTerm('call', [ConstTerm(kp.pub.hex)]));
      expect(shown(out), hasLength(2), reason: '$out');
      expect(shown(out).first, contains('forty_two'));
      expect(shown(out).last, contains('idle'));
      expect(net.kept, 0);
      expect(wire.carried, isEmpty);
      expect(agent.ctx!.mp.sendableLength, 0);
    });

    test('a send the layer refuses is kept and sent again, and arrives once',
        () async {
      // IGLP b014a9e, Implementation Notes, "Networking Seam", The contract:
      // "the layer refuses to send a message it cannot save, and the runtime
      // waits for its answer and, on a refusal, keeps the message and sends
      // it again later"; GNA, Section 2.9: send "fails if the message cannot
      // be saved".  The caller's layer refuses the cold call once; the cycle
      // of the caller's person's act call(Key) ends with it back in M_p,
      // undelivered; the layer then reports the callee connected, and the
      // caller hands it over again, once.
      final wire = _Wire();
      final callerKp = generateKeyPair();
      final calleeKp = generateKeyPair();
      final callerNet = _WireNetwork(callerKp, wire)..refuse = 1;
      final caller = AgentRuntime(
        agentId: 'caller',
        program: play,
        rootSelfGlpPath: root,
        keyPair: callerKp,
        network: callerNet,
      );
      final callee = AgentRuntime(
        agentId: 'callee',
        program: play,
        rootSelfGlpPath: root,
        keyPair: calleeKp,
        network: _WireNetwork(calleeKp, wire),
      );
      final out = {'caller': _Lines(), 'callee': _Lines()};
      caller.onOutput = out['caller']!.add;
      callee.onOutput = out['callee']!.add;
      await callee.initialize();
      await caller.initialize();
      // Each person tells its agent what to do: the callee's to answer, the
      // caller's to call the callee, by its key.
      await callee.injectUserInput(ConstTerm('answer'));
      await caller.injectUserInput(
          StructTerm('call', [ConstTerm(calleeKp.pub.hex)]));

      // The act's cycle waited for the layer's answer: the cold call was
      // refused, nothing was carried, and the message is in M_p, undelivered.
      expect(callerNet.refused, [calleeKp.pub.hex]);
      expect(wire.carried, isEmpty);
      expect(caller.ctx!.mp.sendableLength, 1,
          reason: 'a refused message is kept');

      // The layer reports the callee connected: the message is sent again.
      callerNet.onPeerConnected!(calleeKp.pub, Underlay.wan, null);
      await out['caller']!.lineWhere((l) => l.startsWith('< answered('));
      expect(out['callee']!.where((l) => l.startsWith('< called(')),
          hasLength(1),
          reason: 'the cold call arrives once');
      expect(
          wire.carried
              .where((c) => c == '${callerKp.pub.hex} > ${calleeKp.pub.hex}'),
          hasLength(1),
          reason: 'the caller sent the callee one message, the cold call, '
              'once it was accepted');
      expect(caller.ctx!.mp.sendableLength, 0);
    });

    test('no key is made up: a message to a name that is no key is not sent, '
        'and is reported', () async {
      final wire = _Wire();
      final kp = generateKeyPair();
      final agent = AgentRuntime(
        agentId: 'a',
        program: symbolic,
        rootSelfGlpPath: root,
        keyPair: kp,
        network: _WireNetwork(kp, wire),
      );
      final out = <String>[];
      agent.onOutput = out.add;
      await agent.initialize();
      await agent.injectUserInput(ConstTerm('bob'));
      expect(wire.carried, isEmpty,
          reason: 'bob names no agent over the network, and no key is made up '
              'for it');
      expect(out, contains(startsWith('[ERROR] a message to bob')));
    });

    test('a place event the layer reports is followed by a run', () async {
      final wire = _Wire();
      final kp = generateKeyPair();
      final network = _WireNetwork(kp, wire);
      final agent = AgentRuntime(
        agentId: 'placer',
        program: placer,
        rootSelfGlpPath: root,
        keyPair: kp,
        network: network,
      );
      final out = _Lines();
      agent.onOutput = out.add;
      await agent.initialize();
      expect(network.declared, ['home']);

      // The layer reports the entry; the run that follows it reduces the
      // goal suspended on the place's stream, with no other event.
      network.onPlaceEvent!('home', PlaceEvent.entered);
      expect(await out.lineWhere((l) => l.startsWith('< ')), '< entered');
    });

    test('a nearby declaration is fed from what the layer reports: seen on '
        'discovery, gone on the loss, seen on discovery again; a session is '
        'no presence; each followed by a run', () async {
      // GLP-Spec 210cee1, "Networking seam": "seen(K) when the layer
      // discovers on U an agent of key K that it recognises or, under open
      // trust, contacts, and gone(K) when that agent can no longer be reached
      // over U"; GNA cfbfeac, Section 3.1: onPeerDiscovered(pk) and
      // onPeerLost(pk) on the underlay's sub-object, "behind the stream of
      // declare(nearby(Underlay, Events))".  Over a given network K is the
      // key.
      final wire = _Wire();
      final kp = generateKeyPair();
      final network = _WireNetwork(kp, wire);
      final agent = AgentRuntime(
        agentId: 'watcher',
        program: watcher,
        rootSelfGlpPath: root,
        keyPair: kp,
        network: network,
      );
      final out = _Lines();
      agent.onOutput = out.add;
      await agent.initialize();
      final peer = generateKeyPair().pub;
      final other = generateKeyPair().pub;
      Future<String> next(int n) async {
        var count = 0;
        return out.lineWhere((l) => l.startsWith('< ') && ++count == n);
      }

      network.onPeerDiscovered!(peer, ProximityUnderlay.pan);
      expect(await next(1), '< seen(${peer.hex})');
      network.onPeerConnected!(peer, Underlay.pan, null); // no presence
      network.onPeerConnected!(other, Underlay.wan, null); // no proximity
      network.onPeerDiscovered!(other, ProximityUnderlay.lan); // another stream
      network.onPeerDisconnected!(peer, Underlay.pan); // no presence
      network.onPeerLost!(peer, ProximityUnderlay.pan);
      expect(await next(2), '< gone(${peer.hex})');
      network.onPeerDiscovered!(peer, ProximityUnderlay.pan);
      expect(await next(3), '< seen(${peer.hex})');
      expect([for (final l in out) if (l.startsWith('< ')) l], [
        '< seen(${peer.hex})',
        '< gone(${peer.hex})',
        '< seen(${peer.hex})',
      ]);
    });

    test('a nearby declaration survives a restart from the saved state, and '
        'its stream is fed by the layer instantiated again', () async {
      // IGLP, Implementation Notes, "Persistence": the store keeps the
      // places and trust levels declared, and a restart resumes from it; a
      // nearby declaration's stream is fed and closed as a place's (IGLP
      // b20951d), and is kept with them.  What the layer reports is the
      // layer's, and is reported again by the layer the restart instantiates.
      final kp = generateKeyPair();
      final store = MemoryAgentStateStore();
      final first = _WireNetwork(kp, _Wire());
      final agent = AgentRuntime(
        agentId: 'watcher',
        program: watcher,
        rootSelfGlpPath: root,
        keyPair: kp,
        network: first,
        stateStore: store,
      );
      final out = _Lines();
      agent.onOutput = out.add;
      await agent.initialize();
      final peer = generateKeyPair().pub;
      first.onPeerDiscovered!(peer, ProximityUnderlay.pan);
      expect(await out.lineWhere((l) => l.startsWith('< ')),
          '< seen(${peer.hex})');
      // The app goes to the background, which saves the state (IGLP
      // d70ec2e, Implementation Notes, "Persistence").
      expect(await agent.save(), isTrue);

      final second = _WireNetwork(kp, _Wire());
      final again = AgentRuntime(
        agentId: 'watcher',
        program: watcher,
        rootSelfGlpPath: root,
        keyPair: kp,
        network: second,
        stateStore: store,
      );
      final out2 = _Lines();
      again.onOutput = out2.add;
      await again.initialize();
      expect(again.firstStart, isFalse);
      expect(again.runtime!.nearbyStreams.isDeclared('pan'), isTrue);
      final other = generateKeyPair().pub;
      second.onPeerDiscovered!(other, ProximityUnderlay.pan);
      expect(await out2.lineWhere((l) => l == '< seen(${other.hex})'),
          isNotNull);
      // The peer seen before the termination is taken off first: its presence
      // was no longer observed once the application ended.
      expect(shown(out2), ['< gone(${peer.hex})', '< seen(${other.hex})']);

      // A second restart takes off only what the stream was given since.
      expect(await again.save(), isTrue);
      final third = _WireNetwork(kp, _Wire());
      final last = AgentRuntime(
        agentId: 'watcher',
        program: watcher,
        rootSelfGlpPath: root,
        keyPair: kp,
        network: third,
        stateStore: store,
      );
      final out3 = _Lines();
      last.onOutput = out3.add;
      await last.initialize();
      // Present before the termination and after the restart: gone, then seen.
      third.onPeerDiscovered!(other, ProximityUnderlay.pan);
      expect(await out3.lineWhere((l) => l == '< seen(${other.hex})'),
          isNotNull);
      expect(shown(out3), ['< gone(${other.hex})', '< seen(${other.hex})']);
    });

    test('an agent the layer reports lost while the save waits is taken off '
        'the nearby and the reachable stream once, and not again at the '
        'restart', () async {
      for (final (id, program, given, taken) in [
        ('watcher', watcher, 'seen', 'gone'),
        ('reacher', reacher, 'connected', 'lost'),
      ]) {
        final kp = generateKeyPair();
        final store = MemoryAgentStateStore();
        AgentRuntime launch(_WireNetwork network, _Lines out) => AgentRuntime(
              agentId: id,
              program: program,
              rootSelfGlpPath: root,
              keyPair: kp,
              network: network,
              stateStore: store,
            )..onOutput = out.add;
        final first = _WireNetwork(kp, _Wire());
        final out = _Lines();
        final agent = launch(first, out);
        await agent.initialize();
        if (id == 'reacher') await agent.injectUserInput(ConstTerm('watch'));
        final peer = generateKeyPair().pub;
        final stays = generateKeyPair().pub;
        void report(PubKey pk, {required bool there}) {
          if (id == 'watcher') {
            (there ? first.onPeerDiscovered! : first.onPeerLost!)(
                pk, ProximityUnderlay.pan);
          } else if (there) {
            first.onPeerConnected!(pk, Underlay.wan, null);
          } else {
            first.onPeerDisconnected!(pk, Underlay.wan);
          }
        }

        report(peer, there: true);
        report(stays, there: true);
        await out.lineWhere((l) => l == '< $given(${stays.hex})');
        // The loss is reported and waits as an event when the save is asked.
        report(peer, there: false);
        expect(await agent.save(), isTrue);
        expect(shown(out), isNot(contains('< $taken(${peer.hex})')),
            reason: 'bound before the save, and reduced after it');

        final out2 = _Lines();
        final again = launch(_WireNetwork(kp, _Wire()), out2);
        await again.initialize();
        await out2.lineWhere((l) => l == '< $taken(${stays.hex})');
        expect(shown(out2),
            ['< $taken(${peer.hex})', '< $taken(${stays.hex})']);
      }
    });

    test('at a restart from the saved state every standing declaration is '
        'made to the new layer, in the order made, before any goal of the '
        'agent is reduced; the program does not declare again', () async {
      // IGLP 0c77e47, Implementation Notes, "Persistence": the store keeps
      // "every declaration standing --- the peers, the addresses, the
      // rendezvous servers, the trust levels, the places, the nearby and
      // reachable declarations"; "The layer starts empty at every launch,
      // and at a restart the runtime makes every declaration the store holds
      // to it again before any goal of the agent is reduced".  Seen on two
      // phones until 2026-11-08: after a restart the layer, a new process,
      // knew no peer, trust level or nearby stream.
      final kp = generateKeyPair();
      final store = MemoryAgentStateStore();
      final firstLog = <String>[];
      final first = _RecordingNetwork(kp, _Wire(), firstLog);
      final agent = AgentRuntime(
        agentId: 'declarer',
        program: declarer,
        rootSelfGlpPath: root,
        keyPair: kp,
        network: first,
        stateStore: store,
      );
      // The layer answers the place's declaration with the centre it
      // registered, the device's location, which the runtime keeps in a cycle
      // of its own (IGLP 96cd44a, "Persistence": "the places with the centre
      // each was declared about"); the test waits on that cycle before the
      // host saves.
      final kept = Completer<void>();
      agent.onLog = (_, m) {
        if (m.startsWith('PLACE: home kept about') && !kept.isCompleted) {
          kept.complete();
        }
      };
      await agent.initialize();
      final made = [
        'layer: putKnownPeer(${declaredPeer.hex})',
        'layer: putPeerAddress(${declaredPeer.hex}, 192.0.2.1:4000)',
        'layer: putRendezvousServer(${declaredServer.hex}, 192.0.2.2:4000)',
        'layer: setTrustLevel(pan, open)',
        'layer: setTrustLevel(lan, closed)',
        'layer: declarePlace(home, null, 50.0)',
      ];
      expect(firstLog, unorderedEquals(made),
          reason: 'the first start makes each declaration once, the place '
              'about the device\'s location');
      await kept.future;
      expect(await agent.save(), isTrue,
          reason: 'the app goes to the background, which saves the state');

      final log = <String>[];
      final second = _RecordingNetwork(kp, _Wire(), log);
      final again = AgentRuntime(
        agentId: 'declarer',
        program: declarer,
        rootSelfGlpPath: root,
        keyPair: kp,
        network: second,
        stateStore: store,
      );
      // Each goal reduced is traced, `GLP: ...`, once onLog is set.
      again.onLog = (_, m) {
        if (m.startsWith('GLP: ')) log.add('reduced');
      };
      final out = _Lines();
      again.onOutput = out.add;
      await again.initialize();
      expect(again.firstStart, isFalse);
      expect(log.where((l) => l.startsWith('layer: ')).toList(), [
        for (final l in firstLog)
          l == 'layer: declarePlace(home, null, 50.0)'
              ? 'layer: declarePlace(home, 51.5,-0.12, 50.0)'
              : l
      ],
          reason: 'every standing declaration is made to the new layer again, '
              'in the order the first start made them, the place about the '
              'centre the store kept for it (GNA a1cb804, "Geofencing": "the '
              'same centre at a restart"), and the program makes none');

      // The restored goal waits on the place's stream; the new layer's
      // report reaches it, and is the first reduction after the restart.
      second.onPlaceEvent!('home', PlaceEvent.entered);
      expect(await out.lineWhere((l) => l.startsWith('< ')), '< entered');
      final firstReduction = log.indexOf('reduced');
      expect(firstReduction, greaterThan(0));
      expect(log.sublist(firstReduction).where((l) => l.startsWith('layer: ')),
          isEmpty,
          reason: 'every declaration is made before any goal is reduced');
    });

    test('the standing record takes off what a removal removes, and a '
        'further declaration replaces the one standing and goes last',
        () async {
      // The GLP paper bb66606, appendix-guards, "Retired agents":
      // retire(peer(P)) takes "P, and any address recorded for it, off its
      // known peers";
      // remove(rendezvous(P)) takes the server off; a later trust
      // declaration of an underlay replaces the level then standing; a
      // further declaration of the same place supersedes the earlier one.
      final r = SeamDeclarations()
        ..peer('a')
        ..address('a', 'x')
        ..peer('b')
        ..address('b', 'y')
        ..rendezvous('s', 'z')
        ..trust('pan', 'open')
        ..place('home', 50)
        ..trust('pan', 'closed')
        ..removePeer('a')
        ..removeRendezvous('s')
        ..place('work', 10)
        ..removePlace('work')
        ..address('b', 'w');
      expect([for (final d in r.standing) '$d'], [
        'peer(b)',
        'place(home, 50)',
        'trust(pan, closed)',
        'address(b, w)',
      ]);
      // The centre the layer answers with is kept with the place, in place:
      // a centre is no further declaration (IGLP 96cd44a, "Persistence").
      expect(r.placeCentre('home', 32.11, 34.8), isTrue);
      expect(r.placeCentre('home', 32.11, 34.8), isFalse,
          reason: 'the same centre again changes nothing');
      expect(r.placeCentre('work', 1, 2), isFalse,
          reason: 'no declaration of work stands');
      expect([for (final d in r.standing) '$d'], [
        'peer(b)',
        'place(home, 50, 32.11, 34.8)',
        'trust(pan, closed)',
        'address(b, w)',
      ]);
      r.place('home', 60);
      expect([for (final d in r.standing) '$d'], [
        'peer(b)',
        'trust(pan, closed)',
        'address(b, w)',
        'place(home, 60)',
      ], reason: 'a further declaration of the place is about no centre yet');
    });

    test('a reachable declaration begins with every agent the layer has a '
        'session with, over any underlay, and is fed connected at the first '
        'session with an agent and lost at the end of the last', () async {
      // IGLP 7a3a34b, the paragraph after Definition "Seam Predicates":
      // "declare(reachable(S)) assigns S a stream of the agents the layer
      // connects to, over any underlay.  It reports connected(K) when the
      // layer's first session with the agent of key K is established,
      // authenticated and attested, and lost(K) when its last session with
      // that agent ends ...  The stream begins with connected(K) for every
      // agent the layer has a session with when it is declared" (audit issue
      // 305).  Until 2026-12-29 it had the sessions over the WAN alone.
      final kp = generateKeyPair();
      final network = _WireNetwork(kp, _Wire());
      final agent = AgentRuntime(
        agentId: 'reacher',
        program: reacher,
        rootSelfGlpPath: root,
        keyPair: kp,
        network: network,
      );
      final out = _Lines();
      agent.onOutput = out.add;
      await agent.initialize();
      final a = generateKeyPair().pub;
      final b = generateKeyPair().pub;
      final c = generateKeyPair().pub;
      final d = generateKeyPair().pub;
      Future<String> next(int n) async {
        var count = 0;
        return out.lineWhere((l) => l.startsWith('< ') && ++count == n);
      }

      network.onPeerConnected!(a, Underlay.wan, null); // before the declaration
      network.onPeerConnected!(b, Underlay.pan, null);
      network.onPeerConnected!(b, Underlay.lan, null); // a second session
      network.onPeerConnected!(d, Underlay.lan, null);
      network.onPeerDisconnected!(d, Underlay.lan); // ended before it
      await agent.injectUserInput(ConstTerm('watch'));
      expect(await next(2), '< connected(${b.hex})');
      network.onPeerConnected!(a, Underlay.pan, null); // a second session
      network.onPeerConnected!(c, Underlay.lan, null);
      expect(await next(3), '< connected(${c.hex})');
      network.onPeerDisconnected!(b, Underlay.pan); // still over the LAN
      network.onPeerDisconnected!(a, Underlay.wan); // still over the PAN
      network.onPeerDisconnected!(b, Underlay.lan);
      expect(await next(4), '< lost(${b.hex})');
      network.onPeerDisconnected!(b, Underlay.lan); // no session to end
      network.onPeerDisconnected!(a, Underlay.pan);
      expect(await next(5), '< lost(${a.hex})');
      expect(shown(out), [
        '< connected(${a.hex})',
        '< connected(${b.hex})',
        '< connected(${c.hex})',
        '< lost(${b.hex})',
        '< lost(${a.hex})',
      ]);
    });

    test('a reachable stream has lost(K) for each peer declared and not '
        'retired with which the layer has no session, once both the peer and '
        'the stream are declared', () async {
      // IGLP 7a3a34b, the paragraph after Definition "Seam Predicates": "It
      // reports lost(K) for each peer K that the program has declared and not
      // retired, and with which the layer has no session, once both the peer
      // and the stream are declared" (audit issue 305).
      final kp = generateKeyPair();
      final network = _WireNetwork(kp, _Wire());
      final agent = AgentRuntime(
        agentId: 'reacher',
        program: peerReacher,
        rootSelfGlpPath: root,
        keyPair: kp,
        network: network,
      );
      final out = _Lines();
      agent.onOutput = out.add;
      await agent.initialize();
      final [a, b, c, d, e] = [for (var i = 0; i < 5; i++) generateKeyPair().pub];
      Future<void> say(String f, PubKey k) =>
          agent.injectUserInput(StructTerm(f, [ConstTerm(k.hex)]));

      network.onPeerConnected!(b, Underlay.pan, null);
      await say('peer', a); // the peer before the stream, no session
      await say('peer', b); // a session over the PAN
      await say('peer', c); // retired before the stream
      await say('retired', c);
      expect(shown(out), isEmpty);
      await agent.injectUserInput(ConstTerm('watch'));
      expect(shown(out), ['< connected(${b.hex})', '< lost(${a.hex})']);

      await say('peer', d); // the stream before the peer, no session
      await say('peer', b); // a cycle after it; b has a session
      expect(shown(out).skip(2), ['< lost(${d.hex})']);
      await say('peer', d); // declared already
      await say('peer', b); // a cycle after it; b has a session
      expect(shown(out), hasLength(3));

      network.onPeerConnected!(e, Underlay.lan, null);
      await say('peer', e);
      await say('peer', b); // a cycle after it; b has a session
      expect(shown(out).skip(3), ['< connected(${e.hex})']);

      // A further declaration begins again.
      await agent.injectUserInput(ConstTerm('watch'));
      expect(shown(out).skip(4), unorderedEquals([
        '< closed',
        '< connected(${b.hex})',
        '< connected(${e.hex})',
        '< lost(${a.hex})',
        '< lost(${d.hex})',
      ]));
    });

    test('a reachable declaration survives a restart, and is fed by the '
        'layer instantiated again', () async {
      // IGLP 0c77e47, Implementation Notes, "Persistence": the store keeps
      // "the nearby and reachable declarations"; the sessions are the
      // layer's, reported again by the new layer.
      final kp = generateKeyPair();
      final store = MemoryAgentStateStore();
      final agent = AgentRuntime(
        agentId: 'reacher',
        program: reacher,
        rootSelfGlpPath: root,
        keyPair: kp,
        network: _WireNetwork(kp, _Wire()),
        stateStore: store,
      );
      await agent.initialize();
      await agent.injectUserInput(ConstTerm('watch'));
      expect(agent.runtime!.reachableStreams.isDeclared('wan'), isTrue);
      expect(await agent.save(), isTrue);

      final second = _WireNetwork(kp, _Wire());
      final again = AgentRuntime(
        agentId: 'reacher',
        program: reacher,
        rootSelfGlpPath: root,
        keyPair: kp,
        network: second,
        stateStore: store,
      );
      final out = _Lines();
      again.onOutput = out.add;
      await again.initialize();
      expect(again.firstStart, isFalse);
      expect(again.runtime!.reachableStreams.isDeclared('wan'), isTrue);
      final peer = generateKeyPair().pub;
      second.onPeerConnected!(peer, Underlay.wan, null);
      expect(await out.lineWhere((l) => l.startsWith('< ')),
          '< connected(${peer.hex})');

      // The session ended with the application, and none is made after the
      // next restart.
      expect(await again.save(), isTrue);
      final last = AgentRuntime(
        agentId: 'reacher',
        program: reacher,
        rootSelfGlpPath: root,
        keyPair: kp,
        network: _WireNetwork(kp, _Wire()),
        stateStore: store,
      );
      final out3 = _Lines();
      last.onOutput = out3.add;
      await last.initialize();
      expect(await out3.lineWhere((l) => l.startsWith('< ')),
          '< lost(${peer.hex})');
    });

    test("the layer's onPeerConnected and onPeerDisconnected are recorded for "
        'peer_app/2, and still reach the host', () async {
      // GLP-Spec appendix-guards, "Networking seam" (5fab8ac): peer_app(P, A)
      // assigns app(D, N, V) of the app attested in the layer's session with
      // P, unattested where that session is unattested, or none where the
      // layer has no session with P; the kernel reads what the layer
      // reported with onPeerConnected (GNA api.tex, Section 2.3).
      final wire = _Wire();
      final kp = generateKeyPair();
      final network = _WireNetwork(kp, wire);
      final agent = AgentRuntime(
        agentId: 'a',
        program: play,
        rootSelfGlpPath: root,
        keyPair: kp,
        network: network,
      );
      final seen = <String>[];
      agent.onPeerConnected = (pk, u, application) => seen.add('$u $application');
      agent.onPeerDisconnected = (pk, u) => seen.add('$u down');
      await agent.initialize();
      final attested = generateKeyPair().pub;
      final unattested = generateKeyPair().pub;
      const app =
          Application(developer: 'TEAM', name: 'app.grassroots', version: 7);

      expect(agent.ctx!.peerSession(attested), isNull);
      network.onPeerConnected!(attested, Underlay.wan, app);
      network.onPeerConnected!(unattested, Underlay.pan, null);
      expect(agent.ctx!.peerSession(attested)?.application, app);
      expect(agent.ctx!.peerSession(unattested), isNotNull);
      expect(agent.ctx!.peerSession(unattested)!.application, isNull,
          reason: 'an unattested session');

      network.onPeerDisconnected!(attested, Underlay.wan);
      expect(agent.ctx!.peerSession(attested), isNull,
          reason: 'no session over any underlay');
      expect(seen, [
        '${Underlay.wan} $app',
        '${Underlay.pan} null',
        '${Underlay.wan} down',
      ]);
    });

    test('the agent\'s key is the layer\'s: the host hands the runtime no key '
        'pair, the layer holding the private key (the GLP paper f265fec, '
        '"Identity and signature"; IGLP 07a2b00, "The contract")', () async {
      final wire = _Wire();
      final kp = generateKeyPair();
      final other = generateKeyPair();
      final network = _WireNetwork(kp, wire);
      final agent = AgentRuntime(
        agentId: 'a',
        program: play,
        rootSelfGlpPath: root,
        network: network,
      );
      addTearDown(agent.dispose);
      expect(agent.name, kp.pub.hex, reason: 'named by the layer\'s key');
      expect(agent.publicKey, kp.pub);
      expect(
          () => AgentRuntime(
                agentId: 'a',
                program: play,
                rootSelfGlpPath: root,
                keyPair: other,
                network: _WireNetwork(kp, wire),
              ),
          throwsArgumentError,
          reason: 'an agent has one key, its name: a pair given must be the '
              'layer\'s');
    });

    test('a coordinator delivers nothing to an agent over a given network',
        () async {
      final kp = generateKeyPair();
      final agent = AgentRuntime(
        agentId: 'a',
        program: symbolic,
        rootSelfGlpPath: root,
        keyPair: kp,
        network: _WireNetwork(kp, _Wire()),
      );
      await agent.initialize();
      await expectLater(
          agent.onMadMessageReceived('b', Uint8List(0)), throwsStateError);
    });
  });

  group('AgentRuntime over the simulation', () {
    test('a reachable declaration has the agents the router reports over the '
        'PAN', () async {
      // IGLP 7a3a34b, the paragraph after Definition "Seam Predicates": "a
      // stream of the agents the layer connects to, over any underlay" (audit
      // issue 305).
      final agent = AgentRuntime(
        agentId: 'reacher',
        program: reacher,
        rootSelfGlpPath: root,
      );
      final out = _Lines();
      agent.onOutput = out.add;
      await agent.initialize();
      await agent.injectUserInput(ConstTerm('watch'));
      expect(agent.runtime!.reachableStreams.isDeclared('wan'), isTrue);
      final peer = generateKeyPair().pub;
      agent.onConnectivityEvent(peer, Underlay.pan, ConnectivityEvent.connected);
      agent.onConnectivityEvent(
          peer, Underlay.pan, ConnectivityEvent.disconnected);
      expect(await out.lineWhere((l) => l.startsWith('< lost')),
          '< lost(${peer.hex})');
      expect(shown(out),
          ['< connected(${peer.hex})', '< lost(${peer.hex})']);
    });

    test('an unknown sender is a fault: its message is dropped and reported, '
        'not received from \'?\'', () async {
      final agent = AgentRuntime(
        agentId: 'a',
        program: symbolic,
        rootSelfGlpPath: root,
      );
      final out = <String>[];
      final logs = <String>[];
      agent.onOutput = out.add;
      agent.onLog = (_, m) => logs.add(m);
      await agent.initialize();
      expect(agent.name, 'a', reason: 'the simulation names agents symbolically');

      final stranger = generateKeyPair().pub;
      agent.ctx!.network!.onMessageReceived!(
          stranger, Uint8List.fromList([0, 1, 2]), 'm', 's', Underlay.pan);
      expect(out, contains('[ERROR] a message from ${stranger.hex}, which '
          'names no agent, is dropped'));
      expect(logs.where((l) => l.startsWith('MAD_ERROR') && !l.contains('dropped')),
          isEmpty,
          reason: 'the message is not received, so nothing decodes it');
    });
  });

  group('with no layer bound', () {
    test('a reachable declaration stands, its stream carries nothing, and '
        'remove(reachable) closes it', () async {
      // IGLP 0c77e47, Implementation Notes, "One interface": "Where no layer
      // is bound at all --- the REPL, a test run without the simulation ---
      // ... a nearby or reachable declaration stands and its stream carries
      // nothing"; GLP-Spec cb9df43, "Networking seam": "remove(reachable)
      // ends the declaration and closes its stream".
      final out = <String>[];
      final engine = GlpEngine(rootSelfGlpPath: root);
      engine.runtime.outputCallback = out.add;
      expect(
          engine.loadSource('''
procedure watched.
watched :- declare(reachable(S)), watch(S?).
procedure watch(Stream(Reach)?).
watch([R | S]) :- ground(R?) | send_to_user([R?]), watch(S?).
watch([]) :- send_to_user([closed]).
procedure ended.
ended :- remove(reachable).
''', filename: '${dir.path}/no_layer.glp'),
          isTrue);
      expect((await engine.runGoal('watched')).failed, isFalse);
      expect(engine.runtime.reachableStreams.isDeclared('wan'), isTrue);
      expect(out, isEmpty);
      expect((await engine.runGoal('ended')).failed, isFalse);
      expect(engine.runtime.reachableStreams.isDeclared('wan'), isFalse);
      expect(out, ['closed']);
    });
  });

  // IsolateManager boots a simulation alone (IGLP, Implementation Notes,
  // "Boot": "A boot is for a simulation; a deployed agent is booted by its
  // application"), each agent's key made at its spawn: until 2026-11-02 it also
  // ran agents over given layers, each named in the boot clause by a key made
  // before the boot, and three tests here held that.  A deployed agent over a
  // given layer is AgentRuntime's, above.
}
