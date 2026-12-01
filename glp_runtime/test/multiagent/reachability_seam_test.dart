/// Tests for the seam predicates peer_reachable/2, peer_underlays/2 and
/// discovered_peers/2 and their kernels '_peer_reachable', '_peer_underlays'
/// and '_discovered_peers', over GLP-Networking-API's isPeerReachable(pk),
/// peerUnderlays(pk) and {pan,lan}.getPeers() (Section "Complete API
/// Summary").
///
/// NOT IN THE PAPERS: neither GLP-Spec's appendix-guards nor
/// GLP-Networking-API's Section "The Seam" puts these three functions behind
/// a system predicate.  The three are added for a tester on the phones
/// (phones/networking-acts; programs/social/graph/core/layer.glp) and wait on
/// the papers' owners.  What is tested here is what programs/self.glp says of
/// them: reachable or unreachable; the underlays, each pan, lan or wan; the
/// keys of the agents nearby on one proximity underlay, each once; and,
/// where no layer is bound, unreachable, [] and [].

import 'dart:io';
import 'dart:typed_data';

import 'package:test/test.dart';
import 'package:glp_runtime/compiler/error.dart' show CompileError;
import 'package:glp_runtime/compiler/lexer.dart';
import 'package:glp_runtime/compiler/parser.dart';
import 'package:glp_runtime/engine/glp_engine.dart';
import 'package:glp_runtime/multiagent/glp_network.dart';

/// A layer that reaches the peers of [underlays] over the underlays given,
/// and finds the agents nearby of [discovered].
class _ReachNetwork extends GlpNetwork {
  final Map<String, List<Underlay>> underlays = {};
  final List<DiscoveredPeer> discovered = [];

  @override
  bool isPeerReachable(PubKey pk) => (underlays[pk.hex] ?? const []).isNotEmpty;
  @override
  List<Underlay> peerUnderlays(PubKey pk) => underlays[pk.hex] ?? const [];
  @override
  List<DiscoveredPeer> getPeers() => List.of(discovered);

  // --- Not exercised here ---
  @override
  PubKey getIdentity() => throw UnimplementedError();
  @override
  void putKnownPeer(PubKey pk) {}
  @override
  void removeKnownPeer(PubKey pk) {}
  @override
  Future<String> send(PubKey pk, Uint8List payload) => Future.value('s');
  @override
  void acknowledge(String messageId) {}
  @override
  Uint8List sign(Uint8List message) => throw UnimplementedError();
  @override
  bool verify(PubKey signer, Uint8List message, Uint8List signature) =>
      throw UnimplementedError();
  @override
  void setTrustLevel(ProximityUnderlay underlay, TrustLevel level) {}
  @override
  String? getPublicAddress() => null;
  @override
  String? networkIdentity() => null;
  @override
  void putPeerAddress(PubKey pk, String address) {}
  @override
  void putRendezvousServer(PubKey pk, String address) {}
  @override
  void removeRendezvousServer(PubKey pk) {}
  @override
  String? observedPeerAddress(PubKey pk) => null;
  @override
  void punchUdp(String address) {}
  @override
  Future<PlaceCentre?> declarePlace(
          String place, PlaceCentre? centre, double radiusMetres) =>
      Future.value(null);
  @override
  Future<void> removePlace(String place) => Future.value();
}

/// A 64-character hex public key, distinct per [seed].
String _hex(int seed) => List.generate(
        32, (i) => ((seed + i) & 0xff).toRadixString(16).padLeft(2, '0'))
    .join();

/// A madGLP engine with [network] bound, capturing `_output`; or, with no
/// [network], one with no layer bound, the REPL's own ([mad] false) or one
/// in madGLP mode with no GlpNetwork.
GlpEngine _engine(List<String> out, {GlpNetwork? network, bool mad = true}) {
  final engine =
      GlpEngine(rootSelfGlpPath: File('../programs/self.glp').absolute.path);
  if (mad) engine.enableMadGLP(agentId: 'alice');
  engine.runtime.outputCallback = out.add;
  if (network != null) engine.madContext!.network = network;
  return engine;
}

const _emit = '''
procedure emit_r(Reachability?).
emit_r(R) :- ground(R?) | send_to_user([R?]).
procedure emit_us(List(PeerUnderlay)?).
emit_us(Us) :- ground(Us?) | send_to_user([Us?]).
procedure emit_ks(List(Key)?).
emit_ks(Ks) :- ground(Ks?) | send_to_user([Ks?]).
''';

void main() {
  group('peer_reachable/2 and peer_underlays/2', () {
    test('a peer the layer reaches over the PAN and the WAN: reachable, '
        '[pan, wan]', () async {
      final out = <String>[];
      final network = _ReachNetwork();
      final peer = _hex(1);
      network.underlays[peer] = [Underlay.pan, Underlay.wan];
      final engine = _engine(out, network: network);
      engine.loadSource('''
${_emit}procedure go.
go :- peer_reachable('$peer', R), emit_r(R?), peer_underlays('$peer', Us), emit_us(Us?).
''');
      final result = await engine.runGoal('go');
      expect(result.succeeded, isTrue);
      expect(out, unorderedEquals(['reachable', '[pan, wan]']));
    });

    test('a peer the layer does not reach: unreachable, []', () async {
      final out = <String>[];
      final engine = _engine(out, network: _ReachNetwork());
      engine.loadSource('''
${_emit}procedure go.
go :- peer_reachable('${_hex(2)}', R), emit_r(R?), peer_underlays('${_hex(2)}', Us), emit_us(Us?).
''');
      final result = await engine.runGoal('go');
      expect(result.succeeded, isTrue);
      expect(out, unorderedEquals(['unreachable', '[]']));
    });
  });

  group('discovered_peers/2', () {
    test('the keys of the agents nearby on the underlay asked, each once, in '
        'the order the layer gives them', () async {
      final out = <String>[];
      final network = _ReachNetwork();
      final a = PubKey.fromHex(_hex(3)), b = PubKey.fromHex(_hex(4));
      network.discovered
        ..add(DiscoveredPeer(a, ProximityUnderlay.pan))
        ..add(DiscoveredPeer(b, ProximityUnderlay.lan))
        ..add(DiscoveredPeer(a, ProximityUnderlay.lan))
        ..add(DiscoveredPeer(a, ProximityUnderlay.pan));
      final engine = _engine(out, network: network);
      engine.loadSource('''
${_emit}procedure go(ProximityUnderlay?).
go(U) :- ground(U?) | discovered_peers(U?, Ks), emit_ks(Ks?).
''');
      expect((await engine.runGoal('go(pan)')).succeeded, isTrue);
      expect(out, ['[${a.hex}]']);
      out.clear();
      expect((await engine.runGoal('go(lan)')).succeeded, isTrue);
      expect(out, ['[${b.hex}, ${a.hex}]']);
    });
  });

  group('no layer bound: a layer that observes nothing', () {
    for (final mad in [false, true]) {
      final where = mad ? 'madGLP, no GlpNetwork' : 'the REPL, no MadContext';
      test('$where: unreachable, [] and []', () async {
        final out = <String>[];
        final engine = _engine(out, mad: mad);
        engine.loadSource('''
${_emit}procedure go.
go :- peer_reachable('${_hex(5)}', R), emit_r(R?), peer_underlays('${_hex(5)}', Us), emit_us(Us?), discovered_peers(lan, Ks), emit_ks(Ks?).
''');
        final result = await engine.runGoal('go');
        expect(result.succeeded, isTrue);
        expect(out, unorderedEquals(['unreachable', '[]', '[]']));
      });
    }
  });

  group('the declarations', () {
    test('typed as programs/self.glp declares them, and held to them by the '
        'checker', () {
      final root = Parser(
              Lexer(File('../programs/self.glp').readAsStringSync()).tokenize())
          .parseModule();
      String decl(String name, int arity) => root.procDeclarations
          .singleWhere((d) => d.name == name && d.arity == arity)
          .toString();
      expect(decl('peer_reachable', 2),
          'procedure peer_reachable(Key?, Reachability).');
      expect(decl('peer_underlays', 2),
          'procedure peer_underlays(Key?, List(PeerUnderlay)).');
      expect(decl('discovered_peers', 2),
          'procedure discovered_peers(ProximityUnderlay?, List(Key)).');
      expect(
          root.typeDefs
              .singleWhere((t) => t.name == 'PeerUnderlay')
              .alternatives
              .map((a) => '$a'),
          ['pan', 'lan', 'wan']);

      final engine = _engine(<String>[], network: _ReachNetwork());
      expect(
          () => engine.loadSource('''
procedure go.
go :- discovered_peers(wan, Ks), take(Ks?).
procedure take(List(Key)?).
take(_).
'''),
          throwsA(isA<CompileError>().having(
              (e) => e.message, 'message', contains('Type checking failed'))),
          reason: 'wan is not a proximity underlay');
    });
  });
}
