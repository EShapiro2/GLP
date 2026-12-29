/// A cold call whose term is no `msg(_, M)`, or a variable that nobody assigns, stops neither the directory's agent nor the rendezvous server's: each answers the next message.  Any agent may send these two a cold call, whatever its program and runtime.  send_to_net/1 sends no such term, so the test writes the payloads itself.
@Timeout.none
library;

import 'dart:async';
import 'dart:typed_data';

import 'package:glp_runtime/multiagent/agent_runtime.dart';
import 'package:glp_runtime/multiagent/glp_network.dart';
import 'package:glp_runtime/multiagent/identity.dart' show PersonIdentity;
import 'package:glp_runtime/multiagent/mad_helpers.dart' show GlobalName;
import 'package:glp_runtime/multiagent/simulation_network.dart';
import 'package:glp_runtime/runtime/terms.dart';
import 'package:glp_runtime/wire/payload_codec.dart';
import 'package:test/test.dart';

typedef _KeyPair = ({PubKey pub, Uint8List priv});

void main() {
  for (final odd in ['the constant foo', 'an unassigned variable']) {
    for (final server in ['gds', 'rv']) {
      test('${server}_agent.glp answers the message after $odd', () async {
        final wire = _Wire();
        final me = generateKeyPair(), eve = generateKeyPair();
        final answers = _Lines();
        final eveNet = _WireNetwork(eve, wire)
          ..onMessageReceived = (from, payload, id, sent, underlay) => answers
              .add('${PayloadCodec.deserializeValuePayload(payload).value}');
        final agent = AgentRuntime(
            agentId: server,
            program: '../programs/examples/rendezvous/${server}_agent.glp',
            rootSelfGlpPath: '../programs/self.glp',
            network: _WireNetwork(me, wire));
        addTearDown(agent.dispose);
        agent.onOutput = (line) {
          if (line.startsWith('< ')) answers.add(line);
        };
        await agent.initialize();
        var serial = 1;
        void cold(Term t) => eveNet.send(
            me.pub,
            Uint8List.fromList(PayloadCodec.createSerializerPayload(
                GlobalName.writer(me.pub.hex, 0), t,
                serial: serial++, senderIncarnation: 0)));
        Term good(int i) => StructTerm('msg', [
              ConstTerm(me.pub.hex),
              server == 'gds'
                  ? StructTerm('supply', [ConstTerm('eve$i'), ConstTerm(nil)])
                  : StructTerm('reach', [
                      ConstTerm('eve'),
                      ConstTerm('unsigned'),
                      GlobalName.writer(eve.pub.hex, 100 + i).toTerm()
                    ])
            ]);
        cold(good(1));
        cold(odd == 'the constant foo'
            ? ConstTerm('foo')
            : GlobalName.reader(eve.pub.hex, 200).toTerm());
        cold(good(2));
        await answers.count(2);
        expect(
            answers,
            server == 'gds'
                ? unorderedEquals(['< links(eve1, [])', '< links(eve2, [])'])
                : ['Const(rejected)', 'Const(rejected)']);
      });
    }
  }
}

/// The answers, which the test waits on by their number and by no clock.
class _Lines extends Iterable<String> {
  final List<String> _lines = [];
  final List<(int, Completer<void>)> _waits = [];

  @override
  Iterator<String> get iterator => _lines.iterator;

  void add(String line) {
    _lines.add(line);
    _waits.removeWhere((w) {
      if (_lines.length < w.$1) return false;
      w.$2.complete();
      return true;
    });
  }

  Future<void> count(int n) {
    if (_lines.length >= n) return Future.value();
    final done = Completer<void>();
    _waits.add((n, done));
    return done.future;
  }
}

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
  void acknowledge(String messageId) {}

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
