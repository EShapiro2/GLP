/// The networking layer of the Grassroots App on a phone: GNA's layer,
/// instantiated once for the agent, running the PAN over Bluetooth, the LAN
/// over the local network and the WAN over the Internet, and the runtime's
/// network interface over it, GNA's glue ([GrassrootsGlpNetwork]).  The WAN is
/// run for the rendezvous server and reconnection over the Internet (GSA #2
/// Cowork, Code_inbox.md 2026-11-08 07:11 UTC: "the phone's layer runs the WAN
/// too").  The WAN has no trust level: the layer connects over it only to
/// known peers and declared rendezvous servers, and answers inbound WAN
/// contact only from a key in the known-peer set (GNA, Section "Networking
/// API": "a trust level on the WAN cannot be written"; Section "Session
/// Establishment": "on the WAN except on a rendezvous server, it answers an
/// IK first message only from a key in the known-peer set"), which the
/// operating system fills with every person its person knows (GSA paper,
/// Appendix "The Operating System", "Nearby"; place.glp, declare(peer(K))).
/// A test build accepts development attestations (GSA #2 Cowork, the same
/// mail: "a test build accepts development attestations").
///
/// The key pair (GNA, Section "Identity": "The key pair is generated and
/// persisted above the networking layer and is supplied to the layer's
/// constructor when it is instantiated"; IGLP, Implementation Notes, "Boot":
/// the runtime "makes the agent's key pair from a seed drawn from outside the
/// program --- the SHA-256 of the clock, the device's hardware identifiers and
/// the persona's name ... --- and keeps it across restarts ... so the key pair
/// is made once, at the agent's first start"; "a deployed agent is spawned by
/// its application with ... its key made the same way"): read from the
/// platform's secure store, where the layer's embedding keeps it
/// ([IdentityStore]), or, at the first start, made from that seed
/// ([PersonIdentity.forPersona]) and kept there.  Where the app refuses the
/// identity saved, it asks the person whether to delete it and make a new one
/// (saved_identity.dart).
///
/// The layer (GNA, Section "Instantiation"): the key pair, the underlays it
/// runs, PAN, LAN and WAN, and the platform's attestation, the native producer
/// where the app registers one, and otherwise a platform with no attestation,
/// whose peers report it unattested (GNA, Section "Session Establishment",
/// Attestation).  The trust of both proximity underlays is Closed until the
/// operating system declares it open, on GPE:1 (GNA, "Trust levels": "both
/// levels default to Closed"; GSA paper, Appendix "The Operating System",
/// "Nearby").
library;

import 'package:glp_runtime/multiagent/glp_network.dart' as glp;
import 'package:grassroots_networking/grassroots_networking.dart';
import 'package:grassroots_networking_glue/grassroots_glp_network.dart';
import 'package:redux/redux.dart';
import 'app_identity.dart' show RunningAppAttestation;
import 'saved_identity.dart' show keptIdentity;
import 'package:sodium_libs/sodium_libs_sumo.dart';

/// The layer on the phone, the runtime's interface over it, and the agent's
/// key, the layer's: the layer holds the key pair, private half included, and
/// signs with it; the host and the runtime hold the public key (GNA,
/// decision 39; the GLP paper f265fec, appendix-guards, "Identity and
/// signature"; IGLP 07a2b00, Implementation Notes, "The contract").  Until
/// 2026-11-10 the host held the pair and handed it to the runtime.
class PhoneNetwork {
  final GrassrootsNetwork layer;
  final glp.GlpNetwork network;
  final glp.PubKey key;

  /// Whether the layer brought up a transport, Bluetooth or the local
  /// network ([GrassrootsNetwork.initialize]).
  bool get transports => _transports;
  bool _transports = false;

  /// The layer's attestation: the platform's, signing the version of the app
  /// whose program the agent runs, which the host gives it once the runtime
  /// has decided it ([RunningAppAttestation.give]); until then no session is
  /// attested.
  final RunningAppAttestation attestation;

  PhoneNetwork._(this.layer, this.network, this.key, this.attestation);

  /// [make], then [start].
  static Future<PhoneNetwork> open(
      {required String persona,
      required Future<bool> Function() askNewIdentity,
      List<Middleware<AppState>> middleware = const []}) async {
    final net = await make(
        persona: persona,
        askNewIdentity: askNewIdentity,
        middleware: middleware);
    await net.start();
    return net;
  }

  /// Instantiate the layer for the agent of [persona], with the agent's key
  /// pair.  Until [start] the layer reaches nobody: it records what the
  /// runtime declares to it, and saves in its queue each message that the
  /// runtime sends (test/layer_before_start_test.dart).  The store the layer reduces its actions in runs
  /// [middleware] on each action before it is reduced: in a debuggable build
  /// the reporter's (lib/debuglog/app_reporting.dart), and none otherwise.
  /// Where the app refuses the saved identity, [askNewIdentity] tells the
  /// person and asks for a new one, and on any answer but yes this throws
  /// `SavedIdentityRefused` ([keptIdentity]).
  static Future<PhoneNetwork> make(
      {required String persona,
      required Future<bool> Function() askNewIdentity,
      void Function(String step)? step,
      List<Middleware<AppState>> middleware = const []}) async {
    final sodium = await SodiumSumoInit.init();
    step?.call('sodium ready');
    final identity = await keptIdentity(persona, askNew: askNewIdentity);
    step?.call('identity read');
    final attestation = RunningAppAttestation(NativePlatformAttestation(
        verifier: const AttestationVerifier(allowAppAttestDevelopment: true)));
    final layer = GrassrootsNetwork(
      identity: identity,
      underlays: const {Underlay.pan, Underlay.lan, Underlay.wan},
      platformAttestation: attestation,
      // The place predicates' platform half, which the Runner registers on
      // iOS (AppDelegate.swift) and Android (MainActivity.kt): "the
      // constructor takes the geofencing binding behind PlaceGeofenceBackend,
      // which each build's entry point passes for the platform it is built
      // for" (GNA e48a3fb, Implementation Notes).  Without it the layer threw
      // on every declare(place(P, R, E)) (GLP pull request 268, expectation 5).
      placeGeofenceBackend: PlatformPlaceGeofenceBackend(),
      store: Store<AppState>(appReducer,
          initialState: const AppState(), middleware: middleware),
      sodium: sodium,
    );
    final network = GrassrootsGlpNetwork(layer);
    return PhoneNetwork._(
      layer,
      network,
      glp.PubKey.fromList(identity.publicKey),
      attestation,
    );
  }

  /// Start the layer: it asks the person for the leaves its transports need,
  /// brings them up, and delivers what its queue holds.
  Future<void> start() async {
    _transports = await layer.initialize();
    if (_transports) await layer.start();
  }

  Future<void> dispose() => layer.dispose();
}
