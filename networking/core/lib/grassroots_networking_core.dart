/// Pure-Dart core of the Grassroots networking layer.
///
/// Everything protocol-bearing lives here — identity, wire format, Noise
/// sessions, attestation, message routing, Redux state, and the UDP transport — with
/// no Flutter dependency, so the same internals serve the Flutter package
/// (which re-exports this library) and headless server embeddings
/// (`dart compile exe`; see `HeadlessGrassrootsNetwork` and `bin/`).
library;

export 'src/models/identity.dart';
export 'src/models/packet.dart';
export 'src/models/peer.dart';
export 'src/models/block.dart';
export 'src/models/underlay.dart';
export 'src/models/underlay_api.dart';
export 'src/models/rendezvous_server.dart';
export 'src/protocol/protocol_handler.dart';
export 'src/protocol/fragment_handler.dart';
export 'src/protocol/message_transport.dart';
export 'src/protocol/outbound_queue_store.dart';
export 'src/session/noise_session_manager.dart';
export 'src/session/platform_attestation.dart';
export 'src/session/application.dart';
export 'src/session/attestation_verifier.dart';
export 'src/routing/message_router.dart';
export 'src/store/store.dart';
export 'src/transport/transport_service.dart';
export 'src/transport/udp_transport_service.dart';
export 'src/transport/address_utils.dart';
export 'src/transport/ip_address.dart';
export 'src/transport/ip_address_io.dart';
export 'src/transport/stun_binding.dart';
export 'src/transport/websocket_client_carrier.dart';
export 'src/transport/websocket_server_carrier.dart';
export 'src/transport/webrtc_card.dart';
export 'src/transport/webrtc_engine.dart';
export 'src/transport/webrtc_carrier.dart';
export 'src/transport/webrtc_lan.dart';
export 'src/transport/local_network.dart';
export 'src/paths/path_order.dart';
export 'src/paths/path_record.dart';
export 'src/paths/path_scores.dart';
export 'src/places/place_registry.dart';
export 'src/platform/compat.dart';
export 'src/headless/headless_grassroots_network.dart';
export 'src/headless/known_peers_persistence.dart';
// The native libsodium loader on the VM, and nothing in a browser (where
// dart:js_interop is), whose libsodium is sodium.js
// (no_native_libsodium.dart).
export 'src/headless/libsodium_loader.dart'
    if (dart.library.js_interop) 'src/headless/no_native_libsodium.dart';
