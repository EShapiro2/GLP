import 'dart:async';

import 'package:bonsoir/bonsoir.dart';
import 'package:flutter/foundation.dart';

import 'package:grassroots_networking_core/src/models/identity.dart';

/// LAN discovery per spec `GLP_Networking_API` §LAN Discovery.
///
/// Two agents on the same local network find each other and communicate
/// directly — no BLE radio and no rendezvous server. Discovery uses DNS-SD
/// over multicast DNS: the agent advertises an instance of the service type
/// `_grassroots._udp` on the local domain and browses for instances of it.
///
/// The advertised instance name is a rotating token — the first 8 bytes,
/// hex-encoded, of SHA-256("glp lan suffix" | pk | T), with the same 15-minute
/// slot T as the BLE suffix — and the instance's SRV record carries the
/// agent's LAN address and bound UDP port. The token lets anyone who knows
/// the agent's public key recognize it before contact (current and adjacent
/// slots); to anyone else it is an identifier that changes every slot. The
/// advertisement carries no key and no other identifying payload.
///
/// This service owns advertising, browsing, and slot rotation. Recognition
/// (matching browsed tokens against known peers' keys) and contact (a UDP
/// path, ANNOUNCE, and Noise with the recognized key as the expected static)
/// live in the coordinator, reached through [onInstanceResolved].
class LanDiscoveryService {
  LanDiscoveryService({required this.identity});

  static const String serviceType = '_grassroots._udp';

  final GrassrootsIdentity identity;

  _Advertisement? _advertisement;
  BonsoirDiscovery? _discovery;
  StreamSubscription<BonsoirDiscoveryEvent>? _discoverySub;
  Timer? _slotTimer;
  int? _advertisedSlot;
  int? _port;
  bool _running = false;

  /// Fired when a browsed instance resolves: the rotating [token] (lowercase
  /// instance name) and the `ip:port` it advertises. The coordinator decides
  /// whether the token matches a known peer (Closed) or is a cold-call
  /// opportunity (Open).
  void Function(String token, String address)? onInstanceResolved;

  bool get isRunning => _running;

  /// Start advertising our current-slot token on [port] and browsing for
  /// other instances. Re-advertises on each slot boundary so the token
  /// rotates with the BLE suffix.
  Future<void> start({required int port}) async {
    if (_running) return;
    _running = true;
    _port = port;
    await _advertiseForCurrentSlot();
    await _startBrowsing();
    _scheduleSlotRotation();
    debugPrint('[lan] discovery started (port $port, '
        'token ${identity.lanToken})');
  }

  /// Advertise this slot's token on the bound port, withdrawing the
  /// advertisement it replaces.  The new one is recorded before any await,
  /// so a [stop] that comes while it is being registered withdraws it too.
  Future<void> _advertiseForCurrentSlot() async {
    final slot = GrassrootsIdentity.currentBleSlot();
    if (_advertisedSlot == slot && _advertisement != null) return;
    final token =
        GrassrootsIdentity.deriveLanTokenForSlot(identity.publicKey, slot);
    final previous = _advertisement;
    final advertisement = _Advertisement(BonsoirService(
      name: token,
      type: serviceType,
      port: _port!,
    ));
    _advertisement = advertisement;
    _advertisedSlot = slot;
    await previous?.withdraw();
    await advertisement.publish();
    debugPrint('[lan] advertising $token.$serviceType on port $_port');
  }

  /// Browse for instances, each found one resolved to its SRV address and
  /// port, and each resolved one followed where it moves.
  ///
  /// On Android the browser cannot be left waiting on a resolution: a
  /// resolution of an instance the platform has lost waits until a record of
  /// that name is served again, perhaps never, and bonsoir_android resolves
  /// one instance at a time for the whole process (`BonsoirServiceDiscovery
  /// .kt`, `isResolverBusy` and `resolveQueue`), so every later resolution
  /// waits behind it (device run 11, 2026-12-19: Alice's resolution of Bob's
  /// `65f4d22d518ac435 (2)`, asked 12 ms after the platform had lost it,
  /// never returned, and no instance of Bob's resolved for 18 minutes).  An
  /// instance can be lost while its resolution is asked: a registration its
  /// agent withdraws as it completes, of a port the agent has left.  So an
  /// instance lost while its resolution is outstanding ends this browser,
  /// whose stop takes its queued resolutions off the process's queue and
  /// frees the resolver, and a new browser is started, which is told afresh
  /// of every instance the platform serves.
  ///
  /// A resolved instance that keeps its name and moves to another port is
  /// told as an update, not found again (device run 11: Bob's
  /// `65f4d22d518ac435 (3)` moved from 53237 to 38335 at 22:14:33.789), so
  /// an update is reported as a resolution is.
  Future<void> _startBrowsing() async {
    final discovery = BonsoirDiscovery(type: serviceType);
    _discovery = discovery;
    try {
      await discovery.initialize();
    } catch (_) {
      if (identical(_discovery, discovery)) _discovery = null;
      rethrow;
    }
    if (!identical(_discovery, discovery)) {
      // Stopped, or replaced, while it was being set up.
      await discovery.stop();
      return;
    }
    // The instances whose resolution was asked and has not returned.
    final resolving = <String>{};
    _discoverySub = discovery.eventStream?.listen((event) {
      switch (event) {
        case BonsoirDiscoveryServiceFoundEvent(:final service):
          // Resolve to obtain the SRV address/port.
          resolving.add(service.name);
          unawaited(service.resolve(discovery.serviceResolver));
        case BonsoirDiscoveryServiceResolvedEvent(:final service):
          resolving.remove(service.name);
          _handleResolved(service);
        case BonsoirDiscoveryServiceUpdatedEvent(:final service):
          if (service.port <= 0) break;
          debugPrint('[lan] instance ${service.name} updated');
          _handleResolved(service);
        case BonsoirDiscoveryServiceLostEvent(:final service):
          if (resolving.remove(service.name) &&
              identical(_discovery, discovery)) {
            debugPrint('[lan] instance ${service.name} lost while its '
                'resolution is outstanding; browsing afresh');
            unawaited(_browseAfresh());
          }
        default:
          break;
      }
    });
    await discovery.start();
  }

  /// End the running browser and start a new one, unless the service has
  /// stopped or started another meanwhile.
  Future<void> _browseAfresh() async {
    await _stopBrowsing();
    if (!_running || _discovery != null) return;
    try {
      await _startBrowsing();
    } catch (e) {
      debugPrint('[lan] browsing afresh failed: $e');
    }
  }

  Future<void> _stopBrowsing() async {
    final subscription = _discoverySub;
    final discovery = _discovery;
    _discoverySub = null;
    _discovery = null;
    await subscription?.cancel();
    await discovery?.stop();
  }

  /// Feed a resolved service as the browser would, so recognition can be
  /// exercised without a live responder on the machine.
  @visibleForTesting
  void debugHandleResolved(BonsoirService service) => _handleResolved(service);

  void _handleResolved(BonsoirService service) {
    final instance = service.name.toLowerCase();
    final token = lanTokenOfInstanceName(instance);
    // Our own advertisement echoes back — ignore every token we may
    // currently be advertising under.
    if (GrassrootsIdentity.candidateLanTokens(identity.publicKey)
        .contains(token)) {
      return;
    }
    // Prefer an IPv4 literal when the platform reports several addresses.
    final addresses = service.hostAddresses;
    if (addresses.isEmpty) return;
    var host = addresses.firstWhere(
      (a) => a.contains('.') && !a.contains(':'),
      orElse: () => addresses.first,
    );
    if (host.isEmpty) return;
    // Normalize a trailing-dot mDNS hostname; prefer literal addresses when
    // the platform hands one back.
    if (host.endsWith('.')) host = host.substring(0, host.length - 1);
    final address = host.contains(':') && !host.startsWith('[')
        ? '[$host]:${service.port}'
        : '$host:${service.port}';
    debugPrint('[lan] resolved instance $instance at $address');
    onInstanceResolved?.call(token, address);
  }

  void _scheduleSlotRotation() {
    _slotTimer?.cancel();
    final slotMs = GrassrootsIdentity.bleSlotDuration.inMilliseconds;
    final nowMs = DateTime.now().millisecondsSinceEpoch;
    final untilNext = slotMs - (nowMs % slotMs) + 1000;
    _slotTimer = Timer(Duration(milliseconds: untilNext), () async {
      if (!_running) return;
      try {
        await _advertiseForCurrentSlot();
      } catch (e) {
        debugPrint('[lan] slot re-advertise failed: $e');
      }
      _scheduleSlotRotation();
    });
  }

  Future<void> stop() async {
    _running = false;
    _slotTimer?.cancel();
    _slotTimer = null;
    await _stopBrowsing();
    final advertisement = _advertisement;
    _advertisement = null;
    _advertisedSlot = null;
    await advertisement?.withdraw();
  }
}

/// One registration of the agent's instance with the platform's DNS-SD
/// responder: one slot's token on one bound port.  The SRV record carries
/// "the agent's LAN address and bound UDP port" (GNA, LAN), so a
/// registration of a port the agent has left is withdrawn, and the
/// withdrawal sticks.
///
/// On Android a registration completes asynchronously, after
/// `BonsoirBroadcast.start` has returned, and bonsoir_android drops a stop
/// that comes before it completes (`BonsoirAction.dispose` unregisters only
/// an active registration): the platform then completes the registration
/// and serves the port the agent has left, under the token's name, which
/// makes the next registration of that name collide and be renamed
/// `<token> (2)` (device run 10, 2026-12-19: Bob's registrations of ports
/// 43603 and 38621, never withdrawn).  So the registration's events are
/// watched from the start, and a registration that completes after its
/// withdrawal is stopped again then.
class _Advertisement {
  _Advertisement(this.service);

  final BonsoirService service;
  late final BonsoirBroadcast _broadcast = BonsoirBroadcast(service: service);
  StreamSubscription<BonsoirBroadcastEvent>? _events;
  bool _withdrawn = false;

  /// Register with the platform, unless withdrawn meanwhile.
  Future<void> publish() async {
    await _broadcast.initialize();
    _events = _broadcast.eventStream?.listen(_onEvent, onError: (Object e) {
      debugPrint('[lan] advertisement of ${service.name} on port '
          '${service.port} failed: $e');
    });
    if (_withdrawn) {
      await _end();
      return;
    }
    await _broadcast.start();
  }

  /// Withdraw the registration: at once where the platform has completed
  /// it, and where it has not, when it does ([_onEvent]).
  Future<void> withdraw() async {
    if (_withdrawn) return;
    _withdrawn = true;
    // Not initialized yet: [publish] sees the withdrawal and starts nothing.
    if (!_broadcast.isReady) return;
    await _broadcast.stop();
  }

  void _onEvent(BonsoirBroadcastEvent event) {
    switch (event) {
      case BonsoirBroadcastNameAlreadyExistsEvent(:final service):
        debugPrint('[lan] the responder renamed ${this.service.name} on port '
            '${this.service.port} to ${service.name}');
      case BonsoirBroadcastStartedEvent():
        if (_withdrawn) {
          debugPrint('[lan] withdrawing ${service.name} on port '
              '${service.port}: it registered after its stop');
          unawaited(_broadcast.stop());
        }
      case BonsoirBroadcastStoppedEvent():
        unawaited(_end());
      default:
        break;
    }
  }

  Future<void> _end() async {
    final events = _events;
    _events = null;
    await events?.cancel();
  }
}

/// The recognition token an instance name carries: the name itself, or,
/// where the multicast DNS responder renamed the instance because another
/// held its name on the link (RFC 6762 §9), the name without the ` (n)` the
/// rename appended.  Android's responder renamed a returning agent's
/// `<token>` to `<token> (2)` and `<token> (3)` (device run 10, 2026-12-19),
/// which no known key matched until the slot turned.
String lanTokenOfInstanceName(String name) {
  final renamed = RegExp(r'^(.*) \(\d+\)$').firstMatch(name);
  return renamed == null ? name : renamed.group(1)!;
}

/// Resolve a browsed LAN token against a set of known public keys: the key
/// whose current-or-adjacent-slot token matches, or null when no known peer
/// matches (spec §LAN Discovery — under Closed trust the token serves only
/// to recognize known peers, and unmatched instances are ignored).
Uint8List? matchLanToken(String token, Iterable<Uint8List> knownKeys,
    {DateTime? now}) {
  final normalized = token.toLowerCase();
  for (final key in knownKeys) {
    if (GrassrootsIdentity.candidateLanTokens(key, now: now)
        .contains(normalized)) {
      return key;
    }
  }
  return null;
}
