import 'dart:async';

import 'package:bonsoir/bonsoir.dart';
import 'package:flutter/foundation.dart';
import 'package:flutter/services.dart' show PlatformException;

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
    ), onFailed: _advertisementFailed);
    _advertisement = advertisement;
    _advertisedSlot = slot;
    await previous?.withdraw();
    await advertisement.publish();
    debugPrint('[lan] advertising $token.$serviceType on port $_port');
  }

  /// The platform failed [advertisement], or ended it, as iOS does while the
  /// app is suspended: none stands until [ensureAdvertising].
  void _advertisementFailed(_Advertisement advertisement) {
    if (identical(_advertisement, advertisement)) _advertisement = null;
  }

  /// Advertise again if the platform has ended the advertisement while the
  /// service runs.  Called on the heartbeat, as [ensureBrowsing] is.
  Future<void> ensureAdvertising() async {
    if (!_running || _advertisement != null) return;
    try {
      await _advertiseForCurrentSlot();
    } catch (e) {
      debugPrint('[lan] advertising again failed: $e');
    }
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
  /// of every instance the platform serves.  The stop frees the resolver
  /// only when no other browser of the process has a resolution queued
  /// (`dispose`): this service's is the process's only one, and the
  /// coordinator stops one service before it starts the next.  The stop
  /// leaves the platform's own resolution of the lost instance registered,
  /// since bonsoir_android never stops a resolution.
  ///
  /// A resolved instance that keeps its name and moves to another port is
  /// told as an update, not found again (device run 11: Bob's
  /// `65f4d22d518ac435 (3)` moved from 53237 to 38335 at 22:14:33.789).  The
  /// platform also tells an update at once after every resolution, with the
  /// address just resolved, and one when the instance's TXT record is read
  /// (`BonsoirServiceDiscovery.kt`, `registerServiceInfoCallback` and
  /// `onServiceTxtRecordFound`), so an update is reported only when it
  /// carries an address other than the one last reported for the instance.
  ///
  /// A browser the platform fails to start, or fails to start again, leaves
  /// browsing off until [ensureBrowsing], which the heartbeat calls.
  Future<void> _startBrowsing() async {
    final discovery = BonsoirDiscovery(type: serviceType);
    _discovery = discovery;
    try {
      await discovery.initialize();
    } catch (_) {
      if (identical(_discovery, discovery)) _browsingEnded();
      rethrow;
    }
    if (!identical(_discovery, discovery)) {
      // Stopped, or replaced, while it was being set up.
      await discovery.stop();
      return;
    }
    // The instances whose resolution was asked and has not returned.
    final resolving = <String>{};
    // The address last reported for each instance.
    final reported = <String, String>{};
    _discoverySub = discovery.eventStream?.listen((event) {
      switch (event) {
        case BonsoirDiscoveryServiceFoundEvent(:final service):
          // Resolve to obtain the SRV address/port.
          resolving.add(service.name);
          unawaited(service.resolve(discovery.serviceResolver));
        case BonsoirDiscoveryServiceResolvedEvent(:final service):
          resolving.remove(service.name);
          final address = _addressOf(service);
          if (address != null) reported[service.name] = address;
          _handleResolved(service);
        case BonsoirDiscoveryServiceUpdatedEvent(:final service):
          final address = _addressOf(service);
          if (address == null || address == reported[service.name]) break;
          reported[service.name] = address;
          debugPrint('[lan] instance ${service.name} moved to $address');
          _handleResolved(service);
        case BonsoirDiscoveryServiceLostEvent(:final service):
          reported.remove(service.name);
          if (resolving.remove(service.name) &&
              identical(_discovery, discovery)) {
            debugPrint('[lan] instance ${service.name} lost while its '
                'resolution is outstanding; browsing afresh');
            _restartBrowsing();
          }
        default:
          break;
      }
    }, onError: (Object error) {
      // bonsoir_android tells a browser the platform failed to start
      // (`onStartDiscoveryFailed`) as an error carrying the platform's error
      // code, and disposes of it; a resolution asked of an instance already
      // lost (`resolveService`) as one carrying none.
      if (error is PlatformException &&
          error.details is int &&
          identical(_discovery, discovery)) {
        debugPrint('[lan] browsing failed (${error.message}); the next '
            'heartbeat starts it again');
        final subscription = _discoverySub;
        _discoverySub = null;
        unawaited(subscription?.cancel());
        // Disposed of on the platform already; its stop frees the channel.
        unawaited(discovery.stop().catchError((Object _) {}));
        _browsingEnded();
        return;
      }
      debugPrint('[lan] browsing: $error');
    });
    try {
      await discovery.start();
    } catch (_) {
      if (identical(_discovery, discovery)) {
        final subscription = _discoverySub;
        _discoverySub = null;
        unawaited(subscription?.cancel());
        _browsingEnded();
      }
      rethrow;
    }
  }

  /// A restart of browsing in flight ([_browseAfresh]).
  Future<void>? _browsingAfresh;

  void _restartBrowsing() {
    late final Future<void> restart;
    restart = _browseAfresh().whenComplete(() {
      if (identical(_browsingAfresh, restart)) _browsingAfresh = null;
    });
    _browsingAfresh = restart;
  }

  /// A dial to a resolved instance's address went unanswered: browse afresh
  /// on an Apple device, whose browser never tells that a resolved instance
  /// has moved to another port.  A new browser is told of every instance
  /// where it is now.  On Android the browser that stands follows them.
  void lookAgain() {
    if (defaultTargetPlatform != TargetPlatform.iOS &&
        defaultTargetPlatform != TargetPlatform.macOS) {
      return;
    }
    if (!_running || _discovery == null || _browsingAfresh != null) return;
    _restartBrowsing();
  }

  /// End the running browser and start a new one, unless the service has
  /// stopped or started another meanwhile.
  Future<void> _browseAfresh() async {
    try {
      await _stopBrowsing();
      if (!_running || _discovery != null) return;
      await _startBrowsing();
    } catch (e) {
      debugPrint('[lan] browsing afresh failed: $e; the next heartbeat '
          'starts it again');
    }
  }

  /// Start browsing again if it has ended while the service runs: a browser
  /// the platform failed to start, or a restart that failed.  Called on the
  /// heartbeat, as a failed dial is made again at the next tick (GNA,
  /// Implementation Notes, decision 49).
  Future<void> ensureBrowsing() async {
    final afresh = _browsingAfresh;
    if (afresh != null) await afresh;
    if (!_running || _discovery != null || _browsingAfresh != null) return;
    debugPrint('[lan] browsing is off; starting it again');
    try {
      await _startBrowsing();
    } catch (e) {
      debugPrint('[lan] starting browsing again failed: $e');
    }
  }

  final List<Completer<void>> _browsingOffWaits = [];

  /// Completes once the service runs with browsing off: at once if it does
  /// now, otherwise when browsing next ends with no browser after it.  For
  /// tests, here and through `GrassrootsNetwork.debugLanBrowsingOff`.
  Future<void> debugBrowsingOff() {
    if (_running && _discovery == null && _browsingAfresh == null) {
      return Future.value();
    }
    final wait = Completer<void>();
    _browsingOffWaits.add(wait);
    return wait.future;
  }

  /// The running browser has ended with none after it.
  void _browsingEnded() {
    _discovery = null;
    for (final wait in _browsingOffWaits) {
      wait.complete();
    }
    _browsingOffWaits.clear();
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

  /// The `ip:port` a resolved [service] carries, or null where it carries
  /// no address or no port (an instance not yet resolved).
  static String? _addressOf(BonsoirService service) {
    if (service.port <= 0) return null;
    // Prefer an IPv4 literal when the platform reports several addresses.
    final addresses = service.hostAddresses;
    if (addresses.isEmpty) return null;
    var host = addresses.firstWhere(
      (a) => a.contains('.') && !a.contains(':'),
      orElse: () => addresses.first,
    );
    if (host.isEmpty) return null;
    // Normalize a trailing-dot mDNS hostname; prefer literal addresses when
    // the platform hands one back.
    if (host.endsWith('.')) host = host.substring(0, host.length - 1);
    return host.contains(':') && !host.startsWith('[')
        ? '[$host]:${service.port}'
        : '$host:${service.port}';
  }

  void _handleResolved(BonsoirService service) {
    final instance = service.name.toLowerCase();
    final token = lanTokenOfInstanceName(instance);
    // Our own advertisement echoes back — ignore every token we may
    // currently be advertising under.
    if (GrassrootsIdentity.candidateLanTokens(identity.publicKey)
        .contains(token)) {
      return;
    }
    final address = _addressOf(service);
    if (address == null) return;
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
    // A restart in flight has its old browser's stop to send; it is sent
    // before this stop returns, so the next service's resolutions are not
    // queued beside the old browser's.
    await _browsingAfresh;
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
  _Advertisement(this.service, {required this.onFailed});

  final BonsoirService service;

  /// Told when the platform fails or ends the registration, which it then
  /// disposes of, before its withdrawal.
  final void Function(_Advertisement) onFailed;
  late final BonsoirBroadcast _broadcast = BonsoirBroadcast(service: service);
  StreamSubscription<BonsoirBroadcastEvent>? _events;
  bool _withdrawn = false;

  /// Register with the platform, unless withdrawn meanwhile.
  Future<void> publish() async {
    await _broadcast.initialize();
    _events = _broadcast.eventStream?.listen(_onEvent, onError: (Object e) {
      debugPrint('[lan] advertisement of ${service.name} on port '
          '${service.port} failed: $e');
      if (!_withdrawn) onFailed(this);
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
