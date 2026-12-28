import 'dart:async';

import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';

/// The platform side of bonsoir as bonsoir_android 7.1.4 runs it over
/// Android's NsdManager, behind bonsoir's method channel, so that the LAN
/// discovery service's own code runs in a test.
///
/// What it keeps of Android: a registration completes asynchronously, after
/// `broadcast.start` has returned, when the test says so ([FakeRegistration.
/// complete]); a `broadcast.stop` unregisters only a completed registration
/// and is dropped otherwise (`BonsoirAction.dispose`, which stops only an
/// active action); the completion is told only to a Dart listener of the
/// registration's event channel (`eventSink?.success`).
///
/// What it keeps of Android's browsing, as bonsoir_android 7.1.4 runs it
/// (`BonsoirServiceDiscovery.kt`, read in `~/.pub-cache`):
/// - a browser that starts is told of every instance the platform serves,
///   and of each one served later, once (`onServiceFound`, `:141`); of one
///   withdrawn, that it is lost (`onServiceLost`, `:152`);
/// - a resolution is asked by name, and refused, as an error on the
///   browser's events, when the browser no longer holds the instance
///   (`resolveService`, `:234`);
/// - one resolution runs at a time for the whole process, the others
///   queued in the order asked (`isResolverBusy` and `resolveQueue`, `:53`,
///   `:58`, `:310`), the next started only when the running one is answered
///   (`resolveNextInQueue`, `:320`), and nothing taken off the queue when its
///   instance is lost;
/// - the platform answers the resolution of an instance it serves, and the
///   resolution of a name it no longer serves waits until a record of that
///   name is served again (device run 11, 2026-12-19, Alice's
///   `dumpsys servicediscovery`: resolution 8709, registered at 22:08:53.411
///   after the platform had lost its instance at 22:08:53.401, answered at
///   22:14:33.999 when the name was served again; resolution 8711, of an
///   instance lost at 22:14:34.002, still waiting at 22:31);
/// - a resolved instance is followed: the platform tells an update at once
///   with the address just resolved, and a move of it to another address as
///   a later update (`registerServiceInfoCallback`, `:298`, and
///   `onServiceUpdated`, `:277`; Android's `ServiceInfoCallback
///   .onServiceUpdated` "will only be called once the service is found",
///   `NsdManager.java:1005`, and device run 11's dump shows a
///   `SERVICE_UPDATED` right after every `Register a ServiceInfoListener`);
/// - a found instance's TXT record is read, and told as an update of the
///   instance as found, with no address (`queryTxtRecord` and
///   `onServiceTxtRecordFound`, `:190`, `:207`);
/// - a browser the platform fails to start is told so as an error carrying
///   the platform's error code, and disposed of (`onStartDiscoveryFailed`,
///   `:136`);
/// - a browser's stop removes its queued resolutions and frees the resolver
///   when the queue is then empty (`dispose`, `:355`), and leaves a
///   resolution the platform runs to run on.
class FakeNsd {
  FakeNsd._(this._messenger);

  static const _channel = MethodChannel('fr.skyost.bonsoir');

  final TestDefaultBinaryMessenger _messenger;

  /// Every registration asked for, in order.
  final List<FakeRegistration> registrations = [];

  final Map<int, FakeRegistration> _byId = {};
  final Map<int, MockStreamHandlerEventSink> _browsers = {};
  final Completer<void> _browsing = Completer<void>();

  /// Install the fake on the test binary messenger for the current test.
  static FakeNsd install() {
    final messenger =
        TestDefaultBinaryMessengerBinding.instance.defaultBinaryMessenger;
    final nsd = FakeNsd._(messenger);
    messenger.setMockMethodCallHandler(_channel, nsd._handle);
    addTearDown(() => messenger.setMockMethodCallHandler(_channel, null));
    return nsd;
  }

  /// The registrations the platform serves, or will once it completes them:
  /// asked for and not unregistered.
  Iterable<FakeRegistration> get served =>
      registrations.where((r) => r.started && !r.unregistered);

  /// The registration asked for on [port].
  FakeRegistration onPort(int port) =>
      registrations.singleWhere((r) => r.port == port);

  /// Completes once a browser listens for resolved instances.
  Future<void> get browsing => _browsing.future;

  /// A browsed instance named [name] resolves at [host]:[port], as the
  /// platform reports one.
  void resolve(String name, String host, int port) {
    for (final sink in _browsers.values) {
      sink.success({
        'id': 'discoveryServiceResolved',
        'service': {
          'service.name': name,
          'service.type': '_grassroots._udp',
          'service.port': port,
          'service.hostAddresses': [host],
          'service.attributes': <String, String>{},
        },
      });
    }
  }

  // ----- Browsing -----

  /// The instances the platform serves on the link: name → address.
  final Map<String, ({String host, int port})> _instances = {};

  /// Per started browser, the instances bonsoir_android holds as found
  /// (`services`), and those of them it resolved and follows.
  final Map<int, Set<String>> _found = {};
  final Map<int, Set<String>> _followed = {};

  /// The process's one resolver: busy, and the resolutions queued behind it.
  bool _resolverBusy = false;
  final List<_Resolution> _resolveQueue = [];

  /// Resolutions the platform runs and has not answered.
  final List<_Resolution> _unanswered = [];

  /// Instances the platform loses as their resolution is asked.
  final Set<String> _lostAsResolutionAsked = {};

  final Map<String, Completer<void>> _asked = {};

  /// How many browsers were started.
  int browsersStarted = 0;

  int _startsToFail = 0;

  /// The platform fails the next [count] browser starts, as at its limit of
  /// a client's outstanding requests (`NsdManager.FAILURE_MAX_LIMIT`, 4).
  void failBrowserStarts(int count) => _startsToFail = count;

  /// The platform serves an instance named [name] at [host]:[port]: every
  /// browser is told it is found, and a resolution waiting on the name is
  /// answered.
  void serve(String name, String host, int port) {
    _instances[name] = (host: host, port: port);
    for (final id in _found.keys.toList()) {
      _tellFound(id, name);
    }
    for (final resolution in _unanswered.toList()) {
      if (resolution.name != name) continue;
      _unanswered.remove(resolution);
      _answer(resolution);
    }
  }

  /// The instance's goodbye: the platform no longer serves it, and every
  /// browser that holds it is told it is lost.
  void withdraw(String name) {
    _instances.remove(name);
    _tellLost(name);
  }

  /// The platform serves an instance and loses it again as its resolution is
  /// asked, after the browser has taken the resolution and before it is told
  /// of the loss: a registration of a port its agent has left, withdrawn as
  /// it completes (device run 11, cycle 2: Bob's `65f4d22d518ac435` on
  /// 52625, found at 22:08:53.401 and lost 0.4 ms later, its resolution
  /// registered at 22:08:53.411).
  void serveLostAsResolved(String name, String host, int port) {
    _lostAsResolutionAsked.add(name);
    serve(name, host, port);
  }

  /// Whether a resolved instance is followed.  On iOS none is: bonsoir_darwin
  /// 7.1.2 ends a resolution with its first answer (`resolveCallback`), and
  /// its browser tells a change of name or attributes only.
  bool followsResolved = true;

  /// The instance [name] keeps its name and moves to [port]: every browser
  /// that resolved it is told the update, where it is followed.
  void move(String name, int port) {
    final at = _instances[name]!;
    _instances[name] = (host: at.host, port: port);
    if (!followsResolved) return;
    for (final id in _followed.keys.toList()) {
      if (!_followed[id]!.contains(name)) continue;
      _browsers[id]?.success({
        'id': 'discoveryServiceUpdated',
        'service': _serviceJson(name, at.host, port),
      });
    }
  }

  /// Completes once a browser asks to resolve the instance [name].
  Future<void> resolutionAsked(String name) =>
      _asked.putIfAbsent(name, Completer<void>.new).future;

  Map<String, Object?> _serviceJson(String name, String? host, int port) => {
        'service.name': name,
        'service.type': '_grassroots._udp',
        'service.port': port,
        if (host != null) 'service.hostAddresses': [host],
        'service.attributes': <String, String>{},
      };

  void _tellFound(int id, String name) {
    final found = _found[id];
    if (found == null || !found.add(name)) return;
    _browsers[id]?.success({
      'id': 'discoveryServiceFound',
      'service': _serviceJson(name, null, 0),
    });
    // Its TXT record, read: the instance as found, with its attributes.
    _browsers[id]?.success({
      'id': 'discoveryServiceUpdated',
      'service': {
        ..._serviceJson(name, null, 0),
        'service.attributes': <String, String>{'lib': 'bonsoir'},
      },
    });
  }

  void _tellLost(String name) {
    for (final id in _found.keys.toList()) {
      if (!_found[id]!.remove(name)) continue;
      _followed[id]!.remove(name);
      _browsers[id]?.success({
        'id': 'discoveryServiceLost',
        'service': _serviceJson(name, null, 0),
      });
    }
  }

  void _resolveService(int id, String name) {
    _asked.putIfAbsent(name, Completer<void>.new);
    if (!_asked[name]!.isCompleted) _asked[name]!.complete();
    final lostNow = _lostAsResolutionAsked.remove(name);
    if (lostNow) _instances.remove(name);
    if (!(_found[id]?.contains(name) ?? false)) {
      _browsers[id]?.error(
        code: 'discoveryError',
        message: 'Trying to resolve an undiscovered service : $name of type '
            '_grassroots._udp.',
      );
      return;
    }
    final resolution = _Resolution(id, name);
    if (_resolverBusy) {
      _resolveQueue.add(resolution);
    } else {
      _resolverBusy = true;
      _run(resolution);
    }
    if (lostNow) _tellLost(name);
  }

  void _run(_Resolution resolution) {
    if (_instances.containsKey(resolution.name)) {
      _answer(resolution);
    } else {
      _unanswered.add(resolution);
    }
  }

  void _answer(_Resolution resolution) {
    final at = _instances[resolution.name]!;
    final followed = _followed[resolution.id];
    if (followed != null) {
      followed.add(resolution.name);
      _browsers[resolution.id]?.success({
        'id': 'discoveryServiceResolved',
        'service': _serviceJson(resolution.name, at.host, at.port),
      });
      // The instance is followed from now on, and the platform tells its
      // current state at once.
      _browsers[resolution.id]?.success({
        'id': 'discoveryServiceUpdated',
        'service': _serviceJson(resolution.name, at.host, at.port),
      });
    }
    if (_resolveQueue.isEmpty) {
      _resolverBusy = false;
    } else {
      _run(_resolveQueue.removeAt(0));
    }
  }

  void _startBrowser(int id) {
    browsersStarted++;
    if (_startsToFail > 0) {
      _startsToFail--;
      _browsers[id]?.error(
        code: 'discoveryError',
        message: 'Bonsoir has encountered an error during discovery : '
            '_grassroots._udp (error 4).',
        details: 4,
      );
      return;
    }
    _found[id] = {};
    _followed[id] = {};
    for (final name in _instances.keys.toList()) {
      _tellFound(id, name);
    }
  }

  void _stopBrowser(int id) {
    _resolveQueue.removeWhere((r) => r.id == id);
    if (_resolveQueue.isEmpty) _resolverBusy = false;
    _found.remove(id);
    _followed.remove(id);
  }

  Future<Object?> _handle(MethodCall call) async {
    final args = Map<String, Object?>.from(call.arguments as Map);
    final id = args['id']! as int;
    switch (call.method) {
      case 'broadcast.initialize':
        final registration = FakeRegistration._(
          id: id,
          name: args['service.name']! as String,
          port: args['service.port']! as int,
          service: {
            for (final entry in args.entries)
              if (entry.key.startsWith('service.')) entry.key: entry.value,
          },
        );
        registrations.add(registration);
        _byId[id] = registration;
        _messenger.setMockStreamHandler(
          EventChannel('fr.skyost.bonsoir.broadcast.$id'),
          MockStreamHandler.inline(
            onListen: (arguments, events) => registration._sink = events,
            onCancel: (arguments) => registration._sink = null,
          ),
        );
        return true;
      case 'broadcast.start':
        _byId[id]?.started = true;
        return true;
      case 'broadcast.stop':
        _byId[id]?._stop();
        return true;
      case 'discovery.initialize':
        _messenger.setMockStreamHandler(
          EventChannel('fr.skyost.bonsoir.discovery.$id'),
          MockStreamHandler.inline(
            onListen: (arguments, events) {
              _browsers[id] = events;
              if (!_browsing.isCompleted) _browsing.complete();
            },
            onCancel: (arguments) => _browsers.remove(id),
          ),
        );
        return true;
      case 'discovery.start':
        _startBrowser(id);
        return true;
      case 'discovery.stop':
        _stopBrowser(id);
        return true;
      case 'discovery.resolveService':
        _resolveService(id, args['name']! as String);
        return true;
    }
    return null;
  }
}

/// A resolution a browser asked of the process's resolver.
class _Resolution {
  _Resolution(this.id, this.name);

  final int id;
  final String name;
}

/// One registration asked of the fake platform.
class FakeRegistration {
  FakeRegistration._({
    required this.id,
    required this.name,
    required this.port,
    required Map<String, Object?> service,
  }) : _service = service;

  final int id;
  final String name;
  final int port;
  final Map<String, Object?> _service;

  MockStreamHandlerEventSink? _sink;

  /// `broadcast.start` was called: the platform was asked to register.
  bool started = false;

  /// The platform completed the registration and serves it.
  bool registered = false;

  /// The platform withdrew the registration.
  bool unregistered = false;

  /// The `broadcast.stop` calls the platform dropped, the registration not
  /// having completed.
  int droppedStops = 0;

  final Completer<void> _withdrawn = Completer<void>();

  /// Completes when the platform withdraws the registration.
  Future<void> get withdrawn => _withdrawn.future;

  /// Whether a Dart listener holds the registration's event channel: what
  /// Android tells of the registration reaches the app only then.
  bool get watched => _sink != null;

  /// The platform completes the registration (`onServiceRegistered`) and
  /// tells it on the event channel, to a listener if there is one.
  void complete() {
    if (!started || unregistered) {
      throw StateError('registration $id on port $port was not asked for');
    }
    registered = true;
    _sink?.success({'id': 'broadcastStarted', 'service': _service});
  }

  /// The platform ends a registration it had completed, as iOS does while the
  /// app is suspended: it tells the error, disposes of the registration, and
  /// tells it stopped (bonsoir_darwin 7.1.2, `BonsoirServiceBroadcast.swift`,
  /// `registerCallback` and `dispose`).
  void fail() {
    registered = false;
    unregistered = true;
    _sink?.error(
      code: 'broadcastError',
      message: 'Bonsoir service failed to broadcast : $name (error : -65569).',
      details: -65569,
    );
    _sink?.success({'id': 'broadcastStopped', 'service': _service});
  }

  void _stop() {
    // Withdrawn already: bonsoir_android has disposed of the registration,
    // and a further stop finds nothing to stop.
    if (unregistered) return;
    if (!registered) {
      droppedStops++;
      return;
    }
    registered = false;
    unregistered = true;
    if (!_withdrawn.isCompleted) _withdrawn.complete();
    _sink?.success({'id': 'broadcastStopped', 'service': _service});
  }
}
