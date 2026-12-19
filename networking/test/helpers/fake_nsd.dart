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
      case 'discovery.stop':
      case 'discovery.resolveService':
        return true;
    }
    return null;
  }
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
