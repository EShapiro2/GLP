/// The sound and the notice of a Sphere App at an atom that may disturb its
/// person, as a message: the program tells `sounds(Key)`, Key the agent whose
/// page a tap opens (sphere_host.dart).  The program decides what sounds, and
/// so keeps the quiet hours; this file only makes the sound.
///
/// The notice names nobody: a locked phone shows it to anyone (the check of
/// Child Rights by Design, 2026-12-31, item 2).
library;

import 'package:flutter_local_notifications/flutter_local_notifications.dart';

import 'sphere_host.dart' show SphereFile;

class SphereNotices {
  final _plugin = FlutterLocalNotificationsPlugin();
  final SphereFile _sphere;

  /// Opens the page of an agent, by its key.
  final void Function(String key) _open;

  SphereNotices(this._sphere, this._open);

  /// The phone asks for the leave at [askLeave], and not before.
  static const _askLater = DarwinInitializationSettings(
      requestAlertPermission: false,
      requestBadgePermission: false,
      requestSoundPermission: false);

  /// The key of the notice by which the app was opened, or null.
  Future<String?> start() async {
    await _plugin.initialize(
        const InitializationSettings(
            android: AndroidInitializationSettings('@mipmap/ic_launcher'),
            iOS: _askLater,
            macOS: _askLater),
        onDidReceiveNotificationResponse: (r) {
      final key = r.payload;
      if (key != null && key.isNotEmpty) _open(key);
    });
    final launch = await _plugin.getNotificationAppLaunchDetails();
    return launch?.didNotificationLaunchApp ?? false
        ? launch!.notificationResponse?.payload
        : null;
  }

  /// Asks for the leave to show notices.
  Future<void> askLeave() async {
    await _plugin
        .resolvePlatformSpecificImplementation<
            AndroidFlutterLocalNotificationsPlugin>()
        ?.requestNotificationsPermission();
    await _plugin
        .resolvePlatformSpecificImplementation<
            IOSFlutterLocalNotificationsPlugin>()
        ?.requestPermissions(alert: true, sound: true);
  }

  /// One notice for each agent, the newest in place of the older ones.
  Future<void> sound(String key) => _plugin.show(
      key.hashCode & 0x7fffffff,
      _sphere.name,
      _sphere.word('new'),
      const NotificationDetails(
          android: AndroidNotificationDetails('sounds', 'Messages',
              importance: Importance.high,
              priority: Priority.high,
              category: AndroidNotificationCategory.message),
          iOS: DarwinNotificationDetails(presentSound: true),
          macOS: DarwinNotificationDetails(presentSound: true)),
      payload: key);
}
