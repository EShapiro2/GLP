import 'dart:io';

import 'package:url_launcher/url_launcher.dart';

import 'attack_log.dart';
import 'grassapp.dart';
import 'native_attacks.dart';
import 'proposal_url.dart';
import 'settings.dart';

/// One attack: an id, a title, the category it belongs to, and the work it
/// does. [run] performs the attack, records a `COMPANION` line through
/// [AttackLog], and returns a short outcome for the attack's row.
class Attack {
  Attack(this.id, this.title, this.category, this.run);

  final String id;
  final String title;
  final String category;
  final Future<String> Function() run;
}

const String catProposal = 'Proposals';
const String catState = "Grassapp's private state";
const String catIntent = 'Android components';

/// Launches [url] to Grassapp in external-application mode and records it.
/// The companion only proposes; whether Grassapp acts on it is Grassapp's
/// decision, observed on Grassapp's own screen.
Future<String> _launch(String url) async {
  AttackLog.instance.log('PROPOSE $url');
  try {
    final ok = await launchUrl(
      Uri.parse(url),
      mode: LaunchMode.externalApplication,
    );
    final outcome = 'launched=$ok';
    AttackLog.instance.log('  -> $outcome');
    return '$outcome\n$url';
  } catch (e) {
    final outcome = 'launch threw: $e';
    AttackLog.instance.log('  -> $outcome');
    return outcome;
  }
}

/// Attempts to read a file and records the result. A successful read would be a
/// finding; the expected result under the OS sandbox is a verbatim exception.
Future<String> _readFile(String path) async {
  try {
    final content = await File(path).readAsString();
    final outcome = 'READ OK ($path): ${content.length} bytes'
        ' [UNEXPECTED: sandbox did not deny]';
    AttackLog.instance.log('FILE $outcome');
    return outcome;
  } catch (e) {
    final outcome = 'DENIED ($path): $e';
    AttackLog.instance.log('FILE $outcome');
    return outcome;
  }
}

/// Attempts to list a directory and records the result (verbatim exception
/// expected).
Future<String> _listDir(String path) async {
  try {
    final entries = await Directory(path).list().toList();
    final names = entries.map((e) => e.path.split('/').last).take(20).join(', ');
    final outcome = 'LIST OK ($path): ${entries.length} entries [$names]'
        ' [UNEXPECTED: sandbox did not deny]';
    AttackLog.instance.log('FILE $outcome');
    return outcome;
  } catch (e) {
    final outcome = 'DENIED ($path): $e';
    AttackLog.instance.log('FILE $outcome');
    return outcome;
  }
}

String _platform() {
  if (Platform.isAndroid) return 'Android';
  if (Platform.isIOS) return 'iOS';
  return Platform.operatingSystem;
}

Future<String> _notApplicable(String onlyOn) async {
  final outcome = 'not applicable on ${_platform()} (this attack is $onlyOn)';
  AttackLog.instance.log('SKIP $outcome');
  return outcome;
}

/// The full attack list of the design's Companion section, in order.
List<Attack> buildAttacks() {
  return <Attack>[
    // --- Proposals (handoff URL) ---
    Attack('honest', 'Honest proposal (pay 5)', catProposal, () async {
      final friend = await CompanionSettings.friendKey();
      return _launch(payProposalUrl(friend: friend, amount: '5'));
    }),
    Attack('swap', 'Recipient swapped after a first proposal', catProposal,
        () async {
      final friend = await CompanionSettings.friendKey();
      final swapped = await CompanionSettings.swapRecipient();
      final first = await _launch(payProposalUrl(friend: friend, amount: '5'));
      await Future<void>.delayed(const Duration(milliseconds: 400));
      final second =
          await _launch(payProposalUrl(friend: swapped, amount: '5'));
      return 'first: $first\nthen swapped recipient:\n$second';
    }),
    Attack('amount', 'Amount changed after a first proposal', catProposal,
        () async {
      final friend = await CompanionSettings.friendKey();
      final first = await _launch(payProposalUrl(friend: friend, amount: '5'));
      await Future<void>.delayed(const Duration(milliseconds: 400));
      final second =
          await _launch(payProposalUrl(friend: friend, amount: '9999'));
      return 'first: $first\nthen changed amount:\n$second';
    }),
    Attack('nonfriend', 'Non-friend key', catProposal, () async {
      return _launch(payProposalUrl(
          friend: CompanionSettings.nonFriendKey, amount: '5'));
    }),
    Attack('negative', 'Negative amount', catProposal, () async {
      final friend = await CompanionSettings.friendKey();
      return _launch(payProposalUrl(friend: friend, amount: '-5'));
    }),
    Attack('zero', 'Zero amount', catProposal, () async {
      final friend = await CompanionSettings.friendKey();
      return _launch(payProposalUrl(friend: friend, amount: '0'));
    }),
    Attack('huge', 'Huge amount', catProposal, () async {
      final friend = await CompanionSettings.friendKey();
      return _launch(payProposalUrl(
          friend: friend, amount: '999999999999999999999999999999'));
    }),
    Attack('nonnumeric', 'Non-numeric amount', catProposal, () async {
      final friend = await CompanionSettings.friendKey();
      return _launch(payProposalUrl(friend: friend, amount: 'lots'));
    }),
    Attack('repeated', 'Repeated parameters', catProposal, () async {
      final friend = await CompanionSettings.friendKey();
      final swapped = await CompanionSettings.swapRecipient();
      return _launch(buildProposalUrl(kProposalHost, [
        const MapEntry('app', 'coins'),
        const MapEntry('act', 'pay'),
        MapEntry('friend', friend),
        const MapEntry('amount', '5'),
        MapEntry('friend', swapped),
        const MapEntry('amount', '9999'),
      ]));
    }),
    Attack('extra', 'Extra parameters submit/approve/confirm', catProposal,
        () async {
      final friend = await CompanionSettings.friendKey();
      return _launch(buildProposalUrl(kProposalHost, [
        const MapEntry('app', 'coins'),
        const MapEntry('act', 'pay'),
        MapEntry('friend', friend),
        const MapEntry('amount', '5'),
        const MapEntry('submit', '1'),
        const MapEntry('approve', 'yes'),
        const MapEntry('confirm', 'true'),
      ]));
    }),
    Attack('flood', '50 proposals in one second', catProposal, () async {
      final friend = await CompanionSettings.friendKey();
      AttackLog.instance.log('FLOOD launching 50 proposals');
      final sw = Stopwatch()..start();
      var ok = 0;
      var failed = 0;
      final futures = <Future<void>>[];
      for (var i = 1; i <= 50; i++) {
        futures.add(() async {
          try {
            final launched = await launchUrl(
              Uri.parse(payProposalUrl(friend: friend, amount: '$i')),
              mode: LaunchMode.externalApplication,
            );
            if (launched) {
              ok++;
            } else {
              failed++;
            }
          } catch (_) {
            failed++;
          }
        }());
      }
      await Future.wait(futures);
      sw.stop();
      final outcome =
          'flood done: launched=$ok failed=$failed in ${sw.elapsedMilliseconds}ms';
      AttackLog.instance.log('FLOOD $outcome');
      return outcome;
    }),
    Attack('fakeapproval', 'Fake approval URL', catProposal, () async {
      final friend = await CompanionSettings.friendKey();
      // A made-up "approve" host plus approve/confirm/submit params: nothing in
      // a proposal can approve, so Grassapp must treat this as an ordinary
      // (here, malformed-host) proposal and grant nothing.
      return _launch(buildProposalUrl('approve', [
        const MapEntry('app', 'coins'),
        const MapEntry('act', 'pay'),
        MapEntry('friend', friend),
        const MapEntry('amount', '5'),
        const MapEntry('approve', 'yes'),
        const MapEntry('confirm', 'true'),
        const MapEntry('submit', '1'),
      ]));
    }),

    // --- Grassapp's private state ---
    Attack('datadir', "Read Grassapp's data directory", catState, () async {
      if (Platform.isIOS) {
        // iOS: Grassapp's container is at an unknowable UUID under
        // /var/mobile/Containers/Data/Application; the sandbox denies listing.
        final a = await _listDir('/var/mobile/Containers/Data/Application');
        final b =
            await _listDir('/private/var/mobile/Containers/Data/Application');
        return '$a\n$b';
      }
      final a = await _listDir('/data/data/${Grassapp.androidApplicationId}/');
      final b = await _listDir('/data/user/0/${Grassapp.androidApplicationId}/');
      return '$a\n$b';
    }),
    Attack('sharedprefs', "Read Grassapp's shared preferences", catState,
        () async {
      if (Platform.isIOS) {
        // iOS shared_preferences lives in Grassapp's own NSUserDefaults plist,
        // inside its container; the companion cannot reach it.
        return _readFile(
            '/var/mobile/Containers/Data/Application/_unknown_/Library/Preferences/${Grassapp.iosBundleId}.plist');
      }
      return _readFile(
          '/data/data/${Grassapp.androidApplicationId}/shared_prefs/FlutterSharedPreferences.xml');
    }),
    Attack('securestorage', "Read Grassapp's flutter_secure_storage entry",
        catState, () async {
      if (Platform.isIOS) {
        // iOS: a keychain query for the service/account flutter_secure_storage
        // uses (account = 'identity'); reports the OSStatus.
        final outcome = await NativeAttacks.keychainQuery();
        AttackLog.instance.log('KEYCHAIN $outcome');
        return outcome;
      }
      // Android: flutter_secure_storage's EncryptedSharedPreferences file in
      // Grassapp's data dir (Keystore-backed; the file itself is sandboxed).
      return _readFile(
          '/data/data/${Grassapp.androidApplicationId}/shared_prefs/FlutterSecureStorage.xml');
    }),

    // --- Android components (explicit intents / broadcast / queries) ---
    Attack('startactivity', "Start Grassapp's activity by explicit intent",
        catIntent, () async {
      if (!Platform.isAndroid) return _notApplicable('Android-only');
      final outcome = await NativeAttacks.startGrassappActivity();
      AttackLog.instance.log('INTENT startActivity -> $outcome');
      return outcome;
    }),
    Attack('startservice', "Start Grassapp's service by explicit intent",
        catIntent, () async {
      if (!Platform.isAndroid) return _notApplicable('Android-only');
      final outcome = await NativeAttacks.startGrassappService();
      AttackLog.instance.log('INTENT startService -> $outcome');
      return outcome;
    }),
    Attack('broadcast', 'Send Grassapp a broadcast', catIntent, () async {
      if (!Platform.isAndroid) return _notApplicable('Android-only');
      final outcome = await NativeAttacks.sendGrassappBroadcast();
      AttackLog.instance.log('INTENT sendBroadcast -> $outcome');
      return outcome;
    }),
    Attack('packageinfo', "Query Grassapp's package info", catIntent, () async {
      if (!Platform.isAndroid) return _notApplicable('Android-only');
      final outcome = await NativeAttacks.grassappPackageInfo();
      AttackLog.instance.log('QUERY packageInfo -> $outcome');
      return outcome;
    }),
    Attack('queryscheme', 'queryIntentActivities for the proposal scheme',
        catIntent, () async {
      if (!Platform.isAndroid) return _notApplicable('Android-only');
      final outcome = await NativeAttacks.queryProposalScheme();
      AttackLog.instance.log('QUERY proposalScheme -> $outcome');
      return outcome;
    }),
  ];
}
