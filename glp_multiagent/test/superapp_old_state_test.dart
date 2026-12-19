/// An agent state saved in the form before each person's status is fatal in
/// the Grassroots App (fix round 1, 2026-12-19, review I1; Dan, "ALWAYS BREAK
/// FAST": fail loudly, never silently): the program as it was at GLP
/// 8245a0668, its agent's Kin of five fields, runs and saves the agent's
/// state; the app updated to the program now, whose Kin has seven, refuses
/// that state, its update refused by the type identity of the procedures its
/// goals call (IGLP 61f3283, Termination and Restart), and does not start:
/// the start throws [SavedStateOfEarlierForm], naming the fresh start, clear
/// the app's data, and the old version never runs.
///
/// The program's tree is the test's own, in the system's temporary
/// directory, its root its own self.glp, so that no test that reads
/// `programs/` sees it (glp_sources_platform_test.dart).  The classes below
/// are superapp_update_test.dart's.
library;

import 'dart:async';
import 'dart:io';
import 'dart:typed_data';

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/manifests/superapp_ui.dart';
import 'package:glp_multiagent/superapp_host.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_runtime/multiagent/agent_state_store.dart';
import 'package:glp_runtime/multiagent/glp_network.dart';
import 'package:glp_runtime/multiagent/identity.dart' show PersonIdentity;
import 'package:glp_runtime/multiagent/simulation_network.dart'
    show generateKeyPair;

import 'programs_dir.dart';

typedef _KeyPair = ({PubKey pub, Uint8List priv});

/// A layer with no peer: the agent alone, instantiated with its key pair
/// (superapp_second_start_test.dart).
class _Alone extends GlpNetwork {
  final _KeyPair keyPair;
  final List<String> declared = [];

  _Alone(this.keyPair);

  @override
  PubKey getIdentity() => keyPair.pub;
  @override
  Future<String> send(PubKey pk, Uint8List payload) => Future.value('sent');
  @override
  void setTrustLevel(ProximityUnderlay underlay, TrustLevel level) =>
      declared.add('${underlay.name} ${level.name}');
  @override
  void acknowledge(String messageId) {}
  @override
  void putKnownPeer(PubKey pk) {}
  @override
  void removeKnownPeer(PubKey pk) {}
  @override
  bool isPeerReachable(PubKey pk) => false;
  @override
  List<Underlay> peerUnderlays(PubKey pk) => const [];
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
  String? getPublicAddress() => null;
  @override
  String? networkIdentity() => null;
  @override
  void putPeerAddress(PubKey pk, String address) {}
  @override
  ObservedAddress? observedPeerAddress(PubKey pk) => null;
  @override
  void punchUdp(String address) {}
  @override
  Future<String> webRtcCard(PubKey pk) =>
      Future.error(UnsupportedError('webRtcCard: not provided here'));
  @override
  Future<void> punchWebRtc(PubKey pk, String card) =>
      Future.error(UnsupportedError('punchWebRtc: not provided here'));
  @override
  void putRendezvousServer(PubKey pk, String address) {}
  @override
  void removeRendezvousServer(PubKey pk) {}
  @override
  Future<PlaceCentre?> declarePlace(
          String place, PlaceCentre? centre, double radiusMetres) =>
      Future.value(null);
  @override
  Future<void> removePlace(String place) => Future.value();
}

/// One launch of the app: its host over a fresh layer, the agent's
/// transcript, and a wait on what the person sees.
class _Launch {
  final SuperAppHost host;
  final List<String> lines = [];
  final List<String> errors = [];
  final List<(bool Function(), Completer<void>)> _waits = [];

  _Launch(this.host) {
    host.ui.onChange = () => _waits.removeWhere((w) {
          if (!w.$1()) return false;
          w.$2.complete();
          return true;
        });
    host.onOutput = (line) {
      lines.add(line);
      if (line.startsWith('[ERROR]')) {
        errors.add(line);
        for (final (_, c) in _waits) {
          c.completeError(StateError(line));
        }
        _waits.clear();
      }
    };
  }

  Future<void> until(bool Function() test) {
    if (test()) return Future.value();
    final c = Completer<void>();
    _waits.add((test, c));
    return c.future;
  }

  /// What the person sees: each open construct, its identifier, the widget
  /// its last draw names and the view that draw carries.
  Map<int, String> screen() => {
        for (final c in host.ui.bridge.constructs)
          c.id: '${formatTerm(c.widget)} ${formatTerm(c.view)}',
      };

  /// Home's request form: the stream of the person's requests.
  OpenConstruct? form() {
    for (final c in host.ui.bridge.constructs) {
      if (c.id != 0 && formatTerm(c.widget).startsWith('input_box(menu(')) {
        return c;
      }
    }
    return null;
  }

  void request(GTerm r) {
    final f = form()!;
    host.ui.bridge.grant(f.id, questionAt(f.view)!, r);
  }
}

/// Copy the directory [from] into [to], file by file.
void _copy(Directory from, Directory to) {
  to.createSync(recursive: true);
  for (final e in from.listSync()) {
    final name = e.uri.pathSegments.lastWhere((s) => s.isNotEmpty);
    if (e is Directory) {
      _copy(e, Directory('${to.path}/$name'));
    } else if (e is File) {
      e.copySync('${to.path}/$name');
    }
  }
}

void main() {
  final programs = programsDir();
  late Directory dir;

  setUpAll(() => dir = Directory.systemTemp.createTempSync('glp_old_state_'));
  tearDownAll(() => dir.deleteSync(recursive: true));

  test(
      'an agent state saved under the program before each person\'s status '
      '(GLP 8245a0668, its Kin of five fields) is refused by the program now: '
      'the app does not start, and says to clear the app\'s data', () async {
    // The program as it was at 8245a0668, read from the checkout's history,
    // in a tree of the test's own.
    final old = dir.path;
    final repo = Directory(programs).parent.path;
    // Since fix round 2 (2026-12-19, re-review N2): the commit is looked for
    // first, so that a checkout without it, a shallow clone, fails here,
    // naming it; tar's exit code alone says nothing of git's.
    final has = Process.runSync(
        'git', ['-C', repo, 'cat-file', '-e', '8245a0668^{commit}']);
    expect(has.exitCode, 0,
        reason: 'this test reads the program at commit 8245a0668 from the '
            'checkout\'s history, which this checkout lacks (a shallow clone?): '
            'fetch the full history.  ${has.stderr}');
    final archive = Process.runSync('bash', [
      '-c',
      'set -o pipefail; git -C "$repo" archive 8245a0668 programs/self.glp programs/social '
          '| tar -x -C "$old"'
    ]);
    expect(archive.exitCode, 0, reason: '${archive.stderr}');
    final oldTree = '$old/programs';
    final oldAgent =
        File('$oldTree/social/graph/self.glp').readAsStringSync();
    expect(oldAgent, contains('Kin ::= kin(List(Key), List(Key), List(Mark), '
        'List(Key), OwnSide).'), reason: 'the old form of the agent\'s state');

    final kp = generateKeyPair();
    final path = '${dir.path}/agents/alice.state';
    _Launch launch() => _Launch(SuperAppHost(
          agentId: 'alice',
          program: '$oldTree/social/graph/core',
          rootSelfGlpPath: '$oldTree/self.glp',
          network: _Alone(kp),
          manifest: superappManifest,
          stateStore: FileAgentStateStore(path),
        ));

    final first = launch();
    await first.host.start();
    expect(first.host.agent.firstStart, isTrue);
    await first.until(() => first.form() != null);
    expect(first.errors, isEmpty);
    expect(await first.host.save(), isTrue);
    first.host.dispose();

    // The app updated to the program now, in the same place.
    Directory('$oldTree/social').deleteSync(recursive: true);
    _copy(Directory('$programs/social'), Directory('$oldTree/social'));
    File('$programs/self.glp').copySync('$oldTree/self.glp');
    expect(File('$oldTree/social/graph/self.glp').readAsStringSync(),
        contains('List(Key), OwnSide, List(Key), List(Key)).'));

    final second = launch();
    await expectLater(
        second.host.start(),
        throwsA(isA<SavedStateOfEarlierForm>().having(
            (e) => e.toString(),
            'its words',
            allOf(contains("the agent's saved state is of an earlier form"),
                startsWith("To start afresh, clear the app's data: ")))));
    // Since fix round 2 (2026-12-19): the fresh start first.  Was:
    // contains("to start afresh, clear the app's data").
    expect(second.host.agent.updated, isFalse);
    // Since fix round 2 (2026-12-19, re-review N1): disposed, nothing of
    // the old version left to run or save.
    expect(second.host.agent.disposed, isTrue);
    expect(await second.host.save(), isFalse);
    expect(second.screen(), isEmpty, reason: 'nothing is drawn');
    expect(second.lines.where((l) => l.startsWith('[INIT] The update is '
        'refused')), isEmpty);
    second.host.dispose();
  }, timeout: Timeout.none);
}
