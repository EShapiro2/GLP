/// A deployed agent's second start, headless, on the app's own host
/// ([SuperAppHost], lib/superapp_host.dart): the Grassroots App's agent over a
/// network in this process, with a store that keeps its local state across the
/// termination of the app (IGLP, Definition "Restart"; Implementation Notes,
/// "Persistence": "the runtime keeps it by a store the host gives it ... and a
/// restart resumes from the state the store holds").
///
/// At the first start the app sends the act that starts the Grassroots App,
/// `superapp(Me, [], [])`, and the person acts on home; the app terminates.  At
/// the second start, from the same store and under the same key, the app sends
/// no first act: the agent goes on from the state the store holds, and the
/// runtime grants refresh in the person's place, on which the dispatcher has
/// every construct, and construct 0, draw again what it last drew, so the
/// screen is drawn from the restored state (IGLP 7a25ff8, madglp-spec.tex, the
/// paragraph after Definition "Restart"; vGLP d433f71, Section 6.3).  The
/// person's screen after the refresh is the screen the person saw before the
/// termination: the same constructs, each with the same widget and the same
/// view.  Until 2026-11-06 the old branch GLP-rung4 tested a second start on
/// the agent in an isolate of its own (agent_entry_test.dart), which main's
/// entry replaced; this is its test on main's.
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
import 'package:glp_runtime/wire/artefact.dart' show Artefact;

import 'programs_dir.dart';

typedef _KeyPair = ({PubKey pub, Uint8List priv});

/// A layer with no peer: the agent alone, instantiated with its key pair,
/// both proximity underlays Closed until the program declares them open.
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

/// One launch of the app: its host over a fresh layer, the agent's transcript,
/// and a wait on what the person sees.
class _Launch {
  final SuperAppHost host;
  final List<String> lines = [];
  final List<String> errors = [];
  final List<(bool Function(), Completer<void>)> _waits = [];

  _Launch(this.host) {
    host.ui.onChange = _changed;
    // A mini-app's screen made or changed (superapp_host.dart, onAppsChange).
    host.onAppsChange = _changed;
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

  void _changed() => _waits.removeWhere((w) {
        if (!w.$1()) return false;
        w.$2.complete();
        return true;
      });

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

void main() {
  final programs = programsDir();
  late Directory dir;

  setUpAll(() {
    dir = Directory('$programs/tests').createTempSync('glp_second_start_');
  });
  tearDownAll(() => dir.deleteSync(recursive: true));

  test(
      'a deployed agent\'s second start goes on from the state its store '
      'holds, the app sending no first act, and the runtime\'s refresh draws '
      'the person\'s screen as it was', () async {
    final kp = generateKeyPair();
    final path = '${dir.path}/agents/alice.state';

    _Launch launch() => _Launch(SuperAppHost(
          agentId: 'alice',
          program: '$programs/social/graph/core',
          rootSelfGlpPath: '$programs/self.glp',
          network: _Alone(kp),
          manifest: superappManifest,
          stateStore: FileAgentStateStore(path),
        ));

    // The first start: the app's first act starts the Grassroots App, home
    // is drawn, and the person opens the place (GPE:1).
    final first = launch();
    await first.host.start();
    expect(first.host.agent.firstStart, isTrue);
    await first.until(() => first.form() != null);
    first.request(const GAtom('open_place'));
    await first.host.idle;
    expect((first.host.network as _Alone).declared,
        ['pan closed', 'lan closed', 'pan open', 'lan open']);
    final seen = first.screen();
    expect(seen.keys, contains(0));
    expect(seen.length, greaterThan(1));
    expect(first.errors, isEmpty);
    // The app goes to the background, which saves the agent's state (IGLP
    // d70ec2e, Implementation Notes, "Persistence"), and is terminated.
    expect(await first.host.save(), isTrue);
    await first.host.dispose();

    // The second start, from the same store: no first act, and the screen,
    // which is not part of the local state, drawn again by the refresh the
    // runtime grants.
    final second = launch();
    expect(second.screen(), isEmpty);
    await second.host.start();
    expect(second.host.agent.firstStart, isFalse);
    expect(second.lines, contains('[INIT] Restored the agent\'s saved state'));
    expect(second.lines.where((l) => l.startsWith('> ')), isEmpty,
        reason: 'the app sends no act at a restart; the refresh is granted '
            'in the person\'s place');
    // start() completes once the refresh's event cycle has run (IGLP
    // 7a25ff8; AgentRuntime.initialize awaits it), so the screen is drawn
    // by then.  Since 2026-12-20 (review M3): an expect, failing at once,
    // in place of a wait that hung on a screen of another length.
    // Was: await second.until(() => second.screen().length == seen.length);
    expect(second.screen().length, seen.length);
    expect(second.screen(), seen);
    expect(second.errors, isEmpty);

    // The person goes on where they were: the place is open, and closing it
    // is taken from the restored state.
    second.request(const GAtom('close_place'));
    await second.host.idle;
    // The layer starts empty at every launch, and at the restart the
    // runtime made the trust levels standing, open, to it again before any
    // goal was reduced (IGLP 0c77e47, Implementation Notes, "Persistence").
    expect((second.host.network as _Alone).declared,
        ['pan open', 'lan open', 'pan closed', 'lan closed']);
    expect(second.errors, isEmpty);
    // Since fix round 1 of 6b83b9511 (review M1): dispose completes once the
    // save after close_place's cycle is written, so that it does not land
    // after tearDownAll removes the store's directory.  Was:
    // second.host.dispose();
    await second.host.dispose();
  }, timeout: const Timeout(Duration(minutes: 3)));

  // Since 2026-12-20: the app's host saves the agent's state after each
  // event cycle that changed it, besides the save when the app goes to the
  // background ([SuperAppHost], AgentRuntime.saveOnChange).  This implements
  // audit issue udi-shapiro/Grassroots-Audit#322, pending Udi's ruling on it
  // for IGLP, Implementation Notes, "Persistence" (Dan, 2026-12-20; device
  // run 13: a kill 50 ms after Home lost both friendships).
  test(
      'the app killed with no going to the background starts again from the '
      'state its last changing cycle left, a restart after a crash', () async {
    final kp = generateKeyPair();
    final path = '${dir.path}/agents/alice-killed.state';
    _Launch launch() => _Launch(SuperAppHost(
          agentId: 'alice',
          program: '$programs/social/graph/core',
          rootSelfGlpPath: '$programs/self.glp',
          network: _Alone(kp),
          manifest: superappManifest,
          stateStore: FileAgentStateStore(path),
        ));

    final first = launch();
    await first.host.start();
    await first.until(() => first.form() != null);
    first.request(const GAtom('open_place'));
    await first.host.idle;
    await first.host.agent.stored;
    expect(first.host.saveOnChange, isTrue, reason: 'the host\'s default');
    final seen = first.screen();
    expect(first.errors, isEmpty);
    // The app is killed: no save on going to the background.
    await first.host.dispose();

    final second = launch();
    await second.host.start();
    expect(second.host.agent.firstStart, isFalse,
        reason: 'the store holds the state of the last changing cycle');
    expect(second.host.agent.restartedAfterCrash, isTrue,
        reason: 'no save at a suspension cleared the running mark');
    await second.until(() => second.screen().length == seen.length);
    expect(second.screen(), seen);
    // The place the person opened is open in the restored state: closing it
    // is taken from it.
    second.request(const GAtom('close_place'));
    await second.host.idle;
    expect((second.host.network as _Alone).declared,
        ['pan open', 'lan open', 'pan closed', 'lan closed']);
    expect(second.errors, isEmpty);
    await second.host.dispose();
  }, timeout: Timeout.none);

  // Since 2026-12-20 (Dan: "the ping tab disappears after an app restart";
  // device runs 10, 13 and 14): a mini-app the person installed is shown
  // beside home again at a restart.  The dispatcher draws the program's
  // person channel beside the Grassroots App's own (GSA paper, Appendix "The
  // Operating System", "Activation"), and at a restart the runtime's refresh
  // draws the screen from the restored state (IGLP 7a25ff8, the paragraph
  // after Definition "Restart"; vGLP d433f71, Section 6.3).  Until then the
  // operating system told the screen of a mini-app, opened(App), once, at its
  // install, and gave the refresh to home's constructs alone, so the restored
  // agent held the mini-app and the screen showed no tab of it until it drew
  // again, at the next join.
  test(
      'a mini-app the person installed and opened before the termination is '
      'shown beside home again at the second start, by the runtime\'s refresh',
      () async {
    // The certified mini-app the phone carries, ping, in the super-app's
    // directory under a name of this test's own, removed after it (review
    // M4; [_carried]).
    final (:file, :compiler) =
        await _carried(programs, dir, 'social/graph/pingapp', 'pingapp');

    final kp = generateKeyPair();
    final path = '${dir.path}/agents/alice-ping.state';
    _Launch launch() => _Launch(SuperAppHost(
          agentId: 'alice',
          program: '$programs/social/graph/core',
          rootSelfGlpPath: '$programs/self.glp',
          network: _Alone(kp),
          manifest: superappManifest,
          stateStore: FileAgentStateStore(path),
        ));

    // The first start: the person trusts the compiler, installs ping by
    // home's requests (GSG Programs:4; home.vglp, trust and install) and
    // opens it, an instance begun with her alone, which draws its thread.
    final first = launch();
    await first.host.start();
    await first.until(() => first.form() != null);
    first.request(GStruct('trust', [GAtom(compiler)]));
    first.request(
        GStruct('install', [const GAtom('ping'), GString(file)]));
    // The install is an act of the person, its event cycle complete once the
    // host is idle; the screen of ping is made in it, on opened(ping).  (Not
    // a wait on the screen's being made: onAppsChange is told inside
    // appScreen's putIfAbsent, before the map holds it.)
    await first.host.idle;
    expect(first.host.apps.keys, contains('ping'));
    await first.host.activate('ping');
    await first.until(
        () => first.host.apps['ping']!.bridge.construct(0) != null);
    await first.host.idle;
    final seen = first.screen();
    expect(first.errors, isEmpty);
    expect(await first.host.save(), isTrue);
    first.host.dispose();

    // The second start: home is drawn again by the refresh, and ping, which
    // the restored agent holds, is shown beside it.
    final second = launch();
    expect(second.host.apps, isEmpty);
    await second.host.start();
    expect(second.host.agent.firstStart, isFalse);
    expect(second.screen().length, seen.length);
    await second.host.idle;
    expect(second.host.apps.keys, contains('ping'),
        reason: 'the restored agent holds ping, and the screen shows it');
    expect(second.errors, isEmpty);
    // A save after a changing cycle (AgentRuntime.saveOnChange) written in
    // full before the store's directory is removed (tearDownAll).
    await second.host.agent.stored;
    second.host.dispose();
    // Since 2026-12-20 (review round 1): Timeout.none, as networking/
    // CLAUDE.md rule 4 has every test; was Timeout(Duration(minutes: 3)).
  }, timeout: Timeout.none);

  // Since 2026-12-20 (review I1): a compiled mini-app's tab comes back at a
  // restart drawn as it was, not blank.  The operating system gives the
  // refresh to each mini-app opened (core/self.glp, app_filter/5), and the
  // dispatcher a compiled mini-app is printed with draws every construct
  // again on it (vGLP d433f71, Section 6.3); without that half of the fix
  // the tab would be made, by opened(App), and stay empty, its "Opening"
  // line drawn (superapp_apps.dart), an activate passed over for a running
  // entry (agent.glp, activate_app).
  test(
      'a compiled mini-app the person installed and opened before the '
      'termination, GSG\'s Friendship, is shown beside home again at the '
      'second start, each of its constructs drawn as it was', () async {
    final (:file, :compiler) =
        await _carried(programs, dir, 'apps/gsg', 'gsg');

    final kp = generateKeyPair();
    final path = '${dir.path}/agents/alice-friendship.state';
    _Launch launch() => _Launch(SuperAppHost(
          agentId: 'alice',
          program: '$programs/social/graph/core',
          rootSelfGlpPath: '$programs/self.glp',
          network: _Alone(kp),
          manifest: superappManifest,
          stateStore: FileAgentStateStore(path),
        ));
    // What the person sees on the mini-app's screen: each open construct,
    // its widget and its view.
    Map<int, String> drawn(_Launch l) => {
          for (final c in l.host.apps['friendship']?.bridge.constructs ??
              const <OpenConstruct>[])
            c.id: '${formatTerm(c.widget)} ${formatTerm(c.view)}',
        };

    // The first start: the person trusts the compiler, installs Friendship
    // and opens it, an instance begun with her alone, which draws its
    // constructs.
    final first = launch();
    await first.host.start();
    await first.until(() => first.form() != null);
    first.request(GStruct('trust', [GAtom(compiler)]));
    first.request(
        GStruct('install', [const GAtom('friendship'), GString(file)]));
    await first.host.idle;
    expect(first.host.apps.keys, contains('friendship'));
    await first.host.activate('friendship');
    await first.until(() => drawn(first).isNotEmpty);
    await first.host.idle;
    final seen = first.screen();
    final seenApp = drawn(first);
    expect(seenApp, isNotEmpty);
    expect(first.errors, isEmpty);
    expect(await first.host.save(), isTrue);
    first.host.dispose();

    // The second start: home and Friendship both drawn again by the
    // refresh, by the time start() completes.
    final second = launch();
    expect(second.host.apps, isEmpty);
    await second.host.start();
    expect(second.host.agent.firstStart, isFalse);
    await second.host.idle;
    expect(second.screen(), seen);
    expect(second.host.apps.keys, contains('friendship'));
    expect(drawn(second), seenApp,
        reason: 'the tab is drawn as it was, not blank');
    expect(second.errors, isEmpty);
    await second.host.agent.stored;
    second.host.dispose();
  }, timeout: Timeout.none);
}

/// The certified mini-app of `programs/<src>` built into [dir] by the REPL's
/// :artefact, as `<name>.glpw`, and carried into the super-app's directory,
/// where load_file/2 reads it, as the app's bundle has it
/// (tool/sync_glp_assets.sh), under a name of the calling test's own, so that
/// no other test file's artefact of the same program is read or removed; the
/// copy is removed when the test ends (review M4).  The name the install
/// gives, and the key of the compiler its certificate names.
Future<({String file, String compiler})> _carried(
    String programs, Directory dir, String src, String name) async {
  final built = await Process.run(
      'bash',
      [
        '-c',
        "printf ':artefact ../programs/$src ${dir.absolute.path}\\n:quit\\n' | bin/glpc"
      ],
      workingDirectory: Directory('$programs/../glp_runtime').absolute.path);
  expect('${built.stdout}${built.stderr}', contains('$name.glpw'));
  final file = 'second_start_$name.glpw';
  final carried =
      File('${dir.path}/$name.glpw').copySync('$programs/social/graph/core/$file');
  addTearDown(() {
    if (carried.existsSync()) carried.deleteSync();
  });
  final compiler = Artefact.certifiedFromBytes(carried.readAsBytesSync())!
      .certificate
      .compilerKey!
      .hex;
  return (file: file, compiler: compiler);
}
