import 'dart:io';

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/manifests/superapp_ui.dart';
import 'package:glp_multiagent/superapp_host.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart' show generateKeyPair;

import 'helpers/carried.dart';
import 'helpers/air.dart';
import 'programs_dir.dart';

void main() {
  test('chess installs as a carried mini-app and draws its view', () async {
    final programs = programsDir();
    final out = await Process.run('bash', ['-c', "printf ':artefact ../programs/apps/chess ../programs/social/graph/core\\n:quit\\n' | bin/glpc"],
        workingDirectory: Directory('$programs/../glp_runtime').absolute.path);
    expect('${out.stdout}', contains('chess.glpw'));
    final host = SuperAppHost(agentId: 'a', program: '$programs/social/graph/core', rootSelfGlpPath: '$programs/self.glp',
        network: AirNetwork(generateKeyPair(), Air()), manifest: superappManifest, installedApp: airApp);
    final lines = <String>[];
    host.onOutput = lines.add;
    await host.start();
    OpenConstruct? form() => host.ui.bridge.constructs.where((c) => c.id != 0 && formatTerm(c.widget).startsWith('input_box(menu(')).firstOrNull;
    for (var i = 0; i < 100 && form() == null; i++) {
      await Future<void>.delayed(const Duration(milliseconds: 100));
    }
    final f = form()!;
    for (final r in installCarried(programs, 'chess')) {
      host.ui.bridge.grant(form()!.id, questionAt(form()!.view)!, r);
      await Future<void>.delayed(const Duration(milliseconds: 300));
    }
    for (var i = 0; i < 200 && host.apps['chess'] == null; i++) {
      await Future<void>.delayed(const Duration(milliseconds: 100));
    }
    print(lines.where((l) => l.contains('ERROR') || l.contains('rror') || l.contains('chess')).take(20).join('\n'));
    expect(host.apps['chess'], isNotNull);
    await host.activate('chess');
    for (var i = 0; i < 200 && host.apps['chess']!.bridge.constructs.isEmpty; i++) {
      await Future<void>.delayed(const Duration(milliseconds: 100));
    }
    print(formatTerm(host.apps['chess']!.bridge.construct(0)?.view ?? const GList([])));
    expect(host.apps['chess']!.bridge.constructs, isNotEmpty);
    host.dispose();
  }, timeout: const Timeout(Duration(minutes: 3)));
}
