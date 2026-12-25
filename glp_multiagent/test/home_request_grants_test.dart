// The grants the pairing and Invite by link make on home's request form, as
// home.glp draws it: since 2026-12-24 the form is drawn under the name of its
// declared widget, `named(home_actions, input_box(...))` (home.vglp), and
// wardGrant (pairing.dart) and inviteLinkGrant (invitation_code.dart) still
// find it.  Until this test, both looked for `input_box(...)` at the top and
// found nothing, so a phone that scanned a browser's code made no ward.
import 'dart:io';

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/invitation_code.dart';
import 'package:glp_multiagent/pairing.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

import 'fixture_term.dart';
import 'programs_dir.dart';

String _requestWidget() {
  final src = File('${programsDir()}/social/graph/core/home.glp').readAsStringSync();
  const head = 'run_stream_request_r(Id?, ';
  final i = src.indexOf(head);
  expect(i, isNot(-1));
  final j = src.indexOf(', [input([])], Done?', i);
  expect(j, isNot(-1));
  return src.substring(i + head.length, j);
}

void main() {
  final browser = 'c3' * 32;

  Bridge home() {
    final b = Bridge(onGrant: (_) {});
    expect(b.read(fixtureTerm('draw(1, ${_requestWidget()}, stream_request_r(input([])))')), isTrue);
    return b;
  }

  test('home\'s form drawn as its actions: Make this browser my ward is granted on it', () {
    expect(_requestWidget(), startsWith('named(home_actions, '));
    final g = wardGrant(home(), browser);
    expect(g, isNotNull);
    final (id, path, raw) = g!;
    expect(id, 1);
    expect(formatTerm(path), '[]');
    expect(formatTerm(raw), 'make_this_browser_my_ward($browser)');
  });

  test('home\'s form drawn as its actions: Invite by link is granted on it', () {
    final g = inviteLinkGrant(home());
    expect(g, isNotNull);
    expect(formatTerm(g!.$3), 'invite_link');
  });
}
