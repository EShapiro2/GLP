/// Each person's status on Home, wired (fix round 1, 2026-12-19, review M5):
/// the app's own host, [SuperAppHost], feeds the layer's sessions per
/// underlay into [PeerSessions] by the key as the agent writes it, 64 hex
/// digits (`PubKey.hex`), the key of each status(K, R, M, L, V) the agent
/// writes; and [AgentSurface] puts those sessions above what it draws, so
/// that people_home reads them (the browser design, "Screens", "Each
/// person's status", Link, the network first).
///
/// Two phones in one process ([Air], test/helpers/air.dart), each reported
/// connected to the other over the PAN while both are in the air and
/// disconnected when one leaves; both open the place and meet, so each knows
/// the other, its link open.  Every wait is on an event, with no clock.
library;

import 'dart:async';

import 'package:flutter/material.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/manifests/superapp_ui.dart';
import 'package:glp_multiagent/superapp_host.dart';
import 'package:glp_multiagent/ui_runtime/agent_surface.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/peer_sessions.dart';
import 'package:glp_multiagent/ui_runtime/people_home.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart'
    show generateKeyPair;

import 'helpers/air.dart';
import 'programs_dir.dart';

class _Phone {
  final SuperAppHost host;
  final AirNetwork net;
  final List<String> errors = [];
  final List<(bool Function(), Completer<void>)> _waits = [];

  _Phone(this.host, this.net) {
    host.ui.onChange = _changed;
    host.ui.sessions.addListener(_changed);
    host.onOutput = (line) {
      if (line.startsWith('[ERROR]')) errors.add(line);
    };
  }

  String get key => host.key;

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

  /// The latest status the agent wrote for each person, on home's output.
  List<PersonStatusView> statuses() {
    final v = host.ui.bridge.construct(0)?.view;
    return v is GList ? latestStatuses(v.items) : const [];
  }

  PersonStatusView? statusOf(String key) {
    for (final s in statuses()) {
      if (displayText(s.key) == key) return s;
    }
    return null;
  }
}

void main() {
  final programs = programsDir();
  final air = Air();
  final phones = <_Phone>[];

  Future<_Phone> phone(String name) async {
    final net = AirNetwork(generateKeyPair(), air);
    final host = SuperAppHost(
      agentId: name,
      program: '$programs/social/graph/core',
      rootSelfGlpPath: '$programs/self.glp',
      network: net,
      manifest: superappManifest,
      installedApp: air.application,
    );
    final p = _Phone(host, net);
    phones.add(p);
    await host.start();
    await p.until(() => p.form() != null);
    return p;
  }

  tearDownAll(() {
    for (final p in phones) {
      p.host.dispose();
    }
  });

  // Since fix round 2 (2026-12-19, re-review N4): each test meets the two
  // phones through [met], made once, so either test runs alone.  Was: late
  // _Phone alice, bob; set by the first test, the second reading them.
  Future<(_Phone, _Phone)>? meeting;
  Future<(_Phone, _Phone)> met() => meeting ??= () async {
        final alice = await phone('alice');
        final bob = await phone('bob');
        alice.request(const GAtom('open_place'));
        bob.request(const GAtom('open_place'));
        await alice.until(() => alice.statusOf(bob.key)?.linked ?? false);
        return (alice, bob);
      }();

  test(
      'the host feeds the sessions by the key the agent writes in each '
      'status, PubKey.hex: bob met and his link open, alice holds a session '
      'with the key of bob\'s status, and none once bob leaves', () async {
    final (alice, bob) = await met();
    final s = alice.statusOf(bob.key)!;
    expect(displayText(s.key), bob.key);
    expect(bob.key, matches(RegExp(r'^[0-9a-f]{64}$')));
    expect(s.relation, 'known');
    expect(alice.host.ui.sessions.hasSession(displayText(s.key)), isTrue,
        reason: 'the session the layer reported for bob is held under the key '
            'of his status');
    expect(
        linkStatus(
            session: alice.host.ui.sessions.hasSession(displayText(s.key)),
            glpLinkOpen: s.linked),
        LinkStatus.connected);

    bob.net.leave();
    await alice.until(() => !alice.host.ui.sessions.hasSession(bob.key));
    expect(alice.errors, isEmpty);
    expect(bob.errors, isEmpty);
  }, timeout: Timeout.none);

  testWidgets(
      'AgentSurface puts the host\'s sessions above what it draws, and Home '
      'draws bob\'s row from them', (tester) async {
    final (alice, bob) = (await tester.runAsync(met))!;
    await tester.pumpWidget(MaterialApp(
        home: Scaffold(
            body: AgentSurface(agentId: 'alice', runtime: alice.host.ui))));
    final scope =
        tester.widget<PeerSessionsScope>(find.byType(PeerSessionsScope));
    expect(identical(scope.notifier, alice.host.ui.sessions), isTrue);
    final row = find.byKey(personRowKey(0, bob.key));
    expect(row, findsOneWidget);
    final text = tester
        .widget<Text>(find.descendant(of: row, matching: find.byType(Text)))
        .data!;
    // bob's link status as the sessions and his status give it: Connected
    // where this test runs alone, Not connected after the first test, bob
    // having left the air.  Was: expect(text, endsWith(' · Known · Not
    // connected'));
    final s = alice.statusOf(bob.key)!;
    expect(
        text,
        endsWith(' · Known · ${linkStatusWords(linkStatus(
              session: alice.host.ui.sessions.hasSession(bob.key),
              glpLinkOpen: s.linked,
            ))}'));
  }, timeout: Timeout.none);
}
