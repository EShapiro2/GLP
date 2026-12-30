/// A phone of the Grassroots App in a test: the app's own host
/// (lib/superapp_host.dart), its agent over a network in this process
/// (air.dart), and its person acting on the constructs home draws.
library;

import 'dart:async';
import 'dart:io';

import 'package:glp_multiagent/manifests/superapp_ui.dart';
import 'package:glp_multiagent/superapp_host.dart';
import 'package:glp_multiagent/ui_runtime/bridge.dart';
import 'package:glp_multiagent/ui_runtime/runtime.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart'
    show generateKeyPair;

import 'air.dart';

/// One phone: the app's host, its network, and what its person sees.
class SuperAppPhone {
  final String name;
  final SuperAppHost host;
  final AirNetwork net;
  final List<String> errors = [];
  final List<(bool Function(), Completer<void>)> _waits = [];

  /// The agent's transcript, and, where GLP_TRACE_DIR names a directory, the
  /// file it is written to as it comes.
  final List<String> lines = [];

  SuperAppPhone(this.name, this.host, this.net) {
    host.ui.onChange = _changed;
    final dir = Platform.environment['GLP_TRACE_DIR'];
    final sink = dir == null ? null : File('$dir/$name.log').openWrite();
    host.onOutput = (line) {
      lines.add(line);
      sink?.writeln(line);
      if (line.startsWith('[ERROR]')) {
        errors.add(line);
        for (final (_, c) in _waits) {
          c.completeError(StateError('$name: $line'));
        }
        _waits.clear();
      }
    };
  }

  /// The phone [name], a new key pair's, on [air], its host started on
  /// `social/graph/core` of [programs], once home's request form is drawn;
  /// [services] what the app is configured with, and [publicAddress] the
  /// phone's own public address, none unless given.
  static Future<SuperAppPhone> start(
      String name, Air air, String programs,
      {List<Service> services = const [], String? publicAddress}) async {
    final net = AirNetwork(generateKeyPair(), air)
      ..publicAddress = publicAddress;
    final phone = SuperAppPhone(
        name,
        SuperAppHost(
          agentId: name,
          program: '$programs/social/graph/core',
          rootSelfGlpPath: '$programs/self.glp',
          network: net,
          manifest: superappManifest,
          installedApp: air.application,
          services: services,
        ),
        net);
    await phone.host.start();
    await phone.until(() => phone.form() != null);
    return phone;
  }

  UiRuntime get ui => host.ui;
  String get key => host.key;

  void _changed() => _waits.removeWhere((w) {
        if (!w.$1()) return false;
        w.$2.complete();
        return true;
      });

  /// Once [test] holds of what the person sees: on the event of the screen's
  /// change, with no clock.
  Future<void> until(bool Function() test) {
    if (test()) return Future.value();
    final c = Completer<void>();
    _waits.add((test, c));
    return c.future;
  }

  /// What the agent told the person, each notice's content, an atom by its
  /// name: a key, 64 hex characters, as it is.
  List<String> notices() {
    final v = ui.bridge.construct(0)?.view;
    return [
      if (v is GList)
        for (final m in v.items) plainText(ctorArgs(m).$2[2])
    ];
  }

  /// Home's request form: the stream of the person's requests.
  OpenConstruct? form() {
    for (final c in ui.bridge.constructs) {
      if (c.id != 0 && formatTerm(c.widget).startsWith('input_box(menu(')) {
        return c;
      }
    }
    return null;
  }

  /// One request on home's form, as the person sends it.
  void request(GTerm r) {
    final f = form()!;
    ui.bridge.grant(f.id, questionAt(f.view)!, r);
  }

  /// A friend's request to connect, the card home draws, where one is open:
  /// `form(from, ...)`, the friend and the buttons yes and no.
  OpenConstruct? card() {
    for (final c in ui.bridge.constructs) {
      if (c.id != 0 &&
          formatTerm(c.widget).startsWith('form(from,') &&
          _questionIn(c.view) != null) {
        return c;
      }
    }
    return null;
  }

  /// Yes on the card.
  void yes() {
    final c = card()!;
    ui.bridge.grant(c.id, _questionIn(c.view)!, const GAtom('yes'));
  }

  /// The construct open whose widget is written `form([name],`, with a
  /// question.
  OpenConstruct? _form(String name) {
    for (final c in ui.bridge.constructs) {
      if (c.id != 0 &&
          formatTerm(c.widget).contains('form($name,') &&
          _questionIn(c.view) != null) {
        return c;
      }
    }
    return null;
  }

  /// The card home draws of two friends of the person, with the button
  /// introduce (home.vglp, introduce_card/4), where one is open.
  OpenConstruct? introductionCard() => _form('introduction');

  /// Introduce on that card.
  void introduce() {
    final c = introductionCard()!;
    ui.bridge.grant(c.id, _questionIn(c.view)!, const GAtom('introduce'));
  }

  /// The card of an introduction to the person, with the buttons yes and no
  /// (home.vglp, respond_intro/4), where one is open.
  OpenConstruct? introCard() {
    for (final c in ui.bridge.constructs) {
      if (c.id != 0 &&
          formatTerm(c.widget).contains('approval') &&
          formatTerm(c.widget).contains('IntroParties')) {
        return c;
      }
    }
    return null;
  }

  /// Yes on that card.
  void yesIntro() {
    final c = introCard()!;
    ui.bridge.grant(c.id, _questionIn(c.view)!, const GAtom('yes'));
  }

  /// No on that card.
  void noIntro() {
    final c = introCard()!;
    ui.bridge.grant(c.id, _questionIn(c.view)!, const GAtom('no'));
  }

  /// The card home draws of a person nearby whom the person knows, the
  /// person of key [key], where one is open: `form(nearby, ...)`, the person
  /// and the button befriend (home.vglp, befriend_card/4).
  OpenConstruct? nearbyCard(String key) {
    for (final c in ui.bridge.constructs) {
      if (c.id != 0 &&
          formatTerm(c.widget).startsWith('form(nearby,') &&
          plainText(c.view).contains(key) &&
          _questionIn(c.view) != null) {
        return c;
      }
    }
    return null;
  }

  /// Befriend on the card of the person of key [key]: the person picks them
  /// in Nearby, and types no key.
  void befriend(String key) {
    final c = nearbyCard(key)!;
    ui.bridge.grant(c.id, _questionIn(c.view)!, const GAtom('befriend'));
  }
}

/// [t] as text, an atom by its name, unquoted.
String plainText(GTerm t) => switch (t) {
      GAtom(:final name) => name,
      GList(:final items) => '[${items.map(plainText).join(', ')}]',
      GStruct(:final functor, :final args) =>
        '$functor(${args.map(plainText).join(', ')})',
      _ => formatTerm(t),
    };

/// The position of the question a view marks, anywhere inside it.
GList? _questionIn(GTerm v) {
  final p = questionAt(v);
  if (p != null) return p;
  if (v is GStruct) {
    for (final a in v.args) {
      final q = _questionIn(a);
      if (q != null) return q;
    }
  } else if (v is GList) {
    for (final a in v.items) {
      final q = _questionIn(a);
      if (q != null) return q;
    }
  }
  return null;
}
