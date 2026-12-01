/// The UI descriptions of the mini-apps the phone carries (programs/gce/ui, the paper The
/// Grassroots UI Layer): each installed mini-app whose name programs/gce/ui/apps.json lists is
/// drawn from its compiled UI structure and style, in place of its tabs (described.dart).
library;

import 'dart:convert';
import 'dart:io';

import 'package:flutter/widgets.dart';

import 'ui_runtime/described.dart';
import 'ui_runtime/routing.dart';

class CarriedDescriptions {
  final Map<String, UiDescription> byApp;

  /// The drawing programs the descriptions name (programs/gce/ui/pictures).
  final Pictures? pictures;
  const CarriedDescriptions(this.byApp, [this.pictures]);
  static const none = CarriedDescriptions({});

  /// Read from the programs' directory; a description that does not read is left out, and the
  /// mini-app is drawn by its tabs.
  static CarriedDescriptions read(String programs) {
    final index = File('$programs/gce/ui/apps.json');
    if (!index.existsSync()) return none;
    final out = <String, UiDescription>{};
    final m = jsonDecode(index.readAsStringSync()) as Map<String, dynamic>;
    for (final e in m.entries) {
      try {
        out[e.key] = UiDescription.parse(File('$programs/gce/ui/${e.value}').readAsStringSync());
      } catch (_) {}
    }
    return CarriedDescriptions(out, Pictures(programs));
  }

  /// The mini-app's surface, wrapped in its description where it has one.
  Widget wrap(String app, Widget surface, {List<String> where = const [], DescribedHost? host, RoutingRules? rules}) {
    final d = byApp[app];
    return d == null
        ? surface
        : DescribedUi(
            key: ValueKey('described:$app'),
            ui: d,
            pictures: pictures,
            where: where,
            host: host,
            rules: rules,
            child: KeyedSubtree(key: ValueKey('app:$app'), child: surface));
  }
}
