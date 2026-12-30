/// The cards of the apps the Grassroots App runs: each app's UI structure and
/// UI style, compiled with its contract into the form the app draws its
/// screens from (GUI's paper, The Grassroots UI Layer, Section
/// "Implementation", "The app": "the UI structure also draws the app itself
/// ... the app of the platform draws its screens from that form").
///
/// `programs/gce/ui/apps.json` names each app's card by the name the person
/// installs the app under, `{"friendship": "Friendship.ui.json", ...}`, a file
/// beside it.  An app with no card there is drawn as its platform draws it.
library;

import 'dart:convert';
import 'dart:io';

import 'package:flutter/material.dart';

import 'ui_runtime/described.dart';
import 'ui_runtime/look.dart';

/// The cards of a programs' tree, by the name of the app each draws.
class AppCards {
  final Map<String, UiDescription> cards;

  /// The drawing programs that the UI styles name, each loaded when first drawn.
  final Pictures pictures;

  /// The looks of the contracts, the colours an app's card is drawn in; null,
  /// and the theme around the app is kept.
  final Looks? looks;
  const AppCards(this.cards, this.pictures, {this.looks});

  /// The directory of the cards, under `programs/`.
  static const String directory = 'gce/ui';

  /// The cards of the tree whose root `self.glp` is [rootSelfGlp].  A card
  /// that cannot be read is no card, and its fault is told to [onFault], as is
  /// a fault of `apps.json`, with which no app has a card: the apps run all
  /// the same.
  static AppCards readSync(String rootSelfGlp,
      {Looks? looks, void Function(Object fault, StackTrace stack)? onFault}) {
    final programs = File(rootSelfGlp).parent.path;
    final cards = <String, UiDescription>{};
    try {
      final names = jsonDecode(File('$programs/$directory/apps.json').readAsStringSync()) as Map<String, dynamic>;
      for (final MapEntry(key: app, value: file) in names.entries) {
        try {
          cards[app] = UiDescription.parse(File('$programs/$directory/${file as String}').readAsStringSync());
        } catch (e, stack) {
          onFault?.call(e, stack);
        }
      }
    } catch (e, stack) {
      onFault?.call(e, stack);
    }
    return AppCards(cards, Pictures(programs), looks: looks);
  }

  /// The screen of the app [app], which the person reads as [title], over its
  /// [surface]: drawn by the app's card where it has one, Back on its start
  /// screen leading [home]; otherwise the surface as it is.
  Widget screen(String app, String title, Widget surface, VoidCallback home) {
    final card = cards[app];
    if (card == null) return surface;
    final drawn = DescribedUi(
      ui: card,
      where: ['Grassroots', title],
      pictures: pictures,
      host: DescribedHost(exit: home),
      child: surface,
    );
    final look = looks?.of(title);
    return look == null ? drawn : Theme(data: look.theme(), child: drawn);
  }
}
