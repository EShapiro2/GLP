/// Installing a mini-app the phone carries by home's two requests (home.vglp, trust and install): the compiler's
/// key its artefact's certificate carries, trusted, then the artefact installed under its name, as app_home.dart
/// does; the name's artefact read from os.glp's carries/1.
library;

import 'dart:io';

import 'package:glp_multiagent/carried.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';
import 'package:glp_runtime/wire/artefact.dart' show Artefact;

/// Home's requests installing the carried mini-app [name], the programs at [programs].
List<GTerm> installCarried(String programs, String name) {
  final c = Carried.read('$programs/self.glp').all.firstWhere((c) => c.name == name);
  final key = Artefact.certifiedFromBytes(File('$programs/social/graph/core/${c.artefact}').readAsBytesSync())!
      .certificate
      .compilerKey!
      .hex;
  return [GStruct('trust', [GAtom(key)]), GStruct('install', [GAtom(name), GString(c.artefact)])];
}
