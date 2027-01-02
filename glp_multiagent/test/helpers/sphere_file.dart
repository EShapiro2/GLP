/// The file of the sphere of Childhood, with the lines of its pages.
library;

import 'dart:io';

import 'package:glp_multiagent/sphere_host.dart';
import 'package:glp_multiagent/ui_runtime/term.dart';

import '../fixture_term.dart';

/// `sphere.txt`, with the lines of the pages as the program of the contract
/// told them, `page_lines(Lines)`: test/fixtures/childhood_page_lines.txt is a
/// line of a phone of sphere_set_test.dart.
final SphereFile childhoodSphere = SphereFile.parse(
        File('../programs/spheres/childhood/sphere.txt').readAsStringSync())
    .withLines((fixtureTerm(File('test/fixtures/childhood_page_lines.txt')
            .readAsStringSync()
            .trim()) as GStruct)
        .args
        .single);

/// What each act asks of its agents, as the program told it, `kinds_of(Kinds)`:
/// a line of the same phone.
final GTerm childhoodKinds = fixtureTerm(
    File('test/fixtures/childhood_kinds.txt').readAsStringSync().trim());
