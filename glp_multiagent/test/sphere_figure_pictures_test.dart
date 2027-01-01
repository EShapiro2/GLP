/// Draws, with the app's own screens, what test/sphere_figure_test.dart printed
/// from four phones, for Figure 2 of the paper on CSSN:
///
///   FIGURE_OUT=<directory> SHOTS=<directory> \
///     flutter test --update-goldens test/sphere_figure_pictures_test.dart
library;

import 'dart:io';

import 'package:flutter_test/flutter_test.dart';

import 'helpers/sphere_picture.dart';

Shot _shot(String who, String moment, [List<String> steps = const []]) =>
    (who: who, moments: [moment], act: '', steps: steps);

final _shots = {
  '1-alice-children': _shot('alice', '4-before-befriend'),
  '2-alice-wendy': _shot('alice', '4-before-befriend', ['Wendy']),
  '3-bob-question': _shot('bob', '5-befriend'),
  '4-wendy-question': _shot('wendy', '5-befriend'),
  '5-wendy-friends': _shot('wendy', '6-befriended', ['#tab Friends']),
  '6-alice-site': _shot('alice', '7-site'),
  '7-alice-meets-bob': _shot('alice', '1-near', ['#tab Contacts']),
  '8-bob-acquaint-question': _shot('bob', '2-acquaint'),
  '10-wendy-of-age-question': _shot('wendy', '8-of-age'),
};

void main() {
  final from = Platform.environment['FIGURE_OUT'];
  final out = Platform.environment['SHOTS'];
  for (final MapEntry(key: name, value: shot) in _shots.entries) {
    testWidgets('the picture $name',
        (t) => pictureOfPhone(t, from!, '$out/$name.png', shot),
        skip: from == null || out == null);
  }
}
