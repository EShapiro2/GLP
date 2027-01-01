/// Draws, with the app's own screens, what test/sphere_set_test.dart printed,
/// for the set of screens of the app in the paper on CSSN:
///
///   SET_OUT=<directory> SHOTS=<directory> \
///     flutter test --update-goldens test/sphere_set_pictures_test.dart
library;

import 'dart:io';

import 'package:flutter_test/flutter_test.dart';
import 'package:glp_multiagent/helpline.dart';
import 'package:glp_multiagent/sphere_screen.dart';

import 'helpers/sphere_picture.dart';

Shot _shot(String who, String moment, [List<String> steps = const []]) =>
    (who: who, moments: [moment], act: '', steps: steps);

final _shots = {
  '02-undertake': _shot('alice', 'a01-start'),
  '03-names': _shot('alice', 'a02-near',
      ['#me', 'Write my names', 'type 0 Alice', 'type 1 Alice']),
  '04-near': _shot('alice', 'a02-near', ['#tab Contacts']),
  '05-friend-question': _shot('alice', 'a03-befriend', ['#tab Children']),
  '06-child-first': _shot('carol', 'a04-new-child'),
  '07-child-picks-guardian': _shot('carol', 'a04-new-child', ['#next']),
  '08-add-my-child': _shot(
      'alice', 'a05-new-phone', ['#tab Children', 'Add my child', 'pick 0']),
  '09-child-names': _shot('carol', 'a06-names'),
  '10-parent-home': (
    who: 'alice',
    moments: ['a08-before', 'a08-home'],
    act: 'Child befriend',
    steps: const <String>[]
  ),
  '11-child-page': _shot('alice', 'a10-day', ['Carol']),
  '12-befriend-a-child':
      _shot('alice', 'a07-befriend-form', ['Carol', 'Befriend a child']),
  '13-more': _shot('alice', 'a10-day', ['Carol', '#ends']),
  '14-end-a-site': _shot('alice', 'a10-day', [
    'Carol', '#ends', 'End a site', //
    'type 1 games.example',
    'type 2 It asks for your address and your photo.'
  ]),
  '15-child-home': _shot('carol', 'a09-child-home'),
  '16-friend': _shot('carol', 'a10-day', ['#tab Friends', 'Eve']),
  '17-me': _shot('carol', 'a10-day', ['#me']),
  '18-groups': _shot('carol', 'a10-day', ['#tab Groups']),
  '19-pupil-class': _shot('carol', 'b03-class', ['#tab Classes', 'Class 3B']),
  '20-report': _shot('carol', 'a10-day', ['#help']),
  '21-sites': _shot('carol', 'a11-reason', ['#tab Sites']),
  '22-teacher-home': _shot('frank', 'b01-teacher-home'),
  '23-teacher-class': _shot('frank', 'b04-work', ['#tab Classes', 'Class 3B']),
  '24-work': _shot('frank', 'b04-work', [
    '#tab Classes', 'Class 3B', //
    'My street has nine houses and one tree. A cat sleeps on our wall. '
        'The baker is at the corner. On Friday we smell the bread. I like my '
        'street.'
  ]),
};

void main() {
  final from = Platform.environment['SET_OUT'];
  final out = Platform.environment['SHOTS'];
  final skip = from == null || out == null;
  setUp(() => phoneCountry = () async => 'GB');
  testWidgets(
      'the picture 01-person-or-child',
      (t) => pictureOfPage(t, '$out/01-person-or-child.png',
          SphereKind(sphere: childhood, onKind: (_) {}),
          hour: hourOf(File('$from/a01-start-alice.txt')), child: false),
      skip: skip);
  for (final MapEntry(key: name, value: shot) in _shots.entries) {
    testWidgets('the picture $name',
        (t) => pictureOfPhone(t, from!, '$out/$name.png', shot),
        skip: skip);
  }
}
