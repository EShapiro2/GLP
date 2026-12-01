library;

import 'term.dart';

/// What the person reads for a person's key (fork prototype, until a contract gives persons names, GLP #196):
/// a name the phone was given for the key ([names], e.g. relay.json's peers), or else two words read off the
/// key, the same on every phone, for a person to recognise and say.  The key itself stays whole wherever the
/// person is asked about it.
class PersonNames {
  static final Map<String, String> names = {};

  static const _adjectives = [
    'Amber', 'Brave', 'Calm', 'Clever', 'Coral', 'Crimson', 'Dusty', 'Eager', 'Fair', 'Gentle', 'Golden', 'Green',
    'Happy', 'Hazel', 'Indigo', 'Ivory', 'Jade', 'Jolly', 'Kind', 'Lively', 'Lucky', 'Maple', 'Merry', 'Misty',
    'Noble', 'Olive', 'Proud', 'Quiet', 'Rosy', 'Ruby', 'Sandy', 'Silver', 'Sunny', 'Swift', 'Teal', 'Wise',
  ];
  static const _animals = [
    'Badger', 'Bear', 'Beaver', 'Crane', 'Deer', 'Dolphin', 'Eagle', 'Falcon', 'Finch', 'Fox', 'Gazelle', 'Heron',
    'Ibex', 'Koala', 'Lark', 'Lion', 'Lynx', 'Marten', 'Moose', 'Otter', 'Owl', 'Panda', 'Puffin', 'Rabbit',
    'Raven', 'Robin', 'Seal', 'Sparrow', 'Stork', 'Swan', 'Tiger', 'Turtle', 'Whale', 'Wolf', 'Wren', 'Zebra',
  ];

  static final _hex = RegExp(r'^[0-9a-f]{64}$');

  static String? of(GTerm t) {
    final k = t is GAtom ? t.name : t is GString ? t.value : null;
    if (k == null || !_hex.hasMatch(k)) return null;
    final given = names[k];
    if (given != null) return given;
    final a = int.parse(k.substring(0, 4), radix: 16), b = int.parse(k.substring(4, 8), radix: 16);
    return '${_adjectives[a % _adjectives.length]} ${_animals[b % _animals.length]}';
  }
}

/// A person's name by their key, as [PersonNames.of] gives it, or the key where it gives none.
String personName(String key) => PersonNames.of(GAtom(key)) ?? key;
