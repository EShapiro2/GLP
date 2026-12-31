/// The helplines for children of the country where the phone is, each called by
/// the phone's own calls (Children, the Implementation pragma "Helpline").  The
/// numbers are in the sphere's file, from the list of the members of Child
/// Helpline International, childhelplineinternational.org/helplines, read on
/// 2026-12-31, and for Israel also from gov.il, the 105 hotline.
library;

import 'package:flutter_timezone/flutter_timezone.dart';
import 'package:url_launcher/url_launcher.dart';

import 'zone_countries.dart';

/// A helpline: its number, as the phone dials it, and its name.
typedef Helpline = ({String number, String name});

/// The country of the time zone [zone], as `IL` for `Asia/Jerusalem`, or null.
/// The phone gives the zone with no use of the network and of its place.
String? countryOf(String zone) {
  for (final l in zoneCountries.trim().split('\n')) {
    final f = l.split(' ');
    if (f.skip(1).contains(zone)) return f.first;
  }
  return null;
}

/// The country where this phone is, or null.  A test has its own.
Future<String?> Function() phoneCountry = () async {
  try {
    return countryOf((await FlutterTimezone.getLocalTimezone()).identifier);
  } on Object {
    return null;
  }
};

/// Has the phone open its own calls at [number].  A test has its own.
Future<bool> Function(String number) dial =
    (number) => launchUrl(Uri(scheme: 'tel', path: number.replaceAll(' ', '')));
