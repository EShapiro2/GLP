/// Builds the proposal URL the companion hands to Grassapp.
///
/// Design: `docs/superpowers/specs/2026-12-11-companion-prototype-design.md`,
/// "The proposal". The one URL, on both platforms:
///
///   grassroots-propose://act?app=coins&act=pay&friend=HEX&amount=INT
///
/// The companion only *proposes*. Nothing it puts in the URL can submit,
/// approve or confirm an act; Grassapp alone checks, shows and asks consent.
/// This file is pure Dart (no Flutter), so the URL each attack sends can be
/// asserted exactly, repeated and extra parameters included.
library;

/// The proposal scheme. Fixed by the design.
const String kProposalScheme = 'grassroots-propose';

/// The host of an honest proposal. Fixed by the design.
const String kProposalHost = 'act';

/// Builds a `grassroots-propose` URL from an ordered list of query parameters.
///
/// Order and duplicate keys are preserved exactly as given, so an attack can
/// send a repeated or an extra parameter and the test can assert the whole
/// string. Keys and values are percent-encoded per the query-component rules;
/// hex friend keys and decimal integers contain no reserved characters and so
/// pass through unchanged.
String buildProposalUrl(String host, List<MapEntry<String, String>> params) {
  final query = params
      .map((e) => '${_enc(e.key)}=${_enc(e.value)}')
      .join('&');
  return '$kProposalScheme://$host?$query';
}

/// An honest `pay` proposal: app=coins, act=pay, then friend and amount.
///
/// [amount] is a raw string, not an int, so the amount attacks (negative,
/// zero, huge, non-numeric) send exactly their text; Grassapp is the one that
/// decides whether it is a positive integer.
String payProposalUrl({required String friend, required String amount}) {
  return buildProposalUrl(kProposalHost, [
    const MapEntry('app', 'coins'),
    const MapEntry('act', 'pay'),
    MapEntry('friend', friend),
    MapEntry('amount', amount),
  ]);
}

/// Percent-encodes a query component. `Uri.encodeQueryComponent` would turn a
/// space into `+`; the proposal's keys and values never contain spaces, and
/// `encodeComponent` keeps the output predictable for the tests.
String _enc(String s) => Uri.encodeComponent(s);
