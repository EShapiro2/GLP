import 'package:test/test.dart';

import 'package:grassroots_networking_core/grassroots_networking_core.dart';

/// What [WanApi.observedPeerAddress] answers (GNA `ip.tex` §4.3, "Observed
/// address": `Address | webrtc | null`) compares by value, so equality does
/// not rest on const canonicalisation.
void main() {
  test('every ObservedWebRtc equals every other, with an equal hashCode, '
      'const or not', () {
    // ignore: prefer_const_constructors
    final made = ObservedWebRtc();
    expect(identical(made, ObservedAddress.webrtc), isFalse,
        reason: 'a non-const instance is another object');
    expect(made, ObservedAddress.webrtc);
    expect(made, const ObservedWebRtc());
    expect(made.hashCode, ObservedAddress.webrtc.hashCode);
    expect(made, isNot(const ObservedAddress.ip('203.0.113.7:41234')));
  });
}
