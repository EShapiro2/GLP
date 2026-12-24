/// Which App Attest environments the rendezvous server accepts: production
/// alone, unless it is started with `--allow-app-attest-development`, for a
/// staging server that development-signed builds of the application reach.
library;

import 'package:flutter_test/flutter_test.dart';

import '../bin/rendezvous_server.dart' as server;

void main() {
  test('production attestations alone by default', () {
    final args = server.argumentParser().parse(const []);
    expect(server.attestationOf(args).verifier.allowAppAttestDevelopment,
        isFalse);
  });

  test('development attestations too, where the server is started so', () {
    final args = server
        .argumentParser()
        .parse(const ['--allow-app-attest-development']);
    expect(
        server.attestationOf(args).verifier.allowAppAttestDevelopment, isTrue);
  });
}
