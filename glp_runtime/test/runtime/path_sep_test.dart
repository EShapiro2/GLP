/// Plan 5 Task 1 (Nimrod Talmon's 549153f09): the runtime names its path
/// separator through `pathSep`, the platform's on the VM and `/` in a
/// browser, which has no `Platform`.
library;

import 'dart:io' show Platform;

import 'package:glp_runtime/runtime/path_sep.dart';
import 'package:test/test.dart';

void main() {
  test('pathSep is the platform separator on the VM', () {
    expect(pathSep, Platform.pathSeparator);
  });
}
