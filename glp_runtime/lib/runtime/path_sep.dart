// Nimrod Talmon's, from 549153f09 (nimrodtalmon/GLP-nimrod, branch app-web-relay), taken as it is (plan 5 Task 1).
/// The separator of a path's parts: the platform's, and '/' where there is no platform to ask (a browser, whose
/// files the app keeps in memory, by POSIX paths).
library;

import 'dart:io' show Platform;

final String pathSep = () {
  try {
    return Platform.pathSeparator;
  } catch (_) {
    return '/';
  }
}();
