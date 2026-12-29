/// The processor time of the process, which info(cpu_time, T) reads.
///
/// Dart has no call for it, so it is C's clock(), which takes no argument: the
/// processor time the process has used, user and system, of all its threads, in
/// units of which POSIX sets 1,000,000 to the second.  Windows's clock() gives
/// elapsed time, so there is no reading there.
library;

import 'dart:ffi';
import 'dart:io' show Platform;

final int Function()? _clock = () {
  if (Platform.isWindows) return null;
  try {
    return DynamicLibrary.process()
        .lookupFunction<Long Function(), int Function()>('clock');
  } on ArgumentError {
    return null;
  }
}();

/// Microseconds of processor time so far, or null where the platform has no
/// such clock: C's clock() gives -1 where it has none.
int? processorTime() {
  final t = _clock?.call();
  return t == null || t < 0 ? null : t;
}
