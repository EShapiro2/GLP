/// Files that a loss of power does not undo (IGLP, CGLP 5aa059b,
/// Implementation Notes, "Persistence": "The store and the queue keep what is
/// written in them also through a loss of power, and a write is done only
/// then").
///
/// Dart flushes the bytes of a file (`flush: true`, fsync), and has no call
/// that flushes a directory.  So a file that is written, flushed and renamed
/// over an older one may come back as the older one after a loss of power:
/// the bytes are kept and the new name is not.  [putInPlace] flushes the
/// directory too.  On iOS and macOS fsync hands the bytes to the drive, which
/// may still hold them in its own memory; there `fcntl(F_FULLFSYNC)` asks the
/// drive to write them (Apple, fsync(2)).
library;

import 'dart:ffi';
import 'dart:io';
import 'dart:isolate';

typedef _Open = int Function(Pointer<Uint8>, int);
typedef _OneInt = int Function(int);

final DynamicLibrary _libc = DynamicLibrary.process();
final Pointer<Uint8> Function(int) _malloc = _libc.lookupFunction<
    Pointer<Uint8> Function(Size), Pointer<Uint8> Function(int)>('malloc');
final void Function(Pointer<Uint8>) _free = _libc.lookupFunction<
    Void Function(Pointer<Uint8>), void Function(Pointer<Uint8>)>('free');
final _Open _open = _libc
    .lookupFunction<Int32 Function(Pointer<Uint8>, Int32), _Open>('open');
final _OneInt _close =
    _libc.lookupFunction<Int32 Function(Int32), _OneInt>('close');
final _OneInt _fsync =
    _libc.lookupFunction<Int32 Function(Int32), _OneInt>('fsync');
final int Function(int, int) _fcntl = _libc.lookupFunction<
    Int32 Function(Int32, Int32), int Function(int, int)>('fcntl');

const int _fullFsync = 51; // F_FULLFSYNC of <sys/fcntl.h> on Apple's systems.
final bool _apple = Platform.isIOS || Platform.isMacOS;

/// Have the disk keep the file or the directory [path], as it is now.
/// Returns when it is kept, and throws where it is not.
void flushToDisk(String path) {
  if (Platform.isWindows) return;
  final units = SystemEncoding().encode(path);
  final name = _malloc(units.length + 1);
  name.asTypedList(units.length + 1)
    ..setAll(0, units)
    ..[units.length] = 0;
  final fd = _open(name, 0); // O_RDONLY, which a directory needs.
  _free(name);
  if (fd < 0) throw FileSystemException('cannot open it to flush it', path);
  final kept = _apple && _fcntl(fd, _fullFsync) != -1 || _fsync(fd) == 0;
  _close(fd);
  if (!kept) throw FileSystemException('cannot flush it', path);
}

/// Rename [next], written and flushed, over [path] in the same directory, and
/// have the disk keep it.
void putInPlaceSync(String next, String path) {
  if (_apple) flushToDisk(next);
  File(next).renameSync(path);
  flushToDisk(File(path).parent.path);
}

/// [putInPlaceSync] on a thread of its own, since a flush waits for the disk.
Future<void> putInPlace(String next, String path) =>
    Isolate.run(() => putInPlaceSync(next, path));

/// Delete [path], and have the disk keep that it is gone.
Future<void> deleteSurely(String path) => Isolate.run(() {
      File(path).deleteSync();
      flushToDisk(File(path).parent.path);
    });
