/// The files that a loss of power does not undo (lib/multiagent/sure_files.dart):
/// a rename and a deletion that the disk keeps, on this system's own library.
/// No test here takes the power away.
library;

import 'dart:io';

import 'package:glp_runtime/multiagent/sure_files.dart';
import 'package:test/test.dart';

void main() {
  late Directory dir;
  setUp(() => dir = Directory.systemTemp.createTempSync('sure é'));
  tearDown(() => dir.deleteSync(recursive: true));

  test('a file is put in the place of the older one', () async {
    final path = '${dir.path}/a';
    File(path).writeAsStringSync('old');
    File('$path.next').writeAsStringSync('new', flush: true);
    await putInPlace('$path.next', path);
    expect(File(path).readAsStringSync(), 'new');
    expect(File('$path.next').existsSync(), isFalse);
    await deleteSurely(path);
    expect(dir.listSync(), isEmpty);
  });

  test('a file or a directory that is not there is refused', () {
    flushToDisk(dir.path);
    File('${dir.path}/f').writeAsStringSync('f');
    flushDrive('${dir.path}/f');
    expect(() => flushToDisk('${dir.path}/none'),
        throwsA(isA<FileSystemException>()));
  });
}
