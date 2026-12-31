/// Where a phone keeps the layer's queue: the messages that wait to be sent
/// and those that the agent has not yet acknowledged.  A file for each agent,
/// which the disk keeps through a loss of power when a write is done
/// (sure_files.dart), as the agent's state is.  Until this store the queue was
/// in SharedPreferences, which on iOS writes to the disk later; a queue that is
/// still there is read once, and moved.
library;

import 'dart:io';
import 'dart:typed_data';

import 'package:glp_runtime/multiagent/sure_files.dart' show putInPlaceSync;
import 'package:grassroots_networking/grassroots_networking.dart';
import 'package:path_provider/path_provider.dart';

Future<OutboundQueueStore> phoneQueue(Uint8List publicKey) async {
  final owner = [for (final b in publicKey) b.toRadixString(16).padLeft(2, '0')]
      .join();
  final support = await getApplicationSupportDirectory();
  return movedQueue('${support.path}/queue/$owner.json', owner);
}

/// The queue in the file [path], with what the older store has of [owner] put
/// there first, where there is no file yet.
Future<OutboundQueueStore> movedQueue(String path, String owner) async {
  final kept = FileOutboundQueueStore(path, putInPlace: putInPlaceSync);
  if (File(path).existsSync()) return kept;
  const old = SharedPreferencesOutboundQueueStore();
  final sent = await old.load(owner), delivered = await old.loadDelivered(owner);
  if (sent.isEmpty && delivered.isEmpty) return kept;
  await kept.saveBoth(owner, sent, delivered);
  await old.save(owner, const []);
  await old.saveDelivered(owner, const []);
  return kept;
}
