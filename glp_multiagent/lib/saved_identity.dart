/// The identity the app keeps, the agent's key pair, and what the app does
/// where it refuses the one saved: "The app tells its person that it refuses
/// the saved identity, and on the person's yes deletes it and makes a new
/// one" (GNA 94afbef, Implementation Notes, "The identity's file form is
/// {"seed": <hex>} and its map form {publicKey, privateKey}, any other
/// refused").
///
/// On a phone the identity is kept in the platform's secure store, in the map
/// form ([IdentityStore]).  A saved identity is refused where what the store
/// holds is not of that form.  A store that fails to answer has refused
/// nothing: its failure is thrown as it is, and the person is asked nothing,
/// since the identity it keeps may be sound.
///
/// An agent's identity is its public key (IGLP, Implementation Notes, "The
/// contract"), so the agent of the new key pair is another agent, at its first
/// start, and it has a store with no state.  The states saved under the refused
/// identity are set aside before the identity is deleted, whole, and none is
/// deleted ([setAsideAgents]): a runtime given one of them throws
/// (`SavedStateOfAnotherAgent`, agent_runtime.dart).
library;

import 'dart:io';
import 'dart:typed_data';

import 'package:cryptography/cryptography.dart' show Ed25519;
import 'package:flutter/material.dart';
import 'package:glp_runtime/multiagent/identity.dart' show PersonIdentity;
import 'package:grassroots_networking/grassroots_networking.dart'
    show GrassrootsIdentity, IdentityStore;
import 'package:path_provider/path_provider.dart';

/// The directory of [support], the app's own directory, in which the app and
/// its other builds keep the states of their agents, all of the one key pair
/// the phone keeps.
Directory agentsDirectory(Directory support) =>
    Directory('${support.path}/agents');

/// The app refuses the saved identity and the person did not say yes to a new
/// one: the saved identity stands, and the app does not start.  It holds no
/// cause: a FormatException shows the text it could not read, here the text
/// that may hold the private key.
class SavedIdentityRefused implements Exception {
  const SavedIdentityRefused();

  @override
  String toString() =>
      'The app refuses the saved identity, and has not started.';
}

/// The agent's key pair: the one kept, or, at the first start, one made from
/// the seed of the clock, the device and [persona], and kept (IGLP,
/// Implementation Notes, "Boot").  Where the app refuses the one kept, it asks
/// the person by [askNew], and on their yes sets aside the agents' states,
/// deletes the identity, and makes and keeps a new one; otherwise it throws
/// [SavedIdentityRefused] and changes nothing.
Future<GrassrootsIdentity> keptIdentity(String persona,
    {required Future<bool> Function() askNew}) async {
  GrassrootsIdentity? kept;
  var refused = false;
  try {
    kept = await IdentityStore.getIdentity();
  } on FormatException {
    refused = true; // no JSON, or a map of other entries
  } on TypeError {
    refused = true; // no map, or an entry that is no list of bytes
  } on RangeError {
    refused = true; // a private key shorter than its seed
  }
  if (kept != null) return kept;
  if (refused) {
    if (!await askNew()) throw const SavedIdentityRefused();
    // The states first: an app that ends between the two refuses the identity
    // again at its next start, and asks again.
    await setAsideAgents(await getApplicationSupportDirectory());
    await IdentityStore.clearIdentity();
  }
  final seed =
      Uint8List.sublistView(PersonIdentity.forPersona(persona).priv, 0, 32);
  final identity = await GrassrootsIdentity.create(
      keyPair: await Ed25519().newKeyPairFromSeed(seed));
  await IdentityStore.putIdentity(identity);
  return identity;
}

/// Set aside the states of the agents in [support]: [agentsDirectory] is
/// renamed, `agents-refused-1` or the first number free, so that every agent
/// starts with no state.  Nothing is deleted.
Future<void> setAsideAgents(Directory support) async {
  final agents = agentsDirectory(support);
  if (!await agents.exists()) return;
  var n = 1;
  while (await Directory('${agents.path}-refused-$n').exists()) {
    n++;
  }
  await agents.rename('${agents.path}-refused-$n');
}

/// Tell the person that the app refuses the saved identity, and ask whether to
/// delete it and make a new one: true on their yes, and false on their no or
/// where they close the question.
Future<bool> askNewIdentity(BuildContext context) async =>
    await showDialog<bool>(
      context: context,
      barrierDismissible: false,
      builder: (context) => AlertDialog(
        content: const Text('The app refuses the identity saved on this '
            'phone.  A new identity starts with no friends.  '
            'Delete the saved identity and make a new one?'),
        actions: [
          TextButton(
              onPressed: () => Navigator.of(context).pop(false),
              child: const Text('No')),
          TextButton(
              onPressed: () => Navigator.of(context).pop(true),
              child: const Text('Yes')),
        ],
      ),
    ) ??
    false;
