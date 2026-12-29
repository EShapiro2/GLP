/// Tests for the simulation networking realization.
///
/// Covers IGLP app:in-networking (Simulation realisation) and the router-level
/// parts of Section 7: adjacency cut/restore (§7.2), reverse-order delivery
/// (§7.3), and trust level (§7.4). The full-stack baseline (§7.1) and plays
/// (§7.5) are exercised by the isolate test suites.

import 'dart:typed_data';

import 'package:test/test.dart';
import 'package:glp_runtime/multiagent/glp_network.dart';
import 'package:glp_runtime/multiagent/simulation_network.dart';

/// A delivery recorded by the router's onDeliver sink.
class _Delivered {
  final String toId;
  final PubKey fromPk;
  final Uint8List payload;
  final String messageId;
  final String senderMessageId;
  _Delivered(this.toId, this.fromPk, this.payload, this.messageId,
      this.senderMessageId);
}

/// A connectivity event recorded by the router's onConnectivity sink.
class _Conn {
  final String toId;
  final PubKey peerPk;
  final Underlay underlay;
  final ConnectivityEvent event;
  _Conn(this.toId, this.peerPk, this.underlay, this.event);
}

/// Build a router with three registered agents (alice, bob, carol), all Open over the PAN,
/// recording deliveries and connectivity events into the given lists.
SimulationRouter _router(List<_Delivered> delivered, List<_Conn> conn) {
  final r = SimulationRouter();
  for (final id in ['alice', 'bob', 'carol']) {
    r.register(id, generateKeyPair().pub);
    r.setTrustLevel(id, ProximityUnderlay.pan, TrustLevel.open);
  }
  r.onDeliver =
      (toId, fromPk, payload, messageId, senderMessageId, underlay) {
    // "the reported underlay is the PAN throughout" (IGLP, Simulation
    // realisation).
    expect(underlay, Underlay.pan);
    delivered
        .add(_Delivered(toId, fromPk, payload, messageId, senderMessageId));
  };
  r.onConnectivity = (toId, peerPk, underlay, event) =>
      conn.add(_Conn(toId, peerPk, underlay, event));
  return r;
}

Uint8List _bytes(List<int> b) => Uint8List.fromList(b);

void main() {
  group('NetworkDirectory', () {
    test('resolves id ⇄ pk both ways', () {
      final d = NetworkDirectory();
      final pk = generateKeyPair().pub;
      d.register('alice', pk);
      expect(d.pkOf('alice'), pk);
      expect(d.idOf(pk), 'alice');
      expect(d.pkOf('nobody'), isNull);
    });
  });

  group('PubKey', () {
    test('hex round-trips and value-equals', () {
      final pk = generateKeyPair().pub;
      expect(PubKey.fromHex(pk.hex), pk);
      expect(pk.hex.length, 64);
    });
  });

  group('SimulationRouter delivery', () {
    test('delivers to an adjacent, open peer with a messageId', () {
      final delivered = <_Delivered>[];
      final r = _router(delivered, []);
      r.routeSend('alice', 'bob', _bytes([1, 2, 3]), 'w');
      expect(delivered.length, 1);
      expect(delivered[0].toId, 'bob');
      expect(delivered[0].fromPk, r.directory.pkOf('alice'));
      expect(delivered[0].payload, [1, 2, 3]);
      expect(delivered[0].messageId, isNotEmpty);
    });

    test('drops sends to unknown peers and non-adjacent peers', () {
      final delivered = <_Delivered>[];
      final r = _router(delivered, []);
      r.routeSend('alice', 'stranger', _bytes([9]), 'w'); // unknown
      expect(delivered, isEmpty);

      r.setPartialAdjacency(); // now nothing is adjacent unless declared
      r.routeSend('alice', 'bob', _bytes([9]), 'w');
      expect(delivered, isEmpty);
      r.setAdjacent('alice', 'bob');
      r.routeSend('alice', 'bob', _bytes([9]), 'w');
      expect(delivered.length, 1);
    });

    test('bootComplete connects and discovers every ordered adjacent pair', () {
      final conn = <_Conn>[];
      final r = _router([], conn);
      r.bootComplete();
      // 3 agents, total adjacency: 6 ordered pairs × {discovered, connected}.
      final connected =
          conn.where((c) => c.event == ConnectivityEvent.connected).length;
      final discovered =
          conn.where((c) => c.event == ConnectivityEvent.discovered).length;
      expect(connected, 6);
      expect(discovered, 6);
      expect(conn.every((c) => c.underlay == Underlay.pan), isTrue,
          reason: 'the reported underlay is the PAN throughout');
    });
  });

  // IGLP 45fabfc, Implementation Notes, "Simulation realisation": "A nearby
  // declaration on the PAN is given seen for an adjacent agent the declaring
  // agent has declared a peer, and for any other adjacent agent once the PAN
  // trust levels of both are open, at the moment the second opens; it is
  // given gone when the harness cuts the adjacency.  The harness sets no
  // trust level at spawn."  The router reports the discovery and the loss,
  // onPeerDiscovered and onPeerLost (GNA cfbfeac, Section 3.1).
  group('Discovery (IGLP 45fabfc)', () {
    SimulationRouter closedRouter(List<_Conn> conn) {
      final r = SimulationRouter();
      for (final id in ['alice', 'bob', 'carol']) {
        r.register(id, generateKeyPair().pub);
      }
      r.onConnectivity = (toId, peerPk, underlay, event) =>
          conn.add(_Conn(toId, peerPk, underlay, event));
      return r;
    }

    List<String> events(SimulationRouter r, List<_Conn> conn,
            ConnectivityEvent e) =>
        [
          for (final c in conn)
            if (c.event == e) '${c.toId}>${r.directory.idOf(c.peerPk)}'
        ];

    test('registered agents are Closed, and nothing is discovered at boot',
        () {
      final conn = <_Conn>[];
      final r = closedRouter(conn);
      for (final id in ['alice', 'bob', 'carol']) {
        expect(r.trustLevelOf(id, ProximityUnderlay.pan), TrustLevel.closed);
      }
      r.bootComplete();
      expect(events(r, conn, ConnectivityEvent.connected).length, 6);
      expect(events(r, conn, ConnectivityEvent.discovered), isEmpty);
    });

    test('an agent discovers an adjacent agent it declared a peer, and only '
        'it discovers', () {
      final conn = <_Conn>[];
      final r = closedRouter(conn)..bootComplete();
      r.putKnownPeer('alice', r.directory.pkOf('bob')!);
      expect(events(r, conn, ConnectivityEvent.discovered), ['alice>bob']);
      r.putKnownPeer('alice', r.directory.pkOf('bob')!); // once
      expect(events(r, conn, ConnectivityEvent.discovered), ['alice>bob']);
    });

    test('a peer declared before the boot is complete is discovered at it',
        () {
      final conn = <_Conn>[];
      final r = closedRouter(conn);
      r.putKnownPeer('bob', r.directory.pkOf('carol')!);
      expect(events(r, conn, ConnectivityEvent.discovered), isEmpty);
      r.bootComplete();
      expect(events(r, conn, ConnectivityEvent.discovered), ['bob>carol']);
    });

    test('two agents discover each other at the moment the second opens its '
        'PAN; a Closed third discovers nothing', () {
      final conn = <_Conn>[];
      final r = closedRouter(conn)..bootComplete();
      r.setTrustLevel('alice', ProximityUnderlay.pan, TrustLevel.open);
      expect(events(r, conn, ConnectivityEvent.discovered), isEmpty);
      r.setTrustLevel('bob', ProximityUnderlay.lan, TrustLevel.open);
      expect(events(r, conn, ConnectivityEvent.discovered), isEmpty,
          reason: 'the LAN level governs no encounter of the simulation');
      r.setTrustLevel('bob', ProximityUnderlay.pan, TrustLevel.open);
      expect(events(r, conn, ConnectivityEvent.discovered)..sort(),
          ['alice>bob', 'bob>alice']);
    });

    test('a cut loses each discovered agent; a restore discovers it again',
        () {
      final conn = <_Conn>[];
      final r = closedRouter(conn)..bootComplete();
      r.putKnownPeer('alice', r.directory.pkOf('bob')!);
      r.cut('alice', 'bob');
      expect(events(r, conn, ConnectivityEvent.lost), ['alice>bob'],
          reason: 'bob never discovered alice, so he loses nothing');
      r.putKnownPeer('bob', r.directory.pkOf('alice')!);
      expect(events(r, conn, ConnectivityEvent.discovered), ['alice>bob'],
          reason: 'a cut pair is not adjacent');
      r.restore('alice', 'bob');
      expect(events(r, conn, ConnectivityEvent.discovered),
          ['alice>bob', 'alice>bob', 'bob>alice']);
    });
  });

  group('Trust (§7.4)', () {
    test('Closed receiver drops a cold-call from an unknown agent', () {
      final delivered = <_Delivered>[];
      final r = _router(delivered, []);
      r.setTrustLevel('bob', ProximityUnderlay.pan, TrustLevel.closed);
      r.routeSend('alice', 'bob', _bytes([1]), 'w'); // alice never contacted by bob
      expect(delivered, isEmpty);
    });

    test('Open receiver accepts a cold-call', () {
      final delivered = <_Delivered>[];
      final r = _router(delivered, []);
      r.setTrustLevel('bob', ProximityUnderlay.pan, TrustLevel.open);
      r.routeSend('alice', 'bob', _bytes([1]), 'w');
      expect(delivered.length, 1);
    });

    // "under closed, first contact from an agent not declared a peer is not
    // answered" (IGLP, Simulation realisation): a key in the receiver's
    // known-peer set (GNA, "Known Peers") is answered.
    test('Closed receiver answers a first contact from a known peer, and '
        'stops on its removal', () {
      final delivered = <_Delivered>[];
      final r = _router(delivered, []);
      r.setTrustLevel('bob', ProximityUnderlay.pan, TrustLevel.closed);
      final alicePk = r.directory.pkOf('alice')!;
      r.putKnownPeer('bob', alicePk);
      expect(r.isKnownPeer('bob', alicePk), isTrue);
      r.routeSend('alice', 'bob', _bytes([1]), 'w');
      expect(delivered.map((d) => d.payload[0]), [1],
          reason: 'alice is a known peer of bob: answered under Closed');

      r.removeKnownPeer('bob', alicePk);
      expect(r.isKnownPeer('bob', alicePk), isFalse);
      r.routeSend('alice', 'bob', _bytes([2]), 'w');
      expect(delivered.map((d) => d.payload[0]), [1],
          reason: 'removed: a first contact again, not answered');

      r.routeSend('carol', 'bob', _bytes([3]), 'w');
      expect(delivered.map((d) => d.payload[0]), [1],
          reason: "carol is not in bob's known-peer set");
    });

    // Not answered is not lost: the sender's layer keeps a message saved for
    // delivery until a session with the peer exists (GNA, Sections 2.9 and
    // 2.11), and the receiver answers once it declares the sender a peer,
    // opens its PAN, or contacts the sender.
    test('a first contact not answered is kept, in order, and routed once the '
        'receiver answers its sender', () {
      final delivered = <_Delivered>[];
      final r = _router(delivered, []);
      for (final id in ['alice', 'bob', 'carol']) {
        r.setTrustLevel(id, ProximityUnderlay.pan, TrustLevel.closed);
      }
      r.routeSend('alice', 'bob', _bytes([1]), 'w');
      r.routeSend('alice', 'bob', _bytes([2]), 'w');
      r.routeSend('carol', 'bob', _bytes([3]), 'w');
      r.routeSend('alice', 'carol', _bytes([4]), 'w');
      expect(delivered, isEmpty);
      r.putKnownPeer('bob', r.directory.pkOf('alice')!);
      expect(delivered.map((d) => d.payload[0]), [1, 2],
          reason: "bob declares alice a peer: her two, in order; carol's "
              'still waits');
      r.routeSend('bob', 'carol', _bytes([5]), 'w');
      expect(delivered.map((d) => d.payload[0]), [1, 2, 3, 5],
          reason: 'bob contacts carol: hers is answered, and his to her is '
              'answered too, carol having contacted him');
      r.setTrustLevel('carol', ProximityUnderlay.pan, TrustLevel.open);
      expect(delivered.map((d) => d.payload[0]), [1, 2, 3, 5, 4],
          reason: "carol opens: alice's first contact to her is answered");
    });

    test('Closed receiver accepts once it has contacted the sender', () {
      final delivered = <_Delivered>[];
      final r = _router(delivered, []);
      r.setTrustLevel('bob', ProximityUnderlay.pan, TrustLevel.closed);
      r.routeSend('bob', 'alice', _bytes([0]), 'w'); // bob contacts alice first
      delivered.clear();
      r.routeSend('alice', 'bob', _bytes([1]), 'w'); // no longer first contact
      expect(delivered.length, 1);
    });

    // "A level is held per ProximityUnderlay ... both levels default to
    // Closed" (GLP-Networking-API, Trust levels), and "The PAN's cold-call
    // trust level is enforced as the trust declaration sets it" (IGLP
    // appendix-implementation-notes.tex, Simulation realisation).  Every
    // simulated encounter is a PAN one ("the reported underlay is the PAN
    // throughout").
    test('an agent registers with both levels Closed, until set', () {
      final delivered = <_Delivered>[];
      final r = SimulationRouter()
        ..register('alice', generateKeyPair().pub)
        ..register('bob', generateKeyPair().pub)
        ..onDeliver = (toId, fromPk, payload, messageId, senderMessageId, t) =>
            delivered.add(_Delivered(
                toId, fromPk, payload, messageId, senderMessageId));
      for (final u in ProximityUnderlay.values) {
        expect(r.trustLevelOf('bob', u), TrustLevel.closed);
      }
      r.routeSend('alice', 'bob', _bytes([1]), 'w');
      expect(delivered, isEmpty, reason: 'a first contact Closed bob ignores');
    });

    test('the PAN level governs a first contact; the LAN level governs none',
        () {
      final delivered = <_Delivered>[];
      final r = _router(delivered, []);
      r.setTrustLevel('bob', ProximityUnderlay.pan, TrustLevel.closed);
      r.setTrustLevel('bob', ProximityUnderlay.lan, TrustLevel.open);
      r.routeSend('alice', 'bob', _bytes([1]), 'w');
      expect(delivered, isEmpty, reason: 'PAN closed: not answered');

      r.setTrustLevel('bob', ProximityUnderlay.pan, TrustLevel.open);
      expect(delivered.map((d) => d.payload[0]), [1],
          reason: "PAN open: alice's first contact, kept while unanswered, "
              'is answered');
      r.setTrustLevel('bob', ProximityUnderlay.lan, TrustLevel.closed);
      r.routeSend('carol', 'bob', _bytes([2]), 'w');
      expect(delivered.map((d) => d.payload[0]), [1, 2],
          reason: 'PAN open: answered, the LAN level governing no PAN '
              'encounter');
    });
  });

  group('SimulationNetworkClient trust (declare(trust(U, L)))', () {
    test("setTrustLevel reaches the router, which enforces it", () {
      final delivered = <_Delivered>[];
      final r = _router(delivered, []);
      final bob = SimulationNetworkClient(
        selfId: 'bob',
        directory: r.directory,
        keyPair: generateKeyPair(),
        sendToRouter: (toId, payload, senderMessageId) =>
            r.routeSend('bob', toId, payload, senderMessageId),
        trustToRouter: (underlay, level) =>
            r.setTrustLevel('bob', underlay, level),
      );
      bob.setTrustLevel(ProximityUnderlay.pan, TrustLevel.closed);
      expect(bob.trustLevelOf(ProximityUnderlay.pan), TrustLevel.closed);
      expect(r.trustLevelOf('bob', ProximityUnderlay.pan), TrustLevel.closed);
      expect(r.trustLevelOf('bob', ProximityUnderlay.lan), TrustLevel.closed);

      r.routeSend('alice', 'bob', _bytes([1]), 'w');
      expect(delivered, isEmpty, reason: 'the level bob declared is enforced');

      bob.setTrustLevel(ProximityUnderlay.pan, TrustLevel.open);
      r.routeSend('alice', 'bob', _bytes([2]), 'w');
      expect(delivered.map((d) => d.payload[0]), [1, 2],
          reason: 'the first contact not answered is kept, and answered, in '
              'order, once bob opens');
    });

    test('putKnownPeer and removeKnownPeer reach the router, which answers '
        'the known peer under Closed', () {
      final delivered = <_Delivered>[];
      final r = _router(delivered, []);
      final bob = SimulationNetworkClient(
        selfId: 'bob',
        directory: r.directory,
        keyPair: generateKeyPair(),
        sendToRouter: (toId, payload, senderMessageId) =>
            r.routeSend('bob', toId, payload, senderMessageId),
        trustToRouter: (underlay, level) =>
            r.setTrustLevel('bob', underlay, level),
        knownPeerToRouter: (pk, known) => known
            ? r.putKnownPeer('bob', pk)
            : r.removeKnownPeer('bob', pk),
      );
      bob.setTrustLevel(ProximityUnderlay.pan, TrustLevel.closed);
      final alicePk = r.directory.pkOf('alice')!;

      bob.putKnownPeer(alicePk);
      expect(bob.isKnownPeer(alicePk), isTrue);
      expect(r.isKnownPeer('bob', alicePk), isTrue);
      r.routeSend('alice', 'bob', _bytes([1]), 'w');
      expect(delivered.map((d) => d.payload[0]), [1]);

      bob.removeKnownPeer(alicePk);
      expect(bob.isKnownPeer(alicePk), isFalse);
      expect(r.isKnownPeer('bob', alicePk), isFalse);
      r.routeSend('alice', 'bob', _bytes([2]), 'w');
      expect(delivered.map((d) => d.payload[0]), [1]);
    });
  });

  group('Adjacency cut/restore (§7.2)', () {
    test('cut queues messages and fires disconnect on both sides', () {
      final delivered = <_Delivered>[];
      final conn = <_Conn>[];
      final r = _router(delivered, conn);
      r.cut('alice', 'bob');
      expect(
          conn.where((c) => c.event == ConnectivityEvent.disconnected).length,
          2);
      r.routeSend('alice', 'bob', _bytes([1]), 'w');
      r.routeSend('alice', 'bob', _bytes([2]), 'w');
      expect(delivered, isEmpty); // queued while cut
    });

    test('restore flushes queued messages in order and reconnects both sides',
        () {
      final delivered = <_Delivered>[];
      final conn = <_Conn>[];
      final r = _router(delivered, conn);
      r.cut('alice', 'bob');
      r.routeSend('alice', 'bob', _bytes([1]), 'w');
      r.routeSend('alice', 'bob', _bytes([2]), 'w');
      conn.clear();
      r.restore('alice', 'bob');
      expect(
          conn.where((c) => c.event == ConnectivityEvent.connected).length, 2);
      expect(delivered.map((d) => d.payload[0]).toList(), [1, 2]); // FIFO
    });
  });

  group('Hold / reverse-order release (§7.3)', () {
    test('hold defers delivery with no callbacks; release flushes in reverse',
        () {
      final delivered = <_Delivered>[];
      final conn = <_Conn>[];
      final r = _router(delivered, conn);
      r.holdDelivery('alice', 'bob');
      expect(conn, isEmpty); // invisible: no connectivity callbacks
      r.routeSend('alice', 'bob', _bytes([1]), 'w'); // carrier
      r.routeSend('alice', 'bob', _bytes([2]), 'w'); // assignment
      expect(delivered, isEmpty);
      r.releaseDelivery('alice', 'bob');
      // Reverse-order hook: later message delivered first.
      expect(delivered.map((d) => d.payload[0]).toList(), [2, 1]);
    });
  });

  group('SimulationNetworkClient', () {
    test(
        'send forwards to the router and round-trips a delivery, which names '
        'the id send returned', () async {
      final delivered = <_Delivered>[];
      final r = _router(delivered, []);
      final client = SimulationNetworkClient(
        selfId: 'alice',
        directory: r.directory,
        keyPair: generateKeyPair(),
        sendToRouter: (toId, payload, senderMessageId) =>
            r.routeSend('alice', toId, payload, senderMessageId),
      );
      final sent = await client.send(r.directory.pkOf('bob')!, _bytes([7, 7]));
      expect(delivered.length, 1);
      expect(delivered[0].toId, 'bob');
      expect(delivered[0].payload, [7, 7]);
      expect(delivered[0].senderMessageId, sent,
          reason: 'the recipient receives the id the sender\'s send returned');
      final again = await client.send(r.directory.pkOf('bob')!, _bytes([8]));
      expect(again, isNot(sent), reason: 'each message has its own id');
      expect(delivered[1].senderMessageId, again);
    });

    test('real Ed25519 sign/verify round-trips; tamper and wrong key fail', () {
      final kp = generateKeyPair();
      final client = SimulationNetworkClient(
        selfId: 'alice',
        directory: NetworkDirectory(),
        keyPair: kp,
        sendToRouter: (_, _, _) {},
      );

      final msg = _bytes([10, 20, 30, 40]);
      final sig = client.sign(msg);
      expect(client.verify(kp.pub, msg, sig), isTrue);

      final tampered = _bytes([10, 20, 30, 41]);
      expect(client.verify(kp.pub, tampered, sig), isFalse);

      final other = generateKeyPair().pub;
      expect(client.verify(other, msg, sig), isFalse);
    });

    // The key pair is supplied at instantiation and is the layer's identity
    // (GNA, "Identity": "supplied to the layer's constructor when it is
    // instantiated; it is immutable for the layer's lifetime").
    test('getPeers excludes self, over the PAN; identity is the pair the '
        'client was instantiated with', () {
      final r = _router([], []);
      final kp = generateKeyPair();
      final client = SimulationNetworkClient(
        selfId: 'alice',
        directory: r.directory,
        keyPair: kp,
        sendToRouter: (_, _, _) {},
      );
      expect(client.getIdentity(), kp.pub);
      final peerIds =
          client.getPeers().map((p) => r.directory.idOf(p.pk)).toSet();
      expect(peerIds, {'bob', 'carol'});
      expect(client.getPeers().map((p) => p.underlay).toSet(),
          {ProximityUnderlay.pan});
      expect(client.peerUnderlays(r.directory.pkOf('bob')!), [Underlay.pan]);
      expect(client.peerUnderlays(generateKeyPair().pub), isEmpty);
    });

    // "Not provided: the rendezvous server, so the effect of an address or a
    // rendezvous declaration, and a public-address declaration's stream,
    // which carries none; and the local network, so a network declaration's
    // stream, which carries none" (IGLP, Simulation realisation, Udi,
    // 2026-12-04 06:46 UTC; until then "Not provided: the WAN underlay and
    // the rendezvous server").
    test('the public address and the network throw UnsupportedError; '
        'putPeerAddress and putRendezvousServer take an address to no effect',
        () {
      final client = SimulationNetworkClient(
        selfId: 'alice',
        directory: NetworkDirectory(),
        keyPair: generateKeyPair(),
        sendToRouter: (_, _, _) {},
      );
      expect(() => client.getPublicAddress(), throwsUnsupportedError);
      expect(() => client.networkIdentity(), throwsUnsupportedError);
      final bobPk = generateKeyPair().pub;
      client.putPeerAddress(bobPk, '203.0.113.7:41234');
      expect(client.isKnownPeer(bobPk), isFalse,
          reason: 'the address has no effect: nothing is recorded');
      expect(() => client.putRendezvousServer(bobPk, '198.51.100.9:7000'),
          returnsNormally);
      expect(() => client.removeRendezvousServer(bobPk), returnsNormally);
      expect(client.isKnownPeer(bobPk), isFalse,
          reason: 'a rendezvous server has no effect: nothing is recorded');
    });
  });

  // IGLP, Implementation Notes, "Simulation realisation" (Udi, 2026-12-04
  // 06:46 UTC): "The router also owns a WAN relation, empty by default, to
  // which the harness adds a pair and from which it removes one, apart from
  // the adjacency.  Adding a pair connects its two agents over the WAN, and
  // removing it disconnects them."  "the reported underlay is the WAN for a
  // connection of the WAN relation, and the PAN otherwise."
  group('The WAN relation (IGLP, Simulation realisation, 2026-12-04)', () {
    List<(String, String, Underlay, ConnectivityEvent)> named(
            SimulationRouter r, Iterable<_Conn> conn) =>
        [
          for (final c in conn)
            (c.toId, r.directory.idOf(c.peerPk)!, c.underlay, c.event)
        ];

    test('is empty by default: no pair, and no connection over the WAN at '
        'the boot', () {
      final conn = <_Conn>[];
      final r = _router([], conn);
      r.bootComplete();
      expect(r.isWan('alice', 'bob'), isFalse);
      expect(r.wanPeersOf('alice'), isEmpty);
      expect(conn.where((c) => c.underlay == Underlay.wan), isEmpty);
    });

    test('adding a pair connects its two agents over the WAN, and removing '
        'it disconnects them, the reported underlay the WAN', () {
      final conn = <_Conn>[];
      final r = _router([], conn);
      r.bootComplete();
      conn.clear();
      r.addWan('alice', 'bob');
      expect(r.isWan('alice', 'bob'), isTrue);
      expect(r.isWan('bob', 'alice'), isTrue, reason: 'a pair is unordered');
      expect(r.wanPeersOf('alice'), ['bob']);
      expect(named(r, conn), [
        ('alice', 'bob', Underlay.wan, ConnectivityEvent.connected),
        ('bob', 'alice', Underlay.wan, ConnectivityEvent.connected),
      ]);
      conn.clear();
      r.addWan('bob', 'alice');
      expect(conn, isEmpty, reason: 'the pair is in the relation already');

      r.removeWan('bob', 'alice');
      expect(r.isWan('alice', 'bob'), isFalse);
      expect(named(r, conn), [
        ('bob', 'alice', Underlay.wan, ConnectivityEvent.disconnected),
        ('alice', 'bob', Underlay.wan, ConnectivityEvent.disconnected),
      ]);
      conn.clear();
      r.removeWan('alice', 'bob');
      expect(conn, isEmpty, reason: 'the pair is not in the relation');
    });

    test('a pair added before the boot completes is connected over the WAN '
        'at its completion', () {
      final conn = <_Conn>[];
      final r = _router([], conn);
      r.addWan('alice', 'carol');
      expect(conn, isEmpty, reason: 'no agent has an isolate yet');
      r.bootComplete();
      expect(
          named(r, conn.where((c) => c.underlay == Underlay.wan)),
          unorderedEquals([
            ('alice', 'carol', Underlay.wan, ConnectivityEvent.connected),
            ('carol', 'alice', Underlay.wan, ConnectivityEvent.connected),
          ]));
    });

    test('apart from the adjacency: a cut and a restore leave the WAN '
        'relation, and an addition and a removal leave the adjacency', () {
      final delivered = <_Delivered>[];
      final conn = <_Conn>[];
      final r = _router(delivered, conn);
      r.bootComplete();
      r.addWan('alice', 'bob');
      conn.clear();
      r.cut('alice', 'bob');
      expect(r.isWan('alice', 'bob'), isTrue);
      expect(conn.where((c) => c.underlay == Underlay.wan), isEmpty,
          reason: 'a cut is reported over the PAN alone');
      r.restore('alice', 'bob');
      expect(conn.where((c) => c.underlay == Underlay.wan), isEmpty);

      r.removeWan('alice', 'bob');
      expect(r.isAdjacent('alice', 'bob'), isTrue);
      r.routeSend('alice', 'bob', _bytes([1]), 'w');
      expect(delivered, hasLength(1),
          reason: 'the adjacency carries the message as before');
    });

    // "a message between the two agents of a pair travels over the WAN,
    // whether or not they are adjacent, and the PAN's trust level does not
    // apply to it, and a message queued for the pair is delivered at the
    // addition"; "the reported underlay of a connection of the WAN relation,
    // and of a message between its two agents, is the WAN, and of any other
    // connection and message the PAN" (IGLP, "Simulation realisation",
    // working copy of 2026-12-05).
    group('a message between the two agents of a pair', () {
      /// A router of alice, bob and carol, all Closed, recording each
      /// delivery with its underlay and its payload's first byte.
      SimulationRouter closed(List<(String, String, Underlay, int)> got) {
        final r = SimulationRouter();
        for (final id in ['alice', 'bob', 'carol']) {
          r.register(id, generateKeyPair().pub);
        }
        r.onDeliver = (toId, fromPk, payload, messageId, senderMessageId,
                underlay) =>
            got.add((r.directory.idOf(fromPk)!, toId, underlay, payload[0]));
        r.bootComplete();
        return r;
      }

      test('travels over the WAN where the adjacency does not hold them, and '
          'is dropped where they are no pair', () {
        final got = <(String, String, Underlay, int)>[];
        final r = closed(got)..setPartialAdjacency();
        r.routeSend('alice', 'bob', _bytes([1]), 'w');
        expect(got, isEmpty, reason: 'neither adjacent nor a pair');
        r.addWan('alice', 'bob');
        r.routeSend('alice', 'bob', _bytes([2]), 'w');
        r.routeSend('bob', 'alice', _bytes([3]), 'w');
        expect(got, [
          ('alice', 'bob', Underlay.wan, 2),
          ('bob', 'alice', Underlay.wan, 3),
        ]);
        r.removeWan('alice', 'bob');
        r.routeSend('alice', 'bob', _bytes([4]), 'w');
        expect(got, hasLength(2), reason: 'no pair, and not adjacent');
      });

      test('travels over the WAN between adjacent agents too, the PAN\'s '
          'trust level not applying to it, and over the PAN once the pair is '
          'removed', () {
        final got = <(String, String, Underlay, int)>[];
        final r = closed(got);
        r.addWan('alice', 'bob');
        r.routeSend('alice', 'bob', _bytes([1]), 'w');
        expect(got, [('alice', 'bob', Underlay.wan, 1)],
            reason: 'bob is Closed and has never contacted alice, and the '
                'message is delivered all the same');
        r.removeWan('alice', 'bob');
        r.setTrustLevel('bob', ProximityUnderlay.pan, TrustLevel.open);
        r.routeSend('alice', 'bob', _bytes([2]), 'w');
        expect(got.last, ('alice', 'bob', Underlay.pan, 2));
      });

      test('travels over the WAN while the harness cuts the adjacency', () {
        final got = <(String, String, Underlay, int)>[];
        final r = closed(got);
        r.addWan('alice', 'bob');
        r.cut('alice', 'bob');
        r.routeSend('alice', 'bob', _bytes([1]), 'w');
        expect(got, [('alice', 'bob', Underlay.wan, 1)]);
        r.restore('alice', 'bob');
        r.routeSend('alice', 'bob', _bytes([2]), 'w');
        expect(got.last, ('alice', 'bob', Underlay.wan, 2),
            reason: 'a pair of the WAN relation: the WAN, adjacent or not');
      });

      test('queued for the pair, by a cut or unanswered under Closed, is '
          'delivered over the WAN at the addition', () {
        final got = <(String, String, Underlay, int)>[];
        final r = closed(got);
        r.cut('alice', 'bob');
        r.setTrustLevel('alice', ProximityUnderlay.pan, TrustLevel.open);
        r.routeSend('bob', 'alice', _bytes([1]), 'w'); // queued by the cut
        r.routeSend('carol', 'bob', _bytes([2]), 'w'); // bob Closed
        expect(got, isEmpty);
        r.addWan('bob', 'alice');
        expect(got, [('bob', 'alice', Underlay.wan, 1)]);
        r.addWan('carol', 'bob');
        expect(got.last, ('carol', 'bob', Underlay.wan, 2));
        r.restore('alice', 'bob');
        expect(got, hasLength(2), reason: 'nothing is delivered twice');
      });

      test('waits under a harness hold, the addition aside, and travels over '
          'the WAN at its release', () {
        final got = <(String, String, Underlay, int)>[];
        final r = closed(got)..setPartialAdjacency();
        r.setAdjacent('alice', 'carol');
        r.setTrustLevel('carol', ProximityUnderlay.pan, TrustLevel.open);
        r.holdDelivery('alice', 'carol');
        r.routeSend('alice', 'carol', _bytes([1]), 'w');
        r.addWan('alice', 'carol');
        r.routeSend('alice', 'carol', _bytes([2]), 'w');
        expect(got, isEmpty);
        r.releaseDelivery('alice', 'carol');
        expect(got.map((g) => (g.$3, g.$4)).toSet(),
            {(Underlay.wan, 1), (Underlay.wan, 2)});
      });
    });

    test('a pair is of two agents the simulation holds', () {
      final r = _router([], []);
      expect(() => r.addWan('alice', 'stranger'), throwsArgumentError);
      expect(() => r.removeWan('stranger', 'bob'), throwsArgumentError);
      expect(() => r.addWan('alice', 'alice'), throwsArgumentError);
    });

    test("the client: peer_address's address is the readable name of a WAN "
        'peer, none otherwise; punch_udp does nothing; the WAN is among the '
        "peer's underlays while the pair stands", () {
      final r = _router([], []);
      final client = SimulationNetworkClient(
        selfId: 'alice',
        directory: r.directory,
        keyPair: generateKeyPair(),
        sendToRouter: (_, _, _) {},
      );
      final bob = r.directory.pkOf('bob')!;
      final carol = r.directory.pkOf('carol')!;
      expect(client.observedPeerAddress(bob), isNull);
      expect(client.peerUnderlays(bob), [Underlay.pan]);
      client.wanSession(bob, connected: true);
      expect(client.observedPeerAddress(bob), 'bob');
      expect(client.observedPeerAddress(carol), isNull);
      expect(client.peerUnderlays(bob), [Underlay.pan, Underlay.wan]);
      client.wanSession(bob, connected: false);
      expect(client.observedPeerAddress(bob), isNull);
      expect(client.peerUnderlays(bob), [Underlay.pan]);
      expect(() => client.punchUdp('203.0.113.7:41234'), returnsNormally);
    });
  });
}
