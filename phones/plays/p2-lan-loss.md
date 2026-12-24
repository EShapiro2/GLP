# p2-lan-loss: two friends lose and regain the local network

Dan Bachar, 2026-12-01.  The devices are two Android phones, Alice's and Bob's, already friends from `p1-two-phones-lan.md` (its steps 1 to 6, run first where they are not).  What must happen is GNA's Sections "Connection and Reachability", "ANNOUNCE and Liveness" ("Heartbeat") and "Proximity Underlays", and the WAN group's local-network functions (GNA, "Local network identity").
<!-- Replaced 2026-12-18 (Phones T1, 2026-12-01 00:52 UTC, item 1: "It should open Dan Bachar, 2026-12-01"): the play opened "Phones Mac, 2026-12-01." -->

## Functions

`onPeerConnected` and `onPeerDisconnected` on `lan`; `lan.onPeerDiscovered` and `lan.onPeerLost`; `wan.onNetworkChanged` and `wan.onConnectivityStatusChanged`.

## Network

Both phones on one local network; Bluetooth off on both, so that only the LAN carries the play.

## Script

1. Alice: open the app.  Bob: open the app.
2. Bob: turn Wi-Fi off.
3. Wait 60 s.  Bob: turn Wi-Fi on.
4. Wait 60 s.  Bob: go Home, then close the app (force-stop).
5. Wait 60 s.  Bob: open the app.

## Expectations

In each phone's log, within the bound given; a key is the other phone's.

1. Within 30 s: both `layer`s declare the other a known peer, discover it on `lan` under closed trust and report `onPeerConnected` on `lan`.
2. On Bob, at once: `onNetworkChanged(N, null)`, N his network's identity, and `onConnectivityStatusChanged(A, null)`, A his public address, where he had one.  On Bob, within 35 s, `onPeerDisconnected` of Alice on `lan`, and on Alice, within 35 s, `onPeerDisconnected` of Bob on `lan`: each side tears the LAN session down after two silent heartbeat intervals of 10 s, checked on the next tick, up to 30 s, and a margin (GNA, "ANNOUNCE and Liveness").  `lan.onPeerLost` of the other, on either side, is recorded, not required: GNA, "Discovery", gives it no bound, and an mDNS record with no goodbye stays observed until it expires.  Neither `runtime` reports an error.
<!-- Replaced 2026-12-18 (Phones T1, 2026-12-01 00:52 UTC, item 3): 2. On Bob, at once: `onNetworkChanged(N, null)`, N his network's identity, and `onConnectivityStatusChanged(A, null)`, A his public address, where he had one; `onPeerDisconnected` of Alice on `lan`.  On Alice, within 35 s (stale after two silent heartbeat intervals of 10 s, checked on the next tick: up to 30 s, and a margin): `onPeerDisconnected` of Bob on `lan`, and `lan.onPeerLost` of Bob.  Neither `runtime` reports an error. -->
3. On Bob, within 15 s of Wi-Fi on: `onNetworkChanged(null, N)`, the same N as before, and `onConnectivityStatusChanged(null, A')`.  On both, within 30 s: the other discovered on `lan` again and `onPeerConnected` on `lan`.
4. On Alice, within 35 s: `onPeerDisconnected` of Bob on `lan`.  `lan.onPeerLost` of Bob is recorded, not required (GNA, "Discovery", as in expectation 2).
<!-- Replaced 2026-12-18 (Phones T1, 2026-12-01 00:52 UTC, item 3): 4. On Alice, within 35 s: `onPeerDisconnected` of Bob on `lan`; `lan.onPeerLost` of Bob (the service withdrawn, or not seen again). -->
5. On both, within 30 s of Bob's opening: `onPeerConnected` on `lan`; the friendship is intact on both screens.

## Known at writing

- Pixel A (55281FDCH002QK) loses Wi-Fi traffic once the app connects over Bluetooth (EShapiro2/GLP#207): keep its Bluetooth off.
- The friend channel carries nothing after a restart (EShapiro2/GLP#206): this play sends nothing on it.

## Record, 2026-12-24, Pixel Alice and Pixel Bob

Run by Claude for Dan with the tester's harness in place of the Grassroots App, so the two are known peers and not friends, and step 5's friendship was not read.  The phones, the build and the reading are those of the record of the same day in `p2-networking-acts.md`, with `bfba07c47`.  Bluetooth off on both.  Bob's clock is about 2 s behind Alice's.  `onConnectivityStatusChanged` was not read.

| Step | Verdict | What was read |
|---|---|---|
| 1 | PASS | Opened 01:54:13; LAN session at 01:54:17.662 |
| 2 | PASS | Wi-Fi off 01:55:14; Bob's identity `d21d7dbf… -> null` at 01:55:15.479; disconnected on Bob at 01:55:24.916 and on Alice at 01:55:36.602 |
| 3 | **FAIL** in part | Wi-Fi on 01:56:14; session at 01:56:20.896; but the identity went to another value first, and the session was then lost for about 40 s: below |
| 4 | PASS | Bob closed shortly after 01:57:17; disconnected on Alice at 01:57:46.605 |
| 5 | PASS | Bob opened 01:58:18; session at 01:58:22.038 |

**Step 3.**  The expectation is `onNetworkChanged(null, N)`, N the same as before.  Bob's identity went `null -> 5dcab364…` at 01:56:18.042, read from the IPv4 prefix alone, and `5dcab364… -> d21d7dbf…`, the value before, at 01:56:24.919, when the IPv6 prefix had arrived.  The second change restarted his UDP transport on a new port and ended on his side the session made four seconds earlier.  Alice resolved his new address at 01:56:27.800, kept the dead session until the silence check at 01:56:56.600, and connected again at 01:57:06.717.  The same happened in step 6 of `p2-networking-acts.md` on the same day, so twice in two returns of Wi-Fi.

## Step 3 again with the fix, 2026-12-24

The fix: where a known peer's instance resolves at a new address while its LAN session stands, the deterministic initiator sends a handshake there at once, beside the session, which is replaced when the peer answers and kept when it does not.  Same phones and harness, the build a local merge of `main` with `72610d9fd`; Bluetooth off; Bob's Wi-Fi taken off and on twice.  Bob's clock is about 2 s behind Alice's.

| Return | Verdict | What was read |
|---|---|---|
| Wi-Fi on 14:51:52 | PASS for the loss | Session at 14:51:58; Bob's identity went `5dcab364… -> d21d7dbf…` and his transport restarted at 14:51:57 (his clock); Alice resolved his new port and had a new session there at 14:52:00; no silence check until the next loss |
| Wi-Fi on 14:55:12 | PASS for the loss | Session at 14:55:19; the same restart at 14:55:17; new session at 14:55:20; no further loss to the end of the log |

So the LAN is away for 1 to 2 s at the second restart, where it was about 40 s.  The second loss lasted 150 s and not the 35 s meant; why was not looked into.  Step 3's other expectation still fails: the identity is read as another value first, before the IPv6 prefix arrives, and Bob's transport restarts twice.
