# p2-two-phones-wan: two strangers meet by an invitation link over the Internet

Phones Mac, 2026-12-01.  The devices are two Android phones, Alice's and Bob's, strangers (each app installed fresh, its data cleared), on two different networks behind NAT.  The app is configured with one rendezvous server (`programs/social/graph/core/services.json`).  What must happen is GNA's Sections "WAN", "Rendezvous" and "Invitation links", and GSA's Section 4.2, "Legacy online connections"; the acts are `links.glp`'s Invite by link and Open link.

## Functions

`wan.putRendezvousServer`, `wan.getPublicAddress` and `wan.onConnectivityStatusChanged` at start; `sign` (the link), the link's verification; `wan.putPeerAddress` and `wan.punchUdp` on both sides; `onPeerConnected` on `wan`; `send` and `onMessageReceived` of the cold call.

## Network

Alice on the home Wi-Fi; Bob on another network, a phone's hotspot; Bluetooth off on both.  Both reach the Internet.

## Script

1. Alice: open the app.  Bob: open the app.
2. Alice: Invite by link.
3. Alice sends Bob the link's text (here: the tester copies it from Alice's screen log into Bob's Open link form).
4. Bob: Open link, with the link.
5. Alice: yes, to Bob's request.
6. Both: go Home, close the app, open it again.

## Expectations

1. Within 30 s on both: `layer` connects to the rendezvous server (its key `bc18e1f9…`, at `162.35.126.126:9516`) and learns the phone's public address, `onConnectivityStatusChanged(null, A)`; the two do not know each other.
2. On Alice, within 10 s: `runtime` makes the link `invitation(I, Rv, RvAddr, Serial, Expiry)` signed by her key, registers it with the server and tells her `invitation(Link)`.
3. —
4. On Bob, within 10 s: `runtime` admits the link (signed by the inviter it names, not expired), declares Alice a peer and the server, and redeems the link; the server answers both with `punch(Key, Address)`; each `layer` is fed the other's address and punches towards it; within 30 s both report `onPeerConnected` on `wan`; Bob's cold call reaches Alice and her `screen` asks her.
5. Within 10 s: both `runtime`s report `connected(<key>)`.
6. Within 60 s of reopening: both connect to the server again and to each other on `wan`, at the address last recorded, with no new link.

## Known at writing

- The phones have no SIM; Bob's other network is the iPhone's hotspot, joined by Dan.
- The link is long; the tester types it with `adb shell input text`, escaped for the shell.
