# p2-two-phones-wan: two strangers meet by an invitation link over the Internet

Dan Bachar, 2026-12-01.  The devices are two Android phones, Alice's and Bob's, strangers (each app installed fresh, its data cleared), on two different networks behind NAT.  The app is configured with one rendezvous server (`programs/social/graph/core/services.json`).  What must happen is GNA's Sections "WAN", "Rendezvous" and "Invitation links", and GSA's Section 4.2, "Legacy online connections"; the acts are `links.glp`'s Invite by link and Open link.
<!-- Replaced 2026-12-18 (Phones T1, 2026-12-01 07:14 UTC, item 5: "It should open Dan Bachar, 2026-12-01"): the play opened "Phones Mac, 2026-12-01." -->

## Functions

`wan.putRendezvousServer`, `wan.getPublicAddress` and `wan.onConnectivityStatusChanged` at start; `sign` (the link), the link's verification; `wan.putPeerAddress` and `wan.punchUdp` on both sides; `onPeerConnected` on `wan`; `send` and `onMessageReceived` of the cold call.

## Network

Alice on the home Wi-Fi; Bob on another network, a phone's hotspot; Bluetooth off on both.  Both reach the Internet.

Before the play, check each network from a laptop on it with a STUN test from one socket to two servers at different addresses: both must report the same public address and port (endpoint-independent mapping, one public address).  The home Wi-Fi fails it: its carrier's NAT gave one socket one public address towards Cloudflare and another towards Google, Nextcloud and Twilio (2026-12-01, 08:15 and 08:30).  On such a network GNA expects no connection: "Where no punch opens a path between the two, they do not connect, having no common peer to relay" (GNA, "Invitation links").
<!-- Replaced 2026-12-18 (Phones T1, 2026-12-01 07:14 UTC, item 3, "GLP is public, so the addresses go"; the two addresses are withheld here too): Before the play, check each network from a laptop on it with a STUN test from one socket to two servers at different addresses: both must report the same public address and port (endpoint-independent mapping, one public address).  The home Wi-Fi fails it: its carrier's NAT gave one socket <address withheld> towards Cloudflare and <address withheld> towards Google, Nextcloud and Twilio (2026-12-01, 08:15 and 08:30).  On such a network GNA expects no connection: "Where no punch opens a path between the two, they do not connect, having no common peer to relay" (GNA, "Invitation links"). -->

## Script

1. Alice: open the app.  Bob: open the app.
2. Alice: Invite by link.
3. Alice sends Bob the link's web address, `https://peoplesweb.org/i#<link>`, as her screen shows it (here: the tester copies it from Alice's screen log).
4. Bob: tap the address, with his app open on Home (here: `adb -s 56261FDCH00B50 shell "am start -a android.intent.action.VIEW -c android.intent.category.BROWSABLE -d 'https://peoplesweb.org/i#<link>' com.eshapiro.grassapp"`).
5. Alice: yes, to Bob's request.
6. Both: go Home, close the app, open it again.

## Expectations

1. Within 30 s on both: `layer` connects to the rendezvous server (its key `bc18e1f9…`, at `162.35.126.126:9516`) and learns the phone's public address, `onConnectivityStatusChanged(null, A)`; the two do not know each other.
2. On Alice, within 10 s: `runtime` makes the link `invitation(I, Rv, RvAddr, Serial, Expiry)` signed by her key, registers it with the server and tells her `invitation(Link)`.
3. —
4. On Bob, within 10 s: `runtime` admits the link (signed by the inviter it names, not expired), declares Alice a peer and the server, and redeems the link; the server answers both with `punch(Key, Address)`; each `layer` is fed the other's address and punches towards it.  Where both networks pass the STUN check: within 30 s both report `onPeerConnected` on `wan`, and Bob's cold call reaches Alice and her `screen` asks her.  Otherwise neither does: within a minute of the redemption Bob's app tells him that the link could not connect them (GSA, Section 4.2, "Legacy online connections": "Where no path opens within a minute of the redemption, the recipient's Grassroots App tells its person that the link could not connect them"), and his cold call stays queued on Bob (GNA, "Invitation links").
<!-- Replaced 2026-12-18 (Phones T1, 2026-12-01 07:14 UTC, item 2): 4. On Bob, within 10 s: `runtime` admits the link (signed by the inviter it names, not expired), declares Alice a peer and the server, and redeems the link; the server answers both with `punch(Key, Address)`; each `layer` is fed the other's address and punches towards it.  Where both networks pass the STUN check: within 30 s both report `onPeerConnected` on `wan`, and Bob's cold call reaches Alice and her `screen` asks her.  Otherwise neither does, and Bob's cold call stays queued on Bob (GNA, "Invitation links"). -->
5. Within 10 s: both `runtime`s report `connected(<key>)`.
6. Within 15 s of reopening: both connect to the server again and report `onConnectivityStatusChanged(null, A')`, A' on a new port (a new socket); no new link is made.  On networks that pass the STUN check, within 60 s of reopening: the friend channel resumes, by the redial of the address last recorded (GNA, "WAN Underlay", "Address-change recovery") or by Reconnection at the rendezvous server (GSA, Section 4.2, "Reconnection"; GNA, "Rendezvous Server", "Reconnection"): each friend presents the other's permission to the rendezvous agent, which gives each the address of the other; each punches, and the friend channel resumes on the path, with no volition elicited.
<!-- Replaced 2026-12-18 (Phones T1, 2026-12-01 07:14 UTC, item 1): 6. Within 15 s of reopening: both connect to the server again and report `onConnectivityStatusChanged(null, A')`, A' on a new port (a new socket); each `layer` dials the other again at the address last recorded (GNA, "WAN Underlay", "Address-change recovery"), which fails behind NAT; no new link is made.  They meet again only by Reconnection at the server (GNA, "Rendezvous Server", "Reconnection"), which needs step 5's friendship and which the phone program at this build does not make (`programs/social/graph/core/agent.glp`, "Reconnection (Section 5.5) is not here"). -->

## Known at writing

- On 2026-12-01 the phone program had no Reconnection (`programs/social/graph/core/agent.glp`, "Reconnection (Section 5.5) is not here"), a fault sent to GSA; the operating system's reconnection is `programs/social/graph/core/reconnect.glp` since.
- The phones have no SIM; Bob's other network is the iPhone's hotspot, joined by Dan.
<!-- Superseded 2026-12-01 by step 4's tap: - The link is long; the tester types it with `adb shell input text`, escaped for the shell. -->
<!-- Phones asked that the comment above go, since git holds the earlier text (Phones T1, 2026-12-01 07:14 UTC, item 4); it stays under Dan's rule that prose is never deleted, and whether it goes is Dan's decision. -->
- Open link's field takes the link's text, the part after `#` (`glp_multiagent/lib/invitation_link.dart`: "as if the person had entered its text"); the web address typed into it is told `rejected(open_link)`.
- The rendezvous handshake from the home Wi-Fi sometimes gets no answer and is not tried again while the app runs (EShapiro2/GLP#210).
