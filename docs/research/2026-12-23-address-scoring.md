# Scoring a peer's addresses: survey and recommendation

## Recommendation

1. Keep a small record per address: where it came from, when it last answered, how many counted failures in a row, and a score from 0 to 100.
2. One update rule, `score += 0.4 * (sample - score)`, starting at 50. A completed session is a sample of 100, a delivery window is the percentage of transmissions acknowledged, and a counted failure is 0.
3. **Count a failure only when the peer was heard elsewhere meanwhile.** Otherwise a sleeping phone looks like a bad address.
4. Dial every new address at once, beside any live session. A live session never moves because of a score, so nothing flaps.
5. The order PAN, LAN, WAN stays. The score only ranks addresses inside one underlay.
6. Drop a LAN address after three counted failures in a row, as today. Keep the recorded WAN address until a newer one answers; never delete it for silence.
7. After a restart keep the WAN address, its source and its last answer. Scores and LAN addresses start afresh.
8. Tell GLP about events (an address answered, an address stopped answering), not about scores.
9. Caution: with one WAN address and a fixed underlay order, the score itself decides little. The failure count and "last answered" do most of the work, so build those first and add the score if phone measurements justify it.

Status: research only, 2026-12-23. No code or paper was changed. The constants are starting values, not measured ones.

## Comparison

| System | Signals | Combining and ageing | Drops an address | Probes unused ones | Against flapping |
|---|---|---|---|---|---|
| ICE, RFC 8445 / 7675 | Address type; check success | Fixed priority formula; no history | Consent expires after 30 s without a response | All pairs checked at setup | One pair is nominated and kept |
| Happy Eyeballs v2, RFC 8305 | Past round-trip time, past use | Sort order; history flushed on network change | No | Races them, 250 ms apart | First to connect wins |
| MPTCP (Linux) | Queued bytes, pacing rate, progress | Weighted average of pacing rate | Marks a path stale after 4 intervals without progress | Backup paths kept open | Backup flag; stale threshold |
| QUIC, RFC 9000 / 10069 | Challenge and response; per-path round-trip time | Moving average; reset on a new address | Validation times out at 3 probe timeouts | Optional; multipath RFC does not recommend keep-alives | Falls back to the last validated address |
| WireGuard | Last authenticated packet | None: the latest source wins | Never; gives up handshaking after about 90 s | No | None |
| Tailscale | Ping round-trip time, address type, packet size | Points from the latest ping; trust lasts 6.5 s | Runtime-found ones after 45 s without a ping | Every minute, unless latency is 5 ms or less | Gain of about 1% or less is ignored |
| libp2p | Address type; UDP and IPv6 success counts | Fixed delays; time limits per address | By time limit: 2 min to 1 h | Every Nth request when a class is blocked | First to connect wins |
| Bitcoin `addrman` | Last success, last try, failures since success | Chance falls by 0.66 per failure, to 8 | 3 failures with no success ever; 10 over a week | Random choice between tried and new | Tests the old entry before evicting it |
| Kademlia, BitTorrent DHT | Did it answer; how recently | Ordered by last seen | Fails to answer (DHT: several in a row) | Pings the oldest when full | Live nodes are never displaced |
| Gossipsub v1.1 | Deliveries, failures, time | Weighted counters with decay | Below a threshold | Grafts new peers if the median is low | Score kept after disconnect |
| ETX, WMEWMA (academic) | Delivery ratio both ways | Ratio over a window, then a moving average | Not addressed | Fixed-rate probes | Stable tuning |
| **Recommended here** | Session made, acknowledgement ratio, counted failures | Window, then a moving average; reset on network change | LAN: 3 counted failures. WAN: only when replaced | New ones at once; others when the underlay has no session | Score never moves a live session |

## What our layer already has

Paths are relative to `networking/`. **GN** is `lib/src/grassroots_network.dart`, **MT** is `core/lib/src/protocol/message_transport.dart`, **UDP** is `core/lib/src/transport/udp_transport_service.dart`, **HL** is `core/lib/src/headless/headless_grassroots_network.dart`.

### Signals available

| Signal | Where | Kept per address? |
|---|---|---|
| LAN handshake answered or not, per address reached | GN:2623-2690 | Yes, as a count; memory only |
| Handshake completed | GN:3736-3757; wait of 5 s, `core/lib/src/session/noise_session_manager.dart:163` | No |
| Fragment acknowledged, and on which session | GN:4540-4544; MT:138 | No |
| Transmissions per fragment | MT:227, field at MT:370 | No; discarded with the fragment |
| A message ran out of attempts | MT:210-217; GN:526-530; HL:329-333 | No |
| Last authenticated packet, per underlay | `core/lib/src/store/peers_state.dart:184-192` | No; per session |
| Silence for two heartbeats | GN:5791-5832; HL:1283-1294 | No |
| Address of a live session | GN:1095-1103; HL:574-586 | It is the address |
| Bluetooth signal strength | `lib/src/transport/ble_transport_service.dart:925-945`; absent for some links, 769-772 | Not an address |

`protocol_handler.dart` itself has no delivery signal: it encodes ANNOUNCE and signs. Acknowledgement and retransmission are in `message_transport.dart`.

### What is missing

- **No round-trip time or loss is measured.** An in-flight fragment holds an index, an attempt count and a timer, but no send time (MT:366-372).
- **Round-trip time would be hard to read.** The last fragment is acknowledged only after the receiver has saved the message (`protocol_handler.dart:67-77`). A one-fragment message therefore measures the disk as well as the path.
- **`lastDirectReachAt` is not evidence of reaching anyone.** An outbound path reports "connected" as soon as it is associated, before any reply (UDP:425-441), and that event sets the field (GN:5120-5133). I found no reader that makes a decision with it.

### How addresses are handled now

- **Storage.** The dial book holds one `ip:port` or null per peer (`core/lib/src/store/known_peers_state.dart:22`), with no time, source or score. LAN candidates sit in a separate in-memory cache (GN:2527).
- **WAN update.** `_putPeerAddress` overwrites the address (GN:1153-1169). The layer overwrites it again with what it observes, on session start and on each authenticated packet (GN:1117-1140, called at 3748 and 4576; HL:602-618). So an address GLP supplies during a live session is lost at the next packet.
- **LAN dialling.** The handshake goes to every cached address at once and the first answer wins (GN:4186-4209). This is already a race, so a score adds nothing to LAN dial order.
- **LAN dropping.** Three handshakes in a row unanswered, counted only if the peer answered somewhere (GN:2587, 2656-2690). Entries also expire after two 15-minute slots (GN:2542-2545; `core/lib/src/models/identity.dart:82`).
- **What clears a LAN failure.** Any framed datagram from the address, before it is authenticated (UDP:684-686; GN:5014). Another device now holding that address and port could keep a dead entry alive.
- **Redialling.** Each 10 s heartbeat dials every known peer that has no session on its address's underlay (GN:5293-5318, 5368-5372; HL:1303-1311). An unanswered handshake is sent four times in 5 s (GN:593-600).
- **Sending.** PAN, then LAN, then WAN; the next is tried only after the previous refuses or runs out of attempts (GN:3210-3268).
- **Peer changes address mid-session.** A datagram from an unknown source is discarded unless it is an ANNOUNCE or a handshake (UDP:687-697). There is no WireGuard-style roaming: the peer must handshake again.

### Two costs that matter more than the score

1. **A dead LAN path can hold a message for up to about 30 s while the WAN works.** The IP schedule waits 0.4, 0.8, 1.6, 3.2, 6, 6, 6 and 6 s (MT:31-34, 282-289), a sum of 30.0 s. The two-heartbeat silence check may end the session somewhat sooner. Bluetooth waits 2, 4 and 6 s, 12 s in all (MT:43-54). This is from reading the code, not from a phone.
2. **Unreachable friends keep the radio busy.** Four datagrams per 10 s each means 50 unreachable friends cost about 20 datagrams per second. A 2012 study measured an LTE radio staying in its high-power state for 11.576 s after a transfer ([Huang et al.](https://www.cs.columbia.edu/~lierranli/coms6998-7Spring2014/papers/rrclte_mobisys2012.pdf)). If that still holds, a 10 s heartbeat never lets it sleep. Current networks: UNVERIFIED.

Neither is fixed by scoring. Both are listed as questions below.

## The design in detail

### Stored per address

| Field | Meaning |
|---|---|
| `address`, `underlay` | `ip:port`, and LAN or WAN |
| `source` | GLP, observed on a session, or DNS-SD |
| `network` | LAN only: the network fingerprint it was learned on |
| `lastAnsweredAt` | Last packet from it that authenticated under the peer's key; empty if never |
| `misses` | Counted failures in a row; any authenticated packet sets it to 0 |
| `score` | 0 to 100, starting at 50 |
| `sent`, `acked` | The open delivery window |

Limits: four LAN addresses per peer; one recorded WAN address plus at most one newer address on trial. PAN needs no record, since Bluetooth finds the peer by its advertisement.

### Score update

`score += 0.4 * (sample - score)`

| Event | Sample |
|---|---|
| A session completes at the address | 100 |
| A window of 30 transmissions closes | `100 * acked / sent` |
| A counted failure | 0, and `misses += 1` |

- **Counted failure.** A dial at this address went unanswered, or its session went silent or ran out of attempts, *and* during that time the peer was heard on another address or underlay. This extends the rule the LAN code already has.
- **Window.** Count every transmission, retransmissions included. The ratio then approximates delivery in both directions together, which is what ETX measures. When a session ends, use a partial window only if it has at least 10 transmissions. Leave out transmissions made after the peer's last packet, unless the peer was heard elsewhere.
- **Attribution.** Record the address at the moment of sending.
- **Authentication.** Only packets that authenticate raise a score or clear `misses`.
- **No drift with time.** Silence is not evidence. Recency is held separately in `lastAnsweredAt`.
- **Network change.** When our own network changes, reset scores, windows and misses, and keep the addresses. RFC 8305 and QUIC both do this.

Worked arithmetic: a new address that connects goes 50, 70; after two clean windows 82, 89. From 89, three counted failures give 54, 32, 19. At a true delivery rate of 80%, one 30-transmission window has a standard deviation of about 7 points and the score about 4 (assuming independent losses).

The window of 30 and the weight 0.4 come from Woo et al.'s stable setting (window 30, history weight 0.6), tuned on sensor radios. They are not validated for phones.

### Choosing an address to dial

- **A new address** is dialled at once, whatever sessions stand. If a session is live, the handshake runs beside it and replaces it only on completing. A form of this exists for Bluetooth (`besideSession`, GN:4074-4087); for IP it needs work, because today a changed address drops the standing path first (GN:4376-4387).
- **LAN with no session:** dial all cached addresses that lie on the current network, at once, as now.
- **WAN with no session:** dial the recorded address, and the one on trial if there is one.
- **More than four LAN addresses:** discard the lowest score, then the oldest answer. Never discard the address of a live session or one not yet dialled.

### Choosing an address to send on

The live session's address, on the first live underlay in the order PAN, LAN, WAN. The score is not consulted.

Optional addition, which I think would help users more than the score: call a session *suspect* when three transmissions of a fragment go unanswered (2.8 s over IP) and nothing has been heard from the peer on it since the first. New messages then use the next underlay; one authenticated packet clears the mark. MPTCP does the same with stale paths. The preference order is unchanged, but the paper's text on choosing a session would need a sentence.

### Dropping and replacing

- **LAN:** drop at three counted failures in a row, or on `removeKnownPeer`. Keep the present 30-minute expiry for DNS-SD entries.
- **WAN:** a newer address replaces the recorded one when it answers, or at once if the recorded one has never answered. Until then both are kept and both are dialled. A still newer address takes the place of the one on trial. If the one on trial has three counted failures, discard it and report it `unanswered`.
- **Why the recorded WAN address differs:** behind a NAT, a correct address goes unanswered until both sides punch. Deleting it would lose an address that could still work. Its cost is continued redialling.

### Restart

Keep the WAN address, `source` and `lastAnsweredAt`. Start the score at 50 and `misses` at 0. Do not keep LAN addresses: DNS-SD finds them again and GLP can supply friends' ones again.

This changes the stored format. The headless loader refuses any other form (`core/lib/src/headless/known_peers_persistence.dart:58-90`). The Flutter loader logs the error and starts with no known peers (`lib/src/store/persistence_service.dart:40-51`), so GLP must declare its peers again after the upgrade.

### Callback to GLP

`onPeerAddress(pk, underlay, address, status)`, where `status` is one of:

- **`answered`**: a session completed at an address that GLP did not supply, or that was last reported `unanswered`.
- **`unanswered`**: the third counted failure in a row. On the LAN the address has been dropped; on the WAN the recorded one is kept (one on trial is discarded), and GLP may fetch a fresh one or arrange a punch. A peer heard nowhere never causes this event, because its failures are not counted; GLP already sees that peer as unreachable.

It fires once per change, never per packet. `observedPeerAddress` remains the query. I would leave the score out: it changes constantly, and the choice of path is the layer's. At the seam this fits a stream like `public_address(Events)`; the name and form belong to the GLP paper.

One caution for GLP: the WAN address one peer observes may not work for a third party, because some NATs assign a different port per destination ([RFC 4787](https://www.rfc-editor.org/rfc/rfc4787.html), section 4.1).

### Friends sending their own LAN address

It fits as one more source, under the same cap and failure rule. Three points need settling:

- **The layer hides local addresses on purpose.** GLP is given the network fingerprint, "never the addresses" (GN:5949-5953). A friend cannot send its LAN address until the layer offers it.
- **Private addresses repeat.** `192.168.1.5` exists in many homes, so send the network fingerprint with it and dial only on a match. The fingerprint is a hash of address prefixes (GNA Implementation Notes), so two homes on the same prefix still match. A wrong dial then fails the handshake: wasted packets, not a wrong peer.
- **A friend could name a victim's address.** The cap of four and handshake-only dialling limit the traffic. QUIC limits data to unvalidated addresses for the same reason.

## Alternatives

| Option | Gains | Costs |
|---|---|---|
| **A. No score**: `lastAnsweredAt` and `misses` only | Smallest change; covers dialling, dropping and the callback | Does not meet decision 45's (GNA `docs/decisions.md:81`) "delivers well"; blind to a lossy address that still answers |
| **B. Recommended**: A plus the score | Meets decision 45; no extra packets | A window and one more number per address; may rarely change a decision |
| **C. Tailscale style**: ping all addresses, choose by latency | Finds better paths quickly | Pings every 3 s while active; round-trip time matters little for messages; battery |
| **D. Bandit or learned choice** | Adapts to complex conditions | Needs far more traffic than a few messages an hour; hard to specify and test |
| **E. Score across underlays** | Could avoid a poor LAN | Contradicts the decided order PAN, LAN, WAN |

Building A first and B second loses nothing: B only adds fields.

## What to measure on phones

Log per address: dials, answers, sent, acked, first-attempt acknowledgement delay, misses, score, and each decision with what option A would have done.

| Question | Test | Decides |
|---|---|---|
| Does the score ever change a decision? | Compare A and B over a week of normal use | Whether to keep the score |
| Do sleeping phones cause false drops? | Lock one phone for 30 min on LAN, WAN and Bluetooth; repeat 20 times | The counted-failure rule; target zero drops |
| How fast is a left address dropped? | Rebind the port; switch Wi-Fi networks | The limit of three |
| How long does a message wait on a dead LAN? | Turn off Wi-Fi on one phone mid-conversation with the WAN live | The suspect rule |
| Is 0.4 s too short on cellular? | First-attempt acknowledgement delay, excluding last fragments | Whether slow is mistaken for lossy |
| Do windows fill? | Transmissions per session | Window of 30, minimum of 10 |
| Battery cost | 8 h idle with 0, 10 and 50 unreachable friends, on cellular | The redial question |

Vary network, loss rate and phone state independently, and report runs that failed to complete.

## Survey details

**ICE.** Priority is `2^24 * type + 2^8 * local + (256 - component)`, with recommended types host 126, peer-reflexive 110, server-reflexive 100, relayed 0 ([RFC 8445](https://www.rfc-editor.org/rfc/rfc8445.html), 5.1.2). The controlling side nominates one working pair and must not nominate another for that component (8.1.1). Check timeouts are at least 500 ms (14.3). Consent is refreshed about every 5 s, randomised to 4-6 s, and expires at 30 s ([RFC 7675](https://www.rfc-editor.org/rfc/rfc7675.html), 5.1). *For us:* rank by type, test before use, keep what works.

**Happy Eyeballs v2.** Prefer lower past round-trip time, then previously used addresses. History must not cross network interfaces and should be flushed on a network change ([RFC 8305](https://www.rfc-editor.org/rfc/rfc8305.html), section 4). Attempts start 250 ms apart by default (section 5). It covers only connection setup, and can hide a broken network (section 9). *For us:* the flush rule.

**MPTCP.** A backup path is used only when no regular one is usable ([RFC 8684](https://www.rfc-editor.org/rfc/rfc8684.html), 3.3.8). Linux picks the path expected to empty its queue first ([`protocol.c`](https://github.com/torvalds/linux/blob/73726e7bf8e67ff0c71e4034a23d16afb6412304/net/mptcp/protocol.c), `mptcp_subflow_get_send`). After `stale_loss_cnt` intervals, 4 by default, with data pending and no traffic, the scheduler ignores the path ([sysctl documentation](https://docs.kernel.org/networking/mptcp-sysctl.html)). *For us:* the suspect rule.

**QUIC.** Either side can validate a path by challenge and response; three probe timeouts are recommended before giving up ([RFC 9000](https://www.rfc-editor.org/rfc/rfc9000.html), 8.2.4). If a new address fails validation, it must revert to the last validated one (9.3.2). Round-trip and congestion state reset on a new address, except that a port-only change may keep them (9.4). Smoothed round-trip time is a moving average ([RFC 9002](https://www.rfc-editor.org/rfc/rfc9002.html), 5.3). Multipath QUIC became [RFC 10069](https://www.rfc-editor.org/rfc/rfc10069.html) in November 2026; it leaves scheduling open and does not recommend keep-alives (5.5, 5.9). *For us:* try the new address beside the old one.

**WireGuard.** The endpoint is the source of the latest correctly authenticated packet ([paper](https://www.wireguard.com/papers/wireguard.pdf), 2.1; [`receive.c`](https://git.kernel.org/pub/scm/linux/kernel/git/torvalds/linux.git/tree/drivers/net/wireguard/receive.c), `wg_packet_consume_data_done`). Handshakes retry every 5 s for about 90 s ([`messages.h`](https://git.kernel.org/pub/scm/linux/kernel/git/torvalds/linux.git/tree/drivers/net/wireguard/messages.h)). It has one endpoint and no quality measure. *For us:* trust only authenticated packets.

**Tailscale.** The closest existing "points" design. Points are the percentage by which an address is faster, plus 50 for loopback, 30 for link-local, 20 for private and 10 for IPv6 ([`endpoint.go`](https://github.com/tailscale/tailscale/blob/394ec1fbbd53927d0d26708dca19682cf6e47d32/wgengine/magicsock/endpoint.go), `betterAddr`). The best address is pinged every 3 s and trusted for 6.5 s after a reply. When trust lapses it sends over the relay as well. Activity stops 45 s after the last send ([`magicsock.go`](https://github.com/tailscale/tailscale/blob/main/wgengine/magicsock/magicsock.go), constants). Loss is not part of the points. *For us:* it depends on an always-available relay, which we do not have.

**libp2p.** Dials are ranked by address type with fixed delays: 250 ms public, 30 ms private, 500 ms for relays ([`dial_ranker.go`](https://github.com/libp2p/go-libp2p/blob/e16f35e99a919aaa04ef5ca60811c2ddd59f3e25/p2p/net/swarm/dial_ranker.go)). Failed addresses back off from 5 s up to 5 min ([`swarm_dial.go`](https://github.com/libp2p/go-libp2p/blob/master/p2p/net/swarm/swarm_dial.go)), which decision 49 rules out for us. Address lifetimes are 2 min, 15 min or 1 h ([`peerstore.go`](https://github.com/libp2p/go-libp2p/blob/master/core/peerstore/peerstore.go)). AutoNAT v2 asks a server to dial one address back and guards against amplification ([spec](https://github.com/libp2p/specs/blob/master/autonat/autonat-v2.md)). The project reported over 60% fewer cancelled dials, as a preliminary figure ([v0.29 announcement](https://discuss.libp2p.io/t/go-libp2p-v0-29-0-released/1992)).

**Bitcoin `addrman`.** Success sets the failure count to 0. Selection chance is multiplied by 0.66 per failure, up to 8, and by 0.01 if tried in the last 10 min. An address is "terrible" after 3 failures with no success ever, or 10 failures with no success for 7 days, or 30 days unseen, but never within a minute of a try ([`addrman.cpp`](https://github.com/bitcoin/bitcoin/blob/fa20a5c7059c0d1cfd84a24e101d399f57771092/src/addrman.cpp), `IsTerrible`, `GetChance`; [`addrman.h`](https://github.com/bitcoin/bitcoin/blob/master/src/addrman.h)). A failure counts only if some other connection succeeded since the last counted one (`Attempt_`), so its own outage is not blamed on addresses. An old entry is tested before a new one displaces it. *For us:* both of those last two rules.

**Kademlia and the BitTorrent DHT.** A full bucket pings its least recently seen node and keeps it if it answers; live nodes are never removed. The authors base this on Gnutella traces in which longer uptime predicted staying online ([paper](https://homes.cs.aau.dk/~bnielsen/DSE04/papers/kademlia.pdf)). In the DHT a node is good for 15 min after activity, then questionable, and bad after several unanswered queries in a row ([BEP 5](https://www.bittorrent.org/beps/bep_0005.html)). These score peers rather than addresses.

**Gossipsub v1.1.** Weighted counters multiplied by a decay factor at each interval, with thresholds for each consequence ([spec](https://github.com/libp2p/specs/blob/master/pubsub/gossipsub/gossipsub-v1.1.md)). It is the nearest to literally gaining and losing points, and shows the cost: many weights to tune.

**ETX.** `1 / (forward ratio * reverse ratio)`, measured with one probe per second over 10 s. It improved long multi-hop routes, often by a factor of two or more, on a 29-node 802.11b testbed ([De Couto et al.](https://pdos.csail.mit.edu/papers/grid:mobicom03/paper.pdf)). Our paths are single logical hops, so expect less.

**Moving averages.** Woo, Tong and Culler found a windowed mean fed into a moving average best overall among simple estimators; it is weakest near 50% delivery ([SenSys 2003](https://www.comp.nus.edu.sg/~bleong/geographic/related/woo03taming.pdf)). Their [technical report](https://www2.eecs.berkeley.edu/Pubs/TechRpts/2003/CSD-03-1270.pdf) found switching between a fast and a slow average no better. For round-trip time, RFC 6298 uses weights of 1/8 and 1/4 and forbids samples from retransmitted segments ([RFC 6298](https://www.rfc-editor.org/rfc/rfc6298.html), sections 2 and 3). We would need the same rule.

**Bandits and learning.** A contextual-bandit choice of MPTCP's first path improved on its baselines in ns-3 simulation with a Wi-Fi/LTE dataset ([Alzadjali et al.](https://par.nsf.gov/servlets/purl/10196720)). FALCON reports up to 19.3% (static) and 23.6% (mobile) over the best earlier scheduler, in trace-driven emulation ([Wu et al.](https://arxiv.org/pdf/2201.08969)). Both target sustained transfers, not occasional messages.

## Open questions for Dan

1. May the layer hold two WAN addresses briefly, the recorded one and a newer one on trial? This softens "one address per underlay" and the paper's "the latest replaces the earlier".
2. Is it right never to delete a silent WAN address, only to report it and replace it?
3. Should the suspect rule be added, so a message does not wait up to 30 s on a dead LAN?
4. Should the score reach GLP at all? I recommend not.
5. Should LAN addresses be reported to GLP? In the replies on [issue 291](https://github.com/udi-shapiro/Grassroots-Audit/issues/291), GSA and GLP want `peer_address/2` to report the WAN address only.
6. For friends' LAN addresses, may the layer give GLP its own LAN address, which it now withholds?
7. Should the paper limit redialling of long-unreachable peers? Decision 49 (GNA `docs/decisions.md`, branch `origin/webrtc-resignal`; not yet on `main`) allows a backoff only if the paper states one.

## Not verified

- Nothing here was run on a phone. The 30 s wait and the redial traffic are computed from the code.
- The recommended constants are untested on phone networks.
- LTE figures date from 2012 and one study. I found no current measurement.
- I did not find published measurements of how well Tailscale's points, Bitcoin's thresholds or WireGuard's roaming perform.
- Peekaboo (a bandit scheduler for multipath QUIC) and Kim and Noble's "Mobile Network Estimation" were seen only in search results, because the papers could not be downloaded.
- Source files were read as they stood on 2026-12-23. Links to `main` or `master` will drift.
- I did not check whether iOS or Android delays the 10 s heartbeat in the background, which would affect every silence-based signal.
