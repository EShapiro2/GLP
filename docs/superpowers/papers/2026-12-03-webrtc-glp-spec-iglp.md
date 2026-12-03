# `peer_address/2`'s `webrtc` and `punch_webrtc/3`: proposed text for GLP-Spec, IGLP and the Rendezvous contract

2026-12-03.  Status: proposed to Udi; not merged into any paper.  Written by Dan with Claude.

This is the text proposed for the two papers that are not in a repository here, GLP-Spec (the GLP paper) and IGLP (the implementation paper), and for the Match of the contract Rendezvous (`programs/examples/rendezvous/Rendezvous.txt`, Udi's, which this file does not edit).  It is written as specification: the code of plan 3 (`docs/superpowers/plans/2026-12-03-webrtc-3-glp-seam.md`, Tasks 2 to 6) implements exactly what it says, and a reviewer checks that code against it.  Where this file and the code disagree, the text is amended first and the code follows.

It rests on two sources, cited at each statement:

- **GNA**, the GLP Networking API, EShapiro2/GLP-Networking-API, branch `webrtc-browsers` (commits `2935c5d`, `546f7fd` and `e8b6671`, not yet pushed): Section 4.2 "WAN in a Browser" (`sections/ip.tex`, `\label{sec:ip-browser}`), Section 4.3 "Connectivity and Address" and its table of the `wan` sub-object's functions (`sections/ip.tex`), Section 5 "The Seam" (`sections/system-predicates.tex`), Section 6 "Rendezvous Server", paragraphs "The rendezvous agent", "Reconnection" and "Invitation links" (`sections/rendezvous.tex`).
- **The design**, `docs/superpowers/specs/2026-12-02-webrtc-transport-design.md` in this repository: §1 "The match, in GLP", §2 "The seam predicate", §3 "The rendezvous server", §6 "Papers", and its "Decided" and "Left to the builder".

## Terms

- **The layer**: the networking layer GNA specifies, which the runtime reaches through one interface (IGLP, Implementation Notes, "One interface").
- **Seam predicate**: a system predicate realized over a layer function (GNA Section 5); its clauses are IGLP's (Definition "Seam Predicates"), its signature GLP-Spec's (appendix-guards, "Networking seam").
- **The root**: the module `programs/self.glp`, the outermost scope, whose procedures every program can call; the clauses of the seam predicates are the root's.
- **Card**: what one side of a WebRTC connection gives the other once: its candidates, its ICE credentials and the fingerprint of its DTLS certificate, a string the layer cuts from its own WebRTC offer (GNA Section 4.2).  A card is good only as long as the NAT mappings behind its candidates last, about half a minute to two minutes (GNA Section 4.2).
- **`webRtcCard(pk) → Card`**: the layer function that starts a WebRTC connection toward a known peer and returns this side's card; it fails where `pk` is not a known peer (GNA Section 4.3, row "Card").
- **`punchWebRtc(pk, card)`**: the layer function that completes, from the peer's card, the connection `webRtcCard` started; called only once this side's card toward the peer is made (GNA Section 4.3, row "Punch by card").
- **`observedPeerAddress(pk) → Address | webrtc | null`**: the layer function behind `peer_address/2` (GNA Section 4.3, row "Observed address").
- **Rendezvous agent**: the GLP program on a rendezvous server that matches two parties and answers each (GNA Section 6, "The rendezvous agent").
- **Mine, Theirs**: in `punch_webrtc(Key, Theirs, Mine)` and in the answer `card(Key, Theirs, Mine)`, Mine is the variable a party assigns its own card to, and Theirs the other party's Mine (GNA Section 6, "Reconnection").
- **Sends**: the messages to other agents that a cycle of the agent makes, among them the global send that carries an assignment to an agent reading the variable (IGLP, Implementation Notes, "Event-driven execution").

## 1. GLP-Spec, appendix-guards, "Networking seam"

### 1.1 The type `PeerAddress`

Replace `PeerAddress ::= address(String) ; none.` by:

```
PeerAddress ::= address(String) ; webrtc ; none.
```

with the text: "What `peer_address/2` assigns: `address(S)`, S the address at which the networking layer observes the peer; `webrtc` where the layer's session with the peer runs over the rendezvous server's WebSocket, a browser's, at which the layer observes no address; or `none` where it observes neither.  The caller discriminates by matching."

Rests on: GNA Section 4.3, row "Observed address" ("`webrtc` where the peer's session with the layer runs over a browser's WebSocket ... behind `peer_address/2`, which reports `address(S)`, `webrtc` or `none`"); GNA Section 4.2 ("the rendezvous server observes it over the WebSocket at no address it reports"); design §1 ("`peer_address/2` also answers `webrtc` for a party whose session with this server runs over the browser connection of Section 3, the server having no UDP address for it"); design §6 ("`peer_address/2`'s `webrtc` answer").

`webrtc` is reported only by a layer that holds a browser's session over a WebSocket, which is the rendezvous server's layer, a browser's WebSocket going only to its rendezvous servers (GNA Section 4.2: "The WebSocket carries the browser's own session with the server and nothing else"; design §3, "A browser connection"); a smartphone's layer never reports it.  The stream of `declare(public_address(S))`, typed `Stream(PeerAddress)`, never carries `webrtc`: it carries the agent's own public address, and a browser's layer reports none (GNA Section 4.2: "`getPublicAddress` reports none").

### 1.2 The row of `peer_address/2`

Its signature is unchanged, `peer_address(Key?, PeerAddress)`.  Its description: "assign A `address(S)`, S the address at which the layer observes peer P, `webrtc` where the layer's session with P runs over a browser's WebSocket, or `none` where it observes neither."

### 1.3 A new row: `punch_webrtc/3`

Signature: `punch_webrtc(Key?, String?, String)`; the declaration is

```
procedure punch_webrtc(Key?, String?, String).
```

Description: "`punch_webrtc(Key, Theirs, Mine)`: make this side's card towards the peer Key, which the program has declared a peer, and assign Mine to it once the layer gives it; once Mine is assigned and Theirs, the peer's card, is bound, complete the connection from Theirs.  Mine is assigned without waiting for Theirs."

Rests on: GNA Section 4.3, rows "Card" ("toward the peer, a known peer ... fails where `pk` is not a known peer, so GLP declares the peer before it asks for the card; behind `punch_webrtc/3`, which binds its last argument to the card") and "Punch by card" ("behind `punch_webrtc/3`, once its last argument is bound to this side's card and its second to the peer's, in either order"); design §2 ("the layer makes a WebRTC peer connection towards Key, binds Mine to its card, and when Theirs is bound, completes the connection"); design §6 ("`punch_webrtc/3`").

Why Mine does not wait for Theirs: at a match the rendezvous agent gives each party the other's Mine as its Theirs (Section 4 below), so if either party's Mine waited for its Theirs, each would wait for the other and neither card would be made.

### 1.4 The catalogue

The networking seam has six predicates: `peer_address/2`, `peer_app/2`, `punch_udp/1`, `punch_webrtc/3`, `declare/1` and `remove/1`, and among the abilities they give, "WebRTC connection by card" follows "UDP hole punching" (GNA Section 5, which already says six; the in-repo comments that said five follow the papers and now say six: in `programs/self.glp` the block "NETWORKING SEAM", lines 1128-1132 at commit `c613ed191`, and in `glp_runtime/lib/runtime/body_kernels.dart` the block "NETWORKING SEAM KERNELS", lines 1400-1404 at `c613ed191`).
<!-- Replaced 2026-12-03: (GNA Section 5, which already says six; the in-repo comments that say five, `programs/self.glp:1126-1128` and `glp_runtime/lib/runtime/body_kernels.dart:1390-1394`, follow the papers). -->

## 2. IGLP, Definition "Seam Predicates"

### 2.1 The clauses

The root's clauses of `punch_webrtc/3`, with the declarations of its two kernels, are:

```
procedure '_webrtc_card'(Key?, String).
procedure '_punch_webrtc'(Key?, String?).

%% punch_webrtc/3 - make this side's card towards Key and bind Mine to it; once Mine is bound and Theirs, the other side's card, is bound, complete the connection from it.
procedure punch_webrtc(Key?, String?, String).
punch_webrtc(K, T, M?) :- ground(K?) | '_webrtc_card'(K?, M1), webrtc_made(K?, T?, M1?, M).

procedure webrtc_made(Key?, String?, String?, String).
webrtc_made(K, T, M1, M1?) :- ground(M1?) | webrtc_theirs(K?, T?).

procedure webrtc_theirs(Key?, String?).
webrtc_theirs(K, T) :- ground(T?) | '_punch_webrtc'(K?, T?).
```

`'_webrtc_card'` assigns M1 the card; `webrtc_made/4` waits for M1 to be ground, assigns Mine to it, and only then waits, in `webrtc_theirs/2`, for Theirs to be ground before handing it to the layer.  So the layer is asked to complete a connection only after it has made this side's card, whichever of Mine and Theirs is bound first, as GNA's row "Punch by card" requires; and Mine is assigned as soon as the card is made, whatever Theirs is.  `webrtc_made/4` and `webrtc_theirs/2` are the root's private helpers, as the root's other helpers are.

Rests on: design §2; GNA Section 4.3, rows "Card" and "Punch by card".

### 2.2 The kernel `'_webrtc_card'(Key?, M1)`, behind `webRtcCard`

The kernel assigns M1, its second argument, the card; `webrtc_made/4` then assigns Mine to M1 (2.1).

- Key is the peer's name, which over a real network is its public key, presented as 64 hexadecimal characters (IGLP, Remark "Agent Names").  A Key that is not a ground string is a violated precondition, and so an abort; with a layer bound, a Key that is not a 64-character hexadecimal key is an abort too, as for `'_peer_address'`.
- With a layer bound, the kernel calls the layer's `webRtcCard(Key)` and returns at once, M1 unassigned.  When the layer gives the card, its arrival is an event of the agent (IGLP, Implementation Notes, "Event-driven execution"), as a place event is: one cycle, which assigns M1 the card, reduces, so that `webrtc_made/4` assigns Mine, and hands to the layer the Sends the assignments make, among them the global send of Mine to the party that reads it through the rendezvous agent's answer.  We propose adding "a card the layer makes" to the events that note lists.
- **Abort or refusal.**  A call to `webRtcCard` that throws when it is made, before it returns, is a violated precondition and so an abort; a realization throws so only with `UnsupportedError`, for a function it does not provide, as for every seam predicate (`glp_runtime/lib/runtime/body_kernels.dart`, block "NETWORKING SEAM KERNELS", line 1406 at `c613ed191`<!-- Replaced 2026-12-03: `glp_runtime/lib/runtime/body_kernels.dart:1396` -->: "A realization that does not provide the function throws UnsupportedError, which is a violated precondition and so an abort").  A failure the layer reports afterwards, in place of the card, is a refusal, whatever its kind, `UnsupportedError` included.
- **A card the layer refuses.**  The layer refuses a Key that is not a known peer (GNA Section 4.3, row "Card": "fails where `pk` is not a known peer"), and fails where its platform's WebRTC fails.  On a refusal M1 and Mine are not assigned, nothing aborts, and the agent goes on; the goal `webrtc_made/4`, waiting for M1, stays suspended for good.  The other party's card, made at its own layer and waiting for this side's, ends at its layer's limit, and its connection with it, as a punch that opens no path (design, "Left to the builder": "What the layer does on a card that never comes: a time limit, then the connection fails as a punch does").

Rests on: design §2; GNA Section 4.3, row "Card".

### 2.3 The kernel `'_punch_webrtc'(Key?, Theirs?)`, behind `punchWebRtc`

- Key as in 2.2; a Theirs that is not a ground string is an abort.
- With a layer bound, the kernel hands Theirs to the layer's `punchWebRtc(Key, Theirs)` and returns at once, assigning nothing, as `punch_udp/1` does.
- **Abort or refusal**, as in 2.2: a call that throws when it is made, which a realization does only with `UnsupportedError` for a function it does not provide, is an abort; a failure the layer reports afterwards (the card is not a card, no card of this side's waits, the platform's WebRTC fails) assigns nothing and aborts nothing.

Rests on: design §2 ("when Theirs is bound, completes the connection"; "It is `punch_udp/1`'s counterpart"); GNA Section 4.3, row "Punch by card".

## 3. IGLP, Implementation Notes

### 3.1 "One interface"

Where no layer is bound at all, the seam predicates stand in for a layer that observes nothing and does nothing.  The present text, "peer_address assigns none, ... and the other seam predicates return having done nothing", already covers `punch_webrtc/3`; we propose naming it, since it has an output: "`punch_webrtc/3` returns having done nothing and assigns nothing, Mine left unassigned, as no card is made."  `'_webrtc_card'` returns without assigning M1, so the goal `webrtc_made/4`, waiting for M1, stays suspended for good, and `'_punch_webrtc'` is never reached; `punch_udp/1`, which waits for nothing, leaves no such goal behind.  `peer_address/2` still assigns `none` there, never `webrtc`.

Rests on: the note as quoted in `glp_runtime/lib/runtime/body_kernels.dart`, block "NETWORKING SEAM KERNELS", line 1408 at `c613ed191`<!-- Replaced 2026-12-03: the note as quoted at `glp_runtime/lib/runtime/body_kernels.dart:1398` -->; design §2 (`punch_webrtc/3` is "`punch_udp/1`'s counterpart", which returns having done nothing where no layer is bound).

### 3.2 "Simulation realisation"

The simulation does not provide the WAN.  The note's list, "Not provided: the WAN underlay and the rendezvous server, so peer_address/2, punch_udp/1 and the effect of an address or a rendezvous declaration" (quoted at `glp_runtime/lib/multiagent/simulation_network.dart:657-659`), becomes "... so `peer_address/2`, `punch_udp/1`, `punch_webrtc/3` and the effect of an address or a rendezvous declaration".  In a simulation `webRtcCard` and `punchWebRtc` are not provided: each throws `UnsupportedError` when called, so `punch_webrtc/3` aborts (2.2), as `punch_udp/1` does.

Rests on: GNA Section 4.3 (`webRtcCard` and `punchWebRtc` are functions of the `wan` sub-object, the WAN the simulation does not provide); design §2 (the change reaches "`GlpNetwork` and `SimulationNetwork`").

### 3.3 "Persistence"

The store saves no outstanding call to the layer.  So where the agent is terminated between asking the layer for a card and the card's arrival, at restart M1 and Mine are unassigned and stay so: the layer that made the card is gone, and the card would be stale by then anyway (GNA Section 4.2: a card is good from about half a minute to two minutes).  The suspended goals that wait for the card stay suspended.  The other party's card ends at its layer's limit (2.2).  The next present, or the redemption of a new link, makes the match again, and with it two fresh cards (GNA Section 6, "Reconnection": "both cards are made at the match, fresh however long either party waited"); the link already redeemed is not redeemed again, its serial being marked used at the match "so that a link admits one first contact" (GNA Section 6, "Invitation links").

**A card swap that never completes.**  A swap of cards that never completes leaves state behind for good, with or without a restart, on the party that waits and on the rendezvous server.  It happens in two ways:

- this side's card is refused (2.2): the goal `webrtc_made/4`, waiting for M1, stays suspended for good;
- this side's card is made, but the other party's never comes, for instance because a browser's page left the front between the match and its card, which is routine, a browser being reachable "only while its page is in front" (GNA Section 4.2): the goal `webrtc_theirs/2`, waiting for Theirs, stays suspended for good.

A suspended goal is part of the agent's state, so the store saves it with the rest (IGLP, Implementation Notes, "Persistence": "the resolvent with its goal identities and suspension sets").  On the server, the rendezvous agent created CardA and CardB when it wrote them into the two answers, and madGLP keeps there, for each card, the entries that carry its value from the party that assigns it to the party that reads it (`glp_runtime/lib/multiagent/mad_context.dart`, its link tables).  A card never assigned keeps its entries for good; a card assigned and forwarded to a party that is gone is held there until that party acknowledges it, which it does not (`mad_context.dart`, `_pendingReaderValues`).  So every match whose swap does not complete adds a suspended goal at a party and entries at the server, without bound, on a long-running rendezvous server and on a smartphone with a friend in a browser.  This proposal does not bound it; the plans that follow (4 and 5) carry it as a known item.

Rests on: GNA Sections 4.2 and 6; design, Decided 6 ("Card freshness: the server asks at the match"), and design §1 ("Both cards are made at the match, so both are fresh, whichever party waited").

## 4. The rendezvous agent's answer at the match

This is GNA's (Section 6, "Reconnection" and "Invitation links"); it is restated here because the contract's Match (Section 5) and the Implementation pragmas rest on it.

At a match of A and B, the rendezvous agent reads each party's `PeerAddress` with `peer_address/2` and answers:

- where both are `address(S)`: to A `punch(B, AddrB)`, to B `punch(A, AddrA)`, as before;
- where neither is `none` and either is `webrtc`: to A `card(B, CardB?, CardA)`, to B `card(A, CardA?, CardB)`, CardA and CardB two fresh variables, each the Mine of one party and the Theirs of the other, written into the two answers cross-wired.  The agent does not wait for the cards nor read them: madGLP carries a variable in a message to another agent, so the swap is one answer to each party, and both cards are made at the match.  A party that is a smartphone makes a card too, since it is reached by WebRTC once the other is a browser (design §1, "My call");
- where either is `none`: refused (Reconnection) or rejected, the serial left unused (Invitation links), as before.

A party answered `card(K, Theirs, Mine)` declares K a peer where it has not already, and then calls `punch_webrtc(K, Theirs, Mine)`, the layer making a card only toward a known peer (GNA Section 4.3, row "Card").  The inviter declares the recipient; the recipient of a link declared the inviter before it redeemed; friends are known peers.  After a redemption the recipient's first message is a cold call, as after a punch (GNA Section 6, "Invitation links").

**The order of declaring and calling rests on the runtime, not on GLP.**  "Declares K a peer, and then calls `punch_webrtc`" is written as two goals of one clause body, `declare(peer(K?)), punch_webrtc(K?, T?, M)` (`programs/social/graph/core/links.glp`, `registered/2`; `programs/examples/rendezvous/rv_client.glp`, `handle_reply/1`).  GLP does not order the goals of a clause body: they run concurrently, and a goal written first has no claim to run first.  The order holds because the runtime reduces a body's goals in the order they are written, that is, it takes each goal one step, the replacement of the goal by the body of a clause, in that order.  It spawns them in that order (`glp_runtime/lib/compiler/codegen.dart`, "Every goal is spawned") onto a first-in, first-out queue of goals (`glp_runtime/lib/runtime/machine_state.dart`, `GoalQueue`); it runs a kernel, the Dart function behind a system predicate, when its goal is spawned (`glp_runtime/lib/engine_v2/interp.dart`, `_spawn`); and `declare/1` and `punch_webrtc/3` each reach their kernel in their first reduction (`programs/self.glp`, their clauses).  So `'_declare'` tells the layer of the peer before `'_webrtc_card'` asks it for the card.  The REPL checks pin the order: "RV client test8: the peer declared before punch_webrtc/3 is called", "SG links by card: the recipient declared a peer before punch_webrtc/3" and "SG links by card: the inviter declared a peer before punch_webrtc/3 on a redemption's cards" (`test/run_all_tests.sh`) each assert that the declaration comes before `punch_webrtc/3` in the trace.  Were the runtime to reduce the two in another order, the layer would refuse the card as toward a peer it does not know (2.2), the refusal would only be traced, and the two parties would never connect.

Rests on: GNA Section 6, "Reconnection" ("the rendezvous agent answers each with the key of the other and two cards in place of an address, `card(Key, Theirs, Mine)`") and "Invitation links" ("the inviter declares the recipient a peer and then calls `punch_webrtc(Key, Theirs, Mine)`"); design §1; design §2 ("declare the peer, then `punch_webrtc`"); design §6 ("the `card/3` reply").

## 5. The contract Rendezvous, clause 4, Match

The contract file is Udi's and is not edited here.  Proposed wording for clause 4's Match, in place of "Dave then gives each the address of the other":

> Match: Dave then gives each the address of the other, or, where either is in a browser, each the other's card.

Rests on: GNA Section 6, "Reconnection"; design §1; design §6.

**For Udi to decide, not proposed here.**  Two other places in the contract say "address" where a browser takes a card: clause 3, Use link ("Dave then gives Alice Bob's address and Bob Alice's"), and the Implementation pragma "Use link, Reconnection: ... a person given an address punches towards it by `punch_udp/1`".  GNA's "Invitation links" gives a browser a card on a redemption as on a reconnection, so if the Match changes, these two may change likewise.
