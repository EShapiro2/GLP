# `peer_address/2`'s `webrtc` and `punch_webrtc/3`: proposed text for GLP-Spec, IGLP and the Rendezvous contract

2026-12-03.  Status: proposed to Udi; not merged into any paper.  Written by Dan with Claude.

This is the text proposed for the two papers that are not in a repository here, GLP-Spec (the GLP paper) and IGLP (the implementation paper), and for the Match of the contract Rendezvous (`programs/examples/rendezvous/Rendezvous.txt`, Udi's, which this file does not edit).  It is written as specification: the code of plan 3 (`docs/superpowers/plans/2026-12-03-webrtc-3-glp-seam.md`, Tasks 2 to 6) implements exactly what it says, and a reviewer checks that code against it.  Where this file and the code disagree, the text is amended first and the code follows.

It rests on two sources, cited at each statement:

- **GNA**, the GLP Networking API, `/Users/dbachar/git/technion/GLP-Networking-API`, local branch `webrtc-browsers` (commits `2935c5d` and `546f7fd`): Section 4.2 "WAN in a Browser" (`sections/ip.tex`, `\label{sec:ip-browser}`), Section 4.3 "Connectivity and Address" and its table of the `wan` sub-object's functions (`sections/ip.tex`), Section 5 "The Seam" (`sections/system-predicates.tex`), Section 6 "Rendezvous Server", paragraphs "The rendezvous agent", "Reconnection" and "Invitation links" (`sections/rendezvous.tex`).
- **The design**, `docs/superpowers/specs/2026-12-02-webrtc-transport-design.md`: §1 "The match, in GLP", §2 "The seam predicate", §6 "Papers".

## Terms

- **The layer**: the networking layer GNA specifies, which the runtime reaches through one interface (IGLP, Implementation Notes, "One interface").
- **Seam predicate**: a system predicate realized over a layer function (GNA Section 5); its clauses are IGLP's (Definition "Seam Predicates"), its signature GLP-Spec's (appendix-guards, "Networking seam").
- **Card**: what one side of a WebRTC connection gives the other once: its candidates, its ICE credentials and the fingerprint of its DTLS certificate, a string the layer cuts from its own WebRTC offer (GNA Section 4.2).  A card is good only as long as the NAT mappings behind its candidates last, about half a minute to two minutes (GNA Section 4.2).
- **`webRtcCard(pk) → Card`**: the layer function that starts a WebRTC connection toward the peer and returns this side's card (GNA Section 4.3, row "Card").
- **`punchWebRtc(pk, card)`**: the layer function that completes, from the peer's card, the connection `webRtcCard` started; called only once this side's card toward the peer is made (GNA Section 4.3, row "Punch by card").
- **`observedPeerAddress(pk) → Address | webrtc | null`**: the layer function behind `peer_address/2` (GNA Section 4.3, row "Observed address").
- **Rendezvous agent**: the GLP program on a rendezvous server that matches two parties and answers each (GNA Section 6, "The rendezvous agent").
- **Mine, Theirs**: in `punch_webrtc(Key, Theirs, Mine)` and in the answer `card(Key, Theirs, Mine)`, Mine is the variable a party assigns its own card to, and Theirs the other party's Mine (GNA Section 6, "Reconnection").

## 1. GLP-Spec, appendix-guards, "Networking seam"

### 1.1 The type `PeerAddress`

Replace `PeerAddress ::= address(String) ; none.` by:

```
PeerAddress ::= address(String) ; webrtc ; none.
```

with the text: "What `peer_address/2` assigns: `address(S)`, S the address at which the networking layer observes the peer; `webrtc` where the layer's session with the peer runs over the rendezvous server's WebSocket, a browser's, at which the layer observes no address; or `none` where it observes neither.  The caller discriminates by matching."

Rests on: GNA Section 4.3, row "Observed address" ("`webrtc` where the peer's session with the layer runs over a browser's WebSocket ... behind `peer_address/2`, which reports `address(S)`, `webrtc` or `none`"); GNA Section 4.2 ("the rendezvous server observes it over the WebSocket at no address it reports"); design §1 ("`peer_address/2` also answers `webrtc` for a party whose session with this server runs over the browser connection of Section 3, the server having no UDP address for it").

`webrtc` is reported only by a layer that holds a browser's session over a WebSocket, which is the rendezvous server's layer (GNA Section 6, "A browser connection"); a smartphone's layer never reports it.  The stream of `declare(public_address(S))`, typed `Stream(PeerAddress)`, never carries `webrtc`: it carries the agent's own public address, and a browser's layer reports none (GNA Section 4.2: "`getPublicAddress` reports none").

### 1.2 The row of `peer_address/2`

Its signature is unchanged, `peer_address(Key?, PeerAddress)`.  Its description: "assign A `address(S)`, S the address at which the layer observes peer P, `webrtc` where the layer's session with P runs over a browser's WebSocket, or `none` where it observes neither."

### 1.3 A new row: `punch_webrtc/3`

Signature: `punch_webrtc(Key?, String?, String)`; the declaration is

```
procedure punch_webrtc(Key?, String?, String).
```

Description: "`punch_webrtc(Key, Theirs, Mine)`: make this side's card towards the peer Key and assign Mine to it once the layer gives it; once Mine is assigned and Theirs, the peer's card, is bound, complete the connection from Theirs.  Mine is assigned without waiting for Theirs."

Rests on: GNA Section 4.3, rows "Card" ("behind `punch_webrtc/3`, which binds its last argument to the card") and "Punch by card" ("behind `punch_webrtc/3`, once its last argument is bound to this side's card and its second to the peer's, in either order"); design §2 ("the layer makes a WebRTC peer connection towards Key, binds Mine to its card, and when Theirs is bound, completes the connection").

Why Mine does not wait for Theirs: at a match the rendezvous agent gives each party the other's Mine as its Theirs (Section 3 below), so if either party's Mine waited for its Theirs, each would wait for the other and neither card would be made.

### 1.4 The catalogue

The networking seam has six predicates: `peer_address/2`, `peer_app/2`, `punch_udp/1`, `punch_webrtc/3`, `declare/1` and `remove/1`, and among the abilities they give, "WebRTC connection by card" follows "UDP hole punching" (GNA Section 5, which already says six; the in-repo comments that say five, `programs/self.glp:1126-1128` and `glp_runtime/lib/runtime/body_kernels.dart:1390-1394`, follow the papers).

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

(quoted from plan 3, Task 3, "Interfaces").  `'_webrtc_card'` assigns M1 the card; `webrtc_made/4` waits for M1 to be ground, assigns Mine to it, and only then waits, in `webrtc_theirs/2`, for Theirs to be ground before handing it to the layer.  So the layer is asked to complete a connection only after it has made this side's card, whichever of Mine and Theirs is bound first, as GNA's row "Punch by card" requires; and Mine is assigned as soon as the card is made, whatever Theirs is.  `webrtc_made/4` and `webrtc_theirs/2` are the root's private helpers, as the root's other helpers are.  If the type or SRSW checker refuses this exact text, the behaviour stands (Mine assigned once the card is made; `'_punch_webrtc'` only once both are bound), and the clauses that realize it replace these here.

Rests on: design §2; GNA Section 4.3, rows "Card" and "Punch by card".

### 2.2 The kernel `'_webrtc_card'(Key?, Mine)`, behind `webRtcCard`

- Key is the peer's name, which over a real network is its public key, presented as 64 hexadecimal characters (IGLP, Remark "Agent Names").  A Key that is not a ground string is a violated precondition, and so an abort; with a layer bound, a Key that is not a 64-character hexadecimal key is an abort too, as for `'_peer_address'`.
- With a layer bound, the kernel calls the layer's `webRtcCard(Key)` and returns at once, Mine unassigned.  When the layer gives the card, its arrival is an event of the agent (IGLP, Implementation Notes, "Event-driven execution"), as a place event is: one cycle, which assigns Mine the card, reduces, and hands to the layer the Sends the assignment makes, among them the assignment's global send to the party that reads Mine through the rendezvous agent's answer.  We propose adding "a card the layer makes" to the events that note lists.
- A layer that does not provide `webRtcCard` throws `UnsupportedError` when called, which is a violated precondition and so an abort, as for every seam predicate (`glp_runtime/lib/runtime/body_kernels.dart:1396`: "A realization that does not provide the function throws UnsupportedError, which is a violated precondition and so an abort").
- **A card the layer refuses.**  Where the layer fails to make the card (GNA's layer refuses a peer it does not know, and fails where its platform's WebRTC fails), Mine is not assigned, nothing aborts, and the agent goes on; the goal waiting for the card stays suspended.  The other party's card, made at its own layer and waiting for this side's, ends at its layer's limit, and its connection with it, as a punch that opens no path (design, "Left to the builder": "a time limit, then the connection fails as a punch does").

### 2.3 The kernel `'_punch_webrtc'(Key?, Theirs?)`, behind `punchWebRtc`

- Key as in 2.2; a Theirs that is not a ground string is an abort.
- With a layer bound, the kernel hands Theirs to the layer's `punchWebRtc(Key, Theirs)` and returns at once, assigning nothing, as `punch_udp/1` does.  A failure the layer reports later (the card is not a card, no card of this side's waits) assigns nothing and aborts nothing.
- A layer that does not provide `punchWebRtc` throws `UnsupportedError`, an abort.

## 3. IGLP, Implementation Notes

### 3.1 "One interface"

Where no layer is bound at all, the seam predicates stand in for a layer that observes nothing and does nothing.  The present text, "peer_address assigns none, ... and the other seam predicates return having done nothing", already covers `punch_webrtc/3`; we propose naming it, since it has an output: "`punch_webrtc/3` returns having done nothing and assigns nothing, Mine left unassigned, as no card is made."  `peer_address/2` still assigns `none` there, never `webrtc`.

Rests on: the note as quoted at `glp_runtime/lib/runtime/body_kernels.dart:1398`; plan 3, Global Constraints ("Where no layer is bound ... `punch_webrtc/3` returns having done nothing and assigns nothing, as `punch_udp/1` does").

### 3.2 "Simulation realisation"

The simulation does not provide the WAN.  The note's list, "Not provided: the WAN underlay and the rendezvous server, so peer_address/2, punch_udp/1 and the effect of an address or a rendezvous declaration" (quoted at `glp_runtime/lib/multiagent/simulation_network.dart:657-659`), becomes "... so `peer_address/2`, `punch_udp/1`, `punch_webrtc/3` and the effect of an address or a rendezvous declaration".  In a simulation `webRtcCard` and `punchWebRtc` are not provided, so `punch_webrtc/3` aborts, as `punch_udp/1` does.

### 3.3 "Persistence"

The store saves no outstanding call to the layer.  So where the agent is terminated between asking the layer for a card and the card's arrival, at restart Mine is unassigned and stays so: the layer that made the card is gone, and the card would be stale by then anyway (GNA Section 4.2: a card is good from about half a minute to two minutes).  The suspended goals that wait for the card stay suspended.  The other party's card ends at its layer's limit (2.2).  The next present or redemption makes the match again, and with it two fresh cards (GNA Section 6, "Reconnection": "both cards are made at the match, fresh however long either party waited").

## 4. The rendezvous agent's answer at the match

This is GNA's (Section 6, "Reconnection" and "Invitation links"); it is restated here because the contract's Match (Section 5) and the Implementation pragmas rest on it.

At a match of A and B, the rendezvous agent reads each party's `PeerAddress` with `peer_address/2` and answers:

- where both are `address(S)`: to A `punch(B, AddrB)`, to B `punch(A, AddrA)`, as before;
- where neither is `none` and either is `webrtc`: to A `card(B, CardB?, CardA)`, to B `card(A, CardA?, CardB)`, CardA and CardB two fresh variables, each the Mine of one party and the Theirs of the other, written into the two answers cross-wired.  The agent does not wait for the cards nor read them: madGLP carries a variable in a message to another agent, so the swap is one answer to each party, and both cards are made at the match.  A party that is a smartphone makes a card too, since it is reached by WebRTC once the other is a browser (design §1, "My call");
- where either is `none`: refused (Reconnection) or rejected, the serial left unused (Invitation links), as before.

A party answered `card(K, Theirs, Mine)` declares K a peer where it has not already (the inviter does; the recipient of a link declared the inviter before it redeemed; friends are known peers) and calls `punch_webrtc(K, Theirs, Mine)`; after a redemption the recipient's first message is a cold call, as after a punch (GNA Section 6, "Invitation links", as amended in `546f7fd`).

Rests on: GNA Section 6, "Reconnection" ("the rendezvous agent answers each with the key of the other and two cards in place of an address, `card(Key, Theirs, Mine)`") and "Invitation links"; design §1.

## 5. The contract Rendezvous, clause 4, Match

The contract file is Udi's and is not edited here.  Proposed wording for clause 4's Match, in place of "Dave then gives each the address of the other":

> Match: Dave then gives each the address of the other, or, where either is in a browser, each the other's card.

Rests on: GNA Section 6, "Reconnection"; design §1.

**For Udi to decide, not proposed here.**  Two other places in the contract say "address" where a browser takes a card: clause 3, Use link ("Dave then gives Alice Bob's address and Bob Alice's"), and the Implementation pragma "Use link, Reconnection: ... a person given an address punches towards it by `punch_udp/1`".  GNA's "Invitation links" gives a browser a card on a redemption as on a reconnection, so if the Match changes, these two may change likewise.
