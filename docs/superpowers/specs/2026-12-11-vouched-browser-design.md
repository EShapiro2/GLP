# Browsers as peers: vouched and unvouched

Date: 2026-12-11.  Author: Dan Bachar, with Claude.  Status: design, for approval.

## Intent

People on smartphones should be able to talk with people on web browsers, knowing they are talking to an unattested peer (Dan, 2026-12-11).  "We could consider browsers as wards."

A browser cannot prove which program it runs.  No browser mechanism attests a page's code: WebAuthn attests the authenticator, and passkeys carry no usable attestation.  So a browser is never *attested*.  This design admits browsers in two kinds, each marked as such on every screen:

- **A vouched browser** is a ward of a person whose phone is attested.  The phone signs a statement that the browser is theirs, and peers who know that person accept the browser ("a person's attested phone stands behind this browser, and peers are told the browser itself is unverified", Dan).
- **An unvouched browser** belongs to a person who has no smartphone.  Nobody stands behind it.  A peer comes to know such a person only directly, by the peer's own act (Dan, 2026-12-11: "Yes together").

Both kinds run only the mini-apps that do not require attested peers (Dan: "Browsers should be able to run mini apps that do not require attested peers").

This design is the demonstration for audit PR 266 (udi-shapiro/Grassroots-Audit#266).

## Where things stand

- **GSA's ruling** (GSA `docs/design-decisions.md`, item 38, 2026-12-10): "a person never knows an unattested peer, as on a web browser".  A service is known by key over an unattested channel, with no version exchange and no program conversation.  Dan's drafts `draft-unattested-optin` 6d7438e and `draft-unattested-social` a9e12e9 were not taken, because Section 8.1's crash-failure model rests on A1.
- **This design reverses that ruling in full** (Dan: "GSA's ruling … must be overruled"): a person may know an unattested peer, vouched or not.  Only Udi approves it, in the GSA Cowork session.  GSA's verdict on GNA PR 1 (item 41) already ties the browser carrier to Udi's reply on PR 266 item 2.
- **The code today.**  In GLP `main`, `programs/social/graph/core/channels.glp`, the operating system adopts a channel only where `peer_app/2` reports `app(D, N, V)`; an `unattested` end is closed (line 226).  The first message on each side is `version(E)`.  The link waits in `wait(V)` and then opens, and the agent is told `known(K)`.  `chans` adopts an attested `channel(From, End)` without checking that the agent committed `known(From)`.
- **The browser** already runs the whole Grassroots App on this branch (`glp_multiagent/lib/main_web.dart`), over GNA's browser profile (WebSocket to the rendezvous server, WebRTC to each peer).  Its peers report it `unattested` (GNA `api.tex` l. 152), and its `self_app/2` gives its own build's version, self-declared.  The rendezvous agent already swaps WebRTC cards for a browser party (GNA PR 1), so an invitation link works between a phone and a browser.
- **The browser's key** is a seed in the page's local storage (GNA `implementation-notes.tex`, "browser profile").  Noise derives its Curve25519 key from the Ed25519 identity key.
- **What GLP already has:** `sign/3`, `signature/2` (`signed(Key, Hash, Term)` or `unsigned`), `self_key/1`, `now/1` and `wait_until/1`, in the root `self.glp`.  No new system predicate is needed.
- **GnW** (GSC, `programs/gsc/Guardians.txt`):
  - "Bob *trusts* Wendy, a ward of Alice, when he trusts Alice."
  - Ward befriend: "Wendy and Bob may jointly become friends, with the consent of Alice, provided … Alice and Bob are friends."
  - Enter: "Alice chooses Wendy's key pair."
- **Precedent:** GNA's `programs/examples/rendezvous/Services.txt` says "A service is a ward operated by a machine…".

## Goals

1. A browser can be made a ward of Alice, whose phone is attested, and Alice's phone vouches for it.
2. Bob, whose phone knows Alice, accepts Alice's browser when Alice introduces it and it presents a valid, unexpired vouch from her.
3. Bob can befriend Alice's browser under GnW's rule: Bob is Alice's friend, and Alice consents on her phone.
4. A person with no smartphone, using only a browser, can come to know Bob and befriend him.  Bob must do it directly, by scanning her code or redeeming her invitation link.
5. Every screen marks such a peer:
   - "browser, vouched for by Alice, unverified"; or
   - "browser, unverified, nobody vouches for her".
6. Browsers run the mini-apps whose contracts declare they admit unattested participants, and no others.
7. Tested end to end on two Pixels and a laptop browser through Dan's rendezvous VM (136.108.40.104).

## Non-goals

- No attestation of a browser's code.
- **No strangers for a vouched browser.**  A peer who does not know Alice refuses her browser.  The vouch carries no attestation chain (Dan chose option (i)).
- No companion app (audit issue 271, route 1); that is a separate project after this one.
- No relay and no TURN.

## Anti-goals: it fails, even if it runs, if

- a browser ever appears as attested, or without its mark;
- a browser vouches for anyone (only an attested phone does);
- a browser runs a mini-app whose contract does not admit unattested participants;
- a browser introduces anyone or passes on a channel;
- a vouch is honoured after expiry; or, by a peer connected to Alice, after Alice retires the ward.  A peer not connected to Alice at that moment drops the browser at expiry, at most 60 minutes later;
- the layer makes a social decision (GSA's invariant).

## Approaches considered

- **A. A browser as a peer of its own, marked unattested** (Dan's opt-in draft).  Chosen for the person with no smartphone, since nobody can stand behind her.  Restricted to direct acquaintance.
- **B. A browser as a remote screen of the phone.**  Rejected: the browser is not a peer, and the phone must be online for every action.
- **C. A browser as Alice's ward, vouched for by her phone.**  Chosen where Alice has an attested phone.  The endorsement is the evidence, and GnW's ward relation is its social meaning.

A and C run in one mechanism with two marks (Dan: "Yes together").

**How a peer knows that Alice's phone is attested:** option (i), the peer already knows Alice.  Option (ii), carrying Alice's attestation chain in the vouch, was rejected: it needs a new system predicate and much more work.

## Design

### Papers first

Nothing lands on GLP `main` until the papers say it.  Drafted papers-first, built on this branch as the demonstration, and merged once Udi accepts.

1. **GSA**, a new branch `draft-unattested-browsers` built on the opt-in draft:
   - Appendix A, "The channel to a person one knows": the operating system also adopts an unattested channel that presents a valid vouch from a person it knows, or that comes from a person the agent came to know directly.
   - Section 6, "Mechanisms": such a channel is not attested, and carries no conversation of a program whose contract does not admit unattested participants.
   - Section 8.1: an unattested peer may fail arbitrarily, and contracts that need attested peers exclude it.
   - Ruling 38's finding 2 is reversed.
2. **GSC (GnW), Enter:** "Alice chooses Wendy's key pair" becomes "Wendy's device makes Wendy's key pair and keeps the private key; Alice may create Wendy under the public key it shows her."  Sent to GSC through the audit repository.
3. **GPD's warranty:** the warranty `publish(Src, Cmp, any)` declares that a program admits unattested participants (see Contracts and mini-apps).  Proposed to Udi, as a change to how a contract's program is distributed.
   <!-- Was: "The contract language: a declaration that a contract admits unattested participants.  This is proposed to Udi, because it may be language design (`docs/DISCIPLINE.md` §1.14)."  Moved into the warranty while planning, 2026-12-11. -->
<!-- Replaced 2026-12-19 (the final review, M3: A3, GNA decision 51, changed the layer and the rendezvous server): "4. **GNA:** no change in this build (see Risks)." -->
4. **GNA:** the layer re-signals a browser's lost WebRTC path itself, through the rendezvous server's layer, with no GLP program (Dan, owner of the GNA paper, 2026-12-18: "A3"; GNA decision 51; Task 10g, `a5d94b7d4`, merged at `d4644dd1a`).  This changed the networking layer and the rendezvous server, not GLP:
   - Only a browser rings: the layer's WebSocket profile, once its WebRTC path to a peer it remembers is lost, rings that peer through a declared rendezvous server with a standing session, a ring at each heartbeat tick, with no backoff.  The server's layer passes a ring only from a browser, and between two browsers only from the one with the smaller key.  A phone answers only a ringer it knows, and the two swap fresh cards through the server.
   - The layer decides by the peers it remembers, never by the social graph: its known-peer store marks a peer with which a WebRTC session authenticated, and keeps the mark across a restart.  A known-peer store in the earlier form is refused (`FormatException`), not converted (Dan, 2026-12-18: "ALWAYS BREAK FAST").
   - The paper's text is GNA Section 4.2, "Re-signalling a browser's path", and Implementation Notes, "The re-signal", on the GNA branch `webrtc-resignal`, not yet pushed; its rendezvous section's sentence that the request, the match and the relay are GLP messages of the rendezvous agent's program is qualified there for a browser's path.
   - It takes effect only once the server and the web app are redeployed and the phones run a new build.

### The vouch

```
vouch(Ward, Guardian, Expiry)
```

Signed by Alice's phone with `sign/3` under `self_key/1`, as `attest(PkA, PkB)` is signed today.  Expiry is a `now/1` timestamp in milliseconds.

### Messages

Additions to the types in `programs/social/graph/self.glp`:

- **KnownMsg, a browser's first message on a channel**, sent instead of `version(E)` and before it:
  - `vouch(SignedTerm, Integer)`: its vouch and its self-declared version;
  - `ward(Integer)`: to its own guardian;
  - `bare(Integer)`: from an unvouched browser.
- **KnownMsg `unvouch(Key)`:** sent by Alice on every open link when she retires her ward Key.
  (Dan, 2026-12-17, below: it carries the latest expiry Alice signed for the ward, `unvouch(Key, Integer)`.)
- **OsMsg from the agent:**
  - `ward(W)`: GnW Enter committed;
  - `unward(W)`: GnW Retire committed.
- **To the agent**, told just before `known(K)`:
  - `unattested(K, vouched(G))`; or
  - `unattested(K, nobody)`.
- **To the agent, `vouch_ended(K)`:** when a vouched link closes for expiry or retirement.

### The operating system (channels.glp)

**The known set.**  The operating system keeps the set of persons the agent committed to knowing, and how:

- `direct`: by Knowledge:2, `known(Q)`;
- `via(V)`: by an introduction, `via(Q, V)`.

The set includes persons whose channel is momentarily widowed.

**Rules:**

- **Unattested end, with no link held:** hold it in a new link state, `pending`.  This replaces the line-226 clause.  `none`, or a link already held, closes the end as today.
- **Attested peers:** unchanged.
- **`from(W, vouch(S, V))` on a pending link:**
  - The link moves to `wait(V)`, remembering G and Expiry, where all of these hold:
    - `signature(S)` is `signed(G, H, vouch(W, G, Expiry))`;
    - W is the channel's key;
    - G is in the known set;
    - W is in the known set as `via(G)`, introduced by its own guardian;
    - `now/1` < Expiry.
    <!-- Replaced 2026-12-19 (the final review, M3): "    - `now/1` < Expiry;" and "    - H is the identity of the module that signs vouches." -->
    - H, the identity of the module that signed the vouch, is not checked (Task 4; `channels.glp`, `vouch_check/5`), as the reconnection checks none of `attest(PkA, PkB)`: the rendezvous agent matches `signed(K, _, attest(P1, P2))` and reads no hash, "the agent checks keys and no program identity, so a signature made under an earlier version of the Grassroots App stays good" (`programs/examples/rendezvous/rv_agent.glp`).  So a vouch signed under an earlier version of the Grassroots App stays good until its expiry.  This settles the Risks item on H, below.
  - Otherwise the link is closed.
- **`from(W, bare(V))` on a pending link:** `wait(V)` where W is in the known set as `direct`; otherwise closed.
- **`from(W, ward(V))` on a pending link:** `wait(V)` where W is in this side's ward list; otherwise closed.
- **Any other first message on a pending link:** closed.
- **This side's version message on a pending link** (Dan, 2026-12-17: "Add the two rules"): held until the end's standing is accepted --- the vouch, `bare(V)` or `ward(V)` passes the checks above --- and sent only then, so that a browser's link opens only once its peer has accepted it.  A refused link is closed with no version message sent on it.
- **The version handshake** then runs as today: `E =< V`, and E2 at or below this side's own version.
- **On opening:**
  - tell the agent `unattested(W, …)`, then `known(W)`;
  - for a vouched link, start a timer with `wait_until(Expiry)`.
- **Renewals:** `from(W, vouch(S', V))` on an open vouched link is checked as above, and advances the expiry.
- **Ending a vouch:** at expiry with no renewal, or on `from(G, unvouch(W))`, close W's link and tell the agent `vouch_ended(W)`.
- **A retirement sticks** (Dan, 2026-12-17: "Bob remembers it"): on `from(G, unvouch(W, X))`, X the latest expiry G signed for W, the operating system keeps `retired(W, G, X)` and refuses any vouch from G for W whose expiry is at or before X.  So a channel W remakes, or a cold call from W, is not accepted again before X, whatever the browser's code.  A later vouch, its expiry after X, is checked as usual.  The entry is dropped when it is next met at or after X; no timer keeps it.
- **No introductions through a browser:** an unattested link's `relay` and `relayed` are dropped, and a `via(Q, V)` whose V is unattested is refused.
- **At an introduction between a phone and a browser** (Dan, 2026-12-17): the phone makes the channel, whatever the key order, once its own `via(Q, V)` commits; the browser never makes it.  So the browser's vouch always arrives after the phone has recorded the introduction, and no early vouch is held (holding one would let any acquaintance's wards, minted at will, occupy the phone).
- **A channel is made once a message has come over the session** (Dan, 2026-12-17: "yes add the three changes and build them"; read on 2026-12-18 as the invitation link already does it, with no new seam).  The layer tells GLP of a session only over the WAN, `reachable(S)`, and a browser and a phone on one Wi-Fi hold a LAN session.  So each side makes or adopts its end only after a message from the peer has come over their session.  An invitation link already works this way: Knowledge:2's request and its answer each come over the session the server's cards made, so `peer_app/2` reports the peer when either side makes the channel (`links.glp`, `redeemed/5`; `agent.glp`, `connect_step/7`).  The layer holds a cold call until its session stands.  The pairing does the same (Pairing (Enter), 4 to 6), and so does an introduction of a browser (Meeting and befriending, "The introduction's channel").
- **Alice's side, as guardian:**
  - `os(ward(W))` adds W to her ward list.
  - When W's link opens, her operating system signs a vouch, sends it, and renews it every Expiry/3.
  - `os(unward(W))` removes W, stops renewing, and sends `unvouch(W)` on every open link.
    (Dan, 2026-12-17: the message is `unvouch(W, X)`, X the latest expiry she signed for W.)
- **The browser's side:**
  - It keeps its guardian's key from pairing, and the latest vouch.
  - On adopting an end it sends first:
    - `ward(V)` to its guardian;
    - `vouch(S, V)` to others;
    - `bare(V)` where it has no guardian.
  - It forwards each renewal on every open link.
  - It makes no channel at an introduction: the phone it is introduced to makes it (Rules, above).
  - A link to a peer that closes before the peer's version message arrives is a refusal (Dan, 2026-12-17): the browser does not remake that channel, and its agent is told nothing of that peer.
  - **It keeps its agent's state in the page's local storage** (Task 10h, 2026-12-19, `5a874d8dd` and `141400fee`).  The state is saved when the page is hidden or left, as a phone saves it when the app goes to the background (IGLP, Implementation Notes, "Persistence"), and is written at once, so that a reload keeps it: a write to the page's database begun as the page goes never finishes (device run 6, R2).  A save the storage refuses, as when it is full, fails loudly.  The key pair and the program stay in the page's database.
    - A state kept in the earlier form, in the page's database, is refused, not converted (Dan, 2026-12-18: "ALWAYS BREAK FAST"): the page does not start, and says to open it with `?new`, which starts over as a new person.
    - The page opens the agent's store before its layer, so that a page refused for its state starts no layer (the final review, M2, 2026-12-19).
  - **A fresh vouch remakes the ward's links** (Dan, 2026-12-18: "Do B1").  When the browser receives a vouch newer than the last one it presented, it makes a channel, the vouch sent first, to each person it knows by `via(G)` with no open link.  This sits beside the rule above: a refusal under the same vouch is still not remade.  No backoff, no timer, no retry loop: the trigger is the arrival of the fresh vouch.
    - Newer: its expiry is after that of the vouch the browser holds, the last it presented; the first vouch from G is newer than none.
    - The channel is made whatever the key order, its end sent by cold call, as a widowed channel's is.  This is not an introduction, at which the browser still makes no channel (above).
    - The window of an introduction in progress (the Task 10f review, accepted by Dan, 2026-12-19: "2b").  At an introduction the browser notes the person as `via(G)` and waits for the person's end, making no channel.  A fresh vouch arriving in the seconds between the two finds that person `via(G)` with no link and no held end, so the browser makes a channel to them after all.  The two ends then cross, and each side closes the other's as a second link; the browser takes its closed link as a refusal, and the person remakes only where their key is the smaller.  The two can stay unlinked until the next renewal, at most one renewal period later, when it heals by this rule.  The window is found by reading the code; no run has shown it.  It is accepted, not guarded: a guard skipping a person whose introduction is in progress would rest on a marker that the builder reported never clears (UNVERIFIED).
    - "With no open link" is read as no link to that person held in any state, and no end from that person held awaiting a vouch: a link waiting for the peer's version message is a channel already made.
    - It works only while a path to that person stands (Task 10f).  So it brings back Bob's link to W once W is paired to Alice again and her fresh vouch reaches W, Bob having closed the link at the expiry and refused W's remade channel with the expired vouch.
- **The same code runs on both sides.**

**Expiry (my call):** 60 minutes, renewed every 20 minutes, set as a constant of the program.  Tests use 2 minutes.

### Meeting and befriending

- **A vouched browser meets Bob by Alice's introduction** (Knowledge:3, `via`).  Alice's agent knows W is her ward, so Bob's prompt reads "Alice introduces her browser".  A vouched browser cannot cold-call strangers.
- **A browser-only person meets Bob directly** (Knowledge:2):
  - Bob redeems her invitation link at the rendezvous server, which swaps WebRTC cards; or
  - Bob scans her code face to face.

  Before passing a cold call from an unattested sender to the agent, the operating system tells the agent `unattested(K, nobody)`, so Bob's prompt carries the mark before he consents.
- **Befriending a vouched browser follows GnW's Ward befriend.**  Bob and W become friends only where Bob and Alice are friends, and Alice consents on her phone.  Bob's phone sends the consent request to Alice over the friend channel between Bob and Alice; nothing the browser sends counts as consent.
<!-- Replaced 2026-12-17 (Dan: "This route is good, do it like that."): "The consent request goes to Alice over her friend channel with W." -->
- **Alice introduces her browser by the pairing alone.**  Alice and W need not be friends: Alice introduces W, her ward and known to her, to Bob, her friend (Dan, 2026-12-17: "it should be just pairing no?").
- **Befriending a browser-only person** is plain Friendship:1.
- **The cards at an introduction** (Dan, 2026-12-17: "yes add the three changes and build them").  At Alice's introduction of her ward W to Bob, Bob and W each make a fresh WebRTC card toward the other once their own `via` commits, the other declared a peer first (`punch_webrtc/3`), and send it to Alice, `card(Q, C)`.  Alice's operating system passes it on, `carded(P, C)`, only between her ward and the person she introduced it to.  Each side hands the card it receives to its layer, as the pairing does.
- **The mark at an introduction** (Dan, 2026-12-17: "yes add the three changes and build them").  Alice's agent, introducing her ward W to Bob (`introduce_ward`), tells her operating system so, `intro_ward(W, Bob)`.  Her operating system sends Bob's `browser(W)` over their link, before the introduction itself.  So at Bob's `via(W, Alice)` his side knows W is a browser whatever the layer says, and the rule "at an introduction a phone makes the channel where its key is the smaller or the person introduced is unattested" holds whatever the key order.
- **The introduction's channel** (the reading of Dan's (i), 2026-12-18; above, "A channel is made once a message has come over the session").  Bob's end goes to W by cold call, not relayed through Alice, so that it reaches W over the session the cards make and W's `peer_app/2` reports Bob.  Bob holds his own end pending, W a browser by Alice's word, until W's vouch comes over it.
- **Befriending a browser by link or QR code** (Dan, 2026-12-18: "browsers should be befriended thru qr codes or invite links that contain also the webrtc card and whats needed to connect. Build it.").  A person befriends a browser, or a browser a person, by an invitation link, given as text or shown and scanned as a QR code, on a phone and in a browser alike.  The link carries what is needed to connect: the inviter's key, and her rendezvous server's key and address.  It does not carry a card: the layer makes a card only toward a known peer (GNA, `ip.tex`, row "Card"), the inviter knows no recipient when she makes the link, and a card lives 120 s while a link lives an hour.  Instead the server swaps the two sides' fresh cards at the redemption (`links.glp`, `registered/2` and `redeemed/5`; GNA, `rendezvous.tex`, "Invitation links"), so a link made earlier still connects.  The two then know each other by Knowledge:2, the recipient's cold call.  Home offers Befriend (Friendship:1) on the card of every person the person knows, nearby or not, phone or browser, marked as every screen marks it (Dan, 2026-12-18: "go with the Befriend button on every known person"; GSA, Section 4: "Two who know each other befriend by Friendship:1 over the channel between them").  For a browser vouched for by another, Befriend is Friendship:1, which starts GnW's Ward befriend (Dan, 2026-12-17: "befriending a browser stays (Ward befriend / Friendship:1)").  A person's own ward, which her agent tells her as vouched for by herself, is never her friend, and its card offers no Befriend (2026-12-18, fix round 1; `home.vglp`, `known_offer/6`).
<!-- Replaced 2026-12-18 (Dan: Befriend on every known person): "A browser is never nearby, so the phone offers Befriend on a known browser's card (Friendship:1), marked as every screen marks it.  The card is offered on any known browser's card but the person's own ward's: an unvouched browser's, marked \"browser, unverified, nobody vouches for her\", and a browser vouched for by another, for whom Befriend is Friendship:1, which starts GnW's Ward befriend (Dan, 2026-12-17: \"befriending a browser stays (Ward befriend / Friendship:1)\").  A person's own ward, which her agent tells her as vouched for by herself, is never her friend, and its card offers no Befriend (2026-12-18, fix round 1; `home.vglp`, `known_offer/6`)." -->
<!-- Replaced 2026-12-18 (Task 10c fix round 1, review I1): "The card is offered for an unvouched browser, marked \"browser, unverified, nobody vouches for her\"; a vouched browser meets people by its guardian's introduction and is befriended by her Ward befriend, and a person's own ward is never her friend, so a vouched browser's card offers no Befriend (2026-12-18, `home.vglp`, `known_offer/6`)." -->
- **A vouched browser by link** (Dan, 2026-12-18: "befriended thru guardian"; "introduce through the guardian first"; "go with the Befriend button on every known person").  A vouched browser W that opens Bob's invitation link is befriended through its guardian G, not refused:
  1. W redeems nothing and makes no cold call, a vouched browser cold-calling no stranger.  Its agent hands the link to G over their link, `ward_link(L)`; a browser with no guardian, and a phone, open a link as before.
  2. G's agent takes `ward_link(L)` only from her own ward, and only for a link signed by the inviter it names.  Where G does not know the inviter Bob, she is asked "Your browser W asks to meet Bob by his invitation.  Meet him?".  On her yes, her act `ward_meet(W, L)`, her operating system redeems the link as for any link she opens (`links.glp`), and Bob is asked by Knowledge:2 as for any link.  Where G already knows Bob, a friend or known, she is asked "Your browser W asks to meet Bob.  Introduce it?", and the link is not redeemed, no second acquaintance.  On her yes, the same act `ward_meet(W, L)`: where G and Bob are friends, her agent introduces W to Bob by the introduction of step 3, and Bob befriends W with G's consent; where they only know each other, she is told to befriend Bob first, `befriend_first(Bob)` (his card has Befriend), and nothing else happens.  On her no, nothing.  Each case is decided at her act, by her tie to Bob then (controller's ruling on review finding I1, 2026-12-18, for Dan's decision 3: "G introduces W, then the same consent").
<!-- Replaced 2026-12-18 (fix round 1, review I1): "  2. G's agent takes `ward_link(L)` only from her own ward, and only for a link signed by the inviter it names.  Where G does not know the inviter Bob, she is asked \"Your browser W asks to meet Bob by his invitation.  Meet him?\".  On her yes, her act `ward_meet(W, L)`, her operating system redeems the link as for any link she opens (`links.glp`), and Bob is asked by Knowledge:2 as for any link.  Where G already knows Bob she is not asked and nothing is redeemed." -->
  3. Then as for any two who know each other: G and Bob befriend by Friendship:1, either picking Befriend on the other's card (above); G introduces W to Bob, her friend, by her card "Introduce your browser W to Bob" (Knowledge:3, `introduce_ward`, the cards passed through G, "The cards at an introduction"); and Bob befriends W by GnW's Ward befriend, with G's consent asked over their friend channel.  GnW's Ward befriend needs G and Bob to be friends ("provided ... Alice and Bob are friends"), which is why they befriend first.
  4. Nothing W sends counts as consent: its opening of the link is a request G acts on, and each later step is G's or Bob's own act.  Bob's check of W's vouch is the one above, W known to him `via(G)`.
  5. The link is spent only when it is redeemed (Rendezvous, "Use link": "the link is spent"): W's opening of it spends nothing, G redeems it once, and a link G need not redeem, Bob being known to her already, is never spent.


### Contracts and mini-apps

**The declaration (my call, proposed to Udi):** the developer's warranty carries it.  Today the warranty is `publish(Src, Cmp)`, signed under GPD:1; it becomes `publish(Src, Cmp, any)` for a program that admits unattested participants.  The two-argument form stays attested-only.  The registry entry of an installed mini-app keeps the value.

<!-- Replaced 2026-12-11 while planning: "a contract's program exports `participants(any)`.  When the export is absent, the contract is attested-only.  The agent reads it with `run/3`, as it reads `version/2`."  Why: `run/3` aborts on an export the module lacks (`programs/self.glp` l. 1025, "else an error"; `glp_runtime/lib/engine_v2/module_kernels.dart:167`, kernelAbort), so an absent export cannot mean attested-only.  The warranty is signed by the developer, so no peer can forge the declaration. -->

**Enforcement:**

- The attested side's agent refuses to open a conversation of an attested-only program with an unattested peer.
- The browser's own agent offers only mini-apps whose warranty says `any`.
- **Tests (my call):** the mini-app used for test 8 is the simplest messaging mini-app on this branch.  One attested-only mini-app is the control.

### Screens

- Wherever a person is listed, a browser peer shows its mark and line.
- An attested-only mini-app shows as unavailable with that peer, with the reason.
- **Each person's status** (Dan, 2026-12-19: "Give each person a real status, read from the agent's own lists"; "show link state and vouch ended too").  Home's thread of notices was the only view of a person: "Connected" is told once, when two become friends, and "Known" at every opening of a link, so after a link was remade (B1, device runs 6 and 8) a friend read "Known" (the investigation `investigate-known-connected.md`).  Home now also lists each person the agent knows, once, with a status read from the agent's own state, never from the notices:
  - **Relationship:** Friend (in the agent's friends), Ward (in the person's own wards), or Known (in the known list only).  For an unattested peer, a browser, also how it stands: vouched by G (the agent's mark for it) or unvouched.  A person's own ward reads Ward alone: the person is its voucher, so neither "vouched by G" nor "unvouched" is added (device run 9: Bob's own ward read "Ward, unvouched").
<!-- Replaced 2026-12-19 (device run 9, a person's own ward): "- **Relationship:** Friend (in the agent's friends), Ward (in the person's own wards), or Known (in the known list only).  For an unattested peer, a browser, also how it stands: vouched by G (the agent's mark for it) or unvouched." -->
  - **Link, the network first** (Dan, 2026-12-19: "Can there be a GLP link without the network? I think not. It should follow the network until the net link is connected, and then show the glp channel status once the network link is connected").  Not connected while the networking layer holds no session with that person on any underlay; once it holds one, Connected while the operating system holds an open GLP link to that person, and Reachable, no link otherwise.  A GLP link can stand without the network (the layer queues what is written to it, GNA, "Fair message delivery"), so the network decides first.
    - Where the network state is read: GLP's `reachable(S)` reports WAN sessions only (GLP-Spec, "Networking seam"), so until Udi extends it to every underlay (proposed in an audit issue, 2026-12-19), Home reads each person's network state from the layer on the Flutter side, the sessions it holds per underlay, beside the status the agent gives (Dan: option 2).  When `reachable` covers every underlay, the network state moves into the agent and this exception goes.
<!-- Replaced 2026-12-19 (Dan: the network first): "- **Link:** Connected while the operating system holds an open link to that person, Not connected otherwise.  This is the GLP link, the channel, not a network session: a network session that drops and returns under a standing link (a restart of the guardian's app, a reload, decision 51) leaves it Connected, as no GLP event happens." -->
  - **Vouch:** Vouch ended, for a browser whose vouch ended (expiry or its guardian's retirement) and to which no link has been opened since; cleared when a link to it opens again under a fresh vouch.
  - So that the agent's state holds the link, the operating system tells the agent of every close of a link it opened, `unlinked(K)`, beside the `known(K)` it already tells at every opening: whichever side closes it (the peer's end, `closed(K)`; this side's close at expiry or retirement; the end of the operating system).  A refused version closes no opened link (`version_step` refuses only an end waiting for its version), so it tells nothing.  An end held pending, never opened, is not told.  The agent keeps the keys with an open link, and the keys whose vouch ended, in its own state; the saved form of that state changes, and an earlier form is refused, not converted (Dan, 2026-12-18: "ALWAYS BREAK FAST").  A state saved in the earlier form is fatal: the app does not start and says so, naming the fresh start (on a phone, clear the app's data; in a browser, open the page with `?new`), and never runs the version it was saved under (Dan's rule, ruled by the controller 2026-12-19: fail loudly, never silently).
<!-- Replaced 2026-12-19 (review M1 and I1): "  - So that the agent's state holds the link, the operating system tells the agent of every close of a link it opened, `unlinked(K)`, beside the `known(K)` it already tells at every opening: whichever side closes it (the peer's end, `closed(K)`; this side's close at expiry, retirement or a refused version; the end of the operating system).  An end held pending, never opened, is not told.  The agent keeps the keys with an open link, and the keys whose vouch ended, in its own state; the saved form of that state changes, and an earlier form is refused, not converted (Dan, 2026-12-18: "ALWAYS BREAK FAST")." -->
  - The thread of notices stays as it is: "Known", "Connected", "Vouch ended" are still told there.
  - Where it goes: GSA's operating system (`channels.glp`), the agent (`agent.glp`, graph `self.glp`'s Kin), Home (`home.vglp`, re-emitted to `home.glp`); the GSA draft's operating-system appendix needs the matching lines, after the build.

### Pairing (Enter)

<!-- Replaced 2026-12-25 (Dan's design of that day, "one scan, not two"; dan/browser-integration): steps 1 to 3 were
"1. The browser shows its key as a QR code and as text.
2. Alice's phone scans it and shows her own code, which the browser scans.  This is the same exchange as GNA's demo.
3. Alice confirms "make this browser my ward"."
That exchange stays in the apps, under "Or exchange codes with the phone by hand", and its steps 4 to 6 below are
unchanged. -->
1. The browser shows a one-time pairing code: an invitation link signed by the browser, naming its rendezvous server, registered with that server as an invitation link is.  It works once and expires an hour after it is made.  It is shown as its pairing address, `https://peoplesweb.org/w#` and the code's text, the mark that tells it apart from an invitation (`https://peoplesweb.org/i#`); the signed term is an invitation's, so the server takes it unchanged (`rv_agent.glp`, "Invitation links").
2. Alice's phone scans it, and she confirms "make this browser my ward".  Her phone uses the code, `pair_link(L)`: her operating system redeems it, with no cold call.
3. The rendezvous server swaps the two WebRTC cards, and the two connect directly.  Only now, the server having said that her phone used the code first, does her operating system commit the ward, the person's act `ward(W, 3600000)` (step 4).  The browser's operating system takes the phone that used the code as its guardian, the person's act `guardian(A)` (step 6), and tells its person `paired(A)`, which the browser keeps (step 5): it accepts only the phone the server names.
   If another phone used the code first, that phone is the guardian; Alice's phone is told `rejected(pair_link)`, shown as "already used or has expired", and commits nothing.  The browser makes a new code at any time.  (`links.glp`, "The one-scan pairing of a browser and its guardian's phone".)
<!-- Replaced 2026-12-18 (the reading of Dan's (i), "A channel is made once a message has come over the session"): "4. GnW Enter commits: Alice's agent writes `ward(W)` and `known(W)`." -->
4. GnW Enter commits: Alice's agent writes `ward(W)`.  She writes `known(W)` when W's Knowledge:2 request comes over their session.  Her agent answers it yes without asking her again, her yes to "make this browser my ward" being her consent.
5. The browser stores Alice as its guardian, in local storage.
<!-- Replaced 2026-12-18 (as 4): "6. The channel is made by the smaller key, as for any person known." -->
6. The browser's agent, told its guardian, sends her Knowledge:2's request by cold call once its card is punched, and writes `known(G)` on her yes.  The channel is then made by the smaller key, as for any person known, each side committing only after a message has come over their session.

## Test plan

**Simulation, in the suite.**  The harness reports a connection unattested where it names no app (`isolate_manager.dart`).  The agents are:

- A, attested;
- B, attested;
- C, attested, unknown to B;
- W, unattested, A's ward;
- P, unattested, a browser-only person.

Cases:

1. A introduces W to B, who knows A: open; B gets `unattested(W, vouched(A))`, then `known(W)`.
2. W cold-calls B: refused.  C introduces W: refused.
3. A forged vouch is refused: signed by W, or by C, or naming another key, or expired.
4. No renewal: W's link closes at expiry.  A retires W: B closes at once.
5. B befriends W:
   - refused while B and A are not friends;
   - with A's consent once they are friends: friends.
6. B knows P directly: open, with `unattested(P, nobody)`, and they befriend.  P introduced by A: refused.
7. W or P tries to introduce someone or relay an end: dropped.
8. A mini-app warranted `any` runs between B and W; an attested-only one is refused.
9. Every earlier test still passes.
10. A vouched browser by link (Dan, 2026-12-18): W's agent, opening a link, sends it to its guardian, `ward_link(L)`, and redeems nothing; a phone, or a browser with no guardian, redeems it.  G is asked only for a link from her own ward, signed by the inviter it names.  Where she does not know the inviter, she is asked to meet him, and her yes redeems the link, through her operating system's links.  Where she knows him, she is asked to introduce W, and nothing is redeemed; her yes introduces W where he is her friend, and tells her `befriend_first` where she only knows him.  Her no, a link from anyone else and a forged link redeem nothing.  Home offers Befriend on every known person's card, a phone's included, but the person's own ward's.
<!-- Replaced 2026-12-18 (fix round 1, review I1): "G is asked to meet the inviter only for a link from her own ward, signed by the inviter it names, whom she does not know; her yes redeems it, through her operating system's links; her no, a link from anyone else, a forged link or an inviter she knows, redeems nothing.  Home offers Befriend on every known person's card, a phone's included, but the person's own ward's." -->

**Devices.**  Pixel Alice, Pixel Bob, and a laptop browser, through Dan's VM only.

1. Pair the browser to Alice.  Before Bob knows Alice the browser is refused.  After, Alice introduces it and Bob sees the mark.
2. Messages flow both ways, and they befriend with Alice's consent.
3. A mini-app warranted `any` runs; the attested-only control is refused.
4. With the test expiry, turn Alice's phone off: the browser drops at expiry.
5. Retire the ward: Bob drops the browser at once.
6. Clear the browser's site data, then reload it as a new person with no guardian.  Bob redeems its invitation link, sees "nobody vouches", and they befriend.
9. A vouched browser by link (steps 7 and 8 are the device run's own): Alice and Bob unknown to each other, Bob makes an invitation link and the browser, Alice's ward, opens it.  Alice is asked to meet Bob; on her yes Bob is asked to know Alice.  Alice and Bob befriend by Befriend on each other's card, away from each other, Alice introduces the browser to Bob, Bob sees "vouched for by Alice", and Bob befriends it with Alice's consent.

## Risks and open items for the builder

- **The browser's key can be extracted.**  The short expiry and Retire bound the harm for a vouched browser; for an unvouched one, nothing does.  A non-extractable WebCrypto key conflicts with Noise deriving its static key from the identity's private key.  A later GNA change would add a session key signed by the identity key.
- **H, the module identity in a vouch:** confirm it against how the reconnection checks `attest(PkA, PkB)`.
  (Settled in Task 4, recorded 2026-12-19: the reconnection checks no module identity, and neither does the check of a vouch; see "The operating system", the rule for `from(W, vouch(S, V))`.)
- **Where GnW's consent runs:** check whether the Grassroots App's social graph runs GnW today.  If it does not, the Ward-befriend consent is built in the social graph's befriend path, and noted as such.
- **Reconnection:** a widowed vouched channel is remade with the vouch sent first.  Verify that this works.
- **A malformed message stalls the phone's operating system** (the final review, I1, accepted for the demonstration by Dan, 2026-12-19: "1c, and long term b").  `chans/10` handles every link's events in one process, and waits for a message's fields to be filled in before it acts on it (`ground/1`; the review cites channels.glp as at `a78339648`, :273-277, :178-181 and :355-359).  A peer whose code sends a message with a field left unfilled, as only a modified browser would, holds that wait open, and every event behind it, from every peer, waits too.  An admitted unattested peer can do it, and so can a cold call from anyone holding the phone's invitation link.  Before this design only attested phones, whose code is trusted, held links.  For the demonstration it is accepted: every browser in it runs this repository's web build.  The long-term remedy is option (b) of the review, each link's input processed in its own process, so that a stall stops one link only; it is GSA's (`channels.glp`), and is raised as an audit issue.  Option (a), the runtime refusing such a message from an unattested session, would be Udi's (the language's seam with the networking layer).
- **A vouched browser by link** (settled 2026-12-18, Dan: "befriended thru guardian"; "introduce through the guardian first"; "go with the Befriend button on every known person").  The browser hands the link to its guardian, who meets Bob, befriends him and introduces the browser; see "Meeting and befriending", "A vouched browser by link".  No rule gives way: the browser still cold-calls no stranger, and Bob still accepts its vouch only as introduced by its guardian.
<!-- Replaced 2026-12-18 (Task 10e): "- **A vouched browser by link** (open, 2026-12-18).  \"A vouched browser cannot cold-call strangers\" (Meeting and befriending), and Bob's check of a vouch needs \"W is in the known set as `via(G)`\" (The operating system).  A vouched browser that opens Bob's link is known to him as `direct`, so his operating system refuses its vouch and closes the link.  Befriending by link is built for an unvouched browser only; which rule gives way is Dan's to say." -->
- **Ownership:**
  - `channels.glp` and the social graph are GSA's;
  - GnW is GSC's;
  - the contract declaration is Udi's to approve;
  - the browser app is ours.

  Everything lands on `claude/continue-previous-session-rl29ml` as a demonstration, not on `main`.
