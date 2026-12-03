# The GLP seam for WebRTC — Implementation Plan (3 of 5)

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** GLP can match a browser with a peer: `peer_address/2` answers `webrtc` for a party on the server's WebSocket, the rendezvous agent swaps two cards at the match as `card(Key, Theirs, Mine)`, and the new seam predicate `punch_webrtc/3` makes this side's card, binds it, and completes the connection from the other's card.

**Architecture:** The layer's observed address becomes a typed value (`ObservedAddress`: an `ip:port` or `webrtc`), carried up through the glue to the runtime's `GlpNetwork` and out of `peer_address/2` as `address(S)`, `webrtc` or `none`. `punch_webrtc/3` is a root procedure over two kernels: `'_webrtc_card'(K?, M)` asks the layer for the card and binds M when it comes, through a host event as `public_address` does, so the binding fires madGLP's global send and reaches the other party through the server; `'_punch_webrtc'(K?, T?)` runs once the card is made and Theirs is bound, by GLP guards. `rv_agent.glp` keeps each party's `PeerAddress` with its request and answers `punch` where both have an address and `card` otherwise; `links.glp`, `reconnect.glp` and `rv_client.glp` take `card(K, Theirs, Mine)` as they take `punch(K, Addr)`.

**Tech Stack:** Dart (glp_runtime, networking/core, networking/glue, networking Flutter package, glp_multiagent), GLP, LaTeX (GNA).

**Spec:** `docs/superpowers/specs/2026-12-02-webrtc-transport-design.md`, Sections 1 (the match), 2 (the seam predicate), 6 (papers) and Tests. GNA text: `/Users/dbachar/git/technion/GLP-Networking-API`, branch `webrtc-browsers` (commit `2935c5d`): `sections/ip.tex` (`observedPeerAddress(pk) → Address | webrtc | null`, `webRtcCard`, `punchWebRtc`), `sections/rendezvous.tex` (card/3 at the match), `sections/system-predicates.tex` (six predicates).

## Global Constraints

- The layer is the mechanism, GLP decides: the layer makes and applies cards; who gets whose card is `rv_agent.glp`'s decision, in GLP. No layer-level side channel between two session parties.
- No legacy code: replace, don't wrap; no tolerance for old wire or term forms (`presented(_, _, String, _)` is replaced, not kept beside the new form).
- The server does not wait for or look at the cards: it cross-wires two fresh variables in the two replies, to A `card(B, CardB?, CardA)`, to B `card(A, CardA?, CardB)` (design §1). Both cards are made at the match.
- Both parties get `card` when either is `webrtc`; `punch` only when both are `address(S)` (design §1, "My call").
- `peer_address/2` reports `address(S)`, `webrtc` or `none`; `webrtc` only for a party whose session with this layer runs over the rendezvous server's WebSocket (GNA ip.tex row "Observed address").
- `punch_webrtc(Key?, Theirs?, Mine)`: "the layer makes a WebRTC peer connection towards Key, binds Mine to its card, and when Theirs is bound, completes the connection" (design §2). Declared `procedure punch_webrtc(Key?, String?, String).`
- Where no layer is bound (REPL, plain tests), `punch_webrtc/3` returns having done nothing and assigns nothing, as `punch_udp/1` does (IGLP "One interface").
- `SimulationNetwork` does not provide the WAN: `webRtcCard` and `punchWebRtc` throw `UnsupportedError`, as `observedPeerAddress` does.
- Nothing is deployed and nothing pushed; the GNA commit stays on its local branch `webrtc-browsers`. Only Dan's VM is ever used for live runs (none in this plan).
- Tests in `networking/` follow `networking/CLAUDE.md` rule 4: a test waits on the event it tests, a Completer the callback completes, `timeout: Timeout.none`; no clock, no poll and no deadline decides a test. Runtime tests follow `seam_predicates_test.dart`'s existing style.
- Stage explicit paths only; never `git add -A`/`.`/`commit -a`. The uncommitted iOS/Android/analysis_options files in the tree are not this plan's: never stage them.

## Review Focus

1. Theirs bound before this side's card is made (the other party was quicker): `'_punch_webrtc'` must not run until Mine is bound; a test binds Theirs first and sees `punchWebRtc` called only after `webRtcCard` completes (Task 3).
2. The layer refuses the card (`webRtcCard` throws `StateError`, e.g. the peer is not known): no abort of the agent, Mine stays unbound, nothing else changes; the peer's pending card falls to its layer's 120 s sweep (Task 3).
3. A present held while waiting, its party `webrtc`, matched by a later `address` party: the held entry keeps a `PeerAddress`, and the match gives both `card` (Task 4, present/present mixed order both ways).
4. A redemption where one is `none` and the other `webrtc`: refused, serial left unused (Task 4).
5. A reply `card(K2, _, _)` naming another key than the one expected in `redeemed/5` and `presented/2`: ignored as a wrong `punch` is (Task 5).

---

### Task 1: Papers, before the code

The papers are the authority the code tasks implement, so they change first (Dan, 2026-12-03: "first change the paper (if needed) THEN change the code"). Tasks 2–6 conform to the text this task writes; where a code task finds the text wrong, the text is amended first, in its own commit, and then the code.

**Files:**
- Modify (repo `/Users/dbachar/git/technion/GLP-Networking-API`, branch `webrtc-browsers`, local only): `sections/ip.tex` §"WAN in a browser" (`\label{sec:ip-browser}`), the words "with one data channel agreed in advance, unordered and never retransmitting": what plan 2 built is one channel per direction, each side opening its own channel labelled `gna`, unordered and never retransmitting, before it makes its offer, and receiving on the channel the other side opens. Comment the old words out with `% Replaced 2026-12-03 (...)`, as the branch's other edits do; never delete prose. The rest of GNA's WebRTC text (`observedPeerAddress → Address | webrtc | null`, `webRtcCard`, `punchWebRtc`, `card(Key, Theirs, Mine)` at the match, six system predicates) is already on the branch (`2935c5d`) and is the authority for Tasks 2–6; read it, and change it only where it disagrees with the design.
- Create: `docs/superpowers/papers/2026-12-03-webrtc-glp-spec-iglp.md` in the GLP worktree: the text proposed to Udi for the two papers not in any repository here, GLP-Spec (appendix-guards, "Networking seam", the catalogue) and IGLP (Definition "Seam Predicates"; Implementation Notes "One interface", "Simulation realisation", "Persistence"), and for the contract `programs/examples/rendezvous/Rendezvous.txt`'s Match. Written as specification, in the papers' own style (read `programs/self.glp:1126-1155` and the kernels' doc comments at `glp_runtime/lib/runtime/body_kernels.dart:1394-1420` for how the existing seam predicates are cited and phrased), stating:
  - `PeerAddress ::= address(String) ; webrtc ; none`; `peer_address/2` reports `webrtc` where the layer's session with the peer runs over the rendezvous server's WebSocket (GNA ip.tex, "Observed address").
  - `punch_webrtc(Key?, Theirs?, Mine)`, declared `procedure punch_webrtc(Key?, String?, String).`: makes this side's card towards Key and assigns Mine to it once the layer gives it; once Mine is assigned and Theirs is bound, completes the connection from Theirs. Mine is assigned without waiting for Theirs. Its clauses, the root's (IGLP), are those of Task 3's Interfaces, quoted from this plan.
  - The two kernels behind it, `'_webrtc_card'(Key?, Mine)` (behind `webRtcCard`) and `'_punch_webrtc'(Key?, Theirs?)` (behind `punchWebRtc`), with the seam's usual precondition aborts.
  - A card the layer refuses: Mine is not assigned, the agent goes on; the other party's waiting card ends at its layer's limit.
  - No layer bound (One interface): returns having done nothing, Mine not assigned. The simulation does not provide it (Simulation realisation), as `punch_udp/1`.
  - Persistence: a restart between the card's request and its arrival leaves Mine unassigned, since no outstanding layer call is saved, and the card would be stale by then anyway; the next present or link makes the match again.
  - The rendezvous agent's answer at the match: `punch(K, Addr)` where both parties have an address, otherwise `card(K, Theirs, Mine)` to both, the two cross-wired (GNA rendezvous.tex, "Reconnection" and "Invitation links").
  - `Rendezvous.txt`, Match: proposed wording "Dave then gives each the address of the other, or, where either is in a browser, each the other's card". The contract file itself is Udi's and is not edited.

- [ ] **Step 1:** Edit `ip.tex`; build the paper as the repo does (`latexmk -pdf main.tex` or the repo's Makefile) and confirm no new LaTeX errors or warnings beyond the branch's baseline.
- [ ] **Step 2:** Write the proposal file, each statement citing the GNA section it rests on and the design section (`docs/superpowers/specs/2026-12-02-webrtc-transport-design.md` §1, §2, §6).
- [ ] **Step 3: Commit** in each repo, explicit paths, messages `WAN in a browser: one data channel per direction, as built` (GNA) and `Papers first: the GLP-Spec, IGLP and Rendezvous text of peer_address's webrtc and punch_webrtc/3, for Udi` (GLP). Nothing is pushed.

### Task 2: `peer_address/2` answers `webrtc`

**Files:**
- Modify: `networking/core/lib/src/models/underlay_api.dart` (`WanApi.observedPeerAddress` → `ObservedAddress?`; define `ObservedAddress`), export it from `networking/core/lib/grassroots_networking_core.dart`
- Modify: `networking/core/lib/src/headless/headless_grassroots_network.dart:492-510` (`_observedPeerAddress`), `:2127`
- Modify: `networking/lib/src/grassroots_network.dart:949-960` (`_observedPeerAddress`), `:5167`
- Modify: `glp_runtime/lib/multiagent/glp_network.dart:360-363` (`observedPeerAddress` → `ObservedAddress?`; define the runtime's own `ObservedAddress`)
- Modify: `glp_runtime/lib/runtime/body_kernels.dart:1418-1470` (`peerAddressKernel`)
- Modify: `programs/self.glp:55-59`, `programs/tests/root_check/univ_typing_root.glp:54-58` (`PeerAddress ::= address(String) ; webrtc ; none.`)
- Modify: `networking/glue/lib/grassroots_glp_network.dart:303`, `networking/glue/lib/headless_glp_network.dart:247` (map the layer's value to the runtime's)
- Modify: every other `GlpNetwork` implementer's `observedPeerAddress` signature: `glp_runtime/lib/multiagent/simulation_network.dart:686`, `glp_runtime/test/multiagent/seam_predicates_test.dart:110`, `glp_runtime/test/multiagent/given_network_test.dart:243`, `glp_multiagent/lib/debuglog/reporting_network.dart:256`, `glp_multiagent/test/helpers/air.dart:208`, `glp_multiagent/test/superapp_update_test.dart:87`, `glp_multiagent/test/superapp_second_start_test.dart:85`, `glp_multiagent/test/debuglog_reporter_test.dart:138`
- Modify: every existing test asserting `observedPeerAddress(...)` equals a String (listed by `git grep -n observedPeerAddress -- '*_test.dart'`): compare against `ObservedAddress.ip('...')`
- Test: `networking/core/test/headless_websocket_test.dart` (extend), `glp_runtime/test/multiagent/seam_predicates_test.dart` (extend)

**Interfaces:**
- Produces (networking core): `sealed class ObservedAddress { const factory ObservedAddress.ip(String address); static const ObservedAddress webrtc; }` with value equality on `ip`; `final class ObservedIp extends ObservedAddress { final String address; }`, `final class ObservedWebRtc extends ObservedAddress`. `WanApi.observedPeerAddress(Uint8List pk) → ObservedAddress?`.
- Produces (glp_runtime): the same shape, `ObservedAddress`, `ObservedIp`, `ObservedWebRtc` in `glp_network.dart`; `GlpNetwork.observedPeerAddress(PubKey pk) → ObservedAddress?`. The glue maps one to the other, as it maps `PlaceCentre`.
- Produces (GLP): `PeerAddress ::= address(String) ; webrtc ; none.`

- [ ] **Step 1: Write the failing tests**
  - `headless_websocket_test.dart`: `test('observedPeerAddress is webrtc for a peer whose session is on the server\'s WebSocket', ...)`: after the client's session with the server opens (wait on the existing session-open event), `expect(server.wan.observedPeerAddress(client.getIdentity()), ObservedAddress.webrtc)`; this replaces the existing `isNull` expectation at `:153`.
  - An existing UDP observation test (e.g. `headless_sub_objects_test.dart:115`) now expects `ObservedAddress.ip('127.0.0.1:<port>')`.
  - `seam_predicates_test.dart`: `test("peer_address assigns webrtc where the layer observes the peer over a browser's WebSocket", ...)` with the fake returning `ObservedAddress.webrtc` → the program `go :- peer_address('<hex>', A), emit(A?).` emits `webrtc`; the existing `address(S)` test's fake returns `ObservedAddress.ip(S)`.
  - `seam_predicates_test.dart:855-867` typed-declaration test unchanged (`procedure peer_address(Key?, PeerAddress).`); add a program that matches `webrtc` from `peer_address/2` and type-checks.
- [ ] **Step 2: Run them and see them fail** — `cd glp_runtime && dart test test/multiagent/seam_predicates_test.dart`; `cd networking/core && LIBSODIUM_PATH=… dart test test/headless_websocket_test.dart` (the core command is in the ledger). Expected: compile errors / `null` where `webrtc` is expected.
- [ ] **Step 3: Implement.** Headless `_observedPeerAddress`: a live session on the WebSocket server carrier → `ObservedAddress.webrtc`; a UDP session → `ObservedAddress.ip(observedAddressString(...))`; else null. Flutter profile: the same type, never `webrtc` (it hosts no WebSocket server). `peerAddressKernel`: `ObservedIp(:address)` → `address(S)`, `ObservedWebRtc` → `webrtc`, null → `none`. Update the docs that cite GNA to say "`Address | webrtc | null`".
- [ ] **Step 4: Run** `dart test` in `glp_runtime`; `dart test` in `networking/core` (with `LIBSODIUM_PATH`); `flutter test` in `networking`, `networking/glue` and `glp_multiagent`; `flutter analyze` in `networking` (93 issues is the baseline; no new ones). Expected: all pass. Also `GLP_SECTIONS="RV SG" bash test/run_all_tests.sh` passes unchanged.
- [ ] **Step 5: Commit** the files above, message `peer_address/2 answers webrtc for a party on the server's WebSocket (GNA ip.tex, Observed address)`.

### Task 3: `punch_webrtc/3`, the seam predicate

**Files:**
- Modify: `glp_runtime/lib/multiagent/glp_network.dart` (two abstract methods, doc in the seam comment at `:409`)
- Modify: `glp_runtime/lib/runtime/body_kernels.dart` (register `'_webrtc_card'/2` and `'_punch_webrtc'/2` beside `:153-156`; two kernels beside `punchUdpKernel`; the seam comment at `:1394` says six predicates)
- Modify: `glp_runtime/lib/multiagent/mad_context.dart` (`webRtcCard`, `webRtcCardSink`, `deliverWebRtcCard`, `punchWebRtc`)
- Modify: `glp_runtime/lib/multiagent/agent_runtime.dart` (event `_WebRtcCard`, the sink set in `_setUpProgram` beside `publicAddressSink` `:748-752`, cleared in `dispose` `:1673-1678`, bound in `_bind` `:1259-1309`)
- Modify: `glp_runtime/lib/analysis/type_checker/root_scope.dart:161-164`, `glp_runtime/lib/compiler/certification.dart:30-53` (the new root procedures and kernels, as `punch_udp/1` and `'_punch_udp/1'` are listed; the root's private helpers as the root's other helpers are)
- Modify: `programs/self.glp` (declarations beside `:524-527`; clauses in the NETWORKING SEAM section `:1126-1155`), `programs/tests/root_check/univ_typing_root.glp` (the same)
- Modify: `glp_runtime/lib/multiagent/simulation_network.dart` (both throw `UnsupportedError`), every test fake listed in Task 2 (`webRtcCard` → `Future.error(UnsupportedError(...))` or a recorded fake where the test needs it; `punchWebRtc` likewise), `glp_multiagent/lib/debuglog/reporting_network.dart` (delegate)
- Modify: `networking/glue/lib/grassroots_glp_network.dart`, `networking/glue/lib/headless_glp_network.dart` (to `wan.webRtcCard(pk.bytes)` / `wan.punchWebRtc(pk.bytes, card)`; the Flutter adapter through `_wan('webRtcCard')` as the others)
- Test: `glp_runtime/test/multiagent/seam_predicates_test.dart`, `glp_runtime/test/compiler/certification_test.dart:58-62`, `glp_runtime/test/multiagent/simulation_network_test.dart:507-529`, `networking/glue/test/headless_glp_network_test.dart`, `networking/glue/test/grassroots_glp_network_test.dart`

**Interfaces:**
- Consumes: `WanApi.webRtcCard(Uint8List pk) → Future<String>`, `WanApi.punchWebRtc(Uint8List pk, String card) → Future<void>` (plan 2).
- Produces: `GlpNetwork.webRtcCard(PubKey pk) → Future<String>`, `GlpNetwork.punchWebRtc(PubKey pk, String card) → Future<void>`.
- Produces (GLP, `programs/self.glp`), exactly:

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

  Mine is released as soon as the card is made, and the completion waits for both, so neither party's Mine waits on the other's (which would deadlock the cross-wired pair). If the type or SRSW checker refuses this exact text, keep its behaviour (Mine bound at once; `'_punch_webrtc'` only after both) and record the change in the report.

- [ ] **Step 1: Write the failing tests** (`seam_predicates_test.dart`, with `_SeamNetwork` gaining `webRtcCard` returning a test-controlled `Completer<String>` per key and `punchWebRtc` recording `(hex, card)`):
  - `test('punch_webrtc binds Mine to the layer\'s card and hands Theirs to the layer once both are bound')`: run `go :- punch_webrtc('<hex>', T, M), emit(M?), give(T).` (or the file's existing pattern for binding a variable from the test); complete the card Completer with `"card-a"`; `M` emitted is `card-a`; bind T to `"card-b"`; `punched == [('<hex>', 'card-b')]`.
  - `test('Theirs bound before the card is made: punchWebRtc waits for the card')`: bind T first; `punched` is empty; complete the card; `punched == [('<hex>', 'card-b')]` and `webRtcCard` was called before `punchWebRtc` (record order).
  - `test('the layer refuses the card: nothing aborts, Mine stays unbound, nothing is punched')`: the Completer completes with `StateError('not a known peer')`; the goal does not abort; `punched` is empty.
  - The "no layer bound" group (`:1382-1450`): `punch_webrtc` returns having done nothing: `go :- punch_webrtc('<hex>', "card-b", M), send_to_user([returned]).` emits `returned`, and `M` stays unbound.
  - Typing (`:855-867`): `decl('punch_webrtc', 3) == 'procedure punch_webrtc(Key?, String?, String).'`; `punch_webrtc(7, _, _)` refused as not well-typed.
  - `certification_test.dart`: the root contains `punch_webrtc/3` and the kernels list contains `'_webrtc_card/2'` and `'_punch_webrtc/2'`.
  - `simulation_network_test.dart`: `webRtcCard` and `punchWebRtc` throw `UnsupportedError`.
  - Glue (both adapters): `webRtcCard` and `punchWebRtc` pass to the WAN sub-object; on a layer with no WebRTC engine, `webRtcCard` completes with `StateError` (the WanApi contract).
- [ ] **Step 2: Run and see them fail** — `cd glp_runtime && dart test test/multiagent/seam_predicates_test.dart test/compiler/certification_test.dart test/multiagent/simulation_network_test.dart`.
- [ ] **Step 3: Implement.**
  - `'_webrtc_card'(K?, M)`: abort on a bad key exactly as `'_peer_address'` does (`_seamKey` style); no layer bound → success, M untouched; else `ctx.webRtcCard(pk, writerCell)`.
  - `MadContext.webRtcCard(pk, writer)`: `network.webRtcCard(pk).then((card) => sink != null ? sink(writer, card) : deliverWebRtcCard(writer, card), onError: (e) => _trace(...))` — the template is `_askLayerForPlace` (`mad_context.dart:817-836`). `deliverWebRtcCard` binds the writer to `ConstTerm(card)` with `_bindAndReactivate`; it must run inside an agent cycle so that the global send the binding fires is flushed (`agent_runtime.dart` `_runAndSend`), hence the host event `_WebRtcCard(writer, card)` submitted by the sink, as `_PublicAddress` is.
  - `'_punch_webrtc'(K?, T?)`: no layer → success; else `network.punchWebRtc(pk, theirs)` unawaited, its error traced. `UnsupportedError` thrown synchronously by either layer call → abort, as `punch_udp` does.
  - A watched variable is never registered with a bare `heap.onBind`: the waiting is GLP's guards (an untagged callback makes `saveState` throw, `mad_context.dart:2288-2294`).
- [ ] **Step 4: Run** `dart test` in `glp_runtime`; `flutter test` in `networking/glue` and `glp_multiagent`; the REPL suite `GLP_SECTIONS="RV SG TY" bash test/run_all_tests.sh`. Expected: all pass.
- [ ] **Step 5: Commit**, message `punch_webrtc/3: the seam predicate behind wan.webRtcCard and wan.punchWebRtc (GNA ip.tex, Card, Punch by card)`.

### Task 4: The rendezvous agent swaps cards at the match

**Files:**
- Modify: `programs/examples/rendezvous/rv_agent.glp` (header comment `:1-125`; `SignalReply` `:127-128`; `PendingEntry` `:146-148`; `admit_present` → `match_present` → `find_presented` `:270-470`; `redeem_addresses` → `find_invited` `:398-445`; `complete_rendezvous` `:510-518`)
- Modify: `programs/examples/rendezvous/rv_agent_test.glp` (every test that builds or reads `presented(_, _, Addr, _)` or calls `find_presented`/`find_invited`/`complete_rendezvous` with a String address; new tests below)
- Modify: `test/run_all_tests.sh` Section RV (`:9005-9260`): the new goals and the checks whose expected text changes
- Modify: `networking/glue/test/rendezvous_server_test.dart` only if its GLP test programs match `SignalReply` forms that change

**Interfaces:**
- Consumes: `PeerAddress ::= address(String) ; webrtc ; none` (Task 2); `punch_webrtc/3` is the client's (Task 5), not the server's.
- Produces (GLP):
  - `SignalReply ::= punch(Key, String) ; card(Key, String, String?) ; rejected.` — in `card(K, Theirs, Mine)`, Theirs flows to the party and Mine flows back, so Mine carries the `?` as the reply in `present(..., SignalReply?)` does. If the checker reads the mode the other way, use what it accepts and say so in the report.
  - `PendingEntry ::= presented(Key, Key, PeerAddress, SignalReply?) ; invited(Key, Integer, SignalReply?) ; used(Key, Integer, Integer).`
  - `complete_rendezvous(Key?, PeerAddress?, Key?, PeerAddress?, SignalReply, SignalReply)`: both `address(_)` → `punch(B, AddrB)` to A and `punch(A, AddrA)` to B, as today; otherwise → to A `card(B, CardB?, CardA)`, to B `card(A, CardA?, CardB)`, CardA and CardB fresh.
  - `match_present` passes `address(S)` and `webrtc` on, refuses `none`; `redeem_addresses` goes on where neither is `none`; `find_presented`/`find_invited` carry `PeerAddress` in place of `String`.

- [ ] **Step 1: Write the failing tests** in `rv_agent_test.glp`, each with its expected result in its comment as the file does, and their checks in Section RV:
  - `test45_match_webrtc_first(RA, RB, P)`: alice's present held as `presented(alice, bob, webrtc, _)`, bob's arrives with `address(addr_b)` → `RA = card(bob, X?, Y)` shape and `RB = card(alice, Y?, X)` shape, `P = []`. The check matches `^RA45 = card(bob, X[0-9]*, X[0-9]*)$` and asserts the two replies share their two variables crosswise (print them under `:trace` or as one term `pair(RA, RB)` and match `card(bob, \(X[0-9]*\), \(X[0-9]*\)).*card(alice, \2, \1)` — whichever the REPL prints reliably).
  - `test46_match_webrtc_second(...)`: the mirror order, alice `address(addr_a)` held, bob `webrtc` → both `card`.
  - `test47_match_both_webrtc(...)`: both `webrtc` → both `card`.
  - `test48_match_both_address(...)`: both `address` → `punch` as test 16 (regression: `punch` only when both have an address).
  - `test49_redeem_webrtc(RI, RR, P)`: registered serial, redemption with I `address(addr_i)`, R `webrtc` (given to `redeem_addresses` directly, as test 29 gives addresses) → `RI = card(r, _, _)`, `RR = card(i, _, _)` crosswise, serial marked `used`.
  - `test50_redeem_webrtc_and_none(...)`: one `webrtc`, the other `none` → `rejected`, serial left `invited` (Review Focus 4).
  - Existing tests 1-21, 29-44 updated to the `PeerAddress` form (`presented(alice, bob, address(addr_a), X)`), their checks' expected text updated to match; no test is deleted.
- [ ] **Step 2: Run and see them fail** — `GLP_SECTIONS="RV" bash test/run_all_tests.sh`.
- [ ] **Step 3: Implement** the forms in Interfaces; update the header comment's description of the match and the relay (Reconnection and Invitation links paragraphs) to name `card(K, Theirs, Mine)`, citing GNA rendezvous.tex "Reconnection" and "Invitation links" (branch `webrtc-browsers`). Do not edit `Rendezvous.txt` (the contract is Udi's; Task 6 proposes its text).
- [ ] **Step 4: Run** `GLP_SECTIONS="RV TY" bash test/run_all_tests.sh` and `flutter test` in `networking/glue`. Expected: all pass.
- [ ] **Step 5: Commit**, message `rv_agent: card(Key, Theirs, Mine) to both where either party is webrtc, punch where both have an address (GNA rendezvous.tex)`.

### Task 5: The operating system takes `card(K, Theirs, Mine)`

**Files:**
- Modify: `programs/social/graph/self.glp:192` (`RvReply ::= punch(Key, String) ; card(Key, String, String?) ; rejected.`, its comment `:189-191`)
- Modify: `programs/social/graph/core/links.glp:118-126` (`registered/2`), `:150-156` (`redeemed/5`) and their comments
- Modify: `programs/social/graph/core/reconnect.glp:48-56` (`presented/2`) and the file's process comment (`:5`)
- Modify: `programs/examples/rendezvous/rv_client.glp:85-101` (`handle_reply`) and `rv_client_test.glp` (a card case beside Test 7)
- Modify: `programs/social/graph/core/self.glp` (plays beside `play_reconnect_answered` `:530-542`), `test/run_all_tests.sh` Section SG (`:9630-9690`) and Section RV (client checks)

**Interfaces:**
- Consumes: `punch_webrtc(Key?, String?, String)` (Task 3); `card(Key, String, String?)` in the reply (Task 4).
- Produces (GLP), the clauses' heads and bodies:
  - `registered(card(R, T, M?), []) :- ground(R?) | declare(peer(R?)), punch_webrtc(R?, T?, M).` — no `declare(address(...))`, there is no address.
  - `redeemed(Id, I, card(K, T, M?), [], [msg(person, Id?, connect(I?))]) :- ground(Id?), ground(I?), ground(K?), K? =?= I? | punch_webrtc(I?, T?, M).` — the cold call follows as for `punch`.
  - `presented(K, card(K2, T, M?)) :- ground(K?), K? =?= K2? | punch_webrtc(K?, T?, M).` and `presented(_, card(_, _, _)) :- otherwise | true.` beside the `punch` pair.
  - `rv_client.glp`'s `handle_reply`: `card(K, T, M)` → `declare(peer(K))`, `punch_webrtc(K, T, M)`.
  The exact mode annotations follow whatever Task 4's `SignalReply` settled; the checker is the authority.

- [ ] **Step 1: Write the failing tests:**
  - `core/self.glp`: `play_reconnect_card_answered` (as `play_reconnect_answered`, the server answering `card(bob, "card-b", _)` through a `card_reply/2` beside `punch_reply/2`), and `play_link_card_registered` / `play_link_card_redeemed` driving `registered/2` and `redeemed/5` with a card reply.
  - Section SG checks under `:trace`: `^:punch_webrtc(bob, card-b, X[0-9]*) :- true$` for reconnection; for the link plays, `:declare(peer(...))` then `:punch_webrtc(...)` for `registered`, and for `redeemed` `:punch_webrtc(...)` and the person's `connect(I)`; `check_not` that `:declare(address(` appears in the card plays.
  - Review Focus 5: `presented(alice, card(carol, "c", _))` does nothing — a play whose `:trace` shows no `punch_webrtc`.
  - `rv_client_test.glp` Test 8: `handle_reply` on `card(bob, "card-b", M)` → `:declare(peer(bob))` and `:punch_webrtc(bob, card-b, X…)` under `:trace`.
- [ ] **Step 2: Run and see them fail** — `GLP_SECTIONS="RV SG" bash test/run_all_tests.sh`.
- [ ] **Step 3: Implement** the clauses in Interfaces and update each file's comments where they say a reply is only `punch(K, Addr)`.
- [ ] **Step 4: Run** `GLP_SECTIONS="RV SG G TY APPS" bash test/run_all_tests.sh`; `flutter test` in `glp_multiagent` (the app's programs load these files). Expected: all pass. If the app ships compiled or hashed copies of these programs (e.g. a source-identity or asset bundle that a test pins), regenerate them by the repo's own tool and say which in the report.
- [ ] **Step 5: Commit**, message `links, reconnect and rv_client take card(K, Theirs, Mine): declare the peer, then punch_webrtc/3 (GNA rendezvous.tex)`.

### Task 6: End to end — a browser-like agent and a phone-like agent meet through the rendezvous agent

**Files:**
- Create: `networking/glue/test/rendezvous_webrtc_test.dart`
- Modify: `networking/glue/pubspec.yaml` (dev dependency `webrtc_dart: ^0.25.3`, as `networking/core` has it), its lock

**Interfaces:**
- Consumes: everything above; `HeadlessGrassrootsNetwork(wanCarrier: WanCarrier.websocket, webRtcEngine: …)` for the browser-like agent, `HeadlessGrassrootsNetwork(webRtcEngine: …)` over UDP for the phone-like one, a rendezvous server layer with `rendezvousServer: true, webSocketPort: 0` running `rv_agent.glp` as `rendezvous_server_test.dart` runs it; the engine `WebRtcDartEngine` from `networking/core/test/support/webrtc_dart_engine.dart`, imported by relative path (it is test support, not library code, and `webrtc_dart` must not become a dependency of the shipped packages).

- [ ] **Step 1: Write the test** `test('a browser on the WebSocket redeems a phone\'s link: both get cards, punch_webrtc connects them, and a message passes over the data channel', ...)`, following `rendezvous_server_test.dart`'s setup and its GLP test programs: the phone registers a link (`register`), the browser redeems it (`redeem`); each program, on `card(K, T, M)`, declares K a peer and calls `punch_webrtc(K?, T?, M)`; then the browser sends one message to the phone. Assertions, each awaited on its event (rule 4): the server's `peer_address/2` reported `webrtc` for the browser (observable as the replies being `card`, not `punch`); both layers report `onPeerConnected` for the other on a `wan/` path held by the WebRTC carrier; the phone's agent receives the message. `timeout: Timeout.none`.
  A second test, reconnection: two friends' presents, one browser-like, matched → both connected over WebRTC.
- [ ] **Step 2: Run it** — `cd networking/glue && flutter test test/rendezvous_webrtc_test.dart` (or `dart test` if that is how the glue tests run; follow the package). It fails only where Tasks 2-5 left a gap; if it passes at once, break one link (e.g. comment out `punch_webrtc` in the test program) to see it fail, then restore.
- [ ] **Step 3: Fix** whatever the end-to-end run exposes, in the task that owns it; say in the report which.
- [ ] **Step 4: Run** `flutter test` in `networking/glue`; `dart test` in `networking/core`.
- [ ] **Step 5: Commit**, message `End to end: a WebSocket agent and a UDP agent matched by rv_agent connect over WebRTC through card/3 and punch_webrtc/3`.

---

## Out of scope (later plans)

- The browser's engine and the web build of the layer and the GLP stack: plan 4.
- `programs/tests/live/rv_live_client.glp` and `gds_live_client.glp` (live UDP clients against a real server): untouched; a `card` reply to them would go unmatched, and they never meet a browser.
- The F1 residual of plan 2 (a handshake reply matched to any in-flight handshake whatever connection it came on): its own task, in `NoiseSessionManager`.
- A real phone-to-browser run: the design's play, after plan 4.
