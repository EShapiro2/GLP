# Browsers as Peers (Vouched and Unvouched) Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Let a person on a phone know, befriend and run mini-apps with a person on a web browser.  The browser is either vouched for by its owner's attested phone or unvouched, and is marked as such on every screen.

**Architecture:**
- The operating system's channels (`programs/social/graph/core/channels.glp`) hold an unattested channel in a new `pending` state until its first message proves standing:
  - a vouch signed by a person known here;
  - a direct acquaintance;
  - its own guardian.
- The agent (`agent.glp`) is told the mark and enforces GnW's befriend rule.  It admits only mini-apps whose developer's warranty says `any`.
- The screens (`home.vglp`) show the mark.  The browser app pairs with its guardian by two-way QR.

**Tech Stack:** GLP (typed, §18 of `docs/typed-glp-manual.md`), vGLP for the screens, Dart/Flutter (`glp_runtime`, `glp_multiagent`), the REPL boot harness (`bin/glpc`, `:boot`).

**Spec:** `docs/superpowers/specs/2026-12-11-vouched-browser-design.md`.  Read it in full before any task.

## Global Constraints

- **Branch:** all work on `claude/continue-previous-session-rl29ml` in `/Users/dbachar/git/technion/GLP`.  Push only that branch, and nothing to `main`.
- **Typing:** every GLP procedure written has a declaration with no `_` or `_?` in it (§18; section TY fails otherwise).
- **Staging:** stage explicit paths only.  Never `git add -A`, `.` or `commit -a`.  Never stage `networking/ios/*`, any `android/gradle.properties`, any `analysis_options.yaml`, any `pubspec.lock`, or `glp_multiagent/lib/main_superapp.dart` (an unrelated local edit).
- **Commits:**
  - authored by Dan Bachar;
  - message ends with `Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>`;
  - single subject line.
- **Prose:** never delete prose in papers or docs; keep replaced text in a comment.
- **GLP is not Prolog:** read `docs/glp-cheat-sheet.md`.  Run GLP with `cd glp_runtime && printf '…' | bin/glpc`.
- **Tests:**
  - run named sections only: `GLP_SECTIONS="SG TY" bash test/run_all_tests.sh > /private/tmp/claude-502/s/998645087044/scratchpad/suite-<task>.txt 2>&1`, adding `VG` once `home.vglp` changes;
  - never run the suite at the same time as `dart test` or `flutter test`;
  - tests are never removed.
- **Bugs:** a bug in the runtime or the paper stops the task.  Report it as **Failing goal / Type and procedure declarations / Suspected clause(s)**, with no workaround.
- **Devices:** only Dan's VM `136.108.40.104` as rendezvous.  Never Udi's VPS (162.35.126.126 / peoplesweb.org), and never the `glp-rendezvous` VM.
- **Fixed values from the spec:**
  - the vouch term is `vouch(Ward, Guardian, Expiry)`, Expiry in ms from `now/1`;
  - the default lifetime is 3 600 000 ms, renewed every lifetime/3;
  - the marks read "browser, vouched for by <name>, unverified" and "browser, unverified, nobody vouches for her";
  - the warranty is `publish(Src, Cmp, any)`; the two-argument form is attested-only.

## Review Focus

1. **A browser's message arrives before its vouch** (WebRTC reorders nothing, but a test harness may).  Expected: the link closes, with no partial open and no crash.  Test in Task 3: `pending` link, first message `msg(hi)`, closed.
2. **Alice's phone restarts mid-vouch.**  Expected: her ward list survives the restart through the agent's persisted state, so renewals resume.  Test in Task 5: a guardian whose operating system restarts with `ward(W, Ttl)` replayed resumes renewing.
3. **The same browser is both introduced by Alice and directly known.**  Expected: the vouch path wins and the mark is "vouched".  Test in Task 4.
4. **Two renewals cross with expiry**, a renewal arriving after `wait_until` fired.  Expected: the link is already closed, and the late renewal is ignored with no reopen.  Test in Task 5.
5. **A browser's site data is cleared** (new key).  Expected: the old key's links close at expiry, the new key is a stranger, and nothing leaks across.  Covered by device step 6 in Task 11.

---

### Task 0: Bring the branch up to date and baseline

**Files:** none edited, except merge conflicts.

- [ ] **Step 1:** `git fetch origin && git merge origin/main`.  On a conflict, STOP and report the files.
- [ ] **Step 2:** Run `GLP_SECTIONS="SG TY VG" bash test/run_all_tests.sh > …/suite-baseline.txt 2>&1`.  Record the `PARTIAL Total:` line and every failing check name in the task report.  This is the baseline: later tasks add no failure outside it.
- [ ] **Step 3:** Push the merge.

### Task 1: Paper drafts (papers first)

**Files:**
- Create: branch `draft-unattested-browsers` in `/Users/dbachar/git/technion/GSA-paper-optin`, based on `draft-unattested-optin` 6d7438e, rebased onto GSA `origin/main`.
- Modify there: `sections/appendix-os.tex` ("The channel to a person one knows"), `sections/s6-security.tex` ("Mechanisms" and §8.1's failure model).
- Create: `/private/tmp/claude-502/s/998645087044/scratchpad/audit/gnw-enter.md` (the GnW Enter change) and `…/audit/gpd-warranty.md` (the warranty declaration), as issue texts for udi-shapiro/Grassroots-Audit.

- [ ] **Step 1:** Write the GSA text the spec's "Papers first" item 1 gives.  Keep every replaced sentence in a `%` comment.
- [ ] **Step 2:** Build the paper (`latexmk -pdf main.tex`) and confirm 0 errors and no undefined references.
- [ ] **Step 3:** Commit locally.  **Do not push and do not file the issues:** report to Dan with the diff and the two issue texts, and push or file only on his yes.

### Task 2: The harness reports chosen agents unattested

**Files:**
- Modify: `glp_runtime/bin/glp_repl.dart` (beside `:app`, ~l. 273).
- Modify: `glp_runtime/lib/multiagent/isolate_manager.dart` (`boot`, ~l. 441; `router.onConnectivity`, ~l. 505).
- Test: `test/run_all_tests.sh`, Section SG, after the `sg_attest` block.

**Interfaces:**
- Produces: the REPL command `:unattested <agent> [<agent> …]`, or `:unattested none` to clear the list.  `IsolateManager.boot(…, {Set<String> unattested = const {}})`.  A connection whose *peer* is in the set is reported with a null application.
- An unattested agent's own `self_app/2` still gives the named app, since a browser names its own build.

- [ ] **Step 1: Write the failing check.**  It boots `attest_boot.glp` under `:app TEAM app.grassroots 7` and `:unattested bob`, with this assertion: `check_not "SG unattested: bob unattested, alice adopts no channel and holds no signature" "\[alice\] attestation(" "$sg_unatt"`.
- [ ] **Step 2:** Run `GLP_SECTIONS=SG …`.  Expected: the check fails, because the REPL reports `:unattested` as unknown and the boot runs attested.
- [ ] **Step 3:** Implement the command and the `unattested` parameter.
- [ ] **Step 4:** Run SG again.  Expected: the new check passes, and the baseline is unchanged.
- [ ] **Step 5:** Commit the two Dart files and `test/run_all_tests.sh`.

### Task 3: The pending state and the unvouched (direct) path

**Files:**
- Modify: `programs/social/graph/self.glp`, the types.
- Modify: `programs/social/graph/core/channels.glp`.
- Modify: `programs/social/graph/core/superapp_plays.glp`, a new play role.
- Create: `programs/social/bare_boot.glp`.
- Test: Section SG.

**Interfaces:**
- **Types:**
  - `LinkState ::= wait(Integer) ; open ; pending ; bwait(Integer) ; bare_open ; vwait(Integer, Key, Integer) ; vouched(Key, Integer)`.  `bwait`/`bare_open` are a bare link before and after the version message, and `vwait(V, G, X)`/`vouched(G, X)` a vouched one, G the guardian and X the expiry.  Attested links keep `wait`/`open`, so each later rule can tell the three kinds apart.
  - `KnownHow ::= direct ; via(Key)` and `Known ::= known(Key, KnownHow)`
  - `KnownMsg` adds `vouch(SignedTerm, Integer) ; ward(Integer) ; bare(Integer) ; unvouch(Key)`
  - `OsMsg` adds `ward(Key, Integer) ; unward(Key) ; guardian(Key)`.  `ward(W, Ttl)` carries the lifetime in ms, which is how tests set a short one (my call, recorded in the spec's sense of "a constant of the program": the guardian's agent passes the program constant 3600000).
  - To the agent: `unattested(Key, vouched(Key))`, `unattested(Key, nobody)` and `vouch_ended(Key)`, as `msg(K, Me, …)` on the agent's input.
- **The known set:** `chans` gains a list of `known(Key, KnownHow)`.  It is filled from `os(known(Q))` with `direct`, from `os(via(Q, V))` with `via(V)`, and from the start list with `direct`.  Entries are not removed when a channel is widowed.
- **Clauses:**
  - `adopt_step(no, unattested, K, …)` holds the end as `link(K, Out, pending)`, with the end's messages tagged.
  - A new `pending_step/…` handles the first message on a pending link.

- [ ] **Step 1: Write the failing checks** for `bare_boot.glp`.  `alice` is attested; `pat` is unattested (`:unattested pat`); each knows the other at the start.  The new role `bare` prints each agent message to the person.
  - `boot_same "SG unattested: alice is told pat is unattested, nobody vouching, then knows her" "[unattested(pat, nobody), known(pat)]" "$(boot_person alice "$sg_bare")"`
  - `check_not "SG unattested: a pending link whose first message is not a standing message is closed" "known(pat2)" "$sg_bare"`.  Here `pat2`, also unattested, sends `msg(hi)` first; this requires the play to inject a raw first message, so add a role `rude` that writes it with `send_os(msg(…))` before `bare`.  If that is impossible through the operating system, cover it instead by a direct REPL test of `pending_step/…` with a constructed `found(Out, pending)`.
  - `check_not "SG unattested: an unattested peer never known directly is closed" "known(sam)" "$sg_bare"`.  Here `sam` is unattested and not in alice's start list, and cold-calls a channel to her.
  - `check "SG unattested: a cold call from an unattested sender reaches the agent marked" "unattested(sam, nobody)" "$sg_bare"`.  Here sam's play sends alice an acquaint request.
- [ ] **Step 2:** Run SG.  Expected: the three fail; today the unattested end closes and `unattested(` never appears.
- [ ] **Step 3:** Implement:
  - the types;
  - the known set;
  - the pending state;
  - `bare(V)` accepted iff `known(W, direct)`, giving `bwait(V)` and then `bare_open`;
  - any other first message closes the link;
  - on opening, `unattested(W, nobody)` and then `known(W)` to the agent;
  - a cold call (`net(msg(K, C))`) whose sender `peer_app/2` reports `unattested` reaches the agent after `unattested(K, nobody)`, so the person's acquaint prompt carries the mark before consent (spec, "Meeting and befriending");
  - the sending side sends `bare(V)` first where it has no guardian.  `os(guardian(G))` sets one, and the browser's side sends `version(E)` after its standing message as today;
  - attested peers untouched.
- [ ] **Step 4:** Run `SG TY`.  Expected: the three pass, `attest_boot` and the other SG checks are unchanged, and TY is green.
- [ ] **Step 5:** Commit.

### Task 4: The vouch, signed by the guardian and checked by the peer

**Files:**
- Create: `programs/social/graph/core/vouch.glp`, the pure checks.
- Modify: `channels.glp`, `programs/social/graph/core/self.glp` (export and import of `vouch`), `superapp_plays.glp`.
- Create: `programs/social/vouch_boot.glp` and `programs/social/vouch_cases_boot.glp`.
- Test: Section SG.

**Interfaces:**
- `procedure vouch_check(Signature?, Key?, List(Known)?, Integer?, Verdict)`.
  - Arguments: `signature/2`'s result, the channel's key W, the known set, and `now`.
  - Verdict: `ok(G, Expiry)` or `refused`.
  - It gives `ok` iff the signature is `signed(G, H, vouch(W, G, Expiry))`, `known(G, _)` is in the set, `known(W, via(G))` is in the set, and `now < Expiry`.
  - H: compare it as the reconnection compares the module identity of `attest(PkA, PkB)` (read `reconnect.glp` first; if it does not check H, neither does this, and note that in the clause comment).
- The guardian's side:
  - `os(ward(W, Ttl))` adds `ward(W, Ttl)` to a ward list in `chans`;
  - `from(W, ward(V))` on a pending link, with W in the list, sets `bwait(V)`, the guardian's own link to its ward being a bare one;
  - on opening, it signs `vouch(W, Me, Now+Ttl)` with `sign/3` under `self_key/1`, sends `vouch(S, 0)` on W's link, and sets `wait_until(Now + Ttl/3)` for the renewal (Task 5).
- The ward's side:
  - it keeps the latest `vouch(S, _)` received from its guardian;
  - it sends `ward(V)` first to its guardian and `vouch(S, V)` first to others;
  - with no vouch yet, it holds the end, and sends once a vouch arrives.
- The peer's side: `from(W, vouch(S, V))` on a pending link goes through `vouch_check`.  `ok(G, X)` gives `vwait(V, G, X)` and then `vouched(G, X)`, and on opening tells the agent `unattested(W, vouched(G))` and then `known(W)`.

- [ ] **Step 1: Write the failing checks.**
  - **`vouch_cases_boot.glp`**, one attested agent `bob` whose play signs terms and calls `vouch_check` directly, printing each verdict:
    - `check "SG vouch: a vouch signed by a known guardian, ward introduced by her, unexpired, is ok" "case1 = ok(bob, " "$sg_vc"`.  In-play the signer is `bob` itself, being the only key the play can sign under; its known set holds `known(bob, direct)` and `known(w, via(bob))`.
    - `check "SG vouch: signer not known is refused" "case2 = refused" …`
    - `check "SG vouch: names another ward is refused" "case3 = refused" …`
    - `check "SG vouch: expired is refused" "case4 = refused" …`
    - `check "SG vouch: an unsigned term is refused" "case5 = refused" …`
    - `check "SG vouch: ward known directly, not via its guardian, is refused" "case6 = refused" …`
  - **`vouch_boot.glp`**: `alice` and `bob` attested, `wendy` unattested.  alice and bob are friends at the start (the start list plus a scripted Friendship:1).  alice commits `ward(wendy, 600000)`.  alice introduces wendy to bob (Knowledge:3), and both consent in-play.
    - `boot_same "SG vouch: bob is told wendy is unattested, vouched by alice, then knows her" "[unattested(wendy, vouched(alice)), known(wendy)]" "$(boot_person bob "$sg_vouch")"`
    - `check_not "SG vouch: carol, unknown to bob, introducing wendy is refused" "unattested(wendy, vouched(carol))" …`.  Add a fourth agent `carol`, attested, who knows wendy but not bob.
    - Review Focus 3: wendy also in bob's start list (direct) *and* introduced by alice gives `vouched(alice)`, not `nobody`.
- [ ] **Step 2:** Run SG.  Expected: all fail.
- [ ] **Step 3:** Implement `vouch.glp`, then the three sides in `channels.glp`.
- [ ] **Step 4:** Run `SG TY`.  Expected: the new checks pass and the baseline is unchanged.
- [ ] **Step 5:** Commit.

### Task 5: Renewal, expiry and retirement

**Files:** `channels.glp`, `superapp_plays.glp`, `programs/social/vouch_expiry_boot.glp`; test in Section SG.

**Interfaces:**
- The guardian:
  - at each renewal timer, it re-signs with a new Expiry and sends `vouch(S, 0)` to W;
  - `os(unward(W))` removes W, stops renewal, and sends `unvouch(W)` on every open link.
- The ward forwards each renewal `vouch(S, V)` on every open link.
- The peer:
  - on an open `vouched(G, X)` link, a renewal passing `vouch_check` with the same G advances X;
  - a timer `wait_until(X)` closes the link where the stored X has not advanced, telling the agent `vouch_ended(W)`;
  - `from(G, unvouch(W))` closes W's link at once, with the same message.
- A late renewal after the close is ignored.

- [ ] **Step 1: Write the failing checks** (`vouch_expiry_boot.glp`, the agents of Task 4, Ttl 3000 ms).
  - `boot_same "SG vouch: renewed, wendy stays known past one lifetime" …`.  The play waits 5000 ms by `wait_until`, then sends wendy a text, which reaches her.
  - `check "SG vouch: alice's operating system stopped, bob drops wendy at expiry" "vouch_ended(wendy)" …`.  Use `:cut alice` after the link opens.
  - `check "SG vouch: alice retires wendy, bob drops her at once" "vouch_ended(wendy)" …`.  This runs before one lifetime has passed: assert it in a separate boot with Ttl 600000.
  - Review Focus 4: a renewal delivered after the close does not print a second `known(wendy)`.
  - Review Focus 2: the guardian's `ward(W, Ttl)` is replayed at restart.  Check how core's persistence replays OS commits (the agent's `stateStore`); if it does not replay them, keep the ward list in the agent's persisted state and re-send `ward/2` at restart.  Assert it in a boot with `:restart alice`, if the harness has it; otherwise note the gap in the task report.
- [ ] **Step 2:** Run SG and see the checks fail.
- [ ] **Step 3:** Implement.
- [ ] **Step 4:** Run `SG TY`.  Expected: the checks pass and the baseline is unchanged.
- [ ] **Step 5:** Commit.

### Task 6: No introductions through a browser

**Files:** `channels.glp`; test in Section SG, extending `vouch_boot.glp`.

- [ ] **Step 1: Write the failing check.**  wendy's play asks to introduce bob to carol, and wendy's operating system sends `relay`.  `check_not "SG unattested: a browser's relay is dropped" "known(carol)" "$(boot_person bob …)"`.  Also: a `via(Q, V)` whose V's link is `vouched` or bare is refused.
- [ ] **Step 2:** Run it and see it fail.
- [ ] **Step 3:** On a link in any state but `wait`/`open` (Task 3's types), drop `from(K, relay(…))` and `from(K, relayed(…))`.
- [ ] **Step 4:** Run `SG TY`: pass, baseline unchanged.
- [ ] **Step 5:** Commit.

### Task 7: Befriending a vouched browser needs the guardian's consent

**Files:** `programs/social/graph/core/agent.glp`, `superapp_plays.glp`, `programs/social/ward_befriend_boot.glp`; test in Section SG.

**Interfaces:**
- The agent keeps the marks it was told: `marks` in its host state, a list of `mark(Key, vouched(Key))` or `mark(Key, nobody)`.
- On Friendship:1 involving a W marked `vouched(G)`, at Bob's side:
  - Bob's agent commits `friend(W)` only where G is a friend.  It sends `msg(G, ward_befriend_ask(W, Bob, Consent))` over the friend channel and commits on `Consent = yes`.
  - Alice's agent presents it to her person as "Alice asks: may Bob and your browser W befriend?", the GnW Interface line "Bob: Alice asks that you and her ward Wendy befriend" adapted to the guardian.
  - `no`, or G not a friend: Bob's agent answers the request no, and tells the person `not_a_friend(G)`.
- W marked `nobody`: plain Friendship:1, unchanged.

- [ ] **Step 1: Write the failing checks.**
  - `boot_same "SG ward befriend: bob not alice's friend, refused" "[…, declined(wendy)]" …`
  - `boot_same "SG ward befriend: alice's friend, alice consents, friends" "[…, connected(wendy)]" …`
  - `… "alice declines, refused"`
  - `… "a bare person befriends without anyone's consent"`
- [ ] **Step 2:** Run them and see them fail.
- [ ] **Step 3:** Implement in `agent.glp`.
- [ ] **Step 4:** Run `SG TY`: pass, baseline unchanged.
- [ ] **Step 5:** Commit.

### Task 8: Mini-apps declare that they admit browsers in the warranty

**Files:**
- Modify: `agent.glp` (`warranty_check/8`, `install_step/6`, `invite_step/8`, `invite_signed`, and the join and root handshakes).
- Modify: `programs/social/graph/self.glp` (`App ::= app(Constant, Module, String, AppStatus, Participants)`, `Participants ::= attested ; any`).
- Modify: the tool or play that makes `.glpw` warranties.  Find it with `git grep -n "publish(" -- programs tools`, and add the optional third argument.
- Test: Section SG, a boot with `pingapp` warranted both ways.

**Interfaces:**
- `warranty_check` accepts `publish(Src, Cmp)`, giving `attested`, and `publish(Src, Cmp, any)`, giving `any`.  The value goes into the registry.
- An invitation to or from a peer marked unattested:
  - with `attested`, it is refused at the sender's agent, and the person is told `not_admitted(App, K)`;
  - at the receiver, an offer from an unattested peer for an `attested` app is declined, and its end closed.

- [ ] **Step 1: Write the failing checks.**
  - `boot_same "SG mini-app: a pingapp warranted any runs between bob and a vouched browser" …`
  - `boot_same "SG mini-app: an attested-only pingapp is refused, the person told not_admitted" …`
  - The existing coins and dated boots (`coins_swap_boot.glp` and others) stay green, being attested-only.
- [ ] **Step 2:** Run them and see them fail.
- [ ] **Step 3:** Implement.
- [ ] **Step 4:** Run `SG TY APPS`: pass, baseline unchanged.
- [ ] **Step 5:** Commit.

### Task 9: The marks on the screens

**Files:** `programs/social/graph/core/home.vglp`, then recompile `home.glp` with `glpc :emit`, never editing it by hand; `home_ui.glp` if it renders the person list.  Test in Sections SG and VG.

**Interfaces:**
- home keeps `mark(K, By)` from `msg(agent, person, unattested(K, By))`, and drops it on `vouch_ended(K)`.
- Every line naming K appends the spec's text:
  - ", browser, vouched for by <G>, unverified"; or
  - ", browser, unverified, nobody vouches for her".
- Bob's introduction prompt for a ward reads "Alice introduces her browser W": the introducer's agent marks it, knowing W is its ward.
- A mini-app that is not admitted shows "<App> is not available with <K>: it needs attested peers".

- [ ] **Step 1: Write the failing checks** on the person's view in a boot (as `naf_boot`'s `boot_person` lines).  `check "SG screens: bob's contacts show wendy vouched by alice" "wendy, browser, vouched for by alice, unverified" …`, and the same for `nobody`.
- [ ] **Step 2:** Run them and see them fail.
- [ ] **Step 3:** Implement, then `:emit`.
- [ ] **Step 4:** Run `SG VG TY`: pass, baseline unchanged.
- [ ] **Step 5:** Commit `home.vglp`, `home.glp` and the tests.

### Task 10: Pairing in the apps

**Files:**
- `glp_multiagent/lib/main_web.dart`: show the browser's key as a QR code and as text; scan the guardian's code; persist `guardian` in local storage; send `guardian(G)` on start.
- `home.vglp`: the act "Make this browser my ward", taking the scanned key.  It commits `known(W)` and `ward(W, 3600000)`.
- The phone's screen: show the phone's own code for the browser to scan.
- Reuse the QR widgets of GNA's demo (`networking/lib/main_web.dart`).
- Test: `flutter test` in `glp_multiagent`, one widget test each for the browser showing its code and for `guardian` restored after a reload.  Run it apart from the suite.

- [ ] **Step 1:** Write the two widget tests, and run them to see them fail.
- [ ] **Step 2:** Implement.
- [ ] **Step 3:** Run them: pass.  Run `flutter build web` and confirm it succeeds.  Restore any file Flutter rewrote that Global Constraints forbids staging.
- [ ] **Step 4:** Commit.

### Task 11: The device test

**Files:** create `phones/plays/p4-vouched-browser.md`, the record, in the style of `phones/plays/p3-browser-phone-wan.md`.

- [ ] **Step 1:** Build and install the app on Pixel Alice and Pixel Bob, and serve the web build.  Everything goes through `136.108.40.104` only.
- [ ] **Step 2:** Run the spec's device steps 1 to 6 in order, with a test build whose guardian passes `ward(W, 120000)`.  Record each step's screen text and its verdict.  On a failure: STOP, write the bug report form, and do not patch around it.
- [ ] **Step 3:** Commit the record, with no logs.
- [ ] **Step 4:** Push the branch, and report to Dan with the record's verdicts.
