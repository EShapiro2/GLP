# Handoff 2026-12-15: companion claim 3, and the p3 steps over BLE and over the WAN, on two Pixels
<!-- Replaced 2026-12-15 (the WAN steps added): "# Handoff 2026-12-15: companion claim 3 and the p3 steps over BLE, on two Pixels" -->

## Where

- Repo: `/Users/dbachar/git/technion/GLP`, branch `claude/continue-previous-session-rl29ml`, base commit
  `1bffacac0`; the p5 records and the first version of this handoff are `4429801fe`, the WAN record is `fbb2a32cb`,
  and this update is committed on top of it.
<!-- Replaced 2026-12-15 (the WAN record and this update committed since): "Repo: `/Users/dbachar/git/technion/GLP`,
  branch `claude/continue-previous-session-rl29ml`, base commit `1bffacac0` (this handoff and
  `phones/plays/p5-companion.md` are committed on top of it)." -->
- The APK on both phones was built from worktree `/Users/dbachar/git/technion/GLP-worktrees/companion-on-main`, branch
  `companion-on-main` at `659554b42` (GNA decision 50; 9 commits ahead of `main`, 49 behind).  Pushed to origin at
  `659554b42`; no pull request.
  APK sha256 `1b6fbe92c1758dc126ec47283962704b172ed1be1da73b1ddc244df9cc04824a`.
<!-- Replaced 2026-12-15 (Dan: companion-on-main is now pushed): "(GNA decision 50; 9 commits ahead of `main`, 49
  behind, **not pushed**)." -->
- Phones: P1 = Pixel 10 Pro `56261FDCH00B50`, P2 = `55281FDCH002QK`.  Rendezvous: Dan's VM `136.108.40.104:9516`.
- Networks at the end of the WAN run: P1 on an iPhone's hotspot, "Infinite Power" (172.20.10.10, public 176.0.63.176,
  a symmetric NAT); P2 on "Villa Bernadotte" (192.150.0.222, public 84.164.48.162), whose gateway forwards UDP 55224
  to 192.150.0.222:55224, P2's app port.  Bluetooth is on on both again.

## What changed and why

- `phones/plays/p5-companion.md`: two records appended.
  - **Claim 3 (Grassroots-Audit #271).** An approval in Grassapp authorizes only the act it displays.  The companion
    proposed "pay 1"; Grassapp's form showed P2's full key and the amount 1; one Send moved exactly 1 coin.  A second
    proposal (5) only filled the form, and nothing was sent.  PASS.  For a clean slate, Grassapp's data was cleared and
    the app reinstalled on both phones, with Dan's approval.  New identities: P1 `f345221973ab…367be`, P2
    `cadd0f2eac1a…24127`.
  - **The p3 steps over BLE alone.** P1 had no network.  A "message each way" was a 1-for-1 Coins swap started on
    each phone.  Baseline, the loss (P1's Bluetooth off for 30 s, the session back 6 s after it came on), and Grassapp
    on P2 in the background for 60 s all PASS.  Every app message went "Sending via BLE".
- `phones/plays/p3-browser-phone-wan.md`: one record appended, "2026-12-15, the Grassroots App, two phones on two
  networks with Bluetooth off".  Approved by Dan: Bluetooth off on both, four 1-for-1 swaps, P1's Wi-Fi off for 30 s.
  - Before the gateway forwarded P2's app port, no packet crossed: each phone dialed the other's public address and
    no handshake was answered, as on 2026-12-09.
  - With the forward: a message each way PASS (two swaps, each card within 2 s), and the reconnection after P1's
    Wi-Fi was off for 32 s PASS (the session back 5 s after the Wi-Fi came on, by P1 redialing P2's recorded
    address through the forward, with no rendezvous; then two more swaps).  All 18 app messages went "Sending via
    WAN".
  - Browser to phone (step 3) not run: `659554b42` has no WebRTC transport.
- Findings recorded there, not filed as issues:
  1. Invite to Coins sends nothing after a restored saved state; a fresh install works.
  2. An invite link opened in Grassapp ends in `Rejected | open_link`; only Open place befriends.
  3. Before the friendship, P2 dialled P1 over GATT 42 times in about a minute, each refused by P1's closed trust.
  4. Opening the invite link with a plain VIEW intent sent it to Chrome, which loaded a page from peoplesweb.org once
     (Udi's domain; the `#` fragment is not sent).  Always add `-p com.eshapiro.grassapp`.
  5. While joining the hotspot, P1 ran a Noise handshake with its own key over the LAN for 4 s, until its UDP
     transport restarted.  Not traced.
  6. The app's UDP port changes at every local network change, even on the same Wi-Fi: P2's went from 45742 to
     55224 at 19:48:01 (phone clock).

## Reproduce

Read the records: `sed -n '/## Claim 3 with a coin that moves/,$p' phones/plays/p5-companion.md` and
`sed -n '/^\*\*2026-12-15/,$p' phones/plays/p3-browser-phone-wan.md`.  The helper scripts
(`ui.sh`, `shot.sh`, `fill.sh`, `swap.sh`, `send.sh`, `round.sh`, `approve.sh`, `hold.sh`) and the logcats
(`c4-*`, `c5-*`) are in the session scratchpad `/private/tmp/claude-502/s/998645087044/scratchpad/p5/`.  The WAN
run's scripts (`await.sh`, `yes.sh`), marks and logcats (`w-<serial>.log`) are in
`/private/tmp/claude-502/s/765768083124/scratchpad/p3wan/`.  Either may be gone; the scripts are short and can be
rewritten from the records.  A swap: tap the Swap chip by its bounds from `ui.sh`, then
`swap.sh <serial> <friend> <give issuer> <want issuer>`, `send.sh <serial>`, `await.sh <tag> <approver>` and
`yes.sh <tag> <approver> <initiator>`.

## Test state

There were no code changes, and no suite was run.  Phone results: claim 3 PASS (2 of 2 checks); BLE p3 steps PASS (3
of 3: baseline, loss, background); WAN p3 steps PASS (2 of 2: a message each way across two networks, and the
reconnection after a loss); browser to phone not run.  Ten swaps that day, six over BLE and four over the WAN, all
"Swap done" on both phones.  The phones are friends, both in Open place, and Coins is open.  Holdings: P1 5 own + 4
of P2's; P2 1 own + 5 of P1's.

## Open question

Which build the phones need for p3 step 3 (browser to phone across two networks).  `659554b42` has decision 50 and
no WebRTC transport; `claude/continue-previous-session-rl29ml` has the transport (`d595f9deb`) and not decision 50
(112 commits of `companion-on-main` are not in it).  Dan had this asked of the GLP-NET session on 2026-12-15 at
18:04 UTC, with two more questions: whether the web app on the VM (deployed 2026-12-08) needs redeploying, and
whether the step is worth running while `programs/social/graph/core/channels.glp:226` closes the channel to an
unattested browser.  Installing a new APK restarts Grassapp, so P2's port changes and Dan must move the gateway's
forward.

GLP-NET's answer, the same day: no branch has both decision 50 and WebRTC (checked here too: `origin/main`
`f81efc5e3`, `ble-leg-identity`, `companion-on-main` and `webrtc-transport` lack one or the other).  The only
candidate is a new branch merging `companion-on-main` into `claude/continue-previous-session-rl29ml`, about 112
commits against 80, with conflicts expected in `networking/`; GLP-NET has not made it.  The VM's web app should
interoperate with such a merge if its WebRTC carrier is unchanged; otherwise redeploy with
`networking/glue/deploy/staging/deploy.sh`, `services.json` naming only Dan's VM.  GLP-NET recommends not running
the step now: it would repeat the 2026-12-08 result (the channel closed to the unattested browser) across two
networks, and show only whether a WebRTC pair forms across the two NATs with no relay, which likely needs the
forwarded port again.  So Dan decides: make the merge for that alone, or wait for the unattested-browsers work.
Nothing is built until he does.

Dan decided, the same day (GLP-NET relayed it; Dan confirmed it in this session's chat: "Yes, do it in subagents"):
merge `companion-on-main` (`659554b42`) into `claude/continue-previous-session-rl29ml` in a new worktree,
`/Users/dbachar/git/technion/GLP-worktrees/companion-webrtc-merge`, and push the result to that branch after the
networking tests (`flutter test` in `networking/` and `networking/glue`, `dart test` in `networking/core`) and
`glp_runtime`'s `dart test`; then execute `docs/superpowers/plans/2026-12-11-unattested-browsers.md` by subagents.
A dry run (`git merge-tree --write-tree`, tree `9aacf334f`) gave 5 conflicting files, 6 hunks, each mechanical:
three comments in `glp_runtime` (`root_scope.dart`, `certification.dart`, `glp_network.dart`), keeping both texts;
the handshake resend limit in `networking/core/.../headless_grassroots_network.dart`, keeping decision 50's
`attempt >= 4` with its paper comment and the WebRTC side's `!_started`; and two in
`networking/lib/src/grassroots_network.dart`, keeping `_resetRendezvousLogSuppression` (no backoff) with
`_endIpSession`, and both decision 50's `besideSession` test and the WebRTC side's `_refusesOnWebRtcPath`.  The merge
is not in `/Users/dbachar/git/technion/GLP` because that checkout holds an uncommitted change to
`glp_multiagent/lib/main_superapp.dart` (a `GLP_TRACE` hook, not ours) that the merge also touches.  At the 1st
compaction of this session the merge had not started.  The APK build and a redeploy of the VM's web app each wait
on Dan's word.

At the 2nd compaction (2026-12-16, about 17:00 UTC), the state of that work:
- The merge is made in `/Users/dbachar/git/technion/GLP-worktrees/companion-webrtc-merge`, local branch
  `companion-webrtc-merge`: `cb5b3986b` merges `companion-on-main` with the conflicts resolved as above, and
  `64a765160` merges `origin/main` (`f81efc5e3`; three comment conflicts).  Neither is pushed.  Origin's
  `claude/continue-previous-session-rl29ml` has since moved to `7a31786eb` (GLP-NET's iPhone records), which the
  merge must take in before it is pushed; never force.
- Tests on the merge: `flutter test` in `networking/`, 653 passed, none failed.  In `networking/glue`, 28 passed,
  then `test/rendezvous_server_test.dart` hung at its 4th test ("a link made by invite_link on one phone ... both
  punch, and the two befriend"), printing only "Peer updated: ... via wan" lines: for 4 h 41 min overnight, and again
  for almost 3 h on 2026-12-16 when it was run alone, both times stopped by hand.  The tests are on the Mac's loopback
  and reach no outside server.  Not yet known: whether the hang is the merge's, or already on `8713d7352` or
  `659554b42`.  `networking/core`'s `dart test`, `glp_runtime`'s `dart test` and the `SG TY VG` sections are not run.
  The ledger and the outputs are in the worktree's `.superpowers/sdd/2026-12-11-unattested-browsers/` (git-ignored).
- The plan's paper task is drafted in the GSA paper's repository, worktree
  `/Users/dbachar/git/technion/GSA-paper-browsers`, branch `draft-unattested-browsers`, commit `38552f1`, local only:
  Dan asked why it would go to that repository, and it is not pushed without his word.
- Dan chose, for the plan: a browser is a ward, and meets a person only by its guardian's introduction, as the spec
  has it.  Neither attestation nor the vouch has a social contract; attestation is a platform assumption of the GSA
  paper (§6.1).  Two issue texts for the papers' owners are drafted in the same ledger directory (`audit/`), not
  filed.
- Phones at 16:56 UTC: P1 has Wi-Fi on and no network; P2 is on "Villa Bernadotte" at −83 dBm.  Bluetooth is on on
  both.  Dan reported the iPhone's hotspot on and the three devices connected.

Later on 2026-12-16 (to about 17:50 UTC):
- **The merge is pushed**: `claude/continue-previous-session-rl29ml` at `cf49483f3` (fast-forward from `e93e46218`),
  holding `companion-on-main`, `origin/main` `f81efc5e3` and the day's phones records.  Tests on it: `networking/`
  653 passed; `networking/glue` 28 + 25 passed and `rendezvous_server_test.dart` hangs at its 4th test (the
  invite_link test); `networking/core` 361 passed, 2 failed (`ip_address_test.dart`); `glp_runtime` 2972 passed, 6
  skipped; `GLP_SECTIONS="SG TY VG"` 1698 of 1698.  The hang and the two core failures are on
  `8713d7352` too, the hang also on `659554b42`: they came with the branches, not the merge, and are not diagnosed.
  To check for the final review: the merged handshake resend guard, `!_started || _udpService == null`, never
  resends after a start with WebSocket only.
- **The plan runs by subagents** from the worktree above, which is now on the pushed branch; the ledger is its
  `.superpowers/sdd/2026-12-11-unattested-browsers/progress.md` (git-ignored).  Task 1 (the GSA paper draft) is local
  only, as above.  Task 2 (`:unattested` in the REPL, `IsolateManager.boot`'s `unattested` set) is `9c1393054`,
  reviewed.  Tasks 3 to 10 follow, one implementer and one reviewer each; Task 11, on the phones, waits for Dan.
- **Phones**: the iPhone's two Coins invitations to P2 were found below the fold, answered yes on P2 with Dan's
  approval, and delivered once GrassApp was launched on the iPhone; each opened a further Coins channel on both
  phones (`phones/plays/p5-companion.md`; posted on Grassroots-Audit #271).  WebDriverAgent was restarted from the
  build in `/private/tmp/claude-502/s/998645087044/scratchpad/wda-src/WebDriverAgent` (`xcodebuild
  test-without-building ... PRODUCT_BUNDLE_IDENTIFIER=co.bachar.wda.runner`); the iPhone's USB tunnel dropped and
  came back with a new address every minute or so, so the client must read `tunnelIPAddress` from `xcrun devicectl
  device info details` at each call.
- **Dan took the iPhone away at about 17:40 UTC**: no hotspot.  P1 has no network; P2 has only "Villa Bernadotte",
  which was unusable at −83 dBm.  The iPhone handoff's "never turn off the hotspot" no longer applies.

At the 3rd compaction (2026-12-16, evening):
- **Task 3 is complete and pushed**: `claude/continue-previous-session-rl29ml` at `c08c2f7f2` (Task 3 `9ed5ef687`,
  its one fix round `c08c2f7f2`).  An unattested peer is held `pending`; a browser known directly sends `bare(V)` and
  then its version, and its messages reach the person only after `unattested(K, nobody)` and `known(K)`; every cold
  call from an unattested caller is marked.  `GLP_SECTIONS="SG TY"` 198 of 198 (20 known red); `N2 N3 N4 APPS G` 552
  of 552.  Parked for Dan and the final review: the mark of a cold call rests on the key the caller names; bob's
  place was opened in the play so that sam's cold call reaches him (the spec is silent on a closed receiver).
- **Task 4 (the vouch) is in progress** in the merge worktree `/Users/dbachar/git/technion/GLP-worktrees/
  companion-webrtc-merge`, nothing committed yet (its work in the tree and in the workspace's `t4-wip.patch`).  Ruled:
  `vouch_check` goes in `channels.glp`, with no `vouch.glp`, so Task 3's direct test of `channels.glp` still loads it.
  The ledger lists the minor findings deferred to the final review.
- **The phones are offline** (no hotspot), so Task 11 waits for Dan and a network.

On 2026-12-17:
- **Task 4 (the vouch) is complete and pushed**, with two fix rounds (`1cf507539`, `afd0897f4`, `34f5a5471`).  The
  review found that a refused browser redialled the refusing phone without end whenever its key sorted first (the
  plays had passed only because "wendy" sorts last).  Dan approved three rules, now in the design
  (`docs/superpowers/specs/2026-12-11-vouched-browser-design.md`, commits `87ac26672` and `d7cb6079f`): a phone sends
  its version message to a browser only after accepting it; a browser does not remake a link that closed before the
  phone's version arrived; at an introduction between a phone and a browser, the phone makes the channel.  Dan
  rejected holding a vouch that arrives before its introduction (any acquaintance's wards could occupy the phone).
  A browser takes no ward and signs no vouch.  `GLP_SECTIONS="SG TY"` 228 of 228 (20 known red); `N2 N3 N4 APPS G`
  552 of 552.
- **Dan's proposal** that a guardian's vouch name its browser's version is Grassroots-Audit #285, with its pros and
  cons; nothing is built for it.
- **Next, decided by Dan:** Tasks 5 to 10 by subagents, then the end-to-end tests on both Pixels and a browser on the
  Mac that needs no further permission.  Dan approved building the APK from the branch (`services.json` naming only
  `136.108.40.104`, restored after; the repository's copy names Udi's VPS) and installing it over Grassapp on both
  Pixels, and serving the web build from the Mac, with no redeploy of the VM.  Both Pixels are on "Infinite Power"
  (P1 `172.20.10.10`, P2 `172.20.10.9`) with internet; the Mac is on another network (`192.150.0.237`).
<!-- Replaced 2026-12-15 (answered by Dan: P1 went on the hotspot "Infinite Power"): "How to put P1 on a second
internet path for the WAN steps (a message each way, a reconnection after a loss, browser to phone), since P1 has
neither Wi-Fi nor cellular service.  Dan must provide the network (a hotspot, for example)." -->
Also undecided by Dan:
<!-- Replaced 2026-12-15 (Dan: companion-on-main is pushed, no pull request): "- pushing `companion-on-main`;" -->
- the webrtc-browsers GNA duplicates of decisions 49 and 50;
- whether to file findings 1 to 3 as issues;
- #267;
- the rendezvous no-retry bug;
- the stage-5 measurement.
<!-- Replaced 2026-12-15 (Dan: execute it by subagents, after the merge): "- the stage-5 measurement;
- executing `docs/superpowers/plans/2026-12-11-unattested-browsers.md`." -->

At the 4th compaction (2026-12-17, later):
- **The timer fix is complete and pushed**, as a step Dan added before Task 5 ("Fix it on this branch"):
  `90171175a` and `ecf2f621a`, reviewed twice, no Critical or Important finding.  A fired `wait_until` is now an
  event of its agent's (in the REPL harness and in AgentRuntime; while the app is suspended it is applied at
  resumption).  A REPL boot that depends on timers names its settle horizon, `:timers <ms>`, measured from the settle
  call; with none, settle waits for no timer, so every existing play is unchanged.  At a restart a restored wait is
  re-armed from its saved deadline, firing at once where it is due (Dan: "if they should fire (current time >= last
  fire + time left or interval) they should fire").  The saved state's format goes from 8 to 9, and a version-8
  state is not read: the Pixels start afresh at the next install (Dan: "Unless I say otherwise, you can ALWAYS do a
  fresh start").  Tests: `MB SG TY N2 N3 N4 APPS G` 839 of 839 (20 known red); `glp_runtime` `dart test` +2978 ~6;
  `glp_multiagent` `flutter test` +320 -3, the same three red at the base (`coins_screen_test`,
  `superapp_screen_test`, `village_market_screens_test`).  `run_all_tests.sh` cannot run Section Q on this Mac: it
  writes to `/Users/udi/Grassroots/tmp` (about line 11796); QD and QF were run directly.
- **A retirement sticks** (Dan: "Bob remembers it"), in the design, commit `5582fd545` (pushed): `unvouch(W, X)`,
  and the peer refuses G's vouches for W expiring at or before X.
- **Task 5** (renewal, expiry, retirement) is being built in `companion-webrtc-merge`, base `ecf2f621a`.
- **Task 5 is complete** (`721ad7bdd`, fix round `06ca571b6`, review clean after one round): the guardian renews its
  ward's vouch every Ttl/3 by one timer per ward, the ward forwards each renewal, each peer keeps one expiry timer per
  vouched link (ended with the link), and a retirement sticks: `unvouch(W, X)` closes the link in any state, the
  larger X is kept on both sides, and Alice keeps a retired ward's record.  `MB SG TY N2 N3 N4 APPS G` 864 of 864
  (20 known red).  Filed for Udi, on Dan's yes: Grassroots-Audit #287 (timers in IGLP), with what it enables for
  the connection model.  For Dan at the final review: a browser can grow a phone's retirement list (a phone accepts
  `unvouch` from any link), and messages from a browser already in flight still reach the agent after
  `vouch_ended`.  Next: Task 6.
- **Task 6 is complete** (`9336ef91e`, review clean, no fix round): on a phone, a browser's `relay` and `relayed` are
  dropped, a `via(Q, V)` over a browser's link is refused (Q is not recorded), a vouch signed by a browser is refused,
  and a browser's `unvouch` is dropped and records nothing.  A link to an attested phone (`wait`, `open`) is never
  read as a browser's.  Where no link to the sender is held, the old behaviour stays (the parked "messages after a
  link closed" cases, for the final review).  `MB SG TY N2 N3 N4 APPS G` 894 of 894 (20 known red).  Next: Task 7.
- **Task 7 is complete** (`c52d4cf5b`, fix round `b63a2e696` and `e64f1ff40`): befriending a vouched browser needs
  its guardian's consent.  Bob's agent asks G over Bob's own friend channel (the controller's reading of the design's
  "over her friend channel with W", asked of Dan, not yet answered) and commits only on G's yes, reading G's
  friendship again at G's yes and at W's yes; where it has ended, nothing is committed and W is sent unfriend.  A
  browser-only person befriends by plain Friendship:1.  `MB SG TY N2 N3 N4 APPS G` 931 of 931 (20 known red);
  `flutter test` +320 -3, the same three red as before the branch's GLP changes (each fails loading a font on this
  Mac, so they test nothing here).  Next: Task 8.
- **Task 8 is complete** (`94b77557a`, fix round `e2bf60b81`): a mini-app admits browsers only where its developer's
  warranty is `publish(Src, Cmp, any)`; `publish(Src, Cmp)` stays attested-only, and the registry entry is `app/5`
  with the value.  A phone refuses an attested-only app with a peer marked unattested when it would invite, when an
  offer arrives, and again at the join (an invite sent before the mark arrived is refused there), telling its person
  `not_admitted(App, K)`.  Not built: the browser's own agent hiding attested-only apps (it does not yet know it is a
  browser; Task 10).  Carried to Task 9: home's `publication/2` signs only `publish(Src, Cmp)`, so the app cannot yet
  publish an `any` app, which the device test's step 3 needs.  `MB SG TY N2 N3 N4 APPS G` 956 of 956 (20 known red);
  `flutter test` +320 -3, the same three.  Next: Task 9.

At the 6th compaction (2026-12-17, evening):
- **Task 7's consent route is approved** (Dan: "This route is good, do it like that."): Bob's phone asks Alice over
  the Bob–Alice friend channel, and nothing the browser sends counts as consent.  It is what Task 7 built.  Still to
  do: the spec's sentence at `docs/superpowers/specs/2026-12-11-vouched-browser-design.md:173` ("The consent request
  goes to Alice over her friend channel with W.") is to be commented out, not deleted, and the approved route written
  beside it.
- **Introducing a ward needs the pairing alone** (Dan: "it should be just pairing no?"): Alice introduces her
  browser W to her friend Bob with no friendship between Alice and W.  `introduce_ward` needs W to be her ward and
  known, and Bob to be her friend; plain `introduce` is unchanged.
- **Task 9 is built, under review** (`82b565e4e`, not pushed until the review is clean): every line naming a
  browser shows its mark; the agent takes `ward(W, Ttl)` and `unward(W)` from its person, writes `os(ward(W, Ttl))`
  and `os(known(W))`, and introduces its own ward by the pairing alone; home serves the ward-befriend and
  not-available cards and an `install_any` request that signs `publish(Src, Cmp, any)`.  `MB SG TY VG N2 N3 N4 APPS
  G` 2497 of 2497 (24 known red; 2468 before); `flutter test` +320 -3, the same three.  Left: the Dart rendering of
  the cards' new words fields; `superapp_screen_test.dart:181` and `invitation_link_test.dart:22` pin a request form
  that already lacked `acquaint` and now also lacks `install_any`.
- **For Udi**, filed on Dan's yes: Grassroots-Audit #288 (GSA: a signed publication declares whether a program admits
  browsers) and #289 (GSC: Guardians Ward acquaint by the guardian's introduction).  For Enter (a ward's device makes
  its own key pair), Dan chose "PR on GLP, plus issue": branch `claude/gnw-enter-ward-key` off `origin/main`
  (`f81efc5e3`), worktree `/Users/dbachar/git/technion/GLP-worktrees/gnw-enter-ward-key`, changing
  `programs/gsc/Guardians.txt` clause 1 (contract and pragma) and the 186 files derived from it.  The contract
  sections before the change took 1 h 35 min; the run after it waits for Task 9's runs.  Then the pull request on
  EShapiro2/GLP, then the Enter issue pointing at it (Dan already approved filing it).
- The iPhone hotspot "Infinite Power" is gone (Dan took the iPhone).  Ask Dan which networks the phones use before
  the device test.
- **Task 9 is complete** (`82b565e4e`, fix round `f0e0abf1e`, review clean after one round): the invitation and
  introduction cards now name a friend by her current mark, so a vouch that ends shows "nobody vouches for her" there
  too.  `MB SG TY VG N2 N3 N4 APPS G` 2506 of 2506 (24 known red).  The spec now has the approved consent route and
  the pairing-alone introduction, the old sentence kept in a comment.  Next: Task 10 (the browser's own app: pairing,
  its code, its guardian kept in local storage; home's ward act).
- **Test runs may overlap** (Dan, 2026-12-17: "yes, run them in parallel"): suite runs of the REPL and contract
  sections in separate worktrees run side by side; `flutter test`, `dart test` and any run with Section Q stay
  alone.
- **For Udi, through Grassroots-Audit issues** (Dan, 2026-12-17: "if you need input from Udi, the way to do it is to
  open issues on the audit repo according to the format we agreed", the format of #285), each filed only on Dan's
  yes: IGLP's "Event-driven execution" needs a fired timer among an agent's events, and its "Persistence", What is
  saved, each wait's deadline.
- Deferred to the final review: the Flutter tests' harness (`glp_multiagent/test/isolate_agents.dart`) does not
  count a fired timer as work; the other minor findings are in the ledger.

At the 7th compaction (2026-12-17, 18:56 UTC):

- **The Enter pull request is open**, EShapiro2/GLP#266 (base `main`, not a draft): Sections GSC, CAS and GCE gave
  2103 tests, 1948 passed and 155 failed, the same before and after; all 155 already fail on `main`.  Its issue is
  filed, Grassroots-Audit #290, pointing at the pull request and at #289.  Written in both, for Udi: the Calculus's
  own copy of Guardians still has the old Enter, which `adopt.py --write` would print back, and 13 records still
  quote it.
- **No answer from Udi's side since 2026-12-13** on any of Dan's open items (checked 18:56 UTC): pull requests
  #225, #256 and #266; Grassroots-Audit #285 and #287 to #290; GLP issues #206 to #227 and #250 to #255.  The last
  were #240 (Relay) merged on 2026-12-13 with Udi's approval, and GW's answer on #271 the same day: Udi has not
  approved moving where the Grassroots Browser runs, and a web contract comes first.
- Task 10 is being built in the merge worktree, base `149ebad69`.
- **Task 10 is complete** (`f75dde854`, fix round `973051a0a`, review clean after one round).
  - The browser shows its code and scans its guardian's; it keeps the guardian in local storage and tells its agent `browser`, `guardian(G)` and `known(G)` as the person's acts, which the agent forwards to the operating system.  The phone shows its own code and offers "Make this browser my ward"; home offers to introduce each ward to each friend; a browser offers only `any` apps.
  - The fix: a browser's agent takes no ward (the anti-goal "a browser vouches for anyone"), and the pairing steps are quoted verbatim, the browser's `known(G)` marked as a reading of step 6.
  - `MB SG TY VG N2 N3 N4 APPS G` 2531 of 2531 (24 known red); `flutter test` +327 -3 before the fix, the same three font reds; `flutter build web` builds.
  - Deferred to the final review, among the 12 minors in the ledger: the phone leaves My code right after the ward is confirmed, though spec step 2 has the browser scan it then.
- **Nimrod's Grassroots-Audit #282** (a person accepts a device without proof of its app, `os(vouch(K))`, on `nimrodtalmon/GLP-nimrod` at `efb8f594c` and `72bf81891`) overlaps this design in the same clauses, and uses the name `vouch` for another thing.  On Dan's yes a comment comparing the two is posted there (issuecomment-7818627463).
- Next: Task 11, the device test.  Ask Dan which networks the phones use first (no hotspot).

## Do not

- Never use Udi's VPS (162.35.126.126 / peoplesweb.org); only `136.108.40.104`.  Never touch the glp-rendezvous VM
  (us-east5-a).  For a build, set `services.json` to Dan's VM only, and restore the file afterwards.
<!-- Lifted 2026-12-17 (Dan: "You can also clear or uninstall Grassapp with adb, and you can also press Back in it"):
- Never clear Grassapp's data or uninstall it on the Pixels without Dan's explicit approval for that task.
- Never press Back in Grassapp (it destroys the activity and the agent loses its unsaved state).  Use Home, then
  `monkey -p com.eshapiro.grassapp -c android.intent.category.LAUNCHER 1`.
-->
- Grassapp may be cleared, uninstalled with adb, or started afresh, and Back may be pressed in it (Dan, 2026-12-17);
  Back still loses the agent's unsaved state.
- No Coins payment or swap without Dan's approval of the exact moves.
- No backoff in connection establishment unless the GNA paper specifies one; no change to
  `grassroots_bluetooth_layer`.
- Do not stage `glp_multiagent/lib/main_superapp.dart` (not ours), `networking/ios/*`, `gradle.properties`,
  `analysis_options.yaml` or `pubspec.lock`.  Never use `git add -A`.  Logs are never committed.
- Push only to `claude/continue-previous-session-rl29ml` unless Dan says otherwise.
- Do not expect two phones on these two networks to connect without the gateway's forward: P1's hotspot is
  symmetric.  Before a WAN test, read P2's app port (`UDP transport bound` in logcat, or `/proc/net/udp` for the
  app's uid) and have Dan point the forward at it; do not restart Grassapp on P2 while the forward is needed.
- Do not change a phone's network or Bluetooth without asking Dan first.

## 2026-12-18: after the 8th compaction

**Where.**
- The pairing work is pushed to `claude/continue-previous-session-rl29ml` at `f014135f0`:
  - the merge of the babysitter handoff;
  - Task 10b `9957fb977`, with its fix round `c6b7feba1`;
  - the device records `1a9f831b7`, `3fd00f232` and `2c7454133`.
- The SDD ledger is `companion-webrtc-merge/.superpowers/sdd/2026-12-11-unattested-browsers/progress.md`.

**Done since the 7th compaction.**
- **Task 10b, pairing codes carry GNA's connection cards:** reviewed, fixed, and re-reviewed clean. The phone shows its code only after it has scanned the browser's.
- **The device pairing never connected.**
  - The first rerun had the phones off the Wi-Fi.
  - The second had the Mac on Ethernet while the phones were on "Infinite Power", with no TURN server.
  - Dan then put the Mac on "Infinite Power" (en1 172.20.10.3).
- **GNA-API PR #2 (`ble-leg-session`):** GSA's three rewordings were made in commit `00a56e0`, with the old text kept as LaTeX comments, and a comment was posted (Dan's yes).
- **GLP PR #266** was moved to draft, with a comment that Udi's approved Ward and Guardians texts (Calculus 229669e) delete the sentence it changes. Audit #290 stays open (Dan: "Dont close the issue, if its still relevant").
- **Answers given to Dan:**
  - the 8-hour ANNOUNCE finding on #271 was not withdrawn; only the Coins-invitation findings were;
  - #225's decline reasons, as in the babysitter handoff.

**Decisions (Dan).**
- 2026-12-17: introduction option (a), cards relayed through Alice. Then "yes add the three changes and build them":
  - (i) the OS holds a browser's end until the layer reports it connected;
  - (ii) fresh cards made by Bob and W, relayed through Alice;
  - (iii) Alice's agent tells her OS that the one introduced is her browser.
- 2026-12-18: "browsers should be befriended thru qr codes or invite links that contain also the webrtc card and whats needed to connect. Build it."
- 2026-12-18: #225 is replaced by a tester's-harness pull request, as GSA proposed. The #256 follow-up (a new GATT leg joins only a live PAN session) is a stacked pull request.

**Open.**
- **(i) is blocked by reading.** GLP hears of connections only through `reachable(S)`, which is WAN-only by the spec (`mad_context.dart:1020`). A same-Wi-Fi WebRTC link is LAN on both sides.
  - The p3 invitation link nevertheless befriended a browser and a phone over the LAN on 2026-12-08. The builder is finding out how, to reuse it.
  - If that fails, the fallback is an audit issue to Udi proposing a seam of connections over any underlay (needs Dan's yes to file).
- **Three builders were running at the time of writing:**
  - Task 10c in companion-webrtc-merge: browser befriending by QR code or link, (ii), (iii), and the `?new` bug;
  - the tester harness in `GLP-worktrees/phones-tester-harness`, branch `claude/phones-tester-harness`;
  - the live-session follow-up in `GLP-worktrees/ble-leg-live-session`, branch `claude/ble-leg-live-session`, based on `ble-leg-identity`.
- **Flutter lock:** `flutter test`, `flutter build` and `dart test` take the lock `/private/tmp/claude-502/glp-flutter.lock` (mkdir/rmdir). The rules are in the scratchpad's `shared-rules.md`.

## 2026-12-18: after the 9th compaction

**Where.**
- `claude/continue-previous-session-rl29ml` is pushed at `4841a7a6f`: Task 10c (spec `30531b362`, parts 0 to 3, the p4 record `96de9b04c`, fix round 1 `30341be8e`) and the merge of the handoff.
- GLP PR #267 (https://github.com/EShapiro2/GLP/pull/267), base `ble-leg-identity`, head `claude/ble-leg-live-session`: the central's join gate, `endStaleBleAttachment`, and the router's stale rule. The #271 symptom was not re-run on phones.
- The tester's harness: `GLP-worktrees/phones-tester-harness`, branch `claude/phones-tester-harness`, tip `c633cefb0`, local, NOT pushed. Its PR body is the scratchpad's `harness-review/pr-body.md`.

**What changed and why.**
- Task 10c's part 0 replaces the "connected" signal: each side writes `known` only after a message came over the card-made session, as the invitation-link path already does. No language or seam change, so no audit issue to Udi.
- Browsers are befriended by link or QR code under My code; the rendezvous server swaps fresh cards when a link is redeemed, since a card lives 120 s and a link 1 h.
- Introductions: Alice's agent tells her OS `intro_ward(W, Bob)`; Alice relays fresh cards only between her ward and Bob.

**Test state.** REPL sections `MB SG TY VG N2 N3 N4 APPS G` 2555 passed, 0 failed, 24 known red. `flutter test` +342 -3 (coins_screen, superapp_screen, village_market_screens, as at base). `flutter build web` builds. Review and re-review clean.

**Decisions (Dan, 2026-12-18).**
- "no, leave 225 as it is": #225's public branch is not scrubbed.
- Harness option B, and Forget = `retire(peer(K))`.
- The harness PR is opened "Only after you use it to test the phones."
- At the time of writing both phones are on USB and on "Infinite Power" (Alice 172.20.10.9, Bob 172.20.10.10), and the Mac too (172.20.10.3).

**Next.**
1. The device test (Task 11): pairing, steps 1 to 6, and befriending a browser by link and by QR code.
2. Run the harness's plays on the phones; only then push `claude/phones-tester-harness` and open its PR (needs Dan's yes to the outward step).
3. The final whole-branch review, with every deferred minor of 10b and 10c.

**Open question.** Should a vouched browser that arrives by link be refused, as now, or befriended through its guardian (spec :250)?

## 2026-12-18: after the 10th compaction

**Where.**
- `claude/continue-previous-session-rl29ml` is pushed at `1526b0445`: Task 10d (the Retire card, `32312c1ee`, `fb35d55e6`, `68397228b`), Task 10e (option C, the Befriend button on every known person; merges `a288bf87c`, `bfe473c00`), device records runs 3 to 5 in `phones/plays/p4-vouched-browser.md`.
- The merge worktree `GLP-worktrees/companion-webrtc-merge` is at `1526b0445`. Before a push from it: `git fetch`, then `git merge --no-ff FETCH_HEAD`.
- GLP PR #268 (https://github.com/EShapiro2/GLP/pull/268), the tester's harness, branch `claude/phones-tester-harness`, pushed at `bd0f938a0`. Played on the phones: 1, 2, 3, 6, 7, 8, 9 passed; 4 open; 5 failed (runtime: `_layerCall` catches only `UnsupportedError`, `declarePlace` throws `StateError`); 10 failed (networking: only the lower key dials, `grassroots_network.dart:2202-2208`). Dan: step 5's fault stays in the harness record only.
- GLP PR #267: pushed `f253496f3`, which undoes `2ac6bf9d8`'s session reset (Dan: a reset forces a re-handshake in proximity, which breaks relay). Its updated description, `pr267-body-update.md` in the scratchpad, is NOT posted; it needs Dan's yes.
- Audit #291 filed: "Decision (GNA): a peer has one address per underlay".

**Test state.** At `bfe473c00`: REPL `MB SG TY VG N2 N3 N4 APPS G` 2602 passed, 0 failed, 24 known red; `flutter test` +344 -3 (the three known); the web build builds.

**Decisions (Dan, 2026-12-18).** A vouched browser by link is befriended through its guardian; when Bob does not know the guardian, introduce through the guardian first; the Befriend button on every known person (option C); a peer has one address per underlay; Dan owns the GNA paper; the bench is now on Wi-Fi "MoHo" (Alice 192.150.0.245, Bob 192.150.0.244, Mac 192.150.0.223). Dan allowed deleting the build folders of `companion-on-main` and `phones-tester-harness`; done.

**Open question.** Task 10f, reconnection, stopped for context. Decision 1, Alice and her browser after Alice restarts: A1 re-pair only; A2 the rendezvous reconnection covers guardian and ward (GNA, GSA, `rv_agent`); A3 the networking layer re-signals WebRTC itself (GNA only). Decision 2, Bob and the browser after its vouch expired: B1 (recommended) on a fresh vouch the browser remakes its links to everyone it met through the guardian; B2 the guardian tells Bob; B3 closed until introduced again. Brief and report: `.superpowers/sdd/2026-12-11-unattested-browsers/task-10f-brief.md`, `task-10f-report.md` in companion-webrtc-merge.

**Next.** On Dan's answer: build 10f, review, merge; device steps 5 and 9; the final whole-branch review with every deferred minor (10b, 10c, 10d M1-M8, 10e M1-M15); possibly a separate task for the widowed-channel gap (`widowed_reader/1` unused).

**Do not.** Never use Udi's VPS (162.35.126.126 / peoplesweb.org) or touch the glp-rendezvous VM; no redeploy to Dan's VM without asking; build APKs without `GLP_DEBUGLOG`; every outward message needs Dan's yes.

## 2026-12-19: after the 11th compaction

**Where.**
- `claude/continue-previous-session-rl29ml` is pushed at `a78339648`. Since the 10th compaction: the B1 spec `d38657da2` and code `6f8df0ad6`; the A3 merge `d4644dd1a` (branch `claude/webrtc-resignal` at `a5d94b7d4`, local); Task 10h, the browser keeps the agent's state in localStorage, `5a874d8dd` and fix `141400fee`; device runs 6 and 7 in `phones/plays/p4-vouched-browser.md` (`66583aa2e`, `a78339648`).
- The merge worktree `GLP-worktrees/companion-webrtc-merge` holds four unpushed commits on `a78339648`, the final review's fix wave: `d4722b468` I2 (a closed link's channel no longer reaches the agent), `31bb86929` M2 (a refused page starts no network), `56180bc29` M3 (the spec brought up to date), `101cb009c` M1 (the browser resends Noise message 1 over WebRTC). They await a scoped re-review before the push.
- The GNA paper's A3 amendment: `GNA-worktrees/webrtc-resignal`, branch `webrtc-resignal`, commit `5188d37`, local, NOT pushed (needs Dan's yes).
- The audit issue draft for A3 (decision 51): scratchpad `issue-webrtc-resignal.md`, NOT filed.
- `626ac5504` is deployed on Dan's VM `glp-rendezvous-ws`; the reload fix (10h) is not.

**What changed and why.**
- B1: on a vouch newer than the last one presented, the browser remakes its links to everyone it met through its guardian.
- A3: the browser rings, at every heartbeat, each remembered WebRTC peer it has no connection to; the server relays the ring only for a browser's session. Dan scoped it to browsers.
- 10h: a reload lost the agent's state because the IndexedDB write was abandoned at unload; now written at once to localStorage; an old form is refused loudly, naming `?new` (Dan: "ALWAYS BREAK FAST", no old formats).
- The final whole-branch review (`.superpowers/sdd/2026-12-11-unattested-browsers/final-review.md`): ready with fixes; 0 Critical, 2 Important (I1, I2), 6 Minor.

**Test state.** Fix wave, as its report says (to be checked by the re-review): REPL sections 2615 passed, 0 failed, 24 known red; networking flutter +654; core +384 -2 (the known `ip_address_test.dart`); glue +25; glp_multiagent +344 -3 (the known three); chrome `test/web/` +14; the wasm web build builds.

**Open questions for Dan.**
1. I1: a malformed message (an unbound field) from an admitted browser stalls the phone's whole channel loop. (a) the runtime refuses it (seam, Udi's); (b) a process per link (GSA); (c) accept for the demo and record it in the spec's Risks. Recommended (c), with (a) proposed to Udi.
2. The B1 introduction race: (a) skip a person mid-introduction, or (b) accept the window. Recommended (b).
3. Filing the A3 audit issue on the public audit repository.
4. Redeploying to `glp-rendezvous-ws` after the fix wave (auto mode blocked the earlier attempt).
5. Still from before: posting PR #267's updated description; pushing the GNA branch `webrtc-resignal`.

**Next.** Scoped re-review of `a78339648..d4722b468`; push; finish the branch; a device rerun of what I2 and M1 touch.

**Do not.** Never use Udi's VPS (162.35.126.126 / peoplesweb.org); never touch the student VM `glp-rendezvous`; no redeploy without Dan's yes this time; never convert or support old stored formats; every outward message needs Dan's yes.

## 2026-12-19: after the 12th compaction

**Where.**
- `claude/continue-previous-session-rl29ml` is pushed at `7d4ccf4e7` (from `f4f833d0f`). Worktree `GLP-worktrees/companion-webrtc-merge`, branch `companion-webrtc-merge`, at the same commit.
- GNA paper, `GNA-worktrees/webrtc-resignal`, branch `webrtc-resignal`: `5188d37` pushed; `3dfd382` (decision 52), `36f0184`, `cb963bb`, `8418def`, `7b34306` local, NOT pushed (a push to the GNA repo needs Dan's yes).
- PR #267 (`claude/ble-leg-live-session`) at `5fe715ec1`: the PAN change reverted, as Dan asked.
- Audit issues filed: #302 (A3), #303 (a process per link), #304 (a lost link does not end the Noise session, on any underlay), #305 (`reachable` over every underlay).
- The VM `glp-rendezvous-ws` serves `605b3bb6f`; the same-router and status work is not deployed (both are phone-side).

**What changed and why.**
- Decision 52 (same router): where the layer runs the LAN, a known peer whose WAN address has our own reflected public IP is not dialled over the WAN (Dan: "if we have the same public address we are on the same LAN"). The public IP is kept per address family. Three dial bugs fixed: opening a path is not traffic seen; the known set is protected from the stale-peer sweep; a standing path is reused only at the selected address. Commits `d29695676`..`845b53adc`; review and re-review approved (`same-nat-review.md`, `same-nat-rereview-1.md`).
- Each person's status on Home, read from the agent's own lists (Dan): relationship (Friend / Ward / Known, vouched by G or unvouched; a person's own ward reads "Ward"), link status network first (Not connected / Reachable, no link / Connected, the network part read on the Flutter side until #305), and Vouch ended. The OS tells `unlinked(K)` at every close of an opened link. An agent state saved in an earlier form is fatal, disposes the agent, and names the fresh start ("clear the app's data" / `?new`). Commits `ec81a62ab`..`7d4ccf4e7`; review plus two fix rounds, approved (`status-review.md`, `status-rereview-1.md`, `status-rereview-2.md`).
- Device run 9 (`cce1c61a6`, `23bac99ec`): same router PASS (0 WAN dials or handshake resends between Alice and Bob, run 8 had 186); statuses (a)-(d) PASS on Bob's Home.

**Reproduce.** `cd glp_runtime && bash run_all_tests.sh` (REPL sections), then `cd glp_multiagent && bash tool/sync_glp_assets.sh && flutter test` under the Flutter lock.

**Test state.** REPL sections 2626 passed, 0 failed, 24 known red; glp_multiagent +353 -3 (the known three); networking +664; core +384 -2 (the known `ip_address_test`); glue +25; glp_runtime agent_update + compiled_start +14; wasm web build builds.

**Open questions for Dan.**
1. Part B of device run 9, the tester's harness: merging `claude/phones-tester-harness` conflicts in `glp_multiagent/test/helpers/air.dart`, and `p2-networking-acts` turns Bluetooth and Bob's Wi-Fi off. Both need Dan's yes.
2. Pushing the GNA branch `webrtc-resignal` (decision 52 and after).
3. The GSA Implementation Notes lines for `unlinked(K)`, the Kin fields, the status output and `people_home` (the paper's owner).

**Deferred.** Vouch ended is cleared only by a vouched opening; statuses pile up in Home's saved output; the browser's "state lost" path reports only to the console; the same-router M5 and M7; on the phones, the vouched-by mark stays after Vouch ended and "ping" stays at "Opening ping…" (seen in run 9, not investigated).

**Do not.** Never use Udi's VPS (162.35.126.126 / peoplesweb.org); never touch the student VM `glp-rendezvous`; no `pgrep -f` in a lock's quiet check (it matches its own shell and never releases); no change to a phone's or the Mac's network or Bluetooth without Dan's yes; every outward message needs Dan's yes.

## 2026-12-19: after the 13th compaction

**Where.**
- `claude/continue-previous-session-rl29ml` is pushed at `007d5d58d` (from `7d4ccf4e7`, through `619cfdb46`, `3e8fb357e`, `dbf607272`, `a741c29f1`). Worktree `GLP-worktrees/companion-webrtc-merge`, branch `companion-webrtc-merge`, at the same commit.
- GNA paper, `GNA-worktrees/webrtc-resignal`: pushed `5188d37..7b34306` with Dan's yes (decision 52 and after).
- Local branch `phone-harness-tmp` at `60415e66f`: `claude/phones-tester-harness` merged, the `air.dart` conflict resolved. Kept for the harness; never pushed.
- Audit issues #302 to #305, as before.

**What changed and why.**
- Device run 10 (`3e8fb357e`), the tester's harness: p2-fair-delivery and p2-ble-loss PASS; p2-networking-acts step 6 FAIL (the LAN did not come back for 8.5 min after Bob's Wi-Fi returned); p2-lan-loss steps 2 and 3 FAIL on the "no network" clause (the fingerprint is never null with Wi-Fi off, since the Implementation Notes keep loopback and link-local prefixes, `local_network.dart:172`, `:249`).
- The LAN-return fix (`dbf607272`, `a741c29f1`; review and re-review pass, `lan-return-*.md`). Cause: bonsoir_android 7.1.4 drops a stop sent before Android confirms a registration, so old-port registrations stayed. Fix: a withdrawn registration that completes later is stopped again; Alice's cache is keyed by address, and each handshake goes to every cached LAN address of the peer; a path is not moved mid-handshake; the ` (n)` suffix parse stays, pending Dan.
- Device run 11 (`007d5d58d`, `task-11-report-11.md`): the LAN came back in 6.6 s and 9.1 s on Bob's first two Wi-Fi returns and in 2.9 s on Alice's. On Bob's third it did not come back in 18 min. Suspected (UNVERIFIED beyond the platform dump): Alice's resolution of Bob's withdrawn `(2)` began after its goodbye and never called back, and bonsoir_android resolves one instance at a time for the whole process (`BonsoirServiceDiscovery.kt:53`, `:58`, `:310`, `:320`), so no later instance was resolved. Also: the layer drops discovery update events (`lan_discovery_service.dart:95`), and each Wi-Fi return still restarts the transport twice, putting two registrations on the link.

**Reproduce.** The phone play: `phones/plays/p4-vouched-browser.md`, "Device run 11"; logs in `/private/tmp/claude-502/s/765768083124/scratchpad/t11r11/`.

**Test state.** At `a741c29f1`: networking +674; core +384 -2 (the known `ip_address_test`); glue +25; analyze clean.

**Open questions for Dan.**
1. The ` (n)` suffix: (a) recognise it, with a line in the Implementation Notes (recommended), or (b) take it out.
2. "No network" with Wi-Fi off: (a) leave loopback and link-local out of the fingerprint, keeping them for LAN contact (recommended), or (b) change the play.
3. For information: the multi-address handshake goes into the notes as an informative Decision (GNA).
4. Run 11's stall: fix the hung resolution (a resolution that never returns blocks all others), follow update events, and register once per return.

**Deferred.** Dan postponed the WAN dial before the public IP is reflected again ("not important"). Not yet raised: the ping tab missing after a restart; an extra queued message after a restart; the vouched-by mark after Vouch ended; ping stuck at "Opening…"; p2-networking-acts step 5 (no geofence). Minors in the SDD ledger `progress.md`.

**Do not.** As in the 12th section. Also: disk was 3.0 GB free after run 11, under the 4 GB line; free this session's own scratch before any build. Phone tests, including phone Wi-Fi and Bluetooth toggles a play prescribes, need no permission (restore them after); the Mac's network still needs Dan's yes.

## 2026-12-20: after the 14th compaction

**Where.** `/Users/dbachar/git/technion/GLP-worktrees/companion-webrtc-merge`, branch `claude/continue-previous-session-rl29ml`, pushed at `87dc12b19`; local `214255971` (run 15 record, not pushed). GNA `GNA-worktrees/webrtc-resignal`: `b18279f`..`2c51cf1` local, not pushed (Dan's yes needed).

**What changed and why (since the 13th).**
- Stall fix `e8cb299ed`, `3de6327a9`: a browser whose instance is lost while its resolution is outstanding restarts browsing; moved instances followed. Run 12: 8 of 8 returns, 2.8–5.8 s.
- No network `9c9d40488`, `171ea1522`, `c0966c7a6`: the fingerprint leaves out loopback and link-local; one UDP restart per return. Run 13: p2-lan-loss 5/5.
- Address pruning `b7f6fd9c0`, `9fc248676`, `7afc89931`: an address is dropped after 3 handshake rounds unanswered while the peer answers elsewhere; a peer silent everywhere keeps all; a new address of a peer with no session is dialled at once (Dan's rule). Run 14: 5/5.
- Ping tab `45dced7de`, `7ef3ebea7`, `2bd58b7cb`: the restart refresh reaches every opened mini-app (core/self.glp). Earlier saved state is refused: fresh start needed.
- Save-on-change `6b83b9511`, `87dc12b19`: audit issue #322 (IGLP, pending Udi), filed with Dan's yes; state saved at the end of a cycle that changes it.
- Run 15 (`214255971`, `task-11-report-15.md`): a foreground kill keeps the friends (PASS); ping's tab is back after a restart, empty (PASS); a silent peer's address kept 3 min, LAN back 6.5 s after restart, Wi-Fi returns 3.9 s (PASS). **FAIL: after any restart an Invite is never sent** (no `Sending via`), and the Invite form has no "ping" chip. Before a restart Invites go at once; run 14 (`9fc248676`) sent them after a restart. A regression in `9fc248676..87dc12b19`, most likely the ping-tab or save commits; cause UNVERIFIED.

**Reproduce.** `phones/plays/p4-vouched-browser.md`, "Device run 15"; logs `/private/tmp/claude-502/s/765768083124/scratchpad/t11r15/`.

**Test state.** At `87dc12b19`: glp_runtime +2987 ~6; glp_multiagent +356 -3 (the known coins_screen, superapp_screen, village_market_screens); networking +692; core +386 -2 (known `ip_address_test`).

**Open questions for Dan.**
1. Save-on-change in the browser (`glp_multiagent/lib/main_web.dart:177`): keep on, or phone only?
2. The restart redraw of every opened mini-app: stand, or an audit issue to Udi?
3. Ping (Udi's) ignores the refresh: change it with Dan's approval, or an audit issue?
4. N5: dial a new address at once beside a stale LAN session?
5. Push the five GNA commits on `webrtc-resignal`?

**Next step.** Find the root cause of the Invite after restart (systematic debugging, TDD), fix, review, then a device run.

**Do not.** As in the 12th section. Disk ~4.1 GB; a build drops it to ~2.7 GB; free this session's own scratch. Never run two implementers in one tree.

## 2026-12-23: after the 15th compaction

**State.** This branch held the merges of the Bluetooth fix (`6475e362c`) and of the phones' harness (`69c0638d2`) at the compaction. The phones do not have these merges yet.

**Done since.**
- The proposal Granted Wards is posted, udi-shapiro/Grassroots-Audit issue 337.
- The open pull requests were read again. EShapiro2/GLP 256, 267 and 268 stay open: their work is on this branch and not on `main`, and they are how it reaches `main`. The earlier suggestion to close 267 and 268 is withdrawn.
- GNA: Dan edits the paper in Overleaf himself, so a pull request is not needed for the text. The three edits of GLP-Networking-API pull request 2 are written as find-and-replace text, with GSA's wording of the one sentence it asked for. Each "Find" text occurs once in GNA `main` at `e48a3fb`.
- The edits cite decisions 49 and 50, which are in `docs/decisions.md` only on that pull request's branch. They must reach GNA `main` before the pull request is closed.

**Waits on Udi.** GNA's three edits (then 256 and 267 merge); issues 273, 274, 284, 287, 288; IGLP's 13 marked items on restart after a crash (issue 322).

**Waits on Dan.** The run on phones for expectation 5 of pull request 268; GNA's marked item for issue 305; the marked GNA text for issue 304; `bib.bib` out of GLP-Networking-API pull request 1; whether to close EShapiro2/GLP 225, which 268 replaces, four of its commits not being in 268.

**Do not.** Push the two commits `7eda7f5a5` and `4a1113875` of `companion-webrtc-merge`, or act on issue 322 or on the browser over the WAN: other sessions own them with Dan.

## 2026-12-23: after the 16th compaction

**State.** The code of this branch is unchanged since `69c0638d2`. The phones do not have it yet.

**Done since.**
- The survey on scoring a peer's addresses by delivery is written: `docs/research/2026-12-23-address-scoring.md`. It was written from the code and the literature; nothing in it was measured on a phone.
- udi-shapiro/Grassroots-Audit issue 291 (one address per underlay) is on hold: `peer_address/2` stays as it is until a test on phones shows that a program needs a peer's LAN address.
- GNA, issue 305: the two edits of `sections/system-predicates.tex` are written as find-and-replace text; each "Find" text occurs once in GNA `main` at `e48a3fb`. They are not in Overleaf yet.
- GNA, issue 304: the marked text is written. A session survives lost links and time in the background, and ends when the app restarts; Dan agreed to the restart on 2026-12-23. The text goes to Overleaf after Udi's answer on the three edits of GLP-Networking-API pull request 2, which it rewords.

**Next.** A cloud session implements the scores (GNA decision 45) on a branch of its own, off this one. The order PAN, LAN, WAN stays the default; the scores are there so that the order can be changed later. Its work is reviewed and tested before a pull request into this branch is opened.

**Found by the survey, in the code, not fixed.**
- A message can wait on a dead LAN path while the WAN works: the retries add up to 30 s, and the silence check should end the session at about 20 s.
- Every unreachable known peer with a recorded WAN address is dialled again at each 10 s heartbeat. A limit would have to be stated in the paper (decision 49).
- Any datagram from a LAN address clears its count of unanswered handshakes, before the datagram is authenticated.

**Waits on Udi.** As after the 15th compaction.

**Waits on Dan.** The two edits for issue 305 into Overleaf; the phones, for the test of LAN discovery and of the proposal that friends send each other their LAN address, which is not posted; and what waited on him after the 15th compaction.

**Do not.** As after the 15th compaction.

## 2026-12-24: after the 17th compaction

**State.** The code of this branch is unchanged since `69c0638d2`. Nothing of it is on the phones yet: the tester's app is being built for both, from a local merge of `main` (`4bfd959a9`, which has the geofencing backend) into this branch. That merge is on the local branch `phone-test-harness-on-main` of the worktree `merge-harness-ble` and is not to be pushed.

**Done since.**
- udi-shapiro/Grassroots-Audit issue 305: Dan put the two edits into Overleaf, and a comment on the issue says so. They are not in GNA `main` yet.
- The scores of GNA decision 45 are written, on `claude/optimistic-johnson-1br4lz` at `b7af9d7c9`, ten commits off `8bd175104`, all in `networking/`. The main code is read and no fault is found so far; its tests are not read, and the suites are not run on the Mac yet.

**Next.**
1. `phones/plays/p2-networking-acts.md` with the tester's app on the two Android phones, with Bluetooth off. Above all expectation 5 (places, which EShapiro2/GLP pull request 268 waits on), 6 (the LAN back after Wi-Fi returns) and 10 (reconnection after Remember). Afterwards Bluetooth is turned on again and the normal app is put back.
2. The scores: the tests of `networking`, `networking/core` and `networking/glue` on the Mac, the rest of the review, then a pull request into this branch.

**Open.** Whether friends should send each other their LAN address. Only a run on the network where discovery failed can tell; a run on another network shows only whether LAN discovery works there. The proposal stays unposted until then.

**Waits on Udi and on Dan.** As after the 16th compaction, without the edits for issue 305.

**Do not.** As after the 15th compaction.

### Done the same night

- **Phones.** `p2-networking-acts`, `p2-lan-loss` and `p2-ble-loss` were run with the tester's harness on the two Android phones; each play has a record of 2026-12-24. All pass but step 3 of `p2-lan-loss`, below. Both phones have the normal app again, with Bluetooth and Wi-Fi on.
- **Places on Android.** Two faults, fixed on this branch at `bfba07c47`: the Bluetooth package's manifest capped precise location at Android 11, and a return to the foreground was reported as `entered`. EShapiro2/GLP pull request 268 does not have the fix; a push there waits on Dan. A real crossing is not tested.
- **Scores.** EShapiro2/GLP pull request 271, into this branch, reviewed and tested on the Mac; not run on phones.
- **Open fault.** After Wi-Fi returns, the network identity is read before the IPv6 prefix arrives and changes about 7 s later; the UDP transport restarts and the LAN is lost for about 40 s. Seen twice in two returns. Not fixed.
- LAN discovery and direct traffic work on the network of this run. That says nothing of the network where discovery failed.

### Places in the background, 2026-12-24

- Dan decided that crossings are reported in the background on Android, by the permission "Allow all the time". Implemented on this branch; play and record in `phones/plays/p2-places-background.md`. The app asks once, after a place is declared.
- Location switched off and on again is now told as `unobservable` and `observable`, and watching is taken up again.
- iOS is unchanged, foreground only. GNA's "Geofencing" still says foreground only; Dan has the text to paste.
- `glp_multiagent` `flutter test` +367 -3, the three red of old (`coins_screen_test`, `superapp_screen_test`, `village_market_screens_test`); `networking` +702. The Kotlin has no automatic test.

### Save-on-change withdrawn, 2026-12-24

- Dan keeps IGLP's persistence model: the state is saved at a graceful exit only. `6b83b9511` and `87dc12b19` are reverted on this branch, their test file with them, and audit issue #322 is closed. `glp_runtime` `test/multiagent` +396 ~6; `glp_multiagent` +366 -3, the three red of old.
- After a kill with no save before it: the code restores the state of the last save, in a new incarnation, with every link end retired; where nothing was ever saved the agent starts afresh under its key. IGLP says a crash erases the state, which the code does not do yet; Udi's side has that fix held (issue #322's answers).
- The held Invite fix (`7eda7f5a5`, `4a1113875`, not pushed) still applies: the friend channel is widowed by a crash with or without save-on-change. Its restart tests call `agent.stored`, which is gone, and must be rewritten before it can land.

### LAN loss of 40 s fixed, and the places fix on pull request 268, 2026-12-24

- `72610d9fd`: a known peer resolved at a new address while its session stands is sent a handshake there beside the session. On the phones the second loss after a Wi-Fi return is 1 to 2 s (`p2-lan-loss.md`). `networking` +704; `core` +387 -2, the two of old in `ip_address_test.dart`. Bob's second transport restart, as his IPv6 prefix arrives, is unchanged.
- `bfba07c47` is on `claude/phones-tester-harness` (pull request 268) as `27faf8b91`, on Dan's word. The background permission (`b5ccf8656`) is not there.

## 2026-12-24: after the 20th compaction

**Where.** This branch at `2fb7fd736`, pushed. No sections were written after the 18th and the 19th compaction; the entries above cover that work.

**Now.** A real walk with one Android phone, for `phones/plays/p2-places-background.md`, whose record says a real walk is not tested. The phone has the tester's app, with the LAN fix and the background places. It waits on Android's question about precise location, which Dan answers on the phone. No place is declared yet.

**Next.**
1. After precise location is allowed: declare a place of radius 10 m, which Dan asked for, and see that Android accepts it. The harness has no minimum. 10 m is below the accuracy of the phone's last position, so a missed or extra crossing there does not show a fault in background reporting. A second place of 100 m at the same spot is proposed to Dan, not approved.
2. Dan allows location all the time; check that the place is watched; Dan walks.
3. Append the result to the play's record, remove the tester's state from the phone, install the normal app again and check the friends.

**Do not.** As before. Location permissions on the phone are Dan's to tap, never granted over adb.

### The walk is done, 2026-12-24

- A real walk with one Android phone passed: `exited` and `entered` were delivered with the app in the background; record in `phones/plays/p2-places-background.md`. The phone has the normal app again, its state unchanged.
- Google Play Services used a radius of 80 m where 10 m was declared, and the program is told 10. What to do about it is Dan's to decide; nothing is changed.

### iOS: crossings in the background, 2026-12-24

- On Dan's word the iPhone app asks for the location "Always" and reports crossings in the background. Tested in the simulator only; record in `phones/plays/p2-places-background.md`. A real iPhone is next: the tester's app, then a walk. The Mac had 2.7 GB free, too little for that build.
- Dan is changing GNA's "Geofencing" in Overleaf: the always on location permission is required for crossings in the background, and the sentence on iOS goes.
- The 80 m radius Android uses stays as it is, on Dan's word.

## 2026-12-24: after the 21st compaction

**Where.** This branch at `f655a725c`, pushed.

**Now.** Dan sent the current PDF of GNA from Overleaf and asked whether it is good. It has been read in full; the answer, with exact edits, goes to Dan.

**iPhone.** It has the tester's app with the location "Always". The walk with it is postponed, on Dan's word. The normal app's state on it is untouched and backed up. Whether to put the normal app back before the walk is Dan's to say.

**Next.**
1. Dan applies the GNA edits in Overleaf.
2. The walk with the iPhone, recorded in `phones/plays/p2-places-background.md`; then the tester's state is removed, the normal app installed and the friends checked.

**Do not.** As before.

### The iPhone's attestation, 2026-12-24

- An iPhone was refused by every peer three days after its key was attested. Fixed at `a36445796`, tested live between the iPhone and one Android phone; record in `phones/plays/p5-companion.md`. `core` +390 -2, the two of old in `ip_address_test.dart`; `networking` +706.
- That Android phone has the normal app with the fix. The other Android phone has a build without it, and refuses the iPhone. The iPhone keeps the tester's app for the walk.
- Open: the rendezvous server on Dan's VM ends the iPhone's session every 40 s, by the code because it takes Apple's production attestations only. Nothing is changed there.
- GNA's Deviations item on the attestation producers is to be deleted: both producers run on phones.

### Pinned for later by Dan, 2026-12-24: an iPhone in the background over Bluetooth

- What was observed is in `phones/plays/p2-networking-acts.md`, "The identifier on the air and an iPhone in the background, 2026-12-24". Android did not find an iPhone whose app is in the background; an Apple device scanning for its exact UUID did.
- First step when it is taken up: under Closed trust, with the tester's app and no code change, test whether an iPhone in the background finds and connects to an Android phone. Its scan already asks for the known peers' exact UUIDs.
- If it does: under Open trust, switch to the exact-UUID scan when the app goes to the background. This was preferred to alternating the two scans.
- Open beside it: a suspended iPhone keeps its old token over a slot change, so friends probably find it for 15 to 30 minutes only; and the UUIDs it scans for are not renewed either.
- GNA's Deviations item on Open PAN trust stays until this is settled.

### The rendezvous server redeployed, 2026-12-24

- Dan's VM `glp-rendezvous-ws` runs `605b3bb6f` with `a36445796` and `0985fb7ca` alone. Only the server's executable and the startup script changed. The iPhone is attested by it and stays connected; record in `phones/plays/p5-companion.md`. This closes the open item on it above.
- `deploy.sh` from a branch without `0985fb7ca` would undo this.
- To go back: the executable is in the bucket under `rollback-605b3bb6f/`, the startup script is that of `605b3bb6f`, and the server's data is in `/var/lib/glp-rv/backup-20261224` on the VM.

- The other Android phone has the normal app with the attestation fix too, since 2026-12-24 20:46 IST; its state was kept, and it is connected to the first. So no phone here refuses the iPhone for its expired certificate. The two were not yet connected to it with the new build.
- Dan needs none of the test phones' data: no backup before an install or a reset.

- Dan decided on 2026-12-24 to keep accepting an iPhone's expired attestation certificate. The audit has it as a "Decision (GNA)" issue; the two sentences for GNA's Implementation Notes, "The attestation", are Dan's to paste in Overleaf, GNA's GitHub `main` being behind Overleaf.

### The iPhone walk, 2026-12-24

- Done, record in `phones/plays/p2-places-background.md`: iOS reported the exit and the entry with the app in the background. Four false crossings beside them came from the plugin's own check of each location update, which ignores its accuracy. Proposed to Dan: under Always, take crossings from iOS's region monitoring alone; under While Using, count one only where the position's accuracy leaves no doubt.

## 2026-12-25: after the 25th compaction

No section was written after the 24th; this one covers both.

**Where.** This branch at `6bc2fa7f7`, pushed. The work below is on the local branch `dan/both-vm-addresses`, commit `3357b6f19`, off `92c407556` of the fork's `dan/browser-integration`, in the worktree `browser-integration-apk`. It is not pushed: Dan said "Do not push".

**The WAN test, 2026-12-25.** Two Android phones on two networks, Bluetooth off. With the server's IPv4 address the phones never connected, one network giving a new public port per destination. With its IPv6 address they befriended by link and played a whole Tic-tac-toe game, every send over the WAN by direct UDP. There is no relay.

**What the commit does.** The address a rendezvous server is declared with may hold several, separated by commas, the first tried first. Both layers try them in turn, 5 s for a handshake and at most 10 s for a WebSocket to open. The phone passes over a family it has no address of. Each address is an ICE server. `services.json` has Dan's server at IPv6, then IPv4. No `.glp` file and nothing on the server changed.

**Test state.** `networking/core` +396 -2 (the two of old in `ip_address_test.dart`); `networking` +714; `networking/glue` +32 with two tests left out, which fail the same at `92c407556`: "a link made by invite_link" never ends, and the scripted directory's does not type-check. `glp_multiagent`: +345 without the files that fail or stall; 18 tests fail with the change and the same 18 at `92c407556`; `apps_screens_test` and `people_home_wiring_test` did not end in the time given, with the change; at `92c407556` the first was not run and the second had not ended either.

**Live.** Android phones: IPv6 in 0.3 s, and with a dead first address IPv4 after 5 s. A Chromium page: the WebSocket at the IPv6 address fails, the one at the IPv4 address opens.

**Open.**
1. The server records one address per peer, so a phone it sees over IPv6 and one it sees over IPv4 are told addresses of different families and probably cannot connect. Not tested.
2. GNA says a server is declared by "its address": a sentence for several is Dan's to decide.
3. Whether to push the commit to the fork is Dan's.

**Do not.** As before. An installed app keeps the server it was first started with; a new `services.json` is read at a first start only.

### The two addresses retested and pushed to the fork, 2026-12-25

- `3357b6f19` is on the fork's `dan/browser-integration`, on Dan's word. The "not pushed" above is of before that.
- Retest of that commit on two Android phones on two networks, Bluetooth off: the server at IPv6 on both, connected 0.4 s after the dial, befriended by link, a whole Tic-tac-toe game. The phones logged 13 and 15 sends to each other, every one over the WAN, on one direct IPv6 path that did not drop. No LAN, Bluetooth or WebRTC session.
- The mixed case fails: with one phone reaching the server over IPv4 alone, the server told it the other's IPv6 address and told the other its IPv4 one. Five dials each in about two minutes, no handshake, and no message on either screen. This settles open item 1 above. The phone on IPv4 toward the server still had IPv6 of its own.

### An address of each IP family, live on Dan's VM and two phones, 2026-12-25

- The mixed case is fixed by the cloud session "Score peer addresses by delivery": branch `claude/two-family-addresses`, `74535cee0`, five commits off `3357b6f19`, no pull request. The server learns an agent's address of the other family from an announce the agent sends from its other socket under the same session; both addresses travel as one string, and no `.glp` file changed.
- Tests on the Mac at `74535cee0`: `networking` 725, all pass; `networking/core` 420 pass and 2 fail, the two long known in `ip_address_test`; `networking/glue` 32, all pass, with the same two left out as before.
- Dan's VM `glp-rendezvous-ws` runs the server of `74535cee0` since 2026-12-25, on Dan's word. Only the executable changed; the key and the state are the same. To go back: the bucket's `rollback-0985fb7ca/rendezvous_server`, or `/var/lib/glp-rv/backup-20261225` on the VM, which also has the state.
- Live, two Android phones on two networks, Bluetooth off, each run a fresh start, befriending by link and a whole Tic-tac-toe game where they connected:
  1. Both reach the server over IPv6: connected, 13 and 15 sends, all over one direct IPv6 path.
  2. One phone's app names the server at IPv4 alone: not connected in about 90 s. The server had not heard that phone's IPv6 address when it introduced them, and the direct IPv4 dials failed both ways, that hotspot giving a new public port per destination.
  3. One phone names the server at both addresses, IPv4 first, so that its session runs over IPv4: connected 0.3 s after the dial, over IPv6, 13 and 15 sends, no drop. This is the case that the fix is for.
- An app older than `74535cee0` refuses an address of two families, so a new phone and an older one probably cannot befriend by link. Read in the code, not tried. The fork's `dan/browser-integration` is still at `3357b6f19`, and the iPhone has an older app.

## 2026-12-25: after the 27th compaction

- The fix for an address of each IP family is on the fork's `dan/browser-integration`, on Dan's word: one commit, `27b7a874c`, on top of `3357b6f19`, with no force. Dan allowed the five commits to be condensed. Its tree is the tree of `74535cee0`, the commit that was tested on the Mac, on the VM and on the two phones. The "still at `3357b6f19`" above is of before that.
- No section was written after the 26th compaction; its work is in the two sections of 2026-12-25 above this one.
- The cloud session confirmed run 2: `programs/examples/rendezvous/rv_agent.glp` calls `peer_address/2` once, when the request arrives, so an address that the server learns later is told to nobody. It recommends naming the server at both its addresses in the apps, as `services.json` does. The other way is to introduce the two again when an address changes, a change to a `.glp` program and to the paper, for their owners.
- Open: GNA's sentence "One address per peer", and one for a server declared at several addresses, are Dan's to decide. A new phone with an older app, the browser, and a phone with no IPv6 are not tried.
- Test counts on the Mac, asked for by the cloud session "Score peer addresses by delivery". The server refused the message with them, which needs a trusted device, so they are here. At `96f0534e0` (EShapiro2/GLP#271): `networking` 713, all pass; `networking/core` 452 pass and the 2 long known in `ip_address_test` fail; `networking/glue` 29 pass. At `2e26f8560` (EShapiro2/GLP#272, merged): `networking` 624 and `networking/core` 232, all pass; `networking/glue` 24 pass. At both, two tests of `rendezvous_server_test.dart` do not pass, as at `92c407556`: "a link made by invite_link" does not end, and the scripted directory's program does not type-check (`report/1`: `Term` where `String`, `DirName` and `Visibility` are accepted). Neither branch's exact base was run.
- Villa Bernadotte is no longer available (Dan, 2026-12-25). The proposal that friends exchange their local addresses waited for a test on its Wi-Fi; it is shelved until there is another network where phones do not find each other. Why they did not connect there is not known.
- EShapiro2/GLP#225 is closed, on Dan's word. EShapiro2/GLP#268 has `main` merged in and is pushed at `1ff5d8fd2`, on Dan's word: one conflict, a citation in a comment, taken as `main` has it, and one compile error, `SuperAppHost` no longer taking an entry. Its app tests pass but `superapp_screen_test`, which is `main`'s own and opens a font at a path that this Mac does not have. The fork's `dan/browser-integration` conflicts with `main` in 13 files, with or without #268.
- The iPhone has the normal app of `27b7a874c` (bundle `co.bachar.grassroots`), in place of the tester's, installed afresh. It has not been opened: the iPhone was locked.
- The six replacements for GNA that say an agent may have an IPv4 and an IPv6 address are with Dan, to paste in Overleaf. `main` of GLP still records one address per peer.
- One-scan browser pairing is with nobody. The cloud session that was asked says that the work is not its own and changed nothing.
- Old build output was deleted, on Dan's word: the `build` folders of `grassroots-bluetooth-layer/example`, `merge-harness-ble`, `rl29ml-handoff` and one agent worktree.

## 2026-12-25: after the 28th compaction

- The held Invite fix was tested again on top of the revert of save-on-change (`be5730fa2`), on Dan's word: `7eda7f5a5` and `4a1113875` applied without conflict to `33a91c010` on the local branch `invite-fix-retest`, in the worktree of that name, tip `ec1185678`. **It is not pushed**: `channels.glp` is Udi's file, and whether the change goes up or to Udi is Dan's to decide.
- Two of the fix's tests relied on the save after a changing cycle (`agent.stored`) and did not compile. `ec1185678` has them save on going to the background and resume before the kill.
- Mac, at `ec1185678`: `superapp_second_start_test` 6, `superapp_apps_test` 6, `superapp_nearby_test` 5, all pass; Section SG 507 of 507, U4 to U6 among them. With `channels.glp` of `33a91c010` both kill tests fail, so the fix is still needed.
- Two Android phones, over the LAN, build of `ec1185678` with Dan's VM named and, in all but the first pairing, a trace written to a file by a local change that is not committed. Each pairing: a fresh start, friends by link, ping trusted and installed on both, Home (the state saved), back in the app and used, `am force-stop` in the foreground, open again. The friend and the ping tab were there after every restart.
  1. **The smaller key restarted: FAIL**, two pairings of two. The restarted phone's Invite went nowhere, and both phones showed "Reachable, no link". In the second pairing the friend's Invite went nowhere too, and both phones still showed it a minute later.
  2. **The larger key restarted: as expected**, one pairing. The restarted phone's Invite went nowhere, and so did the friend's first, which was answered gone. The friend, whose key is the smaller, then made the channel again within a second, and an Invite each way arrived.
- Why 1 fails, read in the trace. Failing goal: `make/6` in `channels.glp`, run at the restart, calls `peer_app(Q?, App)` before the layer has a session with the friend, and gets `none`; `await_app/5` gives `adopt(Q, none, End)`; and `adopt_step(no, none, _, _, _, ch(_, []), Ls, Ls?, Evs, Evs?)` closes the end just made. No link is held, so the friend's closing of the other end makes nothing again. The Mac test passes because its simulated network has a session with the friend by then: in its trace the same `peer_app` gets `app(…)`.
- A second gap, on the Mac only: the larger key restarted, where a message of the friend's was applied after the last save. The end that it brought is one that the restarted agent never had, so the friend's next message is held as an early one (`MadContext._handleReaderAssignment`) and not answered gone. The friend is told nothing, and the channel is not made again. The test saves twice to avoid it and says so in a comment.
- Three pairings before these do not count for the Invite: the script had not sent Trust, so ping was refused. The trace of the second, the smaller key restarted, shows the same `none`.
- Bench note: a form of one field is one node on the screen, the whole form, so a tap at its middle hits another button. Tap just above Send, and check in the trace that the act arrived.
- Both phones have the app of `27b7a874c` again, installed afresh.
- Address scoring (EShapiro2/GLP#271) is on ice, on Dan's word of 2026-12-25: no work on it until Dan takes it up again. The pull request stays open as it is. The fix for an address of each IP family and the merged EShapiro2/GLP#272 are not part of this.
- EShapiro2/GLP#271 is a draft since 2026-12-25, on Dan's word. The "stays open as it is" above is of before that.

## 2026-12-25: after the 29th compaction

- The fault of the smaller key's restart, above, is mended on the local branch `invite-fix-retest`, on Dan's word ("Yes do it"): one commit, `421df3317`, on top of `ec1185678`. **It is not pushed.** `channels.glp` is Udi's file, and whether the change goes up or to Udi is Dan's to decide.
- The change, in `programs/social/graph/core/channels.glp`: `make/6` calls `await_met/5` in place of `await_app/5`. Where `peer_app/2` gives `none`, there being no session with the friend yet, the end is held, with nothing written on it, until the friend's first message on it (`await_first/4`); then `peer_app/2` is asked again and the end is adopted (`await_again/5`). Where the end is closed or widowed before that message, the new event `unmet(K)` makes the channel again, if no link to K is held and this key is the smaller. On a browser it does not. No clock and no poll. `await_app/5` is unchanged, and introductions and cold calls still use it.
- Why `unmet(K)` is needed: the friend refuses the first new channel, for the friend still holds the old link. The friend then drops the old link and adopts the next channel. The traces of the phones show this.
- Mac, at `421df3317`: a third case in `superapp_second_start_test`, the session made only after the restarted agent is idle (`Air.withholdSessions`, `Air.makeSessions` in `test/helpers/air.dart`). It hung before the change, with `peer_app(K, none)` in its trace, and passes with it. `superapp_second_start_test`, `superapp_apps_test` and `superapp_nearby_test`: 18, all pass. Section SG 517 of 517, ten new checks "SG unmet" (U7 to U13) among them; Section TY 2 of 2. The other 17 app test files over this program: 59 pass and 2 fail. `superapp_screen_test` fails without the change too, for the font that this Mac does not have. `glp_sources_platform_test` met another test's temporary directory in the parallel run, and passes when run alone. The full suite has not been run. After the last run of Section SG and of the app tests one comment was reworded; the 19 checks of that block and Section TY were run again.
- The clause for the widowed end must stay the last of `await_first/4`: with it earlier, U1 and U2 fail, for the channel is made again before the events already come are passed on.
- Under the plain REPL no link end holds the friend's half, so in U4 the channel is widowed and made again until the run's limit. Its checks pass. The new plays are in a REPL session of their own for this reason. On an agent the link end of the cold call holds it.
- Two Android phones, over the LAN, a traced build of this change with Dan's VM named; the same steps as in the section above.
  1. **The smaller key restarted: the channel came back in three pairings of three.** In two of them an Invite each way then arrived. In the other the restarted phone's Invite, sent 15 seconds after the app was opened, did not arrive, and the friend's did. Its trace was not kept. The likely reason, not verified, is that it was sent before the channel was back, for a message with no link is dropped (`link_send/4`).
  2. **The larger key restarted: as before**, one pairing. The friend's Invite was sent three seconds before the channel was made again, and was lost. An Invite each way after that arrived.
  3. A further pairing failed before the test began: the friend's phone rejected the friend link that the script typed (`Rejected`, `open_link`). Why is not known.
- The restarted phone had no session with the friend until up to 13 seconds after its agent started; the channel came back within a second of the session. An Invite sent in that time is lost and the person is told nothing. This was so before the change.
- The second gap, above (the larger key restarted, a friend's message applied after the last save), is not mended.
- Both phones have the app of `27b7a874c` again, installed afresh.

## 2026-12-25: the Invite fix is shelved

- **The held Invite fix is shelved, and no work is done on it.** The PR babysitter session relayed the decision; Dan's words there: "accept Udi's rule and shelve the Invite fix". Dan accepts Udi's rule that a crash erases the agent's state. "Whether the change goes up or to Udi is Dan's to decide", in the two sections above, is of before that.
- Why: on udi-shapiro/Grassroots-Audit#322, 2026-12-25, GLP T23 confirmed that IGLP `3923073` stands: a restart after a crash discards the saved state and starts afresh in the next incarnation. The Overleaf text that resumes from the last save is an earlier one. GSA's Section 4, "Reconnection", with "The friendship stays", is behind too, and its new text waits for Udi. So an agent restarted after a crash will have no friends whose channels must be made again.
- `main` still resumes from the last save. Code's change that erases the state, `d2011ac90` and `4bcdc9c08` on `claude/project-thread-dy9qfj`, is held and not merged. Until it lands, a phone keeps its friends after a kill, and an Invite may go on a dead channel. That is known, and is not mended here. The plays on phones that expect friends to survive a kill in use will change once it lands; nothing is done on that now.
- Kept, local, not pushed, and not to be deleted:
  1. `invite-fix-retest`, tip `421df3317`, in the worktree of that name: `5b7a98533`, `4eb8ef609`, `ec1185678`, `421df3317`.
  2. `claude/friend-channel-after-crash`, one commit, `4a4da5687`, on `main` at `6cba4ad2f`, in the worktree of that name: the same fix written for `main`, whose `channels.glp` does not have the browser work. Dan had said yes here to a pull request of it, before the decision above; none was opened.
- The state of the second branch: five tests of `superapp_second_start_test` pass, three of which fail without the fix; 14 plays in Section SG, "SG crash" and "SG unmet", pass, 11 of which fail without it. The full suite was stopped part way: 3471 checks passed and none failed, the sections TY to RV but VG, CAS and SG in full or in part among them; Sections Q, NET, DL and SGLP were not run. It was not tried on phones.

## 2026-12-26: after the 31st compaction: the save on going to the background, measured, and background time on an iPhone

- The task came through the PR babysitter session, Dan having approved it there: measure how long the save takes when the app goes to the background, and hold background time for it on an iPhone; local only, `agent_runtime.dart` not changed. **Nothing of it is pushed.**
- Worktree `background-save`. Branch `background-save`, one commit, `a307155e2`, on `71b3c2bed`: the change for the iPhone. Branch `background-save-measure`, `8288ee250` on top of it: the measuring code, never to be merged.
- The change: `BackgroundTimePlugin.swift` holds a UIKit background task from the app's going to the background until `host.save()` has completed or failed, and ends it when the app returns to the foreground and in the expiration handler. The Dart half is `lib/background_time.dart`.
- Tested: seven new tests in `background_time_test.dart`, six of which failed before the change; `flutter test` in `glp_multiagent`: 375 pass, 3 fail, each for the icon font that this Mac does not have at the path the test names. The iPhone app builds with it. **It was never run on an iPhone**: the phone was not reachable from the Mac that night. Still to do there: the measurement with and without the background time, Home and a restart after the save has completed, a return before the save ends, and a save longer than the time iOS grants.
- Measured on an Android phone, over the LAN, a profile build, from `paused` to the running mark cleared. Messages waiting are friends' ping invitations kept back and handed to the agent at `paused`.

  | Messages waiting | Wi-Fi | State | Runs | Time |
  |---|---|---|---|---|
  | 0 | on | 335 to 347 KB | 18, two phones | 39 to 59 ms |
  | 0 | on | 418 to 742 KB | 10 | 50 to 87 ms |
  | 10 | on | 390 to 483 KB | 5 | 0.19 to 0.42 s |
  | 10 or 11 | off | 1.27 MB | 1 | 0.86 s |
  | 50 | on | 542 KB to 1.2 MB | 7 | 3.7 to 4.9 s |
  | 50 to 52 | off | 542 KB to 2.2 MB | 5 | 3.1 to 8.6 s |
  | 200 | on | 1.38 MB | 1 | 35.6 s |
  | 200 | off | 1.38 MB | 1 | 29.3 s |

- On the iPhone, before the change, idle, 323 KB, an empty Home: 159 to 201 ms in five runs, and 296 ms in one with the phone locked. The app was suspended two to four seconds after `paused`.
- Where the time goes: the save waits behind the events already queued. In the last run 27.5 of the 29.3 seconds were the layer's `send`, which returns once the reply is stored in its outbound queue; that store writes the whole list again at each change, so the time for each message grows with the list. The snapshot took at most 0.56 s and the write at most 71 ms. A lost network adds nothing of its own, for `send` does not wait for the delivery. A slow network, as opposed to none, was not tried.
- Read in the code: the layer delivers again, after a restart, a message that the agent had not acknowledged, so messages still queued at a kill come again. Presence, reach and the person's acts do not. The person's acts are handed over one at a time and cannot queue ahead of the save.
- **Found, not mended:** where the person returns to the app before the save has run, `resume()` does nothing, and the save then suspends the agent with the app in front. Seen on an Android phone with a save slowed to 5 seconds, the app back after 2: a link asked for then did not appear in 30 seconds, and appeared after Home and back. The running mark is not set in that time either, so a kill then would not count as a crash. `main_web.dart` handles this case; `main_superapp.dart` does not. The change above does not touch it.
- Bench notes: each build signs ping with a compiler key of its own, so the pairing script must be given the build that is installed. With the key of another build the ping tab appears and an Invite goes nowhere. A file written into the app's folder for a poll must be written aside and moved.
- Both Android phones have the normal app again, installed afresh.

## 2026-12-26: after the 32nd compaction: pairing in one scan, tested

- The commit tested: `5cb7bbd61`, "Pair a browser and its guardian's phone in one scan", the tip of the temporary branch `dan/tmp-one-scan-pairing` of `EShapiro2/GLP`, one commit on `27b7a874c`, the tip of `dan/browser-integration` in Dan's fork. **At the time of writing it is not in the fork, and the temporary branch is not deleted**: both wait for Dan's yes in this session.
- Two Android phones and a browser on the Mac, all on one Wi-Fi network, a profile build and a web build from one bundle, Dan's VM the rendezvous server:
  1. The browser shows a code; the first phone uses it and says yes: paired in 2.5 s, and each shows the other connected.
  2. The second phone uses the same code: refused, "This code was already used or has expired. Ask the browser for a new code."
  3. The browser's page reloaded, and the phone's app sent to the background, stopped and started again: the pairing is kept on both sides, and the session is made again about 8 s after the app's start.
  4. The browser makes a new code; the second phone uses it: paired in 2.6 s, and the browser names the second phone as its guardian.
- The code was pasted on the phones. The QR code was read from a screenshot of 240 by 240 pixels by a program on the Mac, and gave the address that was pasted. **No phone's camera has scanned it.** An hour's expiry was not waited for; Section SG tests an expired code.
- Seen, not mended: after the browser took a new guardian, the first phone still lists it as its ward, connected; the browser goes on showing a code already used; and the page refuses state saved by the web build before it and asks to be opened with `?new`. Whether a phone's saved state is refused in the same way was not tried, for both phones were installed afresh.
- Suite at `5cb7bbd61`, a tree left alone during the run: Sections TY, VG and SG, 2044 of 2044, `KNOWN_RED_CHECKS` 24. An earlier run gave the same count but was invalid, the apps having been built in the tree meanwhile. The other sections were not run.
- `flutter test` in `glp_multiagent`: `pairing_one_scan_test` passes. In the whole run 371 passed, 18 failed and two did not finish, and it was stopped. The ten files with those tests were then run at `27b7a874c` and at `5cb7bbd61`, each run stopped after four minutes with no output: 8 pass and the same 19 fail at both, so the commit adds no failure to them. The 19 are one more than the 18 of the whole run, for the two that did not finish count as failed and `glp_sources_platform_test` passes when it does not meet another test's temporary directory.
- Bench note: a run of `superapp_second_start_test` that is stopped leaves a `programs/tests/glp_second_start_*` directory behind.
- The background time on an iPhone, the section above, is still untested on one: the phone was not reachable from the Mac.
- Both Android phones have the normal app again, installed afresh.

## 2026-12-26: after the 33rd compaction: a browser has one guardian; `5cb7bbd61` is held

- Dan's rule, his words of 2026-12-26 05:18 UTC, relayed by a cloud session: "Once a browser has a guardian, it cannot get another guardian." By it, step 4 of the check on the devices, in the section above, is a failure and not a pass.
- **So `5cb7bbd61` is not pushed to the fork, and `dan/tmp-one-scan-pairing` is not deleted.** No fix has been asked for, and no code is changed.
- Read in the code, at `5cb7bbd61`; nothing was run for this:
  1. `programs/social/graph/core/agent.glp:2362`, the last clause of `guardian_step/8`: a ward of one guardian, told `guardian(G)` of another, becomes the ward of G. The clause is the same at `27b7a874c`, so the fork's present version lets the guardian be replaced too, by the exchange of codes by hand.
  2. `glp_multiagent/lib/pairing.dart`: the browser offers "Make a new pairing code" when it has a guardian; `BrowserSide.adopt` (new in the commit) and `BrowserSide.pair` (there before) write the new guardian's key over the old one.
  3. `links.glp`, `pairing/8` and `paired/4`, make a code and take the phone that used it, and do not ask whether there is a guardian. The second phone commits the browser its ward as soon as the server answers, so a refusal at the browser alone would leave that phone with a ward that is not its own.
  4. `test/run_all_tests.sh:9745`, "SG side: a new guardian is told the operating system, and asked", expects the replacement. It states the opposite of the rule.
- The design, `docs/superpowers/specs/2026-12-11-vouched-browser-design.md`, "Pairing (Enter)", step 3, says "The browser makes a new code at any time", and does not say what a browser with a guardian does.

## 2026-12-26: the background time, run on an iPhone

- The change `a307155e2`, branch `background-save`, local, **not pushed**. The same build with and without the time held; with a save made slow by the measuring code, and with friends' ping invitations kept back and handed to the agent at `paused`. Times are from `paused` to the running mark cleared.

  | Case | Without the time | With it |
  |---|---|---|
  | Nothing waiting | 141 to 178 ms, 5 runs | 158 to 188 ms, 5 runs |
  | 10 messages waiting | not run | 0.20 to 0.23 s, 3 runs |
  | 50 | not run | 0.39 to 0.65 s, 3 runs |
  | 200 | not saved until the app was opened again 129 s later, 1 run | 4.4 s, 1 run |
  | A save made to take 20 s, then the app ended and started | not saved, the running mark found, 3 runs of 3 | saved in 20.2 s, no mark found, 3 of 3 |
  | A save made to take 60 s | not run | suspended about 40 s after `paused`; the same process was there after 75 s, and the save completed on the return; 1 run |

- Without the time the app was suspended about 9 s after `paused` in the runs with a slow save, against 2 to 4 s the evening before; so how long it runs is not to be counted on.
- One further run of the 20 s save without the time is left out: the app had been sent to the background before its agent ran.
- **The return before the save has completed**, 1 run: the save completed with the app in front, and the running mark was not set again, so the agent stood still until the next Home and return. This is the fault of the section on the 31st compaction, now seen on an iPhone too. It is not mended, on Dan's word.
- Not run: a kill with messages waiting; more than 200 messages; an iPhone on mobile data or locked. The iPhone left the network at 08:14 IST.
- **The iPhone still has the measuring build, with the time turned off by a file (`noholds.txt`), and its app's data was cleared.** The normal app is to be put back when it can be reached. The Android phone used has the normal app again, installed afresh.
- Branch `background-save-measure` has one more local commit, `1d3930680`: the app writes what it prints to `app.log` in its own folder where `prints.txt` is there.
- Bench notes:
  1. Each `devicectl` command opens a tunnel to the iPhone and closes it a little later. The app sees another network each time and restarts its UDP transport, which ended its session with the server. One `devicectl device process launch --console` left running keeps the tunnel and the session.
  2. State saved by a build that has the server's two addresses, opened by a build older than that, gives an iPhone that never dials the server and says nothing of it. The state must be cleared when going back to an older build.
  3. A fresh Android app did not reach the server in two starts of three, and in one of them did not in the following 70 seconds. The cause was not looked for.
- Later the same morning, 09:17 IST: the iPhone has the normal app of `27b7a874c` again, in place of the measuring build, with its data cleared. It has not been opened since, the iPhone being locked.

## 2026-12-26, later: messages waiting and then a kill, on the iPhone; and why links were refused

- **The background time has a limit that matters.** Ping invitations kept back and handed to the agent at `paused`, then the app ended and started, 1 run each:

  | Messages waiting | Without the time | With it |
  |---|---|---|
  | 200 | saved in 4.6 s, no crash counted, the friend and 401 invitations kept | saved in 1.6 s, no crash counted, the friend and 201 invitations kept |
  | 400, on a state with 401 invitations | not saved in 30 s; the running mark found; the 400 lost, what was saved before kept | **iOS ended the app 30 s after `paused`; nothing saved** |

  The two runs with 200 are not on the same size of state, so their times are not to be compared.
- The report iOS wrote of the last run: `0x8BADF00D`, "scene-update watchdog transgression ... exhausted real (wall clock) time allowance of 30.00 seconds", the main thread in Dart code. The agent works through the waiting messages without giving the main thread back. Without the time the app is suspended instead, and a save can still complete if the person comes back: that was seen once, after 129 s, with 200 messages.
- So with the time a save of up to about 30 s completes, and one that holds the main thread longer ends the app. The 60 s save of the section above did not end it, being a wait that leaves the main thread free. Without the time the app was suspended after 2 to 9 s. No remedy was made.
- **"Rejected open_link" is explained.** An iPhone keeps the person's key in its Keychain when the app's data is cleared, and the agent then numbers its messages from the start again in incarnation 1 (`mad_context.dart`, `_incarnation`). Whoever has had messages of those numbers from that key drops the new ones as repeats (`_handleSerializerAssignment`) and tells nobody. The server dropped the registrations of the iPhone's first links, and refused each when it was opened.
  - Tested: links 1, 2 and 4 of a cleared iPhone were refused and the 5th accepted, where the server had had 4 before; at the next clearing the 5th was refused and the 7th accepted, where it had had 5. The 6th was not decided: it was opened on an app that no longer acted on links.
  - To be expected also where the app is deleted from an iPhone and installed again, since iOS leaves the Keychain as it is, and toward friends as well as the server. Neither was tested. On Android clearing the data made a new key each time, so it does not arise there.
  - Not mended. The iPhone's normal app was started again after a kill in the foreground, which by the code opens incarnation 2, so that its links are not dropped; no link was made to check it.
- Seen on Android, cause not looked for: after one link of a person was refused, further links of the same person did nothing, until the app was started afresh; and a link opened within seconds of a fresh start sometimes did nothing.
- Both phones have the normal app again with their data cleared. A locked iPhone and mobile data are still not tested.
- **Dan's decisions, 2026-12-26**, on two fixes offered:
  1. One guardian for each browser: not now, a point to be decided later ("keep the first point as a point TBD in the future"). `5cb7bbd61` stays held, not pushed to the fork.
  2. The refused links of an iPhone whose data was cleared: no fix in the app; the lost state "would be restored by the state custodians". Until there are such, the fault stands as described above.

## 2026-12-26, later still: where the save's time goes on the iPhone

- Asked for before mending the layer's outbound list, whose store rewrites the whole list at each change. **On the iPhone that store is not the main cost, so the mending was not begun.** 200 ping invitations waiting, Home; the friend's app connected; the branch `a307155e2` with timers (`background-save-measure`, `2859dca6a`, local). Milliseconds:

  | Invitations there before | Total | Layer's store, sent and delivered | Signatures checked (200) | Snapshot | Write of the state | The rest |
  |---|---|---|---|---|---|---|
  | 1 | 1547 | 227 | 284 | 69 | 26 | 941 |
  | 201 | 4665 | 238 | 292 | 147 | 26 | 3962 |
  | 401 | 10227 | 251 | 274 | 248 | 23 | 9431 |

  One run each. The store and the signatures cost the same each time; the rest grows with the invitations already there.
- A profile of a fourth run, with 601 before (18.6 s): 94% of the main thread's time under `Scheduler.drainWithStatus`, the reduction; 65% in the guard `ground` (`OpExecutors.execGround`: `termVariables` 32%, `guardUndecided` 32%), 20% in the commit. It fits a guard that walks a growing term again at each message; which clause it is was not looked for.
- So the 400 messages that made iOS end the app would not be saved within 30 s by a faster store: an estimate, not a run.
- On Android the store was the main cost, 27.5 of 29.3 s with 200 waiting, 1 run with Wi-Fi off.
- Tested as well: an iPhone whose data was cleared, then ended in the foreground and started again, has its first link accepted. Both phones have the normal app again, the iPhone's started again in that way.

## 2026-12-26: after the 36th compaction: the pairing in one scan, on a page with a desktop layout and on the iPhone

- Earlier the same day Dan paired a browser with an Android phone in one scan, page and app of `5cb7bbd61`: the phone said "Paired: the browser is now your ward." Then both were rebuilt from `4a91890e5`, which shows the success with an animation; nobody has reported seeing the animation on a real phone and browser.
- **The page of `9c1ecf195`** (branch `dan/tmp-one-scan-pairing` on EShapiro2/GLP, on top of `4a91890e5`) draws a wide window as a desktop page: a top bar, a side list, and from about 1,100 pixels pairing and invitation side by side. Built with the committed `services.json` (Dan's server only), served on the Mac at port 8767; `web_layout_test.dart` and `pairing_one_scan_test.dart` pass, 16 of 16; the page reached the server. Nothing was pushed or deployed.
  - Fault, not mended: a window resized across 720 pixels goes back to Home. `main_web.dart` returns another tree on either side of that width, so the state of `SuperAppScreens` is made anew. A pairing code told is read from the bridge and by the code is not lost; that was not tried.
  - A page in a hidden tab loses its session with the server after about 22 s and gets it back once a minute, as the server's log shows. That fits the browser slowing the timers of a hidden page. The page should be in view while a phone scans its code.
- **The iPhone has the app of `9c1ecf195`**, installed over the earlier one, with no permission asked again by the install as far as can be seen from the Mac.
  - An app with the pairing does not start its agent on state saved by an app without it: no running mark was set and the server saw no session until the state was cleared. By the code this is the refused update (`superapp_host.dart`, `refusedUpdateFatal: true`), the program having changed; the message on the screen was not read. **Whoever updates an app from before `5cb7bbd61` has to clear its data.**
  - The state was cleared by `devicectl device copy to` with an empty folder and `--remove-existing-content true`, without an uninstall. Then Home, open, and three kills in front, so that the agent is in an incarnation beyond what the server has had and its links are not dropped as repeats. A kill before the first save does not add up: the incarnation is kept only with a saved state.
  - After it the server has the iPhone connected and attested by Apple. The scan of a browser's code with the iPhone is left to Dan.

## 2026-12-26, evening: Dan's test of the browser with the iPhone, Wi-Fi on and off

- **Dan tested the browser with the iPhone** (page and app of `9c1ecf195`) and says that it seems to work, also with the iPhone's Wi-Fi off. The steps, and what was sent when, were not noted.
- What the server's log shows, in UTC: a new browser connected at 21:05:43; the iPhone connected and attested at 21:06:02 from the home network's addresses; at 21:08:35 the iPhone ran a new handshake from an address outside the home network and was attested again, 17 s after the server last heard of it at the old address. The browser's session with the server stood throughout. The log does not show the traffic between the phone and the browser, since the server passes only the exchange that sets up their connection.
- **It was not Bluetooth.** The page has no Bluetooth code: the compiled `main.dart.js` has no `navigator.bluetooth`, `requestDevice` or `BluetoothRemoteGATT`. Its carriers are the WebSocket to the server and WebRTC to a peer, and WebRTC is used without a relay (`webrtc_card.dart`: "there is no TURN, ever"). So with the Wi-Fi off the phone and the browser spoke directly over the internet.
- The page's server on the Mac was stopped by the Claude app at 20:07 UTC, for a reason not known, and was started again at 21:00 UTC. Check that the page answers before a test.
- GNA, pull request 1 (the browser text): `bib.bib` is taken out at Dan's word (`7ef89e5`). RFC 8489, 8831 and 6455 are undefined citations on the branch until they are in Bib-Grassroots. Its conflicts with main are left as they are.
