# Handoff 2026-12-15: companion claim 3 and the p3 steps over BLE, on two Pixels

## Where

- Repo: `/Users/dbachar/git/technion/GLP`, branch `claude/continue-previous-session-rl29ml`, base commit
  `1bffacac0` (this handoff and `phones/plays/p5-companion.md` are committed on top of it).
- The APK on both phones was built from worktree `/Users/dbachar/git/technion/GLP-worktrees/companion-on-main`, branch
  `companion-on-main` at `659554b42` (GNA decision 50; 9 commits ahead of `main`, 49 behind, **not pushed**).
  APK sha256 `1b6fbe92c1758dc126ec47283962704b172ed1be1da73b1ddc244df9cc04824a`.
- Phones: P1 = Pixel 10 Pro `56261FDCH00B50`, P2 = `55281FDCH002QK`.  Rendezvous: Dan's VM `136.108.40.104:9516`.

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
- Findings recorded there, not filed as issues:
  1. Invite to Coins sends nothing after a restored saved state; a fresh install works.
  2. An invite link opened in Grassapp ends in `Rejected | open_link`; only Open place befriends.
  3. Before the friendship, P2 dialled P1 over GATT 42 times in about a minute, each refused by P1's closed trust.
  4. Opening the invite link with a plain VIEW intent sent it to Chrome, which loaded a page from peoplesweb.org once
     (Udi's domain; the `#` fragment is not sent).  Always add `-p com.eshapiro.grassapp`.

## Reproduce

Read the records: `sed -n '/## Claim 3 with a coin that moves/,$p' phones/plays/p5-companion.md`.  The helper scripts
(`ui.sh`, `shot.sh`, `fill.sh`, `swap.sh`, `send.sh`, `round.sh`, `approve.sh`, `hold.sh`) and the logcats
(`c4-*`, `c5-*`) are in the session scratchpad `/private/tmp/claude-502/s/998645087044/scratchpad/p5/`.  It may be
gone; the scripts are short and can be rewritten from the coordinates in the record.

## Test state

There were no code changes, and no suite was run.  Phone results: claim 3 PASS (2 of 2 checks); BLE p3 steps PASS (3
of 3: baseline, loss, background), six swaps all "Swap done" on both phones.  The phones are friends, both in Open
place, and Coins is open.  Holdings: P1 5 own + 4 of P2's; P2 1 own + 5 of P1's.

## Open question

How to put P1 on a second internet path for the WAN steps (a message each way, a reconnection after a loss, browser
to phone), since P1 has neither Wi-Fi nor cellular service.  Dan must provide the network (a hotspot, for example).
Also undecided by Dan:
- pushing `companion-on-main`;
- the webrtc-browsers GNA duplicates of decisions 49 and 50;
- whether to file findings 1 to 3 as issues;
- #267;
- the rendezvous no-retry bug;
- the stage-5 measurement;
- executing `docs/superpowers/plans/2026-12-11-unattested-browsers.md`.

## Do not

- Never use Udi's VPS (162.35.126.126 / peoplesweb.org); only `136.108.40.104`.  Never touch the glp-rendezvous VM
  (us-east5-a).  For a build, set `services.json` to Dan's VM only, and restore the file afterwards.
- Never clear Grassapp's data or uninstall it on the Pixels without Dan's explicit approval for that task.
- Never press Back in Grassapp (it destroys the activity and the agent loses its unsaved state).  Use Home, then
  `monkey -p com.eshapiro.grassapp -c android.intent.category.LAUNCHER 1`.
- No Coins payment or swap without Dan's approval of the exact moves.
- No backoff in connection establishment unless the GNA paper specifies one; no change to
  `grassroots_bluetooth_layer`.
- Do not stage `glp_multiagent/lib/main_superapp.dart` (not ours), `networking/ios/*`, `gradle.properties`,
  `analysis_options.yaml` or `pubspec.lock`.  Never use `git add -A`.  Logs are never committed.
- Push only to `claude/continue-previous-session-rl29ml` unless Dan says otherwise.
