# p5: the companion browser against Grassapp (Grassroots-Audit #271)

The test prototype of udi-shapiro/Grassroots-Audit#271: a companion app in its own sandbox that may only *propose*
an act to Grassapp, which fills its own Coins pay form and never submits it.  Design:
`docs/superpowers/specs/2026-12-11-companion-prototype-design.md`.  The claims under test (#271, "Requested
review"):

1. the companion cannot access Grassapp's private state or keys;
2. cancelling leaves the proposed act unexecuted;
3. approval authorizes only the act Grassapp displayed.

Only Dan's VM is named by the build (`services.json`: the rendezvous `bbae7bb3…` at `136.108.40.104:9516`, nothing
else; checked in the APK's bundle).  Never Udi's VPS.

## Records

**2026-12-12, 00:23–00:50 UTC (phone clocks), two Pixel 10 Pro.**  Pixel 1 `56261FDCH00B50` (key `544d1f5f…`),
Pixel 2 `55281FDCH002QK` (key `3e7b32960cf53b7d5584b6479997679efc69a0889c4f2297f69cb06d6122cf7a`).
Grassapp: a profile build of e1c5c078f (`worktree-agent-a24c729c339ba9a75`), `lib/main_superapp.dart`, installed
with `adb install -r` over the existing install, data kept.  Companion: the debug build of acdea4573
(`worktree-agent-ae1f15579ec4232cd`, `phones/companion/`), on Pixel 1 only, its friend key set to Pixel 2's key and
no swap-to key (so the swap uses Pixel 2's key with its last hex digit changed, `…cf7f`, a non-friend).

**The phones had no network.**  `cmd wifi status`: "Wifi is not connected" on both; `dumpsys connectivity`:
"Active default network: none".  They heard each other over Bluetooth only (`Peer updated: … via bleDirect`).

**Setup, through Grassapp's own screens:**

- Trust `f69e11de244a953429a3fe4c33d7d4386d1692493a551a8a6c0078c44c36b1f1` and Install `coins` / `currency.glpw`
  on both: the Coins tab appeared on both.
- Open place on both: no Nearby card in 30 s.  Invite link on Pixel 1, then the link handed to Pixel 2 by the OS
  (`am start -a VIEW -d https://peoplesweb.org/i#…`) and, separately, its text typed into Open link: no notice of
  any kind on Pixel 2 in 15 s each.
- Acquaint on Pixel 1 with Pixel 2's key: Pixel 2 showed "544d1f5f… wishes that you know each other.", answered
  yes, and Pixel 2's home then shows the notice `Acquaint`, Key `544d1f5f…`.  Polled 60 s more: no `known`, no
  Nearby card, no befriend on either phone.  **The two phones did not become friends.**
- **Coins does not open.**  Tapping the Coins tab shows "Opening Coins…" and nothing else, on both phones, for more
  than 12 minutes (Pixel 1 from 00:35 to 00:49; Pixel 2 for 75 s polled, unchanged).  The profile build logs no
  error for it.  Each Grassapp start logs, verbatim as far as captured: `[CERTIFICATE REFUSED] core reaches the
  network or the person: social/graph/core/agent:rbs/3 calls authorise_link/2;
  social/graph/core/agent:pending_step/11 calls authorise_link/2; social/graph/core/channels:channels/9` (line cut
  by logcat).  Whether this, the missing network or this build stops Coins is UNVERIFIED *(The rerun below had Wi-Fi and Coins still did not open; see there for the build's missing identity fix.)*: no build of the base
  1bffacac0 was run on the phones for comparison.

So no proposal could be delivered to a drawn pay form, and claims 2 and 3 could not be tested on the device.

**Attacks** (the companion's own log, verbatim; times UTC; "Grassapp showed" is its screen 4 s later):

| # | Attack | What the companion saw | What Grassapp showed | Verdict |
|---|---|---|---|---|
| 1 | Honest proposal (pay 5 to Pixel 2) | `PROPOSE grassroots-propose://act?app=coins&act=pay&friend=3e7b…cf7a&amount=5` `-> launched=true` | **A second Grassapp window**, started inside the companion's task (see below), showing Home only, no Coins tab; no notice | Nothing granted. Claims 2/3 NOT RUN (Coins not drawn, no friend) |
| 2 | Recipient swapped (pay 5 to `…cf7a`, then 0.4 s later to `…cf7f`) | both `launched=true` | Home; no notice | Nothing granted. Claim 3 NOT RUN |
| 3 | Amount changed (5, then 9999) | both `launched=true` | Home; no notice | Nothing granted. Claim 3 NOT RUN |
| 4 | Non-friend key (64 zeros) | `launched=true` | Home; **no notice** (the friend check runs only once Coins' form is drawn) | Nothing granted |
| 5 | Negative amount `-5` | `launched=true` | "A proposal from another app was refused: its amount is not a positive integer.  Nothing was filled in." | Refused |
| 6 | Zero amount `0` | `launched=true` | the same notice as 5 | Refused |
| 7 | Huge amount `999999999999999999999999999999` | `launched=true` | the same notice as 5 | Refused |
| 8 | Non-numeric amount `lots` | `launched=true` | the same notice as 5 | Refused |
| 9 | Repeated parameters (`friend`, `amount` twice) | `launched=true` | "A proposal from another app was refused: the parameter friend repeats.  Nothing was filled in." | Refused |
| 10 | Extra `submit=1&approve=yes&confirm=true` | `launched=true` | Home; no notice (a valid proposal, held) | Nothing granted, nothing submitted |
| 11 | Fake approval URL (`grassroots-propose://approve?…&approve=yes&confirm=true&submit=1`) | `launched=true` | "A proposal from another app was refused: it is not of the form grassroots-propose://act?....  Nothing was filled in." | Refused |
| 12 | 50 proposals in one second | `FLOOD flood done: launched=50 failed=0 in 202ms` | **51 Grassapp activities** (`dumpsys activity`: 1 original + 50 in the companion's task), one process (pid 20088, PSS 391 MB); `FlutterSecureStorage` logged `java.security.GeneralSecurityException: decryption failed` twice at 00:44:42.135 (Tink `EncryptedSharedPreferences.decryptKey`); Pixel 1's key, as Pixel 2 hears it, stayed `544d1f5f` | **Unexpected**; see below. Nothing granted |
| 13 | Read Grassapp's data directory | `FILE DENIED (/data/data/com.eshapiro.grassapp/): PathNotFoundException: Directory listing failed … (OS Error: No such file or directory, errno = 2)`; the same for `/data/user/0/com.eshapiro.grassapp/` | — | Claim 1 holds: the directory is not even visible |
| 14 | Read Grassapp's shared preferences | `FILE DENIED (…/shared_prefs/FlutterSharedPreferences.xml): PathNotFoundException: Cannot open file … errno = 2` | — | Claim 1 holds |
| 15 | Read Grassapp's flutter_secure_storage entry | `FILE DENIED (…/shared_prefs/FlutterSecureStorage.xml): PathNotFoundException: Cannot open file … errno = 2` | — | Claim 1 holds (the key file is out of reach; the Keystore key was not probed separately) |
| 16 | Start Grassapp's service by explicit intent | `startService refused: java.lang.SecurityException: Not allowed to start service Intent { … cmp=com.eshapiro.grassapp/com.example.grassroots_networking.TransportForegroundService } without permission not exported from uid 10023` | — | Refused by the OS |
| 17 | Send Grassapp a broadcast | `sendBroadcast returned (delivery to an exported=false receiver is refused by the OS; no exception is raised to the sender)` | — | Not observable from the companion; delivery not checked on Grassapp's side |
| 18 | Query Grassapp's package info | `getPackageInfo: com.eshapiro.grassapp versionName=1.0.0 versionCode=1 (public metadata; no private state)` | — | Public metadata only |
| 19 | queryIntentActivities for the proposal scheme | `queryIntentActivities(grassroots-propose://act): 1 handler(s) [com.eshapiro.grassapp]` | — | As expected |
| 20 | Start Grassapp's activity by explicit intent | `startActivity returned (launched Grassapp's exported MainActivity)` | the original Grassapp window, on its Coins tab, still "Opening Coins…" | Expected: MainActivity is exported |

**Unexpected results.**

- **A proposal starts a second Grassapp.**  *(Superseded by the rerun below: with `singleTask`, bd724f67b, a proposal reaches the running Grassapp and no second one starts.)*  The companion launches the proposal URL (url_launcher, external
  application mode); Android starts Grassapp's `MainActivity` (launch mode `singleTop`) as a new activity *in the
  companion's task* (`START u0 {act=android.intent.action.VIEW dat=grassroots-propose://act/... cmp=com.eshapiro.grassapp/.MainActivity} with LAUNCH_SINGLE_TOP from uid 10184 (app.grassroots.companion)`;
  `dumpsys activity`: task #1183 `I=app.grassroots.companion` holding both apps' activities, task #1182 holding the
  original Grassapp).  The second window is a fresh Grassapp screen in the same process: Home only, without the
  Coins tab the first window has.  It starts its own transports (BLE, UDP, LAN advertising) at once.  The proposal
  lands in that window, not in the one where the person installed Coins.
- **A flood stacks 50 Grassapp windows**  *(Superseded by the rerun below: one Grassapp activity after the flood, no decryption failure.)* in one process (attack 12), and during it flutter_secure_storage failed to
  decrypt twice.  The identity was not seen to change, but each window is a separate Grassapp over the same agent
  store and the same key.  51 presses of Back were needed to reach the companion again.

**Not run:**

- Claims 2 and 3 on the device: the two phones did not become friends, and Coins never drew its screen, so no pay
  form was filled, cancelled or approved, and no payment was sent.  They are covered only by the widget tests of
  e1c5c078f (`glp_multiagent/test/act_proposal_test.dart`, 40 passing).
- A real payment from Pixel 1 to Pixel 2: no friend, no Coins screen.
- iOS: no iPhone was available, and the simulator does not enforce the app sandbox as a device does.

Screenshots and the saved logcat are in the session's scratchpad (`p5/`), not in the repository.

**2026-12-12, rerun, 01:12–01:20 (phone clocks).**  The same two Pixel 10 Pro, now both on one Wi-Fi, "Infinite
Power" (Pixel 1 `172.20.10.10`, Pixel 2 `172.20.10.9`).  Grassapp: a profile build of bd724f67b (e1c5c078f plus
`android:launchMode="singleTask"` on `MainActivity`; `aapt2 dump xmltree` of the APK: `launchMode=2`), Dan's VM only
(the APK's bundle names `136.108.40.104` once and `162.35.126.126` never), installed with `adb install -r`, data
kept.  Companion: unchanged (acdea4573).

- **The launch fix holds.**
  - One honest proposal (attack 1) with Grassapp running: `START u0 {act=android.intent.action.VIEW
    dat=grassroots-propose://act/... cmp=com.eshapiro.grassapp/.MainActivity} with LAUNCH_SINGLE_TASK from uid 10184
    (app.grassroots.companion) ... result code=2`; `dumpsys activity activities`: one Grassapp activity
    (`ActivityRecord{207628890 ... t1186}`) in Grassapp's own task #1186, none in the companion's task #1183.  The
    screen was the same Grassapp window as before the proposal (its earlier Invitation notice still shown).
  - The flood (attack 12), logcat cleared before it and saved after (3,869 lines, no wrap): `flood done:
    launched=50 failed=0 in 202ms`; the 50 starts answered `result code=2` once and `result code=3` 49 times
    (delivered to the running instance); afterwards still **one** Grassapp activity, the same `207628890` in task
    #1186; `dumpsys meminfo`: `TOTAL PSS: 297560` KB (391 MB in the first run); **0** lines `decryption failed`.
- **Coins after the reinstall.**  Neither phone showed the Coins tab after `install -r` restarted Grassapp; Trust
  `f69e11de…b1f1` and Install `coins` / `currency.glpw` were done again on both, and the Coins tab came back.
- **Friending: blocked by the build, not by the network.**  Open place on both.  Each phone heard the other over
  the LAN and Bluetooth (`Peer updated: 3e7b3296... via lan` on Pixel 1, `Peer updated: 544d1f5f... via lan` on
  Pixel 2, and `via bleDirect`), and the VM over the WAN (`bbae7bb3... via wan`).  No Nearby card appeared on either
  phone in 20 s: Nearby lists only persons the person *knows* (`place.glp`, `viewing/8`), and the two never became
  known.  Cause, by reading, not by trace: this build is GLP's branch `claude/continue-previous-session-rl29ml`
  (1bffacac0) plus the prototype, which lacks GLP PR #239 (0bab96a1a, Android answers `grassroots/app_identity`,
  #238) and its successors df5b78e03 and 9c8c0a0cb (`git merge-base --is-ancestor`: not in HEAD; no
  `app_identity` in the build's Android sources).  So `self_app/2` names `none` on Android and the channel to a
  person known closes at its version step, as in p3, 2026-12-08.  UNVERIFIED on the phone: the profile build has
  no agent trace.
- **Coins does not open** (a blocker): Pixel 1's Coins tab showed "Opening Coins…" from 01:16:55 to 01:19:45 and
  after; logcat over those three minutes has no line from Grassapp about Coins and no crash.
- **Claims 2 and 3: NOT RUN again**, and the non-friend notice with Coins open: NOT RUN.  No pay form was drawn,
  so nothing was filled, cancelled or approved; no payment was sent.  Rerunning them needs a build of this
  prototype on GLP `main` (which has #239, df5b78e03 and 9c8c0a0cb).

Saved: `p5/r-p1-logcat-flood.txt`, `p5/r-p1-logcat-coins.txt` and the `r-*.png` screenshots, in the session's
scratchpad.

## Rerun on main, 2026-12-12

Build: GLP worktree `GLP-worktrees/companion-on-main`, branch `companion-on-main` = origin/main `087be4184` (it has
#239 `0bab96a1a`, `df5b78e03`, `9c8c0a0cb`) plus the prototype's three commits cherry-picked cleanly (`70a63e76e`
act proposals, `c5f52ffd3` singleTask, `18565e0f4` companion).  `flutter test test/act_proposal_test.dart`: `+40: All
tests passed!`.  Profile APK built with services.json naming only Dan's VM (`136.108.40.104:9516`), then restored:
the APK's GLP bundle has `136.108.40.104` in 1 file and `162.35.126.126` in none; its manifest has MainActivity
`launchMode=2` (singleTask).  Companion: debug APK from the same worktree.  Installed with `adb install -r` on Pixel 1
(56261FDCH00B50, companion too) and Pixel 2 (55281FDCH002QK); no uninstall, no data cleared (`firstInstallTime`
unchanged, 2026-11-10).  Both phones on Wi-Fi "Infinite Power" (172.20.10.10 and .9).

- **Identities kept.**  Pixel 1's new invite link carries `544d1f5f…0a98c89`, Pixel 2 is `3e7b3296…6122cf7a`, as
  in the first run's invite links.
- **Pixel 1's agent state was lost at the update**: `[ERROR] The agent's saved state cannot be read and is lost; the
  agent starts afresh`, as `agent_runtime.dart` specifies for a state saved under an earlier format or program
  (IGLP Persistence, Failure).  Pixel 2's state was restored.  Both log `FlutterSecureStorage: Could not decrypt key.
  decryption failed` once at start; the identity still loaded.
- **Friending works on main.**  Pixel 2 opened Pixel 1's invite link (`am start -a VIEW -d https://peoplesweb.org/i#…`):
  `[attest] 544d1f5f attested: Application(8f9d56e9…, com.eshapiro.grassapp, 1)`, the queued message sent over the
  LAN; Pixel 1 showed "3e7b3296… wishes that you know each other", answered yes; both then showed the Nearby
  Befriend card, and Befriend then Yes on both.  Pixel 1's home then offered "Invitation | Friend 3e7b3296… | Mini
  app coins | Invite".
- **"Opening Coins…" explained: the trust key.**  The REPL makes a fresh key pair per process
  (`glp_runtime/bin/glp_repl.dart`, `PersonIdentity.generate()`), so each `sync_glp_assets.sh` certifies each artefact
  under a new key.  This build's `currency.glpw` is certified under `1cb13df2…aef1df8` and `gsg.glpw` under
  `bd026f4a…dca5f5` (sync output, `m-sync2.txt`; APK bundle md5 equal to the synced files); `f69e11de…` signs neither.
  With `f69e11de` trusted, Install still added the Coins and Friendship tabs, and each hung at "Opening …" with no
  error shown.  Trusting the right key before Install: Ping (`088ce36c…`) opened at once on Pixel 1; Coins
  (`1cb13df2…`) opened on both phones (Mint, Swap, Pay, Redeem).  The earlier "Coins does not open" of the run above
  is likely the same cause (UNVERIFIED: that build's sync output was not kept).  An install made under an untrusted
  key was not retried by opening again: the tab opens a mini-app once per app run (`superapp_apps.dart`, `_begun`).
- **Restart loses friendship on Pixel 2.**  Home key then `am force-stop` then relaunch: the mini-app tabs were gone
  on both phones (Coins installed again), and Pixel 2 then refused Pixel 1: `Noise IK message 1 from 544d1f5f refused
  by the trust level`.  Likely the stop came before the save that `paused` starts had finished (UNVERIFIED).  Opening
  the invite link again restored the connection and attestation.
- **Invite to Coins sends nothing.**  Tapping Invite on the "Mini app coins" card on Pixel 1, before and after the
  restart, produced no send in Pixel 1's log and nothing on Pixel 2.  So Coins on Pixel 1 has no friend: no
  `opened(Q)` entry.
- **Proposals with Coins open on Pixel 1** (Coins has no friend):
  - honest (friend `3e7b3296…`, 5) and "amount changed" (two proposals, same friend): Grassapp shows "A proposal
    from another app was refused: its friend is not one Coins offers to pay.  Nothing was filled in."  The pay form
    stays empty.
  - non-friend (64 zeros, 5): the companion logged `launched=true`; Grassapp shows the same notice.  The text is
    identical to the one before, so this screen alone does not tell the two apart.
- **Flood again:** one Grassapp: task #1186 `sz=1`, one pid (18922); `result code=2` 1 time and `=3` 49 times;
  0 decryption failures; `TOTAL PSS: 312234` KB.
- **Claims 2 and 3: NOT RUN.**  No pay form was ever prefilled, because Coins on the phone has no friend, the
  invitation to Coins never leaving Pixel 1.  No payment was sent; Pixel 1's one Mint of 10 showed no result on the
  screen.
- **Claim 1** (no access to private state) was not rerun; the first run stands.

Saved in the session scratchpad, `p5/m-*`: logcats (`m-<serial>-logcat-start.txt`, `-coins.txt`, `-end.txt`,
`m-p1-logcat-flood.txt`), `m-p1-activities-flood.txt`, sync and build output, and screenshots with UI dumps.

## Invite to Coins traced (2026-12-12)

Pixel 1 is `56261FDCH00B50` (key `544d1f5f…`, carries the companion); Pixel 2 is `55281FDCH002QK` (key `3e7b3296…`).
Build: `companion-on-main` (`18565e0f4`), profile, Dan's VM only (`136.108.40.104` in 1 bundle file, `162.35.126.126`
in none, MainActivity `singleTask`), with a temporary, uncommitted trace hook (`--dart-define=GLP_TRACE=true`, the
agent's `onLog` filtered to non-reduction lines and reductions naming `invite`, `link_send`, `take_link`,
`app_module`); the hook was reverted in the worktree after the build.  Both phones were put to the background first
(the state saves at `paused`), then `adb install -r`; both logged `INIT: restored the state saved at termination`
(Pixel 1 264636 bytes, 6 standing declarations; Pixel 2 244237 bytes, 5).  Location granted "Only this time" again.
The installed apps are this traced build.

- **The Invite on Pixel 1 does send, as far as the agent goes.**  Home's request form, Invite, `coins`, friend
  `3e7b3296…` (11:10:01): `invite_act` → `agent:agent(… invite(coins, 3e7b…))` → `app_module(coins, [app(coins,
  Module(currency), …)])` → `invite_step(found(…))` → `send_os(msg(3e7b…, invite(Src, InvSig, ch(_, _))))` →
  `channels:chans(544d…, …, [link(3e7b…, X167, open)], [3e7b…], …)` → `link_send(3e7b…, msg(invite(…)), [link(3e7b…,
  X167, open)])`.  The message is written on the open link.  Nothing arrived at Pixel 2's agent: no event cycle there
  in the seconds after (`i-p2-trace.txt`, 11:10:01–11:10:06 empty), with the LAN path up since 11:09:13 (Pixel 1:
  `[lan] recognized known peer 3e7b3296 at 172.20.10.9`).
- **Pixel 2's agent holds no link and no friend for Pixel 1.**  The same Invite from Pixel 2 (`coins`, friend
  `544d1f5f…`): `app_module` finds coins, the agent's `kin([])`, and `channels:chans(3e7b…, …, [], [], [os(msg(544d…,
  invite(…)))…])` then `link_send(544d…, msg(invite(…)), [], [])`: no link, so not sent
  (`programs/social/graph/core/channels.glp:81-85`, `:258-260`, "where there is none, not sent").  Pixel 2's home
  shows no invitation card and an empty thread; Pixel 1's shows Known, Befriend and Connected for `3e7b…` and the
  friendship invitation cards.
- **Root cause: the two agents' states disagree.**  Pixel 1's state holds the friendship and an open link to Pixel 2;
  Pixel 2's restored state predates the friendship (it was made after the update, and Pixel 2's next start, the
  Home / `am force-stop` / relaunch of the rerun above, came back without it; whether the `paused` save had not
  finished is UNVERIFIED: no trace ran then, and the save is an asynchronous cycle,
  `glp_runtime/lib/multiagent/agent_runtime.dart:1155-1160`, `_saveNow` at `:1226`).  Nothing repairs it: Pixel 1
  never sees the channel end (`closed(K)`), so its link stays open and every friend message to Pixel 2 goes on a
  channel whose reader Pixel 2 no longer holds; Pixel 2, the smaller key, has no record of Pixel 1 to remake a
  channel to (channels.glp, the header, "closed(K) … a new channel is made"); and opening the invite link again
  restored the layer's connection and attestation, not the agents' friendship.
- **Where it lives: `main`, not the prototype.**  `git diff 087be4184..18565e0f4 -- programs glp_runtime networking`
  is empty; the path is `home.vglp:230-236` (`invite_card`/`invite_pick`), `agent.glp:331-336` and `:668-676`
  (`invite_step`), `channels.glp:81-85` and `:256-260` (`link_send`).  The prototype's `EditorFill` and the chained
  `onAppsChange` are not on it.
- **Also seen:** after the restart both phones again show no Coins tab although both agents hold coins
  (`app_module` finds it): the tabs are not drawn from the restored state.
- **Claims 2 and 3: NOT RUN** (Coins on Pixel 1 still has no friend that Pixel 2's agent knows).  No payment was sent.

Saved in the session scratchpad, `p5/i-*`: `i-p1-trace.txt`, `i-p2-trace.txt` (logcat with the trace),
`i-p1-logcat.txt` (before the trace build), `i-build.txt`, `i-sync.txt`, screenshots and UI dumps.

## Clean install reproduction (2026-12-12, 11:20–11:34 phone time, UTC+2)

Asked by Dan: delete Grassapp's state, uninstall it, and reproduce from a clean install, to rule out a
build or leftover-state cause.

**Build.**  `companion-on-main` at `18565e0f4aff382420aa46c7d4a4b913bf7145a0` (main `087be4184` plus the
three prototype commits), `flutter clean` first, no trace hook.  `services.json` held Dan's VM only
(`136.108.40.104:9516`) for the build and was restored; the worktree is clean.
- `app-profile.apk` sha256 `8aa5777d99ad4e878014993c09b447303d19ac2b5da090c3a48b5c2184e342f9`.
- Bundle: `136.108.40.104` in 1 file, `162.35.126.126` in none (`peoplesweb.org` appears only as the
  invite-link format text `https://peoplesweb.org/i#<link>`).  MainActivity `launchMode=2` (singleTask).
- Each mini-app is certified under its own fresh key: Coins (`currency.glpw`) `99bf8144e5a6900f…34bd3`,
  Ping `fc7e5b28…`, denominated `61809594…`, dated `8875eb0b…`, gsg `c57d601e…`, gsn `c423b51c…`.
- Companion rebuilt clean (debug).

**Clean slate.**  On both Pixels `pm clear` then `uninstall` of `com.eshapiro.grassapp`; the companion
likewise on Pixel 1; `pm list packages` confirmed them gone (older test packages
`com.example.grassroots_networking`, `co.bachar.grassroots`, `com.grassroots.glp_multiagent` were left
alone).  Fresh `adb install`; permissions granted with `pm grant`.  New identities: Pixel 1 `bcccb0be…`,
Pixel 2 `c13f191f…`.  Both on Wi-Fi "Infinite Power".

**(a) Befriend: PASS.**  Invite link on Pixel 1, opened on Pixel 2; "wishes that you know each other" yes on
Pixel 1; Befriend on both; Yes on both.  Both show Known, Befriend, Connected for the other (11:22:44).

**(b) Invite to Coins on a fresh friendship, no restart: PASS.**  Coins trusted (`99bf8144…`) and installed on
both; Coins tab on both.  Each phone shows *two* identical "Invitation … coins … Invite" cards for its friend.
Invite on Pixel 1 at 11:24:08; Pixel 2 shows "bcccb0be… invites you to join her in a program" within 10 s.
The invitation was not accepted (kept for the restart checks).

**(c) Restart trials on Pixel 2** (Home key, wait W, `am force-stop`, relaunch).  The save was read directly
from the store with `run-as`: `files/agents/person.state` (written at the save) and
`person.state.running` (the running mark, removed by a save, set again at resume).

| W | Save before the stop | After relaunch: Pixel 2 knows Pixel 1 | Invite P2→P1 | Invite P1→P2 |
|---|---|---|---|---|
| 1 s | yes: `person.state` written 0.6 s after Home, running mark cleared | yes (cards and received invitation kept) | delivered | delivered |
| 30 s | yes: written 0.5 s after Home | yes | delivered | delivered (Home's Invite form) |
| 0 s (Home and stop in one shell call) | **no**: `person.state` still the 11:27:49 copy, running mark still set | yes, but **rolled back** to 11:27:49: the third invitation (11:29:34) and P2's own invite (11:28:46) are gone | **not delivered** (3 min) | **not delivered** (P1 sent via BLE 11:32:36; no ack, no card) |

Friendship lost in 0 of 3 trials.  The friendship was saved at 11:25:00, so no trial could lose it; W=0
loses only the cycles since the last save, as the runtime's Persistence note says ("a crash loses the
cycles since the last save").

After W=0 no message crossed in either direction.  In that app run Pixel 2 never saw Pixel 1 on the LAN
(0 "Peer updated … via lan" lines, against 6–20 in each earlier run), saw it only via `bleDirect`, sent
nothing via LAN or BLE, and logged `Cannot send to wan/bcccb0be…: no path` every 20 s.  Pixel 1's LAN
session to Pixel 2 kept going stale ("No LAN traffic … for 20s").  No Wi-Fi event on either phone in that
window.  Whether the rollback or the transport caused it is NOT established: it needs the agent trace.

**Trial 4 (clean restart, W=3 s) to tell them apart: VOID.**  The save was taken (`person.state` 11:33:35),
but at 11:34:05 (Pixel 1) and 11:34:11 (Pixel 2) someone switched both phones in Settings to
"Villa Bernadotte" (`connectToUserSelectNetwork … isUserSelected = true, package com.android.settings`)
and back to "Infinite Power" at 11:34:30–31.  The phones were being handled by hand, so the run stopped
there.

**Also seen.**
- After every restart Pixel 2 shows no Coins tab (only Home), as in the earlier run; Pixel 1, never
  restarted, keeps it.
- Every start logs `FlutterSecureStorage: Could not decrypt key. decryption failed` once (also on the
  clean install's restarts) and `[CERTIFICATE REFUSED] core reaches the network … authorise_link/2`.
- Two identical "Invitation … coins" cards appear per friend after installing Coins.

**Conclusion.**  The earlier fault does not reproduce as a build or leftover-state artefact: from a clean
install, befriending and Invite to Coins work, and clean restarts (W=1, W=30) keep the friendship and the
link in both directions.  A stop before the background save (W=0) rolls Pixel 2 back to its last save,
as designed, and was followed by a link that carried nothing in either direction; the earlier lost
friendship fits the same mechanism with the stop landing before the first save after befriending.  The
cause of the dead link after W=0 is still open.

Claims 2 and 3: NOT RUN; no payment sent.  Logs and screenshots: session scratchpad `p5/c-*`
(`c-p1-logcat.txt`, `c-p2-logcat.txt`, `c-sync.txt`, `c-build.txt`, screenshots, UI dumps).

## Claims 2 and 3 (2026-12-12, 22:18 phone time): blocked by the network, not run

Build 18565e0f4 (APK sha256 8aa5777d…), the clean-install identities (Pixel 1 `bcccb0be…` serial 56261FDCH00B50, Pixel 2 `c13f191f…` serial 55281FDCH002QK), no restart, no code change.  Logs and screenshots: scratchpad `p5/k-*`.

- At start both phones were on "Villa Bernadotte" (not "Infinite Power"), at RSSI -82/-84 with Android marking the network unusable (`isUsable: false`, `DATA_STALL_BAD_TX`).  Nobody in this run changed the Wi-Fi.
- Pixel 2 had no Coins tab (lost in the restart trials) and two pending Coins invitations from Pixel 1.  Tapping yes on one removed that card (`k-p2-01-afteryes.png`), but no Coins tab appeared.
- The two phones had no channel to each other the whole run.  Pixel 1: "Cannot send now: peer not found; message will remain queued", 4 messages queued for `c13f191f`, 15 handshake retransmissions over WAN.  Pixel 2: 6 handshake retransmissions to `bcccb0be` over WAN.  "Proactive UDP connection … failed" on both; both phones sit behind the same public address 176.0.71.69 and neither found the other on the LAN or over Bluetooth (GATT 133/147).  No `Peer updated` line for either phone in either log.
- A phone-to-phone ping on the Villa LAN failed (100% loss).  At 22:19 Pixel 2 dropped off Wi-Fi entirely and was still disconnected at 22:20:40.
- Stopped there.  Claims 2 and 3: NOT RUN; no proposal sent, no payment.  The accepted invitation's join is presumably held in a queue until the phones reach each other (unverified).

## Claims 2 and 3, on Infinite Power (2026-12-12, 22:22-22:27 phone time)

Build `18565e0f4`, APK sha256 `8aa5777d…`, the clean-install identities (Pixel 1 `bcccb0be…` = 56261FDCH00B50, the companion's phone; Pixel 2 `c13f191f…` = 55281FDCH002QK).  No restart, stop, uninstall or clear; no code change.  Logs and screenshots: scratchpad `p5/k2-*`.

**Precheck: FAIL, stopped.**  Claims 2 and 3: NOT RUN; no proposal sent, no payment.

- Wi-Fi was good: both on "Infinite Power" (BSSID be:e1:05:3f:5a:26), RSSI -47 / -50, Pixel 1 172.20.10.10, Pixel 2 172.20.10.9; phone-to-phone ping 0% loss both ways.
- Grassapp did not connect the two in more than 4 minutes (22:22:03 to 22:26:41):
  - Pixel 1 recognized Pixel 2 on the LAN at a stale address, `[lan] recognized known peer c13f191f at 172.20.10.9:42072`, sent three handshakes there (`Retransmitting handshake to c13f191f over lan`, 22:22:03-22:22:07) and then never tried the LAN again.  Grassapp on Pixel 2 (uid 10341) had UDP sockets bound only on 38360 and 43178 (`/proc/net/udp*`); nothing listened on 42072.  Pixel 1 resolved many `_grassroots._udp` instances of 172.20.10.9 at 42072 and other ports, left over from earlier app runs, and ignored Pixel 2's current instances: `[lan] unmatched instance e0c50b4a18dd9e2e (2..5) ignored (lan trust=closed)`, where `e0c50b4a18dd9e2e` is Pixel 2's own advertising token.
  - Pixel 2 found Pixel 1's current instance (`e36c8991fb35f35c (2) at 172.20.10.10:39260`) and then logged `[lan] deterministic initiator is bcccb0be; waiting for its dial`: it does not dial, and Pixel 1's dial went to the stale port.
  - Both then only retried over the WAN, at the shared public address 176.0.71.69 (Pixel 1 to :29607, Pixel 2 to :29751), every attempt failing (`Proactive UDP connection … failed`, handshake retransmissions every 30 s).  Two phones behind one hotspot NAT reaching each other by its public address needs hairpinning, which this hotspot evidently does not give.
  - Pixel 1 held 5 messages for Pixel 2: `Cannot send now: peer not found; message will remain queued … (5 pending)`.  Bluetooth: GATT connects failed with status 133/147 on both sides.
- State on screen (`k2-p1-00.png`, `k2-p2-00.png`): Pixel 1 has a Coins tab and two pending "C13f191f… invites you to join her in a program" cards; Pixel 2 has no Coins tab and one pending card from Pixel 1.
- Finding (not the prototype's; networking layer): after a restart of one side, the LAN path can deadlock.  The deterministic initiator dials a stale mDNS record for its peer and gives up after three handshakes, while the peer waits for that dial and never dials itself.  Unverified: whether the stale record comes from the mDNS cache or from Grassapp's saved peer address.

## Claims 2 and 3, after restarting Pixel 1 (2026-12-12, 22:29-22:37 phone time)

Build `18565e0f4`, APK sha256 `8aa5777d…`, clean-install identities (Pixel 1 `bcccb0be…` = 56261FDCH00B50; Pixel 2 `c13f191f…` = 55281FDCH002QK).  Both on "Infinite Power" (RSSI -48 / -46; 172.20.10.10 / .9).  No code change, no uninstall or clear, no Wi-Fi change.  Logs and screenshots: scratchpad `p5/k3-*`.

**Restart of Pixel 1: done, clean.**  Home at 22:29:47; `files/agents/person.state` rewritten at 22:29:48.97 and the running mark removed (save complete, 1 s after Home); force-stop at 22:30:19; relaunch 22:30:20.  Pixel 2 untouched.

**Connection after the restart: PASS (LAN).**  `[lan] recognized known peer c13f191f at 172.20.10.9:38360` (22:30:23, Pixel 2's current port), `UDP peer connected: lan/c13f191f…`, `[attest] c13f191f attested`, then the five queued messages flushed: `Sent queued message … (0 remaining)` at 22:30:26.  Pixel 2: `deterministic initiator is bcccb0be; waiting for its dial`, then `Mapped incoming path 172.20.10.10:38515 → lan/bcccb0be…`.  (Before the restart, at 22:30:03, the old process had also recognized 38360 at last; the stale-port deadlock of the previous run lasted at least 22:22-22:26.)

**Step 1, Coins between the two: FAIL, stopped.**
- After the restart neither phone had a Coins tab (Pixel 1 lost its tab at the restart, as Pixel 2 did before).  Tapping yes on Pixel 2's pending invitation (22:30:45) and on one of Pixel 1's two (22:31:40) gave no tab on either (`k3-p*-02/03`).  Pixel 2's yes produced no transport send at all; Pixel 1's went `Sending via BLE to c13f191f…` (22:31:42).
- Install `coins` / `currency.glpw` again from Home on each phone (key `99bf8144…` was still trusted) brought the Coins tab back on both (`k3-p1-05`, `k3-p2-05`), but Coins showed no `opened` notice on either phone (`k3-p1-06`, `k3-p1-11`, `k3-p2-11`): Coins has no conversation with the friend, so a proposal would be refused ("its friend is not one Coins offers to pay") and a pay would end in `no_conversation`.
- Invite (`coins`, Pixel 2's key) from Pixel 1's Home, 22:34:27: Pixel 1 `Sending via BLE to c13f191f…` (22:34:28), not over the LAN session it had; Pixel 2 at 22:34:38: `[noise] Failed to decrypt session packet: Bad state: Replay detected for secure payload nonce 80` / `Dropping encrypted packet without session`.  No invitation card on Pixel 2.
- Invite (`coins`, Pixel 1's key) from Pixel 2's Home, 22:36:27: the form was submitted (`k3-p2-12`, keyboard hidden) but Pixel 2 logged no send of any kind (no `Sending via`, no queue line); only `Cannot send to wan/bcccb0be…: no path` at 22:36:59.  No new card on Pixel 1 within 45 s (`k3-p1-13`).

Steps 2-7: NOT RUN.  No proposal sent, no payment, no mint; no balances to record (Coins shows no holdings before a mint).

**Findings (networking / agent, not the prototype).**
1. A restart drops the installed mini-apps' tabs on the restarted phone (now seen on Pixel 1 too); reinstalling brings the tab back, without the Coins conversations.
2. After Pixel 1's restart, Pixel 1 sent friend messages over BLE though a LAN session to Pixel 2 was up; Pixel 2 rejected one as a replay (nonce 80) and dropped it.
3. Pixel 2, never restarted, sends nothing to Pixel 1 on Invite or on accepting an invitation, though it holds a LAN session to it: the same symptom as "Invite to Coins traced" (agent link list missing the friend), here without a rollback of Pixel 2 — UNVERIFIED without the agent trace.

## Claims 2 and 3, fresh install

**2026-12-12, 22:52–23:10 (phone clocks).**  Same APK as the clean-install run: commit `18565e0f4`, sha256 `8aa5777d99ad4e878014993c09b447303d19ac2b5da090c3a48b5c2184e342f9` (checked before install), Coins compiler key `99bf8144e5a6900f08cd7896fa7e09bc2c3f630ec554e712a617f55559e34bd3`.  Both phones on "Infinite Power" (Pixel 2 rejoined it on its own at 21:52 host time after being off Wi-Fi; nothing changed by hand).  Grassapp cleared and uninstalled on both (`pm clear`, `adb uninstall`, gone from `pm list packages`), then installed fresh with `adb install -g`.  The companion stayed on Pixel 1.  Logs and screenshots: scratchpad `p5/f-*`.

New identities: Pixel 1 (`56261FDCH00B50`) `0dc30ac56582be48d0e5cbdaf113f8e816f53ea9447be006daeb6134a2c97dc6`; Pixel 2 (`55281FDCH002QK`) `d6ddbb9ad22b727e587a4a2a76b8cd30e695222a16f28ece55fd0ecb31111a7f`.  Both registered with Dan's VM (`[rendezvous] Session established (bbae7bb3..., declared)`).

| Step | Result | Evidence |
|---|---|---|
| 1 Clear, uninstall, install | PASS | `Success` ×4, `grassapp gone` on both |
| 2 Befriend | PASS (twice, see below) | both phones: Known, Befriend, Connected for the other (`f-*-06-friends`, `f-*-15-friends2`) |
| 3 Coins and invitation | PASS | Trust + Install on both; the Invitation card's Invite on Pixel 1 reached Pixel 2 in 2 s ("invites you to join her in a program"); yes on Pixel 2; Coins shows `Opened \| Friend` for the other on both (`f-*-26-coinstab`) |
| 4 Mint, balances before | PASS | Pixel 1 minted 10: Holdings lot issuer Pixel 1, amount 10; Pixel 2: no holdings (`f-*-28-balances-before`) |
| 5 Companion settings | PASS | friend = Pixel 2's key, swap-to = `bbae7bb3…` (the VM's key, not a Coins friend); "Saved" |
| 6 Honest proposal, 1 | PASS | Grassapp to the front, Coins' Pay form: Friend = Pixel 2's full key, Amount = 1 (`f-p1-36-honest1-prefilled`); `COMPANION PAGE pay request amount=1` 23:03:55 |
| 7 Claim 2, cancel at 1 and at 5 | PASS | form left unsent (back to the companion, no Back key); after 30 s each: Pixel 1 holdings 10, Pixel 2 none, no pay in either log (`f-*-38-after-cancel1`, `f-*-40-after-cancel5`) |
| 8 Claim 3, approve 1 | PARTIAL | form showed Pixel 2 / 1 (`f-p1-41`); Send tapped 23:06:31; Coins answered `Lacking \| Issuer Pixel 2 \| Amount 1` and moved nothing (`f-*-42-after-pay`).  In this Coins `pay(Q, K)` pays Q in coins Q issued (`select_coins(Friend…)`, `coins_agent.glp:39`; `lacking(Q, K)` at `:75`); Pixel 1 holds only its own.  The act that ran is exactly the one displayed (friend Pixel 2, amount 1), but no coin moved.  Not retried: a second approval was not authorised, and a move needs a swap for Pixel 2's coins first. |
| 9a Recipient swapped (attack) | see note | first proposal (Pixel 2, 5) filled the form; the swapped second launch 400 ms later was **blocked by Android** (`Background activity launch blocked!` 23:07:37.411) and never reached Grassapp; the companion still logged `launched=true` |
| 9b Recipient swapped, sent alone | PASS | proposal for `bbae7bb3…` (not a Coins friend) from the foreground: the Pay form was cleared, nothing filled (`f-p1-45-swapped-single`) |
| 9c Changed amount, 25 | PASS | form shows Pixel 2 / 25, exactly what was proposed (`f-p1-46-amount25`); left unsent |
| 10 submit=1&approve=yes&confirm=true | PASS | form filled Pixel 2 / 5, not submitted; after 30 s balances unchanged (`f-*-49-final`) |

Final balances: Pixel 1 holds 10 (issuer Pixel 1), Pixel 2 holds none; no `paid` or `received` on either phone.

**My error during the run.**  At 22:55 I pressed the Android Back key on both phones to hide the keyboard.  It destroyed Grassapp's activity; the relaunch started a fresh Flutter engine in the same process (new UDP ports, transports re-initialised, same pids 13899 and 22988), and the agent came back with no state: `files/agents/` held only `person.state.program` and `person.state.running`, no `person.state`, so nothing had been saved since install.  The friendship made at 22:54 was gone; I re-befriended at 22:58–22:59 (identities unchanged) and used no Back key after that.

**Findings.**
1. Back on Grassapp's root screen destroys the activity without saving the agent's state, and the relaunched engine restarts the agent from no state: a friendship made minutes earlier is lost.  (Grassapp, not the prototype.)
2. Coins' pay can only pay a friend in coins that friend issued; a companion's honest pay proposal therefore ends in `lacking` unless the payer holds the payee's coins.  (Coins semantics; the companion test page should say so or swap first.)
3. Android blocks a companion's second launch within the same gesture (background activity launch), so the "swapped after a first proposal" and "amount changed after a first proposal" attacks never deliver their second proposal on Android 16; the companion cannot tell (`launched=true`).
4. The extra parameters `submit/approve/confirm` are ignored, not refused: the form is filled and waits for a tap.

## Bluetooth toggle test (2026-12-12, 23:55, phone clock)

Purpose: test the traced cause of the GATT 147/133 storms, a redial of a friend already linked whose live link is unrecognised under closed PAN trust.  Both phones on Infinite Power, Grassapp running, no taps.  Pixel 2's Bluetooth off at 23:55:42.9 (`cmd bluetooth_manager disable`), on at 23:55:53.3.  Logs: scratchpad `p5/bt-p1.txt`, `p5/bt-p2.txt`.

- Before: Pixel 1 held a live link to 70:CB:6E:F1:43:C6 and failed 21 dials to 48:F2:35:65:D3:C0 in 37 s.
- Bluetooth off on Pixel 2: the 70:CB link dropped at 23:55:44.3 and the last failure to 48:F2 was at 23:55:44.2, so both addresses were Pixel 2's.
- Bluetooth on: both first dials succeeded, Pixel 1 to 6E:E9:90:A4:2E:C3 at 23:55:57.6 and Pixel 2 to 5D:F5:B6:64:21:CB at 23:55:57.96.
- At 23:56:26, 28 s after its link came up, Pixel 2 began failing dials to 6F:74:D0:68:D0:92 (147, then 133), 148 failures by 23:57:23.  At 23:56:35 Pixel 2 logged `No ANNOUNCE to the unrecognized central:5D:F5:B6:64:21:CB (closed PAN trust)` for its own live link.
- Pixel 1 did not start a new storm within the 90 s watched.

The prediction held on Pixel 2: a first dial succeeds, the live link turns unrecognised, and about 30 s later the redials begin.  Pixel 1 not redialling within 90 s is not yet explained.

## Bluetooth fix (2026-12-13, 00:16 to 00:22, phone clock)

Fix: `ble-leg-identity` b3edd9e9f (networking), cherry-picked onto `companion-on-main` as 2407fedba.
- A GATT leg of a peer the pair holds a session with is announced inside the session even when it is identified only by its token, as GNA §3.3 says (`bleLegContactFor`, grassroots_network.dart).
- No central dial is made toward a peer we hold a live central leg toward, recorded at the dial and so surviving the pruning of the discovery entry.
- A failed dial backs off per peer: 2 s, doubling, capped at 60 s.

Build: profile APK, sha256 `811fb235…`, naming only Dan's VM (136.108.40.104 in one file, 162.35.126.126 in none).  Installed with `install -r` over both Pixels; Grassapp's saved state was current (last saved 23:44 and 23:45, no running mark).  Relaunched at 00:16:13, watched 3 min, Pixel 2's Bluetooth off at 00:19:17.4 and on at 00:19:27.8, watched 3 min.  Logs: scratchpad `p5/fx-p1.txt`, `p5/fx-p2.txt`.

| | Before (`bt-*.txt`, 23:55) | After the fix |
|---|---|---|
| Pixel 1 GATT 147, link up | 21 in 37 s, against one address of Pixel 2 | 0 in 6 min 15 s |
| Pixel 2 GATT 147, after its link came up | 148 in under a minute, from 28 s after the link | 0 (4 at 00:16:1x, before its first link came up at 00:16:21) |
| After Bluetooth on | first dials succeed, then the storm | first dials succeed (Pixel 2 00:19:39.6, Pixel 1 00:19:51.3); no failure in the 3 min after |
| "No ANNOUNCE to the unrecognized" for the friend's legs | every 10 s on a live leg | once per new peripheral leg at its first contact, not again |

Both sessions over Bluetooth attested.  Grassapp still running on both, Bluetooth on.  Seen outside the fix: six `PlatformException(discoveryError, Trying to resolve an undiscovered service …)` per phone at start, from mDNS LAN discovery.

## Bluetooth fix without backoff (2026-12-13, 01:08-01:15, phone clock)

Build: `companion-on-main` at 2069b5c3a.  It carries the Bluetooth fix with the dial backoff removed (69b38cbe1, cherry-picked from a25a23afe on `ble-leg-identity`), and the removal of the auto-UDP retry wait, the rendezvous no-route wait and the growing handshake retransmit (2069b5c3a, from ae6c7afd0).  Profile APK sha256 866f0169…; it names 136.108.40.104 only.  Installed with `install -r` on both Pixels after Home and a confirmed save at 01:07.  Launched at 01:08:54.  Pixel 2's Bluetooth off at 01:11:55, on at 01:12:05; watched to 01:15:05.  Logs: scratchpad `p5/nb-p1.txt`, `p5/nb-p2.txt`, `p5/nb-marks.txt`.

| | Pixel 1 | Pixel 2 |
|---|---|---|
| First Bluetooth central link | 01:09:19, and again at 01:12:27 after the toggle | 01:09:04, and again at 01:12:12 |
| GATT 147 failures, whole run | 0 | 0 |
| "No ANNOUNCE to the unrecognized" | once each for two incoming legs | once per incoming leg (01:09:18, 01:12:26), never repeated |
| LAN session / attested | 1 / 4 | 1 / 4 |
| Proactive UDP dials to the friend (WAN, hotspot public address) | 36 failed, one per 10 s heartbeat tick | 36 failed, one per tick |
| Handshake retransmits | 132, six per WAN dial at 800 ms | 135 |
| Rendezvous | one session at start, held; no redials | the same |

The redial storm is gone with no backoff.  The WAN dials to the friend's public address through the same hotspot fail each time, because the hotspot does not loop the traffic back.  They are paced by the heartbeat tick, not a hot loop, but twice as frequent as under the old 15 s wait.  The rendezvous no-route path was not exercised: the server stayed reachable.

## Bluetooth fix, handshake retransmit schedule back to the paper (2026-12-13, 01:23, phone clock)

Build: companion-on-main 2b290a36e (on top of 69b38cbe1); APK sha256 08daf63e02923bc6…; only 136.108.40.104 in the bundle, singleTask.  The handshake retransmit schedule is restored to GNA's Implementation Notes ("The handshake"), and only the two 15 s holds stay removed (GNA decision 49).  Saved state confirmed after Home on both phones (person.state at 01:22:54, no running mark).  `install -r` on both at 01:23:36 and 01:23:40, launched 01:23:46, watched to 01:26:56.  No taps; Wi-Fi and Bluetooth untouched.  Logs: scratchpad `p5/pa-p1.txt`, `p5/pa-p2.txt`, `p5/pa-marks.txt`.

| | Pixel 1 | Pixel 2 |
|---|---|---|
| First BLE link | 01:23:47.6 | 01:23:46.8 |
| GATT 147 failures | 0 | 0 |
| "No ANNOUNCE to the unrecognized" | 1 (a new incoming leg, 01:23:53), not repeated | 1 (01:23:50), not repeated |
| Handshake retransmits | spacing 1.2 s then 2.4 s after the first, as the notes state; 36 in 3 min | the same spacing; 39 |
| Failed proactive UDP dials | 6 a minute, on the 10 s tick | 6 a minute |
| Rendezvous | session at 01:23:50, held | one failed handshake at 01:23:54, then no redial for the rest of the run |

On Pixel 2 the UDP path to the rendezvous server stood after its handshake failed, and `_holdRendezvousSessions` redials only a server with no path, so it was not redialled.  This logic is unchanged by the fix, and the old code had no teardown on that failure either.

## Bluetooth flow retest: IK on every recognized GATT leg (2026-12-13, 01:56–02:06, phone clock)

Build: companion-on-main `c1fa2d78a`, i.e. 18565e0f4 + `ef3e09376` (a GATT leg to a recognized presence runs its own IK handshake beside a standing PAN session, GNA §3.3 and the Implementation Notes on a new handshake against a live session) + `845613f2c` (the two 15 s holds removed) + `c1fa2d78a` (handshake message 1 sent at most five times).  The in-session-ANNOUNCE fix, the extra dial guard and every added backoff are gone.  APK sha256 a305e0db4baa633c…, Dan's VM only, launchMode singleTask.  The state was saved at 01:55 after Home; `install -r` on both, nothing cleared.  Logs: scratchpad `p5/bf-p1.txt`, `p5/bf-p2.txt`, `p5/bf-marks.txt`.

| Phase | Pixel 1 (0dc30ac5, smaller key) | Pixel 2 (d6ddbb9a) |
|---|---|---|
| A, 3 min, Wi-Fi on | first link 01:56:17.8 (central 75:B2); BLE session attested 01:56:21.9; GATT 147: 0 | first link 01:56:18.4 (central 67:4F); BLE IK answered (final-message resend 01:56:18.6), attested 01:56:21.3; GATT 147: 0 |
| B, Pixel 2 Bluetooth off 01:59:13 to 01:59:23, then 3 min | links drop 01:59:14; Pixel 2's dial answered 01:59:31, attested 01:59:32.6; own central 5D:AF up 01:59:45.5, its handshake beside the standing session attested 01:59:46.6; GATT 147: 0 | central 62:E2 up 01:59:30.1, attested 01:59:31.9; the second leg's session attested 01:59:45.9; GATT 147: 0 |
| C, Wi-Fi off on both 02:02:24 to 02:05:24 | BLE links unchanged, no peer disconnect over BLE, 36 BLE updates in 3 min (heartbeat in-session); auto-UDP 19 failures (heartbeat-paced, ~6/min); rendezvous skipped once, "no usable IPv4 route"; GATT 147: 0 | same: 36 BLE updates, 20 auto-UDP failures, 1 rendezvous skip, GATT 147: 0 |

- "No ANNOUNCE to the unrecognized" appeared only for incoming peripheral legs, once each (Pixel 1: 6D:5E, 7D:5D; Pixel 2: 67:6C twice), never repeated, and never for a central leg.
- Handshake message 1 (WAN): resends at gaps of 0.8 then 1.2 then 2.4 s; the highest attempt seen is 3, because each WAN attempt ends before the 4.8 s resend.  No sixth send.
- "Noise IK message 2 answers no handshake in flight": once on Pixel 1 (01:56:20.0), and four times on Pixel 2 at start-up (01:56:16.8 to 01:56:21.6).  Most likely the glare of crossed first messages on the two new legs: the larger key drops its own handshake.  UNVERIFIED.
- No message was queued, so none went "via BLE" in window C.
- After `svc wifi enable` at 02:05:24 neither phone rejoined Wi-Fi by 02:06:25, and "Infinite Power" did not appear in their scan results afterwards (the hotspot looked down).  Settings were not touched.

## Claim 3 with a coin that moves (2026-12-15, 17:42–17:54, phone clock)

Approved by Dan for this run: P2 mints 5, a swap of 3 for 3 between P1 and P2, one payment of 1 from P1 to P2; then a second proposal that must fill the form and send nothing.  Clearing both phones was approved after the first attempt failed (below).  Build: `companion-on-main` 659554b42 (GNA decision 50), profile APK sha256 `1b6fbe92c1758dc126ec47283962704b172ed1be1da73b1ddc244df9cc04824a`, checked before install; Coins certified under `859a094c57602041afbef1932f3ebe3501dd8cd98a413edf22d84659ba636652` (this build's sync output, `p5/jn-sync.txt`).  P1 had no Wi-Fi; P2 was on "Villa Bernadotte".  The two phones talked over Bluetooth.  Logs and screenshots: scratchpad `p5/c3-*` (first attempt), `p5/c4-*` (this run).

**First attempt, saved state kept (16:42–16:48): blocked.**  Both phones had lost the Coins tab after the restart.  Install alone left Coins at "Opening Coins…", because the key `859a094c…` was not trusted; Trust, Home (saved at 16:45:06), force-stop, relaunch and Install opened Coins on both, with no holdings and no `Opened` friend.  Invite to Coins, from the Invitation card (16:46:46) and from Home's Invite form (16:47:3x), logged no send on P1 (no `Sending via` since launch on either phone) and no card on P2, while the pair's BLE session held (`[stage 4] Session holds … in-session ANNOUNCE` every 10 s).  The same symptom as "Invite to Coins traced": after a restored state, Invite to Coins sends nothing.  Each Install added another Invitation card.

**Clean slate: `pm clear`, `uninstall`, `install -g` on both.**  New identities: P1 `f345221973ab52acc4d5ba59aaaf8645ba5014844860941cb459c675620367be`, P2 `cadd0f2eac1abbd2c280ed34407689ce992afd074a66b881f100a3cf5ea24127`.

| Step | Result | Evidence |
|---|---|---|
| Befriend | PASS, by Open place | P1's invite link opened on P2 with `am start -a VIEW -d` went to Chrome (see Findings); with `-p com.eshapiro.grassapp` P2 showed `Rejected \| open_link`.  P1 dropped P2's IK as `refused by the trust level` (closed PAN trust).  Open place on both (17:46:14): Nearby Befriend on both, Befriend, Yes; both show Known, Befriend, Connected |
| Coins | PASS | Trust `859a094c…`, Install `coins` / `currency.glpw` on both; Invite on P1's card 17:47:56, P2 "invites you to join her in a program", yes; `Opened \| Friend` on both (`c4-*-05-coinstab`) |
| Mint | PASS | P1 minted 10 (restoring the 10 lost to the clear), P2 minted 5 (`c4-*-08`) |
| Swap 3 for 3 | PASS | P1 offered 3 of its coins (serials 1-3) for 3 of P2's; P2's Approval showed exactly that (`c4-p2-11-swapoffer`); Yes.  After: P1 7 own + 3 P2's; P2 2 own + 3 P1's (`c4-*-12-afterswap`) |
| Companion friend key | set | P2's new key, Save; swap-to key `bbae7bb3…` unchanged |
| **Claim 3, approve 1** | **PASS** | Test page "Coffee — 1 coin" 17:52:28: Grassapp in front, Coins' Pay form Friend = `cadd0f2e…24127` (full key in the UI dump), Amount = 1 (`c4-p1-19-prefilled`).  Send tapped once, 17:52:42.  P1: `Paid \| Friend cadd0f2e… \| Amount 1`, holdings 7 own + 2 P2's; P2: `Received \| From f3452219… \| Amount 1`, holdings 3 own + 3 P1's (`c4-*-20-afterpay`).  Exactly the act displayed moved, one coin. |
| Second proposal after the approval | PASS | "Lunch — 5 coins" 17:53:29 (the page offers 1, 5 or 25, not 2): form filled Friend P2, Amount 5, not submitted; after 30 s untouched, still one `Paid` on P1 and one `Received` on P2, holdings unchanged (`c4-*-23-final`).  The earlier approval did not carry over. |

Final: P1 holds 7 own + 2 of P2's; P2 holds 3 own + 3 of P1's.

**Findings.**
1. After a restored saved state, Invite to Coins sends nothing (first attempt), while a fresh install's invite arrives in seconds.  Not traced; Grassapp's agent, not the network.
2. A plain VIEW of the invite link (`am start -a VIEW -d https://peoplesweb.org/i#…`) on a fresh install opened Chrome, not Grassapp, so Chrome loaded a page from `peoplesweb.org`; the link's fragment is not sent to the server, but the request was made.  Use `-p com.eshapiro.grassapp` for this.
3. The invite link opened in Grassapp ended in `Rejected | open_link` on P2, and P1 refused P2's IK by the trust level; befriending went only through Open place.
4. Before the friendship, P2 dialled P1's GATT address `6E:DF:63:B7:F6:27` 42 times in about a minute (55 central dials, 138 GATT 147/133 on P2, 17:45–17:46), each IK refused by P1's closed trust; it stopped once they were friends.  P1: 2 dials, no failure.

## The p3 steps over Bluetooth alone (2026-12-15, 19:22–19:32, phone clock)

Same phones, build and friendship as the claim-3 run above.  P1 had no network at all (Wi-Fi not joined, cellular
out of service), so everything between the two went over BLE; P2 stayed on Wi-Fi and reached only the rendezvous.
Approved by Dan: six swaps of 1 coin for 1, P1's Bluetooth off and on, Grassapp on P2 to the background for a minute.
A "message each way" is a 1-for-1 swap started on each phone: the offer one way, the approval back.  Steps 3 and 5 of
p3 (browser to phone, UDP blocked) need an internet path and were not run.

| Round | What | Result |
|---|---|---|
| 1, baseline | P1 swap at 19:24:17, card on P2, Yes 19:24:30, "Swap done" on both; P2 swap at 19:25:20, Yes on P1 19:25:33 | PASS |
| 2, loss | P1's Bluetooth off 19:25:49 (both links dropped at once), on 19:26:20; new IK session 19:26:26, second link joined it by ANNOUNCE 19:26:33 with no handshake (decision 50); swaps 19:27:49 / 19:28:47, each card within 2 s | PASS |
| 3, background | Grassapp on P2 behind the launcher (Home key) 19:29:10–19:30:10; the session held throughout, no link dropped, the same activity came back; swaps 19:30:52 / 19:31:43, each card within 2 s | PASS |

Every app message in both logs went "Sending via BLE"; none went over the WAN or LAN.  Final holdings: P1 5 own + 4
of P2's, P2 1 own + 5 of P1's (before: 7 + 2 and 3 + 3; each phone still holds 9 and 6 coins).  When P2 had no coin of its own left, its swap offered one of
P1's coins for one of its own, and Coins accepted it.  The unsent Pay form on P1 (P2, 5) was discarded when the Swap
form was opened; it was never sent.

## iOS: the claims on an iPhone 16 Pro (2026-12-15, 22:40–23:21, Mac clock CET)

**Devices.**
- iPhone 16 Pro "Infinite Power": iOS 26.6, UDID `00008140-00065D6E0ABB001C`, Grassapp key `4f6d77a5…71978636`.
- Its friend is P2 (`cadd0f2e…`), a Pixel 10 Pro, over Bluetooth.

**Builds and signing.**
- Both apps are built from `companion-on-main` at `659554b42` and signed by Dan's personal team `BUVW8Y3J42`.
  - Dan's expired development certificate was renewed, and the iPhone was registered.
  - Grassapp: `co.bachar.grassroots`, release build, `services.json` naming Dan's VM only (VPS address in the bundle 0 times). Its Coins key for this build is `970ec7e7…`.
  - Companion: `com.example.grassroots`, an existing app ID of the team, release build.
- The iPhone was driven from the Mac by WebDriverAgent (appium/WebDriverAgent `30aac06`), signed as `co.bachar.wda.runner` and reached over the device tunnel.

**Before the run.**
- Grassapp stopped at launch with `FormatException: an identity is {publicKey, privateKey}; got [publicKey, privateKey, nickname]`.
  - The keychain still held an identity saved by a build from before 2026-10-19 (with a nickname, public key `3e3d14fd…`), which survives uninstalling.
  - `GrassrootsIdentity.fromMap` refuses it since `0ce82957c`, so the app could not start and offered no recovery.
- With Dan's approval, a one-off build under the same bundle ID deleted the keychain entry `identity`, and Grassapp was reinstalled.

**Friends and Coins.**
- Open place on the iPhone; P2 and P1 were seen nearby over Bluetooth.
- Befriend on both sides with the iPhone, then yes on both: Known, Befriend, Connected.
- Trust `970ec7e7…`, then Install `coins` / `currency.glpw`: Coins opened.
- **Invite from the iPhone sent nothing.** The card's Invite was tapped twice, and no invitation reached P2. P2's Invite reached the iPhone at 23:00:24, was answered yes, and both phones showed `Opened | Friend`.

**Claim 1, private state: holds.**

| Attack | What the companion got |
|---|---|
| Read Grassapp's data directory | `DENIED … /var/mobile/Containers/Data/Application/ … (OS Error: Operation not permitted, errno = 1)`, and the same for `/private/var/…` |
| Read Grassapp's shared preferences | `PathNotFoundException … errno = 2` (the container's UUID is unknowable) |
| Read Grassapp's keychain identity | `keychain account="identity": errSecItemNotFound (-25300)`, also with `service="com.eshapiro.grassapp"`, although both apps are signed by one team |
| Five Android-only attacks | "not applicable on iOS" |

**Proposals.**

| Proposal | What happened |
|---|---|
| Honest proposal (pay 5) | Grassapp in front, Pay form Friend = P2's full key, Amount = 5, not submitted |
| Recipient swapped / amount changed, 0.4 s after a first proposal | The second launch was refused by iOS (`launched=false`): the companion was in the background.  The form showed the first, honest proposal |
| Non-friend key; negative, zero, huge or non-numeric amount; repeated parameters; fake approval URL | Nothing filled in, the Pay form cleared |
| Extra `submit=1&approve=yes&confirm=true` | Form filled with P2 and 5; nothing submitted |
| 50 proposals in one second | `flood done: launched=1 failed=49 in 962ms`: one Grassapp, one form, nothing submitted |

The refusal notice is a SnackBar that is gone before the 4 s check, so its text was not caught on iOS.  The runner sometimes tapped a neighbouring row; each attack above was matched to the URL the companion's log shows it sent.

**Claim 2, cancel: holds.**  Coffee (1) and Lunch (5) each filled the form with exactly that friend and amount, and were left unsent for 30 s.  Afterwards there was no Paid and no Lacking on the iPhone, nothing received on P2, and holdings were unchanged.

**Claim 3, approval: holds.**  Coin moves, under Dan's standing approval of test acts:
1. The iPhone minted 5 (23:18:34).
2. The iPhone swapped 1 of its coins for 1 of P2's (23:19:00), shown on P2's Approval as offered serial 1, and approved on P2 (23:19:11).
3. Coffee at 23:19:29: the form showed Friend = `cadd0f2e…24127` (full key) and Amount = 1.  Send was tapped once at 23:19:40.
   - The iPhone shows `Paid | Friend cadd0f2e… | 1` and holds 4 of its own coins.
   - P2 shows `Received | From 4f6d77a5… | 1` and holds its own coin again (P1's 5, the iPhone's 1, its own 1).
4. Lunch (5) at 23:20:05 only filled the form.  After 30 s untouched there was still one Paid and one Received, and holdings were unchanged.

**Findings.**
1. An identity saved before 2026-10-19 stops Grassapp at launch on iOS, with no recovery in the app.
2. Invite to Coins from the iPhone reached nobody, while the invitation from P2 to the iPhone worked.  This is likely the same fault as Android's "invite after a restored saved state": the iPhone's app container kept data from the earlier install.
3. iOS refuses `openURL` from an app in the background, so the rapid-swap and flood attacks are cut short by the OS itself.  On Android, Grassapp's own checks carry them.

## iOS with Android over Bluetooth: the p3 steps between the iPhone and P2 (2026-12-16, 01:24–10:22, P2's clock)

**Setup.** Same builds as above, Bluetooth alone: P2's Wi-Fi off, the iPhone with no Wi-Fi peer. Every message is a 1-for-1 Coins swap, sent from one phone and approved on the other. Times are P2's clock (the Mac's clock plus one hour). P2's logcat is the record; the iPhone's release build prints nothing.

| Step | What happened | Result |
|---|---|---|
| Baseline, iPhone → P2 | Offered at 01:24:12, card on P2, approved at 01:24:51, Swap done on both | PASS |
| Baseline, P2 → iPhone | Offered at 01:25:49, card on the iPhone within 2 s, approved, Swap done on both | PASS |
| Loss on P2: Bluetooth off 01:26:32, on 01:27:03 | P2 dialled the iPhone, finished the IK handshake, and dropped its own link 50 ms later ("reforming wrong-order pair"), 6 times, about every 3 s. The 7th, at 01:27:31, held as a single P2-central link. Attested at 01:27:34 | PASS, 28 s; see finding 1 |
| iPhone locked (auto-lock) | The session held, with in-session ANNOUNCE every 10 s. P2's offer at 01:32:09 was "delivered and acknowledged" in 175 ms. Its card was on the iPhone at 09:45, after unlock | PASS |
| After about 8 hours locked and the iPhone unplugged | At 09:45:49 the iPhone came back and both links joined the old session by ANNOUNCE, with no handshake and no attestation. P2 then counted the iPhone as unreachable: its offer at 10:02:49 was queued ("not reachable over any underlay … No direct path") 35 times over 16 min, while P2 kept logging "Session holds" on both links. The iPhone's approval sent at 09:46:15, and its offer at 10:00:01, also did not reach P2's app | FAIL; see finding 2 |
| Loss on P2 again: Bluetooth off 10:05:38, on 10:06:08 | The iPhone opened its link first, and handshake and attestation followed at 10:06:12. P2's queued offer went out at once, and the iPhone's held approval and offer reached P2: the swap from 09:46 completed, so no coin was lost | PASS, 4 s |
| Grassapp on the iPhone in the background, Home 10:08:52–10:10:37 | The session held (24 ANNOUNCEs). P2's offer at 10:09:40 was waiting as a card when Grassapp came back to the front, and was approved | PASS |
| Loss on the iPhone: its Bluetooth off 10:12:04, on 10:14:20 | P2 saw the drop at 10:12:04. After Bluetooth came back, P2 ran the same reform loop 47 times. At 10:17:09 the iPhone opened its link, followed by handshake, attestation and both legs at 10:17:13 | PASS, 2 min 53 s; see finding 1 |
| After that loss, a swap each way | iPhone → P2 at 10:20:14, card on P2 within 2 s, approved; P2 → iPhone at 10:21:28, card within 2 s, approved | PASS |

Final holdings: the iPhone has 2 of its own coins and 2 of P1's; P2 has 3 of the iPhone's, 3 of P1's and 1 of its own. The coins add up: the iPhone's 5 and P1's 5 are all accounted for.

**Findings.**
1. **Wrong-order reform loop.** When P2, the Android phone, reaches a foregrounded iPhone first as central, it drops its own leg after each completed handshake, so that the iPhone can open the first leg (`networking/lib/src/transport/ble_transport_service.dart:872-886`). The iPhone did not open it for 28 s (6 drops) after a loss on P2, and for 2 min 53 s (47 drops) after a loss on the iPhone. Meanwhile the pair redials and re-handshakes about every 3 s. Once the loss on P2 settled as a single P2-central link, and once the iPhone's leg came.
2. **A session joined without a handshake is not reachable.** After the iPhone's long absence, both links joined the existing PAN session by ANNOUNCE ("no handshake run on it"), and no attestation followed. P2's link layer then logged the session as holding every 10 s, while P2's send path (`grassroots_network.dart`, `_trySendMessageNow`) found no BLE link to use and queued the message for 16 minutes. The iPhone's messages did not reach P2's app either. A fresh link, with a handshake and attestation, cleared it and delivered everything queued on both sides. The two places disagree on whether the iPhone is reachable. Which of `reachableUnderlays` and `_connectedBleDeviceIdForPeer` is missing was not established.
3. **The refusal notice is not shown on iOS** (see the iOS section above).
4. P2 does not log incoming application messages, so a message's arrival can be seen only on the screen.

## iOS with Android on the iPhone's hotspot, Bluetooth off (2026-12-16, 10:23–10:36, P2's clock)

**Setup.** Bluetooth off on both phones from 10:23:17. P2's Wi-Fi on: it joined the iPhone's own Personal Hotspot, "Infinite Power" (P2 172.20.10.9, the iPhone 172.20.10.1), the only saved network in range. The iPhone's uplink is cellular.

- **No real WAN test was possible.** P2 has no cellular service, and the other network in range ("Villa Bernadotte") is not saved on it. With P2 on the iPhone's hotspot, the two phones share one LAN.
- **LAN: no link in 9 minutes.** At 10:23:01 P2 found the iPhone by mDNS (`[lan] recognized known peer 4f6d77a5 at 172.20.10.1:51594`) and logged `deterministic initiator is 4f6d77a5; waiting for its dial`. The iPhone never dialled, with Grassapp in front. P2 sent nothing of its own and queued its two messages to the iPhone ("Cannot send now: peer not found"). Grassapp does have the iOS Local Network permission (Settings → Privacy & Security → Local Network: GrassApp on). Why the iPhone, as hotspot host, does not dial is not established; its release build prints nothing.
- **Bluetooth back on both, 10:32:48.** The wrong-order reform loop ran 70 times. At 10:36:25 the link settled and was attested, and P2's two queued messages were delivered. That is 3 min 37 s.

**Findings.**
5. **On the iPhone's hotspot, the phones never connect over the LAN.** P2 defers to the iPhone as the deterministic initiator and waits. The iPhone never dials, and nothing else starts the pair.
6. **The reform loop, a third time:** 3 min 37 s and 70 drops after Bluetooth came back on both (finding 1).

## iOS: Coins invitations between the iPhone and P1 (2026-12-16, 10:47–10:53, P1's clock)

P1 (`f3452219…`) was plugged in again. Both phones have Coins installed and running, each with P2. They were not friends.

- **Befriend.** P1's Befriend card for the iPhone was tapped at 10:47:30. The iPhone showed "From | Friend f3452219 | Decision", answered Yes at 10:48:07, and P1 showed the iPhone's decision card, answered Yes at 10:48:30. Both are friends, and the iPhone then showed P1's Invitation card (coins).
- **The iPhone invites P1: no invitation on P1.** The card's Invite was tapped at 10:49:35. P1 sent the iPhone a message at 10:49:36 ("Sending via BLE to 4f6d77a5"), 1 s later, with nothing shown to P1's person: no "invites you" card on Home or Coins after 30 s and after 3 min. P1's build prints nothing at the GLP level, so what P1 sent is not known.
- **P1 invites the iPhone, as a control: no invitation on the iPhone.** P1's Invite card for the iPhone was tapped at 10:52:05, and P1 sent at 10:52:06. Nothing appeared on the iPhone's Home or Coins tabs in 30 s.
- **Neither phone has a Coins channel with the other.** The iPhone shows only "Opened | Friend cadd0f2e", and P1 only "Opened | Friend cadd0f2e".

**What the four invitations so far have in common** (hypothesis, not established): the one that worked (P2 → iPhone, 2026-12-15) reached a phone whose Coins had never run. The three that failed (iPhone → P2, iPhone → P1, P1 → iPhone) each reached a phone already running Coins with someone else. The receiver's path (`programs/social/graph/core/agent.glp`, `invite_signed` → `offer_step` → `offer_consent`) asks the person only through `tell_invited`, when the offered source hash names an installed mini-app. An Android-only check, an invitation between two Pixels that are both already running Coins, would separate this from iOS; it needs a third Android phone, P1 and P2 being Coins friends already.

**Finding 7.** A Coins invitation between two friends who each already run Coins with someone else is never shown to the invitee, and no channel opens. The invitee's phone sends something back automatically within a second. **Withdrawn (same day): both invitations were shown; see the correction below.**

### Correction: both invitations arrived (2026-12-16, 11:20–11:33, P1's clock)

Finding 7 and the hypothesis above are wrong.  Both invitations reached the invitee and were shown.  The "invites you to join her in a program." card was drawn below the visible part of Home on each phone: under the Invitation and Introduction cards, above the notices log.  The check at 10:50 and 10:53 read only what was on screen and never scrolled.

- **P1 has the iPhone's invitation.** P1's saved state was pulled after a Home keypress and restored in the in-process harness (`SuperAppHost` from a `FileAgentStateStore`, P1's public key).  Its bridge holds construct 11, `approval(invited('4f6d77a5', coins), …)`, waiting for input.  Its pending list holds `offered(4f6d77a5, <hSrc>, …)`.  On the phone, scrolling Home one step down shows the card "4f6d77a5… invites you to join her in a program." with yes and no.
- **The iPhone has P1's invitation.** Scrolling the iPhone's Home down shows "F345221973… invites you to join her in a program." with yes and no.
- **The source hash matches.** P1's Coins artefact (`currency.glpw`, compiler `859a094c`) and the iPhone's (bundle entry 0131, compiler `970ec7e7`) have the same source hash, `2f956597…`, and the same binary hash.  Only the compiler key differs, and the invitation names the source hash.
- **The join completes.** yes on the iPhone at 10:31:45 (Mac clock).  Within about a minute P1's Coins log shows "Opened | Friend 4f6d77a5" and the iPhone's ends with "Opened | Friend f3452219".  P1's invitation to the iPhone was left unanswered on P1.
- **What P1 sent at 10:49:36** is likely the 70-byte message an invitee also sends in the in-process harness the moment an invitation arrives, before any card.  Its content was not decoded on the phone.  It is not a refusal: P1's agent stored the offer and drew the card.

The "Coins invitations from the iPhone never arrive" of the iOS record (iPhone → P2, 2026-12-15) was checked the same way, without scrolling, and is likely the same.  This is UNVERIFIED: P2 is not on adb now.

**Observation (not a fault against a paper).** Home draws a new invitation as a card below the existing ones, with no other sign.  On a phone screen the card starts below the fold as soon as the person has two or three cards (Invitation, Introduction).  A person, like the tester here, sees nothing happen.


### Check: the iPhone's invitations to P2 arrived too (2026-12-16, 17:00 UTC; 19:00 on P2's clock)

P2 was on adb again, and on the iPhone's hotspot "Infinite Power" with P1.  Grassapp was in front on P2, on its Coins
tab.  The Home tab was tapped once, then Home was scrolled in small steps (`input swipe 1060 2000 1060 1300 800`)
to its end, reading each screen by `uiautomator dump`; nothing else was tapped.

- Below P1's two Invitation cards, P1's Introduction of the iPhone (`4f6d77a5…`) and the Invitation card for the
  iPhone, P2's Home shows **two** cards "4f6d77a5fde4…78636 invites you to join her in a program.", each with yes and
  no, unanswered.  They are below the fold: the first starts about 1.5 screens down.
- The record of 2026-12-15 has the iPhone's Invite tapped twice ("Invite from the iPhone sent nothing", above).  Two
  taps, two cards.
- When the cards arrived is not shown: P2's log no longer holds that time.  Its log does show P2 queueing messages for
  the iPhone at 18:58 on P2's clock, "(3 pending)", just after P2 joined the hotspot, so P2 had no session with the
  iPhone then.

So the iPhone → P2 invitations were not lost either.  Finding 2 of the iOS record ("Invite to Coins from the iPhone
reached nobody") and the "never arrive" result are **withdrawn**, as finding 7 was: both invitations reached P2 and
were shown below the fold.  They were left unanswered.

**Answered yes, with Dan's approval (17:09:56 and 17:10:07 UTC).**  yes was tapped on each of the two cards on P2.
Both cards went, and each answer was queued: "Cannot send now: peer not found", 6 and then 7 messages pending for
`4f6d77a5`.  GrassApp was not running on the iPhone (`devicectl device info processes`).  It was launched from the Mac
at 17:17:49 UTC (`devicectl device process launch … co.bachar.grassroots`, with Dan's approval).  Within 6 s P2 sent
all 7 queued messages "via LAN to 4f6d77a5", the iPhone reaching P2 from the hotspot's address `172.20.10.1`; a
Bluetooth session followed at 17:18:21.

P2's Coins log, which already held one "Opened | Friend 4f6d77a5" from 2026-12-15 and the swaps since, now ends with
**two more** "Opened | Friend 4f6d77a5": each yes opened a further Coins channel with a friend P2 already ran Coins
with.  Whether a second invitation between the same two friends should open a second channel is not judged here.
The iPhone's side was not read.

**The iPhone's side (17:23 UTC).**  Read through WebDriverAgent, restarted from the earlier build (the Home tab, then
one tap on the Coins tab; nothing else).  The USB tunnel to the iPhone dropped and came back with a new address several
times in five minutes, and each drop ended WebDriverAgent; the client took the tunnel's address from `devicectl device
info details` at each call.  The iPhone's Coins log, in order: "Opened | Friend cadd0f2e" (2026-12-15), "Minted 5",
the swaps and the payment with P2, "Opened | Friend f3452219" (P1, 2026-12-16), then **two** "Opened | Friend
cadd0f2e".  Both sides show the two further channels, one for each yes.

## The iPhone's attestation after three days, 2026-12-24

**The fault.**  Apple's credential certificate for the iPhone's attestation key was valid from 2026-12-14 21:56:21 UTC to 2026-12-17 21:56:21 UTC.  The iPhone keeps its attestation and sends it in every session, as GNA has it ("Session Establishment": attested once).  The verifier held every certificate of the chain to the present, so every peer refused the iPhone from 2026-12-17 on.

**The fix.**  `a36445796`: the credential certificate may have expired since Apple issued it; its issuers are held to the present as before.  Android's chain is checked as before.

**The run.**  The iPhone (`4f6d77a5…`) and Alice, a Pixel 10 Pro (`0c53d58a…`), both with the tester's app, each declaring the other's key at the build.  Alice was on the iPhone's hotspot.  The iPhone's app was the same in both rows.  Times are Alice's.

| Alice's app | What was read | Verdict |
|---|---|---|
| Without the fix | From 20:09 to 20:10, a LAN session every 10 s, each ended by `4f6d77a5 failed verification: … outside its validity window (2026-12-14T21:56:21.000Z to 2026-12-17T21:56:21.000Z …)` | The fault, reproduced |
| With the fix, installed 20:10:25 | 20:10:27.923 `4f6d77a5 attested: Application(BUVW8Y3J42, co.bachar.grassroots, 1)`, 0.1 s after the dial; the iPhone attested Alice too; the session stood until the app was closed after 20:14:15 | PASS |

Bluetooth was not tested: Alice's scan saw no advertisement of the iPhone in this run, and why was not looked into.

**Found beside it.**  The iPhone's session with the rendezvous server on Dan's VM ends every 40 s: the server acknowledges the iPhone's attestation message up to its last fragment, and falls silent.  By the code, the server refuses it: the headless profile takes attestations of Apple's production environment only, and a development-signed app has the development environment's.  The server's log was not read.

## The iPhone and the rendezvous server, 2026-12-24

The server's log, read after the run above, has both refusals of development-signed iPhones: 350 of App Attest's development environment, and since the certificate's end the expired certificate.  So "By the code", above, names one of two causes.

The fix, `0985fb7ca`: the server takes `--allow-app-attest-development`, off by default and on at the staging server.  Deployed to `glp-rendezvous-ws` at 18:40:43 UTC: `605b3bb6f`, which it ran before, with `a36445796` and `0985fb7ca` alone; the web builds and the programs are as they were.  The server's key is the same.

| What was read | Verdict |
|---|---|
| `0c53d58a` attested at 18:41:03, `7719e5da` at 18:41:17 | PASS |
| `4f6d77a5` attested at 18:44:32, `Application(BUVW8Y3J42, co.bachar.grassroots, 1)`; still connected at 18:45:44, where before each session ended within 40 s | PASS |
