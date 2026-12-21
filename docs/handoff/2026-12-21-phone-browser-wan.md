# Handoff: in charge of the phone–browser WAN integration (2026-12-21)

For a new Claude session that owns getting Grassapp on the phones and the Grassroots App in a web browser to work together over the internet (WAN), through Dan's rendezvous server. The user is **Dan** (Dan Bachar). The repository's files say "Udi": Udi Shapiro (GitHub `EShapiro2`) owns the repositories and most papers.

**Another new session** is watching the pull requests and audit issues. Its handoff is `docs/handoff/2026-12-21-pr-babysitter.md`. It owns two things you must not decide:
- whether the save-on-change stays (audit issue #322);
- the held Invite-after-restart fix.

Ask Dan before you build on either.

## 1. Where

**Repository.** `EShapiro2/GLP`, cloned at `/Users/dbachar/git/technion/GLP`. Do not work in that main checkout: it sits on an old commit another session left.

**Branch.** `claude/continue-previous-session-rl29ml`. On GitHub it is at the commit holding this file, whose parent is `32a3cb651`.

**Worktrees:**
- `/Users/dbachar/git/technion/GLP-worktrees/companion-webrtc-merge`, local branch `companion-webrtc-merge` at `4a1113875`. It is two unpushed commits (`7eda7f5a5`, `4a1113875`, the held fix) ahead of the remote's `af8cd1334`, and behind it by the two handoff commits. **Do not push it or rebase it.** The other session owns those two commits.
- `/Users/dbachar/git/technion/GLP-worktrees/rl29ml-handoff`, detached, used only to write handoffs and push them.
- For your own code, run `git -C /Users/dbachar/git/technion/GLP fetch origin` and make a fresh worktree off the remote branch, for example:

```bash
git -C /Users/dbachar/git/technion/GLP worktree add /Users/dbachar/git/technion/GLP-worktrees/browser-wan -b browser-wan origin/claude/continue-previous-session-rl29ml
```

  Push it as `HEAD:claude/continue-previous-session-rl29ml`, fast-forward only. Fetch first; if the other session has pushed, merge `FETCH_HEAD`.

**The GNA paper** (Grassroots Networking API, Dan's own) is at `git@github.com:EShapiro2/GLP-Networking-API.git`:
- local clone `/Users/dbachar/git/technion/GNA`;
- worktree `/Users/dbachar/git/technion/GNA-worktrees/webrtc-resignal`, branch `webrtc-resignal`. It is at `2c51cf1` locally and `7b34306` on GitHub: five local commits, whose push needs Dan's yes.
- PRs EShapiro2/GLP-Networking-API#1 (`webrtc-browsers`, the browser profile) and EShapiro2/GLP-Networking-API#2 (`ble-leg-session`).

**The GSA paper** (Grassroots Social Graph, Udi's) is at `/Users/dbachar/git/technion/GSA-paper`.

**The server.** Dan's VM is `glp-rendezvous-ws`, `136.108.40.104`, in GCP project `grassroots-492516`:
- the hosted app: `https://136.108.40.104/grassroots/`;
- the WebSocket server: `wss://136.108.40.104/rv`;
- UDP: `136.108.40.104:9516`, server key `bbae7bb3…`.

It serves **`605b3bb6f`** (deployed 2026-12-19). Everything after that is phone-side or not deployed.

**Phones.** Two Pixels on adb, on Wi-Fi "MoHo", with no SIM:
- Alice: `55281FDCH002QK`, 192.150.0.245;
- Bob: `56261FDCH00B50`, 192.150.0.244.

Both run the regular Grassapp built from `87dc12b19`.

**The browser** for tests is Playwright Chromium on the Mac.

## 2. What changed and why

**The design.** A person on a phone can know, befriend and run mini-apps with a person in a web browser. The browser is either vouched for by its owner's attested phone (its guardian) or unvouched. It is marked "unverified" on every screen.
- Spec: `docs/superpowers/specs/2026-12-11-vouched-browser-design.md`.
- Plan: `docs/superpowers/plans/2026-12-11-unattested-browsers.md`.
- Earlier WebRTC design: `docs/superpowers/specs/2026-12-02-webrtc-transport-design.md`.

**The transport.** The browser uses the networking layer's browser profile:
- a WebSocket to the rendezvous server, which swaps the two sides' connection cards and carries no messages;
- a WebRTC data channel to each peer.

Phones reach each other over UDP, LAN or Bluetooth.

**Built and reviewed**, in the ledger at `companion-webrtc-merge/.superpowers/sdd/2026-12-11-unattested-browsers/progress.md`. Plan Tasks 0–10 plus follow-ons 10b–10h:
- the pending state of an unattested channel;
- the vouch (`vouch(Ward, Guardian, Expiry)`, lifetime 3 600 000 ms, renewed every third of it), its expiry and Retire;
- no introductions through a browser;
- befriending a vouched browser with the guardian's consent;
- mini-apps admitting browsers by `publish(Src, Cmp, any)`;
- the marks on screens;
- pairing by two-way QR, the codes carrying the WebRTC cards;
- befriending by link or QR;
- B1: a browser reconnects to the people it knows through its guardian when it gets a newer vouch;
- A3: the layer re-signals WebRTC itself, only where one end is a browser. This is GNA decision 51; the server relays ring/absent/refused/card;
- the browser's state kept across a reload, an old form refused with "?new";
- a status per person;
- decision 52: same public address means same LAN.

**Device runs** are recorded in `phones/plays/p4-vouched-browser.md`. Run 8 was on the hosted app at `1fcf268ab`, and these passed:
- setup;
- Alice's restart, links back in 25.8 s;
- the browser's reload, state back in 9.1 s and links in 20 s;
- expiry and B1, in 21.5 s;
- Retire, in 0.1 s.

Runs 9–15 went to phones on one router: the LAN, statuses, the stall, pruning, the ping tab, saving.

**Known open items on the browser path:**
1. **The final review's I1.** A malformed message from an admitted unattested peer can stall the channel process. Dan took "(c) accept for the demo" and filed the long-term fix as audit issue #303, a process per link.
2. **M1, a residual from the review.** A browser whose first Noise handshake message is lost over WebRTC may never reconnect. This is UNVERIFIED on devices: run 8 saw no retransmission.
3. **Save-on-change in the browser** (`glp_multiagent/lib/main_web.dart:177`, `saveOnChange: true`). It is pushed but not deployed. Udi's side answered #322 against saving while running. That is the other session's question, with Dan.
4. **Invite after a crash restart.** An Invite was lost (device run 15). The held fix makes the smaller key remake the link. When the larger key restarts, the friend's first message is lost before recovery. A browser reload in the middle of a session may hit the same path: UNVERIFIED.
5. **Audit issues waiting on Udi:**
   - #282, where GSA recommends against unattested persons; neither design merges until Udi approves;
   - #285, #288, #289, #290 and #302.
6. **Deferred minors:** the many entries "minor (deferred)" in the ledger, Tasks 3–10h.

## 3. Reproduce

**The WAN browser–phone play:** `phones/plays/p3-browser-phone-wan.md` (WebRTC over the rendezvous server). The vouched-browser play is `phones/plays/p4-vouched-browser.md`; run 8 is its model of a hosted-app run.

**Redeploying the hosted app needs Dan's yes each time.** Its `services.json` names only Dan's VM. From the repository root, with gcloud logged in to `grassroots-492516` and Flutter 3.47.9:

```bash
bash networking/glue/deploy/staging/deploy.sh
```

Then check that `https://136.108.40.104/grassroots/` loads, and that its console shows `[headless] over WebSockets to its rendezvous servers`.

Without a redeploy, run 7 served `flutter build web` from the Mac to Playwright. Use `?new` for a fresh browser state.

## 4. Test state

At `87dc12b19`, and `4a1113875` for glp_multiagent:
- `glp_runtime`, `dart test`: +2987, 6 skipped.
- `glp_multiagent`, `flutter test`: +358 -3. The three are known: coins_screen, superapp_screen, village_market_screens.
- `glp_multiagent/test/web`, Chrome, `-j 1`: +14 at `d4722b468`. It flakes with two files at once.
- `networking`, `flutter test`: +692.
- `networking/core`: +386 -2. The two are the known `ip_address_test` pair.
- `networking/glue`: +25, apart from `rendezvous_server_test.dart`, which hangs at its 4th test ("invite_link … both punch"). That hang is pre-existing and not diagnosed.
- REPL sections, `GLP_SECTIONS="TY SG MA APPS" bash test/run_all_tests.sh`: 776 passed, 20 known red.
- `flutter build web --wasm`: builds.

## 5. Open question

Does Dan approve redeploying the hosted app on `glp-rendezvous-ws` from the branch head? The VM serves `605b3bb6f`, while the phones run `87dc12b19`. The next phone–browser WAN run should not mix a stale browser with new phones. The alternative is serving the web build from the Mac, as run 7 did. Ask before the first WAN run. Agree with the other session first on whether save-on-change is still in the build.

## 6. Do not

- **Machines.**
  - Only Dan's VM `136.108.40.104`.
  - Never Udi's VPS (`162.35.126.126`, peoplesweb.org).
  - Never touch the student VM `glp-rendezvous`. Dan: "KEEP THE STUDENT VM INTACT".
  - No redeploy without Dan's yes.
- **Outward actions.** Every post, comment, issue, PR change, GNA push or redeploy needs Dan's yes for that one action. Never merge.
- **Writers.** Never two writers in one worktree. Never touch `companion-webrtc-merge`'s unpushed commits.
- **Commits.**
  - Stage by explicit path; never `git add -A`.
  - Never stage logs, `main_superapp.dart`, `networking/ios/*`, `gradle.properties`, any `analysis_options.yaml`, `pubspec.lock` or `services.json`.
  - Messages: a single-line subject, a blank line, then `Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>`.
- **Builds.**
  - For an APK or web build, set `services.json` to Dan's VM only and restore it byte for byte after. No `GLP_DEBUGLOG`.
  - Add `-p com.eshapiro.grassapp` to VIEW intents.
- **Flutter and Dart runs.**
  - Take the lock `/private/tmp/claude-502/glp-flutter.lock` (mkdir, then rmdir).
  - The quiet check is `pgrep -x dart` and `pgrep -x dartvm` only, never `pgrep -f`.
  - Run `df -h /` first and stop under 4 GB. It is about 4.1 GB, and a build drops it to about 2.7 GB: delete build output after.
- **Papers.**
  - Code follows the papers; a gap is a blocker, never worked around.
  - Udi owns GLP-Spec, IGLP, vGLP and GSA, and the ping mini-app. Changes go as audit issues on `udi-shapiro/Grassroots-Audit` in the #285 format, each with Dan's yes.
  - Dan owns GNA: its items are informative "Decision (GNA)".
  - `.glp` files Udi wrote are not changed without approval.
  - `home.glp` is only re-emitted from `home.vglp`.
- **GLP typing.** Every procedure is declared, with no `_` or `_?` (§18 of `docs/typed-glp-manual.md`).
- **Tests.** `Timeout.none`, Completers, no clock decides a test; never remove or weaken a test; test first.
- **Stored state.** Never convert or support old stored formats; fail loudly, naming the fresh start (`?new` in a browser, clear data on a phone).
- **No backoff** in connection setup.
- **Phones and the Mac.**
  - Phone tests need no permission, including the phone Wi-Fi and Bluetooth toggles a play prescribes; restore them after.
  - adb clear, uninstall and Back are allowed.
  - Never change the Mac's network or Bluetooth without asking.
- **Writing to Dan.**
  - Lead with the answer in at most three lines, in plain language; spell out acronyms.
  - Never cite task IDs or agent IDs.
  - Confirm which run or branch is meant before acting.
- **After a compaction.** The first line to Dan is "I have emerged from my <n>th compaction". Then write the handover and push it, and reread the GLP `CLAUDE.md`, `phones/CLAUDE.md` and `networking/CLAUDE.md`.
