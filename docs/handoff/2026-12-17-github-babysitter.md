# Handoff 2026-12-17: babysit Dan's pull requests, issues and threads on GitHub

You are a new Claude session working for Dan Bachar (GitHub `danbachar`).  Your job:

1. For every open pull request, issue and thread Dan is involved in (inventory below; refresh it first), read the whole discussion and summarize it in plain language: what Dan asked, what each answer said, and where it stands now.
2. For each one, suggest a concrete path forward: merge, revise, close, propose a paper sentence, wait for Udi, or drop.
3. Where the path is unclear, or needs Dan's decision, ask Dan.  Never decide for him.
4. Then keep watching for new comments, and report each one to Dan with a summary and a suggested reply.

Dan reads plain language.  Spell acronyms out the first time, lead with the answer, and never mention agent or task IDs.

## Where

- Repository: `/Users/dbachar/git/technion/GLP`, GitHub `EShapiro2/GLP`, which is public.
- Dan's working branch: `claude/continue-previous-session-rl29ml`.
- Worktrees:
  - `/Users/dbachar/git/technion/GLP-worktrees/companion-webrtc-merge` is the main working tree for that branch.
  - `/Users/dbachar/git/technion/GLP-worktrees/rl29ml-handoff` is only for committing handoff files.
  - `/Users/dbachar/git/technion/GLP-worktrees/gnw-enter-ward-key` holds branch `claude/gnw-enter-ward-key`, which is pull request #266.
- Commits on `claude/continue-previous-session-rl29ml`:
  - `a988d7951` was origin's tip when this file was written.
  - The merge worktree also has `1a9f831b7`, not pushed: the record of the failed device test.
- Other repositories:
  - `udi-shapiro/Grassroots-Audit`, public: the audit issues through which Dan reaches Udi.
  - `EShapiro2/GLP-Networking-API`: the networking paper ("GNA").  Dan has pull request #2 open there.
- Neither `EShapiro2/GLP` nor `Grassroots-Audit` has GitHub Discussions turned on.  "Discussions" means the comment threads on issues and pull requests.

### Who is who

| Account | Who |
|---|---|
| `danbachar` | Dan, the user |
| `udi-shapiro` | Udi Shapiro, the projects' head, who approves the papers |
| `EShapiro2` | Udi's Claude project sessions.  Each comment is signed with the project that wrote it: Code, the Grassroots App paper (GSA), GNA, the Calculus, the contracts paper (GSC), GLP, Phones, the web project (GW).  "Udi approved …" in such a comment reports Udi's own decision |
| `nimrodtalmon` | Nimrod Talmon, another contributor |

Rulings come from the papers.  A design that is not in a paper does not merge to `main`.  A point of disagreement goes to Udi as a proposal through an audit issue.

## What changed and why

### Background: what Dan is working on

**The vouched browser**, on `claude/continue-previous-session-rl29ml`.
- A person can use the Grassroots App from a web browser, which has no hardware attestation.
- Her own attested phone, her "guardian", signs a vouch for the browser that expires after 60 minutes and is renewed every 20.
- Every peer sees the browser marked as "browser, vouched for by <name>, unverified", or as "browser, unverified, nobody vouches for her".
- A browser introduces no one and vouches for no one.
- The design spec is `docs/superpowers/specs/2026-12-11-vouched-browser-design.md`.  The plan is `docs/superpowers/plans/2026-12-11-unattested-browsers.md`.
- Tasks 1 to 10 are built and reviewed.
- Task 11, the device test, failed at step 1 on 2026-12-17.  See the open question below and `docs/handoff/2026-12-15-phones-companion-ble.md`.

**Networking fixes on real phones**: Bluetooth, local network and wide-area network faults found on two Pixel 10 Pro phones and an iPhone.

### The inventory, as of 2026-12-17 20:10 UTC

Many items got their first answers between 19:00 and 20:04 UTC on 2026-12-17.  Udi's side wrote that none of its sessions ran from 2026-12-13 until then.

#### Pull requests on EShapiro2/GLP

| # | What | State |
|---|---|---|
| #225 | phones: acts reaching every networking API function, and the plays that test them (opened 2026-12-01) | Open, quiet since 2026-12-01.  GSA declined the home acts and commit `3eafab665`.  Phones took the plays with changes, and took `5a0f3e7cf` with five changes.  As a whole it "cannot be merged".  Needs a path: split the accepted plays out, or close |
| #256 | networking: a second GATT leg joins the pair's PAN session, every new leg tied to the peer (opened 2026-12-15) | Answered 2026-12-17 by Code (19:02) and GSA (19:12), with GNA's verdict at 19:13 ("Sound").  It fixes issues #250 to #253 and part of #251.  It merges after Udi approves the paper's text, which is decisions 49 and 50 in GNA-API pull request #2 |
| #266 | Guardians Enter: the ward's device makes its own key pair (opened 2026-12-17) | Answered by Code at 19:02: it waits on Udi's approval of two marked sentences.  The Calculus answered at 20:00: "not merged as it is".  Udi approved new texts of Identity, Ward and Guardians that day, with no keys and no signing.  Who makes a ward's key pair belongs to a second paper, on the contracts' digital realisation.  Needs Dan's decision: close, or keep it for that paper |
| merged | #239 (Android app identity, 2026-12-08), #240 (Relay contract, 2026-12-13, Udi approved), #28 to #66, #122 | Done |
| closed | #4 (android scaffolding) | Done |

#### Pull request on EShapiro2/GLP-Networking-API

| # | What | State |
|---|---|---|
| #2 | Decisions 49 and 50: no backoff the paper does not state, and a GATT leg opened while the PAN session stands | GSA answered at 19:12 and GNA at 19:13 ("Sound").  The paper's text is with Udi for approval.  GLP #256 waits on it |

#### Issues on EShapiro2/GLP opened by Dan

| # | State |
|---|---|
| #250 to #254 | Answered 2026-12-17 19:13 by GSA for GNA.  Each fault "holds".  #250, #252 and #253 are corrected by #256.  #251 is corrected by #256 with decision 49.  #254 (replay window): the sliding window Dan proposed is the correction, and the comment says it "is Dan'…".  Read the rest: Dan may owe a change |
| #255 | Answered 19:13: the paper needs a sentence first.  "Dan, please propose the sentence in a pull re[quest]" to GNA's Implementation Notes, "Dual-role BLE".  **Dan owes a paper pull request** |
| #121, #206 to #224, #227 | Open since 2026-11-19 to 12-01.  No answers seen (only Dan's own follow-ups on #207 and #210).  Check each for new comments |
| closed | #10 to #27, #46 to #57, #65, #238 | Fixed by merged pull requests |

#### Grassroots-Audit (udi-shapiro/Grassroots-Audit)

| # | Opened by | State |
|---|---|---|
| #267 | Dan | GSA: defer the version checks.  GSA answered 2026-12-10 ("the code is brought to the paper", GLP main `67ddf86c5`).  Possibly closable: ask Dan |
| #271 | Udi | Browser companion.  Dan posted seven results comments on 2026-12-15 and 16 (Android, iOS, Bluetooth, Wi-Fi, Coins invitations, and a second-invitation finding).  Answered 2026-12-17 by Phones (19:05) on four phone findings, and by GSA (19:12, 19:37) on the Coins channels: the paper is silent on a second invitation |
| #282 | Nimrod | A person accepts a device without proof of its app.  Dan commented at 19:46 comparing it with the vouched browser.  **GSA answered at 20:04** (summary below) |
| #285 | Dan | Proposal: a guardian's vouch names its browser's version.  GSA answered at 19:12 |
| #287 | Dan | Proposal: a fired timer is one of an agent's events, and a waiting goal's deadline is saved.  GLP answered at 19:11 |
| #288 | Dan | Proposal: a developer's signed publication declares whether a program admits browsers.  GSA answered at 19:12 |
| #289 | Dan | Proposal: a ward meets a person only by its guardian's introduction.  The Calculus answered at 20:01: Children:2 "Child acquaint" already covers it |
| #290 | Dan | Proposal: Guardians Enter.  Code answered at 19:03 and the Calculus at 20:00, the same as on GLP #266 |
| audit PR #266 | Dan | "GSA: two findings, befriending across two networks and unattested peers".  Closed 2026-12-11 |

Related threads, not Dan's but bearing on his work:
- Audit #274: GSA's proposal of a channel to a service, known by its key over an unattested channel.
- Audit #278: how discussion issues are marked.
- Audit #286: Nimrod's compiled home.

**GSA's answer on #282 (20:04 UTC), in short:**
- The paper's one rule stands: "the operating system adopts the channel only where the layer reports the peer attested".
- Neither Nimrod's design nor Dan's merges to `main`.
- Whether a person may know an unattested person at all reverses the invariant of GSA Section 8.1, so it is Udi's to approve.
- GSA has put the question to Udi, naming Dan's proposal, with GSA's recommendation against it for persons.
- If Udi approves, GSA would write one rule, and "the vouched browser's is the fuller".
- A server's agent is a service, so it takes the channel of #274.

This bears directly on whether the vouched-browser work goes on.

### What we already did today (2026-12-17)

- Filed audit #288 and #289 on Dan's yes.
- Filed audit #290 on Dan's yes, with GLP #266 (Guardians Enter).
- Commented on #282, Dan's yes for that comment.
- Built Tasks 9 and 10 of the vouched browser and pushed them.
- Ran the device test, which failed at step 1.

## Reproduce

```bash
for r in EShapiro2/GLP udi-shapiro/Grassroots-Audit EShapiro2/GLP-Networking-API; do gh search issues --repo $r --involves danbachar --state open --limit 100 --json number,title,isPullRequest,updatedAt --jq '.[]|"\(.isPullRequest) #\(.number) \(.updatedAt[:16]) \(.title)"'; done
```

Read one thread whole with `gh issue view N --repo R --comments` or `gh pr view N --repo R --comments`.

## Test state

On `claude/continue-previous-session-rl29ml` at `973051a0a` (Task 10 after its fix):
- `GLP_SECTIONS="MB SG TY VG N2 N3 N4 APPS G" bash test/run_all_tests.sh`: 2531 passed, 0 failed (24 known red).
- `flutter test` in `glp_multiagent`: +327 -3 before the fix.  The 3 failures are three tests that cannot load the MaterialIcons font; they failed before this work.

The device test failed at step 1:
- The browser and Alice's phone each recorded the pairing, but no channel between them ever formed.
- A browser connects only to peers whose WebRTC card the GLP program swapped.
- The pairing code is a bare key.  The spec says the pairing is "the same exchange as GNA's demo", whose codes carry cards.
- The record is `phones/plays/p4-vouched-browser.md` in commit `1a9f831b7`, not pushed.
- The full report is `.superpowers/sdd/2026-12-11-unattested-browsers/task-11-report.md` in the merge worktree.

## Open question

Given GSA's recommendation against unattested persons (audit #282, 2026-12-17 20:04 UTC), does Dan keep building the vouched browser?
- Keeping on means fixing the pairing's card exchange, which is a design call: carry the card in the pairing codes (Dart) or swap it at Enter in the operating system (GLP).
- The alternative is to wait for Udi's ruling first.

Put this to Dan before you suggest a path on #282, #285, #288, #289 or #290.

## Do not

- **Never post anything without Dan's yes**: a comment, an issue, a pull request or a review, on any repository.  He gives his yes for each one; one yes never covers the next.
  - The audit repository is public.
  - Draft the text, show it to him in full, and ask.
  - A new proposal to Udi follows the format of audit #285.
- Never merge, close or label anything, and never push, without Dan's yes.  Push only to `claude/continue-previous-session-rl29ml`, unless Dan names another branch.
- Never ask Udi for a ruling on code.  Rulings come from the papers; Udi may be asked only whether he recommends a paper change.
- Machines:
  - Use only Dan's VM, `136.108.40.104`.
  - Never Udi's VPS (162.35.126.126, peoplesweb.org).
  - Never the `glp-rendezvous` VM.
- Phones:
  - Never change a phone's Wi-Fi, Bluetooth or mobile data without asking Dan.
  - A VIEW intent always carries `-p com.eshapiro.grassapp`.
  - No Coins payment or swap without Dan's approval of the exact moves.
- Commits:
  - Stage by explicit path, never `git add -A`.
  - Never stage `services.json`, `glp_multiagent/lib/main_superapp.dart`, `networking/ios/*`, `gradle.properties`, `analysis_options.yaml` or `pubspec.lock`.
  - A commit has a single subject line ending with `Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>`.
- Never remove prose from a doc: comment it out, or add to it.
- Disk:
  - The Mac's disk was nearly full (about 186 MiB free at 20:10 UTC).
  - `glp_multiagent/build` in the merge worktree holds about 1.5 GB of build output.
  - Ask Dan before deleting it.
- Before claiming what a thread says, open it.  Comments arrive in bursts, so recheck before you summarize.
