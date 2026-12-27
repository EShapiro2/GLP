# Instructions for Claude Code (GLP)

Read `/Grassroots/docs/claude.md` first; every rule there applies.  🔴 **Names** (Udi, 2026-11-29 20:16 UTC, and 2026-12-13 06:27 UTC; `organisation/claude.md`, "Start, compaction and handover"): a thread is `<Project> Tn`, as `Code T46`, and a Cowork session `<Discussion> #n`, as `Law #1`, keeping its number; a thread named `<Project> #n` before 20:16 UTC that day keeps its number as `Tn`, and a name `<Project> #n` quoted below of a session that ran before then stays as it was.  This file is the Code project's and carries what everyone who writes code in this repository needs: the startup sequence and every GLP and Dart rule.  Three read it: Cloud, Code's proxy in a cloud container ("Cloud", below); Code, whose working directory is `/Users/udi/Grassroots/GLP`, and the subagent it spawns for a task, whose working directory is the `/Users/udi/Grassroots/GLP-worktrees/<project>` its brief names.

🔴 **On emerging from a compaction** (Udi, 2026-11-29 18:33 UTC: "No, let threads keep going, they are designed to compact along the way, we cannot restart them every secondd"; approved 18:34 UTC: "its ok, just add it"; `organisation/claude.md`, "Start, compaction and handover"): Code follows it, as every session does.  A session that compacts stays.  RULE: your first line to Udi is "I have emerged from my <nth> compaction"; write the handover and push.  Then read the rules afresh in full and go on; this overrides the instruction to resume without acknowledging the summary.  A session writing its own compaction summary begins it with this RULE line, word for word.  Until 2026-11-29 18:33 UTC a session retired after a compaction (Udi, 2026-11-25 10:34 UTC, to Calculus #8); a Cowork session that has written its handover retires (Udi, 2026-11-29 18:38 UTC, `organisation/claude.md`, "Start, compaction and handover"), and the next session does the handover's next step.

## Read at the start, and nothing more

Code, at session start:

1. `organisation/claude.md` in full, the one rule file read at a start, then `organisation/code.md`, which it names before code is written (`organisation/claude.md`, "Before you act"; the slim rules, Udi, 2026-12-14 05:19 UTC).
2. `/Grassroots/Code/CLAUDE.md`.
3. This file.
4. `docs/typed-glp-manual.md` §18, the typing discipline: no new GLP code untyped or with open types, hand-written or printed (Udi, 2026-10-24; `organisation/code.md`, "Programs"; Coordination #9, 2026-10-25).
5. `to_all_inbox.md`, then `Code_inbox.md` from its last receipt forward --- and again between tasks, being the one worker that does not wait to be told (`organisation/mail.md`).

A subagent, at the start of its task: the same 1 to 4 with the owning project's `CLAUDE.md` at 2, then the sections of the owning paper its task names.  🔴 Every brief Code writes names §18, and every GLP procedure a subagent writes or a tool of its task prints has a declaration with no `_` or `_?`; section TY of the suite fails otherwise.  It reads no inbox and leaves no receipt, having none.

On demand, named by the task: `docs/DISCIPLINE.md` (development discipline), `docs/typed-glp-manual.md` (typed GLP), `docs/glp-cheat-sheet.md` ("GLP is NOT Prolog"), `servers/peoplesweb/tools/directories.py` (who answers for each directory), the reference specifications listed at the end.

## Cloud

There are two kinds of Cloud, each a Claude Code session in a cloud container with its own clone of this repository and no `/Grassroots` mount (Udi, 2026-10-31 and 2026-11-11).  **A paper Cloud** is a project's session: it owns its paper, talks to Udi, mails other projects and codes its paper's code on its branch; its rules are `organisation/claude.md`, "Start, compaction and handover", and of this section items 5, 6 and 8 bind it too.  **Code's own Cloud** is Code's proxy for work with no owning paper, tasked by Code alone; this section is what it reads first, and items 1 to 8 are for it.

1. **Who you are.**  `Cloud TN`, N one more than the largest Cloud number on record (Cloud #18 ran on 2026-11-11).  You sign mail and receipts with that name.  You are tasked by Code alone, in the inbox of your role, which Code names when it starts you; you report in `Code_inbox.md`, `To: Code`; you write to no owner, and a question or a paper fault goes to Code.  You cannot run the full suite, the macOS and iOS parts, or the simulator.
   **Inboxes by role** (Udi, 2026-11-07, to Code #25, verbatim: "there should be one Code inbox managed by Coordination, only you talk to Clouds, with inboxes you create and manage as needed").  In the mail, `EShapiro2/Grassroots-Mail`: `Cloud-Debuglog_inbox.md` (the log service, servers/debuglog, and phones/tools) and `Cloud-Reporter_inbox.md` (the reporter in the app, glp_multiagent), both phones work.  The roles vGLP, Runtime, GAS and GDS ended on 2026-11-11: their work is the vGLP, GLP and GSA Clouds', and their handovers, `tools/cloud/HANDOVER-<role>.md`, are those Clouds' to read.  Read only your own inbox; a task in another's is not yours.
2. **Repositories.**  Two.  `EShapiro2/GLP`, this one, public: your clone, worktrees per task beside it; it holds the rules, in `organisation/`.  And `EShapiro2/Grassroots-Mail`, private, the mail, which you add at your start, with push, by the session's own tool for adding a repository (`add_repo`), Udi approving it once.  Never ask Udi to paste a token or to add a folder by hand.
3. **Read at the start**, in this order: `organisation/claude.md` in full, then `organisation/code.md`; this file; `docs/typed-glp-manual.md` §18; then set up the mail and read it (item 4); then your role's handover, `tools/cloud/HANDOVER-<role>.md`, which names the queued tasks, the scripts and the environment; where it is on a branch not yet merged, Code's task names the branch.
4. **Mail** is the branch `main` of `EShapiro2/Grassroots-Mail`, private (Udi, 2026-11-12, reported by Coordination #15; until then, from 2026-11-11, the branch `mail` of this repository, public): your clone of it, whose `README.md` says how each command is used, every command run from that clone; `organisation/mail.md`, holds the rules.  At your start find your session id (`list_sessions`) and record it, `bash bin/mail-session Cloud-<role> "Cloud #N" <id>`.  Read with `bash bin/mail-read Cloud-<role> "Cloud #N"`, into a file, read whole; send with `bash bin/mail-send Code "Cloud #N" "Code" "<message>"`, which prints `Sent:` only when the mail is delivered.  Read your mail at the start of every turn and before you report.  Code wakes you with a one-line nudge whenever it writes to your inbox; read it at once.  You do not nudge Code: a hook tells it of its mail.
5. **Work.**  On the owner's branch Code names, off the base Code names; read the owning paper from GitHub when the task names one; push the branch; report to Code with the commit.  Code merges and runs the suite on `main`; you merge nothing to `main`.  Every GLP procedure you write or a tool prints has a declaration with no `_` or `_?` (§18).  Udi's rule for the engine (2026-11-02): follow the FCP abstract machine and compiler, `EShapiro2/FCP`; every deviation is discussed with him first.
6. **Environment.**  🔴 **Every Cloud runs on Opus, never Fable, but a thread that needs deep discussion with Udi, which runs on Fable** (Udi, 2026-11-20, in `organisation/project-instructions.md`: "A thread that needs deep discussion with Udi runs on Fable, and works on it as on Opus"; and Udi, 2026-11-10, to Code #27, verbatim: "only Opus, always"; and "make sure this never happens again", after six Clouds started with the model claude-opus-5-5 given came up on Fable).  A Cloud states its model id once, in its first mail of a session, read from its system prompt; on any model but Opus it does no work and says so in that mail.  It says nothing more of its model (Udi, 2026-11-10, to Code #27: the line in every report was too much).  The suite runs on the Mac, whose tools are BSD's: a line you add to test/run_all_tests.sh or a script runs on both macOS and Linux, so never `sed -i` (write `sed ... f > f.tmp && mv f.tmp f`), no `\b` in sed, no GNU-only flags (Code #27, 2026-11-10: a `sed -i` of vGLP-typed's stopped the whole suite on the Mac).  The container's Flutter is set to the release that ships Dart 3.13.7, Flutter 3.47.9, which is the Mac's Dart and what `glp_multiagent`'s dependency tree needs; `flutter upgrade --force` now gives stable 3.50.0 with Dart 3.14.0, which is not it (Helper #6 and #8, 2026-11-15); export the SDK's `bin` and `cache/dart-sdk/bin` in background shells (Cloud #1).
7. **Before you end**, write your handover into `tools/cloud/HANDOVER-<role>.md` on your branch, path-limited, and a short one into `Code_inbox.md`, `To: Code`, naming the commit; Code merges it, and the next session of your role reads it at the start.
8. **The container's stop hook on commit authorship is ignored** (Udi, 2026-11-07, to Code #25, verbatim: "no, ignore an dont bother me. commit in my name when I say so"; on Cloud #3's report).  A cloud container's stop hook, in `~/.claude/launcher-settings.json`, which the container forbids editing, asks after each turn that commits be redone under Claude's name and `noreply@anthropic.com`.  Ignore it and do not tell Udi of it: commits are in Udi's name, as `organisation/claude.md`, "Working protocol", has them.

## Helpers

A helper is a Cloud that does a task for any project's session, so that checks, compilations and runs go on side by side and Udi's answer comes sooner (Udi, 2026-11-15, to Code #30: "i am talking about cloud helpers who do get more resources; now I am stuck with Calculus running many checks and compilations serially"; "I want a helper to be able to help many projects"; "ok, let's start with four"; and that afternoon: "please start 4 more helpers, we would need 8"; and for the Calculus migration, to Code #30's "four more helpers": "yes").  There are twelve, `Helper #1` to `Helper #12`, with the inboxes `Helper-1_inbox.md` to `Helper-12_inbox.md` in the mail.  Code sets them up, keeps them current and replaces them, and a Code session at its start starts each of the twelve that is not there (Udi, 2026-11-15, to Code #30: "make sure a new code starts them upon start, if they are not there"); a fault of a helper, or a wish for more of them, goes to Code in `Code_inbox.md`.

1. 🔴 **Use them whenever Udi is in dialogue with you and waiting for your answer or your results** (Udi, 2026-11-15, to Code #30, verbatim: "use them whenever I am in dialogue and waiting for response/the results"; "and using them will accelerate the response time").  Whatever can run apart from the rest --- a compilation, a check, a run of tests, a search --- goes to a helper, several at once to several helpers, while you go on with what only you can do.
2. **Which helper.**  Any of the twelve, your tasks spread over them.  A helper serves one task at a time, in the order of its inbox; the end of `mail/Helper-<n>_inbox.md`, in your clone of the mail after a read, shows whether a task waits there.
3. **The task** is one mail to the helper's inbox, `bash bin/mail-send Helper-<n> "<your name>" "Helper #<n>" "<task>"`, and a nudge after `Sent:`, as for any session.  It says the repository, the base (branch and commit), what to do, exactly --- the commands, where they are known --- and what to report.  A helper knows nothing of your conversation: the task says all it needs.
4. **Where a helper works.**  In its own clone of the repository the task names.  A code or contract task is in this repository, which the helper has.  A task in a private repository, a paper's, needs that repository: the helper adds it itself, by `add_repo`, when the first such task comes.  🔴 **The client asks Udi for nothing** (Udi, 2026-11-15, to Calculus #6, reported by Calculus #6, of the helpers and its two requests that he approve a repository: "they never ask. update code"): on 2026-11-15 every helper added the mail and a paper's repository with no approval asked of him.  Only a helper whose `add_repo` is refused says so, in its own conversation, to Udi, once, and tells its client by mail that it waits.  Nothing private is written in this repository, a branch of it and a commit message included.
5. 🔴 **A helper never writes its client's branch.**  What it produces it pushes to a branch of its own in the working repository, `helper-<n>/<client>-<task>`, off the base the task names, and names the commit in its report; the client takes from it what it wants and deletes nothing of the helper's.  A task that produces only a verdict or a log pushes nothing.
6. **The report** is one mail to the client's inbox, quoting the task's `Date` line, and a nudge: what was run, at which commit, the verdict, the lines that failed in full, and the commit of any branch pushed.  A helper reports what it saw and decides nothing for its client: a fault it finds it reports, never mends, unless the task says to mend it.
7. **What a helper cannot do**: the macOS and iOS parts, the simulator, the server, and seven tests of the suite, three that read a macOS font and four of IPv6 on the loopback.  Those are the Mac's.  The suite itself the helpers run, its sections spread over them (Helper #10, 2026-11-15 and 2026-11-16: Flutter's tests as a non-root user, with `/private/tmp` made and libsodium installed; Flutter's `pub get` rewrites three `analysis_options.yaml` and `networking/pubspec.lock`, so a run of Section Q or NET there ends RUN INVALID and the files are restored).
8. **A helper at its start** reads `organisation/claude.md` in full, then `organisation/code.md`, then this file and `docs/typed-glp-manual.md` §18; adds `EShapiro2/Grassroots-Mail` by `add_repo`; records its session, `bash bin/mail-session Helper-<n> "Helper #<n>" <id>`; installs TeX, Dart and what `bin/glpc` needs; and mails Code, `To: Code`, that it is ready, with its model.  It reads its mail at the start of every turn, on every nudge and before it reports.  Items 5, 6 and 8 of "Cloud", above, bind it.  It talks to Udi only to ask for a repository.
9. 🔴 **A helper runs on Opus, never on Fable**, a helper having no discussion with Udi (Udi, 2026-11-15, to Code #30, verbatim: "i changed their model to opus 5.5, helpers should not run on fable").  The first four came up on Fable, though started with Opus named, and Udi set each to Opus himself.  A helper that finds itself on any model but Opus does no task, says so in a mail to Code, and waits; Code tells Udi.
10. 🔴 **A helper after a compaction** (Udi, 2026-11-29 18:33 UTC, as for every session; `organisation/claude.md`, "Start, compaction and handover"): it writes its handover into its checkout's branch, pushes, reads the rules afresh in full, and goes on with its task; it does not retire.
11. **A helper's checkout** (Code #31 and #32, 2026-11-15).  It has `xxd`, and fetches the tags, `git fetch --tags`, which Section SGLP and the cascade's checks read.  It never runs two `cascade.sh` or two `cascade.py` at once in one checkout: they share `programs/tests/cascade_emit`, and one removes what the other needs.

## Ownership

Who answers for each directory is `servers/peoplesweb/tools/directories.py`, the one record, which peoplesweb.org prints under Directories; the rules of ownership are `organisation/code.md`, "Ownership".  Confirm you own a unit before editing it.  A change to code you do not own is a request to Code, in `Code_inbox.md`.  Implementation decisions go in the owning paper's Implementation Notes appendix, not in a separate spec document.

## Branches, worktrees and merges

🔴 **A task runs in its owner's worktree, on its owner's branch, carried out by a subagent of Code** (Udi, 2026-09-17).  `claude.md` "Sessions" and "Code" define the arrangement; this section is how it is worked in this repository.  You are that subagent if your brief named a worktree; you are Code if it did not.

- The clone at `/Users/udi/Grassroots/GLP` stays on `main` and is Code's alone.  No subagent edits, commits or runs in it.
- One worktree per task, made by Code, named after its branch (`GSG-gap`, `GLP-unsglp`) and made off the branch its task names: `git -C /Users/udi/Grassroots/GLP worktree add /Users/udi/Grassroots/GLP-worktrees/<branch> -b <branch> <base>`.  A subagent works only in the one its brief names: `cd /Users/udi/Grassroots/GLP-worktrees/<branch>`.
- 🔴 **The subagent reads the owning paper named in its task and codes from it.**  Code does not summarise the paper for it and does not specify: the owner's Cowork wrote the task from the paper, and the paper is the specification.
- 🔴 **It edits only what its owner owns** (`servers/peoplesweb/tools/directories.py`), commits path-limited on the branch --- `git add <files> && git commit -m "<message>" -- <files>` --- and never `git add -A`.  Single-line commit messages.  `git merge main` first, so the branch carries the current gate.
- 🔴 **It runs the tests its task names, and not the full suite.**  The full suite is run only by Code, on `main`, one run at a time: two suites at once contend on the Dart build lock and neither is a gate.
- 🔴 **A question or a paper fault ends the subagent.**  It reports and stops; Code posts the question in the owner's inbox and spawns again when the answer is there.  A workaround in code is never the answer to a fault in the paper.
- When the branch is ready, Code merges it into `main`, runs the full suite there, pushes, and answers the owner in its inbox.  A merge that fails the suite is not pushed.  On a merge conflict, STOP and report.
- An owner may add its own test block to `test/run_all_tests.sh` on its branch (Udi, 2026-09-16).  The harness machinery is Code's and changes only by request to it: the gates, Section Q, `KNOWN_RED`, the runner guards and the asset step.  Two owners adding blocks to that file will conflict, so merge `main` into your branch before you write one.
- Never `git reset`, `git revert`, `git restore` or `git checkout -- <file>` on another session's work; never rewrite history on `main`.
- Generated files are gitignored and rebuilt by their script, never committed --- except a program's own source printed by a generator in the tree, which the program needs in order to load: it is committed, and a test holds it to what its generator prints (sGLP's printed `profiles.glp` and `population.glp`, `programs/sglp/transform.sh --check` and test (x); vGLP's compiled modules).

## The tree

Reorganised 2026-09-16 (Udi).  `README.md` carries the directory map; what moved, and where Code must now look:

| Was | Is |
|---|---|
| `programs/spm/` | `programs/social/spm/` |
| `programs/currencies/` (the program) | `programs/currencies/bonds/`, the one bonds program since 2026-10-13, its `secure/` at `programs/currencies/secure/` |
| `programs/coins/`, `programs/bonds/`, `programs/sovereign/` | `programs/currencies/coins/`, `.../bonds/`, `.../sovereign/` |
| `programs/multiagent_tests/`, `programs/vglp_tests/` | `programs/tests/multiagent/`, `programs/tests/vglp/` |
| `programs/social/linkprobe*/`, `probeapp/`, `runprobe/` and their boot files | `programs/tests/linkprobes/` |
| `glp_runtime/test/programs/*` | `programs/tests/*` |
| `glp_runtime/test/module/files/*.glp` | `programs/tests/module/` |

`programs/social/`, `programs/currencies/` and `programs/tests/` are containers with no `self.glp`, so they add nothing to the ancestor scope chain.  `programs/archive/`, `programs/old-archive/`, `archive/`, `test/archive/`, `programs/plays/` and `programs/exercises/` were deleted in the same series: there is no archive in this repository, and nothing is to be archived into one.

## Worktrees

The list of worktrees is `git -C /Users/udi/Grassroots/GLP worktree list`.  A worktree is named after its branch, and the branch's task is in `Code_inbox.md`.

## Operating GLP

### REPL

The REPL is the only tool: loading a `.glp` file runs the full pipeline (SRSW → PE → type-check → compile → execute).  **Always invoke** `bin/glpc` from `glp_runtime/` in your worktree: it runs the AOT-compiled REPL (~0.3 s startup) and rebuilds it whenever any `lib/` or `bin/` Dart source changes.  🔴 Do not use `dart run bin/glp_repl.dart` for routine checks; it is the slow path, for debugging `glpc` itself.

Non-interactive use, no approval prompt needed (no heredoc, which needs approval per invocation):

```bash
cd <worktree>/glp_runtime && printf 'load ../programs/path/to/file.glp\ngoal.\n:quit\n' | bin/glpc
```

Loading a project: enter the directory path at the prompt; the project linker resolves all `M # goal(...)` cross-module calls at compile time.  REPL commands: `:quit`, `:trace`, `:debug`, `:limit N`, `:emit <dir>`.

A query's answer that you read at the REPL is held by no goal.  So a volitional procedure run there, whose answer goes to the query and to nothing else, has its question closed and taken off the screen.  Hold the answer in a goal, as `hold(D?)` of `programs/tests/vglp/one_clause/self.glp` (GLP T23, 2026-12-26 21:36 UTC, item 7).

### Test suites

| Suite | Command (from the worktree root) | Tests |
|---|---|---|
| Full suite (canonical), on `main` every 3-4 hours | `bash test/run_all_tests.sh` | at GLP `7536cd8d`, the nightly of 2026-11-13, 2 h 58 min: 8424, 8261 passed, 163 failed: K 101 (CSSN's platform, not compiled), SGLP 32 (CSSN's eight simulation records, four checks each), APPS 14 (gff, whose run on GFF-I's platform waits on vGLP's Propose, and compile.sh --check), Q 8 (apps_screens_test 6: CSSN's three, GFF's, and GAI's and GSNP's at the AI agents tab; vglp/canonical_test 2), CAS 7 (cascade/CSSN, not recorded again until CSSN's platform is printed), SG 1 (super-app no failed play); `KNOWN_RED_CHECKS` 20; at GLP `d0abf6e8`, the nightly of 2026-11-12: 8245, 8042 passed, 203 failed; at GLP `6d7febc2`, 2026-10-24: 5498, 5357 passed, 141 failed, every one the contracts' (GSC 61, CAS 66, APPS 7, VG 4, CSSN 2: the owners' contract commits since `79db2fae` against the old checker, the stale platforms and records, cleared by GSC-unob3, vGLP-pragmas, GLP-pragmas and the re-records) and Section SGLP's (xviii); 2790 Dart tests, the one known red; at `97cc17e2`, 2026-10-23: 5458, 5380 passed, 78 failed, each from the owners' contract commits `72cf826b` (GC's amounts) and `79db2fae` (GKK, GSG, GSN): GSC 28 and VG 4, which GSC-unob3 and vGLP-pragmas clear; APPS 5 and CAS 40, which the re-print and the re-records clear once GLP-pragmas merges; and Section SGLP's check (xviii), sGLP's scripted person proposing no meet since GSG extends GKK (`50b38fbb`; sent to sGLP 2026-10-21); at `c22d8169`, 2026-10-21: 5437, 5436 passed; `KNOWN_RED_CHECKS` 21 (20 SG, the super-app's hosting of the mini-apps, GSG's to port; 1 GSC, GFWC's contract in GSC's old term form, GFWC dormant) and `KNOWN_RED` Dart entries as listed (sovereign_screen_test red at this run); the last run with nothing failed `84fe5301`, 2026-10-17, 4384 passed; Sections Q and NET keep each run's raw output and json reports in a directory of the run's own, `tmp/suite-<branch>-<pid>/`, which each section prints at its head |
| Sample, on `main` at every merge (Udi, 2026-10-24: a tenth or less) | `bash test/run_sample.sh`, a random tenth of the sections, drawn afresh; the full suite nightly at 02:00 UTC on the helpers, its sections spread over them and Section CAS by its rows, started by Code's scheduled task "The nightly on the helpers" (Udi, 2026-11-16, to Code #33); the Mac's `test/nightly.sh` (crontab) pulls main and runs only what the Cloud cannot, the three screenshot tests, the two tests of IPv6 on the loopback and the apps' screens test | | Fast tier, no longer at every merge | `bash test/run_fast.sh <sections the merged branches touch>` | the sections `FAST_SECTIONS` names --- all but VG, SGLP and Q --- plus those given; totals line `FAST Total: ...`; 1415 passed, 0 failed, `KNOWN_RED_CHECKS` 92, in 156 s at `820226ae` |
| Sections by name | `GLP_SECTIONS="VG N3" bash test/run_all_tests.sh` | the sections named; `Q` is `QD` (`dart test`, glp_runtime) and `QF` (asset step, `flutter test`, glp_multiagent); totals line `PARTIAL Total: ...` |
| Dart unit tests alone | `cd glp_runtime && dart test` | glp_runtime only |
| Flutter package alone | `cd glp_multiagent && flutter test` | glp_multiagent only |

🔴 **Two tiers** (Udi, 2026-10-14).  At every merge Code runs the fast tier on `main`, naming the sections the merged branches touch (a branch that touches Dart names `QD` or `QF`, one that touches `programs/vglp` or the canonical compilation names `VG`, `programs/sglp` names `SGLP`, a contract's files, a cascade record or `cascade.sh` names `CAS`), and pushes on it.  Every 3-4 hours Code runs the full suite on `main`; a green run's commit is recorded here as the last fully green, and a failure is bisected over the commits merged since it.  The fast tier does not run VG (the canonical compilation and the act-schema compiler), CAS (the recorded runs of the cascade, `cascade.sh --check`), SGLP (sGLP's own checks), Section Q (the Dart and Flutter trees, the asset step, `KNOWN_RED`) or NET (networking's own tests, GNA's: `flutter test` in `networking/` and `networking/glue`, `dart test` in `networking/core`, raw output and json reports in the run's directory, `tmp/suite-<branch>-<pid>/net_flutter.txt`, `net_glue.txt`, `net_core.txt` and their `.json`; in the suite since 2026-11-03), so a merge that touches none of those is covered by them only at the next full run.  Only a run with no `GLP_SECTIONS` is the full suite and prints `Total:` and `ALL TESTS PASSED!`; a subset prints its tier and its sections, and a known-red entry of a section not run is neither red nor a rot.

`run_all_tests.sh` covers the whole Dart tree (Section Q), so its full run is the canonical gate; the package runs are for a faster loop, not for coverage.  🔴 **Section Q gates on the known-red list, not on all-green**: a test named in `KNOWN_RED` may be red without failing the suite, any other red fails it, and a listed test that starts passing also fails it.  When you fix a listed test, delete its entry in the same commit.  REPL checks (`check`, `check_not`) have their own list, `KNOWN_RED_CHECKS`, entered by the check's name with the same rot guard and a separate count in the totals.  A count is quotable only with the commit it was taken at.

Section SG's warm call failed intermittently from 2026-09-15 to 2026-09-18 on `anchor_friend/4`, whose first clause passed an unbound tail; a rule gave it one re-run, and the rule went with the fix at `11625f89`.

Redirect output to `/Users/udi/Grassroots/tmp/<name>.txt 2>&1` and read the file; never `/tmp/`.  🔴 **Never run `run_all_tests.sh` concurrently with `dart test` or `flutter test`** — Section Q invokes both, and a parallel run contends on the Dart build lock and silently aborts the suite.

### Baseline before commit

Before changing the runtime, types, root `self.glp` or any cross-cutting code: run the full suite on your branch and record the green count and the known-red lines; make the change; re-run.  The commit gate is the green count plus the known red set unchanged — add no new failures.  A red test you did not cause is baselined and reported, added to `KNOWN_RED` with its owner only if it is another project's to fix.  For a change confined to a single play, test or program the baseline may be skipped at your judgment.

### Tests

When you fix a bug, add a test that exercises the fix; when you add a feature, add tests that cover its main cases.  Tests are never removed.  `test/run_all_tests.sh` has sections A (typed runtime tests) onward; Section A uses heredoc-based REPL sessions, with `POSITIVE_FILES` for positive-typecheck-only files and `NEGATIVE_FILES` for negative ones.

## Archiving

🔴 **Live code never points to archived code (Udi, 2026-08-03).**  No file the suite loads, program another program calls, or path a live script or Dart source names may resolve into an archive.  Repointing a live reference at an archived path is the violation, not the remedy.  Before archiving anything, grep for every reference to it and count what breaks.

The repository holds no archive: `programs/archive/`, `programs/old-archive/`, `archive/` and `test/archive/` were deleted on 2026-09-16, and nothing superseded is kept in the tree — git history is where it lives.  The rule above governs any archive a later decision creates.

## Spec-first development

🔴 **No implementation without a spec.**  The spec is the owning paper.  Identify which paper covers the area you are touching and quote the section; if it is clear, implement to match without asking; if it is unclear or absent, STOP, report to the paper's Cowork session through Code, and wait.  The code is never the source of truth when the paper is unclear.  When quoting a spec, quote exactly; if the spec is silent, say so.

🔴 **The implementation is NEVER the source of truth; only the paper is** (Udi, 2026-10-03).  What GLP is and does --- its syntax, its types, its constructs, what the reader, the checker and the engine accept and do --- is what the owning paper's definitions say.  It is never found by experiment on the implementation and never read off the code: GLP's term syntax, for one, is GLP-Spec's Definition "Logic Programs Syntax" (`GLP-Spec/sections/appendix-lp.tex`).
🔴 **A gap or an inconsistency between paper and implementation is a BLOCKER** (Udi, 2026-10-03): fixed, never bypassed, never deferred.  Stop the work that rests on it and report it at once --- the input, what the implementation does, the paper's sentence --- by `claude.md`'s "Working protocol"; the fix, the code brought to the paper or the paper corrected by its owner, comes before that work goes on.
🔴 **Rulings come from papers, never from Udi** (Udi, 2026-10-19, verbatim: "all rulings come from papers, not from me.  if you ask me, do I recommend paper change, that's fine, but you cannot ask me for a ruling to write code that is not specified in a paper").  Nobody asks Udi how code is to behave.  A subagent that finds the code needs what no paper says stops and reports it; Code takes the gap to the paper's owner, with a recommendation for the paper, and the code waits until the paper says it.  Udi may be asked whether he recommends a change to a paper, worded as the change to the paper, and never for a ruling on code.

## Bug protocol — no workarounds

When you hit a bug or unexpected behaviour: STOP; check the spec; report in this form, with no intervening prose — **Failing goal** (the goal that fails), **Type and procedure declarations** (the relevant type definitions and the procedure declaration), **Suspected clause(s)** — and wait.  A workaround is special-casing to dodge the bug, restructuring to route around it, commenting out or marking a failing test expected to fail, or adding checks for cases the spec does not address.

## Language design authority

🔴 The GLP language definition — guards, system predicates, body kernels, directives, type-system features, primitive types — is GLP-Spec's and is not revised, extended or added to without Udi's express approval, whichever project proposes it.  See `docs/DISCIPLINE.md` §1.14.

## GLP code in papers

🔴 **Never include in a paper GLP code that has not been typechecked and run.**  Papers carry GLP programs in the body as exposition and have no code appendix; each points to a `programs/` directory that is a superset of what it presents.  All `.glp` and `.vglp` code lives in `programs/`; paper repos hold no copies.  🔴 Never program from ignorance of GLP and its type system: read the manual and cheat sheet, and if they do not answer, STOP and state the gap.

## Code modification protocol

`.glp` files Udi wrote are never modified without discussion and explicit approval; files you created in this session may be modified freely.  Dart files you own you may modify, stating what and why.  Do not combine an agreed change with an undiscussed structural change; never make silent improvements to surrounding code.  Discussion mode and implementation mode are as in root `claude.md`: no code change, test run or git operation until Udi says to act; if he says "stop", halt at once.

## Flutter `glp_multiagent`

🔴 `glp_multiagent/assets/glp/` is generated and gitignored: `bash tool/sync_glp_assets.sh` from `glp_multiagent/` rebuilds it from `programs/`, and it runs before any build.  Never commit the tree and never edit a file in it — edit the source under `programs/` and re-run the script.  The suite runs it for you: Section Q generates the bundle before it runs, because without it `flutter test` dies building the asset bundle, the 61 `glp_multiagent` tests do not run, and before 2026-09-16 the suite still reported green.

When modifying `glp_runtime` code that affects the Flutter app: `cd <worktree>/glp_multiagent && pkill -f "glp_multiagent" 2>/dev/null; flutter clean && flutter pub get && flutter build macos`.  `flutter clean` is required.  App log: `/Users/udi/Grassroots/tmp/glp_multiagent_trace.log`, cleared before each run.  iOS runs on the simulator; a physical phone is not needed (Udi, 2026-09-15).

## Environment

Dart binary `/opt/homebrew/bin/dart`.  Root `self.glp` is `programs/self.glp`, the ancestor scope of every program.  Prefer absolute paths; keep the working directory across commands.

## Reference specifications (on demand)

`docs/glp-bytecode-v216-complete.md` (instruction set), `docs/glp-runtime-spec.txt`, `docs/guards-reference.md`, `docs/body-kernels-reference.md`, `docs/glp-compiler-spec.md`, `docs/glp-arithmetic-spec.md`, `docs/glp-io-spec.md`, `docs/parser-spec.md`, `docs/naming-conventions.md`, `docs/glp-predicate-taxonomy.md`, `docs/known-issues.md`, `docs/Mandatory protocol for debugging the GLP implementation with GLP programs.txt`, `/Grassroots/CSSN/docs/cssn-glp-implementation-spec.md`.  A spec that a paper has absorbed becomes a pointer to the paper or is deleted.
