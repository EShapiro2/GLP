# Instructions for Claude Code (GLP)

Read `organisation/claude.md` first; every rule there applies, with its rules on a thread's name, its start, its compaction and its handover.  This file has what everyone who writes code in this repository needs: every GLP and Dart rule.

## Read at the start, and nothing more

A thread that writes code reads, in this order:

1. `organisation/claude.md` in full, then `organisation/code.md`.
2. Its project's entry in `organisation/projects.md`, the record it names, and its latest handover.  Code's record is this file and `CLAUDE.md` of EShapiro2/Integration.
3. This file.
4. `docs/typed-glp-manual.md` §18, the typing discipline: no new GLP code untyped or with open types, hand-written or printed (Udi, 2026-10-24; `organisation/code.md`, "Programs").  Every GLP procedure that a person or a tool writes has a declaration with no `_` or `_?`; section TY of the suite fails otherwise.
5. Its mail, from its last receipt (`organisation/mail.md`).

On demand, named by the task: `docs/DISCIPLINE.md` (development discipline), `docs/typed-glp-manual.md` (typed GLP), `docs/glp-cheat-sheet.md` ("GLP is NOT Prolog"), `servers/peoplesweb/tools/directories.py` (who answers for each directory), the reference specifications listed at the end.

## A thread's container

Each thread runs in a cloud container, with its own clone of this repository, and has no access to Udi's Mac.

1. **The model.**  Threads run on Opus 5.6 (`organisation/sessions.md`).
2. **Commits are in Udi's name.**  The container's stop hook asks after a turn that commits be redone under Claude's name.  Ignore it, and do not tell Udi of it (Udi, 2026-11-07, to Code #25: "no, ignore an dont bother me. commit in my name when I say so").
3. **The tools.**  Dart 3.13.7, with Flutter 3.47.9 for `glp_multiagent` and `networking`; `flutter upgrade` gives a later Dart, which is not it.  `xxd`, libsodium, and the tags, `git fetch --tags`, which Section SGLP and the cascade's checks read.  Flutter's tests run as a user that is not root, with `/private/tmp` made.
4. **What `flutter pub get` rewrites**, three `analysis_options.yaml` and `networking/pubspec.lock`, is restored and never committed.
5. **What a container cannot run**: the macOS and iOS parts, the simulator, the live servers, the three tests that read a macOS font, and the four tests that need IPv6.
6. **Both systems.**  A line added to `test/run_all_tests.sh` or a script runs on macOS and on Linux: never `sed -i` (write `sed ... f > f.tmp && mv f.tmp f`), no `\b` in sed, no GNU-only flags.
7. **One at a time in a checkout.**  Never two `cascade.sh` or two `cascade.py` at once: they share `programs/tests/cascade_emit`.  Never change a checkout while its suite runs.
8. **This repository is public.**  Nothing private is written in it, a branch and a commit message included.

## Ownership

Who answers for each directory is `servers/peoplesweb/tools/directories.py`, the one record, which peoplesweb.org prints under Directories; the rules of ownership are `organisation/code.md`, "Ownership".  Confirm you own a unit before editing it.  A change to code you do not own is a request to Code, in `Code_inbox.md`.  Implementation decisions go in the owning paper's Implementation Notes appendix, not in a separate spec document.

## Branches, worktrees and merges

- Each thread works on its own branch, off `main` or off the branch its task names, and pushes it.  Its worktrees are in its own container.
- 🔴 **Only Code merges to `main`.**  An owner mails Code the commit to merge, with the tests it ran.  Code merges it, runs the tests, pushes, and answers the owner by mail.  A merge that fails the tests is not pushed, and the owner is told what failed.
- 🔴 **A thread edits only what its project owns** (`servers/peoplesweb/tools/directories.py`), and commits path-limited: `git add <files> && git commit -m "<message>" -- <files>`, never `git add -A`.  Commit messages have one line.
- 🔴 **It codes from the owning paper**, which is the specification.
- 🔴 **It runs the tests its change reaches.**  The full suite is Code's, on `main`, one run at a time in a checkout.
- 🔴 **A paper fault stops the coding that rests on it.**  The thread reports it to the paper's owner.  A workaround in code is never the answer to a fault in the paper.
- An owner may add its own test block to `test/run_all_tests.sh` on its branch (Udi, 2026-09-16).  The harness machinery is Code's and changes only by request to it: the gates, Section Q, `KNOWN_RED`, the runner guards and the asset step.  Merge `main` into your branch before you write a block.
- Never `git reset`, `git revert`, `git restore` or `git checkout -- <file>` on another session's work; never rewrite history on `main`.  On a conflict, STOP and report.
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
| Full suite (canonical), by Code, once a day, on one commit of `main`, after the day's last merge | `bash test/run_all_tests.sh`, or its sections spread over several checkouts of that commit | all; its last count, with its commit, is in Code's handover; Sections Q and NET keep each run's raw output and json reports in a directory of the run's own, `tmp/suite-<branch>-<pid>/`, which each section prints at its head |
| Sample, on `main` at every merge (Udi, 2026-10-24: a tenth or less) | `bash test/run_sample.sh` | a random tenth of the sections, drawn afresh |
| Fast tier, no longer at every merge | `bash test/run_fast.sh <sections the merged branches touch>` | the sections `FAST_SECTIONS` names --- all but VG, SGLP and Q --- plus those given; totals line `FAST Total: ...` |
| `bash test/nightly.sh`, written for the crontab of Udi's Mac | | the three screenshot tests, the two tests of IPv6 on the loopback and the apps' screens test, which a container cannot run |
| Sections by name | `GLP_SECTIONS="VG N3" bash test/run_all_tests.sh` | the sections named; `Q` is `QD` (`dart test`, glp_runtime) and `QF` (asset step, `flutter test`, glp_multiagent); totals line `PARTIAL Total: ...` |
| Dart unit tests alone | `cd glp_runtime && dart test` | glp_runtime only |
| Flutter package alone | `cd glp_multiagent && flutter test` | glp_multiagent only |

🔴 **Two tiers** (Udi, 2026-10-14; the sample in place of the fast tier, Udi, 2026-10-24).  At every merge Code runs the sample, and the sections that the merged branches touch (a branch that touches Dart names `QD` or `QF`, one that touches `programs/vglp` or the canonical compilation names `VG`, `programs/sglp` names `SGLP`, a contract's files, a cascade record or `cascade.sh` names `CAS`), and pushes on it.  Once a day Code runs the full suite on `main`, and a failure is bisected over the commits merged since the last full run.  The fast tier does not run VG (the canonical compilation and the act-schema compiler), CAS (the recorded runs of the cascade, `cascade.sh --check`), SGLP (sGLP's own checks), Section Q (the Dart and Flutter trees, the asset step, `KNOWN_RED`) or NET (networking's own tests, GNA's: `flutter test` in `networking/` and `networking/glue`, `dart test` in `networking/core`, raw output and json reports in the run's directory, `tmp/suite-<branch>-<pid>/net_flutter.txt`, `net_glue.txt`, `net_core.txt` and their `.json`; in the suite since 2026-11-03), so a merge that touches none of those is covered by them only at the next full run.  Only a run with no `GLP_SECTIONS` is the full suite and prints `Total:` and `ALL TESTS PASSED!`; a subset prints its tier and its sections, and a known-red entry of a section not run is neither red nor a rot.

`run_all_tests.sh` covers the whole Dart tree (Section Q), so its full run is the canonical gate; the package runs are for a faster loop, not for coverage.  🔴 **Section Q gates on the known-red list, not on all-green**: a test named in `KNOWN_RED` may be red without failing the suite, any other red fails it, and a listed test that starts passing also fails it.  When you fix a listed test, delete its entry in the same commit.  REPL checks (`check`, `check_not`) have their own list, `KNOWN_RED_CHECKS`, entered by the check's name with the same rot guard and a separate count in the totals.  A count is quotable only with the commit it was taken at.

Section SG's warm call failed intermittently from 2026-09-15 to 2026-09-18 on `anchor_friend/4`, whose first clause passed an unbound tail; a rule gave it one re-run, and the rule went with the fix at `11625f89`.

Redirect the output to a file, and read the file.  🔴 **Never run `run_all_tests.sh` concurrently with `dart test` or `flutter test`** — Section Q invokes both, and a parallel run contends on the Dart build lock and silently aborts the suite.

### Baseline before commit

Before changing the runtime, types, root `self.glp` or any cross-cutting code: run the full suite on your branch and record the green count and the known-red lines; make the change; re-run.  The commit gate is the green count plus the known red set unchanged — add no new failures.  A red test you did not cause is baselined and reported, added to `KNOWN_RED` with its owner only if it is another project's to fix.  For a change confined to a single play, test or program the baseline may be skipped at your judgment.

### Tests

When you fix a bug, add a test that exercises the fix; when you add a feature, add tests that cover its main cases.  Tests are never removed.  `test/run_all_tests.sh` has sections A (typed runtime tests) onward; Section A uses heredoc-based REPL sessions, with `POSITIVE_FILES` for positive-typecheck-only files and `NEGATIVE_FILES` for negative ones.

## Archiving

🔴 **Live code never points to archived code (Udi, 2026-08-03).**  No file the suite loads, program another program calls, or path a live script or Dart source names may resolve into an archive.  Repointing a live reference at an archived path is the violation, not the remedy.  Before archiving anything, grep for every reference to it and count what breaks.

The repository holds no archive: `programs/archive/`, `programs/old-archive/`, `archive/` and `test/archive/` were deleted on 2026-09-16, and nothing superseded is kept in the tree — git history is where it lives.  The rule above governs any archive a later decision creates.

## Spec-first development

🔴 **No implementation without a spec.**  The spec is the owning paper.  Identify which paper covers the area you are touching and quote the section; if it is clear, implement to match without asking; if it is unclear or absent, STOP, report to the paper's owner, through the coordinator, and wait.  The code is never the source of truth when the paper is unclear.  When quoting a spec, quote exactly; if the spec is silent, say so.

🔴 **The implementation is NEVER the source of truth; only the paper is** (Udi, 2026-10-03).  What GLP is and does --- its syntax, its types, its constructs, what the reader, the checker and the engine accept and do --- is what the owning paper's definitions say.  It is never found by experiment on the implementation and never read off the code: GLP's term syntax, for one, is GLP-Spec's Definition "Logic Programs Syntax" (repo EShapiro2/GLP-ICLP-2026).
🔴 **The engine follows FCP** (Udi's rule for the engine, 2026-11-02): follow the FCP abstract machine and compiler, `EShapiro2/FCP`; every deviation is discussed with him first.
🔴 **A gap or an inconsistency between paper and implementation is a BLOCKER** (Udi, 2026-10-03): fixed, never bypassed, never deferred.  Stop the work that rests on it and report it at once --- the input, what the implementation does, the paper's sentence --- by `claude.md`'s "Working protocol"; the fix, the code brought to the paper or the paper corrected by its owner, comes before that work goes on.
🔴 **Rulings come from papers, never from Udi** (Udi, 2026-10-19, verbatim: "all rulings come from papers, not from me.  if you ask me, do I recommend paper change, that's fine, but you cannot ask me for a ruling to write code that is not specified in a paper").  Nobody asks Udi how code is to behave.  A thread that finds that the code needs what no paper says takes the gap to the paper's owner, with a recommendation for the paper, and the code waits until the paper says it.  Udi may be asked whether he recommends a change to a paper, worded as the change to the paper, and never for a ruling on code.

## Bug protocol — no workarounds

When you hit a bug or unexpected behaviour: STOP; check the spec; report in this form, with no intervening prose — **Failing goal** (the goal that fails), **Type and procedure declarations** (the relevant type definitions and the procedure declaration), **Suspected clause(s)** — and wait.  A workaround is special-casing to dodge the bug, restructuring to route around it, commenting out or marking a failing test expected to fail, or adding checks for cases the spec does not address.

## Language design authority

🔴 The GLP language definition — guards, system predicates, body kernels, directives, type-system features, primitive types — is GLP-Spec's and is not revised, extended or added to without Udi's express approval, whichever project proposes it.  See `docs/DISCIPLINE.md` §1.14.

## GLP code in papers

🔴 **Never include in a paper GLP code that has not been typechecked and run.**  Papers carry GLP programs in the body as exposition and have no code appendix; each points to a `programs/` directory that is a superset of what it presents.  All `.glp` and `.vglp` code lives in `programs/`; paper repos hold no copies.  🔴 Never program from ignorance of GLP and its type system: read the manual and cheat sheet, and if they do not answer, STOP and state the gap.

## Code modification protocol

`.glp` files Udi wrote are never modified without discussion and explicit approval; files you created in this session may be modified freely.  Dart files you own you may modify, stating what and why.  Do not combine an agreed change with an undiscussed structural change; never make silent improvements to surrounding code.  Discussion mode is as in `organisation/udi.md`: no code change, test run or git operation until Udi says to act; if he says "stop", halt at once.

## Flutter `glp_multiagent`

🔴 `glp_multiagent/assets/glp/` is generated and gitignored: `bash tool/sync_glp_assets.sh` from `glp_multiagent/` rebuilds it from `programs/`, and it runs before any build.  Never commit the tree and never edit a file in it — edit the source under `programs/` and re-run the script.  The suite runs it for you: Section Q generates the bundle before it runs, because without it `flutter test` dies building the asset bundle, the 61 `glp_multiagent` tests do not run, and before 2026-09-16 the suite still reported green.

When modifying `glp_runtime` code that affects the Flutter app: on the Mac, `cd <worktree>/glp_multiagent && pkill -f "glp_multiagent" 2>/dev/null; flutter clean && flutter pub get && flutter build macos`.  `flutter clean` is required.  App log: `/Users/udi/Grassroots/tmp/glp_multiagent_trace.log`, cleared before each run.  iOS runs on the simulator; a physical phone is not needed (Udi, 2026-09-15).

## Environment

Dart on the Mac is `/opt/homebrew/bin/dart`.  Root `self.glp` is `programs/self.glp`, the ancestor scope of every program.  Prefer absolute paths; keep the working directory across commands.

## Reference specifications (on demand)

`docs/glp-bytecode-v216-complete.md` (instruction set), `docs/glp-runtime-spec.txt`, `docs/guards-reference.md`, `docs/body-kernels-reference.md`, `docs/glp-compiler-spec.md`, `docs/glp-arithmetic-spec.md`, `docs/glp-io-spec.md`, `docs/parser-spec.md`, `docs/naming-conventions.md`, `docs/glp-predicate-taxonomy.md`, `docs/known-issues.md`, `docs/Mandatory protocol for debugging the GLP implementation with GLP programs.txt`, `docs/cssn-glp-implementation-spec.md` of the CSSN paper's repo, EShapiro2/SGLP.  A spec that a paper has absorbed becomes a pointer to the paper or is deleted.
