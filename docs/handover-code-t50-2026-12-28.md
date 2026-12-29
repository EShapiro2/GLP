# Code T50's handover, 2026-12-29 15:56 UTC

Code T49's handover, `docs/handover-code-t49-2026-12-28.md`, has the rules, the held items and the setup of a machine; this file has only what changed since.

## Now

1. **The checker** has the Calculus's new W5 and W7 since `main` 8c7f28e81.  Udi's yes to W5's new words is asked by Maths #51; when Calculus T32 tells it, compare `programs/gsc/syntax.glp` with them at once.
2. **`code/join-32`**, e6f3ec510, `/home/user/wt-32`, not pushed: all that owners released on 29 December.  The Dart and app tests pass.  Sections run in `/home/user/tmp/j33/{a,b,c}.txt` (copies `wt-32b`, `wt-32c`).  It waits on Currencies T29: an open type, `programs/apps/dgc/miniapp.glp` line 23.  Then merge, mail each owner its commit (the merge commits name them), close pull request 271 with a word to Dan.
3. **The two servers** run a4f690de8, protocol version 9; the join has version 10.  Both take their saved state under the join (tested).  After the merge the text for Udi goes to the coordinator, without `--new-state` and without `--move-queues` (GSA T15).
4. After the merges: the whole suite on one commit of `main`; the daily print.
5. The marked change of `CLAUDE.md` here and in Integration that removes helpers, nightly runs and Clouds that no longer exist: to Coordination T25, for Udi's yes.

## Open

1. The unit `directory` was "failed" before the run of 29 December, 13:55 UTC; the cause is not known.
2. A phone with a saved agent needs a fresh install at its next build (GSA T15).
3. **Pull requests 269, 270** (Yuval) wait on his answer to GFF T11's findings, and on Udi's yes.  Texts on 230, 237, 245 and 246 are with Audit.
4. The known faults, with sources: `/mnt/project-files/code/known-faults-2026-12-29.md`.

## Held

Udi, 29 December, 14:12 UTC: "no" to lifting the holds.  Nothing of the spheres and nothing of the compiler of contracts goes to `main` until the Calculus, the digital paper, IVMAT and CSSN are done.  With `spheres`, at its head, go then:

- `code/cascade-syntax` 4854083ca: the records' verdict by the Calculus's definition.
- GO `claude/project-thread-1qhwaq`, with `docs/w7-2026-12-28/contracts.patch` of its paper repo; Currencies `claude/project-thread-bus81m` 942db9cfd; then print Foundation, Nonprofit and Partnership.
- GCE `claude/project-thread-1gjma6` ffa7d8139; print no app of Charter.
- GW `claude/gw-t7-w7-conditions` 422e3b819; print Websites and Public Websites.
- GM `claude/project-thread-qlnybi` 05d1e03c7; print its `.glp`; write "meeting key" in `Anonymous-Rendezvous.txt`.
- GGGA `claude/ggga-t6-distrust` 97ae6d2fd; print; the rule of Distrust in `IFP_RULES` goes.
- `IVMAT-buttons` e5e4cadee, `IVMAT-cvgi` at its head, CSSN `claude/cssn-children-app-1798350706` 965d8104d, `Website-site`, Relay.

Print no platform of a contract that counts votes until the compiler counts them.

## Rules that came

- Udi, 14:03 UTC: "Your task is to make sure that the code is ALWAYS aligned with the papers, no need to prompt you, to tell you, no excuses."
- Code puts no question to Udi.  Each goes to the coordinator as the full text for him, after `python3 -I tools/myenglish/check.py --udi`, with its sources in the project files first.

## The two scheduled tasks

The hourly sweep at minute 3, the daily print at 21:47 UTC.

## This machine

- Clones in `/home/user`: `glp` (main), `grassroots-mail`, `integration`, `gcc-grassroots-contracts-calculus` (`check.py --test` needs it).
- Flutter 3.47.9: `/home/user/sdk/flutter`.  Tests run as the user `fl`, PATH in `/tmp/fl.env`; the suite needs `xxd`.
- No IPv6: four tests of networking fail, on `main` too.
