# Code T50's handover, 2026-12-29 14:50 UTC

Code T49's handover, `docs/handover-code-t49-2026-12-28.md`, has the rules, the held items and the setup of a machine; this file has only what changed since.

## Now

1. **The checker** `programs/gsc/syntax.glp` is brought to the Calculus paper at 48c7f75 on branch `code/checker-w7`, fb854cba0, worktree `/home/user/wt-w7`.  Its verdicts on the 177 contracts of `spheres` come in `/home/user/tmp/w7/glp-*.out`; run those with `functional` again by `run.sh`; compare with `syntax.out` there.  Then Section GSC, Calculus T32's yes, `main`, and the report to the coordinator with sources in `/mnt/project-files/code/`.
2. **Two joins** to test and merge, then answer each owner by mail: `code/join-29` (`/home/user/wt-j`, tests in `/home/user/tmp/join/`) and on it `code/join-30`, 01df2e672 (`/home/user/wt-main`, `/home/user/tmp/join30/`).  The merge commits name the owners.  Then close pull request 271, whose commits are in GSA T15's 7d8c39335.
3. The list of the known faults that nobody fixes, to the coordinator, with sources.
4. Code's own: `docs/glp-cheat-sheet.md` (IVMAT T3, 14:08 UTC), `docs/known-issues.md` 10 and 15, `check.py` (Coordination T25, 14:13; GGGA T6, 14:11; GFF T11, 14:16), and `adopt.py`'s stop at Relay.

## Open

1. **The servers** run a4f690de8 (Udi's run, 29 December, 13:55 UTC).  The unit `directory` was "failed" before that run; the cause is not known.  In the next command for Udi add `systemctl is-active gpw-name-service` and the names in its state folder (GW T7).
2. A phone with a saved agent needs a fresh install at its next build (GSA T15).
3. **Pull request 269** (Yuval), 305226028, has GFF T11's wording.  It waits on Udi's yes, which GFF T11 asks through the coordinator.  Then merge it, and 270 after it.  Texts on 237, 245 and 262 are with Audit.
4. GLP T24 prepares one commit of `code/iglp-sim-wan`, 4bcdc9c08 and 915805313; do not merge these singly.

## Held

Udi, 29 December, 14:12 UTC: "no" to lifting the holds.  Nothing of the spheres and nothing of the compiler of contracts goes to `main` until the Calculus, the digital paper, IVMAT and CSSN are done.  With `spheres`, at its head, go then:

- GO `claude/project-thread-1qhwaq` 272596de7, with `docs/w7-2026-12-28/contracts.patch` of its paper repo at 8588c10, and Currencies `claude/project-thread-bus81m` 942db9cfd; then print Foundation, Nonprofit and Partnership.
- GCE `claude/project-thread-1gjma6` e85c70aed; print Disputes, Funded DAO, Liquid DAO and Warnings.
- GW `claude/gw-t7-w7-conditions` 422e3b819; print Websites and Public Websites.
- GM `claude/project-thread-qlnybi` 05d1e03c7; print its `.glp`; write "meeting key" in `Anonymous-Rendezvous.txt`.
- GGGA `claude/ggga-t6-distrust` 97ae6d2fd; print; the rule of Distrust in `IFP_RULES` goes.
- `IVMAT-buttons` e5e4cadee, `IVMAT-cvgi` at its head, CSSN 7f06d259a, `Website-site`.
- **Relay** gets its text of the Calculus then.

## Rules that came

- Udi, 14:03 UTC: "Your task is to make sure that the code is ALWAYS aligned with the papers, no need to prompt you, to tell you, no excuses."
- Code puts no question to Udi.  Each goes to the coordinator as the full text for him, after `python3 -I tools/myenglish/check.py --udi`, with its sources in the project files first.

## The two scheduled tasks

The hourly sweep at minute 3, the daily print at 21:47 UTC.

## This machine

- Clones: `/home/user/glp` (main), `/home/user/grassroots-mail`, `/home/user/integration`, `/home/user/gcc-grassroots-contracts-calculus` (`check.py --test` needs it).
- Flutter 3.47.9: `/home/user/sdk/flutter`.  Tests run as the user `fl`: `su fl -c 'bash <script>'`, PATH in `/tmp/fl.env`.
- No IPv6 here: four tests of networking fail, on `main` too.
