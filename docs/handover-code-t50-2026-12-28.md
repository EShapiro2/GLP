# Code T50's handover, 2026-12-30 01:06 UTC

Code T49's handover, `docs/handover-code-t49-2026-12-28.md`, has the rules, the held items and the setup of a machine; this file has only what changed since.

## Now

1. **GLP T24's branches.**  `claude/glp-t24-run` joined with `main` is cf79d56c3, in tests; merge it if only four IPv6 tests fail.  Then `claude/glp-t24-defined-guards` d58c76a5d.  `main` has one red test, mutual_ref_test, which the first corrects.
2. `claude/glp-t24-type-hashes` 211dcadf0: test only.  Do not merge it, nor any `opt/` branch, until the coordinator sends Udi's yes.
3. **The two servers** run a4f690de8, protocol version 9; `main` has version 10, and the two refuse each other.  The command for Udi is with the coordinator, sources in `/mnt/project-files/code/servers-2026-12-29-version-10/`.  When it has run: tell Dan on pull request 271, Audit T13 and GSA T15, and send GW T7 what it prints of `gpw-name-service`.  Propose the IPv6 addresses that it prints for `services.json` to GSA T15 (issue 227).
4. **Code's two rule files**: GLP `code/claude-md` 6f5b55602, Integration `code/claude-md` d650c64.  At Udi's yes, merge both.
5. Udi, 20:01 UTC: IVMAT is finished and implemented fully before anything else.  A request of IVMAT T3 comes first.
6. The previous cascade is the commit 52b8c808e, with no tag, as GitHub refuses one from here.

## Open

1. A phone with a saved agent needs a fresh install at its next build (GSA T15).
2. **Pull requests 269, 270** (Yuval) wait on his answer to GFF T11's findings, and on Udi's yes.  Texts on 230, 237, 245 and 246 are with Audit.
3. Known faults: `/mnt/project-files/code/known-faults-2026-12-29.md`.
4. The four records of `simulation/CSSN/2026-10-25` fail until CSSN's new runs.

## Held

Udi, 29 December, 14:12 UTC: "no" to lifting the holds.  Nothing of the spheres and nothing of the compiler of contracts goes to `main` until the Calculus, the digital paper, IVMAT and CSSN are done.  With `spheres` 98e9dcf7a, or newer, go these branches:

- GSA `claude/project-thread-4dxepw` 34b633e6f; GO `claude/project-thread-1qhwaq` c2dae2d9a; GM `claude/project-thread-qlnybi` 5596f1b8b, `programs/gm` only.
- GCE `claude/project-thread-1gjma6` 216d2196b; GW `claude/gw-t7-w7-conditions` 59e362a50; GFF `claude/project-thread-cayr2n` 69b2a1ecc.
- Currencies `claude/project-thread-bus81m`; GRH `GRH`; GGGA `claude/ggga-t6-distrust` 02aea3da4; GUI `claude/project-thread-m9hj8o`.
- CSSN `claude/cssn-children-app-1798350706`; `Website-site`; `IVMAT-cvgi-107`, whose algorithms win in a conflict with GO's.

At the join add to each owner's file `% Sphere: digital.` or `% Sphere: abstract.`; `Chess-functions.glp` goes with the new compiler.  Until then compile no app from `spheres`.

Proposed to Udi: all of them go to `main` in one step, after the comparison.  I make the branch `new-cascade` when IVMAT T3's compiler prints its first app.

## Rules that came

- Udi, 14:03 UTC: "Your task is to make sure that the code is ALWAYS aligned with the papers, no need to prompt you, to tell you, no excuses."
- Udi, 21:45 UTC: new code is in GLP; a reason for another language goes to the coordinator first.
- Code puts no question to Udi, but to the coordinator, sources in the project files first.
- At a merge that touches programs or the engine run QD and LOAD.

## Scheduled

Hourly sweep at minute 3, daily print 21:47 UTC.

## This machine

- In `/home/user`: `glp`, `grassroots-mail`, `integration`, `gcc-grassroots-contracts-calculus` (`check.py --test` needs it).
- Flutter 3.47.9: `/home/user/sdk/flutter`.  Tests run as `fl`, PATH in `/tmp/fl.env`; the suite needs `xxd`.
