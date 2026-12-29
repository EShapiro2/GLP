# Code T50's handover, 2026-12-29 20:15 UTC

Code T49's handover, `docs/handover-code-t49-2026-12-28.md`, has the rules, the held items and the setup of a machine; this file has only what changed since.

## Now

1. **`main`** has everything that owners released on 29 December until 18:00 UTC, 52b8c808e.  All tests passed but four networking tests that need IPv6 and the four records of `simulation/CSSN/2026-10-25`, which wait for CSSN's new runs.
2. **The two servers** run a4f690de8, protocol version 9; `main` has version 10, and the two refuse each other.  The command for Udi is with the coordinator, its sources in `/mnt/project-files/code/servers-2026-12-29-version-10/`.  When it has run: tell Dan on pull request 271, Audit T13 and GSA T15, and send GW T7 what it prints of `gpw-name-service`. Propose the IPv6 addresses that it prints for `services.json` to GSA T15 (issue 227).
3. **The checker**: `code/checker-107` d73d90016 has the Calculus at 4ffe763 (files 107 and 109).  When Section GSC and the run on both spheres (`/home/user/tmp/w8/new`) pass, merge it, and tell Calculus T32 and the coordinator.  Calculus T32 has a mail of 20:13 UTC on a fault in `match()` of its `syntax.py`.
4. **Code's two rule files**, proposed without the helpers that no longer run: GLP `code/claude-md` 6f5b55602, Integration `code/claude-md` d650c64.  The coordinator asks Udi.  At his yes, merge both.
5. The daily print, 21:47 UTC.
6. Udi, 20:01 UTC: IVMAT is finished and implemented fully before anything else.  A request of IVMAT T3 comes first.

## Open

1. The unit `directory` was "failed" before the run of 29 December, 13:55 UTC; the cause is not known.
2. A phone with a saved agent needs a fresh install at its next build (GSA T15).
3. **Pull requests 269, 270** (Yuval) wait on his answer to GFF T11's findings, and on Udi's yes.  Texts on 230, 237, 245 and 246 are with Audit.
4. The known faults, with sources: `/mnt/project-files/code/known-faults-2026-12-29.md`.

## Held

Udi, 29 December, 14:12 UTC: "no" to lifting the holds.  Nothing of the spheres and nothing of the compiler of contracts goes to `main` until the Calculus, the digital paper, IVMAT and CSSN are done.  With `spheres` go then these branches, each at its head; the owners' last mails to Code name them:

- `calculus/contracts` keeps the texts of today, with the owners' changes; the owners' files take the printed Logic pragmas of `spheres` where they are behind (Calculus T32, 17:30 UTC).
- GO `claude/project-thread-1qhwaq`, with `docs/w7-2026-12-28/contracts.patch` of its paper repo; Currencies `claude/project-thread-bus81m`; then print Foundation, Nonprofit and Partnership.
- GCE `claude/project-thread-1gjma6` 22f6cb866; GUI `claude/project-thread-m9hj8o`, the four cards.
- GW `claude/gw-t7-w7-conditions`; print Websites and Public Websites.
- GM `claude/project-thread-qlnybi`, its `Matching.txt` on the conflict; print its `.glp`; write "meeting key" in `Anonymous-Rendezvous.txt`.
- GRH `GRH`.
- GGGA `claude/ggga-t6-distrust`; print; the rule of Distrust in `IFP_RULES` goes.
- `IVMAT-buttons`, `IVMAT-cvgi`, CSSN `claude/cssn-children-app-1798350706`, `Website-site`.
- `IVMAT-envkinds` only after the owners have written the pragmas of the phrases from outside their contracts.

Print no platform of a contract that counts votes, and none of a subcontract, until the new compiler takes them; `main` keeps the apps that it has.

## Rules that came

- Udi, 14:03 UTC: "Your task is to make sure that the code is ALWAYS aligned with the papers, no need to prompt you, to tell you, no excuses."
- Code puts no question to Udi.  Each goes to the coordinator, its sources in the project files first.

## The two scheduled tasks

The hourly sweep at minute 3, the daily print at 21:47 UTC.

## This machine

- Clones in `/home/user`: `glp` (main), `grassroots-mail`, `integration`, `gcc-grassroots-contracts-calculus` (`check.py --test` needs it).
- Flutter 3.47.9: `/home/user/sdk/flutter`.  Tests run as the user `fl`, PATH in `/tmp/fl.env`; the suite needs `xxd`.
- No IPv6: four tests of networking fail, on `main` too.
