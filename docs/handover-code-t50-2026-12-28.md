# Code T50's handover, 2026-12-29 23:20 UTC

Code T49's handover, `docs/handover-code-t49-2026-12-28.md`, has the rules, the held items and the setup of a machine; this file has only what changed since.

## Now

1. **`main`** has everything that owners released on 29 December until 18:00 UTC, 52b8c808e.  All tests passed but four that need IPv6 and the four records of `simulation/CSSN/2026-10-25`, which wait for CSSN's new runs.
2. **The two servers** run a4f690de8, protocol version 9; `main` has version 10, and the two refuse each other.  The command for Udi is with the coordinator, sources in `/mnt/project-files/code/servers-2026-12-29-version-10/`.  When it has run: tell Dan on pull request 271, Audit T13 and GSA T15, and send GW T7 what it prints of `gpw-name-service`. Propose the IPv6 addresses that it prints for `services.json` to GSA T15 (issue 227).
3. **The checker** on `main` has the Calculus with files 107 to 114, 29b5f61; its verdicts on the 185 contracts of `spheres` 79da703c3 are those of the Calculus's `syntax.py`.
4. **Code's two rule files**, proposed without the helpers that no longer run: GLP `code/claude-md` 6f5b55602, Integration `code/claude-md` d650c64.  At Udi's yes, merge both.
5. The previous cascade is the commit 52b8c808e, with no tag, as GitHub refuses one from here.
6. Udi, 20:01 UTC: IVMAT is finished and implemented fully before anything else.  A request of IVMAT T3 comes first.

## Open

1. The unit `directory` was "failed" before the run of 29 December, 13:55 UTC, cause not known.
2. A phone with a saved agent needs a fresh install at its next build (GSA T15).
3. **Pull requests 269, 270** (Yuval) wait on his answer to GFF T11's findings, and on Udi's yes.  Texts on 230, 237, 245 and 246 are with Audit.
4. The known faults, with sources: `/mnt/project-files/code/known-faults-2026-12-29.md`.

## Held

Udi, 29 December, 14:12 UTC: "no" to lifting the holds.  Nothing of the spheres and nothing of the compiler of contracts goes to `main` until the Calculus, the digital paper, IVMAT and CSSN are done.  With `spheres` go then these branches, each at its head:

- `calculus/contracts` keeps the texts of today, with the owners' changes; the owners' files take the printed Logic pragmas of `spheres` where they are behind (Calculus T32, 17:30 UTC).
- GO `claude/project-thread-1qhwaq` 71930c40e, with `docs/w7-2026-12-28/contracts.patch` of its paper repo; Currencies `claude/project-thread-bus81m`.
- GCE `claude/project-thread-1gjma6` 3489232f2 or later; GUI `claude/project-thread-m9hj8o` ae58e8df2, the four cards.
- GW `claude/gw-t7-w7-conditions`.  GW, GFF and GSA will bring their files to `spheres`.
- GM `claude/project-thread-qlnybi` cb2e5a9f9, its `Matching.txt` on the conflict; write "meeting key" in `Anonymous-Rendezvous.txt`.
- GRH `GRH`; GSA 2ea580dec.
- GGGA `claude/ggga-t6-distrust`; the rule of Distrust in `IFP_RULES` goes.
- `IVMAT-buttons`, `IVMAT-cvgi`, CSSN `claude/cssn-children-app-1798350706`, `Website-site`.
- `IVMAT-envkinds` only after the owners have written the pragmas of the phrases from outside their contracts.

Merge `spheres` only with the owners' branches and with a reader of the buttons that takes the labels in the order of the text (vGLP T42, 22:51 UTC; IVMAT T3 writes it).  Then print all 96 records.  Until then compile no app from `spheres`.

Print no platform of a contract that counts votes, and none of a subcontract, until the new compiler takes them; `main` keeps the apps that it has.

## Rules that came

- Udi, 14:03 UTC: "Your task is to make sure that the code is ALWAYS aligned with the papers, no need to prompt you, to tell you, no excuses."
- Code puts no question to Udi, but to the coordinator, its sources in the project files first.

## The two scheduled tasks

Hourly sweep at minute 3, daily print 21:47 UTC.

## This machine

- Clones in `/home/user`: `glp` (main), `grassroots-mail`, `integration`, `gcc-grassroots-contracts-calculus` (`check.py --test` needs it).
- Flutter 3.47.9: `/home/user/sdk/flutter`.  Tests run as the user `fl`, PATH in `/tmp/fl.env`; the suite needs `xxd`.
