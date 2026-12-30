# Code T50's handover, 2026-12-30 07:02 UTC

Code T49's handover, `docs/handover-code-t49-2026-12-28.md` has the rules, the held items and the setup of a machine; this file has what changed since.

## Now

1. **Not merged: `claude/glp-t24-ground-wait`** c5ad5f51c.  Its full suite was stopped, unfinished, at the coordinator's word, on the joined commit 11a3ebd32 (branch `code/ground-wait-joined`).  Passed: QD, QF, LOAD, DL and every other section outside SGLP.  69 of the 96 records are printed, all as on `main`; open are the other 27, and part of the simulations of SGLP.  Failed, all known: 4 IPv6 tests of NET and the 16 checks of `simulation/CSSN/2026-10-25`.  Next step: run what is open, then merge, and mail GLP T24 and IVMAT T3.
2. `claude/glp-t24-type-hashes` 211dcadf0 passes all tests.  Udi, 30 December, 05:32 UTC: "not yet, I want to understand from optimisation more".  Do not merge it, nor any `opt/` branch, until the coordinator sends his yes.
3. **The two servers** run a4f690de8, protocol version 9; `main` has version 10, and the two refuse each other.  Udi's command: `/mnt/project-files/code/servers-2026-12-29-version-10/`.  When it has run: tell Dan on pull request 271, Audit T13 and GSA T15, and send GW T7 what it prints of `gpw-name-service`.  Propose its IPv6 addresses for `services.json` to GSA T15 (issue 227).
4. **Code's two rule files**: GLP `code/claude-md` 6f5b55602, Integration `code/claude-md` d650c64.  At Udi's yes, merge both.
5. Udi, 20:01 UTC: IVMAT is finished and implemented fully before anything else.  A request of IVMAT T3 comes first.

## Open

1. A phone with a saved agent needs a fresh install at its next build (GSA T15).
2. **Pull requests 269, 270** (Yuval) wait on Yuval's answer to GFF T11's findings, and on Udi's yes.  Texts on 230, 237, 245 and 246 are with Audit.
3. Known faults: `/mnt/project-files/code/known-faults-2026-12-29.md`.
4. Next for Code: the text check `tools/myenglish/check.py` gets the eight additions on My English, 7ac4af5df (Coordination T25).

## Held

Udi, 29 December, 14:12 UTC: "no" to lifting the holds.  Nothing of the spheres and nothing of the compiler of contracts goes to `main` until the Calculus, the digital paper, IVMAT and CSSN are done.  They are together on the branch `new-cascade`: `main`, `spheres`, IVMAT T3's `IVMAT-cvgi-107`, and the branches of the owners.

- Each hour join there what is new, with this list: `calculus-new-cascade`, `spheres`, `IVMAT-cvgi-107`; CSSN `claude/cssn-app-retire-1798563489`; GW `claude/gw-t7-w7-conditions`; GGGA `claude/ggga-t6-distrust`; GRH `GRH`; and `claude/project-thread-` with 4dxepw for GSA, qlnybi for GM, 1gjma6 for GCE, 1qhwaq for GO, m9hj8o for GUI, cayr2n for GFF, bus81m for Currencies, 41wgfp for Website.
- On a conflict ask the owner to merge `new-cascade` into its branch.
- Then run `app_test.sh` and `types_test.sh` of `programs/vglp/cva/platform`, `test.sh` of `programs/vglp/cva/algorithms`, and `calculus/tools/spheres.py --check --ref HEAD` with `GLP_DIR` set; push.
- Three checks of Section K fail there, of the older compiler.
- It is at 2149e754b, tests passed.  `spheres.py` stops at a rule of Websites; Calculus T32 has the mail.

All of it goes to `main` in one step, together with the new compiler, when Udi approves the IVMAT paper, also if he approves the Calculus before (Udi, 30 December, 06:12 UTC: "yes").

## Rules that came

- Code puts no question to Udi, but to the coordinator, sources first.
- `organisation/paper-approval.md`: Code's part in the cycle of a paper.
- At a merge that touches programs or the engine run QD and LOAD.

## Scheduled

Both tasks, the hourly sweep at minute 3 and the daily print at 21:47 UTC, are off since 07:01 UTC, 30 December, at the coordinator's word.  Turn them on at the restart.  The mail is read to 06:28 UTC.

## This machine

- In `/home/user`: `glp`, `grassroots-mail`, `integration`, `gcc-grassroots-contracts-calculus`.
- Flutter 3.47.9: `/home/user/sdk/flutter`.  Tests run as `fl`, PATH in `/tmp/fl.env`; the suite needs `xxd`.
