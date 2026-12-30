# Code T50's handover, 2026-12-30 06:12 UTC

Code T49's handover, `docs/handover-code-t49-2026-12-28.md`, has the rules, the held items and the setup of a machine; this file has only what changed since.

## Now

1. **`claude/glp-t24-ground-wait`** c5ad5f51c, joined with `main` as 11a3ebd32, has its full suite in run; merge it if nothing new fails.
2. `claude/glp-t24-type-hashes` 211dcadf0 passes all tests.  Udi, 30 December, 05:32 UTC: "not yet, I want to understand from optimisation more".  Do not merge it, nor any `opt/` branch, until the coordinator sends his yes.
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

Udi, 29 December, 14:12 UTC: "no" to lifting the holds.  Nothing of the spheres and nothing of the compiler of contracts goes to `main` until the Calculus, the digital paper, IVMAT and CSSN are done.  They are together on the branch `new-cascade`: `main`, `spheres`, IVMAT T3's `IVMAT-cvgi-107`, and the branches of the owners.

- Each hour join there what is new, with this list: `calculus-new-cascade`, `spheres`, `IVMAT-cvgi-107`; CSSN `claude/cssn-app-retire-1798563489`; GW `claude/gw-t7-w7-conditions`; GGGA `claude/ggga-t6-distrust`; GRH `GRH`; and `claude/project-thread-` with 4dxepw for GSA, qlnybi for GM, 1gjma6 for GCE, 1qhwaq for GO, m9hj8o for GUI, cayr2n for GFF, bus81m for Currencies.
- On a conflict ask the owner to merge `new-cascade` into its branch.  The algorithms have one copy, that of `IVMAT-cvgi-107`.
- Then run `app_test.sh` and `types_test.sh` of `programs/vglp/cva/platform`, `test.sh` of `programs/vglp/cva/algorithms`, and `calculus/tools/spheres.py --check --ref HEAD` with `GLP_DIR` set; push.
- Three checks of Section K fail there, of the older compiler; they go when the super-app has an app of the new compiler.
- Not joined yet: `Website-site`.  At GCE's commit that prints Warnings, delete the three checks of `deadline_control.py` in Section GCE (GCE T7, 30 December, 03:57 UTC).
- Compile no app from `spheres` with the older compiler.

All of it goes to `main` in one step, together with the new compiler, when Udi approves the IVMAT paper, also if he approves the Calculus before (Udi, 30 December, 06:12 UTC: "yes").

## Rules that came

- Udi, 14:03 UTC: "Your task is to make sure that the code is ALWAYS aligned with the papers, no need to prompt you, to tell you, no excuses."
- Udi, 21:45 UTC: new code is in GLP; a reason for another language goes to the coordinator first.
- Code puts no question to Udi, but to the coordinator, sources in the project files first.
- `organisation/paper-approval.md`: in the cycle of a paper, Code checks the contracts, the tools and the programs against the commit that is named, and confirms it or sends the fault.
- At a merge that touches programs or the engine run QD and LOAD.

## Scheduled

Hourly sweep at minute 3, daily print 21:47 UTC.

## This machine

- In `/home/user`: `glp`, `grassroots-mail`, `integration`, `gcc-grassroots-contracts-calculus` (`check.py --test` needs it).
- Flutter 3.47.9: `/home/user/sdk/flutter`.  Tests run as `fl`, PATH in `/tmp/fl.env`; the suite needs `xxd`.
