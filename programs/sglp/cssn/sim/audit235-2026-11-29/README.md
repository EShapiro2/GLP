# The monitor of CSSN's simulation of 2026-10-25, run again after Audit #235

Audit #235 (Grassroots-Audit issue 235; CSSN_20_Review.md, item 8): the monitor counted a guard's request or yes at any time before the commit, so a yes to the first friendship of two children passed at a second friendship of the same parties after an unfriending.  The fix, CSSN #18's (2026-11-29 02:01 UTC): a request or a yes of a guard counts only if r["t"] <= ta <= t, between the request and its commit, in both tests of "missing".

- `../measure.py`, the monitor of the platform of cascade/CSSN/2026-11-16, has the fix.
- The logs of simulation/CSSN/2026-10-25 are of the platform of cascade/CSSN/2026-10-24-2 (Menu answers, view of four arguments), which `../measure.py` no longer reads.  `measure-2026-10-24.py` is the monitor that archive's README names, measure.py at eeca5e9d, with the same fix and nothing else.
- Run, from the repository's root, for each mix:

      git show c08f3ede:cascade/CSSN/CSSN.glp > /tmp/CSSN.glp
      python3 programs/sglp/cssn/sim/audit235-2026-11-29/measure-2026-10-24.py simulation/CSSN/2026-10-25/<mix>/1.log /tmp/CSSN.glp --months 12 --horizon 31557600 --json <mix>.json

| Mix | Commits monitored | Exceptions |
|---|---|---|
| strict_choosy | 41 | 0 |
| strict_keen | 47 | 0 |
| permissive_choosy | 66 | 0 |
| permissive_keen | 130 | 0 |

Every other figure of each `<mix>.json` is the archive's `measures.json`, but for the last digits of approvals_per_parent_month_mean (the float sum); the unfixed monitor run now gives the same.  The monitor found no exception.
