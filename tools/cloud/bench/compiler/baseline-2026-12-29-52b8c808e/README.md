# The measurement of the previous cascade, 2026-12-29

GLP 52b8c808e is the previous cascade (`docs/cascade-plan-2026-12-29.md` of Grassroots-Project-Overview, Section 5).  sGLP T18 measured it with `cycle.py` on 4 cores, with no other work.

| Directory | Before | After |
|---|---|---|
| `cycle-1`, `cycle-2` | 52b8c808e | 52b8c808e |
| `against-b05a47922` | b05a47922, the baseline of 2026-12-26 | 52b8c808e |

- The reductions, the messages, the simulated times and the acts of 52b8c808e are the same in all three cycles.
- In one cycle, the time for an act differs by up to 13 percent between two copies of 52b8c808e.
- Between cycles it differs by up to 1.6 times.
- So the times of two commits are compared only within one cycle, by the median of three cycles.
- The largest memory of one benchmark differs by up to 1.9 times.
