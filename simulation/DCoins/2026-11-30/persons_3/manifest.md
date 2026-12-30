# A simulation of DCoins under sGLP

The owner's sGLP source run on the canonical platform its cascade record compiled, by the harness of every canonical CVA platform (programs/sglp/cva/), as programs/sglp/cva/record.sh recorded it on 2026-12-04 06:52 UTC.  The suite's Section SGLP re-runs the transformation and each run's first simulated day and holds them to this record (record.sh --check).

- name: DCoins
- cascade: cascade/Denominated-Coins/2026-11-30
- cascade commit: 6631c9e9
- platform: simulation/platforms/Denominated-Coins-2026-11-30
- source: DCoins_sglp.glp
- source path: /tmp/tmp.559Ww3QF7B/DCoins_sglp.glp
- source commit: outside the repository
- programs/sglp commit: 865379d5
- repository commit: 865379d5
- agents: census
- until: 30 minute
- seeds: 1

| File | What it holds |
|---|---|
| `DCoins_sglp.glp` | the owner's sGLP source, as it stood |
| `profiles.glp`, `population.glp` | printed by programs/sglp/transform.sh --interface from it over the platform's interface |
| `1.log`, `1.draw` | seed 1: 2357 answers, the clock 1796.5445226562363; the population's draw, draw trader 3 |
