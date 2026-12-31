# A simulation of Coins under sGLP

The owner's sGLP source run on the canonical platform its cascade record compiled, by the harness of every canonical CVA platform (programs/sglp/cva/), as programs/sglp/cva/record.sh recorded it on 2026-11-30 08:56 UTC.  The suite's Section SGLP re-runs the transformation and each run's first simulated day and holds them to this record (record.sh --check).

- name: Coins
- cascade: cascade/Coins/2026-11-30
- cascade commit: 6631c9e9
- platform: simulation/platforms/Coins-2026-11-30
- source: Coins_sglp.glp
- source path: /tmp/tmp.ED0GVBlU1o/Coins_sglp.glp
- source commit: outside the repository
- programs/sglp commit: uncommitted
- repository commit: 1ee148d4
- agents: census
- until: 20 minute
- seeds: 1

| File | What it holds |
|---|---|
| `Coins_sglp.glp` | the owner's sGLP source, as it stood |
| `profiles.glp`, `population.glp` | printed by programs/sglp/transform.sh --interface from it over the platform's interface |
| `1.log`, `1.draw` | seed 1: 3253 answers, the clock 1198.5370966803664; the population's draw, draw trader 6 |
