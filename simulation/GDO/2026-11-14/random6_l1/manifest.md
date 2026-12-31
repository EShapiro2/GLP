# A simulation of GDO under sGLP

The owner's sGLP source run on the canonical platform its cascade record compiled, by the harness of every canonical CVA platform (programs/sglp/cva/), as programs/sglp/cva/record.sh recorded it on 2026-11-14 09:56 UTC.  The suite's Section SGLP re-runs the transformation and each run's first simulated day and holds them to this record (record.sh --check).

- name: GDO
- cascade: cascade/GDO/2026-11-13
- cascade commit: 5cf2952c
- platform: simulation/platforms/GDO-2026-11-13
- source: GDO_sglp.glp
- source path: /tmp/tmp.3jPTSVwrJP/GDO_sglp.glp
- source commit: outside the repository
- programs/sglp commit: uncommitted
- repository commit: 1c861c63
- agents: census
- until: 30 day
- seeds: 1

| File | What it holds |
|---|---|
| `GDO_sglp.glp` | the owner's sGLP source, as it stood, with the guards and copies that the compiler asks for since 2026-12-30 (simulation/platforms/README.md) |
| `profiles.glp`, `population.glp` | printed by programs/sglp/transform.sh --interface from it over the platform's interface |
| `1.log`, `1.draw` | seed 1: 19860 answers, the clock 2590747.3982071076; the population's draw, draw eager 25 lazy 15 |
