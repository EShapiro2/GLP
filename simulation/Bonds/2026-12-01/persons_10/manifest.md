# A simulation of Bonds under sGLP

The owner's sGLP source run on the canonical platform its cascade record compiled, by the harness of every canonical CVA platform (programs/sglp/cva/), as programs/sglp/cva/record.sh recorded it on 2026-12-01 11:45 UTC.  The suite's Section SGLP re-runs the transformation and each run's first simulated day and holds them to this record (record.sh --check).

- name: Bonds
- cascade: cascade/Bonds
- cascade commit: directory
- source: Bonds_sglp.glp
- source path: /tmp/tmp.bHQMC8tdwD/Bonds_sglp.glp
- source commit: outside the repository
- programs/sglp commit: uncommitted
- repository commit: d9da8350
- agents: census
- until: 6 day
- seeds: 1

| File | What it holds |
|---|---|
| `Bonds_sglp.glp` | the owner's sGLP source, as it stood |
| `profiles.glp`, `population.glp` | printed by programs/sglp/transform.sh --interface from it over the platform's interface |
| `1.log`, `1.draw` | seed 1: 11605 answers, the clock 518229.12508621864; the population's draw, draw trader 10 |
