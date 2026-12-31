# A simulation of GSG under sGLP

The owner's sGLP source run on the canonical platform its cascade record compiled, by the harness of every canonical CVA platform (programs/sglp/cva/), as programs/sglp/cva/record.sh recorded it on 2026-11-14 12:29 UTC.  The suite's Section SGLP re-runs the transformation and the first 4 hours of its run, the line "check" below, and holds them to this record (record.sh --check).

- name: GSG
- cascade: cascade/GSG/2026-11-13
- cascade commit: 21701666
- platform: simulation/platforms/GSG-2026-11-13
- source: GSG_sglp.glp
- source path: /tmp/tmp.soLIY9oV42/GSG_sglp.glp
- source commit: outside the repository
- programs/sglp commit: 11dc4dee
- repository commit: 11dc4dee
- agents: census
- until: 1 day
- check: 4 hours
- seeds: 1

| File | What it holds |
|---|---|
| `GSG_sglp.glp` | the owner's sGLP source, as it stood |
| `profiles.glp`, `population.glp` | printed by programs/sglp/transform.sh --interface from it over the platform's interface |
| `1.log`, `1.draw` | seed 1: 14820 answers, the clock 86365.57199200729; the population's draw, draw local 29 open 18 keen 24 choosy 23 |
