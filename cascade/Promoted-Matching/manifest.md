# A run of the cascade on Promoted-Matching

- Contract: `Promoted-Matching` (`promoted_matching` to the checker), its owner's two files `programs/gm/Promoted-Matching.txt` and `programs/gm/Promoted-Matching.glp`, copied here as they stood at `6b437d72`.
- The paper: ` (not on this machine)` at `unknown`, for the paper's own record.
- Adopted from the Calculus: `programs/gm/Promoted-Matching.txt` is the contract, its Logic pragmas and its Interface pragmas, and `programs/gm/Promoted-Matching.glp` the full schemas as calculus/tools/adopt.py prints them from it (claude.md "Code", "The record of a contract adopted from the Calculus"; calculus/README.md, "Adopting a contract").
- Run on 2026-12-01 00:13 UTC by `cascade.sh promoted_matching`; the suite's Section CAS re-runs it and holds these files to what the tools print.
- Every source and every tool at this repository's `6b437d72`; each artefact's source and tool:

| Artefact | Source | Tool | What it holds |
|---|---|---|---|
| `Promoted-Matching.txt` | `programs/gm/Promoted-Matching.txt` | copied | the contract, its Logic pragmas and its Interface pragmas |
| `Promoted-Matching.glp` | `programs/gm/Promoted-Matching.txt` | calculus/tools/adopt.py, copied from `programs/gm/Promoted-Matching.glp` | the full schemas, the term the checker reads |
| `schemas.txt` | `Promoted-Matching.txt`'s Logic pragmas | calculus/tools/adopt.py | the speech-act schemas compiled from the Logic pragmas |
| `full-contract.txt` | `Promoted-Matching.txt` and the contracts it is written from | calculus/tools/adopt.py | the full contract, each clause labelled by its origin |
| `full-pragmas.txt` | the same | calculus/tools/adopt.py | the Logic pragmas' sentences, the relations applied |
| `flat.txt` | the same | calculus/tools/adopt.py | the flat text, the relations applied |
| `full-schemas.txt` | the same | calculus/tools/adopt.py | the schemas, the relations applied |
| `verdict.txt` | `Promoted-Matching.glp` | programs/gsc, check/2 | the checker's verdict: `syntactically_grassroots_with_wards(acquaint, [ward, organisation], [guardianship(ward, guardian, has_guardian), guardianship(organisation, officer, has_officer)], [relay(ward_acquaint, ward(1, ward, no_guardian), free(2)), relay(wards_acquaint, ward(1, ward, no_guardian), ward(2, ward, no_guardian)), relay(organisation_ward_acquaint, ward(2, ward, no_guardian), ward(1, organisation, no_guardian)), relay(organisation_acquaint, ward(1, organisation, no_guardian), free(2)), relay(organisations_acquaint, ward(1, organisation, no_guardian), ward(2, organisation, no_guardian))], [identity, person])` |
| `vmat.tex` | `Promoted-Matching.glp` | programs/gsc, compile_contract/2 | the VMAT form, 176 displays, one per schema |
| `platform.vglp` | `Promoted-Matching.glp` | programs/vglp/cva/compiler, compile/5 | the CVA compiler's refusal, and no platform.glp and no run |

What the tools refused or lacked:
- platform: %% not compiled, having no pragmas(promoted_matching)
