# A run of the cascade on Public-Websites

- Contract: `Public-Websites` (`public_websites` to the checker), its owner's two files `programs/gw/Public-Websites.txt` and `programs/gw/Public-Websites.glp`, copied here as they stood at `0d8c7ff4`.
- The paper: ` (not on this machine)` at `unknown`, for the paper's own record.
- Adopted from the Calculus: `programs/gw/Public-Websites.txt` is the contract, its Logic pragmas and its Interface pragmas, and `programs/gw/Public-Websites.glp` the full schemas as calculus/tools/adopt.py prints them from it (claude.md "Code", "The record of a contract adopted from the Calculus"; calculus/README.md, "Adopting a contract").
- Run on 2026-12-07 12:32 UTC by `cascade.sh public_websites`; the suite's Section CAS re-runs it and holds these files to what the tools print.
- Every source and every tool at this repository's `0d8c7ff4`; each artefact's source and tool:

| Artefact | Source | Tool | What it holds |
|---|---|---|---|
| `Public-Websites.txt` | `programs/gw/Public-Websites.txt` | copied | the contract, its Logic pragmas and its Interface pragmas |
| `Public-Websites.glp` | `programs/gw/Public-Websites.txt` | calculus/tools/adopt.py, copied from `programs/gw/Public-Websites.glp` | the full schemas, the term the checker reads |
| `schemas.txt` | `Public-Websites.txt`'s Logic pragmas | calculus/tools/adopt.py | the speech-act schemas compiled from the Logic pragmas |
| `full-contract.txt` | `Public-Websites.txt` and the contracts it is written from | calculus/tools/adopt.py | the full contract, each clause labelled by its origin |
| `full-pragmas.txt` | the same | calculus/tools/adopt.py | the Logic pragmas' sentences, the relations applied |
| `flat.txt` | the same | calculus/tools/adopt.py | the flat text, the relations applied |
| `full-schemas.txt` | the same | calculus/tools/adopt.py | the schemas, the relations applied |
| `verdict.txt` | `Public-Websites.glp` | programs/gsc, check/2 | the checker's verdict: `syntactically_grassroots_with_wards(acquaint, [ward], [guardianship(ward, guardian, has_guardian)], [relay(ward_acquaint, ward(1, ward, no_guardian), free(2)), relay(wards_acquaint, ward(1, ward, no_guardian), ward(2, ward, no_guardian))], [identity, person])` |
| `vmat.tex` | `Public-Websites.glp` | programs/gsc, compile_contract/2 | the VMAT form, 31 displays, one per schema |
| `platform.vglp` | `Public-Websites.glp` read by programs/gsc's as_read/2, and `Public-Websites.txt`'s Interface pragmas | programs/vglp/cva/compiler, compile/5 and pragmas.sh | the canonical CVA platform, as printed |
| `platform.glp` | `platform.vglp` | glp_runtime's :emit | the platform compiled to GLP, as emitted |
| `interface.glp` | `platform.vglp` and `platform.glp` | programs/sglp/cva/interface.sh | the platform's interface in sGLP's term form |
| (no run) | | | vGLP keeps no plays for public_websites |

What the tools refused or lacked:
- run: vGLP keeps no plays for public_websites
