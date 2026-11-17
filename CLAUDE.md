# pad-ler-pco-desc-report — CLAUDE Instructions (Local Wrapper)

Shared baseline (applies first):

- `../CLAUDE.md`

## Local Overrides

- Report repo for [`pad-ler-pco-desc`](https://github.com/Duke-Vascular-Informatics/pad-ler-pco-desc)
  (perioperative complications after lower extremity revascularization). Built from
  `omop-report-template`. **Renders from result artifacts only; never gains a database
  dependency.** A query the report needs belongs in `pad-ler-pco-desc`'s
  `R/extract_report_inputs.R`.
- Input contract: `report_inputs/agg_*.csv` + `_report_config.yaml`, written by
  `pad-ler-pco-desc`'s extract step (copies of Strategus's own minCellCount-suppressed
  output) and shipped in the PRCC export archive. Required artifacts are listed in
  `R/report_dispatch.R` (it stops with the missing names if any are absent).
- Content (first run = low-hanging phenotypes): Table 1 by LER type (all / open incl.
  suprainguinal / endovascular only / hybrid / unspecified modality), Table 2 and
  Tables S1-S2 (30/90/365-day outcomes), Limitations. Deferred outcomes are NOT reported:
  CV mortality, wound healing, functional-status decline, return to work, non-home
  discharge, related/unrelated readmission.
- Table 1 comorbidity/medication rows are the most prevalent groups in the all-LER cohort,
  not a curated clinical list. Curate before manuscript use.
- Never present a render from the synthetic CDM as a result; `GenerateReport.R` prints a
  synthetic banner and the .docx carries one.
- IRB: Pro00119168. Repo is private.

### Version Control Routing

| Remote | URL | What to push |
|--------|-----|-------------|
| `origin` | `https://github.com/Duke-Vascular-Informatics/pad-ler-pco-desc-report.git` | Full repository |

Personal branch (`gh api user --jq .login`), PR into `main`; never push directly to `main`.
