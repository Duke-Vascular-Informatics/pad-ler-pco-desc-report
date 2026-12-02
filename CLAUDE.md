# pad-ler-pco-desc-report — CLAUDE Instructions (Local Wrapper)

Shared baseline (applies first):

- `../CLAUDE.md`

## Local Overrides

- Report repo for [`pad-ler-pco-desc`](https://github.com/Duke-Vascular-Informatics/pad-ler-pco-desc)
  (patient-centered outcomes, PCO, after lower extremity revascularization in chronic limb-threatening ischemia). Built from
  `omop-report-template`. **Renders from result artifacts only; never gains a database
  dependency.** A query the report needs belongs in `pad-ler-pco-desc`'s
  `R/extract_report_inputs.R`.
- Input contract: `report_inputs/agg_*.csv` + `_report_config.yaml`, written by
  `pad-ler-pco-desc`'s extract step (copies of Strategus's own minCellCount-suppressed
  output) and shipped in the PRCC export archive. Required artifacts are listed in
  `R/report_dispatch.R` (it stops with the missing names if any are absent).
- Content (first run = low-hanging phenotypes): Figure 1 (CONSORT-style patient flow), Table 1 cohort flow, Table 2 horizon counts, then baseline; PRIMARY outcome tables = IPCW competing-risk cumulative incidence from `agg_cif.csv` (main text 30 d / 1 y / 3 y / 5 y + a headline weighted-vs-cohort-based comparison; supplements: 90 d, died-without-outcome, full comparison, censoring diagnostics; the cohort-based CohortIncidence tables are supplemental COMPARISON). Table 2 baseline by LER type (all / open incl.
  suprainguinal / endovascular only / hybrid / unspecified modality), Table 3 (30-day outcomes), Table 4 (deaths
  without the outcome), Supplemental S1 (CDM source + data queried + study period), S2-S3 (patients excluded for
  incomplete follow-up and their observed follow-up), S4 (documented follow-up by the system vs vascular surgery),
  S5-S8 (90/365-day outcomes and deaths without the outcome), Limitations. The text adapts to the export: exact first/last index dates, eligibility
  flow and competing-mortality tables appear only if the export carries `agg_index_dates.csv`, `agg_cohort_attrition.csv`
  and the composite outcomes (older exports fall back to calendar years and the old follow-up wording). Deferred outcomes are NOT reported:
  CV mortality, wound healing, functional-status decline, return to work, non-home
  discharge, related/unrelated readmission.
- Supplemental "Phenotype Definitions and Validation Status" table + a limitation bullet appear when the export has `agg_phenotype_status.csv`; chart-review PPV/sensitivity fill in when `agg_pco_validation.csv` is present (config carries phenotype version + fingerprint).
- **Dashboard:** `UpdateDashboard.R` (VS Code: Run Source) finds the newest archive in `prcc_data/` (then `export_data/`) by the run timestamp in its name, extracts to `reports/dashboard/export_<run>/` and builds `reports/dashboard/pco_outcomes_dashboard.html` via `R/build_dashboard.R` + `inst/dashboard/dashboard_template.html` (base R, no database; shows subgroups when the export has `agg_cif_subgroups.csv`).
- Table 2 comorbidity/medication rows are the most prevalent groups in the all-LER cohort,
  not a curated clinical list. Curate before manuscript use.
- Never present a render from the synthetic CDM as a result; `GenerateReport.R` prints a
  synthetic banner and the .docx carries one.
- IRB: Pro00119168. Repo is **public**: only code, the synthetic demo dashboard and documentation are committed; the real-data dashboard and report stay local. Never commit patient-level data or real PRCC result artifacts (`export_data/`, `prcc_data/`, `output/`, `reports/` stay gitignored); real-data dashboards and reports are not published.

### Version Control Routing

| Remote | URL | What to push |
|--------|-----|-------------|
| `origin` | `https://github.com/Duke-Vascular-Informatics/pad-ler-pco-desc-report.git` | Full repository |

Personal branch (`gh api user --jq .login`), PR into `main`; never push directly to `main`.
