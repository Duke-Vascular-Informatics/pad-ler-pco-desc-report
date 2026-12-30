# =============================================================================
# R/report_dispatch.R
#
# Dispatcher for pad-ler-pco-desc's report. GenerateReport.R sources this file and
# calls generate_report() once it has resolved a results directory and read
# _report_config.yaml. Reads ONLY report_inputs/agg_*.csv (Strategus's own
# minCellCount-suppressed output, copied by pad-ler-pco-desc's extract step); never
# touches a database.
#
# CONTENT (first run: low-hanging phenotypes only)
#   Table 1  Baseline characteristics by LER index type
#   Table 2  30-day outcomes by LER type;  Table S1/S2: 90-day and 365-day
#   Limitations
# DEFERRED outcomes (not in this run): cardiovascular mortality, wound healing,
# functional-status decline, return to work, non-home discharge, related/unrelated
# readmission split.
# =============================================================================

library(officer)
library(flextable)
library(ggplot2)
library(omopReportToolkit)

source("R/report_helpers.R")

# LER index cohorts, in display order (all, open, endovascular only, hybrid, unspecified).
TARGET_IDS <- c(9100301, 9100302, 9100303, 9100304, 9100305)

#' Render the manuscript Word report from extracted result artifacts.
#'
#' @param output_dir Directory to write the rendered .docx into.
#' @param model_dirs Unused (no per-model split); empty character vector.
#' @param report_inputs_dir Path to `report_inputs/`.
#' @param config Named list from `get_report_config()`.
#' @return Path to the rendered `.docx` file.
generate_report <- function(output_dir, model_dirs, report_inputs_dir, config) {

  rd <- function(f) read_if_exists(file.path(report_inputs_dir, f))
  cohort_count  <- rd("agg_cohort_count.csv")
  cohort_names  <- rd("agg_cohort_names.csv")
  cov_ref       <- rd("agg_covariate_ref.csv")
  t_binary      <- rd("agg_target_covariates.csv")
  t_continuous  <- rd("agg_target_covariates_continuous.csv")
  t_settings    <- rd("agg_target_settings.csv")
  ci_summary    <- rd("agg_incidence_summary.csv")
  ci_outcome    <- rd("agg_outcome_def.csv")
  ci_tar        <- rd("agg_tar_def.csv")
  # Optional (newer exports): eligibility flow, inclusion-rule names, exact first/last index dates.
  attrition_tbl <- rd("agg_cohort_attrition.csv")
  inclusion_tbl <- rd("agg_cohort_inclusion.csv")
  index_dates   <- rd("agg_index_dates.csv")
  exc_bins      <- rd("agg_excluded_followup_bins.csv")
  exc_summary   <- rd("agg_excluded_followup_summary.csv")
  vasc_fu       <- rd("agg_followup_vascular.csv")
  prior_obs     <- rd("agg_prior_observation.csv")
  pheno_status  <- rd("agg_phenotype_status.csv")  # phenotype groups + validation status (inst/phenotype_status.yaml)
  pheno_val     <- rd("agg_pco_validation.csv")    # chart-review results; absent until a validation round is scored and exported
  t1c           <- rd("agg_table1.csv")           # curated Table 1 (demographics + diabetes / ESRD / CAD / CLTI presentation)
  disp          <- rd("agg_index_disposition.csv") # discharge disposition of the index hospitalization (non-home discharge)
  los           <- rd("agg_index_los.csv")        # length of stay of the index hospitalization (perioperative outcome)
  cif           <- rd("agg_cif.csv")                 # PRIMARY outcome analysis (competing-risk cumulative incidence, IPCW)
  cif_diag      <- rd("agg_cif_diagnostics.csv")
  cif_set       <- rd("agg_cif_settings.csv")
  use_cif       <- !is.null(cif) && nrow(cif) > 0L
  cohort_est    <- use_cif && any(cif$estimator == "cohort")   # in-house cohort-based comparison that counts ALL deaths
  # Older exports named the 'no site/specialty' category after provider specialty only; same row, renamed.
  if (!is.null(vasc_fu)) vasc_fu$category[vasc_fu$category == "visits_specialty_not_recorded"] <- "visits_no_site_or_specialty"
  exc_available <- !is.null(exc_bins) && !is.null(exc_summary) && nrow(exc_summary) > 0L
  # CDM source metadata for Supplemental Table S1. Newer exports carry report_inputs/agg_database_meta_data.csv
  # (organisation-only holder); older ones only have the raw Strategus file next to report_inputs/, whose holder
  # field is reduced in build_cdm_source_table(), so both render safely.
  cdm_meta <- rd("agg_database_meta_data.csv")
  if (is.null(cdm_meta)) {
    cdm_meta <- read_if_exists(file.path(dirname(report_inputs_dir), "strategusOutput", "DatabaseMetaData", "database_meta_data.csv"))
  }
  required <- list(cohort_count = cohort_count, cohort_names = cohort_names, cov_ref = cov_ref,
                   t_binary = t_binary, t_settings = t_settings, ci_summary = ci_summary,
                   ci_outcome = ci_outcome, ci_tar = ci_tar)
  missing <- names(required)[vapply(required, is.null, logical(1))]
  if (length(missing)) stop("report_inputs/ is missing required artifact(s): ", paste(missing, collapse = ", "))

  # Prior-history exclusion ("new-onset") is read from the export itself (agg_outcome_def.csv's
  # clean_window), so the text always matches how THESE results were produced - an older export made
  # with clean_window = 0 everywhere is described as "any recorded occurrence", not as new-onset.
  # "<outcome> or death" composites (ids >= COMPOSITE_ID_FLOOR) exist only to count deaths without the outcome.
  ci_outcome_all <- ci_outcome
  ci_outcome     <- ci_outcome_all[ci_outcome_all$outcome_cohort_definition_id < COMPOSITE_ID_FLOOR, ]
  has_composites <- nrow(ci_outcome_all) > nrow(ci_outcome)

  cw <- suppressWarnings(as.numeric(ci_outcome$clean_window))
  names(cw) <- short_outcome_name(ci_outcome$outcome_name)
  new_onset <- any(cw > 0, na.rm = TRUE)
  chronic_names <- names(cw)[cw >= 3650]
  acute_names   <- names(cw)[cw > 0 & cw < 3650]
  none_names    <- names(cw)[cw == 0]

  # Study period: derived from the export (no calendar restriction is applied by the analysis).
  data_through <- if (!is.null(cdm_meta) && "max_obs_period_end_date" %in% names(cdm_meta)) as.character(cdm_meta$max_obs_period_end_date[1]) else NA_character_
  # Eligibility: does THIS export's all-LER cohort carry the >=365-day follow-up-or-death rule? (older exports do not)
  fu_rule <- if (!is.null(inclusion_tbl)) inclusion_tbl[inclusion_tbl$cohort_definition_id == TARGET_IDS[1] & grepl("365-day follow-up", inclusion_tbl$name), ] else NULL
  fu_required <- !is.null(fu_rule) && nrow(fu_rule) > 0L
  n_fu_excluded <- NA
  if (fu_required && !is.null(attrition_tbl)) {
    a <- attrition_tbl[attrition_tbl$cohort_definition_id == TARGET_IDS[1] & attrition_tbl$mode_id == 1, ]
    a <- a[order(a$rule_sequence), ]
    k <- match(fu_rule$rule_sequence[1], a$rule_sequence)
    if (!is.na(k) && k > 1L) n_fu_excluded <- suppressWarnings(as.numeric(a$person_count[k - 1L]) - as.numeric(a$person_count[k]))
  }
  idx_dates_all <- if (!is.null(index_dates)) index_dates[index_dates$cohort_id == TARGET_IDS[1], ] else NULL
  period <- describe_study_period(derive_index_years(t_binary, cov_ref, t_settings, cohort_count, TARGET_IDS[1]), data_through,
                                  dates = idx_dates_all, fu_required = fu_required, n_excluded = n_fu_excluded)
  if (fu_required && exc_available) {
    vasc_methods <- ""
    if (!is.null(vasc_fu)) {
      has_site <- "vascular_care_site_patterns" %in% names(vasc_fu) && nzchar(unique(vasc_fu$vascular_care_site_patterns)[1])
      vasc_methods <- if (has_site) paste(
        " Using documented visits, loss to follow-up is further split into loss by the system (no documented visit after the index procedure) and loss by the vascular surgery team",
        "(visits documented, none at a vascular surgery clinic or service). A visit is attributed to vascular surgery by its care site, because the provider table of the source CDM is empty:",
        "the Duke vascular surgery outpatient clinics (Brier Creek, Duke Vascular Specialists Raleigh, DRH Vascular Clinic, Duke Clinic Vascular Surgery) and the inpatient vascular surgery service (IP Vascular Virtual) count;",
        "vascular laboratory ultrasound sites and interventional radiology sites do not (Supplemental Table S4).") else
        " Using documented visits, loss to follow-up is further split into loss by the system (no documented visit after the index procedure) and loss by the vascular surgery team (visits documented, none with a vascular surgery provider) in Supplemental Table S4."
    }
    period$follow_up <- paste(period$follow_up, "Patient flow, including the patients excluded for incomplete follow-up, is shown in Figure 1. The number of patients excluded, by index procedure type, and their observed follow-up (separating patients still under observation at the data cut-off from those lost before it) are given in Supplemental Tables S2 and S3.", vasc_methods)
  }

  # Minimum prior observation required at index: recorded in _report_config.yaml by newer exports; older ones used 365.
  prior_days <- suppressWarnings(as.integer(config$min_prior_observation_days %||% 365L))
  no_prior_req <- !is.na(prior_days) && prior_days == 0L
  # Mortality follow-up (study-team decision 2026-11-20): complete death capture is ASSUMED up to a data-driven coverage date, and the
  # death cohorts of the cohort-based comparison are rebuilt from the death table (hand-authored SQL). Both are recorded in the export.
  mort_cov <- use_cif && !is.null(cif_set) && any(cif_set$setting == "mortality_follow_up" & cif_set$value == "coverage_date")
  grace_d <- suppressWarnings(as.integer(sub(" .*", "", if (!is.null(cif_set)) cif_set$value[cif_set$setting == "death_grace_days"][1] else NA)))
  grace_txt  <- if (!is.na(grace_d) && grace_d > 0) paste0(", or a death recorded within ", grace_d, " days (", round(grace_d / 30.4), " months) after the observation period ended")  else ""
  grace_txt2 <- if (!is.na(grace_d) && grace_d > 0) paste0("; a death recorded within ", grace_d, " days after observation ended is counted as an observed competing death (died without the outcome), assuming no unrecorded outcome in that interval, while a later death leaves the patient censored") else "; a death recorded after observation ended is not used for them"
  death_cov_date <- if (mort_cov) cif_set$value[cif_set$setting == "death_coverage_date"][1] else NA_character_
  # CLTI restriction (2026-11-19): present when the all-LER cohort carries a "CLTI: ..." inclusion rule.
  clti <- !is.null(inclusion_tbl) && any(inclusion_tbl$cohort_definition_id == TARGET_IDS[1] & grepl("^CLTI", inclusion_tbl$name))
  # Size of the group with little/no prior observation (all-LER), from agg_prior_observation.csv when the export has it.
  po_sentence <- "The size of this group is not reported in this export."
  # Supplemental number of the prior-observation table: it is appended last (after S1, S2-S3, S4), so the earlier
  # hard-coded S-references in the Methods stay valid.
  s_po <- 1L + (if (exc_available) 2L else 0L) + (if (exc_available && !is.null(vasc_fu)) 1L else 0L) + 1L
  if (!is.null(prior_obs)) {
    an_all <- suppressWarnings(as.numeric(cohort_count$cohort_subjects[cohort_count$cohort_id == TARGET_IDS[1]][1]))
    lt <- prior_obs_lt365(prior_obs, TARGET_IDS[1])
    b0 <- suppressWarnings(as.numeric(prior_obs$n_subjects[prior_obs$cohort_id == TARGET_IDS[1] & prior_obs$band == PRIOR_OBS_BANDS[1]]))
    po_sentence <- if (!is.na(lt) && !is.na(an_all) && an_all > 0)
      sprintf("In this cohort %s of %s analyzed patients (%.1f%%) had fewer than 365 days of observation before the index procedure%s (see Supplemental Table S%d).",
              format(lt, big.mark = ","), format(an_all, big.mark = ","), 100 * lt / an_all,
              if (length(b0) == 1L && !is.na(b0) && b0 >= 5) sprintf(", %s of them none (the index date was the first day of observation)", format(b0, big.mark = ",")) else "", s_po)
    else sprintf("The size of this group is partly suppressed (small cells); see Supplemental Table S%d.", s_po)
  }

  n_of <- function(id) cohort_count$cohort_subjects[cohort_count$cohort_id == id][1]
  tar_label <- function(id) {
    r <- ci_tar[ci_tar$tar_id == id, ][1, ]
    sprintf("days %s to %s after the index procedure", r$tar_start_offset, r$tar_end_offset)
  }
  tar_id_for <- function(end_day) ci_tar$tar_id[ci_tar$tar_end_offset == end_day][1]

  project_name <- config$project_name %||% "pad-ler-pco-desc"
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  report_base <- paste(project_name, "report", format(Sys.Date(), "%Y%m%d"), sep = "_")
  report_file <- file.path(output_dir, paste0(report_base, ".docx"))
  i <- 1
  while (file.exists(report_file)) { i <- i + 1; report_file <- file.path(output_dir, paste0(report_base, "_", i, ".docx")) }

  doc <- officer::read_docx()
  h <- new.env(); h$any_heading_written <- FALSE

  doc <- officer::body_add_fpar(doc, officer::fpar(make_doc_run(
    if (clti) "Outcomes After Lower Extremity Revascularization for Chronic Limb-Threatening Ischemia: Open, Endovascular, and Hybrid Procedures"
    else "Perioperative Complications After Lower Extremity Revascularization: Open, Endovascular, and Hybrid Procedures",
    bold = TRUE, font_size = 14)))
  doc <- officer::body_add_fpar(doc, officer::fpar(make_doc_run(sprintf("Generated %s", format(Sys.Date(), "%Y-%m-%d")), font_size = 9)))
  if (!is.null(config$cdm_database_name)) {
    doc <- officer::body_add_fpar(doc, officer::fpar(make_doc_run(sprintf("CDM: %s", config$cdm_database_name), font_size = 9)))
    if (grepl("synth", config$cdm_database_name, ignore.case = TRUE)) {
      doc <- officer::body_add_fpar(doc, officer::fpar(make_doc_run(
        "Synthetic OMOP CDM - for pipeline validation only; NOT a clinical finding.", bold = TRUE, font_size = 9.5)))
    }
  }
  doc <- officer::body_add_par(doc, "", style = "Normal")

  # -- Executive Summary ----------------------------------------------------------
  doc <- add_doc_heading(doc, "Executive Summary", level = 1, heading_env = h)
  doc <- add_doc_paragraph(doc, sprintf(paste0(
    "This descriptive report characterizes %s adults ", if (clti) "with chronic limb-threatening ischemia (CLTI) " else "",
    "undergoing a first lower extremity revascularization (LER) ",
    "and the ", if (clti) "clinician-centered outcomes (perioperative complications, amputation and death) " else "perioperative and early post-operative complications ", "that follow. By index procedure type, %s were ",
    "open (infrainguinal or suprainguinal), %s endovascular only, %s hybrid (open and endovascular on the same day), ",
    "and %s had only non-specific limb-revascularization codes and could not be classified. Outcomes are ",
    if (use_cif) "reported as cumulative incidence: perioperative complications within 30 days, and amputation, chronic pain, impaired ambulation, repeat revascularization, readmission and death at 30 days, 90 days, 1, 3 and 5 years." else "reported as the number of patients with at least one event within 30, 90, and 365 days.",
    if (clti) " Patient-centered outcomes (pain, wound status, mobility, independence and quality of life) are not yet reported in this version." else ""),
    suppress_display(n_of(TARGET_IDS[1])), suppress_display(n_of(TARGET_IDS[2])), suppress_display(n_of(TARGET_IDS[3])),
    suppress_display(n_of(TARGET_IDS[4])), suppress_display(n_of(TARGET_IDS[5]))))

  # -- Methods --------------------------------------------------------------------
  doc <- add_doc_heading(doc, "Methods", level = 1, heading_env = h)
  doc <- add_doc_heading(doc, "Data Source and Study Period", level = 2, heading_env = h)
  doc <- add_doc_paragraph(doc, paste0(
    "Data were queried from an institutional OMOP Common Data Model",
    if (!is.null(cdm_meta) && "cdm_version" %in% names(cdm_meta)) paste0(" (CDM version ", cdm_meta$cdm_version[1],
      if ("vocabulary_version" %in% names(cdm_meta)) paste0("; vocabulary ", cdm_meta$vocabulary_version[1]) else "", ")") else "",
    " held by ", .cdm_holder_org(if (!is.null(cdm_meta) && "cdm_holder" %in% names(cdm_meta)) cdm_meta$cdm_holder[1] else NA_character_), ". ",
    period$index, " The CDM's observation data extend through ", period$data_through, ". ", period$follow_up,
    " Source and CDM release dates and the other tables read are listed in Supplemental Table S1."))
  doc <- add_doc_heading(doc, "Study Population", level = 2, heading_env = h)
  doc <- add_doc_paragraph(doc, paste(
    "The index event was a patient's first recorded open or endovascular lower extremity revascularization, age >= 18",
    if (no_prior_req) "and with no minimum prior observation, so patients not previously known to the health system who present and are taken to the operating room on the day of presentation are included. 'First' means the first procedure recorded in the data."
    else sprintf("and with >= %d days of prior observation.", prior_days),
    if (clti) "Only patients with chronic limb-threatening ischemia (CLTI) were included, defined as a recorded diagnosis of ischemic rest pain or ischemic tissue loss (ischemic ulcer or gangrene) from 365 days before through the index date (SNOMED concept sets from the local phenotype catalog; no Rutherford or WIfI staging is available in the CDM)." else "",
    "Open procedures combine the infrainguinal (OLER) and suprainguinal",
    "(SUPRA-OLER) concept sets; endovascular procedures use the ELER concept set (all [DVI] ATLAS concept sets).",
    "Patients were classified by the procedure codes on the index day as open, endovascular only, or hybrid (both",
    "open-specific and endovascular-specific codes). Three SNOMED umbrella codes (lower limb, foot and toe",
    "revascularization) appear in both the open and endovascular concept sets and were treated as non-specific:",
    "patients whose index day carried only these codes are reported as 'Unspecified modality'."))
  doc <- add_doc_heading(doc, "Outcomes", level = 2, heading_env = h)
  outs <- unique(short_outcome_name(ci_outcome$outcome_name))
  doc <- add_doc_paragraph(doc, paste0(
    "Outcomes: ", paste(outs, collapse = "; "), ". Each patient counts once per window (at least one event in ",
    tar_label(tar_id_for(30)), ", ", tar_label(tar_id_for(90)), ", or ", tar_label(tar_id_for(365)),
    if (use_cif) paste0(" and 3 and 5 years after the index procedure). Results are organized by outcome. Perioperative complications (myocardial infarction, stroke, heart failure, venous thromboembolism, surgical site infection, wound dehiscence) are reported at 30 days only; ",
                        "major and minor amputation, chronic pain, impaired ambulation, repeat revascularization (re-intervention), inpatient readmission and death are reported at 30 days, 90 days, 1, 3 and 5 years; depression is in the supplement.", if (!is.null(los)) " Length of stay and non-home discharge (the discharge disposition of the index hospitalization) are also reported as perioperative outcomes." else "", " Day 0 (the index procedure) is excluded. A surgical site infection or wound dehiscence first diagnosed after a later major operation (another revascularization, a major amputation or major surgery elsewhere in the body) does not count. Outcome concept sets are the authoritative [DVI] ATLAS definitions.")
    else "), and, where the data allow, within 3 and 5 years in the supplemental tables (analyzed in cohorts that require that much follow-up, or death). Day 0 (the index procedure) is excluded. Outcome concept sets are the authoritative [DVI] ATLAS definitions."))
  if (new_onset) {
    doc <- add_doc_paragraph(doc, paste0(
      "Outcomes are new-onset events. A patient with a prior occurrence of the outcome is removed from that outcome's at-risk ",
      "population: for ", paste(tolower(chronic_names), collapse = ", "), " any recorded history in the available observation period excludes the patient; ",
      "for ", paste(tolower(acute_names), collapse = ", "), " an occurrence in the prior ", unique(cw[acute_names])[1],
      " days excludes the patient (a later event after a longer event-free interval counts as new). ",
      "No prior-history exclusion is applied to ", paste(tolower(none_names), collapse = ", "),
      ", which are terminal or recurrent by definition. The at-risk denominator therefore differs by outcome and is shown in every cell."))
  }
  if (has_composites) {
    doc <- add_doc_paragraph(doc, paste0(
      "Death is a competing event. For every outcome except death itself, the report also gives the number of patients who died ",
      "within the window without having had the outcome (patients with the outcome or death, minus patients with the outcome, on the ",
      "same at-risk population). Patients who neither had the outcome nor died are the remainder; because eligibility required complete ",
      "follow-up or death, none of them is lost to follow-up within 365 days."))
  }
  doc <- add_doc_heading(doc, "Statistical Methods", level = 2, heading_env = h)
  if (use_cif) {
    bs <- if (!is.null(cif_set)) cif_set$value[cif_set$setting == "bootstrap_resamples"][1] else "NA"
    doc <- add_doc_paragraph(doc, paste0(
      "Primary analysis. For each outcome and horizon (30 days, 1, 3 and 5 years) we estimated cumulative incidence in a population of patients indexed early enough to be observable to that horizon (an administrative restriction that does not depend on the outcome). ",
      "Death was handled as a competing event: for every outcome we report the cumulative proportion with the outcome, the proportion who died without it, and the remainder who were alive and outcome-free; ",
      "for all-cause mortality the outcome is death. Loss to follow-up (end of the observation period before the horizon in a patient with no recorded death", grace_txt, ") was handled with inverse-probability-of-censoring weights: ",
      "a Cox model of the hazard of being lost, using age, sex, race, index year, procedure type, prior observation, and recent utilization (visits and distinct diagnoses in the year before the index procedure), ",
      "gave each patient with a fully observed status a weight equal to the inverse of the probability of remaining observed to their event time or the horizon (weights truncated at the 99th percentile). ",
      "Estimates are the weighted cumulative proportions; 95% confidence intervals are percentile bootstrap intervals (", bs, " resamples of patients, censoring models refitted each time). ",
      "For repeat revascularization, a major amputation recorded before the repeat procedure is a second competing event (the limb is no longer at risk), reported as the proportion with major amputation without a repeat procedure; where the export lacks that column it is omitted. ",
      "The same estimator without covariates (Aalen-Johansen) and the cohort-based analysis (patients with at least that much follow-up, or who died, analyzed as a complete-case cohort) are reported for comparison. ",
      if (mort_cov) paste0("All-cause mortality is followed differently from the other outcomes: we ASSUMED that death capture is complete up to a coverage date, ", death_cov_date,
        ", which is the latest death recorded among the study patients (a data-driven choice: cohort deaths per quarter were steady up to that date, with no fall-off). Every patient is followed for death to that date, so for mortality there is no censoring at the end of the observation period and no weighting; deaths are taken from the death table, which is not limited to observation periods (about half of first-year deaths are recorded after the last observation period ends). ",
        "The other outcomes are censored at the end of the observation period, because their events are only recorded during observation", grace_txt2, ".")
      else "A death recorded after the end of the observation period counts for the mortality outcome (the death table is not limited to the observation period) but not for the other outcomes, whose status after the observation period is unknown."))
  }
  doc <- add_doc_paragraph(doc, sprintf(paste(
    "Analysis is descriptive: counts, proportions, and means with standard deviations; no hypothesis testing.",
    "Outcome counts below %d are suppressed ('<%d'). Baseline-characteristic rows are reported only when the count is at",
    "least %d and the prevalence in that group is at least 1%%; otherwise the cell shows 'n/r' (not reported), which",
    "means the true value may be anywhere from zero up to just under 1%% of the group."),
    SMALL_CELL_THRESHOLD, SMALL_CELL_THRESHOLD, SMALL_CELL_THRESHOLD))

  # -- Table 1: cohort flow (newer exports) ----------------------------------------
  tnum <- 0L
  next_table <- function() { tnum <<- tnum + 1L; tnum }
  # -- Table 1: patient characteristics (curated; demographics as in pad-amp-nhd-val plus diabetes, ESRD, CAD, CLTI presentation) -------------------
  if (!is.null(t1c)) {
    doc <- add_doc_heading(doc, sprintf("Table %d. Patient Characteristics by Index Procedure Type", next_table()), level = 1, heading_env = h)
    doc <- add_doc_caption(doc, "", paste("Eligible patients with CLTI undergoing a first lower extremity revascularization. Age at the index date; sex, race and ethnicity from the person record (race and ethnicity are separate fields, so the two sections each sum to 100%).",
      "Comorbidities are recorded on or before the index date anywhere in the patient's available history, so patients with little prior observation have little recorded history and the prevalences are minimums:",
      "diabetes mellitus ([DVI] Diabetes Mellitus concept set); end-stage renal disease or dialysis dependence ([DVI] Dialysis-dependent ESRD: end-stage renal disease conditions and the observation of dependence on dialysis); coronary artery disease ([DVI] Coronary Artery Disease: coronary arteriosclerosis).",
      "CLTI presentation is the diagnosis that qualified the patient (tissue loss = ischemic ulcer, ischemic gangrene or gangrenous disorder; rest pain = ischemic rest pain), recorded from 365 days before through the index date; a patient can have both.",
      "Cells show n (% of the column); '<5' = suppressed small count; n/r = not reported."))
    t1tab <- build_table1_curated(t1c, cohort_names, TARGET_IDS)
    doc <- flextable::body_add_flextable(doc, build_generic_table(t1tab, col_widths = c(3.0, rep(0.9, ncol(t1tab) - 1))))
  }

  # -- Figure 1: CONSORT-style patient flow (needs the follow-up eligibility rule in the export) ----
  if (!is.null(attrition_tbl) && !is.null(inclusion_tbl)) {
    consort_png <- build_consort_figure(attrition_tbl, inclusion_tbl, cohort_count, cohort_names, TARGET_IDS,
                                        exc_summary = if (exc_available) exc_summary else NULL, vf = vasc_fu, prior_days = prior_days)
    if (!is.null(consort_png)) {
      doc <- add_doc_heading(doc, "Figure 1. Patient Flow", level = 1, heading_env = h)
      doc <- add_doc_caption(doc, "",
        paste("CONSORT-style flow of first lower extremity revascularizations (LER). Patients alive with less than 365 days of observation after the index",
              "procedure are excluded; those whose observation ended within the final window before the data cut-off are shown separately from those lost earlier,",
              "and loss is split into the system (no documented visit) and the vascular surgery team (visits documented, none at a vascular surgery clinic or service), as in",
              "Supplemental Tables S2-S4.", sprintf("Counts below %d are suppressed ('<%d'), so the sub-groups of the excluded box may not sum to its total.", SMALL_CELL_THRESHOLD, SMALL_CELL_THRESHOLD)))
      doc <- officer::body_add_img(doc, consort_png, width = 6.3, height = 7.2)
    }
  }
  if (!is.null(attrition_tbl) && !is.null(inclusion_tbl)) {
    flow <- build_flow_table(attrition_tbl, inclusion_tbl, TARGET_IDS[1], prior_days)
    if (!is.null(flow)) {
      doc <- add_doc_heading(doc, sprintf("Table %d. Cohort Flow", next_table()), level = 1, heading_env = h)
      doc <- add_doc_caption(doc, "",
        paste("Eligibility steps for the all-LER cohort, from Strategus's cohort attrition. The final step keeps patients with",
              "at least 365 days of observation after the index procedure, or who died within 365 days of it. Final cohort sizes by",
              "index procedure type: ", paste(sprintf("%s %s", short_target_name(cohort_names$cohort_name[match(TARGET_IDS[-1], cohort_names$cohort_definition_id)]),
                                                     vapply(TARGET_IDS[-1], function(i) suppress_display(n_of(i)), character(1))), collapse = "; "), "."))
      doc <- flextable::body_add_flextable(doc, build_generic_table(flow, col_widths = c(3.9, 1.3, 1.3)))
    }
  }
  # Patients analyzed by follow-up horizon (needs the 3-/5-year cohorts in the export).
  hz <- build_horizon_counts_table(cohort_count, cohort_names, TARGET_IDS)
  if (!is.null(hz)) {
    doc <- add_doc_heading(doc, sprintf("Table %d. Patients Analyzed by Follow-up Horizon", next_table()), level = 1, heading_env = h)
    doc <- add_doc_caption(doc, "",
      paste("Eligible = first LER in patients with CLTI before the follow-up rule (analyzed 1-year cohort plus those excluded for incomplete follow-up).",
            "Each longer horizon keeps only patients with at least that many years of observation after the index procedure, or who died within that time;",
            "the groups are nested. These are the populations of the cohort-based comparison tables for 3 and 5 years (the primary analysis instead keeps every patient observable to the horizon and weights for loss). Patients who are alive but",
            "were indexed too recently, or were lost, before the horizon are not analyzed at it, so long-horizon results describe patients who remained observable.",
            "'<5' = suppressed small count."))
    doc <- flextable::body_add_flextable(doc, build_generic_table(hz, col_widths = c(3.2, rep(0.76, ncol(hz) - 1))))
  }

  # -- Baseline characteristics ------------------------------------------------------
  # Most-prevalent baseline conditions/medications from Characterization (not curated). With the curated Table 1 present it moves to the supplement.
  add_baseline_prevalent <- function(doc, title, level) {
    t1 <- build_table1_by_ler_type(t_binary, t_continuous, cov_ref, t_settings, cohort_count, cohort_names, TARGET_IDS)
    no_meds <- isTRUE(attr(t1, "no_medications"))
    doc <- add_doc_heading(doc, title, level = level, heading_env = h)
    doc <- add_doc_caption(doc, "",
      paste("Characteristics on or before the index date (conditions: 365 days prior).",
            if (no_prior_req) "Patients with little or no prior observation have little or no recorded history, so baseline conditions and medications are underestimated for them." else "",
            "Comorbidity rows are the most prevalent groups in the all-LER cohort, not a curated clinical list (the curated characteristics are in Table 1).",
            "n/r = not reported (count <5 or prevalence <1% in that group).",
            if (no_meds) paste("No medication rows are shown: this export contains no drug-era covariates, so medication use could not",
                               "be described (the analysis requested drug-group covariates; the source drug_era table may be empty).") else
              "Medication rows are the most prevalent drug groups, not a curated list."))
    flextable::body_add_flextable(doc, build_generic_table(t1, col_widths = c(2.4, rep(0.9, ncol(t1) - 1))))
  }
  if (is.null(t1c)) doc <- add_baseline_prevalent(doc, sprintf("Table %d. Baseline Characteristics by Index Procedure Type", next_table()), 1)

  # -- Outcome tables ------------------------------------------------------------------
  # Long horizons (3 y = 1095 d, 5 y = 1825 d) use their own long-follow-up cohorts (id + 70 / + 80): patients with that much
  # follow-up, or who died within it. Present only in newer exports.
  targets_for <- function(end_day) if (end_day == 1095) TARGET_IDS + 70 else if (end_day == 1825) TARGET_IDS + 80 else TARGET_IDS
  long_ok <- function(end_day) { tid <- tar_id_for(end_day); !is.na(tid) && any(ci_summary$TAR_ID == tid & ci_summary$TARGET_COHORT_DEFINITION_ID %in% targets_for(end_day)) }
  horizons <- c(90, 365, Filter(long_ok, c(1095, 1825)))
  horizon_label <- function(w) if (w == 1095) "3 Years" else if (w == 1825) "5 Years" else sprintf("%d Days", w)
  add_incidence <- function(doc, end_day, title, caption, value = "outcome", heading_level = 1) {
    doc <- add_doc_heading(doc, title, level = heading_level, heading_env = h)
    doc <- add_doc_caption(doc, "", if (end_day >= 1095) paste(caption, sprintf("Each column is the cohort with at least %d days (%d years) of follow-up after the index procedure, or who died within that time, so it is smaller than the 1-year cohort (Table on patients analyzed by horizon). Patients indexed too recently, or lost to follow-up, before that time are not included.", end_day, end_day %/% 365L)) else caption)
    ti <- build_incidence_table(ci_summary, ci_outcome_all, cohort_names, targets_for(end_day), tar_id_for(end_day), value = value)
    flextable::body_add_flextable(doc, build_generic_table(ti, col_widths = c(1.9, rep(0.95, ncol(ti) - 1))))
  }
  out_cap <- paste0("Cell = patients with >= 1 event / patients at risk (percent). '<5' = suppressed small count.",
                    if (new_onset) " At-risk N differs by outcome because patients with a prior occurrence of that outcome are excluded." else "",
                    if (fu_required) " Every patient has complete 365-day follow-up or died within it." else "")
  died_cap <- paste("Patients who died within the window WITHOUT having had the outcome / patients at risk (percent): patients with the outcome or",
                    "death minus patients with the outcome. Together with the outcome table, the remainder of each at-risk group neither had",
                    "the outcome nor died. '<5' = suppressed small count; 'n/a' = the outcome count itself is suppressed, so the difference cannot be given.")
  cif_horizons <- if (use_cif) sort(unique(cif$horizon_days)) else integer(0)
  cif_cap <- paste0("Cell = cumulative incidence at the horizon, percent (95% bootstrap confidence interval) [N = patients at risk]. ",
                    "Loss to follow-up is handled with inverse-probability-of-censoring weights and death is a competing event (see Methods), ",
                    "so a patient who died without the outcome is not counted as event-free. '<5 events' = suppressed small count.",
                    if (new_onset) " N differs by outcome because patients with a prior occurrence of that outcome are excluded." else "")
  if (use_cif) {
    # Organised BY OUTCOME (study-team decision 2026-11-21): perioperative complications at 30 days only; the long-term outcomes across all windows.
    win_all <- intersect(OUTCOME_WINDOWS, cif_horizons)
    oname <- function(oid) short_outcome_name(ci_outcome_all$outcome_name[match(oid, ci_outcome_all$outcome_cohort_definition_id)][1])
    wcap <- paste0(" Each time window uses the patients who were indexed at least that long before the end of the data, so N falls with the window (longer windows describe earlier procedures).")
    t_out30 <- next_table()
    doc <- add_doc_heading(doc, sprintf("Table %d. Perioperative Complications Within 30 Days by Index Procedure Type", t_out30), level = 1, heading_env = h)
    doc <- add_doc_caption(doc, "", paste0(cif_cap, " Perioperative complications are reported at 30 days only.",
      if (!is.null(disp)) " Non-home discharge is not a cumulative-incidence estimate: it is the percent of patients with a known discharge disposition (Wilson 95% CI) who were discharged to a non-home destination from the index hospitalization, including in-hospital death (the second row excludes patients who died during the stay); patients with an unknown disposition are not in the denominator." else ""))
    ti <- build_cif_table(cif, ci_outcome_all, cohort_names, TARGET_IDS, 30, outcome_ids = PERIOP_IDS)
    if (!is.null(disp)) ti <- rbind(ti, periop_nhd_rows(disp, cohort_names, TARGET_IDS, names(ti)[-1]))
    doc <- flextable::body_add_flextable(doc, build_generic_table(ti, col_widths = c(1.6, rep(1.0, ncol(ti) - 1))))
    if (!is.null(los)) {
      doc <- add_doc_heading(doc, sprintf("Table %d. Perioperative Outcome: Length of Stay of the Index Hospitalization", next_table()), level = 1, heading_env = h)
      doc <- add_doc_caption(doc, "", paste("Length of stay is the time from admission to discharge of the inpatient stay (visit type Inpatient Visit) that contains the index date; overlapping inpatient visits are merged, and a same-day stay is 0 days.",
        "Patients with no inpatient visit around the index date (for example same-day procedures) are counted separately and are not included in the length-of-stay statistics. All eligible CLTI first-LER patients are included (follow-up is not needed for this outcome).",
        "Length of stay is not censored at death, so an in-hospital death ends the stay. It depends on how the source system records visits (a transfer recorded as separate, non-overlapping visits is not merged). n/r = not reported (fewer than 5 stays); '<5' = suppressed small count."))
      lt <- build_los_table(los, cohort_names, TARGET_IDS)
      doc <- flextable::body_add_flextable(doc, build_generic_table(lt, col_widths = c(2.6, rep(0.95, ncol(lt) - 1))))
    }
    if (!is.null(disp)) {
      doc <- add_doc_heading(doc, sprintf("Table %d. Discharge Disposition of the Index Hospitalization", next_table()), level = 1, heading_env = h)
      doc <- add_doc_caption(doc, "", paste("Disposition of the inpatient stay containing the index date (the discharging visit is the one with the latest end date). Home = discharged to home or self-care or to home health (UB-04 codes 01 and 06, CMS place of service Home, and their mapped concepts, or a home source code such as HO, HH, HM, AM or HOME;",
        "a home source code overrides a conflicting concept). Non-home = any other known destination (facility, rehabilitation, hospice, or death during the stay). Unknown or unmapped dispositions are in neither group. The definition follows pad-amp-nhd-val. '<5' = suppressed small count."))
      dt <- build_disposition_table(disp, cohort_names, TARGET_IDS)
      doc <- flextable::body_add_flextable(doc, build_generic_table(dt, col_widths = c(3.1, rep(0.9, ncol(dt) - 1))))
    }
    for (oid in LONGTERM_IDS) {
      if (!any(cif$outcome_id == oid)) next
      doc <- add_doc_heading(doc, sprintf("Table %d. %s: Cumulative Incidence by Time Window and Index Procedure Type", next_table(), oname(oid)), level = 1, heading_env = h)
      doc <- add_doc_caption(doc, "", paste0(cif_cap, wcap, if (oid == MORTALITY_OUTCOME_ID) paste0(" Death is followed to ", if (mort_cov) death_cov_date else "the end of observation", if (mort_cov) " on the assumption of complete death capture (see Limitations); mortality is not weighted." else ".") else ""))
      ti <- build_cif_outcome_table(cif, ci_outcome_all, cohort_names, TARGET_IDS, oid, win_all)
      doc <- flextable::body_add_flextable(doc, build_generic_table(ti, col_widths = c(1.1, rep(1.1, ncol(ti) - 1))))
    }
    cmp_h <- intersect(c(365, 1095, 1825), cif_horizons)
    if (length(cmp_h) > 0L) {
      doc <- add_doc_heading(doc, sprintf("Table %d. Long-Term Outcomes: Weighted Versus Cohort-Based Estimates (All LER)", next_table()), level = 1, heading_env = h)
      doc <- add_doc_caption(doc, "", paste("IPCW (primary): weighted competing-risk cumulative incidence. Without covariates: the same estimator with unweighted censoring (Aalen-Johansen), which assumes loss to follow-up is unrelated to patient characteristics.",
        if (cohort_est) paste("Cohort-based: complete-case analysis of the patients with at least that much follow-up (at least 1 year for horizons up to 1 year), or who died within it, as events / patients at risk. All deaths are counted, read from the death table whether or not they fall inside an observation period.",
          "Patients lost while alive are dropped but patients who died are kept, so this design tends to OVERSTATE mortality relative to following everyone (the weighted estimate), and for other outcomes it can differ when loss to follow-up is related to the outcome.")
        else "Cohort-based: patients with at least that much follow-up (or who died) analyzed as a complete-case cohort, events / patients at risk; it drops patients lost before the horizon, so it can differ when loss to follow-up is related to the outcome.",
        if (cohort_est) NULL else "Mortality caution: the cohort-based tables use CohortIncidence, which ends each patient's time at risk at the end of their observation period, so a death recorded after observation ended is never counted. Because about half of first-year deaths are recorded after observation ends, the cohort-based mortality (and the 'died without the outcome' tables) understate mortality; the weighted analysis reads the death table directly and is not affected.",
        "The full comparison is in the Supplemental Tables."))
      cmp <- build_estimator_comparison(cif, ci_summary, ci_outcome_all, ci_tar, cmp_h, TARGET_IDS[1], outcome_ids = LONGTERM_IDS)
      doc <- flextable::body_add_flextable(doc, build_generic_table(cmp, col_widths = c(1.5, 0.7, 1.4, 1.5, 1.6)))
    }
  } else {
  t_out30 <- next_table()
  doc <- add_incidence(doc, 30, sprintf("Table %d. %sOutcomes Within 30 Days by Index Procedure Type", t_out30, if (clti) "Clinician-Centered " else ""), out_cap)
  if (has_composites) {
    doc <- add_incidence(doc, 30, sprintf("Table %d. Deaths Without the Outcome Within 30 Days", next_table()), died_cap, value = "died_without")
  }
  }

  # -- Limitations -----------------------------------------------------------------
  doc <- add_doc_heading(doc, "Limitations and Interpretation", level = 1, heading_env = h)
  for (txt in c(
    if (new_onset) "New-onset status depends on how much history each patient has: prior history is only seen within the patient's observation period, so a condition diagnosed elsewhere or before observation began can still be counted as new. After a washout, an event that recurs after more than the washout interval is counted as new, and patients excluded for prior history are not described." else
    "Outcomes are any recorded occurrence of the condition or event in the window, not new-onset events: no prior-history exclusion was applied in this export, so patients who already had the condition before the index procedure (for example heart failure, depression, chronic pain, impaired ambulation, or a prior myocardial infarction) can be counted from a recurring diagnosis code. Rates for chronic conditions should be read as 'any recorded in the window', not as incidence.",
    "Readmission is any inpatient visit starting on day 1 or later after the index procedure; a visit that is a split or transfer of the index stay (depending on the site's visit rollup) may be counted, so readmission may be overestimated, and it is not cause-specific.",
    "Repeat revascularization does not distinguish planned staged procedures from unplanned reinterventions.",
    if (fu_required) "Only patients with complete 365-day follow-up, or who died within 365 days, are analyzed: patients lost to follow-up while alive before day 365 are excluded, which can bias results if loss to follow-up is related to the outcome, and the cohort is limited to patients indexed at least one year before the end of the data. Death is reported as a competing event; outcome percentages are proportions of patients at risk, not time-to-event estimates (no Kaplan-Meier or cumulative incidence function accounting for timing was computed)." else
    "Incidence is not censored at death or end of observation, which matters most for the 365-day window.",
    "Open and endovascular classification depends on procedure coding on the index day; patients with only non-specific umbrella codes are reported separately and hybrid procedures staged on different days are classified by the first procedure only.",
    if (!is.null(vasc_fu)) "Follow-up by the system and by vascular surgery is judged from documented visits and the care site of each visit (the source CDM has no provider data). Attribution to vascular surgery is a proxy: a visit at a vascular clinic may not be with a surgeon, a vascular surgeon seen at another site is missed, vascular-laboratory ultrasound visits are not counted, and visits with no care site are reported separately. Care delivered outside the CDM is invisible, so 'no documented follow-up' does not mean no follow-up." else NULL,
    if (no_prior_req) paste("No minimum prior observation was required, to include patients new to the system who present and go to the operating room the same day. For these patients baseline comorbidities are under-recorded, prior-history exclusion for new-onset outcomes cannot work (an earlier occurrence elsewhere is invisible, so a pre-existing condition can be counted as a new event), and 'first' revascularization means first recorded, so a procedure done elsewhere earlier is not seen. ", po_sentence) else NULL,
    if (clti) "CLTI is identified from diagnosis codes for ischemic rest pain or ischemic tissue loss in the 365 days before through the index date. Patients whose CLTI was never coded in that window are excluded, and the codes do not stage severity or separate ischemic from mixed (for example neuropathic) wounds; 'gangrenous disorder' includes gangrene of any cause. Patients new to the system are included only if CLTI was coded on the day of presentation." else NULL,
    if (length(horizons) > 2L) "In the cohort-based tables, three- and five-year outcomes are reported only for patients who had at least that much observation after the index procedure, or who died within it. This favors patients who stayed in the system, the groups shrink with the horizon (and exclude recent procedures), and loss to follow-up beyond one year is not otherwise modeled; read long-horizon rates as applying to patients observable that long, not to all patients." else NULL,
    if (use_cif && !cohort_est) "The cohort-based comparison tables (CohortIncidence) end each patient's time at risk at the end of their observation period, so they do not count deaths recorded afterwards and understate all-cause mortality and the proportion who died without an outcome whenever deaths are recorded after observation ended (as in registry-linked death data); the primary analysis reads the death table directly and is not affected." else NULL,
    if (mort_cov) paste0("Assumption (data-driven, not verified): death capture is assumed complete up to ", death_cov_date, ", the latest death recorded among the study patients, so a patient with no recorded death is counted as alive to that date even after leaving the health system. The assumption rests on deaths being recorded in the death table beyond the end of observation (some over a year later) and on cohort death counts per quarter holding steady to that date; it was not checked against an external source such as the National Death Index. If deaths of patients who left the system are under-recorded, mortality is underestimated and survival overestimated, and the competing-risk estimates for other outcomes (which censor at observation end) are unaffected only in part. Mortality is not weighted for loss to follow-up.") else NULL,
    if (use_cif) "Inverse-probability-of-censoring weights remove bias from loss to follow-up only to the extent that loss is explained by the measured covariates (demographics, procedure type, index year, prior observation, recent utilization, and diagnoses counts). Patients new to the system have little history to condition on, an unmeasured reason for leaving the system (for example moving, or care elsewhere) cannot be corrected, and the end of the observation period is only a proxy for loss to follow-up. Weights can be large for patients resembling those who left, which widens the intervals; the weight diagnostics are in the Supplemental Tables." else NULL,
    if (!is.null(disp)) "Non-home discharge and length of stay come from the inpatient visit that contains the index date and its recorded discharge destination. Unknown or unmapped dispositions are excluded from the denominator (a high unknown share would bias the rate), a home source code overrides a conflicting concept, in-hospital deaths are counted as non-home unless the second row is used, and a transfer recorded as separate visits is not merged. Patients without an inpatient visit around the index date (for example same-day procedures) have no disposition." else NULL,
    if (!is.null(t1c)) "Comorbidities in Table 1 are taken from the patient's recorded history on or before the index date; patients new to the system have little history, so diabetes, end-stage renal disease and coronary artery disease are minimum prevalences. Coronary artery disease uses the [DVI] definition (coronary arteriosclerosis and descendants), so a patient with only an acute coronary event coded is not counted, and end-stage renal disease follows the [DVI] dialysis-dependent definition." else NULL,
    if (!is.null(pheno_status)) paste0("All exposures and outcomes are defined by OMOP codes (phenotype version ", config$phenotype_version %||% "unknown", ") and are ",
      if (!is.null(pheno_val)) "validated only as shown in the Phenotype Definitions and Validation Status supplement; groups without a chart-review result are unvalidated, so misclassification (coding errors, procedures or events recorded elsewhere) is not quantified for them. Rates should be read with the reported predictive values in mind." else
      "not yet validated against chart review in this report (Phenotype Definitions and Validation Status supplement); misclassification is not quantified, and rates are estimates of coded events, not confirmed clinical events.") else NULL,
    "Only the first LER per patient is analyzed; per-procedure analyses are not reported.",
    "Outcomes with no usable OMOP coding (wound healing, functional-status decline, return to work), cause-specific mortality, and non-home discharge are not included in this report.")) {
    doc <- add_doc_paragraph(doc, paste0("- ", txt))
  }
  # TODO [STUDY]: add a curated references section (use .append_references_section()) once citations are chosen.

  # -- Supplemental Material --------------------------------------------------------
  doc <- add_doc_heading(doc, "Supplemental Material", level = 1, heading_env = h)
  doc <- add_doc_heading(doc, "Supplemental Table S1. CDM Source Metadata and Data Queried", level = 2, heading_env = h)
  doc <- add_doc_caption(doc, "",
    paste("Source of the data and the OMOP tables this analysis read. The CDM source name and abbreviation are not shown;",
          "the holder is shown as the organisation only. Release and version fields come from the cdm_source table."))
  s1 <- build_cdm_source_table(cdm_meta, cov_ref, period, prior_days)
  doc <- flextable::body_add_flextable(doc, build_generic_table(s1, col_widths = c(1.9, 4.6)))
  s_n <- 1L
  if (exc_available) {
    adm_days <- suppressWarnings(as.integer(exc_summary$administrative_window_days[1]))
    s_n <- s_n + 1L
    doc <- add_doc_heading(doc, sprintf("Supplemental Table S%d. Patients Excluded for Incomplete Follow-up", s_n), level = 2, heading_env = h)
    doc <- add_doc_caption(doc, "",
      paste("Eligible first lower extremity revascularizations were excluded if the patient was alive and had less than 365 days of observation",
            "after the index procedure. 'Still under observation at the data cut-off' means observation ended within", adm_days,
            "days of the CDM's latest observation end (indexed too recently to have a full year; not lost). 'Lost' means observation",
            "ended earlier than that. '<5' = suppressed small count."))
    doc <- flextable::body_add_flextable(doc, build_generic_table(
      ec <- build_excluded_counts_table(cohort_count, exc_summary, cohort_names, TARGET_IDS, adm_days),
      col_widths = c(2.7, rep(0.76, ncol(ec) - 1))))
    s_n <- s_n + 1L
    doc <- add_doc_heading(doc, sprintf("Supplemental Table S%d. Observed Follow-up of Patients Excluded for Incomplete Follow-up (All LER)", s_n), level = 2, heading_env = h)
    doc <- add_doc_caption(doc, "",
      paste("Days from the index procedure to the end of the observation period that contained it, for the excluded patients in the all-LER cohort.",
            "Counts per follow-up interval (percent of all excluded) are given for all excluded patients only, because interval counts for the two subgroups would be",
            "recoverable by subtraction; percentiles are shown for each group of at least", SMALL_CELL_THRESHOLD,
            "patients (n/r = not reported). Where one interval or subgroup is suppressed, a second is suppressed too so it cannot be recovered. Minimum and maximum are not reported."))
    doc <- flextable::body_add_flextable(doc, build_generic_table(
      build_excluded_followup_table(exc_bins, exc_summary, TARGET_IDS[1]), col_widths = c(2.6, 1.3, 1.3, 1.3)))
  }
  if (exc_available && !is.null(vasc_fu)) {
    s_n <- s_n + 1L
    spec_ids <- unique(vasc_fu$vascular_specialty_concept_ids)[1]
    site_pat <- if ("vascular_care_site_patterns" %in% names(vasc_fu)) unique(vasc_fu$vascular_care_site_patterns)[1] else ""
    site_exc <- if ("excluded_care_site_patterns" %in% names(vasc_fu)) unique(vasc_fu$excluded_care_site_patterns)[1] else ""
    uses_site <- !is.na(site_pat) && nzchar(site_pat)
    fmt_pat <- function(x) paste0("'", gsub(";", "', '", gsub("%", "*", x, fixed = TRUE)), "'")
    vasc_def <- if (uses_site) paste0("'Vascular surgery' = the visit took place at a care site whose name or source value matches ", fmt_pat(site_pat),
                                      if (nzchar(site_exc)) paste0(" (excluding names matching ", fmt_pat(site_exc), ", e.g. ultrasound and interventional radiology sites)") else "",
                                      " (* = any text), or the visit's provider has specialty concept ", spec_ids, " (Medicare Specialty, Vascular Surgery). Care sites are used because the source CDM's provider table is empty (no visit carries a provider), so provider specialty cannot be used. ")
                else paste0("'Vascular surgery' = the visit's provider has specialty concept ", spec_ids, " (Medicare Specialty, Vascular Surgery); vascular surgeons coded under other specialty concepts are not counted. ")
    none_def <- if (uses_site) "'No care site or specialty recorded' = visits exist but none has a care site or a provider specialty, so they cannot be classified. " else "'Specialty not recorded' = visits exist but no provider specialty is populated, so they cannot be classified. "
    doc <- add_doc_heading(doc, sprintf("Supplemental Table S%d. Documented Follow-up by the System and by Vascular Surgery", s_n), level = 2, heading_env = h)
    doc <- add_doc_caption(doc, "",
      paste0("Each patient is placed in one category, in this order. 'Documented visit' = a visit record starting after the index date, within 365 days and inside the patient's ",
             "observation (the index encounter itself is not counted; a visit starting on day 1 or later may still belong to the index stay). ", vasc_def,
             "'Lost by the system' = no documented visit at all; 'lost by the vascular team' = visits documented but none at a vascular surgery site or with a vascular surgery provider. ",
             none_def, "Care outside this CDM is not visible, so ",
             "'no documented visit' means no documented follow-up, not no follow-up. Patients still under observation at the data cut-off are not classified. ",
             "Percentages use the patients in that block as denominator; '<5' = suppressed small count, and a second category is suppressed when exactly one is, so it cannot be recovered."))
    doc <- flextable::body_add_flextable(doc, build_generic_table(
      vt <- build_vascular_followup_table(vasc_fu, cohort_count, exc_summary, cohort_names, TARGET_IDS),
      col_widths = c(2.9, rep(0.72, ncol(vt) - 1))))
  }
  if (!is.null(prior_obs)) {
    s_n <- s_n + 1L
    doc <- add_doc_heading(doc, sprintf("Supplemental Table S%d. Observation Before the Index Procedure", s_n), level = 2, heading_env = h)
    doc <- add_doc_caption(doc, "",
      paste0("Analyzed patients by days between the start of the observation period containing the index procedure and the index date. No minimum prior observation ",
             "was required, so patients new to the data source (for example presenting and taken to the operating room on the same day) are included; ",
             "'0' means the index date was the first day of observation. Prior observation is a proxy for being known to the health system: a patient can be observed ",
             "without encounters, and care before the observation period is invisible. For patients in the lower bands, baseline history is under-recorded. ",
             "A band shows '0' when no patient fell in it; '<5' = suppressed small count, and a second band is suppressed when exactly one is, so it cannot be recovered."))
    doc <- flextable::body_add_flextable(doc, build_generic_table(
      po_t <- build_prior_observation_table(prior_obs, cohort_count, cohort_names, TARGET_IDS),
      col_widths = c(2.9, rep(0.72, ncol(po_t) - 1))))
  }
  if (!is.null(pheno_status)) {
    s_n <- s_n + 1L
    doc <- add_doc_heading(doc, sprintf("Supplemental Table S%d. Phenotype Definitions and Validation Status", s_n), level = 2, heading_env = h)
    doc <- add_doc_caption(doc, "", paste0("Phenotype version ", config$phenotype_version %||% "unknown", " (definition fingerprint ", config$phenotype_fingerprint %||% "unknown",
      "; chart-review round: ", config$phenotype_validation_round %||% "none", "). The fingerprint changes whenever any cohort definition file changes, so results from different runs can be matched to the definitions that produced them. ",
      "Chart-review results are positive predictive values (and, for outcomes, sensitivity in a random sample of study patients) with Wilson 95% confidence intervals, from a random sample of patients reserved for validation; ",
      "they describe the version shown, and a result is reported only for a definition that was frozen before it was scored."))
    doc <- flextable::body_add_flextable(doc, build_generic_table(build_phenotype_status_table(pheno_status, pheno_val), col_widths = c(2.0, 2.0, 1.1, 1.6)))
  }
  if (!is.null(t1c)) { s_n <- s_n + 1L; doc <- add_baseline_prevalent(doc, sprintf("Supplemental Table S%d. Most Prevalent Baseline Conditions and Medications (Characterization)", s_n), 2) }
  if (use_cif) {
    # Depression is not in the main text: all windows, supplement only.
    for (oid in SUPP_IDS) {
      if (!any(cif$outcome_id == oid)) next
      s_n <- s_n + 1L
      doc <- add_doc_heading(doc, sprintf("Supplemental Table S%d. %s: Cumulative Incidence by Time Window and Index Procedure Type", s_n, oname(oid)), level = 2, heading_env = h)
      doc <- add_doc_caption(doc, "", paste0(cif_cap, wcap))
      ti <- build_cif_outcome_table(cif, ci_outcome_all, cohort_names, TARGET_IDS, oid, win_all)
      doc <- flextable::body_add_flextable(doc, build_generic_table(ti, col_widths = c(1.1, rep(1.1, ncol(ti) - 1))))
    }
    # Competing event: died without the outcome, by outcome (perioperative complications at 30 days only).
    s_n <- s_n + 1L
    doc <- add_doc_heading(doc, sprintf("Supplemental Table S%d. Perioperative Complications: Died Without the Outcome Within 30 Days (IPCW)", s_n), level = 2, heading_env = h)
    doc <- add_doc_caption(doc, "", "Competing event: cumulative proportion who died without having the outcome within 30 days, with the same weighting and population as the corresponding cumulative incidence. '<5 deaths' = suppressed small count.")
    ti <- build_cif_table(cif, ci_outcome_all, cohort_names, TARGET_IDS, 30, value = "died_without", outcome_ids = PERIOP_IDS)
    doc <- flextable::body_add_flextable(doc, build_generic_table(ti, col_widths = c(1.6, rep(1.0, ncol(ti) - 1))))
    for (oid in setdiff(c(LONGTERM_IDS, SUPP_IDS), MORTALITY_OUTCOME_ID)) {
      if (!any(cif$outcome_id == oid)) next
      s_n <- s_n + 1L
      doc <- add_doc_heading(doc, sprintf("Supplemental Table S%d. %s: Died Without the Outcome by Time Window (IPCW)", s_n, oname(oid)), level = 2, heading_env = h)
      doc <- add_doc_caption(doc, "", paste("Competing event: cumulative proportion who died without having the outcome, with the same weighting and population as the corresponding cumulative incidence table. '<5 deaths' = suppressed small count."))
      ti <- build_cif_outcome_table(cif, ci_outcome_all, cohort_names, TARGET_IDS, oid, win_all, value = "died_without")
      doc <- flextable::body_add_flextable(doc, build_generic_table(ti, col_widths = c(1.1, rep(1.1, ncol(ti) - 1))))
    }
    s_n <- s_n + 1L
    doc <- add_doc_heading(doc, sprintf("Supplemental Table S%d. All Outcomes: Weighted Versus Cohort-Based Estimates (All LER)", s_n), level = 2, heading_env = h)
    doc <- add_doc_caption(doc, "", "Same columns as the long-term comparison table, for every outcome: perioperative complications at 30 days, the others at 1, 3 and 5 years.")
    cmp_all <- rbind(build_estimator_comparison(cif, ci_summary, ci_outcome_all, ci_tar, 30, TARGET_IDS[1], outcome_ids = PERIOP_IDS),
                     build_estimator_comparison(cif, ci_summary, ci_outcome_all, ci_tar, intersect(c(365, 1095, 1825), cif_horizons), TARGET_IDS[1], outcome_ids = c(LONGTERM_IDS, SUPP_IDS)))
    doc <- flextable::body_add_flextable(doc, build_generic_table(cmp_all, col_widths = c(1.5, 0.7, 1.4, 1.5, 1.6)))
    if (!is.null(cif_diag)) {
      s_n <- s_n + 1L
      doc <- add_doc_heading(doc, sprintf("Supplemental Table S%d. Censoring Model Diagnostics", s_n), level = 2, heading_env = h)
      doc <- add_doc_caption(doc, "", paste("Per horizon and censoring definition: patients in the population, how many were lost to follow-up, whether the covariate (Cox) model was fitted, and the spread of the inverse-probability weights.",
        "A large maximum weight or a small effective sample size means the weighted estimates rest on few patients. 'Kaplan-Meier (Cox not fitted)' means too few losses for a covariate model, so the weights use no covariates."))
      doc <- flextable::body_add_flextable(doc, build_generic_table(build_cif_diagnostics_table(cif_diag), col_widths = c(0.6, 0.9, 1.2, 0.8, 0.7, 0.55, 0.6, 0.55, 0.7)))
    }
  }
  cb_horizons <- if (use_cif) unique(c(30, horizons)) else horizons
  cb_prefix <- if (use_cif) "Cohort-Based Comparison: " else ""
  if (cohort_est) {
    # In-house cohort-based tables (all deaths counted); replace the CohortIncidence ones.
    cb_cap <- paste("Complete-case cohort (patients with at least 1 year of follow-up for windows up to 1 year, or at least the window for 3 and 5 years, or who died within it): cumulative proportion with the outcome, percent (95% bootstrap CI) [N = patients at risk]. All deaths counted from the death table. Not the primary analysis. '<5 events' = suppressed small count.")
    s_n <- s_n + 1L
    doc <- add_doc_heading(doc, sprintf("Supplemental Table S%d. Cohort-Based Comparison: Perioperative Complications Within 30 Days", s_n), level = 2, heading_env = h)
    doc <- add_doc_caption(doc, "", cb_cap)
    ti <- build_cif_table(cif, ci_outcome_all, cohort_names, TARGET_IDS, 30, estimator = "cohort", outcome_ids = PERIOP_IDS)
    doc <- flextable::body_add_flextable(doc, build_generic_table(ti, col_widths = c(1.6, rep(1.0, ncol(ti) - 1))))
    for (oid in c(LONGTERM_IDS, SUPP_IDS)) {
      if (!any(cif$outcome_id == oid & cif$estimator == "cohort")) next
      s_n <- s_n + 1L
      doc <- add_doc_heading(doc, sprintf("Supplemental Table S%d. Cohort-Based Comparison: %s by Time Window", s_n, oname(oid)), level = 2, heading_env = h)
      doc <- add_doc_caption(doc, "", cb_cap)
      ti <- build_cif_outcome_table(cif, ci_outcome_all, cohort_names, TARGET_IDS, oid, win_all, estimator = "cohort")
      doc <- flextable::body_add_flextable(doc, build_generic_table(ti, col_widths = c(1.1, rep(1.1, ncol(ti) - 1))))
    }
    cb_horizons <- numeric(0)     # CohortIncidence tables are not repeated
  }
  for (w in cb_horizons) {
    s_n <- s_n + 1L
    doc <- add_incidence(doc, w, sprintf("Supplemental Table S%d. %sOutcomes Within %s by Index Procedure Type", s_n, cb_prefix, horizon_label(w)),
                         if (use_cif) paste("Cohort-based comparison, not the primary analysis.", out_cap) else paste0("Same format as Table ", t_out30, "."), heading_level = 2)
  }
  if (has_composites) {
    for (w in cb_horizons) {
      s_n <- s_n + 1L
      doc <- add_incidence(doc, w, sprintf("Supplemental Table S%d. %sDeaths Without the Outcome Within %s", s_n, cb_prefix, horizon_label(w)),
                           died_cap, value = "died_without", heading_level = 2)
    }
  }

  print(doc, target = report_file)
  report_file
}
