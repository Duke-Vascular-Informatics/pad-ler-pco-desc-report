# =============================================================================
# R/report_helpers.R
#
# Study-specific report helpers for pad-ler-pco-desc. The Word-doc primitives are
# copied from pad-ler-ldl-desc-report (not yet verified byte-identical across report
# repos, so per CHECKLIST.md they stay local rather than moving into omopReportToolkit).
# .append_references_section() is deliberately the local version, not the toolkit's
# same-named export (the toolkit's was observed to drop the citation text; see
# pad-ler-ldl-desc-report/R/report_helpers.R for the full note).
#
# Sourced by R/report_dispatch.R, which also loads omopReportToolkit; do not library()
# or source() again inside generate_report().
# =============================================================================

library(omopReportToolkit)

SMALL_CELL_THRESHOLD <- 5L

# -- Word-doc run/paragraph/heading primitives ---------------------------------

make_doc_run <- function(text, bold = FALSE, font_size = 10) {
  officer::ftext(text, officer::fp_text(bold = bold, font.size = font_size, font.family = "Calibri"))
}

add_doc_heading <- function(doc, text, level = 1, heading_env) {
  size <- switch(as.character(level), "1" = 13, "2" = 11.5, "3" = 11, 10.5)
  if (!is.null(heading_env) && isTRUE(heading_env$any_heading_written)) {
    doc <- officer::body_add_par(doc, "", style = "Normal")
  }
  if (!is.null(heading_env)) heading_env$any_heading_written <- TRUE
  doc <- officer::body_add_fpar(
    doc,
    officer::fpar(make_doc_run(text, bold = TRUE, font_size = size))
  )
  doc
}

add_doc_paragraph <- function(doc, text) {
  officer::body_add_fpar(doc, officer::fpar(make_doc_run(text, font_size = 10)))
}

add_doc_caption <- function(doc, title, body_text = NULL) {
  doc <- officer::body_add_fpar(doc, officer::fpar(make_doc_run(title, bold = TRUE, font_size = 10)))
  if (!is.null(body_text)) {
    doc <- officer::body_add_fpar(doc, officer::fpar(make_doc_run(body_text, font_size = 9.5)))
  }
  doc
}

add_doc_page_break <- function(doc) {
  officer::body_add_break(doc)
}

# -- Formatting helpers ---------------------------------------------------------

# Strategus's own minCellCount setting already suppresses small cells as a
# universal -5 sentinel in its raw CSV output. Reformat any such sentinel (or
# any value below threshold) for display rather than showing a meaningless
# negative number.
suppress_display <- function(x, threshold = SMALL_CELL_THRESHOLD) {
  x_num <- suppressWarnings(as.numeric(x))
  ifelse(is.na(x_num), as.character(x),
         ifelse(x_num < 0, paste0("<", threshold),
                ifelse(x_num > 0 & x_num < threshold, paste0("<", threshold),
                       format(x_num, big.mark = ",", trim = TRUE))))
}

# Vectorized: numerator may be a full column; denominator is typically a
# single scalar (n_cases or n_noncases) recycled across rows.
fmt_pct <- function(numerator, denominator, digits = 1) {
  n_num <- suppressWarnings(as.numeric(numerator))
  d_num <- suppressWarnings(as.numeric(denominator))
  vapply(seq_along(n_num), function(i) {
    ni <- n_num[i]
    di <- if (length(d_num) == 1L) d_num else d_num[i]
    if (is.na(ni) || is.na(di) || di <= 0) return("NA")
    if (ni < 0) return(paste0("<", SMALL_CELL_THRESHOLD))
    sprintf("%s (%s%%)", suppress_display(ni), formatC(100 * ni / di, format = "f", digits = digits))
  }, character(1))
}

# FeatureExtraction covariate names repeat a long, boilerplate window prefix
# on every row ("measurement value during day -365 through -1 days relative
# to index: ...", etc.) — redundant once stated in the table caption, and the
# main reason unwidened covariate-name columns blow up to one row per page.
# Strip everything through "relative to index:"; leaves strings without that
# phrase (e.g. "age group: 60 - 64", "gender = MALE") unchanged.
clean_covariate_name <- function(x) {
  x <- sub("^.*relative to index:\\s*", "", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

# -- Table builders ---------------------------------------------------------

build_generic_table <- function(df, col_widths = NULL) {
  ft <- flextable::flextable(df)
  ft <- flextable::bg(ft, part = "header", bg = "#1F3864")
  ft <- flextable::color(ft, part = "header", color = "white")
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::fontsize(ft, size = 9.5, part = "all")
  ft <- flextable::font(ft, fontname = "Calibri", part = "all")
  ft <- flextable::border_outer(ft, border = officer::fp_border(color = "#BFBFBF"))
  ft <- flextable::hline(ft, border = officer::fp_border(color = "#BFBFBF"))
  ft <- flextable::padding(ft, padding = 3, part = "all")
  ft <- flextable::align(ft, align = "left", part = "all")
  ft <- flextable::set_table_properties(ft, layout = "fixed")
  if (!is.null(col_widths)) ft <- flextable::width(ft, width = col_widths)
  ft
}

# -- Numbered references (Vancouver/NLM style) ---------------------------------
# citations: named list; each element a list(authors, title, journal, year,
# volume, issue, pages, doi).
.append_references_section <- function(doc, citations) {
  if (length(citations) == 0L) return(doc)
  doc <- add_doc_heading(doc, "References", level = 1, heading_env = NULL)
  for (i in seq_along(citations)) {
    c_i <- citations[[i]]
    ref_text <- sprintf(
      "%d. %s %s. %s. %s%s%s%s",
      i, c_i$authors, c_i$title, c_i$journal,
      c_i$year %||% "",
      if (!is.null(c_i$volume)) sprintf(";%s", c_i$volume) else "",
      if (!is.null(c_i$issue)) sprintf("(%s)", c_i$issue) else "",
      if (!is.null(c_i$pages)) sprintf(":%s.", c_i$pages) else "."
    )
    doc <- officer::body_add_fpar(doc, officer::fpar(make_doc_run(ref_text, font_size = 9)))
  }
  doc
}

read_if_exists <- function(path) {
  if (file.exists(path)) {
    utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  } else {
    NULL
  }
}

`%||%` <- function(x, y) if (is.null(x)) y else x

# -- PCO-specific table builders ---------------------------------------------------
# Inputs are the report_inputs/agg_*.csv artifacts written by pad-ler-pco-desc's
# R/extract_report_inputs.R (Strategus's own minCellCount-suppressed output).
# Suppression conventions: CohortIncidence censors small counts with a -5 sentinel;
# Characterization simply OMITS covariate rows that are below minCellCount OR below the spec's
# minCharacterizationMean (0.01 = prevalence under 1%), so a covariate absent for one cohort is
# displayed as "n/r" (not reported): it may be 0, 1-4, or any count under 1% of that group. These
# cannot be told apart, and it must NOT be labelled "<5" (a group of 3,000 can omit a count of 27).

# Short outcome label: drop the "[DVI] PCO " cohort-name prefix.
short_outcome_name <- function(x) {
  x <- trimws(sub("^\\[DVI\\]\\s*PCO\\s*", "", x))
  # Cohort 9100320's own name carries analysis jargon; show it as the outcome it represents.
  sub("^Inpatient admission.*$", "Inpatient readmission (any inpatient visit on day 1 or later)", x)
}

# Short LER-type column label from the target cohort name.
short_target_name <- function(x) {
  x <- sub("^\\[DVI\\]\\s*PCO LER index( [0-9]+y follow-up)?\\s*-?\\s*", "", x)
  x <- sub("^\\(open or endovascular\\)$", "All LER", x)
  x <- sub("^open only$", "Open", x)
  x <- sub("^endovascular only$", "Endovascular", x)
  x <- sub("^hybrid.*$", "Hybrid", x)
  x <- sub("^unspecified modality.*$", "Unspecified modality", x)
  trimws(x)
}

# Table 1: baseline characteristics by LER type (target baseline covariates).
# Returns a data.frame: Characteristic + one display column per target cohort.
build_table1_by_ler_type <- function(binary, continuous, covariate_ref, target_settings,
                                      cohort_count, cohort_names, target_ids,
                                      n_conditions = 15L, n_drugs = 10L) {
  tgt_map <- stats::setNames(target_settings$target_id, target_settings$characterization_target_id)
  binary$cohort_id <- as.numeric(tgt_map[as.character(binary$characterization_target_id)])
  n_by <- stats::setNames(cohort_count$cohort_subjects, cohort_count$cohort_id)
  lab  <- stats::setNames(short_target_name(cohort_names$cohort_name), cohort_names$cohort_definition_id)
  cols <- paste0(lab[as.character(target_ids)], " (N=", vapply(n_by[as.character(target_ids)], suppress_display, character(1)), ")")

  cell <- function(cov_id, tid) {
    r <- binary[binary$covariate_id == cov_id & binary$cohort_id == tid, ]
    if (nrow(r) == 0L) return("n/r")
    fmt_pct(r$sum_value[1], n_by[[as.character(tid)]])
  }
  rows_for <- function(ids) {
    do.call(rbind, lapply(ids, function(cid) {
      nm <- clean_covariate_name(covariate_ref$covariate_name[covariate_ref$covariate_id == cid][1])
      data.frame(Characteristic = paste0("   ", nm),
                 t(vapply(target_ids, function(t) cell(cid, t), character(1))), stringsAsFactors = FALSE, check.names = FALSE)
    }))
  }
  header <- function(txt) {
    h <- data.frame(Characteristic = txt, t(rep("", length(target_ids))), stringsAsFactors = FALSE, check.names = FALSE)
    h
  }
  # Most prevalent covariates in an analysis, ranked in the ALL-LER cohort (first target).
  top_in <- function(analysis_id, n) {
    ids <- covariate_ref$covariate_id[covariate_ref$analysis_id == analysis_id]
    b <- binary[binary$covariate_id %in% ids & binary$cohort_id == target_ids[1], ]
    b$covariate_id[order(-b$average_value)][seq_len(min(n, nrow(b)))]
  }
  all_in <- function(analysis_id) {
    ids <- unique(binary$covariate_id[binary$covariate_id %in% covariate_ref$covariate_id[covariate_ref$analysis_id == analysis_id]])
    ids[order(covariate_ref$covariate_name[match(ids, covariate_ref$covariate_id)])]
  }

  out <- list(header("Demographics"))
  # Age (continuous, analysis 2): mean (SD)
  age_ref <- covariate_ref$covariate_id[covariate_ref$analysis_id == 2][1]
  if (!is.null(continuous) && !is.na(age_ref)) {
    continuous$cohort_id <- as.numeric(tgt_map[as.character(continuous$characterization_target_id)])
    age_row <- vapply(target_ids, function(t) {
      r <- continuous[continuous$covariate_id == age_ref & continuous$cohort_id == t, ]
      if (nrow(r) == 0L) "n/r" else
        sprintf("%.1f (%.1f)", r$average_value[1], r$standard_deviation[1])
    }, character(1))
    out[[length(out) + 1]] <- data.frame(Characteristic = "   Age in years, mean (SD)", t(age_row), stringsAsFactors = FALSE, check.names = FALSE)
  }
  out[[length(out) + 1]] <- rows_for(all_in(1))   # gender
  out[[length(out) + 1]] <- rows_for(all_in(4))   # race
  out[[length(out) + 1]] <- rows_for(all_in(5))   # ethnicity
  out[[length(out) + 1]] <- header(sprintf("Comorbidities (condition groups, prior 365 days; top %d by prevalence in all LER)", n_conditions))
  out[[length(out) + 1]] <- rows_for(top_in(210, n_conditions))
  # Medications come from drug_era group covariates (analysis 410). An export with none (e.g. a CDM whose
  # drug_era table has no rows) must say so instead of printing an empty "Medications" heading.
  drug_ids <- top_in(410, n_drugs)
  if (length(drug_ids) > 0L) {
    out[[length(out) + 1]] <- header(sprintf("Medications (drug groups, prior 365 days; top %d by prevalence in all LER)", n_drugs))
    out[[length(out) + 1]] <- rows_for(drug_ids)
  }
  tb <- do.call(rbind, Filter(Negate(is.null), out))
  names(tb) <- c("Characteristic", cols)
  rownames(tb) <- NULL
  attr(tb, "no_medications") <- length(drug_ids) == 0L
  tb
}

# Composite "<outcome> or death" cohorts (ids >= this) exist only to count deaths without the outcome; they are
# never shown as outcomes.
COMPOSITE_ID_FLOOR <- 9100340
MORTALITY_OUTCOME_ID <- 9100310

# Incidence table for one time-at-risk window: rows = outcomes, columns = LER types.
#   value = "outcome":       cell = "events / at-risk (pct)"; events censored by Strategus (-5 sentinel) show "<5 / N".
#   value = "died_without":  cell = patients who died in the window WITHOUT the outcome, = persons with
#                            (outcome OR death) minus persons with the outcome, on the same at-risk population
#                            (the composite shares the outcome's clean window). Death itself has no row.
# @param outcome_def The FULL outcome definition table, composites included.
build_incidence_table <- function(ci_summary, outcome_def, cohort_names, target_ids, tar_id, value = c("outcome", "died_without")) {
  value <- match.arg(value)
  s <- ci_summary[ci_summary$TAR_ID == tar_id & ci_summary$TARGET_COHORT_DEFINITION_ID %in% target_ids, ]
  lab <- stats::setNames(short_target_name(cohort_names$cohort_name), cohort_names$cohort_definition_id)
  od  <- outcome_def[!duplicated(outcome_def$outcome_id), ]
  base <- od[od$outcome_cohort_definition_id < COMPOSITE_ID_FLOOR, ]
  if (value == "died_without") base <- base[base$outcome_cohort_definition_id != MORTALITY_OUTCOME_ID, ]
  num <- function(x) suppressWarnings(as.numeric(x))
  row_for <- function(t, oid) { r <- s[s$TARGET_COHORT_DEFINITION_ID == t & s$OUTCOME_ID == oid, ]; if (nrow(r)) r[1, ] else NULL }
  out <- data.frame(Outcome = short_outcome_name(base$outcome_name), stringsAsFactors = FALSE)
  for (t in target_ids) {
    cells <- vapply(seq_len(nrow(base)), function(i) {
      r <- row_for(t, base$outcome_id[i]); if (is.null(r)) return("NA")
      n_ev <- num(r$PERSON_OUTCOMES); n_risk <- num(r$PERSONS_AT_RISK)
      if (is.na(n_ev) || is.na(n_risk) || n_risk <= 0) return("NA")
      if (value == "outcome") {
        if (n_ev < 0) return(sprintf("<%d / %s", SMALL_CELL_THRESHOLD, suppress_display(n_risk)))
        return(sprintf("%s / %s (%.1f%%)", suppress_display(n_ev), suppress_display(n_risk), 100 * n_ev / n_risk))
      }
      comp_oid <- od$outcome_id[od$outcome_cohort_definition_id == base$outcome_cohort_definition_id[i] + 30]
      if (length(comp_oid) == 0L) return("NA")
      rc <- row_for(t, comp_oid[1]); if (is.null(rc)) return("NA")
      n_c <- num(rc$PERSON_OUTCOMES)
      if (is.na(n_c)) return("NA")
      if (n_c < 0) return(sprintf("<%d / %s", SMALL_CELL_THRESHOLD, suppress_display(n_risk)))   # composite itself suppressed
      if (n_ev < 0) return("n/a (outcome count suppressed)")                                   # cannot difference a suppressed count
      d <- n_c - n_ev
      if (d > 0 && d < SMALL_CELL_THRESHOLD) return(sprintf("<%d / %s", SMALL_CELL_THRESHOLD, suppress_display(n_risk)))
      sprintf("%s / %s (%.1f%%)", suppress_display(d), suppress_display(n_risk), 100 * d / n_risk)
    }, character(1))
    out[[paste0(lab[as.character(t)])]] <- cells
  }
  out
}

# Eligibility flow for the all-LER cohort from Strategus's cohort attrition (person counts, mode_id 1).
# Rows: qualifying first LER, then one per inclusion rule, with the number remaining and excluded at each step.
# Label for the first step of the flow ("first LER"), stating the prior-observation rule actually applied.
first_ler_label <- function(prior_days) {
  if (is.na(prior_days) || prior_days == 0) "First recorded lower extremity revascularization (no minimum prior observation)"
  else sprintf("First lower extremity revascularization with >= %d days of prior observation", as.integer(prior_days))
}

build_flow_table <- function(attrition, inclusion, cohort_id, prior_days = 365) {
  a <- attrition[attrition$cohort_definition_id == cohort_id & attrition$mode_id == 1, ]
  if (nrow(a) == 0L) return(NULL)
  a <- a[order(a$rule_sequence), ]
  inc <- inclusion[inclusion$cohort_definition_id == cohort_id, ]
  step <- vapply(seq_len(nrow(a)), function(i) {
    if (a$rule_sequence[i] < 0) first_ler_label(prior_days)
    else inc$name[match(a$rule_sequence[i], inc$rule_sequence)]
  }, character(1))
  n <- suppressWarnings(as.numeric(a$person_count))
  excl <- c(NA, -diff(n))
  data.frame(Step = step, `Patients remaining` = suppress_display(n),
             `Excluded at this step` = ifelse(is.na(excl), "-", suppress_display(excl)),
             stringsAsFactors = FALSE, check.names = FALSE)
}

# -- Supplemental Table S1: CDM source metadata and data queried ----------------------------
# Same idea as pad-amp-nhd-val-report's S1 ("CDM source metadata"): which data source the numbers come from
# and what was read from it. CDM source NAME and ABBREVIATION are deliberately not shown (they identify the
# instance) and the holder is reduced to the organisation (the raw field reads "<organisation> - <named
# steward> - <email>").

# KEEP IN SYNC with .cdm_holder_org() in pad-ler-pco-desc/R/extract_report_inputs.R and reduce_cdm_holder()
# in duke-prcc-deploy/common/lib/export_content_scan.R. Applied here too, so an export made before the
# extract-side reduction existed is still safe to render.
.cdm_holder_org <- function(x) {
  x <- as.character(x)
  org <- trimws(sub("\\s+[-\u2013\u2014]\\s+.*$", "", x))
  out <- vapply(org, function(v) {
    if (is.na(v)) return(NA_character_)
    toks <- strsplit(v, "\\s+")[[1]]
    trimws(paste(toks[!grepl("@", toks, fixed = TRUE)], collapse = " "))
  }, character(1), USE.NAMES = FALSE)
  out[is.na(out) | !nzchar(out)] <- "Not recorded"
  out
}

# OMOP source table behind each FeatureExtraction covariate analysis id present in the export.
.COVARIATE_ANALYSIS_TABLES <- c(
  "1" = "person", "2" = "person", "3" = "person", "4" = "person", "5" = "person",
  "6" = "procedure_occurrence (index date)", "7" = "procedure_occurrence (index date)",
  "8" = "observation_period", "9" = "observation_period", "10" = "cohort start/end dates",
  "210" = "condition_era", "212" = "condition_era", "410" = "drug_era", "412" = "drug_era", "413" = "drug_era",
  "502" = "procedure_occurrence", "504" = "procedure_occurrence", "602" = "device_exposure", "604" = "device_exposure",
  "702" = "measurement", "704" = "measurement", "802" = "observation", "804" = "observation",
  "923" = "visit_occurrence", "925" = "visit_occurrence")

#' Build the two-column S1 table.
#' @param meta One-row data.frame of CDM source metadata (NULL if unavailable).
#' @param covariate_ref The export's covariate reference table (used to list the baseline source tables).
build_cdm_source_table <- function(meta, covariate_ref, period = NULL, prior_days = 365) {
  g <- function(col) {
    if (is.null(meta) || !col %in% names(meta)) return("Not available")
    v <- as.character(meta[[col]][1]); if (is.na(v) || !nzchar(v)) "Not available" else v
  }
  baseline_tables <- if (!is.null(covariate_ref) && "analysis_id" %in% names(covariate_ref)) {
    t <- unique(.COVARIATE_ANALYSIS_TABLES[as.character(unique(covariate_ref$analysis_id))])
    paste(sort(unique(t[!is.na(t)])), collapse = ", ")
  } else "Not available"
  data.frame(
    Field = c("CDM holder (organisation)", "Source release date", "CDM release date", "CDM version",
              "Vocabulary version", "Data available through (latest observation period end)",
              "Study period (index procedures)", "Follow-up and data cut-off",
              "Cohort entry and eligibility", "Outcome ascertainment", "Baseline characteristics (Table 1)",
              "Vocabulary tables", "Concepts deliberately not queried"),
    Value = c(.cdm_holder_org(if (!is.null(meta) && "cdm_holder" %in% names(meta)) meta$cdm_holder[1] else NA_character_),
              g("source_release_date"), g("cdm_release_date"), g("cdm_version"), g("vocabulary_version"),
              g("max_obs_period_end_date"),
              if (is.null(period)) "Not available" else period$index,
              if (is.null(period)) "Not available" else period$follow_up,
              paste("procedure_occurrence (open, suprainguinal and endovascular LER concept sets; index day classification);",
                    if (is.na(prior_days) || prior_days == 0) "person (age at index); observation_period (index must fall inside an observation period; no minimum prior observation)" else sprintf("person (age at index); observation_period (>= %d days prior observation)", as.integer(prior_days))),
              paste("condition_occurrence (myocardial infarction, stroke, heart failure, VTE, SSI, wound dehiscence, depression, chronic pain);",
                    "observation (stroke; impaired ambulation); procedure_occurrence (major and minor amputation, repeat revascularization);",
                    "visit_occurrence (inpatient readmission); death (all-cause mortality)"),
              baseline_tables,
              "concept, concept_ancestor (descendant expansion), concept_relationship and concept_synonym (cohort diagnostics only)",
              paste("Outcome concept sets use only the OMOP domains of their anchor concepts. Left out on purpose: 3 HCPCS prosthesis",
                    "device codes under major amputation (supplies, not amputation procedures); 5 neurological gait-disorder condition",
                    "concepts under impaired ambulation (gait apraxia, astasia-abasia and similar); 1 observation concept under SSI",
                    "(surgical incision wound of skin, not an infection).")),
    stringsAsFactors = FALSE)
}

# -- Study period ---------------------------------------------------------------------------
# The analysis imposes NO calendar restriction on the index date (no study window in the cohort definitions),
# so the period is a property of the data, derived here from the export:
#   * index calendar years  - FeatureExtraction "index year" covariates (analysis 6) for the all-LER target;
#                             Characterization omits a year with fewer than 5 patients or under 1% of the
#                             cohort, so completeness is checked against the cohort N and stated either way;
#   * data through         - the CDM's latest observation period end (cdm_source metadata).
# The exact first/last index DATE is not in the export (month-level series are not produced).

#' @return list(first_year, last_year, complete (do the reported years account for every patient?),
#'         n_reported, last_year_n) or NULL if the export has no index-year covariates.
derive_index_years <- function(binary, covariate_ref, target_settings, cohort_count, target_id) {
  if (is.null(binary) || is.null(covariate_ref) || is.null(target_settings)) return(NULL)
  ch_id <- target_settings$characterization_target_id[target_settings$target_id == target_id][1]
  yr_ids <- covariate_ref$covariate_id[covariate_ref$analysis_id == 6]
  b <- binary[binary$characterization_target_id == ch_id & binary$covariate_id %in% yr_ids, ]
  if (nrow(b) == 0L) return(NULL)
  yr <- as.integer(sub("^.*:\\s*", "", covariate_ref$covariate_name[match(b$covariate_id, covariate_ref$covariate_id)]))
  ok <- !is.na(yr)
  if (!any(ok)) return(NULL)
  n_total <- cohort_count$cohort_subjects[cohort_count$cohort_id == target_id][1]
  list(first_year = min(yr[ok]), last_year = max(yr[ok]), complete = isTRUE(sum(b$sum_value[ok]) == n_total),
       n_reported = sum(b$sum_value[ok]), last_year_n = sum(b$sum_value[ok][yr[ok] == max(yr[ok])]))
}

#' Sentences stating the study period and follow-up handling, shared by Methods and Supplemental Table S1.
#' @param idx derive_index_years() result (calendar-year fallback) or NULL.
#' @param data_through CDM latest observation period end.
#' @param dates One-row data.frame from agg_index_dates.csv for the all-LER cohort (exact first/last index date) or NULL.
#' @param fu_required TRUE if the export's cohort carries the 365-day follow-up-or-death eligibility rule.
#' @param n_excluded Patients excluded by that rule (NA if unknown).
describe_study_period <- function(idx, data_through, dates = NULL, fu_required = FALSE, n_excluded = NA) {
  through <- if (!is.null(data_through) && !is.na(data_through) && nzchar(data_through)) data_through else NA_character_
  have_dates <- !is.null(dates) && nrow(dates) > 0L && !is.na(dates$first_index_date[1]) && nzchar(as.character(dates$first_index_date[1]))
  yrs <- if (is.null(idx)) "an index period that could not be determined from this export" else
    sprintf("calendar years %d to %d%s", idx$first_year, idx$last_year,
            if (isTRUE(idx$complete)) " (these years account for every patient in the cohort)" else
              " (among years with at least 5 patients and 1% of the cohort; rarer years are not reported)")
  index <- paste0("No calendar restriction was applied to the index date: every first lower extremity revascularization in the CDM ",
                  "meeting the eligibility criteria was included. ",
                  if (have_dates) sprintf("The first index procedure included in the analysis was on %s and the last on %s",
                                          format(as.Date(dates$first_index_date[1]), "%B %d, %Y"), format(as.Date(dates$last_index_date[1]), "%B %d, %Y"))
                  else paste0("Index procedures occurred in ", yrs),
                  ".")
  follow_up <- if (fu_required) {
    paste0("To avoid loss to follow-up, patients were required to have at least 365 days of observation after the index procedure ",
           "or to have died within 365 days of it; patients without complete follow-up who were alive at the end of their observation were excluded",
           if (!is.na(n_excluded)) sprintf(" (n = %s)", suppress_display(n_excluded)) else "",
           ". Early deaths were retained so that mortality is not understated. Every patient analyzed therefore has complete follow-up through day 365, ",
           "or died before it, and death is handled as a competing event: for each outcome the report also gives the patients who died without it.")
  } else if (is.na(through)) "Not available" else
    sprintf("Outcomes are ascertained from day 1 through day 365 after the index procedure. Because the CDM's observation data end on %s, patients indexed after %s had less than 365 days of possible follow-up (and those indexed after %s less than 90 days, after %s less than 30 days); incidence is not censored for this.",
            through, format(as.Date(through) - 365, "%Y-%m-%d"), format(as.Date(through) - 90, "%Y-%m-%d"), format(as.Date(through) - 30, "%Y-%m-%d"))
  list(index = index, data_through = if (is.na(through)) "Not available" else through, follow_up = follow_up)
}

# -- Excluded patients (incomplete follow-up) -------------------------------------------------
# Inputs: cohort counts (index cohort and its EXCLUDED counterpart, id + 60), and the aggregate follow-up
# files written by pad-ler-pco-desc's R/extract_excluded_followup.R. All counts are small-cell suppressed
# upstream (-5 sentinel); this only formats them. Percentages are shown only when both numbers are usable.

.n_or_na <- function(x) { v <- suppressWarnings(as.numeric(x)); if (length(v) == 0L) NA_real_ else v[1] }
.cnt_pct <- function(n, denom) {
  n <- .n_or_na(n); denom <- .n_or_na(denom)
  if (is.na(n)) return("NA")
  if (n < 0 || (n > 0 && n < SMALL_CELL_THRESHOLD)) return(sprintf("<%d", SMALL_CELL_THRESHOLD))
  if (is.na(denom) || denom <= 0) return(suppress_display(n))
  sprintf("%s (%.1f%%)", suppress_display(n), 100 * n / denom)
}

#' Supplemental table: how many eligible patients were excluded for incomplete follow-up, by index type, and how
#' many of those were still under observation at the CDM's data cut-off (not really lost) versus lost before it.
build_excluded_counts_table <- function(cohort_count, exc_summary, cohort_names, target_ids, admin_days) {
  lab <- stats::setNames(short_target_name(cohort_names$cohort_name), cohort_names$cohort_definition_id)
  n_of  <- function(id) .n_or_na(cohort_count$cohort_subjects[cohort_count$cohort_id == id])
  grp_n <- function(id, g) .n_or_na(exc_summary$n_subjects[exc_summary$cohort_id == id + 60 & exc_summary$group == g])
  rows <- c("Eligible first LER before the follow-up rule",
            "Analyzed (complete 365-day follow-up, or died within 365 days)",
            "Excluded: alive, with < 365 days of observation after the index procedure",
            sprintf("   of whom still under observation at the data cut-off (observation ended within %d days of the CDM's latest observation end)", admin_days),
            "   of whom lost to follow-up before the data cut-off")
  out <- data.frame(Row = rows, stringsAsFactors = FALSE)
  for (t in target_ids) {
    inc <- n_of(t); exc <- n_of(t + 60)
    elig <- if (!is.na(inc) && !is.na(exc) && inc >= 0 && exc >= 0) inc + exc else NA_real_
    out[[lab[as.character(t)]]] <- c(
      if (is.na(elig)) "n/a" else suppress_display(elig),
      .cnt_pct(inc, elig),
      .cnt_pct(exc, elig),
      .cnt_pct(grp_n(t, "administrative_cutoff"), exc),
      .cnt_pct(grp_n(t, "lost_to_follow_up"), exc))
  }
  out
}

#' Supplemental table: observed follow-up of the excluded patients (all excluded, still under observation at the data
#' cut-off, lost before it): counts per follow-up bin and percentiles, for one index cohort (default all LER).
build_excluded_followup_table <- function(exc_bins, exc_summary, cohort_id = 9100301) {
  ex_id <- cohort_id + 60
  groups <- c(all = "All excluded", administrative_cutoff = "Still under observation at the data cut-off", lost_to_follow_up = "Lost before the data cut-off")
  bin_levels <- c("0-29", "30-89", "90-179", "180-269", "270-364")
  one <- function(g) {
    sm <- exc_summary[exc_summary$cohort_id == ex_id & exc_summary$group == g, ]
    n <- if (nrow(sm)) .n_or_na(sm$n_subjects[1]) else NA_real_
    bn <- exc_bins[exc_bins$cohort_id == ex_id & exc_bins$group == g, ]
    # Bin counts exist for ALL excluded only: per-group bins would be recoverable by subtraction from the 'all'
    # column (see extract_excluded_followup.R), so the two subgroup columns show percentiles but no bins.
    cnt <- if (g == "all") vapply(bin_levels, function(b) .cnt_pct(bn$n_subjects[bn$follow_up_days_bin == b], n), character(1))
           else rep("n/r", length(bin_levels))
    fmt <- function(x) if (is.na(x)) "n/r" else sprintf("%.0f", x)
    q <- if (nrow(sm) && !is.na(sm$median_days[1]))
      c(sprintf("%s (%s to %s)", fmt(sm$median_days[1]), fmt(sm$p25_days[1]), fmt(sm$p75_days[1])),
        sprintf("%s to %s", fmt(sm$p10_days[1]), fmt(sm$p90_days[1]))) else c("n/r", "n/r")
    c(if (is.na(n)) "NA" else suppress_display(n), "", cnt, q)
  }
  out <- data.frame(Row = c("Patients excluded (N)", "Observed follow-up after the index procedure, days:",
                            paste0("   ", sub("-", " to ", bin_levels)),
                            "Median (25th to 75th percentile), days", "10th to 90th percentile, days"),
                    stringsAsFactors = FALSE)
  for (g in names(groups)) out[[groups[[g]]]] <- one(g)
  out
}

#' Supplemental table: documented follow-up of the analyzed patients and of the excluded patients who were lost before the
#' data cut-off, by who documented it. Categories are mutually exclusive (see pad-ler-pco-desc R/extract_vascular_followup.R):
#' died within 365 days (analyzed only) | vascular surgery visit | visits but none vascular surgery ("lost by the vascular
#' team") | visits but no provider specialty recorded | no documented visit ("lost by the system").
build_vascular_followup_table <- function(vf, cohort_count, exc_summary, cohort_names, target_ids) {
  lab <- stats::setNames(short_target_name(cohort_names$cohort_name), cohort_names$cohort_definition_id)
  n_of <- function(id) .n_or_na(cohort_count$cohort_subjects[cohort_count$cohort_id == id])
  lost_n <- function(id) .n_or_na(exc_summary$n_subjects[exc_summary$cohort_id == id + 60 & exc_summary$group == "lost_to_follow_up"])
  cell <- function(id, pop, cat, denom) {
    r <- vf[vf$cohort_id == id & vf$population == pop & vf$category == cat, ]
    if (nrow(r) == 0L) return("0")   # no row = no patient in that category; a true zero is not disclosive, whatever the group total
    .cnt_pct(r$n_subjects[1], denom)
  }
  a_cats <- c(died_within_365d = "Died within 365 days",
              vascular_surgery_visit = "Alive: vascular surgery visit documented (care site or provider)",
              visits_no_vascular_surgery = "Alive: visits documented, none at a vascular surgery site/provider  [lost by the vascular team]",
              visits_no_site_or_specialty = "Alive: visits documented, no care site or provider specialty recorded",
              no_documented_visit = "Alive: no documented visit after the index procedure  [lost by the system]")
  l_cats <- c(vascular_surgery_visit = "Vascular surgery visit documented before observation ended (care site or provider)",
              visits_no_vascular_surgery = "Visits documented, none at a vascular surgery site/provider  [lost by the vascular team]",
              visits_no_site_or_specialty = "Visits documented, no care site or provider specialty recorded",
              no_documented_visit = "No documented visit after the index procedure  [lost by the system]")
  rows <- c("Analyzed patients (N)", unname(a_cats), "Excluded and lost before the data cut-off (N)", unname(l_cats))
  out <- data.frame(Row = rows, stringsAsFactors = FALSE)
  for (t in target_ids) {
    an <- n_of(t); ln <- lost_n(t)
    out[[lab[as.character(t)]]] <- c(
      if (is.na(an)) "NA" else suppress_display(an),
      vapply(names(a_cats), function(k) cell(t, "analyzed", k, an), character(1)),
      if (is.na(ln)) "NA" else suppress_display(ln),
      vapply(names(l_cats), function(k) cell(t, "excluded_lost", k, ln), character(1)))
  }
  out
}

# -- Figure 1: CONSORT-style patient flow ---------------------------------------------------
#' Draw the patient-flow (CONSORT-style) diagram and save it as a PNG; returns the path, or NULL when this export
#' lacks the follow-up eligibility rule (older exports) so the caller can skip the figure.
#'
#' Every number comes from the same suppressed aggregate inputs as Table 1 and Supplemental Tables S2-S4; nothing
#' new is queried. Suppressed cells print as "<5" (suppress_display). A category with no row in
#' agg_followup_vascular.csv is a true zero.
#'
#' Boxes, top to bottom: first LER -> (pre-follow-up rule exclusions) -> eligible first LER -> (excluded: alive with
#' < 365 d observation, split into still under observation at the cut-off vs lost, lost split by system / vascular
#' team) -> analyzed (incl. died within 365 d) -> the four index-type cohorts.
build_consort_figure <- function(attrition, inclusion, cohort_count, cohort_names, target_ids,
                                 exc_summary = NULL, vf = NULL, prior_days = 365, path = tempfile(fileext = ".png")) {
  all_id <- target_ids[1]
  a <- attrition[attrition$cohort_definition_id == all_id & attrition$mode_id == 1, ]
  a <- a[order(a$rule_sequence), ]
  fu_rule <- inclusion[inclusion$cohort_definition_id == all_id & grepl("365-day follow-up", inclusion$name), ]
  if (nrow(a) == 0L || nrow(fu_rule) == 0L) return(NULL)
  k <- match(fu_rule$rule_sequence[1], a$rule_sequence)
  if (is.na(k) || k < 2L) return(NULL)
  num <- function(x) suppressWarnings(as.numeric(x))
  n_vec <- num(a$person_count)
  n_first <- n_vec[1]; n_elig <- n_vec[k - 1L]; n_anal <- n_vec[k]; n_excl <- n_elig - n_anal
  f <- function(x) if (is.na(x)) "n/a" else suppress_display(x)
  # "n = 38" for a count, "n <5" for a suppressed one (never "n = <5").
  nn <- function(x) { s <- f(x); if (startsWith(s, "<")) paste0("n ", s) else paste0("n = ", s) }

  # Exclusions applied before the follow-up rule (e.g. age < 18), one line per rule that removed anyone.
  pre_lines <- character(0)
  if (k > 2L) for (i in 2:(k - 1L)) {
    d <- n_vec[i - 1L] - n_vec[i]
    nm <- inclusion$name[inclusion$cohort_definition_id == all_id & inclusion$rule_sequence == a$rule_sequence[i]][1]
    if (!is.na(d) && d > 0) pre_lines <- c(pre_lines, sprintf("%s: n = %s", if (grepl("^CLTI", nm)) "No CLTI diagnosis (rest pain or tissue loss)" else sub("^Age >= 18", "Age < 18", nm), f(d)))
  }

  # Excluded-box lines. Without the S2/S4 inputs the box shows only the total.
  ex_lines <- c("Excluded for incomplete follow-up", "(alive, < 365 days of observation)", nn(n_excl))
  if (!is.null(exc_summary) && nrow(exc_summary) > 0L) {
    g <- function(grp) num(exc_summary$n_subjects[exc_summary$cohort_id == all_id + 60 & exc_summary$group == grp][1])
    ex_lines <- c(ex_lines, "", sprintf("Still under observation at data cut-off: %s", nn(g("administrative_cutoff"))),
                  sprintf("Lost before data cut-off: %s", nn(g("lost_to_follow_up"))))
    if (!is.null(vf)) {
      v <- function(cat) { r <- vf[vf$cohort_id == all_id & vf$population == "excluded_lost" & vf$category == cat, ]
                           if (nrow(r) == 0L) "0" else suppress_display(r$n_subjects[1]) }
      vn <- function(z) if (startsWith(z, "<")) paste0("n ", z) else paste0("n = ", z)
      ex_lines <- c(ex_lines,
                    sprintf("   by the system (no documented visit): %s", vn(v("no_documented_visit"))),
                    sprintf("   by the vascular team (visits, none vascular): %s", vn(v("visits_no_vascular_surgery"))),
                    sprintf("   vascular visit documented: %s", vn(v("vascular_surgery_visit"))),
                    sprintf("   no care site/specialty recorded: %s", vn(v("visits_no_site_or_specialty"))))
    }
  }

  died <- if (!is.null(vf)) { r <- vf[vf$cohort_id == all_id & vf$population == "analyzed" & vf$category == "died_within_365d", ]
                              if (nrow(r) == 0L) "0" else suppress_display(r$n_subjects[1]) } else NA_character_
  an_lines <- c("Analyzed", nn(n_anal),
                if (!is.na(died)) sprintf("(includes %s who died within 365 days)", sub("^<", "fewer than ", died)) else NULL)

  lab <- stats::setNames(short_target_name(cohort_names$cohort_name), cohort_names$cohort_definition_id)
  type_ids <- target_ids[-1]
  type_lines <- lapply(type_ids, function(id)
    c(lab[[as.character(id)]], nn(num(cohort_count$cohort_subjects[cohort_count$cohort_id == id][1]))))

  # Layout in a 0-100 x 0-100 plane: main column at x = 35, side boxes at x = 78, type row across the bottom.
  box <- function(id, lines, x, y, w, h) data.frame(id = id, label = paste(lines, collapse = "\n"), x = x, y = y, w = w, h = h)
  boxes <- rbind(
    box("first", c("First lower extremity revascularization", if (is.na(prior_days) || prior_days == 0) "(no minimum prior observation)" else sprintf("(>= %d days prior observation)", as.integer(prior_days)), nn(n_first)), 35, 94, 40, 10),
    box("elig", c("Eligible first LER", nn(n_elig)), 35, 72, 40, 8),
    box("excl", ex_lines, 78, 58, 42, 3 + 2.4 * length(ex_lines)),
    box("anal", an_lines, 35, 44, 40, 10))
  if (length(pre_lines)) boxes <- rbind(boxes, box("pre", c("Excluded before follow-up rule", pre_lines), 78, 83, 38, 6 + 3.2 * (length(pre_lines) + 1L)))
  xs <- seq(14, 86, length.out = length(type_ids))
  for (i in seq_along(type_ids)) boxes <- rbind(boxes, box(paste0("t", i), type_lines[[i]], xs[i], 14, 21, 10))
  boxes$top <- boxes$y + boxes$h / 2; boxes$bot <- boxes$y - boxes$h / 2
  b <- function(id) boxes[boxes$id == id, ]

  arrows <- list(c(35, b("first")$bot, 35, b("elig")$top),
                 c(35, b("elig")$bot, 35, b("anal")$top))
  # Side-box connectors: a short horizontal arrow off the main column's arrow midpoint.
  mid1 <- (b("first")$bot + b("elig")$top) / 2; mid2 <- (b("elig")$bot + b("anal")$top) / 2
  arrows <- c(arrows, list(c(35, mid2, 78 - b("excl")$w / 2, mid2)))
  if (length(pre_lines)) arrows <- c(arrows, list(c(35, mid1, 78 - b("pre")$w / 2, mid1)))
  # Analyzed -> a horizontal bus -> each type box.
  bus_y <- (b("anal")$bot + 14 + 5) / 2
  arrows <- c(arrows, list(c(35, b("anal")$bot, 35, bus_y)))
  segs <- data.frame(x = numeric(), y = numeric(), xend = numeric(), yend = numeric())
  segs <- rbind(segs, data.frame(x = min(xs), y = bus_y, xend = max(xs), yend = bus_y))
  for (i in seq_along(type_ids)) arrows <- c(arrows, list(c(xs[i], bus_y, xs[i], 14 + 5)))
  ar <- as.data.frame(do.call(rbind, arrows)); names(ar) <- c("x", "y", "xend", "yend")

  p <- ggplot2::ggplot() +
    ggplot2::geom_segment(data = segs, ggplot2::aes(x = x, y = y, xend = xend, yend = yend), linewidth = 0.4) +
    ggplot2::geom_segment(data = ar, ggplot2::aes(x = x, y = y, xend = xend, yend = yend), linewidth = 0.4,
                          arrow = grid::arrow(length = grid::unit(0.12, "cm"), type = "closed")) +
    ggplot2::geom_rect(data = boxes, ggplot2::aes(xmin = x - w / 2, xmax = x + w / 2, ymin = y - h / 2, ymax = y + h / 2),
                       fill = "white", colour = "black", linewidth = 0.4) +
    ggplot2::geom_text(data = boxes, ggplot2::aes(x = x, y = y, label = label), size = 2.7, lineheight = 1.05) +
    ggplot2::coord_cartesian(xlim = c(0, 100), ylim = c(4, 102), expand = FALSE) +
    ggplot2::theme_void()
  ggplot2::ggsave(path, p, width = 7.2, height = 8.2, dpi = 200, bg = "white")
  path
}

#' Supplemental table: prior observation before the index procedure (analyzed patients), by index type. Band 0 = the
#' index date is the first day of observation (a patient new to the CDM, e.g. presenting and operated on the same day).
#' Bands come from extract_prior_observation.R (already suppressed upstream, -5 sentinel). The "< 365 days" row is the sum
#' of the five lower bands and is shown only when none of them is suppressed (otherwise "n/a"), so no suppressed count
#' can be reconstructed. A band with no row is a true zero.
PRIOR_OBS_BANDS <- c("0 (index date is the first day of observation)", "1-29", "30-89", "90-179", "180-364", "365 or more")
prior_obs_lt365 <- function(po, id) {
  r <- po[po$cohort_id == id & po$band != "365 or more", ]
  v <- suppressWarnings(as.numeric(r$n_subjects))
  if (any(v < 0, na.rm = TRUE)) NA_real_ else sum(v, na.rm = TRUE)
}
build_prior_observation_table <- function(po, cohort_count, cohort_names, target_ids) {
  lab <- stats::setNames(short_target_name(cohort_names$cohort_name), cohort_names$cohort_definition_id)
  n_of <- function(id) .n_or_na(cohort_count$cohort_subjects[cohort_count$cohort_id == id])
  rows <- c("Analyzed patients (N)", "Days of observation before the index date:",
            paste0("   ", sub("^0 ", "0 ", PRIOR_OBS_BANDS)), "Less than 365 days (any band above 365 or more excluded)")
  rows <- c("Analyzed patients (N)", "Days of observation before the index date:",
            paste0("   ", PRIOR_OBS_BANDS), "Fewer than 365 days of prior observation (sum of the first five bands)")
  out <- data.frame(Row = rows, stringsAsFactors = FALSE)
  for (t in target_ids) {
    an <- n_of(t)
    cell <- function(b) { r <- po[po$cohort_id == t & po$band == b, ]; if (nrow(r) == 0L) "0" else .cnt_pct(r$n_subjects[1], an) }
    lt <- prior_obs_lt365(po, t)
    out[[lab[as.character(t)]]] <- c(if (is.na(an)) "NA" else suppress_display(an), "",
                                     vapply(PRIOR_OBS_BANDS, cell, character(1)),
                                     if (is.na(lt)) "n/a" else .cnt_pct(lt, an))
  }
  out
}

#' Patients analyzed by follow-up horizon: eligible (analyzed 1-year cohort + excluded for incomplete follow-up),
#' analyzed at >= 1, 3 and 5 years (or death within). Returns NULL unless the 3-/5-year cohorts are in the export.
build_horizon_counts_table <- function(cohort_count, cohort_names, target_ids) {
  n <- function(id) { v <- .n_or_na(cohort_count$cohort_subjects[cohort_count$cohort_id == id]); v }
  if (all(is.na(vapply(target_ids + 70, n, numeric(1))))) return(NULL)
  lab <- stats::setNames(short_target_name(cohort_names$cohort_name), cohort_names$cohort_definition_id)
  out <- data.frame(Row = c("Eligible first LER with CLTI (before follow-up rule)",
                            "Analyzed: >= 1 year of follow-up, or death within 1 year",
                            "Analyzed: >= 3 years of follow-up, or death within 3 years",
                            "Analyzed: >= 5 years of follow-up, or death within 5 years"), stringsAsFactors = FALSE)
  for (t in target_ids) {
    a1 <- n(t); ex <- n(t + 60); a3 <- n(t + 70); a5 <- n(t + 80)
    elig <- if (!is.na(a1) && !is.na(ex) && a1 >= 0 && ex >= 0) a1 + ex else NA_real_
    out[[lab[as.character(t)]]] <- c(if (is.na(elig)) "n/a" else suppress_display(elig),
                                      .cnt_pct(a1, elig), .cnt_pct(a3, elig), .cnt_pct(a5, elig))
  }
  out
}

# -- PRIMARY outcome tables: competing-risk cumulative incidence with IPCW (agg_cif.csv) ----------------
# Produced by pad-ler-pco-desc R/extract_cumulative_incidence.R. One population per horizon (patients indexed early
# enough to be observed to it); loss to follow-up handled by inverse-probability-of-censoring weights; death competing.
# Counts below the small-cell threshold arrive as the -5 sentinel with the dependent proportions already blanked.
HORIZON_DAYS_LABEL <- c(`30` = "30 Days", `90` = "90 Days", `365` = "1 Year", `1095` = "3 Years", `1825` = "5 Years")
.pct_ci <- function(p, l, u) if (is.na(p)) NA_character_ else sprintf("%.1f%% (%.1f-%.1f)", 100 * p, 100 * l, 100 * u)

#' @param value "outcome" = cumulative incidence of the outcome; "died_without" = died without the outcome (competing).
#' @param estimator "ipcw" (covariate weights) or "km" (no covariates; Aalen-Johansen).
build_cif_table <- function(cif, outcome_def, cohort_names, target_ids, horizon, value = c("outcome", "died_without"), estimator = "ipcw", outcome_ids = NULL) {
  value <- match.arg(value)
  lab <- stats::setNames(short_target_name(cohort_names$cohort_name), cohort_names$cohort_definition_id)
  od <- outcome_def[!duplicated(outcome_def$outcome_cohort_definition_id) & outcome_def$outcome_cohort_definition_id < COMPOSITE_ID_FLOOR, ]
  if (value == "died_without") od <- od[od$outcome_cohort_definition_id != MORTALITY_OUTCOME_ID, ]
  if (!is.null(outcome_ids)) od <- od[match(outcome_ids, od$outcome_cohort_definition_id, nomatch = 0L), , drop = FALSE]   # keep the requested order
  out <- data.frame(Outcome = short_outcome_name(od$outcome_name), stringsAsFactors = FALSE)
  for (t in target_ids) {
    cells <- vapply(od$outcome_cohort_definition_id, function(oid) {
      r <- cif[cif$type_id == t & cif$outcome_id == oid & cif$horizon_days == horizon & cif$estimator == estimator, ]
      if (nrow(r) == 0L) return("NA")
      n <- r$persons_in_population[1]
      if (n < 0) return(sprintf("<%d patients", SMALL_CELL_THRESHOLD))
      if (value == "outcome") {
        if (r$events_outcome_observed[1] < 0) return(sprintf("<%d events / N=%s", SMALL_CELL_THRESHOLD, suppress_display(n)))
        s <- .pct_ci(r$cif_outcome[1], r$cif_outcome_lcl[1], r$cif_outcome_ucl[1])
      } else {
        if (r$events_death_observed[1] < 0) return(sprintf("<%d deaths / N=%s", SMALL_CELL_THRESHOLD, suppress_display(n)))
        s <- .pct_ci(r$cif_death_without_outcome[1], r$cif_death_without_outcome_lcl[1], r$cif_death_without_outcome_ucl[1])
      }
      if (is.na(s)) "NA" else sprintf("%s [N=%s]", s, suppress_display(n))
    }, character(1))
    out[[lab[as.character(t)]]] <- cells
  }
  out
}

#' Comparison of the three estimators for the all-LER group: IPCW (primary), covariate-free Aalen-Johansen, and the
#' cohort-based CohortIncidence tables (complete case among patients with that much follow-up). `key_only` keeps four
#' headline outcomes for the main text.
build_estimator_comparison <- function(cif, ci_summary, outcome_def, ci_tar, horizons, all_id, key_only = TRUE, outcome_ids = NULL) {
  od <- outcome_def[!duplicated(outcome_def$outcome_cohort_definition_id) & outcome_def$outcome_cohort_definition_id < COMPOSITE_ID_FLOOR, ]
  if (!is.null(outcome_ids)) od <- od[match(outcome_ids, od$outcome_cohort_definition_id, nomatch = 0L), , drop = FALSE]
  else if (key_only) od <- od[od$outcome_cohort_definition_id %in% c(MORTALITY_OUTCOME_ID, 9100317, 9100319, 9100320), ]
  rows <- list()
  for (i in seq_len(nrow(od))) for (h in horizons) {
    oid <- od$outcome_cohort_definition_id[i]
    g <- function(est) { r <- cif[cif$type_id == all_id & cif$outcome_id == oid & cif$horizon_days == h & cif$estimator == est, ]
                         if (nrow(r) == 0L) return("NA")
                         if (r$events_outcome_observed[1] < 0 || r$persons_in_population[1] < 0) return(sprintf("<%d events", SMALL_CELL_THRESHOLD))
                         .pct_ci(r$cif_outcome[1], r$cif_outcome_lcl[1], r$cif_outcome_ucl[1]) }
    tid <- ci_tar$tar_id[ci_tar$tar_end_offset == h][1]
    tgt <- if (h == 1095) all_id + 70 else if (h == 1825) all_id + 80 else all_id
    # Cohort-based column: the in-house complete-case estimator (agg_cif estimator "cohort", ALL deaths from the death table) when the export
    # has it; otherwise the CohortIncidence table (which cannot count deaths recorded after observation ended).
    cr <- cif[cif$type_id == all_id & cif$outcome_id == oid & cif$horizon_days == h & cif$estimator == "cohort", ]
    cb <- ci_summary[ci_summary$TARGET_COHORT_DEFINITION_ID == tgt & ci_summary$TAR_ID == tid & ci_summary$OUTCOME_ID == od$outcome_id[i], ]
    cbs <- if (nrow(cr) == 1L) {
      ne <- cr$events_outcome_observed[1]; nr <- cr$persons_in_population[1]
      if (nr < 0) sprintf("<%d patients", SMALL_CELL_THRESHOLD) else if (ne < 0) sprintf("<%d / %s", SMALL_CELL_THRESHOLD, suppress_display(nr))
      else sprintf("%.1f%% (%s / %s)", 100 * ne / nr, suppress_display(ne), suppress_display(nr))
    } else if (nrow(cb) == 0L) "NA" else {
      ne <- suppressWarnings(as.numeric(cb$PERSON_OUTCOMES[1])); nr <- suppressWarnings(as.numeric(cb$PERSONS_AT_RISK[1]))
      if (is.na(ne) || is.na(nr) || nr <= 0) "NA" else if (ne < 0) sprintf("<%d / %s", SMALL_CELL_THRESHOLD, suppress_display(nr))
      else sprintf("%.1f%% (%s / %s)", 100 * ne / nr, suppress_display(ne), suppress_display(nr)) }
    rows[[length(rows) + 1L]] <- data.frame(Outcome = short_outcome_name(od$outcome_name[i]), Horizon = HORIZON_DAYS_LABEL[[as.character(h)]],
      `IPCW (primary)` = g("ipcw"), `Without covariates (Aalen-Johansen)` = g("km"), `Cohort-based (events / at risk)` = cbs,
      stringsAsFactors = FALSE, check.names = FALSE)
  }
  do.call(rbind, rows)
}

#' Censoring-model diagnostics: how many patients were lost, whether the covariate (Cox) model was used, weight spread.
build_cif_diagnostics_table <- function(diag) {
  d <- diag[diag$estimator == "ipcw", ]
  d <- d[order(d$censoring_definition, d$horizon_days), ]
  data.frame(Horizon = HORIZON_DAYS_LABEL[as.character(d$horizon_days)],
             `Censoring definition` = ifelse(d$censoring_definition == "mortality", "All-cause mortality", "Other outcomes"),
             `Censoring model` = ifelse(d$model_used == "cox", "Cox (covariates)", ifelse(d$model_used == "km_fallback", "Kaplan-Meier (Cox not fitted)", d$model_used)),
             `Patients in population` = suppress_display(d$persons_in_population),
             `Lost to follow-up` = suppress_display(d$persons_lost_to_follow_up),
             `Weight median` = sprintf("%.2f", d$weight_median), `Weight 99th pct` = sprintf("%.2f", d$weight_p99),
             `Weight max` = sprintf("%.2f", d$weight_max), `Effective sample size` = sprintf("%.0f", d$effective_sample_size),
             stringsAsFactors = FALSE, check.names = FALSE)
}

# -- Outcome grouping for the report (study-team decision 2026-11-21) -----------------------------------------------------------
# Tables are organised BY OUTCOME (rows = time windows, columns = index procedure type), not by date.
#   PERIOP_IDS    perioperative complications: reported at 30 days ONLY
#   LONGTERM_IDS  limb / patient-centered / survival outcomes and readmission: reported at 30 d, 90 d, 1, 3 and 5 years
#   SUPP_IDS      not in the main text (depression): all windows, supplement only
PERIOP_IDS   <- c(9100311, 9100312, 9100313, 9100314, 9100315, 9100316)   # MI, stroke, heart failure, VTE, SSI, wound dehiscence
LONGTERM_IDS <- c(9100317, 9100318, 9100322, 9100323, 9100319, 9100320, 9100310)   # major amp, minor amp, chronic pain, impaired ambulation, repeat LER, readmission, death
SUPP_IDS     <- c(9100321)                                                   # depression
OUTCOME_WINDOWS <- c(30, 90, 365, 1095, 1825)

#' One outcome across time windows: rows = windows, columns = index procedure types, cell = cumulative incidence percent (95% CI) [N].
build_cif_outcome_table <- function(cif, outcome_def, cohort_names, target_ids, outcome_id, windows = OUTCOME_WINDOWS,
                                    value = c("outcome", "died_without"), estimator = "ipcw") {
  value <- match.arg(value)
  windows <- intersect(windows, unique(cif$horizon_days))
  lab <- stats::setNames(short_target_name(cohort_names$cohort_name), cohort_names$cohort_definition_id)
  out <- data.frame(Window = sub(" Days", " days", sub(" Year", " year", HORIZON_DAYS_LABEL[as.character(windows)])), stringsAsFactors = FALSE)
  for (t in target_ids) {
    out[[lab[as.character(t)]]] <- vapply(windows, function(w) {
      r <- cif[cif$type_id == t & cif$outcome_id == outcome_id & cif$horizon_days == w & cif$estimator == estimator, ]
      if (nrow(r) == 0L) return("NA")
      n <- r$persons_in_population[1]
      if (n < 0) return(sprintf("<%d patients", SMALL_CELL_THRESHOLD))
      if (value == "outcome") {
        if (r$events_outcome_observed[1] < 0) return(sprintf("<%d events / N=%s", SMALL_CELL_THRESHOLD, suppress_display(n)))
        s <- .pct_ci(r$cif_outcome[1], r$cif_outcome_lcl[1], r$cif_outcome_ucl[1])
      } else {
        if (r$events_death_observed[1] < 0) return(sprintf("<%d deaths / N=%s", SMALL_CELL_THRESHOLD, suppress_display(n)))
        s <- .pct_ci(r$cif_death_without_outcome[1], r$cif_death_without_outcome_lcl[1], r$cif_death_without_outcome_ucl[1])
      }
      if (is.na(s)) "NA" else sprintf("%s [N=%s]", s, suppress_display(n))
    }, character(1))
  }
  out
}

#' Length of stay of the index hospitalization by index type (agg_index_los.csv, extract_index_los.R): median (IQR), mean, 90th percentile,
#' same-day / >= 7 d / >= 14 d counts, days from the procedure to discharge. Counts below the threshold arrive as -5 (already complementary-suppressed).
build_los_table <- function(los, cohort_names, target_ids) {
  lab <- stats::setNames(short_target_name(cohort_names$cohort_name), cohort_names$cohort_definition_id)
  rows <- c("Patients (N)", "With an inpatient stay containing the index date, n (%)", "Length of stay, days from admission to discharge:",
            "   Median (25th to 75th percentile)", "   Mean", "   90th percentile",
            "   Same-day stay (0 days), n (% of stays)", "   7 days or more, n (% of stays)", "   14 days or more, n (% of stays)",
            "Days from the index procedure to discharge: median (25th to 75th percentile)")
  out <- data.frame(Row = rows, stringsAsFactors = FALSE)
  f1 <- function(x) if (is.na(x)) "n/r" else sprintf("%.1f", x)
  for (t in target_ids) {
    r <- los[los$group == t, ]
    if (nrow(r) == 0L) { out[[lab[as.character(t)]]] <- rep("NA", length(rows)); next }
    npat <- r$n_patients[1]; nst <- r$n_inpatient_stay[1]
    out[[lab[as.character(t)]]] <- c(
      suppress_display(npat),
      .cnt_pct(nst, npat),
      "",
      if (is.na(r$los_median_days[1])) "n/r" else sprintf("%s (%s to %s)", f1(r$los_median_days[1]), f1(r$los_p25_days[1]), f1(r$los_p75_days[1])),
      f1(r$mean_los_days[1]), f1(r$los_p90_days[1]),
      .cnt_pct(r$n_los_0_days[1], nst), .cnt_pct(r$n_los_7_or_more_days[1], nst), .cnt_pct(r$n_los_14_or_more_days[1], nst),
      if (is.na(r$post_median_days[1])) "n/r" else sprintf("%s (%s to %s)", f1(r$post_median_days[1]), f1(r$post_p25_days[1]), f1(r$post_p75_days[1])))
  }
  out
}

# -- Table 1 (curated), non-home discharge and discharge disposition ---------------------------------------------------------------------
#' Curated Table 1 from agg_table1.csv (extract_table1.R): age, sex, race, ethnicity as in pad-amp-nhd-val, plus diabetes, ESRD, CAD and CLTI presentation.
build_table1_curated <- function(t1, cohort_names, target_ids) {
  lab <- stats::setNames(short_target_name(cohort_names$cohort_name), cohort_names$cohort_definition_id)
  g <- function(t) t1[t1$group == t, ]
  v <- function(r, col) if (nrow(r) == 0L || !col %in% names(r)) NA_real_ else suppressWarnings(as.numeric(r[[col]][1]))
  any_pos <- function(col) any(vapply(target_ids, function(t) { x <- v(g(t), col); !is.na(x) && x != 0 }, logical(1)))   # a row is shown if any group has a non-zero (or suppressed) value
  def <- list(
    list("Patients (N)", NULL, "n"),
    list("Age, median (IQR), years", NULL, "age"),
    list("Sex", NULL, "hdr"), list("   Male", "n_male", "cnt"), list("   Female", "n_female", "cnt"), list("   Other / not recorded", "n_sex_other", "cnt_opt"),
    list("Race", NULL, "hdr"), list("   White", "n_race_white", "cnt"), list("   Black or African American", "n_race_black", "cnt"),
    list("   Asian, American Indian or Alaska Native, or other", "n_race_other", "cnt"), list("   Race not recorded", "n_race_unrecorded", "cnt_opt"),
    list("Ethnicity", NULL, "hdr"), list("   Hispanic or Latino", "n_eth_hispanic", "cnt"), list("   Not Hispanic or Latino", "n_eth_not_hispanic", "cnt"),
    list("   Ethnicity not recorded", "n_eth_unrecorded", "cnt_opt"),
    list("Comorbidities (recorded on or before the index date)", NULL, "hdr"),
    list("   Diabetes mellitus", "n_diabetes", "cnt"), list("   End-stage renal disease / dialysis dependence", "n_esrd", "cnt"),
    list("   Coronary artery disease", "n_cad", "cnt"),
    list("CLTI presentation (365 days before to index date; not mutually exclusive)", NULL, "hdr"),
    list("   Tissue loss (ischemic ulcer or gangrene)", "n_tissue_loss", "cnt"), list("   Ischemic rest pain", "n_rest_pain", "cnt"))
  keep <- vapply(def, function(d) d[[3]] != "cnt_opt" || any_pos(d[[2]]), logical(1))
  def <- def[keep]
  out <- data.frame(Characteristic = vapply(def, function(d) d[[1]], character(1)), stringsAsFactors = FALSE)
  for (t in target_ids) {
    r <- g(t); N <- v(r, "n_patients")
    out[[lab[as.character(t)]]] <- vapply(def, function(d) {
      switch(d[[3]],
        n = suppress_display(N),
        age = { m <- v(r, "age_median"); if (is.na(m)) "n/r" else sprintf("%d (%d-%d)", as.integer(floor(m)), as.integer(floor(v(r, "age_p25"))), as.integer(floor(v(r, "age_p75")))) },
        hdr = "",
        .cnt_pct(v(r, d[[2]]), N))
    }, character(1))
  }
  out
}

#' Wilson 95% interval for a proportion x / n (used for non-home discharge, which is a proportion at discharge, not a time-to-event estimate).
.wilson <- function(x, n, z = 1.96) {
  p <- x / n; den <- 1 + z^2 / n
  c(center = p, lcl = (p + z^2 / (2 * n) - z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / den,
    ucl = (p + z^2 / (2 * n) + z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / den)
}
#' Non-home discharge rows for the 30-day perioperative table (same cell format): percent (Wilson 95% CI) [N = patients with a known disposition].
periop_nhd_rows <- function(disp, cohort_names, target_ids, col_names) {
  cell <- function(t, alive) {
    r <- disp[disp$group == t, ]; if (nrow(r) == 0L) return("NA")
    known <- r$n_known_disposition[1]; x <- if (alive) r$n_nonhome_alive[1] else r$n_nonhome[1]
    den <- if (alive) { e <- r$n_expired[1]; if (known < 0 || e < 0) NA_real_ else known - e } else known
    if (is.na(den) || den < 0) return("n/a")
    if (den < SMALL_CELL_THRESHOLD) return(sprintf("<%d patients", SMALL_CELL_THRESHOLD))
    if (x < 0) return(sprintf("<%d events / N=%s", SMALL_CELL_THRESHOLD, suppress_display(den)))
    w <- .wilson(x, den); sprintf("%.1f%% (%.1f-%.1f) [N=%s]", 100 * w[["center"]], 100 * w[["lcl"]], 100 * w[["ucl"]], suppress_display(den))
  }
  rows <- data.frame(Outcome = c("Non-home discharge (index hospitalization)", "Non-home discharge, among patients discharged alive"), stringsAsFactors = FALSE)
  for (i in seq_along(target_ids)) rows[[col_names[i]]] <- c(cell(target_ids[i], FALSE), cell(target_ids[i], TRUE))
  rows
}
#' Discharge disposition of the index hospitalization (agg_index_disposition.csv).
build_disposition_table <- function(disp, cohort_names, target_ids) {
  lab <- stats::setNames(short_target_name(cohort_names$cohort_name), cohort_names$cohort_definition_id)
  rows <- c("Patients with an inpatient stay containing the index date (N)", "Disposition recorded (known), n (% of stays)",
            "   Home (including home health), n (% of known)", "   Non-home, n (% of known)", "      of which died during the stay, n (% of non-home)",
            "      of which discharged alive to a facility or other non-home setting, n (% of non-home)")
  out <- data.frame(Row = rows, stringsAsFactors = FALSE)
  for (t in target_ids) {
    r <- disp[disp$group == t, ]
    if (nrow(r) == 0L) { out[[lab[as.character(t)]]] <- rep("NA", length(rows)); next }
    st <- r$n_inpatient_stay[1]; kn <- r$n_known_disposition[1]; nh <- r$n_nonhome[1]
    out[[lab[as.character(t)]]] <- c(suppress_display(st), .cnt_pct(kn, st), .cnt_pct(r$n_home[1], kn), .cnt_pct(nh, kn), .cnt_pct(r$n_expired[1], nh), .cnt_pct(r$n_nonhome_alive[1], nh))
  }
  out
}

# =============================================================================
# Phenotype definitions and validation status (Supplemental table).
# pst  = agg_phenotype_status.csv (one row per phenotype group, from inst/phenotype_status.yaml + the cohort files' fingerprints)
# val  = agg_pco_validation.csv or NULL (chart-review results; absent until a validation round is scored and exported)
# Returns a data.frame: Phenotype | Definition source | Status | Chart-review result. The result column shows n/denominator and the
# Wilson 95% CI of the group's validation_variable / validation_stat row; cells already suppressed upstream pass through as "<5".
# =============================================================================
build_phenotype_status_table <- function(pst, val = NULL) {
  fmt <- function(r) {
    if (is.null(r) || !nrow(r)) return("not yet validated")
    r <- r[1, ]; num <- function(x) suppressWarnings(as.numeric(x))
    if (is.na(num(r$denominator)) || is.na(num(r$estimate))) return("<5 (suppressed)")
    sprintf("%s: %.0f%% (%.0f%%-%.0f%%), %s/%s", r$stat, 100 * num(r$estimate), 100 * num(r$lcl), 100 * num(r$ucl), r$n, r$denominator)
  }
  lab <- c(unvalidated = "Not yet validated", in_development = "Being refined", validated = "Validated", structured = "Structured field or rule; not chart-reviewed")
  res <- vapply(seq_len(nrow(pst)), function(i) {
    vv <- pst$validation_variable[i]; ss <- pst$validation_stat[i]
    if (is.na(vv) || !nzchar(vv) || is.null(val)) return(if (pst$status[i] == "structured") "n/a" else "not yet validated")
    fmt(val[val$variable == vv & val$stat == ss, , drop = FALSE])
  }, character(1))
  data.frame(Phenotype = pst$label, `Definition source` = pst$source, Status = unname(lab[pst$status]), `Chart-review result` = res,
             check.names = FALSE, stringsAsFactors = FALSE)
}
