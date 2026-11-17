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
  x <- sub("^\\[DVI\\]\\s*PCO LER index\\s*-?\\s*", "", x)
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
  out[[length(out) + 1]] <- header(sprintf("Medications (drug groups, prior 365 days; top %d by prevalence in all LER)", n_drugs))
  out[[length(out) + 1]] <- rows_for(top_in(410, n_drugs))
  tb <- do.call(rbind, Filter(Negate(is.null), out))
  names(tb) <- c("Characteristic", cols)
  rownames(tb) <- NULL
  tb
}

# Incidence table for one time-at-risk window: rows = outcomes, columns = LER types.
# Cell = "events/at-risk (pct)"; events censored by Strategus (-5 sentinel) show "<5/N".
build_incidence_table <- function(ci_summary, outcome_def, cohort_names, target_ids, tar_id) {
  s <- ci_summary[ci_summary$TAR_ID == tar_id & ci_summary$TARGET_COHORT_DEFINITION_ID %in% target_ids, ]
  lab <- stats::setNames(short_target_name(cohort_names$cohort_name), cohort_names$cohort_definition_id)
  od  <- outcome_def[!duplicated(outcome_def$outcome_id), ]
  out <- data.frame(Outcome = short_outcome_name(od$outcome_name), stringsAsFactors = FALSE)
  for (t in target_ids) {
    cells <- vapply(seq_len(nrow(od)), function(i) {
      r <- s[s$TARGET_COHORT_DEFINITION_ID == t & s$OUTCOME_ID == od$outcome_id[i], ]
      if (nrow(r) == 0L) return("NA")
      n_ev <- suppressWarnings(as.numeric(r$PERSON_OUTCOMES[1])); n_risk <- suppressWarnings(as.numeric(r$PERSONS_AT_RISK[1]))
      if (is.na(n_ev) || is.na(n_risk) || n_risk <= 0) return("NA")
      if (n_ev < 0) return(sprintf("<%d / %s", SMALL_CELL_THRESHOLD, suppress_display(n_risk)))
      sprintf("%s / %s (%.1f%%)", suppress_display(n_ev), suppress_display(n_risk), 100 * n_ev / n_risk)
    }, character(1))
    out[[paste0(lab[as.character(t)])]] <- cells
  }
  out
}
