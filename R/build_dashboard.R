# =============================================================================
# R/build_dashboard.R — interactive outcomes dashboard (one self-contained HTML file) from the AGGREGATE export
#
# PURPOSE
#   Turns the suppressed cumulative-incidence tables written by R/extract_cumulative_incidence.R into a single HTML page that a
#   clinician can open offline in any browser: pick an outcome, compare index procedure types over 30 days to 5 years with 95%
#   bootstrap intervals, switch estimator (IPCW primary / Aalen-Johansen / complete-case) to see how the method changes the answer,
#   compare complementary baseline groups side by side (under 65 vs 65 or older, male vs female, diabetes vs none, dialysis-dependent ESRD vs none) when the export carries
#   agg_cif_subgroups.csv, and see at each horizon who had the outcome, died without it, or is alive without it.
#
# INPUTS   <input_dir>/agg_cif.csv              (required; same file the report repo reads)
#          <input_dir>/agg_cif_subgroups.csv    (optional; subgroup estimates, added 2026-11-22)
#          <input_dir>/_report_config.yaml      (optional; CDM name for the page header)
#          inst/dashboard/dashboard_template.html (page layout, styles and JavaScript; data are injected at __DATA__)
# OUTPUT   <output_file> (default reports/dashboard/pco_outcomes_dashboard.html)
#
# DATA HANDLING
#   * NO DATABASE ACCESS. Reads only aggregate, already-suppressed CSVs, so it can run on the secure host or on a
#     laptop from an approved export (export_data/.extracted/report_inputs).
#   * Suppression is RE-APPLIED defensively: a cell whose observed outcome count is the -minCellCount sentinel, 1 to minCellCount-1,
#     or whose proportion is blank is shown as "<5 events"; the died-without-outcome share is hidden whenever the outcome cell is.
#   * The page embeds the numbers it shows and nothing else (no person-level data exist in the inputs).
#   * Base R only (no extra packages), so the study's renv.lock is unchanged.
#
# USAGE
#   source("R/build_dashboard.R")
#   build_dashboard()                                                              # after GenerateReport.R has extracted an export
#   build_dashboard(input_dir = "prcc_data/<extracted>/report_inputs")             # or point at any extracted export
# =============================================================================

#' Build the interactive outcomes dashboard.
#' @param input_dir Folder holding agg_cif.csv (and optionally agg_cif_subgroups.csv, _report_config.yaml).
#' @param output_file Path of the HTML file to write.
#' @param template Path of the HTML template (placeholders __DATA__ and __SUBTITLE__).
#' @param minCellCount Small-cell threshold used to re-check suppression (must match the extraction).
#' @param subtitle Header line; NULL builds one from _report_config.yaml and the export date.
#' @return Invisibly, the output path.
build_dashboard <- function(input_dir = file.path("export_data", ".extracted", "report_inputs"),
                            output_file = file.path("reports", "dashboard", "pco_outcomes_dashboard.html"),
                            template = file.path("inst", "dashboard", "dashboard_template.html"),
                            minCellCount = 5L, subtitle = NULL) {
  f_main <- file.path(input_dir, "agg_cif.csv")
  if (!file.exists(f_main)) stop("agg_cif.csv not found in ", input_dir, " (run extract_cumulative_incidence() first)")
  if (!file.exists(template)) stop("dashboard template not found: ", template)

  # ============ 1. read and tidy the aggregate tables ============
  # Convert one table into compact JSON rows: [type, outcome, horizon, estimator, N, events, cif, lcl, ucl, died_without].
  # type and outcome are stored as offsets from the cohort-id block (9100300) to keep the page small; the template maps them back
  # to labels (1 = all, 2 = open, 3 = endovascular, 4 = hybrid, 5 = unspecified; 10 = mortality ... 23 = impaired ambulation).
  to_rows <- function(d) {
    num <- function(x) suppressWarnings(as.numeric(x))
    ev <- num(d$events_outcome_observed)
    dv <- num(d$events_death_observed)
    pct <- function(x) round(100 * num(x), 2)
    # suppressed if sentinel (negative), a small positive count, or a blank proportion
    sup_o <- is.na(ev) | ev < 0 | (ev > 0 & ev < minCellCount) | is.na(num(d$cif_outcome))
    sup_d <- sup_o | is.na(dv) | dv < 0 | (dv > 0 & dv < minCellCount) | is.na(num(d$cif_death_without_outcome))
    js <- function(x) ifelse(is.na(x), "null", format(x, scientific = FALSE, trim = TRUE))
    n_pop <- num(d$persons_in_population)
    sprintf("[%d,%d,%d,\"%s\",%s,%s,%s,%s,%s,%s]",
            as.integer(num(d$type_id) - 9100300), as.integer(num(d$outcome_id) - 9100300), as.integer(num(d$horizon_days)),
            d$estimator,
            js(ifelse(n_pop < 0, NA, n_pop)),
            js(ifelse(sup_o, NA, ev)),
            js(ifelse(sup_o, NA, pct(d$cif_outcome))), js(ifelse(sup_o, NA, pct(d$cif_outcome_lcl))), js(ifelse(sup_o, NA, pct(d$cif_outcome_ucl))),
            js(ifelse(sup_d, NA, pct(d$cif_death_without_outcome))))
  }
  main <- utils::read.csv(f_main, stringsAsFactors = FALSE)
  parts <- c(sprintf("\"all\":[%s]", paste(to_rows(main), collapse = ",")))

  f_sg <- file.path(input_dir, "agg_cif_subgroups.csv")
  if (file.exists(f_sg)) {
    sg <- utils::read.csv(f_sg, stringsAsFactors = FALSE)
    for (k in intersect(c("age65", "age_lt65", "female", "male", "diabetes", "no_diabetes", "esrd", "no_esrd"), unique(sg$subgroup))) {
      parts <- c(parts, sprintf("\"%s\":[%s]", k, paste(to_rows(sg[sg$subgroup == k, , drop = FALSE]), collapse = ",")))
    }
    message("[dashboard] subgroups included: ", paste(intersect(c("age65", "age_lt65", "female", "male", "diabetes", "no_diabetes", "esrd", "no_esrd"), unique(sg$subgroup)), collapse = ", "))
  } else {
    message("[dashboard] no agg_cif_subgroups.csv in this export; the subgroup selector will show 'not in this export'")
  }
  data_json <- paste0("{", paste(parts, collapse = ","), "}")

  # ============ 2. header line ============
  if (is.null(subtitle)) {
    cdm <- NA_character_
    f_cfg <- file.path(input_dir, "_report_config.yaml")
    if (file.exists(f_cfg)) {
      ln <- grep("^cdm_database_name:", readLines(f_cfg, warn = FALSE), value = TRUE)
      if (length(ln)) cdm <- trimws(sub("^cdm_database_name:", "", ln[1]))
    }
    subtitle <- paste0(if (!is.na(cdm)) paste0("CDM: ", cdm, " \u00b7 ") else "",
                       "pad-ler-pco-desc \u00b7 aggregate export of ", format(file.mtime(f_main), "%Y-%m-%d"),
                       " \u00b7 counts under ", minCellCount, " suppressed")
  }
  # escape for safe insertion into HTML text
  subtitle <- gsub("&", "&amp;", subtitle, fixed = TRUE); subtitle <- gsub("<", "&lt;", subtitle, fixed = TRUE)

  # ============ 3. inject and write ============
  # read and write as raw UTF-8 bytes so the result does not depend on the R session's locale
  html <- readChar(template, file.info(template)$size, useBytes = TRUE)
  Encoding(html) <- "UTF-8"
  inject <- function(h, ph, val) {           # literal replacement (sub() would interpret backslashes in the value)
    i <- regexpr(ph, h, fixed = TRUE); if (i < 0) stop("placeholder ", ph, " missing from template")
    paste0(substr(h, 1, i - 1), val, substr(h, i + nchar(ph), nchar(h)))
  }
  html <- inject(html, "__DATA__", data_json)
  html <- inject(html, "__SUBTITLE__", subtitle)
  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  writeBin(charToRaw(enc2utf8(html)), output_file)
  message("[dashboard] Wrote ", output_file, " (", round(file.size(output_file) / 1024), " KB)")
  invisible(output_file)
}
