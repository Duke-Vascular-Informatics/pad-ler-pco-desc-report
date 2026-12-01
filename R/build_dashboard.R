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
#          <input_dir>/agg_cif_settings.csv     (optional; death-capture date for the methods note)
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
#   * SYNTHETIC vs REAL: when _report_config.yaml names a synthetic CDM (cdm_database_name matching "synth"), the page is
#     labelled SYNTHETIC in the browser tab, the header and a red banner, so a demo built from Synthea data can never be
#     mistaken for real results. A real export gets the "Preliminary" banner instead. See BuildSyntheticDashboard.R.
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
#' @param synthetic TRUE/FALSE, or NULL (default) to detect it from cdm_database_name in _report_config.yaml.
#' @param banner Banner text under the filters; NULL picks the synthetic or the preliminary-results wording.
#' @return Invisibly, the output path.
build_dashboard <- function(input_dir = file.path("export_data", ".extracted", "report_inputs"),
                            output_file = file.path("reports", "dashboard", "pco_outcomes_dashboard.html"),
                            template = file.path("inst", "dashboard", "dashboard_template.html"),
                            minCellCount = 5L, subtitle = NULL, synthetic = NULL, banner = NULL) {
  f_main <- file.path(input_dir, "agg_cif.csv")
  if (!file.exists(f_main)) stop("agg_cif.csv not found in ", input_dir, " (run extract_cumulative_incidence() first)")
  if (!file.exists(template)) stop("dashboard template not found: ", template)

  # ============ 1. read and tidy the aggregate tables ============
  # Convert one table into compact JSON rows: [type, outcome, horizon, estimator, N, events, cif, lcl, ucl, died_without, amputated_without]; the last is non-null only for repeat LER (major amputation as a second competing event).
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
    # Second competing event (major amputation, repeat LER only): absent from older exports (column missing -> all null).
    av <- if ("events_amputation_observed" %in% names(d)) num(d$events_amputation_observed) else rep(NA_real_, nrow(d))
    ca <- if ("cif_amputation_without_outcome" %in% names(d)) num(d$cif_amputation_without_outcome) else rep(NA_real_, nrow(d))
    has_a <- !is.na(av)                                                       # rows where amputation is a competing event
    sup_a <- has_a & (sup_o | av < 0 | (av > 0 & av < minCellCount) | is.na(ca))
    js <- function(x) ifelse(is.na(x), "null", format(x, scientific = FALSE, trim = TRUE))
    n_pop <- num(d$persons_in_population)
    sprintf("[%d,%d,%d,\"%s\",%s,%s,%s,%s,%s,%s,%s]",
            as.integer(num(d$type_id) - 9100300), as.integer(num(d$outcome_id) - 9100300), as.integer(num(d$horizon_days)),
            d$estimator,
            js(ifelse(n_pop < 0, NA, n_pop)),
            js(ifelse(sup_o, NA, ev)),
            js(ifelse(sup_o, NA, pct(d$cif_outcome))), js(ifelse(sup_o, NA, pct(d$cif_outcome_lcl))), js(ifelse(sup_o, NA, pct(d$cif_outcome_ucl))),
            js(ifelse(sup_d | sup_a, NA, pct(d$cif_death_without_outcome))),
            js(ifelse(has_a & !sup_a, pct(ca), NA)))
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

  # ============ 2. header line, synthetic flag, banner ============
  cdm <- NA_character_
  f_cfg <- file.path(input_dir, "_report_config.yaml")
  if (file.exists(f_cfg)) {
    ln <- grep("^cdm_database_name:", readLines(f_cfg, warn = FALSE), value = TRUE)
    if (length(ln)) cdm <- trimws(sub("^cdm_database_name:", "", ln[1]))
  }
  # synthetic unless told otherwise only when the CDM name says so (e.g. "Synthea synthetic health database")
  if (is.null(synthetic)) synthetic <- !is.na(cdm) && grepl("synth", cdm, ignore.case = TRUE)
  if (is.null(banner)) banner <- if (synthetic) {
    paste("SYNTHETIC DATA. Every number on this page comes from simulated patients (Synthea), not real people.",
          "It shows how the dashboard and the methods work; it says nothing about real outcomes after revascularization.")
  } else {
    "Preliminary: outcomes are coded events (phenotype version P0, not yet chart-validated). Group differences are unadjusted and reflect case mix."
  }
  # death-capture date for the methods note (mortality is unweighted and assumes complete capture to this date)
  death_cov <- "the data end date"
  f_set <- file.path(input_dir, "agg_cif_settings.csv")
  if (file.exists(f_set)) {
    st <- utils::read.csv(f_set, stringsAsFactors = FALSE)
    v <- st$value[st$setting == "death_coverage_date"]
    if (length(v) && nzchar(v[1])) death_cov <- v[1]
  }
  if (is.null(subtitle)) {
    subtitle <- paste0(if (!is.na(cdm)) paste0("CDM: ", cdm, " \u00b7 ") else "",
                       "pad-ler-pco-desc \u00b7 aggregate export of ", format(file.mtime(f_main), "%Y-%m-%d"),
                       " \u00b7 counts under ", minCellCount, " suppressed")
  }
  # escape for safe insertion into HTML text
  # byte-wise escaping, so a non-UTF-8 R locale cannot mangle the middle dots (\u00b7 escapes are UTF-8 bytes marked "unknown")
  esc <- function(x) {
    if (Encoding(x) == "unknown") Encoding(x) <- "UTF-8" else x <- enc2utf8(x)
    x <- gsub("&", "&amp;", x, fixed = TRUE, useBytes = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE, useBytes = TRUE)
    Encoding(x) <- "UTF-8"; x
  }
  subtitle <- esc(subtitle); banner <- esc(banner); death_cov <- esc(death_cov)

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
  html <- inject(html, "__PAGE_TITLE__", if (synthetic) "SYNTHETIC DEMO \u00b7 Outcomes after revascularization for CLTI"
                                         else "Outcomes After Revascularization for CLTI \u2014 Duke OMOP Explorer")
  html <- inject(html, "__HEADER_TAG__", if (synthetic) "<span class=\"tag\">SYNTHETIC DATA</span>" else "")
  html <- inject(html, "__BANNER_CLASS__", if (synthetic) " synth" else "")
  html <- inject(html, "__BANNER__", banner)
  html <- inject(html, "__DEATH_COVERAGE__", death_cov)
  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  writeBin(charToRaw(enc2utf8(html)), output_file)
  message("[dashboard] Wrote ", output_file, " (", round(file.size(output_file) / 1024), " KB)")
  invisible(output_file)
}
