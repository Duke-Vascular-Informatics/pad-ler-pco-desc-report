# =============================================================================
# UpdateDashboard.R: one-click refresh of the outcomes dashboard from the newest PRCC export
#
# PURPOSE   Find the most recent PRCC results archive, unzip it, and rebuild the offline dashboard from its aggregate tables.
# USE       In VS Code: open this file and click "Run Source" (or `Rscript UpdateDashboard.R` from anywhere).
#           Optional arguments: `Rscript UpdateDashboard.R [--no-open] [path/to/archive.zip]`
# SEARCHES  (in order, all gitignored data folders)  prcc_data/   then   export_data/   (this repo)
#           "Most recent" = the run timestamp in the archive file name (..._YYYYMMDD-HHMMSS.zip), not the file modification time.
# EXTRACTS  reports/dashboard/export_<run>/   (reports/ is gitignored; an already-extracted run is reused, so reruns are fast)
# WRITES    reports/dashboard/pco_outcomes_dashboard.html   (opens in your browser unless --no-open)
# DATA      NO database access. Reads only the aggregate, already-suppressed CSVs inside the archive (report_inputs/).
#           Base R only. Nothing is written outside this repo's reports/ folder.
# =============================================================================

# ============ 1. locate the repo (works from any working directory) ============
args <- commandArgs(trailingOnly = TRUE)
open_page <- !("--no-open" %in% args)
zip_arg <- args[grepl("\\.zip$", args)]

this_file <- tryCatch({
  a <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(a)) sub("^--file=", "", a[1]) else sys.frame(1)$ofile      # Rscript, or source() in VS Code
}, error = function(e) NULL)
repo <- if (!is.null(this_file) && nzchar(this_file)) normalizePath(dirname(this_file), mustWork = FALSE) else getwd()
if (!file.exists(file.path(repo, "R", "build_dashboard.R"))) repo <- getwd()   # fallback: run from the repo root
if (!file.exists(file.path(repo, "R", "build_dashboard.R"))) stop("Run from the pad-ler-pco-desc-report folder (R/build_dashboard.R not found).")
setwd(repo)
source(file.path("R", "build_dashboard.R"))

# ============ 2. find the newest archive ============
search_dirs <- file.path(repo, c("prcc_data", "export_data"))
zips <- if (length(zip_arg)) normalizePath(zip_arg) else list.files(search_dirs[dir.exists(search_dirs)], pattern = "\\.zip$", full.names = TRUE)
if (!length(zips)) stop("No .zip archive found in:\n  ", paste(search_dirs, collapse = "\n  "), "\nDrop the PRCC export there (or pass the zip path).")
stamp <- sub(".*_(\\d{8}-\\d{6})\\.zip$", "\\1", basename(zips))
stamp[!grepl("^\\d{8}-\\d{6}$", stamp)] <- "00000000-000000"        # unparseable names sort oldest
zip_file <- zips[order(stamp, decreasing = TRUE)][1]
run_id <- stamp[match(zip_file, zips)]
if (run_id == "00000000-000000") run_id <- format(file.mtime(zip_file), "%Y%m%d-%H%M%S")
message("[dashboard] newest archive: ", basename(zip_file), "  (run ", run_id, ")")

# ============ 3. extract (reuse if this run was already extracted) ============
dest <- file.path("reports", "dashboard", paste0("export_", run_id))
if (!dir.exists(dest)) {
  dir.create(dest, recursive = TRUE)
  utils::unzip(zip_file, exdir = dest)
  message("[dashboard] extracted to ", dest)
} else message("[dashboard] already extracted: ", dest)
# some archives nest everything under one top-level folder
ri <- list.files(dest, pattern = "^report_inputs$", recursive = TRUE, include.dirs = TRUE, full.names = TRUE)
if (!length(ri)) stop("No report_inputs/ folder inside the archive (", basename(zip_file), ").")
input_dir <- ri[order(nchar(ri))][1]
if (!file.exists(file.path(input_dir, "agg_cif.csv"))) stop("agg_cif.csv missing from ", input_dir)
if (!file.exists(file.path(input_dir, "agg_cif_subgroups.csv")))
  message("[dashboard] NOTE: this export has no agg_cif_subgroups.csv (PRCC run predates the subgroup update): the subgroup filter will be empty.")

# ============ 4. build and open ============
out <- build_dashboard(input_dir = input_dir, output_file = file.path("reports", "dashboard", "pco_outcomes_dashboard.html"))
out <- normalizePath(out)
message("[dashboard] built: ", out)
if (open_page && interactive()) utils::browseURL(out) else if (open_page && Sys.info()[["sysname"]] == "Darwin") system2("open", shQuote(out))
invisible(out)
