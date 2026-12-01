# =============================================================================
# BuildSyntheticDashboard.R: build the PUBLIC demo dashboard from the SYNTHETIC (Synthea) run of the analysis-core repo
#
# PURPOSE   Produce a copy of the outcomes dashboard that anyone can open, built only from simulated patients, so the tool
#           and its methods can be shown publicly before the real (Duke) results are published.
# USE       Rscript BuildSyntheticDashboard.R                       (from this repo's root, or "Run Source" in VS Code)
#           Rscript BuildSyntheticDashboard.R path/to/report_inputs (any other synthetic report_inputs/ folder)
# READS     ../pad-ler-pco-desc/output/report_inputs/   the analysis-core repo's dev-container run against the synthetic CDM
#           (written by StrategusCodeToRun.R + R/extract_report_inputs.R there). Aggregate CSVs only.
# WRITES    docs/demo/pco_outcomes_dashboard_synthetic.html   TRACKED in git on purpose: this is the public demo.
# SAFETY    Refuses to run unless _report_config.yaml names a synthetic CDM (cdm_database_name containing "synth"), so a real
#           export can never be written into the tracked docs/ folder by this script. Real results go through
#           UpdateDashboard.R into the gitignored reports/ folder instead.
#           NO database access; base R only.
# =============================================================================

# ============ 1. locate the repo and the synthetic inputs ============
args <- commandArgs(trailingOnly = TRUE)
this_file <- tryCatch({
  a <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(a)) sub("^--file=", "", a[1]) else sys.frame(1)$ofile      # Rscript, or source() in VS Code
}, error = function(e) NULL)
repo <- if (!is.null(this_file) && nzchar(this_file)) normalizePath(dirname(this_file), mustWork = FALSE) else getwd()
if (!file.exists(file.path(repo, "R", "build_dashboard.R"))) repo <- getwd()
if (!file.exists(file.path(repo, "R", "build_dashboard.R"))) stop("Run from the pad-ler-pco-desc-report folder (R/build_dashboard.R not found).")
setwd(repo)
source(file.path("R", "build_dashboard.R"))

input_dir <- if (length(args)) args[1] else file.path("..", "pad-ler-pco-desc", "output", "report_inputs")
if (!dir.exists(input_dir)) stop("Synthetic report_inputs/ not found: ", input_dir,
                                 "\nRun the analysis-core repo against the synthetic CDM first (StrategusCodeToRun.R in the dev container).")

# ============ 2. refuse anything that is not synthetic ============
# The output lands in a TRACKED folder, so this check is the only thing standing between a real export and a public commit.
cfg <- file.path(input_dir, "_report_config.yaml")
if (!file.exists(cfg)) stop("_report_config.yaml missing in ", input_dir, ": cannot confirm the data are synthetic, so nothing was built.")
ln <- grep("^cdm_database_name:", readLines(cfg, warn = FALSE), value = TRUE)
cdm <- if (length(ln)) trimws(sub("^cdm_database_name:", "", ln[1])) else ""
if (!grepl("synth", cdm, ignore.case = TRUE))
  stop("cdm_database_name is '", cdm, "', which is not a synthetic CDM. This script only publishes synthetic results; ",
       "use UpdateDashboard.R for real exports (it writes to the gitignored reports/ folder).")
message("[synthetic demo] source: ", normalizePath(input_dir), "  (CDM: ", cdm, ")")
if (!file.exists(file.path(input_dir, "agg_cif_subgroups.csv")))
  message("[synthetic demo] NOTE: no agg_cif_subgroups.csv: rerun the synthetic analysis with the current code to enable the subgroup filter.")

# ============ 3. build ============
run_date <- format(file.mtime(file.path(input_dir, "agg_cif.csv")), "%Y-%m-%d")
out <- build_dashboard(
  input_dir   = input_dir,
  output_file = file.path("docs", "demo", "pco_outcomes_dashboard_synthetic.html"),
  synthetic   = TRUE,
  subtitle    = paste0("SYNTHETIC DEMO · CDM: ", cdm, " · pad-ler-pco-desc run of ", run_date,
                       " · simulated patients only · counts under 5 suppressed"))
message("[synthetic demo] built: ", normalizePath(out))
