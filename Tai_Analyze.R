# =============================================================================
# EUS-CDS versus ERCP meta-analysis — canonical entry point
# =============================================================================
#
# Run from the repository root:
#
#   Rscript --vanilla Tai_Analyze.R
#
# The substantive analysis is intentionally split into numbered modules under
# R/ so that each stage can be read, reviewed and tested independently while
# the execution order remains explicit and deterministic.
#
# DO NOT duplicate analysis logic here. This file is the orchestration layer.
# =============================================================================

options(stringsAsFactors = FALSE, scipen = 999, width = 120)

script_args = commandArgs(trailingOnly = FALSE)
file_arg = grep("^--file=", script_args, value = TRUE)
script_path = if (length(file_arg)) {
  sub("^--file=", "", file_arg[1])
} else {
  file.path(getwd(), "Tai_Analyze.R")
}
project_dir = dirname(normalizePath(script_path, winslash = "/", mustWork = TRUE))
setwd(project_dir)

module_dir = file.path(project_dir, "R")
modules = c(
  "01_setup.R",
  "02_input_and_harmonization.R",
  "03_eligibility_and_audit.R",
  "04_effects_and_models.R",
  "05_protocol_and_sensitivity.R",
  "06_figures.R",
  "07_reporting_and_historical_archive.R",
  "08_legacy_comparison_and_export.R",
  "09_quality_gate.R"
)

missing_modules = modules[!file.exists(file.path(module_dir, modules))]
if (length(missing_modules)) {
  stop(
    "Canonical pipeline is incomplete. Missing module(s): ",
    paste(missing_modules, collapse = ", "),
    call. = FALSE
  )
}

cat(
  "\nEUS-CDS versus ERCP meta-analysis\n",
  "Canonical entry point: Tai_Analyze.R\n",
  "Module count: ", length(modules), "\n",
  "Project root: ", project_dir, "\n\n",
  sep = ""
)

for (module in modules) {
  cat(">>> Sourcing ", file.path("R", module), "\n", sep = "")
  sys.source(file.path(module_dir, module), envir = .GlobalEnv)
}

cat("\nCanonical analysis pipeline completed.\n", sep = "")
