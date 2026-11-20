# =============================================================================
# SETUP
# This module is sourced by Tai_Analyze.R in the documented execution order.
# Keep analysis logic here; do not execute this file independently.
# =============================================================================

# ---- 01 | Dependencies and runtime setup -----------------------------------
options(stringsAsFactors = FALSE, scipen = 999, width = 120)
# Runtime validation is executed by .github/workflows/run-analysis.yml on pushes to main.
set.seed(20261120)

auto_install_packages = TRUE
packages = c("meta", "metafor", "dplyr", "ggplot2", "openxlsx")
missing_packages = packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  if (!auto_install_packages) stop("Install these packages first: ", paste(missing_packages, collapse = ", "))
  package_repos = getOption("repos")
  cran_repo = unname(package_repos["CRAN"])
  if (!length(cran_repo) || is.na(cran_repo) || cran_repo == "@CRAN@") {
    package_repos = c(CRAN = "https://cloud.r-project.org")
  }
  install.packages(missing_packages, repos = package_repos)
}
if (!all(vapply(packages, requireNamespace, logical(1), quietly = TRUE))) {
  stop("Required packages are unavailable: ", paste(missing_packages, collapse = ", "))
}
suppressPackageStartupMessages(invisible(lapply(packages, library, character.only = TRUE)))

# ---- 02 | Analysis configuration ------------------------------------------
in_file = "maindata.csv"
analyze_version = "V1.4.0"
out_dir = paste0("analyze_NK ", analyze_version)
min_arm_n = 5L
arm_experimental = "EUS-CDS"
arm_control = "ERCP"

# ---- 03 | Plot and report configuration ----------------------------------
col_eus = "#1F4E79"
col_pool = "#B2182B"
col_grey = "grey45"

# ---- 04 | Project paths and output helpers --------------------------------
find_input = function(file) {
  candidates = file.path(getwd(), file)
  script_arg = grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(script_arg)) {
    script_path = sub("^--file=", "", script_arg[1])
    candidates = c(candidates, file.path(dirname(normalizePath(script_path, winslash = "/", mustWork = FALSE)), file))
  }
  found = candidates[file.exists(candidates)]
  if (!length(found)) stop("Cannot find ", file, ". Set the working directory to the project folder.", call. = FALSE)
  normalizePath(found[1], winslash = "/", mustWork = TRUE)
}
input_path = find_input(in_file)
project_dir = dirname(input_path)
output_path = file.path(project_dir, out_dir)
output_dirs = c(
  "001_Input Analyze", "002_Study Level Output", "003_Forrest Plot",
  "004_Pooled Plot", "005_Publication Bias", "006_Summary",
  "007_Additional", "008_Protocol Audit", "009_Previous AI Analyses"
)
for (folder in output_dirs) dir.create(file.path(output_path, folder), recursive = TRUE, showWarnings = FALSE)

theme_pub = function(base = 10) {
  ggplot2::theme_classic(base_size = base, base_family = "sans") +
    ggplot2::theme(
      axis.text = ggplot2::element_text(colour = "black"),
      axis.line = ggplot2::element_line(linewidth = 0.4),
      axis.ticks = ggplot2::element_line(linewidth = 0.4),
      plot.title = ggplot2::element_text(face = "bold", size = base + 1),
      plot.caption = ggplot2::element_text(colour = col_grey, hjust = 0, size = max(6, base - 2)),
      strip.background = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold"),
      legend.position = "bottom"
    )
}
save_plot = function(plot, name, folder, width = 9, height = 6) {
  target = file.path(output_path, folder)
  dir.create(target, recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(file.path(target, paste0(name, ".png")), plot, width = width, height = height, dpi = 300, bg = "white")
  ggplot2::ggsave(file.path(target, paste0(name, ".pdf")), plot, width = width, height = height,
                  device = grDevices::cairo_pdf, bg = "white")
}
save_publication_plot = function(plot, name, folder, width = 10, height = 7) {
  save_plot(plot, name, folder, width = width, height = height)
  target = file.path(output_path, folder)
  tiff_path = file.path(target, paste0(name, ".tiff"))
  ggplot2::ggsave(
    tiff_path, plot, width = width, height = height,
    dpi = 600, device = "tiff", compression = "lzw", bg = "white"
  )
  invisible(tiff_path)
}
TABLES = list()
save_tab = function(x, name, folder = "001_Input Analyze") {
  target = file.path(output_path, folder)
  dir.create(target, recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(x, file.path(target, paste0(name, ".csv")), row.names = FALSE, na = "", fileEncoding = "UTF-8")
  sheet = substr(gsub("[^A-Za-z0-9_]", "_", name), 1, 31)
  if (sheet %in% names(TABLES)) sheet = substr(paste0(sheet, "_", length(TABLES) + 1L), 1, 31)
  TABLES[[sheet]] <<- x
  invisible(x)
}
safe_name = function(x) {
  z = gsub("[^A-Za-z0-9]+", "_", as.character(x))
  z = gsub("^_+|_+$", "", z)
  ifelse(is.na(z) | z == "", "unnamed", z)
}
fmt = function(x, digits = 2) ifelse(is.na(x), "", formatC(x, format = "f", digits = digits))
fmt_ci = function(est, lo, hi, digits = 2) {
  ifelse(is.na(est) | is.na(lo) | is.na(hi), "", sprintf("%s [%s, %s]", fmt(est, digits), fmt(lo, digits), fmt(hi, digits)))
}
section = function(x) cat("\n", strrep("=", 74), "\n", x, "\n", strrep("=", 74), "\n", sep = "")
