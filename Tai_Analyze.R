# =============================================================================
# EUS-CDS versus ERCP — PANCREATIC SURGERY META-ANALYSIS
# =============================================================================
#
# INTENT
#   Reproducibly analyse comparative outcomes using the extracted, study-level
#   source records. Keep clinical definitions, cohorts and protocol lanes
#   visible so the pooled estimates remain auditable.
#
# EXECUTION MAP
#   1. Configuration, dependencies and project paths
#   2. Read/validate maindata.csv; parse source values and preserve provenance
#   3. Harmonise endpoint names and definitions (without inventing equivalence)
#   4. Derive study effects and assign independent-analysis lanes
#   5. Fit random-effects models and record every pooling decision
#   6. Generate outcome-specific and domain-level forest plots
#   7. Build descriptive, protocol, sensitivity and audit tables
#   8. Preserve and standardise prior Claude/Gemini analyses
#   9. Export CSVs, workbook, figures and runtime provenance
#
# INFERENCE RULES
#   - A study contributes once to a given endpoint/cohort definition.
#   - Exact definitions and population/design strata are pooled together.
#   - Broader exploratory pools are labelled separately from protocol-primary
#     estimates; they never replace the strict endpoint definition.
#   - Legacy pooled estimates are comparisons only, never source observations.
#   - Missing, unreported and zero values are never interchangeable.
#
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
analyze_version = "V1.3.0"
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

# ---- 05 | Input contract and source-data ingestion ------------------------
section("STEP 1  Read and validate the extraction file")

expected_columns = c(
  "ES_number", "Study", "Outcome", "Protocol_category", "Domain", "Classification",
  "Grades_counted (ISGPS A=0,B=1,C=2; Clavien-Dindo I-V=1-5)", "Data_type", "Dataset",
  "Statistic", "Exp_value", "Exp_disp", "Exp_n", "Ctrl_value", "Ctrl_disp", "Ctrl_n",
  "Role", "Derived", "Source_URL", "Source_location", "Verbatim_snippet", "Comments",
  "Effect_measure", "Effect_estimate", "CI95_low", "CI95_high", "Conversion",
  "Exp_analysis_value", "Exp_analysis_SD", "Ctrl_analysis_value", "Ctrl_analysis_SD"
)

raw = utils::read.csv(
  input_path, header = TRUE, stringsAsFactors = FALSE, check.names = FALSE,
  colClasses = "character", na.strings = NULL, strip.white = TRUE,
  fileEncoding = "UTF-8", comment.char = ""
)
raw = raw[apply(raw, 1, function(z) any(nzchar(trimws(z)))), , drop = FALSE]
missing_columns = setdiff(expected_columns, names(raw))
if (length(missing_columns)) {
  stop("Required column(s) missing from maindata.csv: ", paste(missing_columns, collapse = ", "), call. = FALSE)
}
for (nm in names(raw)) {
  raw[[nm]] = trimws(raw[[nm]])
  raw[[nm]][is.na(raw[[nm]])] = ""
}
dat = raw
if (any(!nzchar(dat$ES_number)) || anyDuplicated(dat$ES_number)) {
  stop("ES_number must be present and unique for every source record.", call. = FALSE)
}

parse_num = function(x) {
  z = trimws(as.character(x))
  z[z == "" | toupper(z) %in% c("NR", "NA", "N/A", "NOT REPORTED", "NOT AVAILABLE", "NOT APPLICABLE")] = NA_character_
  z = gsub(",", "", z, fixed = TRUE)
  suppressWarnings(as.numeric(z))
}
parse_pair = function(x) {
  z = trimws(as.character(x))
  if (is.na(z) || z == "") return(c(NA_real_, NA_real_))
  hit = regmatches(z, regexec("^\\s*(-?[0-9]+(?:\\.[0-9]+)?)\\s*[-–—−]\\s*(-?[0-9]+(?:\\.[0-9]+)?)\\s*$", z, perl = TRUE))[[1]]
  if (length(hit) == 3) return(c(as.numeric(hit[2]), as.numeric(hit[3])))
  c(NA_real_, NA_real_)
}
clean_text = function(x) {
  z = gsub("-[[:space:]]*[\r\n]+[[:space:]]*", "", as.character(x), perl = TRUE)
  z = gsub("[\r\n]+", " ", z, perl = TRUE)
  trimws(gsub("[[:space:]]+", " ", z, perl = TRUE))
}

wan_convert_summary = function(median_value, dispersion, n, statistic) {
  values = parse_pair(dispersion)
  if (length(values) != 2L || any(!is.finite(values)) ||
      is.na(median_value) || !is.finite(median_value) ||
      is.na(n) || !is.finite(n) || n <= 1) {
    return(list(mean = NA_real_, sd = NA_real_, status = "Not converted: median, dispersion, or sample size is incomplete."))
  }
  if (statistic == "median_iqr") {
    q1 = values[1]
    q3 = values[2]
    if (q3 <= q1) return(list(mean = NA_real_, sd = NA_real_, status = "Not converted: IQR limits are invalid."))
    mean_value = (q1 + median_value + q3) / 3
    sd_value = (q3 - q1) / (2 * qnorm((0.75 * n - 0.125) / (n + 0.25)))
  } else if (statistic == "median_range") {
    lower = values[1]
    upper = values[2]
    if (upper <= lower) return(list(mean = NA_real_, sd = NA_real_, status = "Not converted: range limits are invalid."))
    mean_value = (lower + 2 * median_value + upper) / 4
    sd_value = (upper - lower) / (2 * qnorm((n - 0.375) / (n + 0.25)))
  } else {
    return(list(mean = NA_real_, sd = NA_real_, status = "Not applicable."))
  }
  if (!is.finite(mean_value) || !is.finite(sd_value) || sd_value <= 0) {
    return(list(mean = NA_real_, sd = NA_real_, status = "Not converted: calculated mean or SD is invalid."))
  }
  list(mean = mean_value, sd = sd_value, status = "Converted using Wan et al. (2014).")
}

numeric_fields = c(
  "ES_number", "Exp_value", "Exp_n", "Ctrl_value", "Ctrl_n", "Effect_estimate",
  "CI95_low", "CI95_high", "Exp_analysis_value", "Exp_analysis_SD",
  "Ctrl_analysis_value", "Ctrl_analysis_SD"
)
for (nm in numeric_fields) dat[[paste0(nm, "_num")]] = parse_num(dat[[nm]])
dat$ES_number_num = as.integer(dat$ES_number_num)
year_text = ifelse(grepl("(19|20)[0-9]{2}", dat$Study),
                   sub(".*?((19|20)[0-9]{2}).*", "\\1", dat$Study, perl = TRUE), NA_character_)
dat$Study_year = suppressWarnings(as.integer(year_text))

dat$Exp_analysis_value_source_num = dat$Exp_analysis_value_num
dat$Exp_analysis_SD_source_num = dat$Exp_analysis_SD_num
dat$Ctrl_analysis_value_source_num = dat$Ctrl_analysis_value_num
dat$Ctrl_analysis_SD_source_num = dat$Ctrl_analysis_SD_num
dat$Median_conversion_flag = dat$Statistic %in% c("median_iqr", "median_range")
dat$Median_conversion_method = ifelse(
  dat$Statistic == "median_iqr", "Wan 2014: median + IQR",
  ifelse(dat$Statistic == "median_range", "Wan 2014: median + range", "Not applicable")
)
dat$Median_conversion_status = ifelse(dat$Median_conversion_flag, "Pending", "Not applicable")
for (i in which(dat$Median_conversion_flag)) {
  converted_e = wan_convert_summary(
    dat$Exp_value_num[i], dat$Exp_disp[i], dat$Exp_n_num[i], dat$Statistic[i]
  )
  converted_c = wan_convert_summary(
    dat$Ctrl_value_num[i], dat$Ctrl_disp[i], dat$Ctrl_n_num[i], dat$Statistic[i]
  )
  use_source_e = is.finite(dat$Exp_analysis_value_source_num[i]) &&
    is.finite(dat$Exp_analysis_SD_source_num[i]) && dat$Exp_analysis_SD_source_num[i] > 0
  use_source_c = is.finite(dat$Ctrl_analysis_value_source_num[i]) &&
    is.finite(dat$Ctrl_analysis_SD_source_num[i]) && dat$Ctrl_analysis_SD_source_num[i] > 0
  if (!use_source_e) {
    dat$Exp_analysis_value_num[i] = converted_e$mean
    dat$Exp_analysis_SD_num[i] = converted_e$sd
  }
  if (!use_source_c) {
    dat$Ctrl_analysis_value_num[i] = converted_c$mean
    dat$Ctrl_analysis_SD_num[i] = converted_c$sd
  }
  status_e = if (use_source_e) "Existing extracted analysis mean/SD retained." else converted_e$status
  status_c = if (use_source_c) "Existing extracted analysis mean/SD retained." else converted_c$status
  dat$Median_conversion_status[i] = paste("EUS-CDS:", status_e, "ERCP:", status_c)
}
dat$Outcome_source = dat$Outcome
dat$Outcome_clean = clean_text(dat$Outcome_source)
dat$Outcome = dat$Outcome_clean

# ---- 06 | Clinical endpoint ontology and harmonisation --------------------
outcome_key = tolower(dat$Outcome)
dat$Outcome[outcome_key %in% c(
  "postoperative pancreatic fistula, grade b/c", "cr-popf grade b/c",
  "clinically significant postoperative pancreatic fistula",
  "clinically relevant postoperative pancreatic fistula, grade b/c"
)] = "Clinically significant POPF (ISGPS/ISGPF grade B/C)"
dat$Outcome[outcome_key %in% c(
  "clavien-dindo >= iiia", "major postoperative complication"
)] = "Major morbidity (Clavien-Dindo >= IIIa)"
dat$Outcome[outcome_key %in% c(
  "perioperative mortality", "postoperative death"
)] = "Postoperative mortality"

dat$Outcome[outcome_key %in% c(
  "any postoperative complication", "overall postoperative complications",
  "overall surgical complications"
)] = "Any postoperative complication"
dat$Outcome[outcome_key %in% c(
  "hepaticojejunostomy biliary leak, grade b/c", "bile leak grade b/c"
)] = "Bile leak, clinically significant (ISGLS grade B/C)"
dat$Outcome[outcome_key %in% c(
  "delayed gastric emptying grade b/c"
)] = "Clinically significant delayed gastric emptying (ISGPS grade B/C)"
dat$Outcome[outcome_key %in% c(
  "post-pancreatectomy haemorrhage grade b/c",
  "post-pancreatectomy hemorrhage grade b/c"
)] = "Clinically significant post-pancreatectomy haemorrhage (ISGPS grade B/C)"
dat$Outcome[outcome_key %in% c("reoperation", "revision surgery")] =
  "Reoperation / revision surgery"
dat$Outcome[outcome_key %in% c(
  "reoperation", "revision surgery"
)] = "Reoperation / revision surgery"

rct_studies = c("Chen 2023 (ELEMENT)", "Bang 2018", "Anderloni 2026")
observational_studies = c("Fritzsche 2025", "Janet 2023", "Belfil 2026")
dat$Study_design = ifelse(
  dat$Study %in% rct_studies, "Randomized controlled trial",
  ifelse(dat$Study %in% observational_studies, "Comparative observational cohort",
         "Other / unclear design")
)
dat$Dataset_class = ifelse(
  grepl("unmatched", dat$Dataset, ignore.case = TRUE), "Unmatched",
  ifelse(grepl("PSM|matched", dat$Dataset, ignore.case = TRUE), "Propensity-score matched",
         ifelse(grepl("per attempt", dat$Dataset, ignore.case = TRUE), "Per attempt",
                ifelse(grepl("ITT|first-intent|randomized", dat$Dataset, ignore.case = TRUE), "Intention-to-treat",
                       ifelse(grepl("as-treated|per protocol", dat$Dataset, ignore.case = TRUE), "As-treated",
                              "Other / unclear"))))
)

dat$Mortality_window = "not applicable"
mortality_rows = dat$Outcome == "Postoperative mortality"
mortality_text = paste(dat$Classification, dat$Comments)
dat$Mortality_window[mortality_rows & grepl("window not stated|not stated", mortality_text, ignore.case = TRUE)] = "Unclear / not stated"
dat$Mortality_window[mortality_rows & dat$Mortality_window == "not applicable" &
                       grepl("90[ -]?day", dat$Classification, ignore.case = TRUE)] = "90-day"
dat$Mortality_window[mortality_rows & dat$Mortality_window == "not applicable" &
                       grepl("30[ -]?day", dat$Classification, ignore.case = TRUE)] = "30-day"
dat$Mortality_window[mortality_rows & dat$Mortality_window == "not applicable" &
                       grepl("in[ -]?hospital", dat$Classification, ignore.case = TRUE)] = "In-hospital"
dat$Mortality_window[mortality_rows & dat$Mortality_window == "not applicable" &
                       grepl("90[ -]?day", dat$Comments, ignore.case = TRUE)] = "90-day"
dat$Mortality_window[mortality_rows & dat$Mortality_window == "not applicable" &
                       grepl("30[ -]?day", dat$Comments, ignore.case = TRUE)] = "30-day"
dat$Mortality_window[mortality_rows & dat$Mortality_window == "not applicable"] = "Unclear / not stated"

grade_column = "Grades_counted (ISGPS A=0,B=1,C=2; Clavien-Dindo I-V=1-5)"
grade_clean = clean_text(dat[[grade_column]])
class_clean = clean_text(dat$Classification)
class_std = tolower(class_clean)
class_std[grepl("isgps|isgpf", class_std)] = "isgps"
class_std[grepl("isgls", class_std)] = "isgls"
class_std[grepl("clavien", class_std)] = "clavien-dindo"

dat$Definition_label = "Definition not stated"
popf_rows = dat$Outcome == "Clinically significant POPF (ISGPS/ISGPF grade B/C)"
popf_grade_confirmed =
  grepl("grade b/c|\\(b,? ?c\\)", paste(dat$Outcome_source, grade_clean), ignore.case = TRUE) |
  (
    grepl("clinically significant|clinically relevant", dat$Outcome_source, ignore.case = TRUE) &
      class_std == "isgps"
  )
dat$Definition_label[popf_rows & popf_grade_confirmed] = "ISGPS grade B/C"
dat$Definition_label[popf_rows & !popf_grade_confirmed] = "Grade definition not confirmed"

major_rows = dat$Outcome == "Major morbidity (Clavien-Dindo >= IIIa)"
major_grade_confirmed = grepl("3\\s*[-–]\\s*5|>=\\s*iii|iii\\s*[-–]\\s*v", paste(dat$Outcome_source, grade_clean), ignore.case = TRUE)
dat$Definition_label[major_rows & major_grade_confirmed] = "Clavien-Dindo grade III or higher"
dat$Definition_label[major_rows & !major_grade_confirmed] = "Clavien-Dindo grade not confirmed"
dat$Definition_label[mortality_rows] = paste0(dat$Mortality_window[mortality_rows], " mortality")

other_definition = !dat$Outcome %in% c(
  "Clinically significant POPF (ISGPS/ISGPF grade B/C)", "Major morbidity (Clavien-Dindo >= IIIa)", "Postoperative mortality"
)
for (i in which(other_definition)) {
  cl = class_std[i]
  gr = tolower(gsub("[[:space:]]+", "", grade_clean[i]))
  if (cl == "" || is.na(cl)) cl = "definition not stated"
  else if (cl == "isgps") cl = "ISGPS"
  else if (cl == "isgls") cl = "ISGLS"
  else if (cl == "clavien-dindo") cl = "Clavien-Dindo"
  else cl = class_clean[i]
  explicit_grade_bc_label = grepl(
    "grade[[:space:]]*b[[:space:]]*/[[:space:]]*c|grades[[:space:]]*b[[:space:]]*/[[:space:]]*c|\\([[:space:]]*b[[:space:]]*,[[:space:]]*c[[:space:]]*\\)",
    paste(dat$Outcome_source[i], dat$Outcome[i], grade_clean[i]),
    ignore.case = TRUE, perl = TRUE
  )
  # An explicit endpoint label of "grade B/C" defines a binary grade B/C
  # event even when the paper's extraction table does not separately list
  # the B and C counts. This permits like-for-like grade B/C pooling.
  if (explicit_grade_bc_label && toupper(cl) %in% c("ISGPS", "ISGLS")) {
    dat$Definition_label[i] = paste0(toupper(cl), " grade B/C")
  } else if (gr == "" || is.na(gr) || grepl("not stated|not reported", gr)) {
    dat$Definition_label[i] = if (cl == "definition not stated") "Definition not stated" else paste0(cl, "; grade not stated")
  } else {
    dat$Definition_label[i] = paste0(cl, "; grades ", grade_clean[i])
  }
}

dat$Protocol_primary_outcome = dat$Outcome %in% c(
  "Clinically significant POPF (ISGPS/ISGPF grade B/C)",
  "Major morbidity (Clavien-Dindo >= IIIa)",
  "Postoperative mortality"
)

# ---- 07 | Eligibility flags and data-quality decisions --------------------
dat$Role = toupper(trimws(dat$Role))
dat$Data_type = tolower(trimws(dat$Data_type))
dat$Analysis_measure = ifelse(dat$Data_type == "binary", "RR",
  ifelse(dat$Data_type == "continuous" & toupper(dat$Effect_measure) == "SMD", "SMD",
    ifelse(dat$Data_type == "continuous", "MD",
      ifelse(dat$Data_type == "time-to-event", "HR", NA_character_))))
dat$Complication_window = "not applicable"
any_postop_complication_rows = dat$Outcome == "Any postoperative complication"
complication_text = paste(dat$Classification, dat$Comments, dat$Verbatim_snippet)
dat$Complication_window[any_postop_complication_rows &
  grepl("90[ -]?day|to day 90|within 90 days", complication_text, ignore.case = TRUE)] = "90-day"
dat$Complication_window[any_postop_complication_rows &
  dat$Complication_window == "not applicable" &
  grepl("30[ -]?day|within 30 days", complication_text, ignore.case = TRUE)] = "30-day"
dat$Complication_window[any_postop_complication_rows &
  dat$Complication_window == "not applicable" &
  grepl("in[ -]?hospital|to hospital discharge", complication_text, ignore.case = TRUE)] = "In-hospital / unspecified"
dat$Complication_window[any_postop_complication_rows &
  dat$Complication_window == "not applicable"] = "Unclear / not stated"

dat$Definition_signature = paste(
  dat$Data_type, dat$Definition_label, dat$Protocol_category,
  ifelse(dat$Outcome == "Postoperative mortality", dat$Mortality_window, "not applicable"),
  ifelse(dat$Outcome == "Any postoperative complication", dat$Complication_window, "not applicable"),
  sep = " || "
)
dat$Derived_flag = !tolower(trimws(dat$Derived)) %in% c("", "no", "none")
caution_pattern = paste(
  "grade not stated", "may include grades", "window not stated",
  "denominator[s]? derived", "denominator[s]? not printed",
  "n with data not printed", "arm n assumed", "assumed from",
  "internally inconsistent", "source inconsistency",
  "interpretation unconfirmed", "not confirmed", "not stated in the table",
  "composite built", "counted twice", "not the protocol population",
  sep = "|"
)
dat$Comparability_caution = grepl(
  caution_pattern, paste(dat$Comments, dat$Classification),
  ignore.case = TRUE, perl = TRUE
)
dat$Mortality_window_eligible = !mortality_rows | dat$Mortality_window %in% c("90-day", "30-day")

n_ok = function(x) !is.na(x) & x >= min_arm_n & abs(x - round(x)) < 1e-8
int_ok = function(x) !is.na(x) & abs(x - round(x)) < 1e-8

dat$Binary_valid = with(dat,
  Data_type == "binary" & Statistic == "events" &
    Effect_measure %in% c("RR", "") &
    !is.na(Exp_value_num) & !is.na(Ctrl_value_num) &
    n_ok(Exp_n_num) & n_ok(Ctrl_n_num) &
    int_ok(Exp_value_num) & int_ok(Ctrl_value_num) &
    Exp_value_num >= 0 & Ctrl_value_num >= 0 &
    Exp_value_num <= Exp_n_num & Ctrl_value_num <= Ctrl_n_num
)
dat$Binary_informative = dat$Binary_valid & !(
  (dat$Exp_value_num == 0 & dat$Ctrl_value_num == 0) |
  (dat$Exp_value_num == dat$Exp_n_num & dat$Ctrl_value_num == dat$Ctrl_n_num)
)
dat$Continuous_valid = with(dat,
  Data_type == "continuous" & Effect_measure %in% c("MD", "SMD", "") &
    Statistic %in% c("median_iqr", "median_range", "mean_sd", "mean_ci") &
    n_ok(Exp_n_num) & n_ok(Ctrl_n_num) &
    !is.na(Exp_analysis_value_num) & !is.na(Ctrl_analysis_value_num) &
    !is.na(Exp_analysis_SD_num) & Exp_analysis_SD_num > 0 &
    !is.na(Ctrl_analysis_SD_num) & Ctrl_analysis_SD_num > 0
)
dat$HR_lower = NA_real_
dat$HR_upper = NA_real_
for (i in which(dat$Data_type == "time-to-event" & dat$Statistic == "HR")) {
  hr_ci = parse_pair(dat$Exp_disp[i])
  dat$HR_lower[i] = hr_ci[1]
  dat$HR_upper[i] = hr_ci[2]
}
dat$HR_valid = dat$Data_type == "time-to-event" & dat$Statistic == "HR" &
  !is.na(dat$Exp_value_num) & dat$Exp_value_num > 0 &
  !is.na(dat$HR_lower) & !is.na(dat$HR_upper) &
  dat$HR_lower > 0 & dat$HR_upper > dat$HR_lower

dat$Numeric_meta_eligible = dat$Binary_informative | dat$Continuous_valid | dat$HR_valid
dat$Protocol_meta_eligible = dat$Numeric_meta_eligible & dat$Mortality_window_eligible
dat$Meta_exclusion_reason = ""
for (i in seq_len(nrow(dat))) {
  if (dat$Data_type[i] == "binary" && !dat$Binary_valid[i]) {
    if (is.na(dat$Exp_value_num[i]) || is.na(dat$Ctrl_value_num[i]) ||
        is.na(dat$Exp_n_num[i]) || is.na(dat$Ctrl_n_num[i])) {
      dat$Meta_exclusion_reason[i] = "Missing, NR, NA, or non-numeric event/denominator."
    } else if (!n_ok(dat$Exp_n_num[i]) || !n_ok(dat$Ctrl_n_num[i])) {
      dat$Meta_exclusion_reason[i] = paste0("Arm sample size below ", min_arm_n, " or not an integer.")
    } else {
      dat$Meta_exclusion_reason[i] = "Event counts must be integers within the arm denominators."
    }
  } else if (dat$Binary_valid[i] && !dat$Binary_informative[i]) {
    dat$Meta_exclusion_reason[i] = "Double-zero or double-all-event table; RR is not estimable."
  } else if (dat$Data_type[i] == "continuous" && !dat$Continuous_valid[i]) {
    if (dat$Statistic[i] == "median_range") {
      dat$Meta_exclusion_reason[i] = "Median/range retained descriptively; not converted."
    } else if (!n_ok(dat$Exp_n_num[i]) || !n_ok(dat$Ctrl_n_num[i])) {
      dat$Meta_exclusion_reason[i] = paste0("Arm sample size missing, below ", min_arm_n, ", or not an integer.")
    } else {
      dat$Meta_exclusion_reason[i] = "No valid analysis mean and positive SD in both arms."
    }
  } else if (dat$Data_type[i] == "time-to-event" && !dat$HR_valid[i]) {
    dat$Meta_exclusion_reason[i] = "Hazard ratio or confidence interval could not be parsed."
  } else if (mortality_rows[i] && !dat$Mortality_window_eligible[i]) {
    dat$Meta_exclusion_reason[i] = paste0(
      "Mortality window is ", dat$Mortality_window[i],
      "; protocol requires 30- or 90-day mortality."
    )
  } else if (dat$Role[i] %in% c("NODATA", "INDIRECT", "DESC", "SINGLE")) {
    dat$Meta_exclusion_reason[i] = paste0("Role ", dat$Role[i], " is retained outside the primary POOL lane.")
  } else if (dat$Statistic[i] == "NR" || dat$Data_type[i] == "na") {
    dat$Meta_exclusion_reason[i] = "Not reported or not applicable."
  }
}
dat$Outcome_direction = ifelse(
  dat$Outcome %in% c("R0 resection", "Technical success", "Clinical success"), "higher is better",
  ifelse(dat$Outcome == "Days from drainage to surgery", "neutral",
         ifelse(dat$Data_type == "continuous", "lower is better",
                ifelse(dat$Data_type == "time-to-event", "lower hazard is better", "lower risk is better")))
)

# Explicit endpoint aliases and strict compatibility keys. Similar-sounding
# outcomes are NOT merged unless the event definition, grade threshold, unit,
# population, follow-up and protocol lane can be defended from the source.
source_key = tolower(clean_text(dat$Outcome_source))
dat$Outcome_harmonization_rule = dplyr::case_when(
  dat$Outcome == "Clinically significant POPF (ISGPS/ISGPF grade B/C)" &
    grepl("postoperative pancreatic fistula|cr-popf", source_key) ~
      "Explicit CR-POPF alias; retain only confirmed ISGPS/ISGPF grade B/C",
  dat$Outcome == "Major morbidity (Clavien-Dindo >= IIIa)" &
    grepl("major postoperative complication|clavien-dindo", source_key) ~
      "Equivalent label mapped to Clavien-Dindo grade III or higher; require grade confirmation",
  dat$Outcome == "Postoperative mortality" &
    grepl("perioperative mortality|postoperative death", source_key) ~
      "Mortality alias mapped; 30-day and 90-day windows remain separate",
  TRUE ~ "Source outcome retained; no broader clinical synonym inferred"
)
dat$Outcome_definition_scope = dplyr::case_when(
  dat$Outcome == "Clinically significant POPF (ISGPS/ISGPF grade B/C)" &
    dat$Definition_label == "ISGPS grade B/C" ~ "Confirmed ISGPS/ISGPF grade B/C",
  dat$Outcome == "Clinically significant POPF (ISGPS/ISGPF grade B/C)" ~ "Grade not confirmed — exclude from grade B/C pool",
  dat$Outcome == "Major morbidity (Clavien-Dindo >= IIIa)" &
    dat$Definition_label == "Clavien-Dindo grade III or higher" ~ "Clavien-Dindo grade III or higher",
  dat$Outcome == "Major morbidity (Clavien-Dindo >= IIIa)" ~ "Threshold not confirmed",
  dat$Outcome == "Postoperative mortality" ~ dat$Mortality_window,
  grepl("grade not stated|not confirmed", dat$Definition_label, ignore.case = TRUE) ~ dat$Definition_label,
  TRUE ~ dat$Definition_label
)
dat$Pool_compatibility_key = paste(
  dat$Outcome, dat$Definition_signature, dat$Study_design, sep = " || "
)

outcome_harmonization_audit = dat %>%
  dplyr::group_by(
    Outcome_source, Outcome, Outcome_harmonization_rule, Outcome_definition_scope,
    Definition_label, Protocol_category, Study_design, Data_type, Analysis_measure,
    Pool_compatibility_key
  ) %>%
  dplyr::summarise(
    Extraction_records = dplyr::n(),
    Studies = dplyr::n_distinct(Study),
    POOL_studies = dplyr::n_distinct(Study[Role == "POOL" & Protocol_meta_eligible]),
    SENS_studies = dplyr::n_distinct(Study[Role == "SENS" & Protocol_meta_eligible]),
    INDIRECT_studies = dplyr::n_distinct(Study[Role == "INDIRECT" & Numeric_meta_eligible]),
    DESCRIPTIVE_records = sum(Role %in% c("DESC", "SINGLE")),
    Derived_records = sum(Derived_flag),
    Caution_records = sum(Comparability_caution),
    Pooling_rule = dplyr::case_when(
      dplyr::first(Outcome) == "Clinically significant POPF (ISGPS/ISGPF grade B/C)" &
        dplyr::first(Outcome_definition_scope) != "Confirmed ISGPS/ISGPF grade B/C" ~
          "Do not pool with confirmed grade B/C; retain as grade-unspecified fistula",
      dplyr::first(Outcome) == "Major morbidity (Clavien-Dindo >= IIIa)" &
        dplyr::first(Outcome_definition_scope) != "Clavien-Dindo grade III or higher" ~
          "Do not pool unless Clavien-Dindo III or higher is confirmed",
      dplyr::first(Outcome) == "Postoperative mortality" ~
          "Pool only within the same explicitly reported 30-day or 90-day window",
      dplyr::first(Data_type) == "continuous" ~
          "Pool only with same endpoint, compatible units, usable mean/SD and same population/design lane",
      TRUE ~
          "Pool only within the same canonical outcome, exact definition, study design and protocol category"
    ),
    .groups = "drop"
  ) %>%
  dplyr::arrange(Outcome, Protocol_category, Study_design, Outcome_definition_scope)
save_tab(outcome_harmonization_audit, "07_outcome_harmonization_crosswalk", "002_Study Level Output")

# ---- 08 | Input and provenance audit tables --------------------------------
column_dictionary = data.frame(
  Column = expected_columns,
  Storage_type = vapply(expected_columns, function(nm) class(dat[[nm]])[1], character(1)),
  Nonblank_n = vapply(expected_columns, function(nm) sum(nzchar(dat[[nm]])), integer(1)),
  Unique_nonblank_n = vapply(expected_columns, function(nm) length(unique(dat[[nm]][nzchar(dat[[nm]])])), integer(1)),
  Example = vapply(expected_columns, function(nm) {
    z = dat[[nm]][nzchar(dat[[nm]])]
    if (!length(z)) "" else substr(z[1], 1, 100)
  }, character(1)),
  stringsAsFactors = FALSE
)
save_tab(column_dictionary, "01_column_dictionary")

missingness = do.call(rbind, lapply(expected_columns, function(nm) {
  z = toupper(trimws(dat[[nm]]))
  data.frame(
    Column = nm, Blank_n = sum(z == ""),
    NR_n = sum(z %in% c("NR", "NOT REPORTED", "NOT AVAILABLE")),
    NA_token_n = sum(z %in% c("NA", "N/A", "NOT APPLICABLE")),
    Nonblank_n = sum(z != ""), stringsAsFactors = FALSE
  )
}))
save_tab(missingness, "02_missingness_by_column")

parse_audit = do.call(rbind, lapply(numeric_fields, function(nm) {
  data.frame(
    ES_number = dat$ES_number, Study = dat$Study, Outcome = dat$Outcome_source,
    Field = nm, Original_value = dat[[nm]],
    Parsed_numeric = dat[[paste0(nm, "_num")]],
    Parse_status = ifelse(dat[[nm]] == "", "blank",
                          ifelse(is.na(dat[[paste0(nm, "_num")]]), "non-numeric / NR / NA", "numeric")),
    stringsAsFactors = FALSE
  )
}))
save_tab(parse_audit, "03_numeric_parse_audit")

eligibility_audit = dat[, c(
  "ES_number", "Study", "Study_year", "Study_design", "Outcome_source", "Outcome",
  "Protocol_category", "Domain", "Classification", grade_column, "Definition_label",
  "Definition_signature", "Protocol_primary_outcome", "Data_type", "Dataset", "Dataset_class", "Statistic", "Role",
  "Derived", "Derived_flag", "Median_conversion_flag", "Median_conversion_method", "Median_conversion_status",
  "Comparability_caution", "Binary_valid", "Binary_informative",
  "Continuous_valid", "HR_valid", "Numeric_meta_eligible", "Mortality_window",
  "Mortality_window_eligible", "Protocol_meta_eligible", "Meta_exclusion_reason",
  "Exp_value", "Exp_n", "Ctrl_value", "Ctrl_n", "Comments"
)]
save_tab(eligibility_audit, "04_record_level_eligibility")

study_overview = dat %>%
  dplyr::group_by(Study, Study_year, Study_design) %>%
  dplyr::summarise(
    records = dplyr::n(), POOL = sum(Role == "POOL"), SENS = sum(Role == "SENS"),
    SINGLE = sum(Role == "SINGLE"), DESC = sum(Role == "DESC"),
    INDIRECT = sum(Role == "INDIRECT"), NODATA = sum(Role == "NODATA"),
    datasets = paste(unique(Dataset[nzchar(Dataset)]), collapse = "; "),
    .groups = "drop"
  ) %>% dplyr::arrange(Study_year, Study)
save_tab(study_overview, "05_study_overview", "002_Study Level Output")


# Dataset-level descriptive characteristics. Arm N values are outcome-level
# values observed in the extraction; they are not summed because records can
# represent overlapping matched, unmatched, ITT, as-treated, or subgroup cohorts.
collapse_nonblank = function(x) {
  z = sort(unique(trimws(as.character(x))))
  z = z[!is.na(z) & nzchar(z)]
  if (length(z)) paste(z, collapse = "; ") else "Not reported"
}
collapse_numeric_values = function(x) {
  z = sort(unique(x[is.finite(x)]))
  if (length(z)) paste(format(z, trim = TRUE, scientific = FALSE), collapse = "; ") else "Not reported"
}
dataset_characteristics = dat %>%
  dplyr::filter(nzchar(Study), nzchar(Dataset)) %>%
  dplyr::group_by(Study, Study_year, Study_design, Dataset, Dataset_class) %>%
  dplyr::summarise(
    Extraction_records = dplyr::n(),
    Distinct_outcomes = dplyr::n_distinct(Outcome[nzchar(Outcome)]),
    Outcomes_reported = collapse_nonblank(Outcome),
    Protocol_categories = collapse_nonblank(Protocol_category),
    Analysis_roles = collapse_nonblank(Role),
    POOL_records = sum(Role == "POOL"),
    SENS_records = sum(Role == "SENS"),
    SINGLE_records = sum(Role == "SINGLE"),
    DESC_records = sum(Role == "DESC"),
    INDIRECT_records = sum(Role == "INDIRECT"),
    NODATA_records = sum(Role == "NODATA"),
    EUS_CDS_N_values = collapse_numeric_values(Exp_n_num),
    EUS_CDS_N_min = if (any(is.finite(Exp_n_num))) min(Exp_n_num[is.finite(Exp_n_num)]) else NA_real_,
    EUS_CDS_N_max = if (any(is.finite(Exp_n_num))) max(Exp_n_num[is.finite(Exp_n_num)]) else NA_real_,
    ERCP_N_values = collapse_numeric_values(Ctrl_n_num),
    ERCP_N_min = if (any(is.finite(Ctrl_n_num))) min(Ctrl_n_num[is.finite(Ctrl_n_num)]) else NA_real_,
    ERCP_N_max = if (any(is.finite(Ctrl_n_num))) max(Ctrl_n_num[is.finite(Ctrl_n_num)]) else NA_real_,
    Mortality_windows_recorded = collapse_nonblank(Mortality_window[Mortality_window != "not applicable"]),
    Sample_size_interpretation = paste(
      "Arm N values are distinct denominators reported across outcome records;",
      "they are not a unique participant total and must not be added across datasets."
    ),
    .groups = "drop"
  ) %>%
  dplyr::arrange(Study_year, Study, Dataset)
save_tab(dataset_characteristics, "06_dataset_descriptive_characteristics", "002_Study Level Output")

characteristic_availability = data.frame(
  Characteristic = c(
    "Study design", "Publication year", "Dataset/cohort definition",
    "EUS-CDS and ERCP arm denominators", "Country / geographic region",
    "Recruitment period", "Mean/median age", "Sex distribution",
    "BMI / ASA / comorbidity profile", "Neoadjuvant treatment",
    "EUS-CDS device subtype", "Overall follow-up duration",
    "Mortality follow-up window"
  ),
  Availability = c(
    "Mapped to named study identities in the analysis script",
    "Parsed from the year in the study label",
    "Available as extracted Dataset labels",
    "Available for selected outcome records; denominators can vary by outcome",
    "Not captured in maindata.csv; not inferred",
    "Not captured in maindata.csv",
    "Not captured in maindata.csv",
    "Not captured in maindata.csv",
    "Not captured in maindata.csv",
    "Not captured in maindata.csv",
    "Not captured in maindata.csv",
    "Not captured as a study-level variable in maindata.csv",
    "Partially recorded in mortality outcome classification/comments"
  ),
  Interpretation = c(
    "Study-design category is assigned from the study identity, not a dedicated source column.",
    "Year is a label-derived value and should be checked against the final citation.",
    "Separate rows retain matched, unmatched, ITT, as-treated, subgroup, and other cohort labels.",
    "Values are shown as distinct outcome-level Ns; overlapping populations are not summed.",
    "A geographic field would be needed for a reliable country/region summary.",
    "No recruitment dates are available for descriptive aggregation.",
    "No age summary is available for descriptive aggregation.",
    "No sex summary is available for descriptive aggregation.",
    "No baseline clinical covariate summary is available for descriptive aggregation.",
    "No study-level neoadjuvant-treatment distribution is available.",
    "Device subtype is not extracted as a structured variable.",
    "Outcome-specific time windows do not establish overall follow-up duration.",
    "The mortality window is not equivalent to overall follow-up duration."
  ),
  stringsAsFactors = FALSE
)
save_tab(characteristic_availability, "12_characteristic_data_availability", "008_Protocol Audit")

outcome_inventory = dat %>%
  dplyr::group_by(Outcome, Definition_label, Protocol_category, Data_type) %>%
  dplyr::summarise(
    studies = dplyr::n_distinct(Study), records = dplyr::n(),
    POOL = sum(Role == "POOL"), SENS = sum(Role == "SENS"),
    SINGLE = sum(Role == "SINGLE"), DESC = sum(Role == "DESC"),
    INDIRECT = sum(Role == "INDIRECT"), NODATA = sum(Role == "NODATA"),
    .groups = "drop"
  ) %>% dplyr::arrange(Protocol_category, Outcome, Definition_label)
save_tab(outcome_inventory, "06_outcome_inventory")

domain_audit = dat %>%
  dplyr::group_by(Outcome, Definition_label, Protocol_category) %>%
  dplyr::summarise(
    Domain_labels = paste(sort(unique(Domain[nzchar(Domain)])), collapse = "; "),
    n_domains = dplyr::n_distinct(Domain[nzchar(Domain)]),
    Study_labels = paste(sort(unique(Study)), collapse = "; "),
    .groups = "drop"
  )
save_tab(domain_audit, "07_domain_consistency")

dataset_audit = dat %>%
  dplyr::filter(Role %in% c("POOL", "SENS")) %>%
  dplyr::group_by(Outcome, Definition_label, Protocol_category, Study_design) %>%
  dplyr::summarise(
    Studies = dplyr::n_distinct(Study),
    Dataset_definitions = paste(sort(unique(Dataset)), collapse = " || "),
    Dataset_classes = paste(sort(unique(Dataset_class)), collapse = "; "),
    Any_derived = any(Derived_flag),
    Any_caution = any(Comparability_caution),
    .groups = "drop"
  )
save_tab(dataset_audit, "08_dataset_comparability")

mortality_audit = dat[mortality_rows, c(
  "ES_number", "Study", "Outcome_source", "Outcome", "Classification",
  "Mortality_window", "Role", "Dataset", "Exp_value", "Exp_n",
  "Ctrl_value", "Ctrl_n", "Protocol_meta_eligible", "Meta_exclusion_reason", "Comments"
)]
save_tab(mortality_audit, "09_mortality_window_review", "008_Protocol Audit")

source_rr = dat[dat$Binary_valid, , drop = FALSE]
if (nrow(source_rr)) {
  source_rr$Crude_RR_no_correction = with(source_rr,
    (Exp_value_num / Exp_n_num) / (Ctrl_value_num / Ctrl_n_num)
  )
  source_rr$Relative_difference_vs_source_pct = ifelse(
    !is.na(source_rr$Effect_estimate_num) & is.finite(source_rr$Crude_RR_no_correction) &
      source_rr$Effect_estimate_num != 0,
    100 * (source_rr$Crude_RR_no_correction - source_rr$Effect_estimate_num) / source_rr$Effect_estimate_num,
    NA_real_
  )
  save_tab(source_rr[, c(
    "ES_number", "Study", "Outcome", "Role", "Dataset",
    "Exp_value", "Exp_n", "Ctrl_value", "Ctrl_n", "Effect_estimate",
    "Crude_RR_no_correction", "Relative_difference_vs_source_pct", "Derived", "Comments"
  )], "10_source_rr_crosscheck", "008_Protocol Audit")
}

# ---- 09 | Study-level effect-size calculation -----------------------------
section("STEP 2  Calculate study-level effects")

effect_rows = dat[
  dat$Numeric_meta_eligible &
    dat$Role %in% c("POOL", "SENS", "SINGLE", "DESC", "INDIRECT"),
  , drop = FALSE
]
effect_rows$TE = NA_real_
effect_rows$seTE = NA_real_
effect_rows$Variance = NA_real_
effect_rows$Estimate = NA_real_
effect_rows$CI95_low_calc = NA_real_
effect_rows$CI95_high_calc = NA_real_

binary_idx = which(effect_rows$Analysis_measure == "RR")
if (length(binary_idx)) {
  es_rr = metafor::escalc(
    measure = "RR",
    ai = effect_rows$Exp_value_num[binary_idx],
    n1i = effect_rows$Exp_n_num[binary_idx],
    ci = effect_rows$Ctrl_value_num[binary_idx],
    n2i = effect_rows$Ctrl_n_num[binary_idx],
    add = 0.5, to = "only0", drop00 = TRUE
  )
  effect_rows$TE[binary_idx] = as.numeric(es_rr$yi)
  effect_rows$Variance[binary_idx] = as.numeric(es_rr$vi)
}
continuous_idx = which(effect_rows$Analysis_measure %in% c("MD", "SMD"))
for (measure in c("MD", "SMD")) {
  idx = which(effect_rows$Analysis_measure == measure)
  if (!length(idx)) next
  es_cont = metafor::escalc(
    measure = measure,
    m1i = effect_rows$Exp_analysis_value_num[idx],
    sd1i = effect_rows$Exp_analysis_SD_num[idx],
    n1i = effect_rows$Exp_n_num[idx],
    m2i = effect_rows$Ctrl_analysis_value_num[idx],
    sd2i = effect_rows$Ctrl_analysis_SD_num[idx],
    n2i = effect_rows$Ctrl_n_num[idx]
  )
  effect_rows$TE[idx] = as.numeric(es_cont$yi)
  effect_rows$Variance[idx] = as.numeric(es_cont$vi)
}
hr_idx = which(effect_rows$Analysis_measure == "HR")
if (length(hr_idx)) {
  effect_rows$TE[hr_idx] = log(effect_rows$Exp_value_num[hr_idx])
  effect_rows$seTE[hr_idx] = (
    log(effect_rows$HR_upper[hr_idx]) - log(effect_rows$HR_lower[hr_idx])
  ) / (2 * qnorm(0.975))
  effect_rows$Variance[hr_idx] = effect_rows$seTE[hr_idx]^2
}
effect_rows$seTE = ifelse(is.na(effect_rows$seTE), sqrt(effect_rows$Variance), effect_rows$seTE)
effect_rows$Estimate = ifelse(effect_rows$Analysis_measure %in% c("RR", "HR"), exp(effect_rows$TE), effect_rows$TE)
effect_rows$CI95_low_calc = ifelse(
  effect_rows$Analysis_measure %in% c("RR", "HR"),
  exp(effect_rows$TE - qnorm(0.975) * effect_rows$seTE),
  effect_rows$TE - qnorm(0.975) * effect_rows$seTE
)
effect_rows$CI95_high_calc = ifelse(
  effect_rows$Analysis_measure %in% c("RR", "HR"),
  exp(effect_rows$TE + qnorm(0.975) * effect_rows$seTE),
  effect_rows$TE + qnorm(0.975) * effect_rows$seTE
)
hr_effect = effect_rows$Analysis_measure == "HR"
effect_rows$CI95_low_calc[hr_effect] = effect_rows$HR_lower[hr_effect]
effect_rows$CI95_high_calc[hr_effect] = effect_rows$HR_upper[hr_effect]
effect_rows$Estimate[hr_effect] = effect_rows$Exp_value_num[hr_effect]
save_tab(effect_rows, "01_individual_effect_sizes", "002_Study Level Output")

# ---- 10 | Random-effects model engine and analysis groups ------------------
analysis_key = function(x) paste(
  x$Outcome, x$Definition_signature, x$Study_design,
  sep = " || "
)
order_studies = function(x) {
  x[order(is.na(x$Study_year), x$Study_year, x$Study, x$ES_number_num), , drop = FALSE]
}
extract_value = function(object, field) {
  z = object[[field]]
  if (is.null(z) || !length(z)) return(NA_real_)
  suppressWarnings(as.numeric(z[1]))
}
to_natural = function(x, measure) if (measure %in% c("RR", "HR")) exp(x) else x

fit_model = function(x, measure, tau_method = "REML") {
  x = order_studies(x)
  prediction = length(unique(x$Study)) >= 3
  if (measure == "RR") {
    return(meta::metabin(
      event.e = x$Exp_value_num, n.e = x$Exp_n_num,
      event.c = x$Ctrl_value_num, n.c = x$Ctrl_n_num,
      studlab = x$Study, sm = "RR", method = "Inverse",
      incr = 0.5, method.incr = "only0", allstudies = FALSE,
      common = FALSE, random = TRUE, method.tau = tau_method,
      method.random.ci = "HK", adhoc.hakn.ci = "se",
      prediction = prediction, method.predict = "V",
      label.e = arm_experimental, label.c = arm_control,
      keepdata = TRUE, warn = TRUE
    ))
  }
  if (measure %in% c("MD", "SMD")) {
    return(meta::metacont(
      n.e = x$Exp_n_num, mean.e = x$Exp_analysis_value_num, sd.e = x$Exp_analysis_SD_num,
      n.c = x$Ctrl_n_num, mean.c = x$Ctrl_analysis_value_num, sd.c = x$Ctrl_analysis_SD_num,
      studlab = x$Study, sm = measure, method = "Inverse", method.smd = "Hedges",
      common = FALSE, random = TRUE, method.tau = tau_method,
      method.random.ci = "HK", adhoc.hakn.ci = "se",
      prediction = prediction, method.predict = "V",
      label.e = arm_experimental, label.c = arm_control,
      keepdata = TRUE, warn = TRUE
    ))
  }
  if (measure == "HR") {
    return(meta::metagen(
      TE = x$TE, seTE = x$seTE, studlab = x$Study, sm = "HR",
      common = FALSE, random = TRUE, method.tau = tau_method,
      method.random.ci = "HK", adhoc.hakn.ci = "se",
      prediction = prediction, method.predict = "V",
      keepdata = TRUE, warn = TRUE
    ))
  }
  stop("Unsupported effect measure: ", measure, call. = FALSE)
}

model_results = list()
study_results = list()
crosscheck_results = list()
exclusion_log = list()
plot_index = list()
domain_plot_count = 0L
model_objects = list()

log_exclusion = function(lane, x, stage, reason) {
  exclusion_log[[length(exclusion_log) + 1L]] <<- data.frame(
    Analysis_set = lane,
    Outcome = if (nrow(x)) x$Outcome[1] else "",
    Definition = if (nrow(x)) x$Definition_label[1] else "",
    Protocol_category = if (nrow(x)) x$Protocol_category[1] else "",
    Study_design = if (nrow(x)) x$Study_design[1] else "",
    Stage = stage, Reason = reason,
    ES_numbers = if (nrow(x)) paste(x$ES_number, collapse = ";") else "",
    stringsAsFactors = FALSE
  )
}

make_model_plan = function(x, lane) {
  if (!nrow(x)) return(data.frame())
  groups = split(seq_len(nrow(x)), analysis_key(x))
  do.call(rbind, lapply(groups, function(ii) {
    z = x[ii, , drop = FALSE]
    duplicate = anyDuplicated(z$Study) > 0L
    k = length(unique(z$Study))
    data.frame(
      Analysis_set = lane, Outcome = z$Outcome[1],
      Definition = z$Definition_label[1],
      Protocol_category = z$Protocol_category[1],
      Data_type = z$Data_type[1], Study_design = z$Study_design[1],
      Mortality_window = z$Mortality_window[1],
      Records = nrow(z), Independent_studies = k,
      Duplicate_study_rows = duplicate,
      Derived_records = sum(z$Derived_flag),
      Caution_records = sum(z$Comparability_caution),
      Pooling_decision = if (duplicate) "Not pooled: duplicate study rows" else if (k >= 2) "Eligible for pooling" else "Single study: unpooled",
      ES_numbers = paste(z$ES_number, collapse = ";"),
      stringsAsFactors = FALSE
    )
  }))
}

run_lane = function(lane, lane_data) {
  if (!nrow(lane_data)) return(invisible(NULL))
  groups = split(seq_len(nrow(lane_data)), analysis_key(lane_data))
  for (ii in groups) {
    x = order_studies(lane_data[ii, , drop = FALSE])
    measure = unique(x$Analysis_measure)[1]
    k = length(unique(x$Study))
    duplicate = anyDuplicated(x$Study) > 0L
    if (length(unique(x$Analysis_measure)) != 1L) {
      log_exclusion(lane, x, "model eligibility", "Mixed effect measures in one endpoint-definition group.")
      next
    }
    if (duplicate || k < 2L) {
      x$Random_effect_weight = NA_real_
      x$Pooling_status = if (duplicate) "Unpooled: repeated rows from one study" else "Single study; not pooled"
      study_results[[length(study_results) + 1L]] <<- x
      log_exclusion(
        lane, x, "pooling eligibility",
        if (duplicate) "Repeated rows from one study within this exact outcome-definition-design stratum; not treated as independent."
        else "Only one independent study; no pooled estimate or prediction interval."
      )
      next
    }
    fit = tryCatch(fit_model(x, measure, "REML"), error = function(e) {
      log_exclusion(lane, x, "REML model", conditionMessage(e))
      NULL
    })
    if (is.null(fit)) next
    model_key = paste(lane, safe_name(x$Outcome[1]), safe_name(x$Definition_label[1]),
                      safe_name(x$Protocol_category[1]), safe_name(x$Study_design[1]), sep = "_")
    model_objects[[model_key]] <<- fit
    x$Random_effect_weight = if (!is.null(fit$w.random)) as.numeric(fit$w.random) else NA_real_
    x$Pooling_status = "Contributes to random-effects model"
    study_results[[length(study_results) + 1L]] <<- x

    estimate = to_natural(extract_value(fit, "TE.random"), measure)
    ci_low = to_natural(extract_value(fit, "lower.random"), measure)
    ci_high = to_natural(extract_value(fit, "upper.random"), measure)
    prediction_low = if (k >= 3L) extract_value(fit, "lower.predict") else NA_real_
    prediction_high = if (k >= 3L) extract_value(fit, "upper.predict") else NA_real_
    if (measure %in% c("RR", "HR")) {
      prediction_low = ifelse(is.na(prediction_low), NA_real_, exp(prediction_low))
      prediction_high = ifelse(is.na(prediction_high), NA_real_, exp(prediction_high))
    }

    fit_dl = tryCatch(fit_model(x, measure, "DL"), error = function(e) NULL)
    dl_estimate = if (is.null(fit_dl)) NA_real_ else to_natural(extract_value(fit_dl, "TE.random"), measure)
    dl_low = if (is.null(fit_dl)) NA_real_ else to_natural(extract_value(fit_dl, "lower.random"), measure)
    dl_high = if (is.null(fit_dl)) NA_real_ else to_natural(extract_value(fit_dl, "upper.random"), measure)

    model_results[[length(model_results) + 1L]] <<- data.frame(
      Analysis_set = lane, Outcome = x$Outcome[1],
      Definition_label = x$Definition_label[1],
      Definition_signature = x$Definition_signature[1],
      Protocol_category = x$Protocol_category[1], Study_design = x$Study_design[1],
      Mortality_window = x$Mortality_window[1],
      Data_type = x$Data_type[1], Effect_measure = measure,
      k_studies = k, k_records = nrow(x),
      n_EUS_CDS = sum(x$Exp_n_num, na.rm = TRUE),
      n_ERCP = sum(x$Ctrl_n_num, na.rm = TRUE),
      events_EUS_CDS = if (measure == "RR") sum(x$Exp_value_num, na.rm = TRUE) else NA_real_,
      events_ERCP = if (measure == "RR") sum(x$Ctrl_value_num, na.rm = TRUE) else NA_real_,
      Random_effect_estimate = estimate, CI95_low = ci_low, CI95_high = ci_high,
      tau2_REML = extract_value(fit, "tau2"), I2_pct = extract_value(fit, "I2"),
      Q = extract_value(fit, "Q"), p_heterogeneity = extract_value(fit, "pval.Q"),
      p_overall = extract_value(fit, "pval.random"),
      Prediction_low = prediction_low, Prediction_high = prediction_high,
      DL_estimate = dl_estimate, DL_CI95_low = dl_low, DL_CI95_high = dl_high,
      Method = "Inverse-variance random effects; REML tau-squared; Hartung-Knapp CI with ad hoc SE safeguard",
      stringsAsFactors = FALSE
    )

    crosscheck = tryCatch(
      metafor::rma.uni(yi = x$TE, vi = x$Variance, method = "REML", test = "knha"),
      error = function(e) NULL
    )
    if (!is.null(crosscheck)) {
      cf_est = to_natural(as.numeric(crosscheck$b[1, 1]), measure)
      cf_low = to_natural(as.numeric(crosscheck$ci.lb), measure)
      cf_high = to_natural(as.numeric(crosscheck$ci.ub), measure)
      crosscheck_results[[length(crosscheck_results) + 1L]] <<- data.frame(
        Analysis_set = lane, Outcome = x$Outcome[1],
        Definition_label = x$Definition_label[1],
        Protocol_category = x$Protocol_category[1], Study_design = x$Study_design[1],
        Effect_measure = measure, k_studies = k,
        meta_REML_estimate = estimate, meta_CI95_low = ci_low, meta_CI95_high = ci_high,
        metafor_REML_estimate = cf_est, metafor_CI95_low = cf_low, metafor_CI95_high = cf_high,
        Absolute_estimate_difference = abs(estimate - cf_est),
        Method = "metafor::rma.uni(method='REML', test='knha')",
        stringsAsFactors = FALSE
      )
    }
  }
  invisible(NULL)
}

# ---- 11 | Protocol, sensitivity and broadened endpoint lanes ---------------
protocol_candidates = effect_rows[
  effect_rows$Protocol_meta_eligible &
    effect_rows$Role %in% c("POOL", "SENS"),
  , drop = FALSE
]
exploratory_rows = protocol_candidates[
  protocol_candidates$Protocol_category == "Exploratory (not in amended list)",
  , drop = FALSE
]
protocol_rows = protocol_candidates[
  protocol_candidates$Protocol_category != "Exploratory (not in amended list)",
  , drop = FALSE
]
pool_data = protocol_rows[protocol_rows$Role == "POOL", , drop = FALSE]
sens_data = protocol_rows[protocol_rows$Role == "SENS", , drop = FALSE]
exploratory_pool_data = exploratory_rows[exploratory_rows$Role == "POOL", , drop = FALSE]
exploratory_sens_data = exploratory_rows[exploratory_rows$Role == "SENS", , drop = FALSE]

# Broad POPF sensitivity: any reported postoperative pancreatic fistula event
# from a comparative resected-PD cohort. Two studies explicitly define grade
# B/C; Janet 2023 cites ISGPS but does not state the grade in the extraction.
# The mixed definition is disclosed in the label and must not be described as
# the strict clinically significant (grade B/C) endpoint.
broad_popf_data = effect_rows[
  grepl("pancreatic fistula|cr[- ]?popf|popf", tolower(paste(effect_rows$Outcome_source,
      effect_rows$Outcome)), perl = TRUE) &
    effect_rows$Role == "POOL" &
    effect_rows$Protocol_category == "Main" &
    effect_rows$Analysis_measure == "RR" &
    effect_rows$Study_design == "Comparative observational cohort",
  , drop = FALSE
]
if (nrow(broad_popf_data)) {
  broad_popf_data$Outcome = "Reported POPF (mixed grading certainty)"
  broad_popf_data$Definition_label =
    "Mixed grading: grade B/C confirmed in two cohorts; grade unspecified in one"
  broad_popf_data$Protocol_category = "Broad POPF sensitivity"
  broad_popf_data$Definition_signature = paste(
    "binary", "Mixed grading certainty; B/C confirmed or grade unspecified",
    "Broad POPF sensitivity", "not applicable", sep = " || "
  )
  broad_popf_data$Pool_compatibility_key = paste(
    broad_popf_data$Outcome, broad_popf_data$Definition_signature,
    broad_popf_data$Study_design, sep = " || "
  )
}
if (nrow(broad_popf_data) &&
    dplyr::n_distinct(broad_popf_data$Study) != nrow(broad_popf_data)) {
  stop("Broad POPF sensitivity contains more than one record per study.", call. = FALSE)
}

no_derived_data = pool_data[!pool_data$Derived_flag, , drop = FALSE]
strict_data = pool_data[
  !pool_data$Derived_flag & !pool_data$Comparability_caution,
  , drop = FALSE
]
no_median_data = pool_data[!pool_data$Median_conversion_flag, , drop = FALSE]

model_plan_parts = list(
  make_model_plan(pool_data, "POOL"),
  make_model_plan(sens_data, "SENS"),
  make_model_plan(exploratory_pool_data, "EXPLORATORY_POOL"),
  make_model_plan(exploratory_sens_data, "EXPLORATORY_SENS"),
  make_model_plan(broad_popf_data, "BROAD_POPF"),
  make_model_plan(no_derived_data, "POOL_NO_DERIVED"),
  make_model_plan(strict_data, "POOL_STRICT"),
  make_model_plan(no_median_data, "POOL_NO_MEDIAN_CONVERSION")
)
model_plan_parts = Filter(function(x) nrow(x) > 0, model_plan_parts)
model_plan = if (length(model_plan_parts)) do.call(rbind, model_plan_parts) else data.frame()
if (nrow(model_plan)) {
  model_plan = model_plan[order(model_plan$Analysis_set, model_plan$Protocol_category,
                                model_plan$Outcome, model_plan$Definition), , drop = FALSE]
  save_tab(model_plan, "01_analysis_model_plan", "008_Protocol Audit")
}

# One-row-per-extraction-record pooling trace. This shows why each item is,
# or is not, allowed into a primary, sensitivity, exploratory, indirect,
# descriptive, or unpooled lane.
# Compute this cross-reference outside dplyr's data mask: source-record IDs
# are a separate data-provenance key, not an expression to resolve in select().
broad_popf_record_match = dat$ES_number %in% broad_popf_data$ES_number
pooling_audit_data = dat
pooling_audit_data$Broad_POPF_sensitivity_candidate = broad_popf_record_match
pooling_audit_data$Broad_POPF_sensitivity_definition = ifelse(
  broad_popf_record_match,
  paste("Reported POPF; source definition:", dat$Definition_label),
  ""
)
pooling_record_audit = pooling_audit_data %>%
  dplyr::mutate(
    Pooling_lane = dplyr::case_when(
      !Numeric_meta_eligible ~ "Not meta-analysis eligible",
      !Protocol_meta_eligible ~ "Protocol-ineligible",
      Role == "POOL" & Protocol_category == "Exploratory (not in amended list)" ~ "EXPLORATORY_POOL",
      Role == "POOL" ~ "POOL",
      Role == "SENS" & Protocol_category == "Exploratory (not in amended list)" ~ "EXPLORATORY_SENS",
      Role == "SENS" ~ "SENS",
      Role == "INDIRECT" ~ "INDIRECT — not the primary resected PD population",
      Role %in% c("SINGLE", "DESC") ~ "Unpooled single-study/descriptive",
      TRUE ~ paste0("Retained outside pooled models (role ", Role, ")")
    ),
    Pooling_reason = dplyr::case_when(
      !Numeric_meta_eligible & nzchar(Meta_exclusion_reason) ~ Meta_exclusion_reason,
      !Numeric_meta_eligible ~ "No valid numeric event, continuous-summary, or HR input.",
      !Protocol_meta_eligible ~ Meta_exclusion_reason,
      Role == "POOL" ~ paste(
        "Primary protocol candidate. Pooled only with at least one other independent study",
        "having the same outcome, definition, protocol category, and study design."
      ),
      Role == "SENS" ~ "Sensitivity cohort retained in a separate model lane; never added to the primary POOL denominator.",
      Role == "INDIRECT" ~ "Indirect/full randomized-cohort evidence is kept separate from the resected pancreatoduodenectomy population.",
      Role == "SINGLE" ~ "Single-study estimate retained; not treated as a multi-study pooled estimate.",
      Role == "DESC" ~ "Descriptive evidence retained without adding it to a pooled estimate.",
      TRUE ~ "Not assigned to a pooled analysis lane."
    )
  ) %>%
  dplyr::select(
    ES_number, Study, Study_year, Study_design, Outcome_source, Outcome,
    Definition_label, Definition_signature, Protocol_category, Domain,
    Data_type, Analysis_measure, Dataset, Dataset_class, Statistic, Role,
    Numeric_meta_eligible, Protocol_meta_eligible, Meta_exclusion_reason,
    Outcome_harmonization_rule, Outcome_definition_scope, Pool_compatibility_key,
    Broad_POPF_sensitivity_candidate, Broad_POPF_sensitivity_definition,
    Pooling_lane, Pooling_reason, Exp_value, Exp_n, Ctrl_value, Ctrl_n,
    Derived, Comparability_caution, Source_URL, Source_location
  )
save_tab(pooling_record_audit, "02_source_record_pooling_audit", "008_Protocol Audit")

# Confirm primary co-primary endpoints use the exact pre-specified definitions.
popf_pool_inputs = pool_data[pool_data$Outcome == "Clinically significant POPF (ISGPS/ISGPF grade B/C)", , drop = FALSE]
if (nrow(popf_pool_inputs) &&
    any(popf_pool_inputs$Definition_label != "ISGPS grade B/C")) {
  stop("Grade-unspecified pancreatic fistula has entered the CR-POPF B/C primary pool.", call. = FALSE)
}
major_pool_inputs = pool_data[pool_data$Outcome == "Major morbidity (Clavien-Dindo >= IIIa)", , drop = FALSE]
if (nrow(major_pool_inputs) &&
    any(major_pool_inputs$Definition_label != "Clavien-Dindo grade III or higher")) {
  stop("An unconfirmed Clavien-Dindo definition has entered the major morbidity primary pool.", call. = FALSE)
}
if (nrow(broad_popf_data) && dplyr::n_distinct(broad_popf_data$Study) < 2L) {
  stop("Broad POPF sensitivity requires at least two independent studies.", call. = FALSE)
}
mortality_pool_inputs = pool_data[pool_data$Outcome == "Postoperative mortality", , drop = FALSE]
if (nrow(mortality_pool_inputs) &&
    any(!mortality_pool_inputs$Mortality_window %in% c("30-day", "90-day"))) {
  stop("A mortality window outside 30/90 days has entered the primary mortality pool.", call. = FALSE)
}

run_lane("POOL", pool_data)
run_lane("SENS", sens_data)
run_lane("EXPLORATORY_POOL", exploratory_pool_data)
run_lane("EXPLORATORY_SENS", exploratory_sens_data)
run_lane("BROAD_POPF", broad_popf_data)
run_lane("POOL_NO_DERIVED", no_derived_data)
run_lane("POOL_STRICT", strict_data)
run_lane("POOL_NO_MEDIAN_CONVERSION", no_median_data)

# ---- 12 | Forest-plot generation ------------------------------------------
section("STEP 4  Create outcome-specific figures")

write_outcome_figures = function(lane, lane_rows, lane_summary, folder) {
  if (!nrow(lane_rows)) return(invisible(NULL))
  figure_groups = split(seq_len(nrow(lane_rows)),
                        paste(lane_rows$Outcome, lane_rows$Analysis_measure, sep = " || "))
  for (ii in figure_groups) {
    x = lane_rows[ii, , drop = FALSE]
    outcome = unique(x$Outcome)[1]
    measure = unique(x$Analysis_measure)[1]
    if (length(measure) != 1L || is.na(measure)) next
    plot_data = data.frame(
      Panel_label = paste(x$Definition_label, x$Study_design, x$Protocol_category, sep = "\n"),
      Study_label = paste(x$Study, x$Dataset, sep = " — "),
      Estimate = x$Estimate, CI_low = x$CI95_low_calc, CI_high = x$CI95_high_calc,
      Series = "Study", stringsAsFactors = FALSE
    )
    exact_groups = split(
      seq_len(nrow(x)),
      paste(x$Definition_signature, x$Study_design, x$Protocol_category, sep = " || ")
    )
    pooled_parts = lapply(exact_groups, function(gi) {
      g = x[gi[1], , drop = FALSE]
      pooled = lane_summary[
        lane_summary$Outcome == outcome &
          lane_summary$Effect_measure == measure &
          lane_summary$Definition_signature == g$Definition_signature &
          lane_summary$Study_design == g$Study_design &
          lane_summary$Protocol_category == g$Protocol_category,
        , drop = FALSE
      ]
      if (!nrow(pooled)) return(NULL)
      data.frame(
        Panel_label = paste(g$Definition_label, g$Study_design, g$Protocol_category, sep = "\n"),
        Study_label = "Random-effects summary",
        Estimate = pooled$Random_effect_estimate[1],
        CI_low = pooled$CI95_low[1], CI_high = pooled$CI95_high[1],
        Series = "Pooled", stringsAsFactors = FALSE
      )
    })
    pooled_parts = Filter(function(z) !is.null(z) && nrow(z) > 0, pooled_parts)
    if (length(pooled_parts)) plot_data = rbind(plot_data, do.call(rbind, pooled_parts))
    plot_data = plot_data[
      is.finite(plot_data$Estimate) & is.finite(plot_data$CI_low) &
        is.finite(plot_data$CI_high), , drop = FALSE
    ]
    if (!nrow(plot_data)) next
    plot_data$Series = factor(plot_data$Series, levels = c("Study", "Pooled"))
    plot_data$Panel_label = factor(plot_data$Panel_label, levels = unique(plot_data$Panel_label))
    plot_data$Study_label = factor(plot_data$Study_label, levels = rev(unique(plot_data$Study_label)))
    plot_data$Y_position = as.numeric(plot_data$Study_label)
    study_plot_data = plot_data[plot_data$Series == "Study", , drop = FALSE]
    pooled_plot_data = plot_data[plot_data$Series == "Pooled", , drop = FALSE]
    pooled_diamonds = if (nrow(pooled_plot_data)) {
      do.call(rbind, lapply(seq_len(nrow(pooled_plot_data)), function(j) {
        z = pooled_plot_data[j, , drop = FALSE]
        data.frame(
          Panel_label = z$Panel_label,
          Diamond_group = paste0("pooled_", j),
          Diamond_x = c(z$CI_low, z$Estimate, z$CI_high, z$Estimate),
          Diamond_y = c(z$Y_position, z$Y_position + 0.30,
                        z$Y_position, z$Y_position - 0.30),
          stringsAsFactors = FALSE
        )
      }))
    } else {
      data.frame(
        Panel_label = factor(character(), levels = levels(plot_data$Panel_label)),
        Diamond_group = character(), Diamond_x = numeric(), Diamond_y = numeric()
      )
    }
    null_value = if (measure %in% c("RR", "HR")) 1 else 0
    direction_text = if (measure == "RR") {
      if (outcome %in% c("R0 resection", "Technical success", "Clinical success")) {
        "For success outcomes, RR > 1 favours EUS-CDS."
      } else {
        "For adverse events, RR < 1 favours EUS-CDS."
      }
    } else if (measure == "HR") {
      "HR < 1 favours EUS-CDS."
    } else if (outcome == "Days from drainage to surgery") {
      "Negative values indicate shorter time to surgery; this endpoint is descriptive."
    } else {
      "Negative values indicate a lower mean with EUS-CDS."
    }

    p = ggplot2::ggplot(
      plot_data,
      ggplot2::aes(x = Estimate, y = Y_position, colour = Series, shape = Series)
    ) +
      ggplot2::geom_vline(xintercept = null_value, linetype = 2, colour = col_grey, linewidth = 0.4) +
      ggplot2::geom_errorbar(
        data = study_plot_data,
        ggplot2::aes(xmin = CI_low, xmax = CI_high),
        width = 0.18, orientation = "y", linewidth = 0.55
      ) +
      ggplot2::geom_point(data = study_plot_data, size = 2.5, shape = 15) +
      ggplot2::geom_polygon(
        data = pooled_diamonds,
        ggplot2::aes(x = Diamond_x, y = Diamond_y, group = Diamond_group),
        inherit.aes = FALSE, fill = col_pool, colour = col_pool, linewidth = 0.3
      ) +
      ggplot2::scale_y_continuous(
        breaks = seq_along(levels(plot_data$Study_label)),
        labels = levels(plot_data$Study_label),
        expand = ggplot2::expansion(add = 0.45)
      ) +
      ggplot2::scale_colour_manual(values = c("Study" = col_eus, "Pooled" = col_pool), drop = FALSE) +
      ggplot2::scale_shape_manual(values = c("Study" = 15, "Pooled" = 18), drop = FALSE) +
      ggplot2::facet_wrap(~Panel_label, scales = "free_y", ncol = 1) +
      ggplot2::labs(
        title = outcome,
        subtitle = paste(lane, "| study design and definition kept in separate panels"),
        x = if (measure == "RR") "Risk ratio, EUS-CDS versus ERCP (log scale)" else
          if (measure == "HR") "Hazard ratio, EUS-CDS versus ERCP (log scale)" else
            if (measure == "SMD") "Hedges' g, EUS-CDS versus ERCP" else
              "Mean difference, EUS-CDS minus ERCP",
        y = NULL,
        caption = paste(
          direction_text,
          "Squares show individual studies; filled diamonds span pooled estimate and its 95% CI.",
          "Only compatible endpoint definitions and study-design strata are pooled."
        )
      ) +
      theme_pub(9) +
      ggplot2::theme(
        legend.title = ggplot2::element_blank(),
        strip.text = ggplot2::element_text(hjust = 0),
        panel.spacing = grid::unit(0.8, "lines")
      )
    if (measure %in% c("RR", "HR")) p = p + ggplot2::scale_x_log10()
    panel_n = length(unique(plot_data$Panel_label))
    height = max(3.8, 2.2 + 0.48 * nrow(plot_data) + 1.1 * panel_n)
    filename = paste(lane, measure, safe_name(outcome), sep = "_")
    save_plot(p, filename, folder, width = 10.5, height = min(height, 24))
    plot_index[[length(plot_index) + 1L]] <<- data.frame(
      Analysis_set = lane, Outcome = outcome, Effect_measure = measure,
      Definition_panels = panel_n,
      Study_effects = sum(plot_data$Series == "Study"),
      Pooled_estimates = sum(plot_data$Series == "Pooled"),
      Figure_PNG = file.path(folder, paste0(filename, ".png")),
      Figure_PDF = file.path(folder, paste0(filename, ".pdf")),
      stringsAsFactors = FALSE
    )
  }
  invisible(NULL)
}


# Domain-level composite figures. Binary RRs and time-to-event HRs share a
# ratio scale; MD/SMD figures use outcome-specific x scales to avoid comparing
# different clinical units or constructs on one common axis.
classify_composite_domain = function(outcome) {
  z = tolower(as.character(outcome))
  if (grepl(
    "preoperative|pre-operative|before surgery|before operation|drainage|cholangitis|stent dysfunction|biliary obstruction|days from drainage|technical success|clinical success",
    z, perl = TRUE
  )) return("Preoperative")
  if (grepl("operative time|operation time|blood loss|transfusion|intraoperative", z, perl = TRUE)) {
    return("Intraoperative")
  }
  if (grepl(
    "postoperative|post-operative|pancreatic fistula|cr-popf|popf|reported popf|major morbidity|mortality|bile leak|biliary leak|biliary fistula|chyle leak|chylous ascites|delayed gastric emptying|haemorrhage|hemorrhage|infection|collection|reoperation|revision surgery|r0 resection|surgical site|complication|pneumonia|readmission|icu admission|length of hospital stay|post-pancreatectomy",
    z, perl = TRUE
  )) return("Postoperative")
  "Other / unclassified"
}

write_domain_composite_figures = function(lane, lane_rows, lane_summary) {
  if (!nrow(lane_rows)) return(invisible(NULL))
  lane_rows$Composite_domain = vapply(
    lane_rows$Outcome, classify_composite_domain, character(1)
  )
  domain_levels = c("Postoperative", "Preoperative", "Intraoperative", "Other / unclassified")
  for (domain in domain_levels) {
    domain_rows = lane_rows[lane_rows$Composite_domain == domain, , drop = FALSE]
    if (!nrow(domain_rows)) next
    measures = sort(unique(domain_rows$Analysis_measure[!is.na(domain_rows$Analysis_measure)]))
    for (measure in measures) {
      x = domain_rows[domain_rows$Analysis_measure == measure, , drop = FALSE]
      if (!nrow(x)) next

      study_plot = data.frame(
        Outcome_section = x$Outcome,
        Study_label = paste0(
          x$Study, " — ", x$Dataset, " [", x$Definition_label,
          "; ", x$Study_design, "; ", x$Protocol_category, "]"
        ),
        Estimate = x$Estimate,
        CI_low = x$CI95_low_calc,
        CI_high = x$CI95_high_calc,
        Series = "Study",
        stringsAsFactors = FALSE
      )

      pooled_parts = list()
      if (nrow(lane_summary)) {
        strata = unique(x[, c(
          "Outcome", "Definition_signature", "Definition_label",
          "Study_design", "Protocol_category"
        ), drop = FALSE])
        for (j in seq_len(nrow(strata))) {
          g = strata[j, , drop = FALSE]
          pooled = lane_summary[
            lane_summary$Outcome == g$Outcome &
              lane_summary$Effect_measure == measure &
              lane_summary$Definition_signature == g$Definition_signature &
              lane_summary$Study_design == g$Study_design &
              lane_summary$Protocol_category == g$Protocol_category,
            , drop = FALSE
          ]
          if (!nrow(pooled)) next
          pooled_parts[[length(pooled_parts) + 1L]] = data.frame(
            Outcome_section = g$Outcome,
            Study_label = paste(
              "Random-effects summary", g$Definition_label,
              g$Study_design, g$Protocol_category, sep = " — "
            ),
            Estimate = pooled$Random_effect_estimate[1],
            CI_low = pooled$CI95_low[1],
            CI_high = pooled$CI95_high[1],
            Series = "Pooled",
            stringsAsFactors = FALSE
          )
        }
      }
      plot_data = study_plot
      if (length(pooled_parts)) plot_data = rbind(plot_data, do.call(rbind, pooled_parts))
      plot_data = plot_data[
        is.finite(plot_data$Estimate) & is.finite(plot_data$CI_low) &
          is.finite(plot_data$CI_high), , drop = FALSE
      ]
      if (!nrow(plot_data)) next

      plot_data$Series = factor(plot_data$Series, levels = c("Study", "Pooled"))
      plot_data$Outcome_section = factor(
        plot_data$Outcome_section, levels = sort(unique(plot_data$Outcome_section))
      )
      plot_data$Study_label = factor(
        plot_data$Study_label, levels = rev(unique(plot_data$Study_label))
      )
      plot_data$Y_position = as.numeric(plot_data$Study_label)
      study_plot_data = plot_data[plot_data$Series == "Study", , drop = FALSE]
      pooled_plot_data = plot_data[plot_data$Series == "Pooled", , drop = FALSE]
      pooled_diamonds = if (nrow(pooled_plot_data)) {
        do.call(rbind, lapply(seq_len(nrow(pooled_plot_data)), function(j) {
          z = pooled_plot_data[j, , drop = FALSE]
          data.frame(
            Outcome_section = z$Outcome_section,
            Diamond_group = paste0("pooled_", j),
            Diamond_x = c(z$CI_low, z$Estimate, z$CI_high, z$Estimate),
            Diamond_y = c(z$Y_position, z$Y_position + 0.30,
                          z$Y_position, z$Y_position - 0.30),
            stringsAsFactors = FALSE
          )
        }))
      } else {
        data.frame(
          Outcome_section = factor(character(), levels = levels(plot_data$Outcome_section)),
          Diamond_group = character(), Diamond_x = numeric(), Diamond_y = numeric()
        )
      }
      null_value = if (measure %in% c("RR", "HR")) 1 else 0
      x_label = if (measure == "RR") {
        "Risk ratio (EUS-CDS versus ERCP; log scale)"
      } else if (measure == "HR") {
        "Hazard ratio (log scale)"
      } else if (measure == "SMD") {
        "Standardised mean difference (Hedges' g; outcome-specific scale)"
      } else {
        "Mean difference (EUS-CDS minus ERCP; outcome-specific units and scale)"
      }
      caption_text = if (measure == "RR") {
        paste(
          "Reference line = 1. For adverse events, RR < 1 favours EUS-CDS;",
          "for success outcomes, RR > 1 favours EUS-CDS.",
          "Filled diamonds span the pooled estimate and 95% CI; squares show individual studies."
        )
      } else if (measure == "HR") {
        paste(
          "Reference line = 1; HR < 1 favours EUS-CDS.",
          "Filled diamonds span the pooled estimate and 95% CI; squares show individual studies."
        )
      } else {
        paste(
          "Reference line = 0. Each outcome is a separate section with its own x-axis scale;",
          "continuous outcomes with different units are not placed on a common scale.",
          "Filled diamonds span the pooled estimate and 95% CI; squares show individual studies."
        )
      }

      scale_mode = if (measure %in% c("RR", "HR")) "free_y" else "free"
      p = ggplot2::ggplot(
        plot_data,
        ggplot2::aes(x = Estimate, y = Y_position, colour = Series, shape = Series)
      ) +
        ggplot2::geom_vline(
          xintercept = null_value, linetype = 2, colour = col_grey, linewidth = 0.4
        ) +
        ggplot2::geom_errorbar(
          data = study_plot_data,
          ggplot2::aes(xmin = CI_low, xmax = CI_high),
          width = 0.18, orientation = "y", linewidth = 0.5
        ) +
        ggplot2::geom_point(data = study_plot_data, size = 2.2, shape = 15) +
        ggplot2::geom_polygon(
          data = pooled_diamonds,
          ggplot2::aes(x = Diamond_x, y = Diamond_y, group = Diamond_group),
          inherit.aes = FALSE, fill = col_pool, colour = col_pool, linewidth = 0.3
        ) +
        ggplot2::scale_y_continuous(
          breaks = seq_along(levels(plot_data$Study_label)),
          labels = levels(plot_data$Study_label),
          expand = ggplot2::expansion(add = 0.45)
        ) +
        ggplot2::scale_colour_manual(
          values = c("Study" = col_eus, "Pooled" = col_pool), drop = FALSE
        ) +
        ggplot2::scale_shape_manual(
          values = c("Study" = 15, "Pooled" = 18), drop = FALSE
        ) +
        ggplot2::facet_wrap(
          ~Outcome_section, scales = scale_mode, ncol = 1, strip.position = "top"
        ) +
        ggplot2::labs(
          title = paste(domain, "outcomes —", measure),
          subtitle = paste(
            lane, "| one effect measure per figure | outcome-specific sections"
          ),
          x = x_label, y = NULL, colour = NULL, shape = NULL,
          caption = caption_text
        ) +
        theme_pub(8.5) +
        ggplot2::theme(
          axis.text.y = ggplot2::element_text(size = 6.5),
          strip.text = ggplot2::element_text(hjust = 0, face = "bold", size = 8.5),
          panel.spacing = grid::unit(0.55, "lines"),
          legend.position = "bottom"
        )
      if (measure %in% c("RR", "HR")) p = p + ggplot2::scale_x_log10()

      n_outcomes = dplyr::n_distinct(plot_data$Outcome_section)
      height = min(32, max(6, 2.4 + 0.34 * nrow(plot_data) + 0.75 * n_outcomes))
      filename = paste(lane, measure, safe_name(domain), "combined", sep = "_")
      save_plot(p, filename, "004_Pooled Plot", width = 12.5, height = height)
      plot_index[[length(plot_index) + 1L]] <<- data.frame(
        Analysis_set = lane,
        Outcome = paste(domain, "combined outcomes"),
        Effect_measure = measure,
        Definition_panels = n_outcomes,
        Study_effects = sum(plot_data$Series == "Study"),
        Pooled_estimates = sum(plot_data$Series == "Pooled"),
        Figure_PNG = file.path("004_Pooled Plot", paste0(filename, ".png")),
        Figure_PDF = file.path("004_Pooled Plot", paste0(filename, ".pdf")),
        stringsAsFactors = FALSE
      )
      domain_plot_count <<- domain_plot_count + 1L
    }
  }
  invisible(NULL)
}

model_results_df = if (length(model_results)) do.call(rbind, model_results) else data.frame()
study_results_df = if (length(study_results)) do.call(rbind, study_results) else data.frame()
crosscheck_df = if (length(crosscheck_results)) do.call(rbind, crosscheck_results) else data.frame()

pool_plot_rows = protocol_rows[protocol_rows$Role == "POOL", , drop = FALSE]
sens_plot_rows = protocol_rows[protocol_rows$Role == "SENS", , drop = FALSE]
exploratory_pool_plot_rows = exploratory_pool_data
exploratory_sens_plot_rows = exploratory_sens_data
unpooled_plot_rows = effect_rows[effect_rows$Role %in% c("SINGLE", "DESC", "INDIRECT"), , drop = FALSE]
primary_summary = if (nrow(model_results_df)) model_results_df[model_results_df$Analysis_set == "POOL", , drop = FALSE] else data.frame()
broad_popf_summary = if (nrow(model_results_df)) {
  model_results_df[model_results_df$Analysis_set == "BROAD_POPF", , drop = FALSE]
} else data.frame()
sens_summary = if (nrow(model_results_df)) model_results_df[model_results_df$Analysis_set == "SENS", , drop = FALSE] else data.frame()
exploratory_pool_summary = if (nrow(model_results_df)) model_results_df[model_results_df$Analysis_set == "EXPLORATORY_POOL", , drop = FALSE] else data.frame()
exploratory_sens_summary = if (nrow(model_results_df)) model_results_df[model_results_df$Analysis_set == "EXPLORATORY_SENS", , drop = FALSE] else data.frame()
broad_popf_summary = if (nrow(model_results_df)) {
  model_results_df[model_results_df$Analysis_set == "BROAD_POPF", , drop = FALSE]
} else data.frame()

popf_primary = primary_summary[
  primary_summary$Outcome == "Clinically significant POPF (ISGPS/ISGPF grade B/C)" &
    primary_summary$Protocol_category == "Main", , drop = FALSE
]
morbidity_primary = primary_summary[
  primary_summary$Outcome == "Major morbidity (Clavien-Dindo >= IIIa)" &
    primary_summary$Protocol_category == "Main", , drop = FALSE
]
runtime_invariants = data.frame(
  Check = c(
    "Source record identifiers are present and unique",
    "Exploratory outcomes are excluded from protocol POOL",
    "Protocol mortality models use 30- or 90-day follow-up only",
    "CR-POPF main outcome has two independent contributing studies",
    "Major morbidity main outcome has two independent contributing studies",
    "Single-study 90-day mortality is not pooled",
    "Pooled model records are independent by study",
    "All pooled estimates and confidence limits are finite"
  ),
  Status = c(
    "PASS",
    if (all(pool_data$Protocol_category != "Exploratory (not in amended list)")) "PASS" else "FAIL",
    if (!any(pool_data$Outcome == "Postoperative mortality" & !pool_data$Mortality_window_eligible)) "PASS" else "FAIL",
    if (nrow(popf_primary) == 1L && popf_primary$k_studies[1] == 2L) "PASS" else "FAIL",
    if (nrow(morbidity_primary) == 1L && morbidity_primary$k_studies[1] == 2L) "PASS" else "FAIL",
    if (!any(primary_summary$Outcome == "Postoperative mortality")) "PASS" else "FAIL",
    if (!nrow(model_results_df) || all(model_results_df$k_records == model_results_df$k_studies)) "PASS" else "FAIL",
    if (!nrow(model_results_df) || all(
      is.finite(model_results_df$Random_effect_estimate) &
        is.finite(model_results_df$CI95_low) &
        is.finite(model_results_df$CI95_high)
    )) "PASS" else "FAIL"
  ),
  stringsAsFactors = FALSE
)
if (any(runtime_invariants$Status != "PASS")) {
  failed_checks = runtime_invariants$Check[runtime_invariants$Status != "PASS"]
  stop("Runtime protocol validation failed: ", paste(failed_checks, collapse = "; "), call. = FALSE)
}
save_tab(runtime_invariants, "11_runtime_protocol_invariants", "008_Protocol Audit")

write_outcome_figures("POOL", pool_plot_rows, primary_summary, "003_Forrest Plot")
write_outcome_figures("SENS", sens_plot_rows, sens_summary, "007_Additional")
write_outcome_figures("EXPLORATORY_POOL", exploratory_pool_plot_rows, exploratory_pool_summary, "007_Additional")
write_outcome_figures("EXPLORATORY_SENS", exploratory_sens_plot_rows, exploratory_sens_summary, "007_Additional")
write_outcome_figures("SINGLE_DESC_INDIRECT", unpooled_plot_rows, data.frame(), "002_Study Level Output")
write_outcome_figures("BROAD_POPF", broad_popf_data, broad_popf_summary, "004_Pooled Plot")
write_domain_composite_figures("BROAD_POPF", broad_popf_data, broad_popf_summary)
write_domain_composite_figures("POOL", pool_plot_rows, primary_summary)
write_domain_composite_figures("SENS", sens_plot_rows, sens_summary)
write_domain_composite_figures("EXPLORATORY_POOL", exploratory_pool_plot_rows, exploratory_pool_summary)
write_domain_composite_figures("EXPLORATORY_SENS", exploratory_sens_plot_rows, exploratory_sens_summary)
write_domain_composite_figures("SINGLE_DESC_INDIRECT", unpooled_plot_rows, data.frame())

# ---- 13 | Data coverage visualisation -------------------------------------
role_levels = c("POOL", "SENS", "SINGLE", "DESC", "INDIRECT", "NODATA")
coverage = dat %>%
  dplyr::mutate(Role_rank = match(Role, role_levels)) %>%
  dplyr::group_by(Outcome, Definition_label, Study) %>%
  dplyr::slice_min(order_by = Role_rank, n = 1, with_ties = FALSE) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(Role = factor(Role, levels = role_levels),
                Outcome_panel = paste0(Outcome, "\n", Definition_label))
coverage$Outcome_panel = factor(coverage$Outcome_panel, levels = rev(unique(coverage$Outcome_panel)))
p_coverage = ggplot2::ggplot(coverage, ggplot2::aes(x = Study, y = Outcome_panel, fill = Role)) +
  ggplot2::geom_tile(colour = "white", linewidth = 0.7) +
  ggplot2::scale_fill_manual(
    values = c(
      "POOL" = col_eus, "SENS" = "#6BAED6", "SINGLE" = "#9ECAE1",
      "DESC" = "#D9D9D9", "INDIRECT" = "#FDD0A2", "NODATA" = "#F7F7F7"
    ),
    drop = FALSE, name = "Extraction role"
  ) +
  ggplot2::scale_x_discrete(position = "top") +
  ggplot2::labs(
    title = "Outcome data available from each study",
    x = NULL, y = NULL,
    caption = "Rows retain distinct endpoint definitions. POOL and SENS records are not combined."
  ) +
  theme_pub(8.5) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(angle = 30, hjust = 0),
    axis.line = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
    legend.key.size = grid::unit(0.35, "cm"),
    panel.grid = ggplot2::element_blank()
  )
save_plot(p_coverage, "Fig1_outcome_coverage", "003_Forrest Plot", 10,
          max(7, 0.30 * nlevels(coverage$Outcome_panel) + 2))

# ---- 14 | Additional statistical analyses ---------------------------------
section("STEP 5  Sensitivity and robustness")

leave_one_out = list()
primary_groups = split(seq_len(nrow(pool_data)), analysis_key(pool_data))
for (ii in primary_groups) {
  x = order_studies(pool_data[ii, , drop = FALSE])
  if (length(unique(x$Study)) < 3L || anyDuplicated(x$Study)) next
  for (study in unique(x$Study)) {
    reduced = x[x$Study != study, , drop = FALSE]
    measure = unique(reduced$Analysis_measure)[1]
    fit = tryCatch(fit_model(reduced, measure, "REML"), error = function(e) NULL)
    if (is.null(fit)) next
    leave_one_out[[length(leave_one_out) + 1L]] = data.frame(
      Outcome = x$Outcome[1], Definition_label = x$Definition_label[1],
      Protocol_category = x$Protocol_category[1], Study_design = x$Study_design[1],
      Omitted_study = study, k_studies = length(unique(reduced$Study)),
      Effect_measure = measure,
      Estimate = to_natural(extract_value(fit, "TE.random"), measure),
      CI95_low = to_natural(extract_value(fit, "lower.random"), measure),
      CI95_high = to_natural(extract_value(fit, "upper.random"), measure),
      stringsAsFactors = FALSE
    )
  }
}
loo_df = if (length(leave_one_out)) {
  do.call(rbind, leave_one_out)
} else {
  data.frame(Note = "Not applicable: no primary analysis group had at least three independent studies.")
}
save_tab(loo_df, "01_leave_one_out", "007_Additional")

if (nrow(model_results_df)) {
  popf_scope_comparison = dplyr::bind_rows(
    primary_summary[primary_summary$Outcome == "Clinically significant POPF (ISGPS/ISGPF grade B/C)", , drop = FALSE],
    broad_popf_summary
  )
  if (nrow(popf_scope_comparison)) {
    save_tab(popf_scope_comparison, "16_popf_strict_vs_broad_sensitivity", "006_Summary")
  }
  harmonized_current_results = model_results_df %>%
    dplyr::arrange(Analysis_set, Protocol_category, Outcome, Effect_measure, Study_design)
  save_tab(harmonized_current_results, "15_harmonized_outcome_results_all_lanes", "006_Summary")
  save_tab(model_results_df, "02_model_results_all_lanes", "006_Summary")
  save_tab(primary_summary, "03_primary_POOL_results", "006_Summary")
  save_tab(sens_summary, "04_recorded_SENS_results", "007_Additional")
  save_tab(model_results_df[model_results_df$Analysis_set == "POOL_NO_DERIVED", , drop = FALSE],
           "05_POOL_no_derived", "007_Additional")
  save_tab(model_results_df[model_results_df$Analysis_set == "POOL_STRICT", , drop = FALSE],
           "06_POOL_strict", "007_Additional")
  save_tab(model_results_df[model_results_df$Analysis_set == "POOL_NO_MEDIAN_CONVERSION", , drop = FALSE],
           "07_POOL_no_median_conversion", "007_Additional")
}
if (nrow(study_results_df)) save_tab(study_results_df, "08_study_level_model_inputs", "002_Study Level Output")
if (nrow(crosscheck_df)) save_tab(crosscheck_df, "09_meta_metafor_crosscheck", "007_Additional")

publication_bias_rows = list()
if (nrow(primary_summary)) {
  for (i in seq_len(nrow(primary_summary))) {
    summary_row = primary_summary[i, , drop = FALSE]
    z = pool_data[
      pool_data$Outcome == summary_row$Outcome &
        pool_data$Definition_signature == summary_row$Definition_signature &
        pool_data$Study_design == summary_row$Study_design &
        pool_data$Protocol_category == summary_row$Protocol_category,
      , drop = FALSE
    ]
    k = dplyr::n_distinct(z$Study)
    result_row = data.frame(
      Outcome = summary_row$Outcome,
      Definition_label = summary_row$Definition_label,
      Protocol_category = summary_row$Protocol_category,
      Study_design = summary_row$Study_design,
      Effect_measure = summary_row$Effect_measure,
      k_studies = k,
      Funnel_plot = ifelse(k >= 10, "Eligible", "Not performed: fewer than 10 studies"),
      Egger_p = NA_real_, Harbord_p = NA_real_, Peters_p = NA_real_,
      Asymmetry_detected = NA,
      Trimfill_k0 = NA_real_, Trimfill_estimate = NA_real_,
      Trimfill_CI95_low = NA_real_, Trimfill_CI95_high = NA_real_,
      Trimfill_status = ifelse(k >= 10, "Pending", "Not performed: fewer than 10 studies"),
      stringsAsFactors = FALSE
    )
    if (k >= 10) {
      fit = tryCatch(fit_model(z, summary_row$Effect_measure, "REML"), error = function(e) NULL)
      if (!is.null(fit)) {
        egger = tryCatch(meta::metabias(fit, method.bias = "Egger", k.min = 10), error = function(e) NULL)
        if (!is.null(egger)) result_row$Egger_p = extract_value(egger, "pval")
        if (summary_row$Effect_measure == "RR") {
          harbord = tryCatch(meta::metabias(fit, method.bias = "Harbord", k.min = 10), error = function(e) NULL)
          peters = tryCatch(meta::metabias(fit, method.bias = "Peters", k.min = 10), error = function(e) NULL)
          if (!is.null(harbord)) result_row$Harbord_p = extract_value(harbord, "pval")
          if (!is.null(peters)) result_row$Peters_p = extract_value(peters, "pval")
        }
        test_p = c(result_row$Egger_p, result_row$Harbord_p, result_row$Peters_p)
        result_row$Asymmetry_detected = any(is.finite(test_p) & test_p < 0.05)
        if (isTRUE(result_row$Asymmetry_detected)) {
          tf = tryCatch(meta::trimfill(fit, common = FALSE, random = TRUE), error = function(e) NULL)
          if (!is.null(tf)) {
            result_row$Trimfill_k0 = extract_value(tf, "k0")
            result_row$Trimfill_estimate = to_natural(extract_value(tf, "TE.random"), summary_row$Effect_measure)
            result_row$Trimfill_CI95_low = to_natural(extract_value(tf, "lower.random"), summary_row$Effect_measure)
            result_row$Trimfill_CI95_high = to_natural(extract_value(tf, "upper.random"), summary_row$Effect_measure)
            result_row$Trimfill_status = "Performed after at least one asymmetry test p < 0.05"
          } else {
            result_row$Trimfill_status = "Asymmetry flagged; trim-and-fill model failed."
          }
        } else {
          result_row$Trimfill_status = "Not applied: no asymmetry test p < 0.05."
        }

        se_grid = seq(0, max(z$seTE, na.rm = TRUE) * 1.1, length.out = 100)
        funnel_band = data.frame(
          se = rep(se_grid, 2),
          effect = c(as.numeric(fit$TE.random) - 1.96 * se_grid,
                     as.numeric(fit$TE.random) + 1.96 * se_grid),
          boundary = rep(c("Lower 95% boundary", "Upper 95% boundary"), each = length(se_grid))
        )
        p_funnel = ggplot2::ggplot(z, ggplot2::aes(x = TE, y = seTE)) +
          ggplot2::geom_line(data = funnel_band, ggplot2::aes(x = effect, y = se, group = boundary),
                             inherit.aes = FALSE, colour = col_grey, linewidth = 0.5) +
          ggplot2::geom_point(colour = col_eus, size = 2) +
          ggplot2::geom_vline(xintercept = as.numeric(fit$TE.random), linetype = 2, colour = col_pool) +
          ggplot2::scale_y_reverse() +
          ggplot2::labs(title = summary_row$Outcome,
                        x = "Study effect on log / natural scale", y = "Standard error",
                        caption = "Funnel plot shown only when at least 10 independent studies contribute.") +
          theme_pub(9)
        save_plot(p_funnel, paste0("Funnel_", safe_name(summary_row$Outcome),
                                   "_", safe_name(summary_row$Definition_label)),
                  "005_Publication Bias", 7, 6)
      } else {
        result_row$Trimfill_status = "Not performed: the random-effects model could not be refitted."
      }
    }
    publication_bias_rows[[length(publication_bias_rows) + 1L]] = result_row
  }
}
publication_bias = if (length(publication_bias_rows)) do.call(rbind, publication_bias_rows) else data.frame()
save_tab(publication_bias, "10_publication_bias_eligibility", "005_Publication Bias")


# ---- 15 | Protocol completion and narrative synthesis ---------------------
section("STEP 6  Protocol audit, narrative evidence and reviewer templates")

narrative_rows = which(dat$Role %in% c("POOL", "SENS", "SINGLE", "DESC", "INDIRECT"))
narrative_evidence = dat[narrative_rows, c(
  "ES_number", "Study", "Study_year", "Study_design", "Outcome_source", "Outcome",
  "Protocol_category", "Domain", "Classification", grade_column, "Definition_label",
  "Data_type", "Dataset", "Dataset_class", "Statistic", "Role", "Derived",
  "Exp_value", "Exp_disp", "Exp_n", "Ctrl_value", "Ctrl_disp", "Ctrl_n",
  "Exp_analysis_value", "Exp_analysis_SD", "Ctrl_analysis_value", "Ctrl_analysis_SD",
  "Median_conversion_flag", "Median_conversion_method", "Median_conversion_status",
  "Effect_measure", "Effect_estimate", "CI95_low", "CI95_high",
  "Source_URL", "Source_location", "Verbatim_snippet", "Comments"
), drop = FALSE]
narrative_evidence$Exp_event_pct = ifelse(
  dat$Data_type[narrative_rows] == "binary" &
    !is.na(parse_num(narrative_evidence$Exp_value)) &
    !is.na(parse_num(narrative_evidence$Exp_n)) &
    parse_num(narrative_evidence$Exp_n) > 0,
  100 * parse_num(narrative_evidence$Exp_value) / parse_num(narrative_evidence$Exp_n), NA_real_
)
narrative_evidence$Ctrl_event_pct = ifelse(
  dat$Data_type[narrative_rows] == "binary" &
    !is.na(parse_num(narrative_evidence$Ctrl_value)) &
    !is.na(parse_num(narrative_evidence$Ctrl_n)) &
    parse_num(narrative_evidence$Ctrl_n) > 0,
  100 * parse_num(narrative_evidence$Ctrl_value) / parse_num(narrative_evidence$Ctrl_n), NA_real_
)
narrative_evidence$Exp_analysis_mean_used = dat$Exp_analysis_value_num[narrative_rows]
narrative_evidence$Exp_analysis_SD_used = dat$Exp_analysis_SD_num[narrative_rows]
narrative_evidence$Ctrl_analysis_mean_used = dat$Ctrl_analysis_value_num[narrative_rows]
narrative_evidence$Ctrl_analysis_SD_used = dat$Ctrl_analysis_SD_num[narrative_rows]
save_tab(narrative_evidence, "01_study_level_narrative_evidence", "007_Additional")

median_conversion_audit = dat[dat$Median_conversion_flag, c(
  "ES_number", "Study", "Outcome_source", "Statistic",
  "Exp_value", "Exp_disp", "Exp_n", "Ctrl_value", "Ctrl_disp", "Ctrl_n",
  "Exp_analysis_value", "Exp_analysis_SD", "Ctrl_analysis_value", "Ctrl_analysis_SD",
  "Exp_analysis_value_source_num", "Exp_analysis_SD_source_num",
  "Ctrl_analysis_value_source_num", "Ctrl_analysis_SD_source_num",
  "Exp_analysis_value_num", "Exp_analysis_SD_num",
  "Ctrl_analysis_value_num", "Ctrl_analysis_SD_num",
  "Median_conversion_method", "Median_conversion_status"
), drop = FALSE]
save_tab(median_conversion_audit, "03_median_conversion_review", "008_Protocol Audit")

narrative_inventory = dat %>%
  dplyr::filter(Role %in% c("POOL", "SENS", "SINGLE", "DESC", "INDIRECT")) %>%
  dplyr::group_by(Outcome, Definition_label, Protocol_category, Data_type, Study_design) %>%
  dplyr::summarise(
    Independent_studies = dplyr::n_distinct(Study),
    Studies = paste(sort(unique(Study)), collapse = "; "),
    ES_numbers = paste(ES_number, collapse = ";"),
    POOL_records = sum(Role == "POOL"),
    SENS_records = sum(Role == "SENS"),
    SINGLE_records = sum(Role == "SINGLE"),
    DESC_records = sum(Role == "DESC"),
    INDIRECT_records = sum(Role == "INDIRECT"),
    Quantitative_records = sum(Protocol_meta_eligible & Role %in% c("POOL", "SENS")),
    Narrative_status = dplyr::if_else(
      dplyr::first(Protocol_category) == "Exploratory (not in amended list)",
      "Exploratory evidence; not part of protocol synthesis",
      dplyr::if_else(
        Independent_studies < 2,
        "Narrative only: fewer than two independent studies",
        "Review definition compatibility and dataset overlap before pooling"
      )
    ),
    .groups = "drop"
  ) %>%
  dplyr::arrange(Protocol_category, Outcome, Definition_label, Study_design)
save_tab(narrative_inventory, "02_narrative_synthesis_inventory", "007_Additional")

study_eligibility_template = data.frame(
  Study = sort(unique(dat$Study)),
  Study_design_as_coded = vapply(sort(unique(dat$Study)), function(s) unique(dat$Study_design[dat$Study == s])[1], character(1)),
  Adults_at_least_18 = "",
  Malignant_distal_biliary_obstruction = "",
  EUS_CDS_preoperative_intervention_and_device = "",
  ERCP_transpapillary_comparator = "",
  Pancreaticoduodenectomy_intended = "",
  Eligible_comparative_design = "",
  At_least_five_per_arm = "",
  Separable_distal_surgical_subgroup = "",
  Inclusion_decision = "",
  Full_text_exclusion_reason = "",
  Reviewer_1 = "", Reviewer_2 = "", Consensus = "",
  Source_page_or_quote = "",
  stringsAsFactors = FALSE
)
save_tab(study_eligibility_template, "03_study_eligibility_review_template", "008_Protocol Audit")

author_contact_template = data.frame(
  Study = sort(unique(dat$Study)),
  Missing_data_or_clarification = "",
  Relevant_ES_numbers = "",
  Corresponding_author_or_contact = "",
  Date_contacted = "",
  Response_received = "",
  Response_summary = "",
  Follow_up_required = "",
  Resolved_by_reviewer = "",
  stringsAsFactors = FALSE
)
save_tab(author_contact_template, "10_author_contact_missing_data_log", "008_Protocol Audit")

prisma_stages = c(
  "Records identified from databases", "Records identified from other sources",
  "Duplicate records removed", "Records screened", "Records excluded",
  "Reports sought for retrieval", "Reports not retrieved",
  "Reports assessed for eligibility", "Reports excluded at full text",
  "Studies included in qualitative synthesis", "Studies included in quantitative synthesis"
)
prisma_template = data.frame(
  PRISMA_stage = prisma_stages, Count = NA_integer_, Notes = "",
  stringsAsFactors = FALSE
)
save_tab(prisma_template, "04_PRISMA_2020_flow_template", "008_Protocol Audit")

rob_domains = list(
  "RoB 2" = c(
    "Randomization process", "Deviations from intended interventions",
    "Missing outcome data", "Measurement of the outcome",
    "Selection of the reported result", "Overall risk of bias"
  ),
  "Newcastle-Ottawa Scale" = c("Selection", "Comparability", "Outcome", "Overall NOS score"),
  "ROBINS-I" = c(
    "Confounding", "Selection of participants into the study",
    "Classification of interventions", "Deviations from intended interventions",
    "Missing data", "Measurement of outcomes",
    "Selection of the reported result", "Overall risk of bias"
  )
)
rob_rows = list()
for (study in sort(unique(dat$Study))) {
  design = unique(dat$Study_design[dat$Study == study])[1]
  tools_for_study = if (design == "Randomized controlled trial") {
    "RoB 2"
  } else if (design == "Comparative observational cohort") {
    c("Newcastle-Ottawa Scale", "ROBINS-I")
  } else {
    "Design confirmation required"
  }
  for (tool_name in tools_for_study) {
    domains = if (tool_name == "Design confirmation required") "Confirm study design and appropriate risk-of-bias tool" else rob_domains[[tool_name]]
    for (domain in domains) {
      rob_rows[[length(rob_rows) + 1L]] = data.frame(
        Study = study, Study_design = design, Tool = tool_name, Domain = domain,
        Reviewer_1_judgement = "", Reviewer_2_judgement = "",
        Consensus_judgement = "", Supporting_quote_or_page = "",
        Rationale = "", stringsAsFactors = FALSE
      )
    }
  }
}
risk_of_bias_template = do.call(rbind, rob_rows)
save_tab(risk_of_bias_template, "05_risk_of_bias_review_template", "008_Protocol Audit")

grade_base = unique(dat[
  dat$Protocol_category == "Main" &
    (dat$Outcome != "Postoperative mortality" | dat$Mortality_window %in% c("30-day", "90-day")),
  c("Outcome", "Definition_label", "Study_design", "Mortality_window"), drop = FALSE
])
grade_template = grade_base
grade_template$Independent_studies = NA_integer_
grade_template$n_EUS_CDS = NA_real_
grade_template$n_ERCP = NA_real_
grade_template$Effect_measure = ""
grade_template$Pooled_effect = ""
grade_template$Risk_of_bias = "Not assessed"
grade_template$Inconsistency = "Not assessed"
grade_template$Indirectness = "Not assessed"
grade_template$Imprecision = "Not assessed"
grade_template$Publication_bias = "Not assessed"
grade_template$Overall_certainty = "Not assessed"
grade_template$Reviewer_1 = ""
grade_template$Reviewer_2 = ""
grade_template$Consensus_and_rationale = ""
for (i in seq_len(nrow(grade_template))) {
  g = dat[
    dat$Protocol_category == "Main" &
      dat$Outcome == grade_template$Outcome[i] &
      dat$Definition_label == grade_template$Definition_label[i] &
      dat$Study_design == grade_template$Study_design[i] &
      dat$Mortality_window == grade_template$Mortality_window[i] &
      dat$Role == "POOL" & dat$Protocol_meta_eligible,
    , drop = FALSE
  ]
  if (nrow(g)) {
    g = g[!duplicated(g$Study), , drop = FALSE]
    grade_template$Independent_studies[i] = dplyr::n_distinct(g$Study)
    grade_template$n_EUS_CDS[i] = sum(g$Exp_n_num, na.rm = TRUE)
    grade_template$n_ERCP[i] = sum(g$Ctrl_n_num, na.rm = TRUE)
  }
  m = primary_summary[
    primary_summary$Outcome == grade_template$Outcome[i] &
      primary_summary$Definition_label == grade_template$Definition_label[i] &
      primary_summary$Study_design == grade_template$Study_design[i] &
      primary_summary$Mortality_window == grade_template$Mortality_window[i],
    , drop = FALSE
  ]
  if (nrow(m)) {
    grade_template$Independent_studies[i] = m$k_studies[1]
    grade_template$n_EUS_CDS[i] = m$n_EUS_CDS[1]
    grade_template$n_ERCP[i] = m$n_ERCP[1]
    grade_template$Effect_measure[i] = m$Effect_measure[1]
    grade_template$Pooled_effect[i] = fmt_ci(m$Random_effect_estimate[1], m$CI95_low[1], m$CI95_high[1])
  }
}
save_tab(grade_template, "06_GRADE_evidence_profile_template", "008_Protocol Audit")

protocol_data_items = data.frame(
  Data_item = c(
    "Study author/year and study design", "Country/region", "Setting and multicenter status",
    "Recruitment period", "Sample size by outcome arm", "Age and sex",
    "BMI, bilirubin and CBD diameter", "Duodenal stenosis", "Tumor histology",
    "Resectability status", "Neoadjuvant treatment", "EUS-CDS device and stent type",
    "Initial EUS-CDS indication", "ERCP stent type", "Outcome definitions and follow-up window",
    "Events, denominators and continuous summary statistics", "Source URL/location and verbatim support"
  ),
  Availability_in_maindata = c(
    "Study label; design mapped in script", "Not captured", "Not captured",
    "Not captured", "Present for selected outcome records", "Not captured",
    "Not captured", "Not captured", "Not captured",
    "Not captured", "Not captured", "Not captured",
    "Not captured", "Not captured", "Partially captured; requires source-level verification",
    "Present for selected records; missing values retained", "Columns exist; record-level completeness varies"
  ),
  Analysis_action = c(
    "Descriptive overview", "Requires extraction", "Requires extraction",
    "Requires extraction", "Used only where supplied for each endpoint", "Requires extraction",
    "Requires extraction", "Requires extraction", "Requires extraction",
    "Requires extraction", "Requires extraction", "Requires extraction",
    "Requires extraction", "Requires extraction", "Definition-stratified analysis; unresolved definitions kept separate",
    "Meta-analysis eligibility checks and narrative table", "Retain provenance in audit and narrative tables"
  ),
  stringsAsFactors = FALSE
)
save_tab(protocol_data_items, "07_protocol_data_item_completeness", "008_Protocol Audit")

subgroup_feasibility = data.frame(
  Protocol_subgroup = c(
    "Study design", "EUS-CDS device type", "Preoperative treatment: upfront surgery versus neoadjuvant",
    "Initial EUS-CDS indication", "Geographic region"
  ),
  Data_availability = c(
    "Study design mapped for named studies", "Not present in extraction",
    "Not present in extraction", "Not present in extraction", "Not present in extraction"
  ),
  Status = c(
    "Implemented through separate design-stratified models; no interaction test due sparse data",
    "Not estimable; requires device/stent extraction",
    "Not estimable; requires treatment-stratified extraction",
    "Not estimable; requires indication extraction",
    "Not estimable; requires country/region extraction"
  ),
  stringsAsFactors = FALSE
)
save_tab(subgroup_feasibility, "08_subgroup_analysis_feasibility", "008_Protocol Audit")

sensitivity_feasibility = data.frame(
  Protocol_sensitivity = c(
    "Leave-one-out influence analysis",
    "Exclude high/serious/critical risk-of-bias studies",
    "Restrict to EUS-CDS device subtypes",
    "Exclude median-summary records",
    "Exclude mathematically derived/caveated records",
    "Adjusted OR / adjusted effect estimate sensitivity",
    "Alternative first-intent / as-treated populations"
  ),
  Status = c(
    if (nrow(loo_df) > 0 && !"Note" %in% names(loo_df)) "Run for groups with at least three independent studies" else "Not applicable: no primary group has at least three independent studies",
    "Pending reviewer assessments; template provided and no risk-based exclusions applied",
    "Not estimable: device subtype is not available in maindata.csv",
    "Implemented as POOL_NO_MEDIAN_CONVERSION; excludes all median-summary rows whether extracted mean/SDs were supplied or estimated",
    "Implemented as POOL_NO_DERIVED and POOL_STRICT",
    "Not estimable: no adjusted OR/effect estimate field is populated in maindata.csv",
    "Separate SENS lane retained where supplied"
  ),
  stringsAsFactors = FALSE
)
save_tab(sensitivity_feasibility, "09_sensitivity_analysis_feasibility", "008_Protocol Audit")

# ---- 16 | Reporting, historical-source integration and export --------------
section("STEP 7  Build final audit, methods notes and source archive")

if (length(exclusion_log)) {
  exclusion_df = do.call(rbind, exclusion_log)
} else {
  exclusion_df = data.frame(
    Analysis_set = character(), Outcome = character(), Definition = character(),
    Protocol_category = character(), Study_design = character(), Stage = character(),
    Reason = character(), ES_numbers = character()
  )
}
save_tab(exclusion_df, "11_analysis_exclusions", "008_Protocol Audit")

validation = data.frame(
  Check = c(
    "CSV rows loaded", "All expected source columns present",
    "ES_number unique and nonblank", "Rows with valid binary input",
    "Rows with valid continuous input", "Rows with valid HR input",
    "POOL records retained", "SENS records retained",
    "Mortality records excluded by protocol window",
    "Studies represented"
  ),
  Status = c(
    "PASS",
    if (length(missing_columns) == 0) "PASS" else "FAIL",
    if (all(nzchar(dat$ES_number)) && !anyDuplicated(dat$ES_number)) "PASS" else "WARNING",
    if (sum(dat$Binary_informative) > 0) "PASS" else "WARNING",
    if (sum(dat$Continuous_valid) > 0) "PASS" else "INFO",
    if (sum(dat$HR_valid) > 0) "PASS" else "INFO",
    "INFO", "INFO", "INFO", "INFO"
  ),
  Value = c(
    nrow(dat), length(expected_columns), sum(nzchar(dat$ES_number)),
    sum(dat$Binary_informative), sum(dat$Continuous_valid), sum(dat$HR_valid),
    sum(dat$Role == "POOL"), sum(dat$Role == "SENS"),
    sum(mortality_rows & !dat$Mortality_window_eligible),
    dplyr::n_distinct(dat$Study)
  ),
  stringsAsFactors = FALSE
)
save_tab(validation, "12_data_validation_checks", "008_Protocol Audit")

protocol_notes = c(
  "EUS-CDS versus ERCP: protocol-led systematic review and meta-analysis.",
  paste0("Source: ", input_path),
  paste0("Source records loaded: ", nrow(dat), "; studies: ", dplyr::n_distinct(dat$Study), "."),
  paste0("Minimum arm size: ", min_arm_n, " participants in each arm."),
  "Roles POOL and SENS are kept in separate analysis lanes. SINGLE/DESC and INDIRECT evidence is retained and plotted without pooled estimates. NODATA is never recoded as zero.",
  "Models are stratified by study design, exact outcome, endpoint definition, protocol category, data type and, for mortality, follow-up window.",
  "Strict clinically significant POPF is the ISGPS/ISGPF grade B/C endpoint. A separate BROAD_POPF sensitivity combines all reported pancreatic fistula events in the comparative resected-PD cohorts; one included cohort has no grade stated. The broad estimate is a mixed-definition sensitivity, not a substitute for the grade B/C primary endpoint.",
  "Study-level descriptive profiles combine the current maindata extraction with source-specific Claude and Gemini study inventory/modifier tables. Source-prefixed fields are retained independently to show differences rather than silently reconciling them.",
  "Claude/Gemini descriptive arm sizes and current outcome-level arm denominators are not added together; matched, unmatched, intention-to-treat and as-treated cohorts may overlap.",
  "Explicit grade-B/C endpoint labels are accepted as grade-defined binary endpoints even if the source table does not separately tabulate B and C. Grade-unspecified pancreatic fistula is excluded from the strict grade B/C pool and included only in the separately labelled broad POPF sensitivity.",
  "Claude and Gemini legacy pooled-result tables are converted to one standardized reporting schema for comparison only. Their aggregate pooled estimates are never re-entered as observations; current models are recomputed only from independent source-level extraction records.",
  "Major morbidity is harmonised only as Clavien-Dindo grade III or higher when the extracted grades support that definition. Other definitions remain separate.",
  "Mortality is eligible for protocol synthesis only when the extraction identifies a 30-day or 90-day window. In-hospital-only and unclear-window mortality remain descriptive and are not pooled with 30-/90-day mortality.",
  "Binary outcomes are pooled as risk ratios using inverse-variance random effects, REML tau-squared, Hartung-Knapp confidence intervals and the ad hoc SE safeguard. A 0.5 continuity correction is applied only to zero cells; double-zero and double-all-event tables are not used to estimate RR.",
  "Continuous outcomes use mean differences when units are directly comparable and Hedges' g when SMD is explicitly specified. For median/IQR records, existing extracted analysis mean/SD values are retained when available; Wan et al. (2014) estimates are used only for arms without a complete extracted analysis pair and with compatible numeric median/IQR/sample-size inputs. Original extraction values are preserved. Unit-bearing or otherwise unconvertible median/range records remain descriptive.",
  "Hazard ratios are reconstructed from the supplied HR confidence limits where available. The current extraction contains single-study survival evidence and does not support pooled time-to-event synthesis.",
  "DerSimonian-Laird is reported as a secondary estimator. A metafor REML/Hartung-Knapp cross-check is exported for pooled groups. Harbord and Peters tests accompany Egger for binary outcomes only when at least 10 studies contribute; trim-and-fill is applied only after a flagged asymmetry test.",
  "Prediction intervals are reported only when at least three independent studies contribute. Funnel plots and Egger tests are performed only when at least 10 independent studies contribute.",
  "Each outcome has its own forest figure. Panels separate endpoint definitions, study-design strata and protocol categories; protocol POOL/SENS and exploratory figures are kept in separate lanes.",
  "Exploratory outcomes outside the amended protocol are analyzed in separate EXPLORATORY_POOL and EXPLORATORY_SENS lanes and never enter the protocol primary summary. The extraction lacks device subtype, initial EUS indication, neoadjuvant-treatment, and geographic fields; these subgroup analyses are not inferred.",
  "Dataset-level descriptive characteristics are exported by study and dataset. Arm N values are outcome-level denominators and are not summed because cohort structures can overlap.",
  "The dataset contains overlapping cohort structures and derived/caveated values. Review dataset comparability, eligibility, mortality-window, and strict-sensitivity tables before interpreting pooled estimates.",
  "Risk-of-bias, study-eligibility, PRISMA, GRADE, and missing-data author-contact templates are exported for independent reviewer completion; no reviewer judgements or certainty ratings are inferred from the outcome CSV.",
  "The current extraction does not contain adjusted ORs/effect estimates or the clinical covariates needed for the planned device, neoadjuvant, indication, and region subgroup analyses."
)
writeLines(protocol_notes, file.path(output_path, "008_Protocol Audit", "methods_and_interpretation_notes.txt"), useBytes = TRUE)
writeLines(capture.output(sessionInfo()), file.path(output_path, "sessionInfo.txt"))

# Preserve every existing Claude and Gemini analysis deliverable verbatim.
# These remain separate historical analyses rather than being silently
# mixed into the current protocol-locked V1.3.0 estimates.
copy_legacy_analysis = function(source_dir, target_dir, source_script) {
  source_path = file.path(project_dir, source_dir)
  if (!dir.exists(source_path)) stop("Legacy analysis folder is missing: ", source_path)
  files = list.files(source_path, recursive = TRUE, full.names = TRUE,
                     all.files = TRUE, no.. = TRUE)
  files = files[!is.na(file.info(files)$isdir) & !file.info(files)$isdir]
  if (!length(files)) stop("Legacy analysis folder contains no files: ", source_path)
  for (src in files) {
    rel = substring(src, nchar(source_path) + 2L)
    dst = file.path(target_dir, rel)
    dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
    copied = file.copy(src, dst, overwrite = TRUE, copy.mode = FALSE, copy.date = TRUE)
    if (!isTRUE(copied)) stop("Could not archive legacy analysis file: ", src)
  }
  script_src = file.path(project_dir, source_script)
  if (!file.exists(script_src)) stop("Legacy analysis script is missing: ", script_src)
  dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
  script_dst = file.path(target_dir, basename(source_script))
  if (!file.copy(script_src, script_dst, overwrite = TRUE, copy.mode = FALSE, copy.date = TRUE)) {
    stop("Could not archive legacy analysis script: ", script_src)
  }
  archived_files = c(file.path(target_dir, substring(files, nchar(source_path) + 2L)), script_dst)
  data.frame(
    Source_analysis = if (grepl("claude", source_dir, ignore.case = TRUE)) "Claude" else "Gemini",
    Original_folder = source_dir,
    Archived_folder = substring(target_dir, nchar(output_path) + 2L),
    Source_script = source_script,
    Files_archived_including_script = length(archived_files),
    CSV_files = sum(grepl("\\.csv$", archived_files, ignore.case = TRUE)),
    PDF_files = sum(grepl("\\.pdf$", archived_files, ignore.case = TRUE)),
    PNG_files = sum(grepl("\\.png$", archived_files, ignore.case = TRUE)),
    Workbook_files = sum(grepl("\\.xlsx$", archived_files, ignore.case = TRUE)),
    stringsAsFactors = FALSE
  )
}
legacy_archive_root = file.path(output_path, "009_Previous AI Analyses")
legacy_inventory = rbind(
  copy_legacy_analysis("claude analysis", file.path(legacy_archive_root, "Claude"), "Claude.R"),
  copy_legacy_analysis("gemini analysis", file.path(legacy_archive_root, "Gemini"), "gemini.R")
)
save_tab(legacy_inventory, "01_legacy_analysis_inventory", "009_Previous AI Analyses")
legacy_readme = c(
  "PREVIOUS CLAUDE AND GEMINI ANALYSES — PRESERVED SOURCE PACKAGE",
  "",
  "This directory contains verbatim copies of the complete existing Claude and Gemini analysis folders, including CSV tables, Excel workbooks, figures (PNG/PDF), session information, manifests, and R source scripts.",
  "",
  "These historical analyses are retained in full for auditability and review. They are not re-run by the V1.3.0 workflow and their numerical estimates are not silently combined with the current protocol-locked analysis.",
  "The analyses use different outcome harmonisation, cohort selection, pooling eligibility, indirect-evidence inclusion, and/or interval choices. Study-level descriptive data from Claude and Gemini are consolidated with source columns below; disagreements are retained rather than silently reconciled. Compare original methods and tables before using a legacy estimate.",
  "The current V1.3.0 primary analysis remains in 006_Summary. Current domain figures are separately labelled by analysis lane and effect measure.",
  "",
  "Archive inventory: 01_legacy_analysis_inventory.csv and the matching workbook sheet.",
  "Original Claude folder: Claude/",
  "Original Gemini folder: Gemini/"
)
writeLines(legacy_readme, file.path(legacy_archive_root, "README.txt"), useBytes = TRUE)

# ---- 17 | Historical study-characteristics sources ------------------------
section("STEP 8  Integrate current, Claude and Gemini study descriptives")
# Read the original descriptive tables from both historical analysis packages.
# Preserve source-specific values in separate columns; do not overwrite
# discrepancies with a falsely reconciled single value.
# Read each archived CSV once. Descriptive summaries can optionally
# normalise blank character cells to NA on a copy, while workbook sheets keep
# the original imported blank strings.
legacy_csv_cache = list()
read_legacy_csv = function(path, blank_as_na = FALSE) {
  path_key = normalizePath(path, winslash = "/", mustWork = TRUE)
  if (is.null(legacy_csv_cache[[path_key]])) {
    legacy_csv_cache[[path_key]] <<- utils::read.csv(
      path_key, stringsAsFactors = FALSE, check.names = FALSE,
      fileEncoding = "UTF-8"
    )
  }
  x = legacy_csv_cache[[path_key]]
  if (blank_as_na) {
    for (column in names(x)) {
      if (is.character(x[[column]])) {
        blank = !is.na(x[[column]]) & !nzchar(trimws(x[[column]]))
        x[[column]][blank] = NA_character_
      }
    }
  }
  x
}
source_column = function(x, name, default = "") {
  if (name %in% names(x)) as.character(x[[name]]) else rep(default, nrow(x))
}
study_key = function(x) trimws(as.character(x))

claude_study_source = read_legacy_csv(file.path(
  legacy_archive_root, "Claude", "tables", "1a_study_overview.csv"
), blank_as_na = TRUE)
claude_modifier_source = read_legacy_csv(file.path(
  legacy_archive_root, "Claude", "tables", "7e_study_level_modifiers.csv"
), blank_as_na = TRUE)
gemini_study_source = read_legacy_csv(file.path(
  legacy_archive_root, "Gemini", "01_tables", "Step1_Study_Paper_Inventory.csv"
), blank_as_na = TRUE)
gemini_metric_source = read_legacy_csv(file.path(
  legacy_archive_root, "Gemini", "01_tables", "Step2_All_Study_Level_Metrics.csv"
), blank_as_na = TRUE)

claude_study_source = claude_study_source[
  !is.na(claude_study_source$Study) & nzchar(study_key(claude_study_source$Study)),
  , drop = FALSE
]
claude_modifier_source = claude_modifier_source[
  !is.na(claude_modifier_source$Study) & nzchar(study_key(claude_modifier_source$Study)),
  , drop = FALSE
]
gemini_study_source = gemini_study_source[
  !is.na(gemini_study_source$Study) & nzchar(study_key(gemini_study_source$Study)),
  , drop = FALSE
]
gemini_metric_source = gemini_metric_source[
  !is.na(gemini_metric_source$Study) & nzchar(study_key(gemini_metric_source$Study)),
  , drop = FALSE
]

claude_study_descriptives = data.frame(
  Study = study_key(claude_study_source$Study),
  Claude_year = source_column(claude_study_source, "year"),
  Claude_dataset_descriptions = source_column(claude_study_source, "datasets"),
  Claude_max_EUS_CDS_n = parse_num(source_column(claude_study_source, "max_EUS_CDS_n")),
  Claude_max_ERCP_n = parse_num(source_column(claude_study_source, "max_ERCP_n")),
  Claude_primary_outcome_count = parse_num(source_column(claude_study_source, "outcomes_primary")),
  Claude_outcomes_with_any_data = parse_num(source_column(claude_study_source, "outcomes_any_data")),
  Claude_rows_not_reported = parse_num(source_column(claude_study_source, "rows_not_reported")),
  Claude_contribution_status = source_column(claude_study_source, "contributes"),
  stringsAsFactors = FALSE
)
claude_modifier_descriptives = data.frame(
  Study = study_key(claude_modifier_source$Study),
  Claude_design_description = source_column(claude_modifier_source, "design"),
  Claude_rescue_EUS_CDS = source_column(claude_modifier_source, "rescue_EUS_CDS"),
  Claude_complication_window = source_column(claude_modifier_source, "complication_window"),
  Claude_mortality_window = source_column(claude_modifier_source, "mortality_window"),
  Claude_fistula_grade_stated = source_column(claude_modifier_source, "fistula_grade_stated"),
  stringsAsFactors = FALSE
)
gemini_study_descriptives = data.frame(
  Study = study_key(gemini_study_source$Study),
  Gemini_study_design = source_column(gemini_study_source, "Study_Design"),
  Gemini_stent_type = source_column(gemini_study_source, "Stent_Type"),
  Gemini_protocol_status = source_column(gemini_study_source, "Protocol_Status"),
  Gemini_NODATA_records = parse_num(source_column(gemini_study_source, "NODATA")),
  Gemini_DESC_records = parse_num(source_column(gemini_study_source, "DESC")),
  Gemini_INDIRECT_records = parse_num(source_column(gemini_study_source, "INDIRECT")),
  Gemini_POOL_records = parse_num(source_column(gemini_study_source, "POOL")),
  Gemini_SENS_records = parse_num(source_column(gemini_study_source, "SENS")),
  Gemini_SINGLE_records = parse_num(source_column(gemini_study_source, "SINGLE")),
  Gemini_total_extracted_rows = parse_num(source_column(gemini_study_source, "Total_Extracted_Rows")),
  stringsAsFactors = FALSE
)
gemini_metric_descriptives = gemini_metric_source %>%
  dplyr::mutate(Study = study_key(Study)) %>%
  dplyr::group_by(Study) %>%
  dplyr::summarise(
    Gemini_metric_rows = dplyr::n(),
    Gemini_distinct_outcomes = dplyr::n_distinct(Outcome[nzchar(Outcome)]),
    Gemini_outcomes = collapse_nonblank(Outcome),
    Gemini_datasets = collapse_nonblank(Dataset),
    Gemini_domains = collapse_nonblank(Domain),
    Gemini_protocol_categories = collapse_nonblank(Protocol_category),
    Gemini_data_types = collapse_nonblank(Data_type),
    Gemini_metrics_EUS_CDS = collapse_nonblank(exp_arm_str),
    Gemini_metrics_ERCP = collapse_nonblank(ctrl_arm_str),
    .groups = "drop"
  )

current_study_descriptives = dat %>%
  dplyr::filter(!is.na(Study), nzchar(Study)) %>%
  dplyr::group_by(Study) %>%
  dplyr::summarise(
    Current_year = collapse_nonblank(Study_year),
    Current_study_design = collapse_nonblank(Study_design),
    Current_dataset_definitions = collapse_nonblank(Dataset),
    Current_extraction_records = dplyr::n(),
    Current_distinct_outcomes = dplyr::n_distinct(Outcome[nzchar(Outcome)]),
    Current_outcomes = collapse_nonblank(Outcome),
    Current_POOL_records = sum(Role == "POOL"),
    Current_SENS_records = sum(Role == "SENS"),
    Current_SINGLE_records = sum(Role == "SINGLE"),
    Current_DESC_records = sum(Role == "DESC"),
    Current_INDIRECT_records = sum(Role == "INDIRECT"),
    Current_NODATA_records = sum(Role == "NODATA"),
    Current_EUS_CDS_arm_N_values = collapse_numeric_values(Exp_n_num),
    Current_ERCP_arm_N_values = collapse_numeric_values(Ctrl_n_num),
    Current_EUS_CDS_max_outcome_N = if (any(is.finite(Exp_n_num))) max(Exp_n_num, na.rm = TRUE) else NA_real_,
    Current_ERCP_max_outcome_N = if (any(is.finite(Ctrl_n_num))) max(Ctrl_n_num, na.rm = TRUE) else NA_real_,
    .groups = "drop"
  )

# Source-specific tables are also delivered directly for transparent review.
save_tab(claude_study_descriptives, "01_claude_study_descriptives", "002_Study Level Output")
save_tab(claude_modifier_descriptives, "02_claude_clinical_modifiers", "002_Study Level Output")
save_tab(gemini_study_descriptives, "03_gemini_study_inventory", "002_Study Level Output")
save_tab(gemini_metric_descriptives, "04_gemini_outcome_metrics_p", "002_Study Level Output")

integrated_study_descriptives = Reduce(
  function(x, y) merge(x, y, by = "Study", all = TRUE, sort = FALSE),
  list(
    current_study_descriptives,
    claude_study_descriptives,
    claude_modifier_descriptives,
    gemini_study_descriptives,
    gemini_metric_descriptives
  )
)
integrated_study_descriptives = integrated_study_descriptives[
  order(integrated_study_descriptives$Study), , drop = FALSE
]
integrated_study_descriptives$Descriptive_source_coverage = vapply(
  seq_len(nrow(integrated_study_descriptives)),
  function(i) {
    available = c(
      if (!is.na(integrated_study_descriptives$Current_extraction_records[i]) && is.finite(integrated_study_descriptives$Current_extraction_records[i])) "Current maindata",
      if (!is.na(integrated_study_descriptives$Claude_contribution_status[i]) &&
          nzchar(integrated_study_descriptives$Claude_contribution_status[i])) "Claude",
      if (!is.na(integrated_study_descriptives$Gemini_study_design[i]) &&
          nzchar(integrated_study_descriptives$Gemini_study_design[i])) "Gemini"
    )
    paste(available, collapse = "; ")
  },
  character(1)
)
integrated_study_descriptives$Interpretation_note = paste(
  "Fields prefixed Current, Claude and Gemini retain the value from that source.",
  "Study-level arm N values are maxima or distinct outcome denominators, not additive participant totals.",
  "Design, cohort and follow-up differences should be reviewed before subgroup pooling."
)
save_tab(integrated_study_descriptives, "05_integrated_study_descriptives", "002_Study Level Output")

# Import every Claude/Gemini CSV table into the main workbook on separate,
# source-prefixed sheets. Original folders (including the legacy workbooks,
# all PNG/PDF figures, CSVs and R scripts) remain archived verbatim as well.
legacy_csv_paths = c(
  list.files(file.path(legacy_archive_root, "Claude", "tables"),
             pattern = "\\.csv$", full.names = TRUE, ignore.case = TRUE),
  list.files(file.path(legacy_archive_root, "Gemini", "01_tables"),
             pattern = "\\.csv$", full.names = TRUE, ignore.case = TRUE)
)
if (!length(legacy_csv_paths)) stop("No Claude/Gemini legacy CSV tables were found to import.")
LEGACY_TABLES = list()
legacy_sheet_names = character(length(legacy_csv_paths))
used_legacy_sheets = names(TABLES)
for (i in seq_along(legacy_csv_paths)) {
  source_name = if (grepl(
    file.path(legacy_archive_root, "Claude"), legacy_csv_paths[i], fixed = TRUE
  )) "Claude" else "Gemini"
  stem = safe_name(sub("\\.csv$", "", basename(legacy_csv_paths[i]), ignore.case = TRUE))
  base_name = paste(source_name, stem, sep = "_")
  candidate = substr(base_name, 1, 31)
  suffix_n = 2L
  while (candidate %in% used_legacy_sheets) {
    suffix = paste0("_", suffix_n)
    candidate = paste0(substr(base_name, 1, 31 - nchar(suffix)), suffix)
    suffix_n = suffix_n + 1L
  }
  legacy_sheet_names[i] = candidate
  used_legacy_sheets = c(used_legacy_sheets, candidate)
  LEGACY_TABLES[[candidate]] = read_legacy_csv(legacy_csv_paths[i])
}
legacy_table_sheet_map = data.frame(
  Source_analysis = ifelse(
    grepl(file.path(legacy_archive_root, "Claude"), legacy_csv_paths, fixed = TRUE),
    "Claude", "Gemini"
  ),
  Archived_CSV = substring(legacy_csv_paths, nchar(output_path) + 2L),
  Workbook_sheet = legacy_sheet_names,
  stringsAsFactors = FALSE
)
save_tab(legacy_table_sheet_map, "02_legacy_table_sheet_map", "009_Previous AI Analyses")

# ---- 18 | Merge source-prefixed study profiles and provenance ------------
# Original CSVs remain archived and separate. This consolidated view keeps
# source attribution in the column names and retains differences between tools.
legacy_table = function(source, file_name) {
  idx = which(
    legacy_table_sheet_map$Source_analysis == source &
      basename(legacy_table_sheet_map$Archived_CSV) == file_name
  )
  if (!length(idx)) return(data.frame())
  LEGACY_TABLES[[legacy_table_sheet_map$Workbook_sheet[idx[1]]]]
}

claude_overview = legacy_table("Claude", "1a_study_overview.csv")
claude_modifiers = legacy_table("Claude", "7e_study_level_modifiers.csv")
gemini_inventory = legacy_table("Gemini", "Step1_Study_Paper_Inventory.csv")
gemini_metrics = legacy_table("Gemini", "Step2_All_Study_Level_Metrics.csv")
gemini_outcome_categories = legacy_table("Gemini", "Step1_Outcome_Metric_Categorization.csv")

if (nrow(claude_overview)) {
  claude_overview = claude_overview[nzchar(claude_overview$Study), , drop = FALSE]
  names(claude_overview)[names(claude_overview) == "year"] = "Claude_year"
  names(claude_overview)[names(claude_overview) == "datasets"] = "Claude_dataset_summary"
  names(claude_overview)[names(claude_overview) == "max_EUS_CDS_n"] = "Claude_max_EUS_CDS_n"
  names(claude_overview)[names(claude_overview) == "max_ERCP_n"] = "Claude_max_ERCP_n"
  names(claude_overview)[names(claude_overview) == "outcomes_primary"] = "Claude_primary_outcomes"
  names(claude_overview)[names(claude_overview) == "outcomes_any_data"] = "Claude_outcomes_with_any_data"
  names(claude_overview)[names(claude_overview) == "rows_not_reported"] = "Claude_rows_not_reported"
  names(claude_overview)[names(claude_overview) == "contributes"] = "Claude_analysis_contribution"
  names(claude_overview)[names(claude_overview) == "Study"] = "Study"
}
if (nrow(claude_modifiers)) {
  names(claude_modifiers)[names(claude_modifiers) == "design"] = "Claude_reported_design"
  names(claude_modifiers)[names(claude_modifiers) == "rescue_EUS_CDS"] = "Claude_rescue_EUS_CDS"
  names(claude_modifiers)[names(claude_modifiers) == "complication_window"] = "Claude_complication_window"
  names(claude_modifiers)[names(claude_modifiers) == "mortality_window"] = "Claude_mortality_window"
  names(claude_modifiers)[names(claude_modifiers) == "fistula_grade_stated"] = "Claude_fistula_grade_stated"
}
if (nrow(gemini_inventory)) {
  names(gemini_inventory)[names(gemini_inventory) == "Study_Design"] = "Gemini_study_design"
  names(gemini_inventory)[names(gemini_inventory) == "Stent_Type"] = "Gemini_stent_type"
  names(gemini_inventory)[names(gemini_inventory) == "Protocol_Status"] = "Gemini_protocol_status"
  for (nm in c("NODATA", "DESC", "INDIRECT", "POOL", "SENS", "SINGLE", "Total_Extracted_Rows")) {
    if (nm %in% names(gemini_inventory)) names(gemini_inventory)[names(gemini_inventory) == nm] = paste0("Gemini_", nm)
  }
}
if (nrow(gemini_metrics)) {
  gemini_metrics = gemini_metrics[nzchar(gemini_metrics$Study), , drop = FALSE]
  gemini_metric_summary = gemini_metrics %>%
    dplyr::group_by(Study) %>%
    dplyr::summarise(
      Gemini_metric_records = dplyr::n(),
      Gemini_metric_study_design = collapse_nonblank(Study_Design),
      Gemini_dataset_labels = collapse_nonblank(Dataset),
      Gemini_outcome_labels = collapse_nonblank(Outcome),
      Gemini_data_types = collapse_nonblank(Data_type),
      Gemini_metric_POOL_rows = sum(Role == "POOL"),
      Gemini_metric_SENS_rows = sum(Role == "SENS"),
      Gemini_metric_SINGLE_rows = sum(Role == "SINGLE"),
      Gemini_metric_DESC_rows = sum(Role == "DESC"),
      Gemini_metric_INDIRECT_rows = sum(Role == "INDIRECT"),
      Gemini_metric_NODATA_rows = sum(Role == "NODATA"),
      .groups = "drop"
    )
} else {
  gemini_metric_summary = data.frame()
}
if (nrow(gemini_outcome_categories)) {
  gemini_outcome_categories = gemini_outcome_categories[
    nzchar(gemini_outcome_categories$Outcome), , drop = FALSE
  ]
  save_tab(gemini_outcome_categories, "10_gemini_outcome_category_descriptives", "009_Previous AI Analyses")
}

current_study_descriptives = dat %>%
  dplyr::group_by(Study) %>%
  dplyr::summarise(
    Current_year = if (any(!is.na(Study_year))) max(Study_year, na.rm = TRUE) else NA_integer_,
    Current_study_design = collapse_nonblank(Study_design),
    Current_dataset_labels = collapse_nonblank(Dataset),
    Current_extraction_records = dplyr::n(),
    Current_distinct_outcomes = dplyr::n_distinct(Outcome[nzchar(Outcome)]),
    Current_POOL_records = sum(Role == "POOL"),
    Current_SENS_records = sum(Role == "SENS"),
    Current_SINGLE_records = sum(Role == "SINGLE"),
    Current_DESC_records = sum(Role == "DESC"),
    Current_INDIRECT_records = sum(Role == "INDIRECT"),
    Current_NODATA_records = sum(Role == "NODATA"),
    Current_EUS_CDS_N_values = collapse_numeric_values(Exp_n_num),
    Current_ERCP_N_values = collapse_numeric_values(Ctrl_n_num),
    Current_sample_size_note = paste(
      "Outcome-level denominators across cohort records;",
      "not a unique participant count and not summed across datasets."
    ),
    .groups = "drop"
  )

integrated_study_descriptives = current_study_descriptives
if (nrow(claude_overview)) {
  integrated_study_descriptives = dplyr::full_join(
    integrated_study_descriptives, claude_overview, by = "Study"
  )
}
if (nrow(claude_modifiers)) {
  integrated_study_descriptives = dplyr::full_join(
    integrated_study_descriptives, claude_modifiers, by = "Study"
  )
}
if (nrow(gemini_inventory)) {
  integrated_study_descriptives = dplyr::full_join(
    integrated_study_descriptives, gemini_inventory, by = "Study"
  )
}
if (nrow(gemini_metric_summary)) {
  integrated_study_descriptives = dplyr::full_join(
    integrated_study_descriptives, gemini_metric_summary, by = "Study"
  )
}
integrated_study_descriptives = integrated_study_descriptives %>%
  dplyr::arrange(Current_year, Study)

# Long-form provenance view makes every integrated descriptive value traceable.
descriptor_columns = grep("^(Current|Claude|Gemini)_", names(integrated_study_descriptives), value = TRUE)
source_value_rows = list()
for (i in seq_len(nrow(integrated_study_descriptives))) {
  for (column in descriptor_columns) {
    value = as.character(integrated_study_descriptives[[column]][i])
    if (!length(value) || is.na(value) || !nzchar(trimws(value))) next
    source = if (startsWith(column, "Current_")) {
      "Current maindata"
    } else if (startsWith(column, "Claude_")) {
      "Claude"
    } else {
      "Gemini"
    }
    source_table = if (source == "Current maindata") {
      "maindata.csv"
    } else if (source == "Claude") {
      if (grepl("rescue|complication|mortality|fistula|design_description", column)) {
        "7e_study_level_modifiers.csv"
      } else {
        "1a_study_overview.csv"
      }
    } else {
      if (grepl("metric|outcomes|datasets|domains|protocol_categories|data_types", column)) {
        "Step2_All_Study_Level_Metrics.csv"
      } else {
        "Step1_Study_Paper_Inventory.csv"
      }
    }
    source_value_rows[[length(source_value_rows) + 1L]] = data.frame(
      Study = integrated_study_descriptives$Study[i],
      Source_analysis = source,
      Source_table = source_table,
      Characteristic = column,
      Value = value,
      stringsAsFactors = FALSE
    )
  }
}
study_descriptive_source_values = if (length(source_value_rows)) {
  do.call(rbind, source_value_rows)
} else {
  data.frame()
}
save_tab(study_descriptive_source_values, "09_study_descriptive_source_values", "009_Previous AI Analyses")

# Descriptive information absent from every provided source remains explicitly missing.
descriptive_data_availability = data.frame(
  Characteristic = c(
    "Study design", "Study-specific cohort labels", "Stent type / platform",
    "Rescue EUS-CDS proportion", "Complication follow-up window",
    "Mortality follow-up window", "Fistula grading availability",
    "Country / geographic region", "Recruitment period", "Mean/median age",
    "Sex distribution", "BMI / ASA / comorbidity profile", "Neoadjuvant treatment",
    "Overall follow-up duration"
  ),
  Current_extraction = c(
    "Inferred from study identity", "Captured in Dataset", "Not captured",
    "Not captured", "Partially captured in outcome comments",
    "Partially captured", "Partially captured", "Not captured", "Not captured",
    "Not captured", "Not captured", "Not captured", "Not captured", "Not captured"
  ),
  Claude = c(
    "Reported", "Reported", "Not reported in located study-level descriptive tables",
    "Reported for three comparative cohorts", "Reported for three comparative cohorts",
    "Reported for three comparative cohorts", "Reported for three comparative cohorts",
    rep("Not reported in located descriptive tables", 7)
  ),
  Gemini = c(
    "Reported", "Reported", "Reported in Step1 study inventory",
    "Not reported in located study-level descriptive tables",
    "Not reported in located study-level descriptive tables",
    "Not reported in located study-level descriptive tables",
    "Not reported in located study-level descriptive tables",
    rep("Not reported in located descriptive tables", 7)
  ),
  Interpretation = c(
    "Keep all source-specific study-design labels visible; do not infer randomisation from cohort descriptors.",
    "Keep cohort/dataset labels separate rather than summing matched, unmatched, ITT, as-treated or per-attempt populations.",
    "Gemini's stent-type field is retained verbatim and should be verified against the papers.",
    "Claude reports rescue proportions for Fritzsche, Janet and Belfil; source text is retained verbatim.",
    "Windows are study-level summaries and can differ from endpoint-specific time windows.",
    "In-hospital, 30-day and 90-day windows are not interchangeable.",
    "A grade-stated field does not establish grade B/C unless the endpoint label or extraction explicitly gives B/C.",
    "No country/region field was present in the inspected extraction or descriptive tables.",
    "No recruitment dates were present in the inspected extraction or descriptive tables.",
    "No age summaries were present in the inspected extraction or descriptive tables.",
    "No sex summaries were present in the inspected extraction or descriptive tables.",
    "No BMI/ASA/comorbidity profile was present in the inspected extraction or descriptive tables.",
    "No structured neoadjuvant-treatment distribution was present in the inspected extraction or descriptive tables.",
    "Study-level follow-up duration was not reported consistently; endpoint windows are not a substitute."
  ),
  stringsAsFactors = FALSE
)
save_tab(descriptive_data_availability, "11_integrated_descriptive_data_availability", "002_Study Level Output")

# ---- 19 | Standardise legacy pooled estimates for side-by-side comparison -
parse_ci_bounds = function(x) {
  z = as.character(x)
  hit = regmatches(z, regexec("\\[\\s*(-?[0-9]+(?:\\.[0-9]+)?(?:[eE][+-]?[0-9]+)?)\\s*,\\s*(-?[0-9]+(?:\\.[0-9]+)?(?:[eE][+-]?[0-9]+)?)\\s*\\]", z, perl = TRUE))
  lo = vapply(hit, function(a) if (length(a) >= 3L) as.numeric(a[2]) else NA_real_, numeric(1))
  hi = vapply(hit, function(a) if (length(a) >= 3L) as.numeric(a[3]) else NA_real_, numeric(1))
  data.frame(CI95_low = lo, CI95_high = hi, stringsAsFactors = FALSE)
}
canonical_legacy_outcome = function(x) {
  z = tolower(clean_text(x))
  z = sub("^harmonized:[[:space:]]*", "", z)
  if (grepl("cr[- ]?popf|clinically significant popf|clinically relevant popf|postoperative pancreatic fistula.*grade b/c|postoperative pancreatic fistula grade b/c", z)) {
    return("Clinically significant POPF (ISGPS/ISGPF grade B/C)")
  }
  if (grepl("clavien[- ]?dindo.*iii|major morbidity|major postoperative complication", z)) {
    return("Major morbidity (Clavien-Dindo >= IIIa)")
  }
  if (grepl("perioperative mortality|postoperative mortality|postoperative death|perioperative death", z)) {
    return("Postoperative mortality")
  }
  if (grepl("operative time", z)) return("Operative time (min)")
  if (grepl("blood loss", z)) return("Blood loss (mL)")
  if (grepl("recurrent biliary obstruction|stent dysfunction", z)) {
    return("Recurrent biliary obstruction / stent dysfunction")
  }
  if (grepl("overall postoperative complications|overall surgical complications|any postoperative complication", z)) {
    return("Any postoperative complication")
  }
  if (grepl("intra-abdominal infection|intra abdominal infection|collection", z)) {
    return("Intra-abdominal infection or collection")
  }
  if (grepl("r0 resection", z)) return("R0 resection")
  if (grepl("technical success", z)) return("Technical success")
  if (grepl("clinical success", z)) return("Clinical success")
  if (grepl("preoperative.*drainage-related|drainage-related adverse events", z)) {
    return("Preoperative drainage-related adverse events")
  }
  if (grepl("post-drainage pancreatitis", z)) return("Post-drainage pancreatitis")
  if (grepl("post-pancreatectomy haemorrhage|postpancreatectomy haemorrhage", z)) {
    return("Post-pancreatectomy haemorrhage")
  }
  if (grepl("bile leak", z)) return("Bile leak")
  if (grepl("chyle leak", z)) return("Chyle leak")
  if (grepl("delayed gastric emptying", z)) return("Delayed gastric emptying")
  if (grepl("reoperation|revision surgery", z)) return("Reoperation / revision surgery")
  if (grepl("postoperative.*length of stay|postoperative los", z)) {
    return("Postoperative length of stay (days)")
  }
  if (grepl("days from drainage to surgery|time to surgery", z)) {
    return("Days from drainage to surgery")
  }
  if (grepl("cholangitis", z)) return("Cholangitis before surgery")
  if (grepl("readmission", z)) return("Readmission")
  if (grepl("pancreatic fistula", z)) return("Pancreatic fistula (grade not stated)")
  clean_text(x)
}
legacy_definition_scope = function(x) {
  z = tolower(clean_text(x))
  if (grepl("cr[- ]?popf|pancreatic fistula.*grade b/c", z)) return("Explicit grade B/C")
  if (grepl("pancreatic fistula", z)) return("Grade not stated")
  if (grepl("clavien[- ]?dindo.*iii|major morbidity|major postoperative complication", z)) {
    return("Clavien-Dindo III+ threshold reported in legacy label; verify source record")
  }
  if (grepl("postoperative mortality|perioperative mortality|postoperative death", z)) {
    return("Mortality follow-up window not safely inferred from legacy summary label")
  }
  if (grepl("b/c|grade b/c", z)) return("Explicit grade B/C")
  if (grepl("postoperative los|length of stay", z)) return("LOS endpoint; confirm identical postoperative measurement window")
  "Definition retained as labelled in legacy result"
}
standardize_legacy_result = function(source_table, source_name, x) {
  if (!nrow(x)) return(data.frame())
  table_base = basename(source_table)
  is_claude = identical(source_name, "Claude")
  if (is_claude) {
    outcome = if ("outcome" %in% names(x)) x$outcome else x$Outcome
    measure = x$measure
    est = suppressWarnings(as.numeric(x$estimate))
    ci = parse_ci_bounds(x$modHK_CI)
    lo = ci$CI95_low; hi = ci$CI95_high
    k = suppressWarnings(as.integer(x$k))
    study_index = which(
      legacy_table_sheet_map$Source_analysis == "Claude" &
        basename(legacy_csv_paths) == "2a_individual_effect_sizes.csv"
    )
    studies = rep("", nrow(x))
    if (length(study_index)) {
      individual = LEGACY_TABLES[[legacy_sheet_names[study_index[1]]]]
      if (all(c("Study", "outcome", "Role", "measure") %in% names(individual))) {
        individual_outcomes = vapply(
          as.character(individual$outcome), canonical_legacy_outcome, character(1)
        )
        studies = vapply(seq_len(nrow(x)), function(i) {
          keep = toupper(as.character(individual$Role)) == "POOL" &
            individual_outcomes == canonical_legacy_outcome(as.character(outcome[i])) &
            toupper(as.character(individual$measure)) == toupper(as.character(measure[i]))
          paste(sort(unique(individual$Study[keep])), collapse = "; ")
        }, character(1))
      }
    }
    n_e = suppressWarnings(as.numeric(x$n_EUS_CDS))
    n_c = suppressWarnings(as.numeric(x$n_ERCP))
    events_e = suppressWarnings(as.numeric(x$events_EUS_CDS))
    events_c = suppressWarnings(as.numeric(x$events_ERCP))
    protocol = if ("category" %in% names(x)) as.character(x$category) else rep("", nrow(x))
    ci_method = rep("Claude legacy modified Hartung-Knapp CI (source table)", nrow(x))
    population_scope = rep("Claude legacy primary analysis; see archived methods and source table", nrow(x))
  } else {
    outcome = x$Outcome
    measure = x$Measure
    est = suppressWarnings(as.numeric(x$REML_Estimate))
    if (all(c("Mod_HKSJ_95CI_Low", "Mod_HKSJ_95CI_High") %in% names(x))) {
      lo = suppressWarnings(as.numeric(x$Mod_HKSJ_95CI_Low))
      hi = suppressWarnings(as.numeric(x$Mod_HKSJ_95CI_High))
      ci_method = rep("Gemini legacy modified Hartung-Knapp CI", nrow(x))
    } else {
      lo = suppressWarnings(as.numeric(x$HKSJ_95CI_Low))
      hi = suppressWarnings(as.numeric(x$HKSJ_95CI_High))
      ci_method = rep("Gemini legacy Hartung-Knapp CI", nrow(x))
    }
    k = suppressWarnings(as.integer(x$k_Studies))
    studies = if ("Studies" %in% names(x)) as.character(x$Studies) else rep("", nrow(x))
    parse_arm = function(z, which = c("n", "events")) {
      which = match.arg(which)
      z = as.character(z)
      if (which == "events") {
        hit = regmatches(z, regexec("^\\s*([0-9,]+)\\s*/", z, perl = TRUE))
      } else {
        hit = regmatches(z, regexec("/\\s*([0-9,]+)", z, perl = TRUE))
      }
      vapply(hit, function(a) if (length(a) >= 2L) as.numeric(gsub(",", "", a[2])) else NA_real_, numeric(1))
    }
    n_e = parse_arm(x$EUS_CDS_Pooled, "n")
    n_c = parse_arm(x$ERCP_Pooled, "n")
    events_e = parse_arm(x$EUS_CDS_Pooled, "events")
    events_c = parse_arm(x$ERCP_Pooled, "events")
    protocol = if ("Protocol_Category" %in% names(x)) as.character(x$Protocol_Category) else rep("", nrow(x))
    clinical_group = if ("Clinical_Group" %in% names(x)) as.character(x$Clinical_Group) else rep("", nrow(x))
    ci_method[grepl("Harmonized_Combined", table_base, fixed = TRUE)] =
      "Gemini legacy modified Hartung-Knapp CI; combined PD/indirect cohort analysis"
    population_scope = ifelse(
      grepl("Harmonized_Combined", table_base, fixed = TRUE) |
        grepl("Indirect RCT|Combined PD Cohorts", clinical_group, ignore.case = TRUE),
      "Mixed or indirect cohort pool; separate from primary resected-PD population",
      "Gemini legacy primary resected-PD table; validate against record-level extraction"
    )
  }
  if (is_claude) clinical_group = rep("", nrow(x))

  # Canonicalise each legacy endpoint once, then reuse it in the report fields
  # and comparability notes below.
  legacy_outcome = as.character(outcome)
  harmonized_outcome = vapply(legacy_outcome, canonical_legacy_outcome, character(1))
  definition_scope = vapply(legacy_outcome, legacy_definition_scope, character(1))
  is_popf = grepl("POPF|pancreatic fistula", harmonized_outcome, ignore.case = TRUE)
  grade_not_stated = grepl("grade not stated", definition_scope, ignore.case = TRUE)

  data.frame(
    Source_analysis = source_name,
    Source_table = table_base,
    Legacy_outcome = legacy_outcome,
    Harmonized_outcome = harmonized_outcome,
    Definition_scope = definition_scope,
    Protocol_category = as.character(protocol),
    Clinical_group = as.character(clinical_group),
    Effect_measure = toupper(as.character(measure)),
    k_studies = k,
    Studies = as.character(studies),
    n_EUS_CDS = n_e, events_EUS_CDS = events_e,
    n_ERCP = n_c, events_ERCP = events_c,
    Effect_estimate = est, CI95_low = lo, CI95_high = hi,
    CI_method = ci_method,
    Population_scope = population_scope,
    Reanalysis_note = dplyr::case_when(
      is_popf & source_name == "Gemini" & table_base == "Step4_Primary_Pooled_MetaAnalysis_21_Outcomes.csv" &
        k >= 3L ~ paste(
          "Not comparable with the current confirmed grade B/C pool: the Gemini k=3 contributor list includes Janet 2023",
          "grade-unspecified pancreatic fistula. Current primary pool uses only the two explicit ISGPS/ISGPF grade B/C records."
        ),
      is_popf & grade_not_stated ~
          "Not compatible with explicit grade B/C CR-POPF pool.",
      grepl("Harmonized_Combined", table_base, fixed = TRUE) |
        grepl("Indirect RCT|Combined PD Cohorts", population_scope, ignore.case = TRUE) ~
          "Do not add this legacy pooled estimate to current PD-only pools; it uses a different/mixed population.",
      TRUE ~
        "Legacy aggregate estimate retained for side-by-side audit only; current pooling is recalculated from source-level records."
    ),
    stringsAsFactors = FALSE
  )
}
legacy_result_parts = list()
for (i in seq_along(legacy_csv_paths)) {
  base = basename(legacy_csv_paths[i])
  source_name = legacy_table_sheet_map$Source_analysis[i]
  selected = (
    source_name == "Claude" && base == "4a_pooled_results_primary.csv"
  ) || (
    source_name == "Gemini" && base %in% c(
      "Step4_Primary_Pooled_MetaAnalysis_21_Outcomes.csv",
      "Step4_Harmonized_Combined_Outcomes.csv"
    )
  )
  if (selected) {
    legacy_result_parts[[length(legacy_result_parts) + 1L]] =
      standardize_legacy_result(
        legacy_csv_paths[i], source_name, LEGACY_TABLES[[legacy_sheet_names[i]]]
      )
  }
}
legacy_results_standardized = if (length(legacy_result_parts)) {
  do.call(rbind, legacy_result_parts)
} else {
  data.frame()
}
if (!nrow(legacy_results_standardized)) stop("No Claude/Gemini legacy pooled result tables were standardized.")
save_tab(legacy_results_standardized, "03_legacy_results_standardized", "009_Previous AI Analyses")

# Unified reporting schema for current recalculated models and Claude/Gemini
# aggregate summaries. Legacy pooled estimates are comparison-only and are
# never added back into the source-level meta-analysis.
current_studies_by_model = if (nrow(model_results_df)) {
  vapply(seq_len(nrow(model_results_df)), function(i) {
    expected_role = if (grepl("SENS", model_results_df$Analysis_set[i], fixed = TRUE)) "SENS" else "POOL"
    z = study_results_df[
      study_results_df$Outcome == model_results_df$Outcome[i] &
        study_results_df$Definition_signature == model_results_df$Definition_signature[i] &
        study_results_df$Study_design == model_results_df$Study_design[i] &
        study_results_df$Protocol_category == model_results_df$Protocol_category[i] &
        toupper(study_results_df$Role) == expected_role,
      , drop = FALSE
    ]
    paste(sort(unique(z$Study)), collapse = "; ")
  }, character(1))
} else {
  character()
}
current_standardized_results = if (nrow(model_results_df)) {
  data.frame(
    Source_analysis = "Current V1.3.0",
    Source_table = "Recalculated from maindata.csv",
    Analysis_set = model_results_df$Analysis_set,
    Outcome = model_results_df$Outcome,
    Definition_scope = model_results_df$Definition_label,
    Protocol_category = model_results_df$Protocol_category,
    Clinical_group = "",
    Effect_measure = model_results_df$Effect_measure,
    k_studies = model_results_df$k_studies,
    Studies = current_studies_by_model,
    n_EUS_CDS = model_results_df$n_EUS_CDS,
    events_EUS_CDS = model_results_df$events_EUS_CDS,
    n_ERCP = model_results_df$n_ERCP,
    events_ERCP = model_results_df$events_ERCP,
    Effect_estimate = model_results_df$Random_effect_estimate,
    CI95_low = model_results_df$CI95_low,
    CI95_high = model_results_df$CI95_high,
    CI_method = model_results_df$Method,
    Population_scope = model_results_df$Study_design,
    Reanalysis_note = "Recalculated from independent source-level extraction records under current protocol; historical aggregate estimates excluded from model fitting.",
    stringsAsFactors = FALSE
  )
} else {
  data.frame()
}
legacy_standardized_results = data.frame(
  Source_analysis = legacy_results_standardized$Source_analysis,
  Source_table = legacy_results_standardized$Source_table,
  Analysis_set = "Legacy pooled result",
  Outcome = legacy_results_standardized$Harmonized_outcome,
  Definition_scope = legacy_results_standardized$Definition_scope,
  Protocol_category = legacy_results_standardized$Protocol_category,
  Clinical_group = legacy_results_standardized$Clinical_group,
  Effect_measure = legacy_results_standardized$Effect_measure,
  k_studies = legacy_results_standardized$k_studies,
  Studies = legacy_results_standardized$Studies,
  n_EUS_CDS = legacy_results_standardized$n_EUS_CDS,
  events_EUS_CDS = legacy_results_standardized$events_EUS_CDS,
  n_ERCP = legacy_results_standardized$n_ERCP,
  events_ERCP = legacy_results_standardized$events_ERCP,
  Effect_estimate = legacy_results_standardized$Effect_estimate,
  CI95_low = legacy_results_standardized$CI95_low,
  CI95_high = legacy_results_standardized$CI95_high,
  CI_method = legacy_results_standardized$CI_method,
  Population_scope = legacy_results_standardized$Population_scope,
  Reanalysis_note = legacy_results_standardized$Reanalysis_note,
  stringsAsFactors = FALSE
)
current_legacy_comparison = dplyr::bind_rows(
  current_standardized_results, legacy_standardized_results
) %>%
  dplyr::arrange(Outcome, Effect_measure, Source_analysis, Analysis_set)
save_tab(current_legacy_comparison, "04_current_vs_legacy_standardized", "009_Previous AI Analyses")

run_summary = data.frame(
  Metric = c(
    "Input rows", "Studies", "Outcome labels after conservative harmonisation",
    "Valid binary rows", "Valid continuous rows", "Valid time-to-event rows",
    "POOL protocol-eligible rows", "SENS protocol-eligible rows",
    "Primary pooled models", "Exploratory pooled models", "Broad reported POPF sensitivity models", "Metafor cross-checks",
    "Figure files (individual + composite)", "Domain composite figure files", "Claude/Gemini legacy files archived", "Claude/Gemini CSV tables imported", "Studies with integrated current/Claude/Gemini descriptives", "Standardized current and legacy effect rows", "Excluded mortality rows"
  ),
  Value = c(
    nrow(dat), dplyr::n_distinct(dat$Study), dplyr::n_distinct(dat$Outcome),
    sum(dat$Binary_informative), sum(dat$Continuous_valid), sum(dat$HR_valid),
    nrow(pool_data), nrow(sens_data), nrow(primary_summary),
    sum(model_results_df$Analysis_set == "EXPLORATORY_POOL"),
    sum(model_results_df$Analysis_set == "BROAD_POPF"), nrow(crosscheck_df),
    length(plot_index), domain_plot_count, sum(legacy_inventory$Files_archived_including_script), length(legacy_csv_paths), nrow(integrated_study_descriptives), nrow(current_legacy_comparison), sum(mortality_rows & !dat$Mortality_window_eligible)
  ),
  stringsAsFactors = FALSE
)
save_tab(run_summary, "13_run_summary", "006_Summary")
if (length(plot_index)) save_tab(do.call(rbind, plot_index), "14_figure_index", "006_Summary")


# ---- 20 | Assemble the final master workbook -------------------------------
section("STEP 9  Assemble the master workbook and finish")

wb = openxlsx::createWorkbook()
header_style = openxlsx::createStyle(
  textDecoration = "bold", fgFill = "#D9E1F2", border = "bottom",
  fontName = "Arial", fontSize = 10
)
for (nm in names(TABLES)) {
  openxlsx::addWorksheet(wb, nm)
  openxlsx::writeData(wb, nm, TABLES[[nm]], headerStyle = header_style)
  if (ncol(TABLES[[nm]]) > 0) {
    openxlsx::setColWidths(wb, nm, cols = seq_len(ncol(TABLES[[nm]])), widths = "auto")
  }
  openxlsx::freezePane(wb, nm, firstRow = TRUE)
}
for (nm in names(LEGACY_TABLES)) {
  legacy_data = LEGACY_TABLES[[nm]]
  openxlsx::addWorksheet(wb, nm)
  openxlsx::writeData(wb, nm, legacy_data, headerStyle = header_style)
  if (ncol(legacy_data) > 0) {
    openxlsx::setColWidths(wb, nm, cols = seq_len(ncol(legacy_data)), widths = "auto")
  }
  openxlsx::freezePane(wb, nm, firstRow = TRUE)
}
openxlsx::saveWorkbook(wb, file.path(output_path, "all_tables.xlsx"), overwrite = TRUE)

cat(
  "\nAnalysis complete: ", normalizePath(output_path, winslash = "/", mustWork = FALSE),
  "\nPrimary pooled models: ", nrow(primary_summary),
  "\nFigures indexed: ", length(plot_index),
  "\n", sep = ""
)
