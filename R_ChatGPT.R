# =============================================================================
# maindata.csv | Protocol-led descriptive and meta-analysis workflow
#
# R packages:
#   meta     : metabin(), metacont(), forest(); study weights from documented w.random
#   metafor  : escalc(), rma.uni() independent random-effects cross-check
#
# Run from RStudio with maindata.csv in the same R Project folder.
# Outputs: ./maindata_protocol_meta_outputs/
#
# IMPORTANT:
# - This file is an evidence-extraction table, NOT individual-patient data.
# - Role codes (POOL/SENS/SINGLE/DESC/INDIRECT/NODATA) are kept distinct.
# - Protocol categories (Main/Additional/Exploratory) are separated in all models.
#   Domain is retained in tables/plots and audited, but not used as a hard split
#   because one source describes CR-POPF as co-primary while domain labels differ.
# - The extraction comments refer to a protocol minimum of 5 participants per
#   arm. MIN_ARM_N=5 is implemented below. The full protocol document was not
#   included with the CSV, so confirm this against the final approved protocol.
# - No missing value is imputed and no NR/NA/text value is changed to zero.
# - Median/IQR values are converted only when explicitly coded median_iqr.
# - Median/range records are retained as descriptive evidence, not converted.
# - Pooled models require >=2 distinct studies and no duplicate study within the
#   same exact outcome/protocol-category/data-type analysis group. Candidate groups
#   and pooling decisions are written to 01_data_audit/analysis_model_plan.csv.
# - POOL, SENS, no-derived, and strict-sensitivity pooled results are exported to
#   separate files; primary POOL results are never mixed with sensitivity results.
#   Domain is reviewed rather than used as a hard split because one outcome is
#   labelled primary in some studies and secondary in another despite a co-primary note.
# - A curated POOL estimate can still be derived or caveated: it remains in the
#   main POOL analysis but is flagged; separate strict sensitivity analyses omit
#   derived/caveated rows.
#
# Official documentation (reviewed 19 Nov 2026; consult for version-specific changes):
# meta 9.0-0 (2026-11-13) overview/manual: https://cran.r-project.org/web/packages/meta/refman/meta.html
# metabin: https://cran.r-project.org/web/packages/meta/refman/meta.html#metabin
# metacont: https://cran.r-project.org/web/packages/meta/refman/meta.html#metacont
# forest.meta: https://cran.r-project.org/web/packages/meta/refman/meta.html#forest.meta
# weights.meta: https://cran.r-project.org/web/packages/meta/refman/meta.html#weights.meta
# meta workflow vignette: https://cran.r-project.org/web/packages/meta/vignettes/meta-workflow.pdf
# metafor 5.3-3 (2026-11-05) overview/manual: https://cran.r-project.org/web/packages/metafor/refman/metafor.html
# escalc: https://wviechtb.github.io/metafor/reference/escalc.html
# rma.uni: https://wviechtb.github.io/metafor/reference/rma.uni.html
# Recommended practice: https://wviechtb.github.io/metafor/reference/misc-recs.html
#
# In R, inspect installed-version help with:
# ?meta::metabin ; ?meta::metacont ; ?meta::forest.meta ; ?meta::weights.meta
# ?metafor::escalc ; ?metafor::rma.uni
# =============================================================================

options(stringsAsFactors = FALSE, scipen = 999, width = 120)
1
# ---- 0. User-editable settings -----------------------------------------------
AUTO_INSTALL_PACKAGES <- TRUE
MIN_ARM_N <- 5L
ARM_EXPERIMENTAL <- "EUS-CD"
ARM_CONTROL <- "ERCP"

# Direction refers to the intervention effect relative to control.
# For RR and HR: <1 means fewer events / lower hazard in the experimental arm.
# For MD: <0 means a lower mean in the experimental arm.
# Default binary outcomes are treated as adverse events (lower is preferred),
# except for the explicitly defined success/resection outcomes below.
OUTCOME_DIRECTION <- c(
  "R0 resection" = "higher",
  "Technical success" = "higher",
  "Clinical success" = "higher",
  "Overall survival (PDAC, PSM)" = "lower"
)
LOWER_IS_PREFERRED <- c(
  "Operative time (min)", "Blood loss (mL)",
  "Days from drainage to surgery (no neoadjuvant)",
  "Days from drainage to surgery (all patients)",
  "Days from drainage to surgery",
  "Postoperative length of stay (days)"
)
REQUIRED_PACKAGES <- c("meta", "metafor")
# Current documentation reviewed against meta 9.0-0 (R >= 4.1.0) and
# metafor 5.3-3. The script records installed versions and uses documented
# arguments that are also available in recent earlier meta releases.

# ---- 1. Locate input and create output directories ---------------------------
find_input_file <- function() {
  candidates <- file.path(getwd(), "maindata.csv")
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg)) {
    script_path <- sub("^--file=", "", file_arg[1])
    candidates <- c(candidates, file.path(dirname(normalizePath(
      script_path, winslash = "/", mustWork = FALSE)), "maindata.csv"))
  }
  candidates <- unique(candidates)
  found <- candidates[file.exists(candidates)]
  if (!length(found)) {
    stop("Cannot find maindata.csv. Set the R working directory to the project folder or put this script beside maindata.csv. Current directory: ", getwd(), call. = FALSE)
  }
  normalizePath(found[1], winslash = "/", mustWork = TRUE)
}

input_file <- find_input_file()
project_dir <- dirname(input_file)
output_dir <- file.path(project_dir, "maindata_protocol_meta_outputs")
output_folders <- c(
  "00_documentation", "01_data_audit", "02_descriptive_graphs",
  "03_primary_POOL", "04_recorded_SENS", "05_strict_sensitivity",
  "06_single_DESC", "07_indirect_evidence", "08_plot_input_data",
  "09_metafor_crosschecks"
)
for (d in output_folders) {
  dir.create(file.path(output_dir, d), recursive = TRUE, showWarnings = FALSE)
}

# ---- 2. Install and load meta-analysis packages ------------------------------
if (getRversion() < "4.1.0") {
  stop("This workflow was reviewed against meta 9.0-0, which requires R >= 4.1.0. Please update R and rerun.", call. = FALSE)
}
missing_pkgs <- REQUIRED_PACKAGES[!vapply(REQUIRED_PACKAGES, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs)) {
  if (!AUTO_INSTALL_PACKAGES) {
    stop("Missing package(s): ", paste(missing_pkgs, collapse = ", "),
         ". Run install.packages(c('meta','metafor')) and rerun.", call. = FALSE)
  }
  message("Installing: ", paste(missing_pkgs, collapse = ", "))
  tryCatch(
    utils::install.packages(missing_pkgs, repos = "https://cloud.r-project.org"),
    error = function(e) stop("Package installation failed. Run install.packages(c('meta','metafor')) in R and rerun. Original error: ", conditionMessage(e), call. = FALSE)
  )
}
if (!all(vapply(REQUIRED_PACKAGES, requireNamespace, logical(1), quietly = TRUE))) {
  stop("Both meta and metafor must be installed before analysis can proceed.", call. = FALSE)
}

# ---- 3. Read source as character; preserve source values ---------------------
message("Reading: ", input_file)
dat <- utils::read.csv(
  input_file, header = TRUE, stringsAsFactors = FALSE, check.names = FALSE,
  colClasses = "character", na.strings = NULL, strip.white = TRUE,
  fileEncoding = "UTF-8", comment.char = ""
)
if (!nrow(dat)) stop("maindata.csv contains no rows.", call. = FALSE)
for (nm in names(dat)) {
  dat[[nm]] <- trimws(dat[[nm]])
  dat[[nm]][is.na(dat[[nm]])] <- ""
}

expected_columns <- c(
  "ES_number", "Study", "Outcome", "Protocol_category", "Domain", "Classification",
  "Grades_counted (ISGPS A=0,B=1,C=2; Clavien-Dindo I-V=1-5)", "Data_type", "Dataset",
  "Statistic", "Exp_value", "Exp_disp", "Exp_n", "Ctrl_value", "Ctrl_disp", "Ctrl_n",
  "Role", "Derived", "Source_URL", "Source_location", "Verbatim_snippet", "Comments",
  "Effect_measure", "Effect_estimate", "CI95_low", "CI95_high", "Conversion",
  "Exp_analysis_value", "Exp_analysis_SD", "Ctrl_analysis_value", "Ctrl_analysis_SD"
)
missing_columns <- setdiff(expected_columns, names(dat))
if (length(missing_columns)) {
  stop("Required column(s) missing: ", paste(missing_columns, collapse = ", "), call. = FALSE)
}
# Ignore unexpected columns only for analysis; preserve them in source exports.

# ---- 4. Parsing helpers; never overwrite original source columns ------------
numeric_fields <- c(
  "ES_number", "Exp_value", "Exp_n", "Ctrl_value", "Ctrl_n", "Effect_estimate",
  "CI95_low", "CI95_high", "Exp_analysis_value", "Exp_analysis_SD",
  "Ctrl_analysis_value", "Ctrl_analysis_SD"
)
parse_num <- function(x) {
  z <- trimws(as.character(x))
  z[z == "" | toupper(z) %in% c("NR", "NA", "N/A", "NOT REPORTED", "NOT AVAILABLE", "NOT APPLICABLE")] <- NA_character_
  z <- gsub(",", "", z, fixed = TRUE)
  suppressWarnings(as.numeric(z))
}
parse_status <- function(x, numeric_expected = FALSE) {
  z <- trimws(as.character(x))
  uz <- toupper(z)
  ifelse(z == "", "blank",
         ifelse(uz %in% c("NR", "NOT REPORTED", "NOT AVAILABLE"), "NR / not reported",
                ifelse(uz %in% c("NA", "N/A", "NOT APPLICABLE"), "NA / not applicable",
                       ifelse(numeric_expected & is.na(parse_num(z)), "non-numeric token",
                              ifelse(numeric_expected, "numeric", "observed text")
                       )
                )
         )
  )
}
for (nm in numeric_fields) dat[[paste0(nm, "_num")]] <- parse_num(dat[[nm]])

extract_year <- function(x) {
  m <- regexpr("(19|20)[0-9]{2}", as.character(x), perl = TRUE)
  out <- rep(NA_integer_, length(x))
  ok <- m > 0
  out[ok] <- as.integer(regmatches(as.character(x), m)[ok])
  out
}
dat$Study_year <- extract_year(dat$Study)
dat$Study_plot <- dat$Study

# Parse only explicit median-IQR strings. Do not parse median-range/CI/HR text as IQR.
parse_pair <- function(x) {
  z <- trimws(as.character(x))
  if (is.na(z) || z == "") return(c(NA_real_, NA_real_))
  pat <- "^\\s*(-?[0-9]+(?:\\.[0-9]+)?)\\s*[-–—−]\\s*(-?[0-9]+(?:\\.[0-9]+)?)\\s*$"
  hit <- regmatches(z, regexec(pat, z, perl = TRUE))[[1]]
  if (length(hit) == 3) return(c(as.numeric(hit[2]), as.numeric(hit[3])))
  c(NA_real_, NA_real_)
}
q1e <- q3e <- q1c <- q3c <- rep(NA_real_, nrow(dat))
for (i in seq_len(nrow(dat))) {
  if (identical(dat$Statistic[i], "median_iqr")) {
    pe <- parse_pair(dat$Exp_disp[i]); pc <- parse_pair(dat$Ctrl_disp[i])
    q1e[i] <- pe[1]; q3e[i] <- pe[2]
    q1c[i] <- pc[1]; q3c[i] <- pc[2]
  }
}
dat$Exp_q1_num <- q1e; dat$Exp_q3_num <- q3e
dat$Ctrl_q1_num <- q1c; dat$Ctrl_q3_num <- q3c

slug <- function(x) {
  z <- tolower(as.character(x))
  z <- gsub("[^a-z0-9]+", "_", z)
  z <- gsub("^_+|_+$", "", z)
  ifelse(is.na(z) | z == "", "unknown", z)
}
write_csv <- function(x, folder, filename) {
  utils::write.csv(x, file.path(output_dir, folder, filename), row.names = FALSE, na = "", fileEncoding = "UTF-8")
}
clean_cat <- function(x) {
  z <- as.character(x)
  z[is.na(z) | trimws(z) == ""] <- "(blank)"
  z
}

# ---- 5. Full column dictionary ------------------------------------------------
column_meanings <- c(
  ES_number = "Unique extraction-record identifier. Identifies an extracted study-outcome-analysis row; it is not a patient ID.",
  Study = "Study citation/author-year label. Used to identify independent studies and order records chronologically when a year is present.",
  Outcome = "Exact outcome/endpoint label used in the extraction. Labels are not harmonised automatically; differently worded endpoints remain separate.",
  Protocol_category = "Protocol category assigned by the extractor: Main, Additional categories, or Exploratory (not in amended list). Used to separate planned and exploratory outcomes.",
  Domain = "Evidence/protocol domain assigned in the extraction (primary, secondary, indirect, not in protocol, other). Kept distinct from Protocol_category.",
  Classification = "Outcome grading/definition or assessment framework, such as ISGPS, ISGLS, Clavien-Dindo, or an assessment window.",
  `Grades_counted (ISGPS A=0,B=1,C=2; Clavien-Dindo I-V=1-5)` = "The exact grades included in the extracted endpoint, using the coding convention stated in the column heading. 'Not stated' is not assumed to mean a particular grade.",
  Data_type = "Outcome data form: binary, continuous, time-to-event, or NA. NA is not recoded to zero or treated as a numeric outcome.",
  Dataset = "Population/analysis set (e.g. matched, unmatched, ITT, as-treated, PD-only, per attempt). Important for checking overlapping or non-comparable cohorts.",
  Statistic = "Source statistic type (events, mean_sd, mean_ci, median_iqr, median_range, HR, NR). Determines which model/conversion is valid.",
  Exp_value = "Experimental-arm source value: binary event count, continuous mean/median, or time-to-event estimate when applicable.",
  Exp_disp = "Experimental-arm dispersion/interval as extracted. Meaning depends on Statistic: IQR, range, CI, or other text; not generically an SD.",
  Exp_n = "Experimental-arm denominator/sample size. NR, NA and text are retained as missing with status flags; assumed/derived n is flagged in Derived/Comments.",
  Ctrl_value = "Control-arm source value, analogous to Exp_value.",
  Ctrl_disp = "Control-arm dispersion/interval, analogous to Exp_disp.",
  Ctrl_n = "Control-arm denominator/sample size, analogous to Exp_n.",
  Role = "Synthesis role: POOL (curated primary analysis), SENS (recorded sensitivity analysis), SINGLE/DESC (individual/descriptive evidence), INDIRECT (indirect evidence), NODATA (not reported). Roles are never merged by default.",
  Derived = "Whether a value was derived/transformed (e.g. denominators, events, sample size, unit conversion, inversion). Used for audit and strict sensitivity analyses.",
  Source_URL = "Source URL or provenance description identifying the article/full-text source. Some rows may contain provenance text rather than a clickable URL.",
  Source_location = "Location within the source, such as article table, results section, figure, or supplement.",
  Verbatim_snippet = "Short source excerpt or original numeric/source wording retained for traceability.",
  Comments = "Extraction caveats, assumptions, discrepancies, outcome-definition issues, limitations, and reviewer notes.",
  Effect_measure = "Effect measure recorded in the extraction (RR, MD, or blank). It does not by itself indicate whether an estimate is adjusted or pooled.",
  Effect_estimate = "Effect estimate recorded by the extractor/source. Retained for comparison with recalculated study-level estimates.",
  CI95_low = "Lower 95% confidence limit for the source/extracted effect estimate.",
  CI95_high = "Upper 95% confidence limit for the source/extracted effect estimate.",
  Conversion = "Note describing any transformation or continuity correction used to construct analysis values.",
  Exp_analysis_value = "Experimental-arm value used in continuous analysis after a documented conversion/approximation, where applicable.",
  Exp_analysis_SD = "Experimental-arm standard deviation used in continuous analysis after a documented conversion/approximation.",
  Ctrl_analysis_value = "Control-arm value used in continuous analysis after a documented conversion/approximation.",
  Ctrl_analysis_SD = "Control-arm standard deviation used in continuous analysis after a documented conversion/approximation."
)
semantic_type <- c(
  ES_number = "Record identifier / integer-like label",
  Study = "Study label / citation text", Outcome = "Endpoint label / categorical text",
  Protocol_category = "Protocol stratum / categorical text", Domain = "Protocol domain / categorical text",
  Classification = "Outcome definition / categorical or free text",
  `Grades_counted (ISGPS A=0,B=1,C=2; Clavien-Dindo I-V=1-5)` = "Grade definition / categorical or free text",
  Data_type = "Outcome data type / categorical text", Dataset = "Analysis population / categorical text",
  Statistic = "Reported statistic type / categorical text", Exp_value = "Experimental-arm outcome value / numeric or source text",
  Exp_disp = "Experimental-arm dispersion / interval / source text", Exp_n = "Experimental-arm denominator / integer-like numeric or missing token",
  Ctrl_value = "Control-arm outcome value / numeric or source text", Ctrl_disp = "Control-arm dispersion / interval / source text",
  Ctrl_n = "Control-arm denominator / integer-like numeric or missing token", Role = "Synthesis role / categorical text",
  Derived = "Derivation status / categorical text", Source_URL = "Source provenance / URL or text",
  Source_location = "Source locator / free text", Verbatim_snippet = "Source excerpt / free text",
  Comments = "Extraction notes / free text", Effect_measure = "Effect measure / categorical text",
  Effect_estimate = "Source effect estimate / numeric or missing token", CI95_low = "Source 95% CI lower limit / numeric or missing token",
  CI95_high = "Source 95% CI upper limit / numeric or missing token", Conversion = "Transformation notes / free text",
  Exp_analysis_value = "Analysis mean / numeric or missing token", Exp_analysis_SD = "Analysis SD / positive numeric or missing token",
  Ctrl_analysis_value = "Analysis mean / numeric or missing token", Ctrl_analysis_SD = "Analysis SD / positive numeric or missing token"
)
dictionary <- data.frame(
  Column = expected_columns,
  Meaning = unname(column_meanings[expected_columns]),
  Expected_semantic_type = unname(semantic_type[expected_columns]),
  Source_storage_type = vapply(expected_columns, function(nm) class(dat[[nm]])[1], character(1)),
  Analysis_representation = ifelse(expected_columns %in% numeric_fields, "Original text retained; parsed numeric companion *_num created", "Retained as original text / categorical field"),
  Example_nonblank_value = vapply(expected_columns, function(nm) {
    z <- dat[[nm]][dat[[nm]] != ""]
    if (!length(z)) "" else substr(z[1], 1, 100)
  }, character(1)),
  Blank_n = vapply(expected_columns, function(nm) sum(dat[[nm]] == ""), integer(1)),
  NR_n = vapply(expected_columns, function(nm) sum(toupper(dat[[nm]]) %in% c("NR", "NOT REPORTED", "NOT AVAILABLE")), integer(1)),
  NA_token_n = vapply(expected_columns, function(nm) sum(toupper(dat[[nm]]) %in% c("NA", "N/A", "NOT APPLICABLE")), integer(1)),
  Nonblank_unique_n = vapply(expected_columns, function(nm) length(unique(dat[[nm]][dat[[nm]] != ""])), integer(1)),
  stringsAsFactors = FALSE
)
write_csv(dictionary, "00_documentation", "column_dictionary.csv")

# ---- 6. Missingness and numeric parsing audit --------------------------------
missingness <- do.call(rbind, lapply(expected_columns, function(nm) {
  numeric_expected <- nm %in% numeric_fields
  st <- parse_status(dat[[nm]], numeric_expected = numeric_expected)
  data.frame(
    Column = nm,
    Blank_n = sum(st == "blank"),
    NR_n = sum(st == "NR / not reported"),
    NA_token_n = sum(st == "NA / not applicable"),
    Non_numeric_token_n = if (numeric_expected) sum(st == "non-numeric token") else NA_integer_,
    Observed_n = sum(st %in% c("numeric", "observed text")),
    Missing_or_unparseable_n = sum(st %in% c("blank", "NR / not reported", "NA / not applicable", "non-numeric token")),
    Missing_or_unparseable_pct = round(100 * sum(st %in% c("blank", "NR / not reported", "NA / not applicable", "non-numeric token")) / nrow(dat), 1),
    stringsAsFactors = FALSE
  )
}))
missingness <- missingness[order(-missingness$Missing_or_unparseable_n, missingness$Column), ]
write_csv(missingness, "01_data_audit", "missingness_by_column.csv")

parse_audit <- do.call(rbind, lapply(numeric_fields, function(nm) {
  data.frame(
    ES_number = dat$ES_number, Study = dat$Study, Outcome = dat$Outcome, Role = dat$Role,
    Field = nm, Original_value = dat[[nm]], Parsed_numeric = dat[[paste0(nm, "_num")]],
    Parse_status = parse_status(dat[[nm]], TRUE), stringsAsFactors = FALSE
  )
}))
write_csv(parse_audit, "01_data_audit", "numeric_parse_audit.csv")

row_completeness <- data.frame(
  ES_number = dat$ES_number, Study = dat$Study, Outcome = dat$Outcome, Role = dat$Role,
  Nonblank_source_columns = rowSums(dat[, expected_columns, drop = FALSE] != ""),
  Total_source_columns = length(expected_columns),
  Completeness_pct = round(100 * rowSums(dat[, expected_columns, drop = FALSE] != "") / length(expected_columns), 1),
  stringsAsFactors = FALSE
)
write_csv(row_completeness, "01_data_audit", "record_completeness.csv")

# ---- 7. Protocol labels, derivation/caveat flags, and eligibility ------------
valid_roles <- c("POOL", "SENS", "DESC", "NODATA", "INDIRECT", "SINGLE")
valid_types <- c("binary", "continuous", "time-to-event", "NA")
dat$Unknown_role <- !dat$Role %in% valid_roles
dat$Unknown_data_type <- !dat$Data_type %in% valid_types

# Transparent conservative text flag; a row is never removed from the source file.
caution_pattern <- paste0(
  "grade not stated|may include grades|window not stated|in-hospital mortality|",
  "composite built|composite of|counted twice|double count|denominator[s]? derived|",
  "denominator[s]? not printed|n with data not printed|arm n assumed|assumed from|",
  "internally inconsistent|source inconsistency|interpretation unconfirmed|unconfirmed|",
  "not confirmed|not stated in the table|not the protocol population|not same definition"
)
dat$Comparability_caution <- grepl(caution_pattern, dat$Comments, ignore.case = TRUE, perl = TRUE)
dat$Derived_flag <- !tolower(dat$Derived) %in% c("no", "")

# Protocol threshold is identified in the extraction comments (e.g. ES 41/42).
# The full protocol file was not supplied; change MIN_ARM_N above if required.
int_ok <- function(x) !is.na(x) & abs(x - round(x)) < 1e-8
n_ok <- function(x) !is.na(x) & x >= MIN_ARM_N & int_ok(x)

binary_valid <- with(dat,
                     Data_type == "binary" & Statistic == "events" & Effect_measure %in% c("RR", "") &
                       !is.na(Exp_value_num) & !is.na(Ctrl_value_num) &
                       n_ok(Exp_n_num) & n_ok(Ctrl_n_num) &
                       int_ok(Exp_value_num) & int_ok(Ctrl_value_num) &
                       Exp_value_num >= 0 & Ctrl_value_num >= 0 &
                       Exp_value_num <= Exp_n_num & Ctrl_value_num <= Ctrl_n_num
)

continuous_valid <- rep(FALSE, nrow(dat))
for (i in seq_len(nrow(dat))) {
  if (dat$Data_type[i] != "continuous" || dat$Effect_measure[i] != "MD") next
  if (!n_ok(dat$Exp_n_num[i]) || !n_ok(dat$Ctrl_n_num[i])) next
  if (dat$Statistic[i] == "median_iqr") {
    med_ok <- !is.na(dat$Exp_value_num[i]) && !is.na(dat$Ctrl_value_num[i])
    q_ok <- !is.na(dat$Exp_q1_num[i]) && !is.na(dat$Exp_q3_num[i]) &&
      !is.na(dat$Ctrl_q1_num[i]) && !is.na(dat$Ctrl_q3_num[i])
    order_ok <- q_ok && dat$Exp_q1_num[i] <= dat$Exp_value_num[i] &&
      dat$Exp_value_num[i] <= dat$Exp_q3_num[i] &&
      dat$Ctrl_q1_num[i] <= dat$Ctrl_value_num[i] &&
      dat$Ctrl_value_num[i] <= dat$Ctrl_q3_num[i]
    continuous_valid[i] <- med_ok && q_ok && order_ok
  } else if (dat$Statistic[i] %in% c("mean_sd", "mean_ci")) {
    continuous_valid[i] <- !is.na(dat$Exp_analysis_value_num[i]) &&
      !is.na(dat$Ctrl_analysis_value_num[i]) &&
      !is.na(dat$Exp_analysis_SD_num[i]) && dat$Exp_analysis_SD_num[i] > 0 &&
      !is.na(dat$Ctrl_analysis_SD_num[i]) && dat$Ctrl_analysis_SD_num[i] > 0
  }
}
dat$Binary_valid <- binary_valid
dat$Continuous_valid <- continuous_valid
dat$Numeric_meta_eligible <- binary_valid | continuous_valid

# Per-row reasons are explanatory; valid data can still be blocked from pooling
# because of duplicate study records at the analysis-group level.
dat$Eligibility_status <- ifelse(dat$Numeric_meta_eligible, "Valid numerical input", "Not eligible for pairwise meta-analysis")
dat$Meta_exclusion_reason <- ""
for (i in seq_len(nrow(dat))) {
  if (dat$Data_type[i] == "binary" && dat$Statistic[i] == "events" && !binary_valid[i]) {
    if (is.na(dat$Exp_n_num[i]) || is.na(dat$Ctrl_n_num[i]) || is.na(dat$Exp_value_num[i]) || is.na(dat$Ctrl_value_num[i])) {
      dat$Meta_exclusion_reason[i] <- "Missing, NR, NA, or non-numeric event/denominator value."
    } else if (!n_ok(dat$Exp_n_num[i]) || !n_ok(dat$Ctrl_n_num[i])) {
      dat$Meta_exclusion_reason[i] <- paste0("Arm sample size is below the protocol threshold of ", MIN_ARM_N, " or is not an integer.")
    } else {
      dat$Meta_exclusion_reason[i] <- "Events must be integer counts between 0 and the arm denominator; effect measure must be RR or blank."
    }
  } else if (dat$Data_type[i] == "continuous" && !continuous_valid[i]) {
    if (!n_ok(dat$Exp_n_num[i]) || !n_ok(dat$Ctrl_n_num[i])) {
      dat$Meta_exclusion_reason[i] <- paste0("Arm sample size is missing, below ", MIN_ARM_N, ", or not an integer.")
    } else if (dat$Statistic[i] == "median_range") {
      dat$Meta_exclusion_reason[i] <- "Median/range cannot be safely converted to mean/SD by this script; retain as descriptive evidence."
    } else if (dat$Statistic[i] == "median_iqr") {
      dat$Meta_exclusion_reason[i] <- "Median/IQR incomplete or quartile order invalid."
    } else {
      dat$Meta_exclusion_reason[i] <- "Continuous record lacks valid analysis means and positive SDs."
    }
  } else if (dat$Data_type[i] == "time-to-event") {
    dat$Meta_exclusion_reason[i] <- "Time-to-event result is reported separately; no pairwise HR pooling from the available single record."
  } else if (dat$Data_type[i] == "NA" || dat$Statistic[i] == "NR") {
    dat$Meta_exclusion_reason[i] <- "Outcome/statistic not reported or not applicable."
  } else if (!dat$Numeric_meta_eligible[i]) {
    dat$Meta_exclusion_reason[i] <- "Not a supported binary or continuous pairwise input."
  }
}

# Direction metadata for each endpoint; binary outcomes default to lower event risk.
get_direction <- function(outcome, data_type) {
  d <- unname(OUTCOME_DIRECTION[outcome])
  if (length(d) && !is.na(d)) return(d)
  if (outcome %in% LOWER_IS_PREFERRED) return("lower")
  if (identical(data_type, "binary")) return("lower")
  "neutral"
}
dat$Outcome_direction <- vapply(seq_len(nrow(dat)), function(i) get_direction(dat$Outcome[i], dat$Data_type[i]), character(1))

direction_review <- unique(dat[, c("Outcome", "Data_type", "Outcome_direction")])
direction_review$Interpretation <- mapply(function(type, direction) {
  if (type == "binary" && direction == "higher") "RR < 1 favours ERCP; RR > 1 favours EUS-CD" else
    if (type == "binary" && direction == "lower") "RR < 1 favours EUS-CD; RR > 1 favours ERCP" else
      if (type == "continuous" && direction == "lower") "MD < 0 favours EUS-CD; MD > 0 favours ERCP" else
        if (type == "continuous" && direction == "higher") "MD < 0 favours ERCP; MD > 0 favours EUS-CD" else
          if (type == "time-to-event" && direction == "lower") "HR < 1 favours EUS-CD; HR > 1 favours ERCP" else
            "No clinical direction assigned; axis labelled lower/higher in EUS-CD"
}, direction_review$Data_type, direction_review$Outcome_direction, USE.NAMES = FALSE)
write_csv(direction_review, "00_documentation", "outcome_direction_review.csv")

row_audit <- dat[, c(
  "ES_number", "Study", "Outcome", "Protocol_category", "Domain", "Data_type", "Statistic",
  "Dataset", "Role", "Derived", "Derived_flag", "Comparability_caution",
  "Numeric_meta_eligible", "Eligibility_status", "Meta_exclusion_reason",
  "Exp_value", "Exp_n", "Ctrl_value", "Ctrl_n", "Effect_measure",
  "Effect_estimate", "CI95_low", "CI95_high", "Comments"
)]
write_csv(row_audit, "01_data_audit", "record_level_eligibility_and_caveats.csv")

# Duplicate study/outcome records: never treat multiple rows from one study as
# independent participants. Group by exact outcome + protocol category + data type.
# Domain is audited in the plot-input table but not used as a hard split.
# Domain is retained as row-level metadata, not used as a hard partition: the same
# Main protocol endpoint CR-POPF is labelled "secondary" in Fritzsche but "primary"
# in Janet/Belfil, while the source comment calls it a co-primary outcome. This
# mismatch is explicitly exposed in the domain-consistency audit and plot inputs.
analysis_key <- function(x) paste(x$Outcome, x$Protocol_category, x$Data_type, sep = " || ")
find_group_duplicates <- function(x) {
  empty_duplicate_table <- data.frame(
    ES_number = character(), Study = character(), Outcome = character(),
    Protocol_category = character(), Domain = character(), Data_type = character(),
    Role = character(), Dataset = character(), Reason = character(),
    stringsAsFactors = FALSE
  )
  if (!nrow(x)) return(empty_duplicate_table)
  key <- analysis_key(x)
  is_dup <- duplicated(paste(key, x$Study, sep = " || ")) | duplicated(paste(key, x$Study, sep = " || "), fromLast = TRUE)
  out <- x[is_dup, c("ES_number", "Study", "Outcome", "Protocol_category", "Domain", "Data_type", "Role", "Dataset"), drop = FALSE]
  if (nrow(out)) {
    out$Reason <- "More than one row for this study within the same outcome/protocol-category/data-type group."
    return(out)
  }
  empty_duplicate_table
}

# Protocol inventory gives a useful denominator of extracted evidence, including NODATA.
endpoint_inventory <- do.call(rbind, lapply(split(seq_len(nrow(dat)), analysis_key(dat)), function(ii) {
  z <- dat[ii, , drop = FALSE]
  data.frame(
    Outcome = z$Outcome[1], Protocol_category = z$Protocol_category[1],
    Domain_labels = paste(unique(z$Domain), collapse = "; "),
    n_domains = length(unique(z$Domain)), Data_type = z$Data_type[1],
    n_records = nrow(z), n_studies = length(unique(z$Study)),
    n_POOL = sum(z$Role == "POOL"), n_SENS = sum(z$Role == "SENS"),
    n_SINGLE = sum(z$Role == "SINGLE"), n_DESC = sum(z$Role == "DESC"),
    n_INDIRECT = sum(z$Role == "INDIRECT"), n_NODATA = sum(z$Role == "NODATA"),
    n_derived = sum(z$Derived_flag), n_caveat = sum(z$Comparability_caution),
    studies = paste(unique(z$Study), collapse = "; "),
    datasets = paste(unique(z$Dataset), collapse = "; "),
    stringsAsFactors = FALSE
  )
}))
endpoint_inventory <- endpoint_inventory[order(endpoint_inventory$Protocol_category, endpoint_inventory$Domain, endpoint_inventory$Outcome), ]
write_csv(endpoint_inventory, "01_data_audit", "protocol_endpoint_inventory.csv")

protocol_strata <- as.data.frame(table(
  Protocol_category = clean_cat(dat$Protocol_category),
  Domain = clean_cat(dat$Domain), Role = clean_cat(dat$Role),
  Data_type = clean_cat(dat$Data_type)
), stringsAsFactors = FALSE)
protocol_strata <- protocol_strata[protocol_strata$Freq > 0, , drop = FALSE]
write_csv(protocol_strata, "01_data_audit", "protocol_category_domain_role_datatype.csv")
write_csv(find_group_duplicates(dat[dat$Role %in% c("POOL", "SENS") & dat$Numeric_meta_eligible, , drop = FALSE]),
          "01_data_audit", "duplicate_study_outcome_records.csv")

validation <- data.frame(
  Check = c("CSV contains rows", "All 31 expected columns present", "ES_number unique and nonblank",
            "Only known role values", "Only known Data_type values", "Binary rows eligible after min-n check",
            "Continuous rows eligible after min-n check", "Rows flagged derived", "Rows with comparability cautions",
            "NODATA rows retained", "INDIRECT rows retained"),
  Status = c("PASS", if (!length(missing_columns)) "PASS" else "FAIL",
             if (all(dat$ES_number != "") && !anyDuplicated(dat$ES_number)) "PASS" else "WARNING",
             if (!any(dat$Unknown_role)) "PASS" else "WARNING",
             if (!any(dat$Unknown_data_type)) "PASS" else "WARNING",
             if (sum(dat$Binary_valid) > 0) "PASS" else "WARNING",
             if (sum(dat$Continuous_valid) > 0) "PASS" else "WARNING",
             "INFO", "INFO", "INFO", "INFO"),
  Value = c(nrow(dat), length(expected_columns), sum(dat$ES_number != ""),
            sum(dat$Unknown_role), sum(dat$Unknown_data_type), sum(dat$Binary_valid),
            sum(dat$Continuous_valid), sum(dat$Derived_flag), sum(dat$Comparability_caution),
            sum(dat$Role == "NODATA"), sum(dat$Role == "INDIRECT")),
  stringsAsFactors = FALSE
)
write_csv(validation, "01_data_audit", "data_validation_checks.csv")

# ---- 8. Descriptive graphs; each plot has a corresponding count table --------
count_table <- function(x, name) {
  tb <- sort(table(clean_cat(x)), decreasing = TRUE)
  out <- data.frame(Category = names(tb), n = as.integer(tb), stringsAsFactors = FALSE)
  names(out)[1] <- name
  out
}
plot_folder <- file.path(output_dir, "02_descriptive_graphs")
save_bar <- function(v, filename, title, top_n = Inf, xlab = "Number of extraction records") {
  tb <- sort(table(clean_cat(v)), decreasing = TRUE)
  if (is.finite(top_n) && length(tb) > top_n) tb <- c(tb[seq_len(top_n)], Other = sum(tb[-seq_len(top_n)]))
  tb <- tb[order(as.numeric(tb))]
  grDevices::png(file.path(plot_folder, filename), width = 2600, height = max(1300, 380 + 65 * length(tb)), res = 240)
  op <- graphics::par(no.readonly = TRUE)
  graphics::par(mar = c(5, 16, 4, 2))
  graphics::barplot(tb, horiz = TRUE, las = 1, xlab = xlab, main = title, cex.names = 0.85, border = NA)
  graphics::par(op); grDevices::dev.off()
}
save_stacked <- function(row_var, col_var, filename, title) {
  tb <- table(clean_cat(dat[[row_var]]), clean_cat(dat[[col_var]]))
  grDevices::png(file.path(plot_folder, filename), width = 2800, height = max(1500, 480 + 65 * nrow(tb)), res = 240)
  op <- graphics::par(no.readonly = TRUE)
  graphics::par(mar = c(5, 17, 4, 10), xpd = NA)
  graphics::barplot(t(tb), horiz = TRUE, las = 1, main = title, xlab = "Extraction records",
                    legend.text = colnames(tb), args.legend = list(x = "topright", inset = c(-0.30, 0), bty = "n", cex = 0.72), border = NA)
  graphics::par(op); grDevices::dev.off()
}
for (v in c("Study", "Role", "Protocol_category", "Domain", "Data_type", "Statistic", "Dataset", "Outcome")) {
  write_csv(count_table(dat[[v]], v), "01_data_audit", paste0("count_by_", slug(v), ".csv"))
}
save_bar(dat$Study, "records_by_study.png", "Extraction records by study")
save_bar(dat$Role, "records_by_role.png", "Records by synthesis role")
save_bar(dat$Protocol_category, "records_by_protocol_category.png", "Records by protocol category")
save_bar(dat$Domain, "records_by_domain.png", "Records by protocol/evidence domain")
save_bar(dat$Data_type, "records_by_data_type.png", "Records by data type")
save_bar(dat$Statistic, "records_by_statistic.png", "Records by source statistic")
save_bar(dat$Dataset, "records_by_dataset.png", "Records by dataset / analysis population", top_n = 20)
save_bar(dat$Outcome, "records_by_outcome_top30.png", "Most frequently extracted outcomes", top_n = 30)
save_stacked("Protocol_category", "Role", "protocol_category_by_role.png", "Protocol category by synthesis role")
save_stacked("Domain", "Role", "domain_by_role.png", "Domain by synthesis role")
save_stacked("Data_type", "Role", "data_type_by_role.png", "Data type by synthesis role")
save_stacked("Protocol_category", "Data_type", "protocol_category_by_datatype.png", "Protocol category by data type")

# Heatmap of protocol-listed outcomes by study: values are number of extraction rows.
pool_hm <- dat[dat$Role == "POOL" & dat$Protocol_category != "Exploratory (not in amended list)", , drop = FALSE]
if (nrow(pool_hm)) {
  hm <- table(factor(pool_hm$Outcome, levels = unique(pool_hm$Outcome)),
              factor(pool_hm$Study, levels = unique(pool_hm$Study)))
  grDevices::png(file.path(plot_folder, "protocol_POOL_study_outcome_heatmap.png"),
                 width = 2600, height = max(1700, 400 + 55 * nrow(hm)), res = 240)
  op <- graphics::par(no.readonly = TRUE)
  graphics::par(mar = c(10, 26, 4, 2))
  graphics::image(seq_len(ncol(hm)), seq_len(nrow(hm)), t(hm), axes = FALSE,
                  xlab = "Study", ylab = "Outcome", main = "Protocol POOL records by study and outcome",
                  col = grDevices::gray.colors(8, start = 0.96, end = 0.15))
  graphics::axis(1, at = seq_len(ncol(hm)), labels = colnames(hm), las = 2, cex.axis = 0.75)
  graphics::axis(2, at = seq_len(nrow(hm)), labels = rownames(hm), las = 2, cex.axis = 0.72)
  for (i in seq_len(nrow(hm))) for (j in seq_len(ncol(hm))) if (hm[i, j] > 0) graphics::text(j, i, labels = hm[i, j], cex = 0.7)
  graphics::par(op); grDevices::dev.off()
}

# Missingness plot: only counts absent/unparseable fields, not ordinary category text.
miss_plot <- missingness[order(missingness$Missing_or_unparseable_n), ]
grDevices::png(file.path(plot_folder, "missingness_by_column.png"), width = 3000, height = 2100, res = 240)
op <- graphics::par(no.readonly = TRUE); graphics::par(mar = c(5, 19, 4, 2))
graphics::barplot(miss_plot$Missing_or_unparseable_n, names.arg = miss_plot$Column,
                  horiz = TRUE, las = 1, xlab = "Blank / NR / NA / non-numeric in numeric fields",
                  main = "Missingness and unparseable values by source column", border = NA, cex.names = 0.68)
graphics::par(op); grDevices::dev.off()

# ---- 9. Analysis grouping and model helpers ----------------------------------
# Key fields deliberately separate outcomes that share a label but differ in
# protocol category or data type. Domain is retained for review, not used as a
# hard partition because some source domain labels conflict for CR-POPF. The
# exact analysis inputs expose Classification and Dataset for comparability review.
get_direction_for_plot <- function(outcome, measure) {
  dtype <- if (measure == "RR") "binary" else if (measure == "HR") "time-to-event" else "continuous"
  d <- get_direction(outcome, dtype)
  if (identical(d, "higher")) {
    c(left = paste("Favours", ARM_CONTROL), right = paste("Favours", ARM_EXPERIMENTAL))
  } else if (identical(d, "lower")) {
    c(left = paste("Favours", ARM_EXPERIMENTAL), right = paste("Favours", ARM_CONTROL))
  } else {
    c(left = paste("Lower in", ARM_EXPERIMENTAL), right = paste("Higher in", ARM_EXPERIMENTAL))
  }
}
order_studies <- function(x) x[order(is.na(x$Study_year), x$Study_year, x$Study, x$ES_number_num), , drop = FALSE]

fit_binary_meta <- function(x, pooled = TRUE) {
  x <- order_studies(x)
  meta::metabin(
    event.e = x$Exp_value_num, n.e = x$Exp_n_num,
    event.c = x$Ctrl_value_num, n.c = x$Ctrl_n_num,
    studlab = x$Study_plot, sm = "RR", method = "Inverse",
    incr = 0.5, method.incr = "only0", allstudies = FALSE,
    common = FALSE, random = pooled,
    method.tau = "REML", method.random.ci = "HK", adhoc.hakn.ci = "se",
    prediction = pooled && length(unique(x$Study)) >= 3,
    method.predict = "V", level = 0.95,
    label.e = ARM_EXPERIMENTAL, label.c = ARM_CONTROL,
    label.left = get_direction_for_plot(unique(x$Outcome)[1], "RR")["left"],
    label.right = get_direction_for_plot(unique(x$Outcome)[1], "RR")["right"],
    title = unique(x$Outcome)[1], outclab = unique(x$Outcome)[1],
    keepdata = TRUE, warn = TRUE
  )
}

fit_continuous_meta <- function(x, pooled = TRUE) {
  x <- order_studies(x)
  med <- x$Statistic == "median_iqr"
  mean_e <- ifelse(med, NA_real_, x$Exp_analysis_value_num)
  sd_e <- ifelse(med, NA_real_, x$Exp_analysis_SD_num)
  mean_c <- ifelse(med, NA_real_, x$Ctrl_analysis_value_num)
  sd_c <- ifelse(med, NA_real_, x$Ctrl_analysis_SD_num)
  median_e <- ifelse(med, x$Exp_value_num, NA_real_)
  median_c <- ifelse(med, x$Ctrl_value_num, NA_real_)
  q1_e <- ifelse(med, x$Exp_q1_num, NA_real_); q3_e <- ifelse(med, x$Exp_q3_num, NA_real_)
  q1_c <- ifelse(med, x$Ctrl_q1_num, NA_real_); q3_c <- ifelse(med, x$Ctrl_q3_num, NA_real_)
  meta::metacont(
    n.e = x$Exp_n_num, mean.e = mean_e, sd.e = sd_e,
    n.c = x$Ctrl_n_num, mean.c = mean_c, sd.c = sd_c,
    studlab = x$Study_plot,
    median.e = median_e, q1.e = q1_e, q3.e = q3_e,
    median.c = median_c, q1.c = q1_c, q3.c = q3_c,
    method.mean = "Luo", method.sd = "Wan", sm = "MD", method = "Inverse",
    common = FALSE, random = pooled,
    method.tau = "REML", method.random.ci = "HK", adhoc.hakn.ci = "se",
    prediction = pooled && length(unique(x$Study)) >= 3,
    method.predict = "V", level = 0.95,
    label.e = ARM_EXPERIMENTAL, label.c = ARM_CONTROL,
    label.left = get_direction_for_plot(unique(x$Outcome)[1], "MD")["left"],
    label.right = get_direction_for_plot(unique(x$Outcome)[1], "MD")["right"],
    title = unique(x$Outcome)[1], outclab = unique(x$Outcome)[1],
    keepdata = TRUE, warn = TRUE
  )
}

write_forest <- function(ma, x, lane, measure, pooled, folder) {
  x <- order_studies(x)
  outcome <- unique(x$Outcome)[1]
  domain_label <- paste(unique(x$Domain), collapse = "+")
  key_slug <- paste(lane, measure, slug(unique(x$Protocol_category)[1]), slug(domain_label), slug(outcome), sep = "_")
  png_file <- file.path(folder, paste0(key_slug, ".png"))
  pdf_file <- file.path(folder, paste0(key_slug, ".pdf"))
  fig_h <- max(5.8, 3.8 + 0.55 * nrow(x))
  if (measure == "RR") {
    leftcols <- c("studlab", "event.e", "n.e", "event.c", "n.c")
    leftlabs <- c("Study", paste0(ARM_EXPERIMENTAL, " events"), paste0(ARM_EXPERIMENTAL, " total"),
                  paste0(ARM_CONTROL, " events"), paste0(ARM_CONTROL, " total"))
    if (pooled) { rightcols <- c("w.random", "effect", "ci"); rightlabs <- c("Weight (%)", "RR", "95% CI") }
    else { rightcols <- c("effect", "ci"); rightlabs <- c("RR", "95% CI") }
  } else {
    leftcols <- c("studlab", "n.e", "mean.e", "sd.e", "n.c", "mean.c", "sd.c")
    leftlabs <- c("Study", paste0(ARM_EXPERIMENTAL, " N"), paste0(ARM_EXPERIMENTAL, " mean"),
                  paste0(ARM_EXPERIMENTAL, " SD"), paste0(ARM_CONTROL, " N"),
                  paste0(ARM_CONTROL, " mean"), paste0(ARM_CONTROL, " SD"))
    if (pooled) { rightcols <- c("w.random", "effect", "ci"); rightlabs <- c("Weight (%)", "MD", "95% CI") }
    else { rightcols <- c("effect", "ci"); rightlabs <- c("MD", "95% CI") }
  }
  plot_once <- function(file, device) {
    if (device == "png") grDevices::png(file, width = 4200, height = round(fig_h * 300), res = 300)
    else grDevices::pdf(file, width = 15.5, height = fig_h, onefile = FALSE, useDingbats = FALSE)
    on.exit(grDevices::dev.off(), add = TRUE)
    meta::forest(
      ma, layout = "RevMan5", common = FALSE, random = pooled,
      leftcols = leftcols, leftlabs = leftlabs,
      rightcols = rightcols, rightlabs = rightlabs,
      digits = 2, digits.weight = 1, digits.I2 = 0, digits.tau2 = 2,
      digits.Q = 2, print.I2 = pooled, print.tau2 = pooled, print.Q = pooled,
      overall.hetstat = pooled, prediction = pooled && length(unique(x$Study)) >= 3,
      label.left = get_direction_for_plot(outcome, measure)["left"],
      label.right = get_direction_for_plot(outcome, measure)["right"],
      col.label.left = "black", col.label.right = "black",
      text.random = paste0("Random-effects model (REML; Hartung-Knapp)"),
      text.predict = "Prediction interval", text.w.random = "Weight (%)",
      col.square = "black", col.diamond = "black", col.diamond.lines = "black",
      squaresize = 0.85, fs.study = 9, fs.heading = 9, fs.axis = 9,
      fs.random = 9, fs.random.labels = 9,
      smlab = if (pooled) "Random-effects estimate" else "Individual study estimates (not pooled)"
    )
  }
  plot_once(png_file, "png"); plot_once(pdf_file, "pdf")
  data.frame(
    Analysis_set = lane, Outcome = outcome,
    Protocol_category = unique(x$Protocol_category)[1], Domain = unique(x$Domain)[1],
    Measure = measure, Studies = length(unique(x$Study)),
    PNG = normalizePath(png_file, winslash = "/", mustWork = FALSE),
    PDF = normalizePath(pdf_file, winslash = "/", mustWork = FALSE),
    Includes_pooled_diamond = pooled, stringsAsFactors = FALSE
  )
}

meta_summary_row <- function(ma, x, lane, measure) {
  rr <- measure == "RR"
  est <- as.numeric(ma$TE.random); lo <- as.numeric(ma$lower.random); hi <- as.numeric(ma$upper.random)
  if (rr) { est <- exp(est); lo <- exp(lo); hi <- exp(hi) }
  data.frame(
    Analysis_set = lane, Outcome = unique(x$Outcome)[1],
    Protocol_category = unique(x$Protocol_category)[1], Domain = paste(unique(x$Domain), collapse = "; "),
    Data_type = unique(x$Data_type)[1], Measure = measure,
    k_studies = if (!is.null(ma$k.TE)) as.numeric(ma$k.TE) else length(unique(x$Study)), k_records = nrow(x),
    Random_effect_estimate = est, CI95_low = lo, CI95_high = hi,
    I2_pct = as.numeric(ma$I2), tau2 = as.numeric(ma$tau2),
    Q = as.numeric(ma$Q), p_heterogeneity = as.numeric(ma$pval.Q),
    p_overall = as.numeric(ma$pval.random),
    Prediction_low = if (!is.null(ma$lower.predict) && length(ma$lower.predict) && !is.na(ma$lower.predict[1])) if (rr) exp(ma$lower.predict[1]) else ma$lower.predict[1] else NA_real_,
    Prediction_high = if (!is.null(ma$upper.predict) && length(ma$upper.predict) && !is.na(ma$upper.predict[1])) if (rr) exp(ma$upper.predict[1]) else ma$upper.predict[1] else NA_real_,
    Method = if (rr) "Inverse-variance RR; random effects; REML tau2; Hartung-Knapp CI" else "Inverse-variance MD; random effects; REML tau2; Hartung-Knapp CI",
    stringsAsFactors = FALSE
  )
}

study_rows_from_meta <- function(ma, x, lane, measure, pooled) {
  rr <- measure == "RR"
  te <- as.numeric(ma$TE); low <- as.numeric(ma$lower); high <- as.numeric(ma$upper)
  if (rr) { te <- exp(te); low <- exp(low); high <- exp(high) }
  # The meta object stores documented random-effects weights in w.random.
  # Use the object component directly so exported weights match forest.meta.
  w <- if (pooled && !is.null(ma$w.random)) as.numeric(ma$w.random) else rep(NA_real_, length(te))
  data.frame(
    Analysis_set = lane, ES_number = x$ES_number,
    Study = x$Study, Study_plot = x$Study_plot, Outcome = x$Outcome,
    Protocol_category = x$Protocol_category, Domain = x$Domain,
    Classification = x$Classification,
    Grades_counted = x[["Grades_counted (ISGPS A=0,B=1,C=2; Clavien-Dindo I-V=1-5)"]],
    Dataset = x$Dataset, Role = x$Role, Derived = x$Derived,
    Comparability_caution = x$Comparability_caution,
    Experimental_events = if (rr) x$Exp_value_num else NA_real_,
    Experimental_total = x$Exp_n_num,
    Control_events = if (rr) x$Ctrl_value_num else NA_real_,
    Control_total = x$Ctrl_n_num,
    Experimental_mean_used = if (!rr) as.numeric(ma$mean.e) else NA_real_,
    Experimental_SD_used = if (!rr) as.numeric(ma$sd.e) else NA_real_,
    Control_mean_used = if (!rr) as.numeric(ma$mean.c) else NA_real_,
    Control_SD_used = if (!rr) as.numeric(ma$sd.c) else NA_real_,
    Study_effect = te, Study_CI95_low = low, Study_CI95_high = high,
    Pooling_status = if (pooled) "Contributes to pooled estimate" else "Individual estimate only; not pooled",
    Random_effect_weight_pct = w,
    Source_effect_estimate = x$Effect_estimate_num,
    Source_CI95_low = x$CI95_low_num, Source_CI95_high = x$CI95_high_num,
    Conversion = x$Conversion, Comments = x$Comments,
    stringsAsFactors = FALSE
  )
}

# metafor cross-check uses escalc() to calculate study effects/variances and
# rma.uni(method='REML', test='knha') as a separate implementation.
fit_metafor_crosscheck <- function(x, measure, ma_cont = NULL) {
  x <- order_studies(x)
  if (measure == "RR") {
    # Match meta::metabin(allstudies = FALSE): remove double-zero and
    # double-all-event studies from the RR effect calculation (they remain
    # visible in the extraction/audit tables and their forest data).
    keep <- !((x$Exp_value_num == 0 & x$Ctrl_value_num == 0) |
                (x$Exp_value_num == x$Exp_n_num & x$Ctrl_value_num == x$Ctrl_n_num))
    x <- x[keep, , drop = FALSE]
    if (nrow(x) < 2L) stop("Fewer than two informative studies remain for metafor RR cross-check.")
    es <- metafor::escalc(
      measure = "RR", ai = x$Exp_value_num, bi = x$Exp_n_num - x$Exp_value_num,
      ci = x$Ctrl_value_num, di = x$Ctrl_n_num - x$Ctrl_value_num,
      add = 0.5, to = "only0", data = x
    )
  } else {
    if (is.null(ma_cont)) stop("Need a fitted metacont object for continuous cross-check.")
    es <- metafor::escalc(
      measure = "MD", m1i = as.numeric(ma_cont$mean.e), sd1i = as.numeric(ma_cont$sd.e), n1i = x$Exp_n_num,
      m2i = as.numeric(ma_cont$mean.c), sd2i = as.numeric(ma_cont$sd.c), n2i = x$Ctrl_n_num,
      data = x
    )
  }
  fit <- metafor::rma.uni(yi = es$yi, vi = es$vi, data = es, method = "REML", test = "knha")
  est <- as.numeric(fit$b[1, 1]); lo <- as.numeric(fit$ci.lb); hi <- as.numeric(fit$ci.ub)
  if (measure == "RR") { est <- exp(est); lo <- exp(lo); hi <- exp(hi) }
  data.frame(
    Outcome = unique(x$Outcome)[1], Protocol_category = unique(x$Protocol_category)[1],
    Domain = paste(unique(x$Domain), collapse = "; "), Measure = measure, k_studies = length(unique(x$Study)),
    metafor_REML_estimate = est, metafor_CI95_low = lo, metafor_CI95_high = hi,
    metafor_tau2 = as.numeric(fit$tau2), metafor_I2_pct = as.numeric(fit$I2),
    metafor_Q = as.numeric(fit$QE), metafor_p_heterogeneity = as.numeric(fit$QEp),
    metafor_model = "metafor::escalc + rma.uni(method='REML', test='knha')",
    stringsAsFactors = FALSE
  )
}

# ---- 10. Run separate synthesis lanes ---------------------------------------
meta_results <- list(); study_results <- list(); crosscheck_results <- list()
plot_index <- list(); exclusion_log <- list()

log_exclusion <- function(lane, x, stage, reason) {
  exclusion_log[[length(exclusion_log) + 1L]] <<- data.frame(
    Analysis_set = lane, Outcome = if (nrow(x)) x$Outcome[1] else "",
    Protocol_category = if (nrow(x)) x$Protocol_category[1] else "",
    Domain = if (nrow(x)) x$Domain[1] else "", Stage = stage,
    Reason = reason, ES_numbers = if (nrow(x)) paste(x$ES_number, collapse = ";") else "",
    stringsAsFactors = FALSE
  )
}

run_lane <- function(lane, lane_data, folder_name, allow_pool = TRUE) {
  if (!nrow(lane_data)) return(invisible(NULL))
  valid <- lane_data[lane_data$Numeric_meta_eligible, , drop = FALSE]
  if (!nrow(valid)) return(invisible(NULL))
  # Retain all candidate data by its own analysis key; no cross-protocol pooling.
  groups <- split(seq_len(nrow(valid)), analysis_key(valid))
  out_folder <- file.path(output_dir, folder_name)
  for (ii in groups) {
    x <- order_studies(valid[ii, , drop = FALSE])
    if (anyDuplicated(x$Study)) {
      x$Study_plot <- paste0(x$Study, " — ", x$Dataset, " [ES ", x$ES_number, "]")
      dup_measure_input <- if (all(x$Data_type == "binary")) "RR" else if (all(x$Data_type == "continuous")) "MD" else "unsupported"
      dup_key_input <- paste(lane, dup_measure_input, slug(x$Protocol_category[1]), slug(paste(unique(x$Domain), collapse = "+")), slug(x$Outcome[1]), "UNPOOLED_DUPLICATES", sep = "_")
      utils::write.csv(x, file.path(output_dir, "08_plot_input_data", paste0(dup_key_input, "_input.csv")), row.names = FALSE, na = "")
      log_exclusion(lane, x, "pooling eligibility", "Duplicate rows from the same study in this outcome/protocol-category/data-type group. Not meta-analysed as independent.")
      # Create an unpooled forest if these individual rows have valid event/continuous data.
      measure_dup <- if (all(x$Data_type == "binary")) "RR" else if (all(x$Data_type == "continuous")) "MD" else NA_character_
      if (!is.na(measure_dup)) {
        tryCatch({
          ma_dup <- if (measure_dup == "RR") fit_binary_meta(x, pooled = FALSE) else fit_continuous_meta(x, pooled = FALSE)
          plot_index[[length(plot_index) + 1L]] <<- write_forest(ma_dup, x, paste0(lane, "_UNPOOLED_DUPLICATES"), measure_dup, FALSE, out_folder)
          tbl_dup <- study_rows_from_meta(ma_dup, x, paste0(lane, "_UNPOOLED_DUPLICATES"), measure_dup, FALSE)
          tbl_dup$Pooling_status <- "Not pooled: repeated rows from the same study"
          study_results[[length(study_results) + 1L]] <<- tbl_dup
        }, error = function(e) log_exclusion(lane, x, "unpooled plot", conditionMessage(e)))
      }
      next
    }
    measure <- if (all(x$Data_type == "binary")) "RR" else if (all(x$Data_type == "continuous")) "MD" else NA_character_
    if (is.na(measure)) {
      log_exclusion(lane, x, "model eligibility", "Mixed or unsupported data types in this analysis group.")
      next
    }
    # Save the exact curated, sorted dataset used for this forest/model.
    keyname <- paste(lane, measure, slug(x$Protocol_category[1]), slug(x$Domain[1]), slug(x$Outcome[1]), sep = "_")
    utils::write.csv(x, file.path(output_dir, "08_plot_input_data", paste0(keyname, "_input.csv")), row.names = FALSE, na = "")
    k <- length(unique(x$Study))
    do_pool <- isTRUE(allow_pool) && k >= 2
    if (k < 2) log_exclusion(lane, x, "pooling eligibility", "Only one independent study: report individual estimate, no pooled diamond or weight.")
    tryCatch({
      ma <- if (measure == "RR") fit_binary_meta(x, pooled = do_pool) else fit_continuous_meta(x, pooled = do_pool)
      study_results[[length(study_results) + 1L]] <<- study_rows_from_meta(ma, x, lane, measure, do_pool)
      plot_index[[length(plot_index) + 1L]] <<- write_forest(ma, x, lane, measure, do_pool, out_folder)
      if (do_pool) {
        meta_results[[length(meta_results) + 1L]] <<- meta_summary_row(ma, x, lane, measure)
        tryCatch({
          mf <- fit_metafor_crosscheck(x, measure, if (measure == "MD") ma else NULL)
          mr <- meta_summary_row(ma, x, lane, measure)
          crosscheck_results[[length(crosscheck_results) + 1L]] <<- data.frame(
            Analysis_set = lane, Outcome = x$Outcome[1], Protocol_category = x$Protocol_category[1],
            Domain = x$Domain[1], Measure = measure,
            meta_REML_estimate = mr$Random_effect_estimate,
            meta_CI95_low = mr$CI95_low, meta_CI95_high = mr$CI95_high,
            metafor_REML_estimate = mf$metafor_REML_estimate,
            metafor_CI95_low = mf$metafor_CI95_low,
            metafor_CI95_high = mf$metafor_CI95_high,
            Absolute_estimate_difference = abs(mr$Random_effect_estimate - mf$metafor_REML_estimate),
            Notes = if (measure == "RR") "meta::metabin (inverse-variance RR) versus metafor::escalc + rma.uni (inverse-variance); small differences may arise from implementation and continuity-correction conventions." else "Both packages use the same converted means/SDs; small differences may arise from CI/variance conventions.",
            stringsAsFactors = FALSE
          )
        }, error = function(e) log_exclusion(lane, x, "metafor cross-check", conditionMessage(e)))
      }
    }, error = function(e) log_exclusion(lane, x, "model/forest plot", conditionMessage(e)))
  }
  invisible(NULL)
}

# All source-coded POOL rows are analysed, with exact Outcome + Protocol_category
# + Data_type grouping. Main/Additional/Exploratory never pool together; Domain
# is reviewed but not a hard split because its labels conflict across CR-POPF records.
pool_data <- dat[dat$Role == "POOL" & dat$Numeric_meta_eligible, , drop = FALSE]
sens_data <- dat[dat$Role == "SENS" & dat$Numeric_meta_eligible, , drop = FALSE]
strict_data <- pool_data[
  pool_data$Protocol_category != "Exploratory (not in amended list)" &
    !pool_data$Derived_flag & !pool_data$Comparability_caution, , drop = FALSE
]
no_derived_data <- pool_data[!pool_data$Derived_flag, , drop = FALSE]

# Explicit model plan: makes every candidate outcome group and pooling decision auditable.
make_model_plan <- function(x, lane) {
  if (!nrow(x)) return(data.frame())
  groups <- split(seq_len(nrow(x)), analysis_key(x))
  do.call(rbind, lapply(groups, function(ii) {
    z <- x[ii, , drop = FALSE]
    k <- length(unique(z$Study))
    dup <- anyDuplicated(z$Study) > 0L
    status <- if (dup) "Not pooled: repeated record(s) within study" else if (k >= 2L) "Eligible for pooled model" else "Single-study estimate only"
    data.frame(
      Analysis_set = lane, Outcome = z$Outcome[1], Protocol_category = z$Protocol_category[1],
      Data_type = z$Data_type[1], Domain_labels = paste(unique(z$Domain), collapse = "; "),
      n_records = nrow(z), k_independent_studies = k, repeated_study_rows = dup,
      n_derived_records = sum(z$Derived_flag), n_caveat_records = sum(z$Comparability_caution),
      Pooling_decision = status, ES_numbers = paste(z$ES_number, collapse = "; "),
      stringsAsFactors = FALSE
    )
  }))
}
model_plan_df <- do.call(rbind, list(
  make_model_plan(pool_data, "POOL"), make_model_plan(sens_data, "SENS"),
  make_model_plan(no_derived_data, "POOL_NO_DERIVED"), make_model_plan(strict_data, "POOL_STRICT")
))
model_plan_df <- model_plan_df[order(model_plan_df$Analysis_set, model_plan_df$Protocol_category, model_plan_df$Outcome), , drop = FALSE]
write_csv(model_plan_df, "01_data_audit", "analysis_model_plan.csv")

run_lane("POOL", pool_data, "03_primary_POOL", allow_pool = TRUE)
run_lane("SENS", sens_data, "04_recorded_SENS", allow_pool = TRUE)
run_lane("POOL_NO_DERIVED", no_derived_data, "05_strict_sensitivity", allow_pool = TRUE)
run_lane("POOL_STRICT", strict_data, "05_strict_sensitivity", allow_pool = TRUE)

# ---- 11. Unpooled evidence: SINGLE / DESC / INDIRECT -------------------------
unpooled_rows <- dat[dat$Role %in% c("SINGLE", "DESC", "INDIRECT"), , drop = FALSE]
# Save all source-coded unpooled records, including rows that cannot be modelled.
write_csv(unpooled_rows[unpooled_rows$Role %in% c("SINGLE", "DESC") , , drop = FALSE], "06_single_DESC", "SINGLE_DESC_all_records.csv")
write_csv(unpooled_rows[unpooled_rows$Role == "INDIRECT", , drop = FALSE], "07_indirect_evidence", "INDIRECT_all_records_not_pooled.csv")
write_csv(dat[dat$Role == "NODATA", , drop = FALSE], "01_data_audit", "NODATA_records.csv")

run_lane("SINGLE_DESC", unpooled_rows[unpooled_rows$Role %in% c("SINGLE", "DESC"), , drop = FALSE], "06_single_DESC", allow_pool = FALSE)
run_lane("INDIRECT", unpooled_rows[unpooled_rows$Role == "INDIRECT", , drop = FALSE], "07_indirect_evidence", allow_pool = FALSE)

# Also export continuous descriptive records that are not convertible to mean/SD
# (notably median/range records); keep the source median and dispersion unchanged.
continuous_descriptive <- dat[dat$Data_type == "continuous" & dat$Role %in% c("SINGLE", "DESC", "INDIRECT") & !dat$Continuous_valid, , drop = FALSE]
write_csv(continuous_descriptive, "06_single_DESC", "continuous_descriptive_not_convertible.csv")

# HR row: one DESC source record is inverted to EUS-CD vs ERCP in the extraction.
# Do not pool; report the source-provided inverted HR and CI exactly as stored.
hr_rows <- dat[dat$Data_type == "time-to-event" & dat$Statistic == "HR" & dat$Role %in% c("SINGLE", "DESC", "INDIRECT"), , drop = FALSE]
if (nrow(hr_rows)) {
  hr_rows$HR <- hr_rows$Exp_value_num
  hr_rows$HR_CI_low <- NA_real_; hr_rows$HR_CI_high <- NA_real_
  for (i in seq_len(nrow(hr_rows))) {
    pp <- parse_pair(hr_rows$Exp_disp[i])
    hr_rows$HR_CI_low[i] <- pp[1]; hr_rows$HR_CI_high[i] <- pp[2]
  }
  write_csv(hr_rows, "06_single_DESC", "single_time_to_event_estimates.csv")
  for (i in seq_len(nrow(hr_rows))) {
    if (any(is.na(c(hr_rows$HR[i], hr_rows$HR_CI_low[i], hr_rows$HR_CI_high[i]))) ||
        any(c(hr_rows$HR[i], hr_rows$HR_CI_low[i], hr_rows$HR_CI_high[i]) <= 0)) next
    f <- file.path(output_dir, "06_single_DESC", paste0("single_HR_", slug(hr_rows$Outcome[i]), ".png"))
    grDevices::png(f, width = 2600, height = 1300, res = 240)
    op <- graphics::par(no.readonly = TRUE); graphics::par(mar = c(5, 16, 4, 2))
    lim <- range(c(log(hr_rows$HR_CI_low[i]), log(hr_rows$HR_CI_high[i]), 0)) + c(-0.25, 0.25)
    graphics::plot(NA, xlim = lim, ylim = c(0.5, 1.5), yaxt = "n", ylab = "", xlab = "Hazard ratio (log scale)",
                   main = paste0(hr_rows$Outcome[i], " — individual study; not pooled"), bty = "l")
    graphics::abline(v = 0, lty = 2, col = "grey40")
    graphics::segments(log(hr_rows$HR_CI_low[i]), 1, log(hr_rows$HR_CI_high[i]), 1, lwd = 2)
    graphics::points(log(hr_rows$HR[i]), 1, pch = 15, cex = 1.7)
    graphics::axis(2, at = 1, labels = hr_rows$Study[i], las = 1)
    ticks <- c(0.1, 0.25, 0.5, 1, 2, 4, 10)
    graphics::axis(1, at = log(ticks), labels = ticks)
    hr_direction <- get_direction_for_plot(hr_rows$Outcome[i], "HR")
    graphics::mtext(hr_direction["left"], side = 1, line = 3, at = lim[1] + 0.25 * diff(lim), cex = 0.85)
    graphics::mtext(hr_direction["right"], side = 1, line = 3, at = lim[1] + 0.75 * diff(lim), cex = 0.85)
    graphics::mtext(sprintf("HR %.2f (95%% CI %.2f to %.2f); no weight / pooled diamond", hr_rows$HR[i], hr_rows$HR_CI_low[i], hr_rows$HR_CI_high[i]), side = 3, line = 0.3, cex = 0.85)
    graphics::par(op); grDevices::dev.off()
    plot_index[[length(plot_index) + 1L]] <- data.frame(
      Analysis_set = "Single HR", Outcome = hr_rows$Outcome[i],
      Protocol_category = hr_rows$Protocol_category[i], Domain = hr_rows$Domain[i],
      Measure = "HR", Studies = 1, PNG = normalizePath(f, winslash = "/", mustWork = FALSE),
      PDF = NA_character_, Includes_pooled_diamond = FALSE, stringsAsFactors = FALSE
    )
  }
}

# ---- 12. Export result, single-study, cross-check, and eligibility tables -----
meta_results_df <- if (length(meta_results)) do.call(rbind, meta_results) else data.frame()
study_results_df <- if (length(study_results)) do.call(rbind, study_results) else data.frame()
crosscheck_df <- if (length(crosscheck_results)) do.call(rbind, crosscheck_results) else data.frame()
plot_index_df <- if (length(plot_index)) do.call(rbind, plot_index) else data.frame()
exclusion_df <- if (length(exclusion_log)) do.call(rbind, exclusion_log) else data.frame(
  Analysis_set = character(), Outcome = character(), Protocol_category = character(), Domain = character(),
  Stage = character(), Reason = character(), ES_numbers = character()
)
if (nrow(meta_results_df)) {
  # All results are also saved together for programmatic review, but every main
  # result file below is lane-filtered so sensitivity models cannot leak into POOL.
  write_csv(meta_results_df, "00_documentation", "pooled_results_all_lanes.csv")
  pool_primary <- meta_results_df[meta_results_df$Analysis_set == "POOL", , drop = FALSE]
  write_csv(pool_primary, "03_primary_POOL", "pooled_results_POOL_all_protocol_categories.csv")
  write_csv(pool_primary[pool_primary$Protocol_category == "Main", , drop = FALSE],
            "03_primary_POOL", "pooled_results_MAIN_protocol_primary.csv")
  write_csv(pool_primary[grepl("^Additional:", pool_primary$Protocol_category), , drop = FALSE],
            "03_primary_POOL", "pooled_results_ADDITIONAL_protocol.csv")
  write_csv(pool_primary[pool_primary$Protocol_category == "Exploratory (not in amended list)", , drop = FALSE],
            "03_primary_POOL", "pooled_results_EXPLORATORY_not_in_amended_list.csv")
  write_csv(meta_results_df[meta_results_df$Analysis_set == "SENS", , drop = FALSE],
            "04_recorded_SENS", "pooled_results_SENS_separate.csv")
  write_csv(meta_results_df[meta_results_df$Analysis_set == "POOL_NO_DERIVED", , drop = FALSE],
            "05_strict_sensitivity", "pooled_results_POOL_no_derived_sensitivity.csv")
  write_csv(meta_results_df[meta_results_df$Analysis_set == "POOL_STRICT", , drop = FALSE],
            "05_strict_sensitivity", "pooled_results_POOL_strict_sensitivity.csv")
}
if (nrow(study_results_df)) write_csv(study_results_df, "08_plot_input_data", "study_level_effect_estimates_all_lanes.csv")
if (nrow(crosscheck_df)) write_csv(crosscheck_df, "09_metafor_crosschecks", "meta_vs_metafor_crosscheck.csv")
if (nrow(plot_index_df)) write_csv(plot_index_df, "00_documentation", "forest_plot_index.csv")
write_csv(exclusion_df, "01_data_audit", "analysis_exclusions_and_errors.csv")

# Source effect-estimate vs crude count-based RR audit (unadjusted, no correction).
rr_audit <- dat[dat$Binary_valid, , drop = FALSE]
if (nrow(rr_audit)) {
  rr_audit$Crude_RR_no_correction <- with(rr_audit,
                                          (Exp_value_num / Exp_n_num) / (Ctrl_value_num / Ctrl_n_num))
  rr_audit$Relative_difference_vs_source_pct <- ifelse(
    !is.na(rr_audit$Effect_estimate_num) & is.finite(rr_audit$Crude_RR_no_correction) & rr_audit$Effect_estimate_num != 0,
    100 * (rr_audit$Crude_RR_no_correction - rr_audit$Effect_estimate_num) / rr_audit$Effect_estimate_num,
    NA_real_
  )
  rr_audit$Zero_cell_any_arm <- rr_audit$Exp_value_num == 0 | rr_audit$Ctrl_value_num == 0 |
    rr_audit$Exp_value_num == rr_audit$Exp_n_num | rr_audit$Ctrl_value_num == rr_audit$Ctrl_n_num
  write_csv(rr_audit[, c(
    "ES_number", "Study", "Outcome", "Protocol_category", "Domain", "Role", "Dataset",
    "Exp_value", "Exp_n", "Ctrl_value", "Ctrl_n", "Effect_estimate", "CI95_low", "CI95_high",
    "Crude_RR_no_correction", "Relative_difference_vs_source_pct", "Zero_cell_any_arm", "Derived", "Comments"
  )], "01_data_audit", "source_RR_vs_crude_count_RR.csv")
}

# Dataset comparability report: highlights whether pooled records use differing
# analysis populations (matching/as-treated/ITT/unmatched); reviewer decision needed.
pooled_data_composition <- do.call(rbind, lapply(split(seq_len(nrow(pool_data)), analysis_key(pool_data)), function(ii) {
  z <- pool_data[ii, , drop = FALSE]
  data.frame(
    Outcome = z$Outcome[1], Protocol_category = z$Protocol_category[1],
    Domain_labels = paste(unique(z$Domain), collapse = "; "), n_domains = length(unique(z$Domain)),
    k_studies = length(unique(z$Study)), n_dataset_definitions = length(unique(z$Dataset)),
    Dataset_definitions = paste(unique(z$Dataset), collapse = " || "),
    Any_derived = any(z$Derived_flag), Any_comparability_caution = any(z$Comparability_caution),
    stringsAsFactors = FALSE
  )
}))
write_csv(pooled_data_composition, "01_data_audit", "POOL_dataset_comparability_review.csv")

# ---- 13. Software versions and methods notes ---------------------------------
package_versions <- data.frame(
  Package = REQUIRED_PACKAGES,
  Installed_version = vapply(REQUIRED_PACKAGES, function(p) as.character(utils::packageVersion(p)), character(1)),
  stringsAsFactors = FALSE
)
write_csv(package_versions, "00_documentation", "package_versions.csv")

methods_notes <- c(
  "METHODS / REPRODUCIBILITY NOTES",
  "Input: maindata.csv (one row per extracted study-outcome-analysis record; not patient-level data).",
  paste0("Minimum arm size: ", MIN_ARM_N, " in each arm, based on protocol-minimum wording in extraction Comments. Verify against the signed protocol.") ,
  paste0("Arm labels: ", ARM_EXPERIMENTAL, " versus ", ARM_CONTROL, ". Edit these settings at the top of the script if the comparison differs."),
  "Roles: POOL and SENS are analysed in distinct lanes. SINGLE/DESC are individual evidence. INDIRECT is separate. NODATA is never modelled.",
  "Protocol strata: analyses are grouped by exact Outcome + Protocol_category + Data_type. Main, Additional, and Exploratory categories are never combined. Domain is kept in all study-level inputs and reviewed for inconsistencies, but is not a hard split because CR-POPF is labelled primary in two studies and secondary in one despite the source describing it as co-primary.",
  "Binary outcomes: meta::metabin with risk ratio (RR) and method='Inverse' (inverse-variance pooling), REML tau-squared, Hartung-Knapp CI, and ad hoc 'se' safeguard. A 0.5 continuity correction is applied only to studies with a zero cell (method.incr='only0'; RR.Cochrane=FALSE); double-zero and double-all-event studies are excluded from RR effect pooling (allstudies=FALSE) because they do not identify a relative risk. They remain in the source/audit data.",
  "Continuous outcomes: meta::metacont with mean difference (MD), inverse-variance method, REML tau-squared, Hartung-Knapp CI. Median/IQR rows use Luo mean and Wan SD estimators; mean/SD rows use the pre-entered analysis means and SDs.",
  "Prediction intervals are printed only with at least 3 studies; study counts remain small and all estimates should be interpreted cautiously.",
  "metafor cross-check: escalc() followed by rma.uni(method='REML', test='knha'). The primary meta::metabin fit uses method='Inverse'; metafor independently recalculates log risk ratios and variances. The same double-zero/double-all-event RR exclusion rule is applied; small differences can remain because of package-specific continuity correction, variance and CI calculations. This is a model cross-check, not a forced numerical identity.",
  "Forest plots: EUS-CD and ERCP event counts/totals, random-effects weight (%), RR/MD and 95% CI, pooled diamond only when >=2 distinct studies contribute. Unpooled evidence has no weight or diamond.",
  "Missing data: blank, NR, NA/not applicable, and non-numeric tokens in numeric fields are distinguished. No zero imputation or statistical imputation is performed.",
  "Continuous conversion: median/IQR is converted using meta package algorithms only when Statistic == median_iqr and quartiles are valid. Median/range is not converted.",
  "Strict sensitivity: POOL rows outside the Exploratory category with Derived=no/blank and no detected text caveat. A second sensitivity excludes derived rows only.",
  "Derived and caveated POOL rows remain in the curated primary POOL lane but are explicitly flagged in row-level tables.",
  "Cohort comparability: Dataset definitions and domain labels are listed per model. Matching, unmatched, ITT, and as-treated estimates require clinical/protocol review before interpreting a combined estimate. In this dataset some pooled groups mix PSM-matched Fritzsche cohorts with as-treated/unmatched Janet or Belfil cohorts; this is a substantial comparability limitation, explicitly listed in POOL_dataset_comparability_review.csv and study-level plot inputs.",
  "The supplied CSV contains protocol category/domain labels and protocol-related comments; a separate full protocol file was not supplied. No additional inclusion criteria or endpoint time windows are inferred.",
  "No funnel-plot asymmetry or publication-bias tests are generated for these outcomes because most models contain fewer than 10 studies.",
  "The user-mentioned 'MetaFor' was interpreted as CRAN package 'metafor' (lowercase). The workflow uses both meta (primary fit/forest plots) and metafor (escalc + rma.uni independent cross-check).",
  "Documentation reviewed 19 Nov 2026: meta 9.0-0 reference manual (metabin, metacont, forest.meta, weights.meta; REML, Hartung-Knapp and ad hoc CI settings), meta-workflow and meta-tutorial vignettes; metafor 5.3-3 reference manual (escalc, rma.uni, weights.rma, misc-recs). See the URLs in the script header and saved column dictionary.",
  "R help to consult after installation: ?meta::metabin; ?meta::metacont; ?meta::forest.meta; ?meta::weights.meta; ?metafor::escalc; ?metafor::rma.uni."
)
writeLines(methods_notes, file.path(output_dir, "00_documentation", "methods_and_interpretation_notes.txt"), useBytes = TRUE)

run_summary <- c(
  "maindata.csv protocol-led analysis summary",
  paste0("Input: ", input_file), paste0("Output: ", output_dir),
  paste0("Rows: ", nrow(dat), " | columns: ", length(expected_columns)),
  paste0("Studies: ", length(unique(dat$Study)), " | outcomes: ", length(unique(dat$Outcome))),
  paste0("Roles: ", paste(names(table(dat$Role)), as.integer(table(dat$Role)), collapse = "; ")),
  paste0("Protocol categories: ", paste(names(table(dat$Protocol_category)), as.integer(table(dat$Protocol_category)), collapse = "; ")),
  paste0("Data types: ", paste(names(table(dat$Data_type)), as.integer(table(dat$Data_type)), collapse = "; ")),
  paste0("Valid binary rows after minimum-n check: ", sum(dat$Binary_valid)),
  paste0("Valid continuous rows after minimum-n check: ", sum(dat$Continuous_valid)),
  paste0("Eligible rows by role: ", paste(names(table(dat$Role[dat$Numeric_meta_eligible])), as.integer(table(dat$Role[dat$Numeric_meta_eligible])), collapse = "; ")),
  paste0("POOL valid rows: ", nrow(pool_data), " | SENS valid rows: ", nrow(sens_data)),
  paste0("Strict POOL rows: ", nrow(strict_data), " | no-derived POOL rows: ", nrow(no_derived_data)),
  paste0("Pooled model outputs across all lanes: ", nrow(meta_results_df), " | Forest plots: ", nrow(plot_index_df)),
  paste0("POOL candidate groups: ", sum(model_plan_df$Analysis_set == "POOL"),
         " | POOL groups eligible for pooling: ", sum(model_plan_df$Analysis_set == "POOL" & model_plan_df$Pooling_decision == "Eligible for pooled model")),
  paste0("SENS candidate groups: ", sum(model_plan_df$Analysis_set == "SENS"),
         " | SENS groups eligible for pooling: ", sum(model_plan_df$Analysis_set == "SENS" & model_plan_df$Pooling_decision == "Eligible for pooled model")),
  paste0("Logged exclusions/errors: ", nrow(exclusion_df)),
  "",
  "Interpretation guardrails:",
  "- A row is an extracted analysis result, not a unique participant.",
  "- Main, Additional and Exploratory protocol categories remain separated in models; Domain is audited and reported but does not split an otherwise identical outcome label/category/type.",
  "- A model is pooled only across >=2 distinct studies within one analysis key.",
  "- Single-study and non-pool evidence is displayed without a diamond or weight.",
  "- NR/NA/blank/non-numeric values are not replaced with zero; no statistical imputation is used.",
  "- Review POOL_dataset_comparability_review.csv and record-level caveats before accepting each pool.",
  "- Check whether protocol windows/definitions and the 5-per-arm criterion match the final protocol."
)
writeLines(run_summary, file.path(output_dir, "00_documentation", "run_summary.txt"), useBytes = TRUE)

message("Analysis complete: ", output_dir)
message("Pooled models: ", nrow(meta_results_df), " | forest plots: ", nrow(plot_index_df))
message("Package versions: ", paste(package_versions$Package, package_versions$Installed_version, collapse = "; "))
