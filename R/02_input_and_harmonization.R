# =============================================================================
# INPUT + HARMONISATION
# This module is sourced by Tai_Analyze.R in the documented execution order.
# Keep analysis logic here; do not execute this file independently.
# =============================================================================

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
  "clavien-dindo >= iiia", "major postoperative complication", "major postoperative morbidity (clavien-dindo score ≥iiia)"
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

# Source-label variants used by later extractions (e.g. Tyberg 2023).
outcome_aliases = c(
  "operation time (min)" = "Operative time (min)",
  "intraoperative blood loss volume" = "Blood loss (mL)",
  "r0 resection rate" = "R0 resection",
  "postoperative complications rate" = "Any postoperative complication",
  "stent dysfunction prior to surgery" =
    "Recurrent biliary obstruction / stent dysfunction before surgery"
)
alias_hit = match(outcome_key, names(outcome_aliases))
dat$Outcome[!is.na(alias_hit)] = unname(outcome_aliases[alias_hit[!is.na(alias_hit)]])

# Postoperative length of stay is exploratory for every study.
dat$Protocol_category[dat$Outcome == "Postoperative length of stay (days)"] =
  "Exploratory (not in amended list)"

rct_studies = c("Chen 2023 (ELEMENT)", "Bang 2018", "Anderloni 2026")
observational_studies = c("Fritzsche 2025", "Janet 2023", "Belfil 2026", "Tyberg 2023")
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
                              ifelse(grepl("selected subgroup|whipple completed", dat$Dataset, ignore.case = TRUE),
                                     "Selected surgical subgroup", "Other / unclear")))))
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
# Units and plain descriptions of the measure are not grading definitions.
descriptive_only = tolower(class_clean) %in% c(
  "minutes", "ml", "return to operating room", "pathological r0 margin",
  "days from whipple to discharge"
)
class_clean[descriptive_only] = ""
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
  # Do not treat a copied extraction-row label as grade confirmation when
  # the source comments explicitly state that the publication table did not
  # report the grade. Such records remain eligible only for a separately
  # labelled broad sensitivity analysis, never the strict grade B/C pool.
  grade_unconfirmed_in_source = grepl(
    "grade[s]? not stated|grade unspecified|not stated in the table|may include grade",
    dat$Comments[i], ignore.case = TRUE
  )
  if (grade_unconfirmed_in_source) {
    dat$Definition_label[i] = if (cl == "definition not stated") {
      "Grade not stated in source"
    } else {
      paste0(cl, "; grade not stated")
    }
  } else if (explicit_grade_bc_label && toupper(cl) %in% c("ISGPS", "ISGLS")) {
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
