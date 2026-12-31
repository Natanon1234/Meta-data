# =============================================================================
# ELIGIBILITY + AUDIT
# This module is sourced by Tai_Analyze.R in the documented execution order.
# Keep analysis logic here; do not execute this file independently.
# =============================================================================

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
  "selected subgroup", "selection bias", "completed whipple", "aborted whipple",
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
