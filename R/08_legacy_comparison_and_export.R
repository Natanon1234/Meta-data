# =============================================================================
# LEGACY COMPARISON + EXPORT
# This module is sourced by Tai_Analyze.R in the documented execution order.
# Keep analysis logic here; do not execute this file independently.
# =============================================================================

# ---- 17 | Optional historical result tables (audit-only) -----------------
section("STEP 8  Load optional historical result tables for audit comparisons")

legacy_input_dirs = c(
  file.path(legacy_archive_root, "Claude", "tables"),
  file.path(legacy_archive_root, "Gemini", "01_tables")
)
legacy_csv_paths = unlist(lapply(legacy_input_dirs, function(folder) {
  if (dir.exists(folder)) list.files(folder, pattern = "\\.csv$", full.names = TRUE, ignore.case = TRUE)
  else character()
}), use.names = FALSE)
LEGACY_TABLES = list()
legacy_sheet_names = character()
used_legacy_sheets = names(TABLES)
legacy_map_rows = list()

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
  LEGACY_TABLES[[candidate]] = utils::read.csv(
    legacy_csv_paths[i], stringsAsFactors = FALSE, check.names = FALSE,
    fileEncoding = "UTF-8"
  )
  legacy_map_rows[[i]] = data.frame(
    Source_analysis = source_name,
    Archived_CSV = substring(legacy_csv_paths[i], nchar(output_path) + 2L),
    Workbook_sheet = candidate,
    stringsAsFactors = FALSE
  )
}
legacy_table_sheet_map = if (length(legacy_map_rows)) {
  do.call(rbind, legacy_map_rows)
} else {
  data.frame(
    Source_analysis = character(), Archived_CSV = character(),
    Workbook_sheet = character(), stringsAsFactors = FALSE
  )
}
save_tab(legacy_table_sheet_map, "02_legacy_table_sheet_map", "009_Previous AI Analyses")

# Copy every archived Claude/Gemini CSV table into the master workbook using
# the collision-safe sheet names recorded above.
for (sheet_name in names(LEGACY_TABLES)) {
  save_tab(LEGACY_TABLES[[sheet_name]], sheet_name, "009_Previous AI Analyses")
}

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
  names(claude_overview)[names(claude_overview) == "datasets"] = "Claude_dataset_descriptions"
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
  if ("Gemini_Total_Extracted_Rows" %in% names(gemini_inventory)) {
    names(gemini_inventory)[names(gemini_inventory) == "Gemini_Total_Extracted_Rows"] = "Gemini_total_extracted_rows"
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

coverage_columns = names(integrated_study_descriptives)
coverage_source = vapply(seq_len(nrow(integrated_study_descriptives)), function(i) {
  present = vapply(coverage_columns, function(column) {
    value = integrated_study_descriptives[[column]][i]
    length(value) == 1L && !is.na(value) && nzchar(trimws(as.character(value)))
  }, logical(1))
  sources = c(
    if (any(present & grepl("^Current_", coverage_columns))) "Current maindata" else NULL,
    if (any(present & grepl("^Claude_", coverage_columns))) "Claude" else NULL,
    if (any(present & grepl("^Gemini_", coverage_columns))) "Gemini" else NULL
  )
  paste(sources, collapse = "; ")
}, character(1))
integrated_study_descriptives$Descriptive_source_coverage = coverage_source

# Stable source-profile sheets are retained in the master workbook for the
# current/legacy comparison audit and are also used by CI to verify that all
# source packages are represented.
save_tab(claude_overview, "01_claude_study_descriptives", "009_Previous AI Analyses")
save_tab(claude_modifiers, "02_claude_clinical_modifiers", "009_Previous AI Analyses")
save_tab(gemini_inventory, "03_gemini_study_inventory", "009_Previous AI Analyses")
save_tab(gemini_metrics, "04_gemini_outcome_metrics_p", "009_Previous AI Analyses")
save_tab(integrated_study_descriptives, "05_integrated_study_descriptives", "009_Previous AI Analyses")
save_tab(integrated_study_descriptives, "05_integrated_study_descriptives", "002_Study Level Output")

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
if (!nrow(legacy_results_standardized)) {
  legacy_results_standardized = data.frame(
    Source_analysis = character(), Source_table = character(),
    Legacy_outcome = character(), Harmonized_outcome = character(),
    Definition_scope = character(), Protocol_category = character(),
    Clinical_group = character(), Effect_measure = character(),
    k_studies = integer(), Studies = character(),
    n_EUS_CDS = numeric(), events_EUS_CDS = numeric(),
    n_ERCP = numeric(), events_ERCP = numeric(),
    Effect_estimate = numeric(), CI95_low = numeric(), CI95_high = numeric(),
    CI_method = character(), Population_scope = character(), Reanalysis_note = character(),
    stringsAsFactors = FALSE
  )
}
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
    Source_analysis = "Current V1.4.0",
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
legacy_standardized_results = if (nrow(legacy_results_standardized)) {
  data.frame(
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
} else {
  data.frame(
    Source_analysis = character(), Source_table = character(),
    Analysis_set = character(), Outcome = character(),
    Definition_scope = character(), Protocol_category = character(),
    Clinical_group = character(), Effect_measure = character(),
    k_studies = integer(), Studies = character(),
    n_EUS_CDS = numeric(), events_EUS_CDS = numeric(),
    n_ERCP = numeric(), events_ERCP = numeric(),
    Effect_estimate = numeric(), CI95_low = numeric(), CI95_high = numeric(),
    CI_method = character(), Population_scope = character(), Reanalysis_note = character(),
    stringsAsFactors = FALSE
  )
}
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
    length(plot_index), domain_plot_count, sum(legacy_inventory$Files_archived), length(legacy_csv_paths), nrow(integrated_study_descriptives), nrow(current_legacy_comparison), sum(mortality_rows & !dat$Mortality_window_eligible)
  ),
  stringsAsFactors = FALSE
)
save_tab(run_summary, "13_run_summary", "006_Summary")
if (length(plot_index)) save_tab(do.call(rbind, plot_index), "14_figure_index", "006_Summary")

# ---- 20 | Master workbook export ------------------------------------------
# Assemble the workbook only after every current and historical table has been
# registered in TABLES. The quality gate then appends its final QA sheet.
master_workbook = file.path(output_path, "all_tables.xlsx")
openxlsx::write.xlsx(TABLES, master_workbook, overwrite = TRUE)
if (!file.exists(master_workbook) || file.info(master_workbook)$size <= 10000) {
  stop("Master workbook was not created correctly: ", master_workbook, call. = FALSE)
}


