# =============================================================================
# QUALITY GATE
# This module is sourced last by Tai_Analyze.R.
# It checks the completed run rather than changing any analysis estimate.
# A failed gate stops the run and records the reason where possible.
# =============================================================================

section("STEP 10  Publication-readiness quality gate")

qa_checks = data.frame(
  Check = character(),
  Status = character(),
  Detail = character(),
  stringsAsFactors = FALSE
)

add_qa = function(check, status, detail) {
  qa_checks <<- rbind(
    qa_checks,
    data.frame(Check = check, Status = status, Detail = detail, stringsAsFactors = FALSE)
  )
}

require_object = function(object_name) {
  ok = exists(object_name, inherits = TRUE)
  add_qa(
    paste0("Required object: ", object_name),
    if (ok) "PASS" else "FAIL",
    if (ok) "Object is available." else "Required analysis object is missing."
  )
  ok
}

required_objects = c(
  "dat", "effect_rows", "pool_data", "model_results_df",
  "primary_summary", "plot_index", "TABLES"
)
object_ok = all(vapply(required_objects, require_object, logical(1)))

if (object_ok) {
  primary_outcomes = c(
    "Clinically significant POPF (ISGPS/ISGPF grade B/C)",
    "Major morbidity (Clavien-Dindo >= IIIa)",
    "Postoperative mortality"
  )

  primary_pool = model_results_df[model_results_df$Analysis_set == "POOL", , drop = FALSE]

  popf_bad = pool_data[
    pool_data$Outcome == primary_outcomes[1] &
      pool_data$Definition_label != "ISGPS grade B/C",
    , drop = FALSE
  ]
  add_qa(
    "Primary CR-POPF definition",
    if (!nrow(popf_bad)) "PASS" else "FAIL",
    if (!nrow(popf_bad)) "Only explicit ISGPS/ISGPF grade B/C records enter the primary CR-POPF lane."
    else paste0("Unexpected definition(s): ", paste(unique(popf_bad$Definition_label), collapse = "; "))
  )

  major_bad = pool_data[
    pool_data$Outcome == primary_outcomes[2] &
      pool_data$Definition_label != "Clavien-Dindo grade III or higher",
    , drop = FALSE
  ]
  add_qa(
    "Primary major-morbidity definition",
    if (!nrow(major_bad)) "PASS" else "FAIL",
    if (!nrow(major_bad)) "Only the prespecified Clavien-Dindo III+ definition enters the primary lane."
    else paste0("Unexpected definition(s): ", paste(unique(major_bad$Definition_label), collapse = "; "))
  )

  mortality_bad = pool_data[
    pool_data$Outcome == primary_outcomes[3] &
      !pool_data$Mortality_window %in% c("30-day", "90-day"),
    , drop = FALSE
  ]
  add_qa(
    "Primary mortality windows",
    if (!nrow(mortality_bad)) "PASS" else "FAIL",
    if (!nrow(mortality_bad)) "Only 30-day and 90-day mortality are eligible for primary pooling."
    else paste0("Unexpected window(s): ", paste(unique(mortality_bad$Mortality_window), collapse = "; "))
  )

  primary_source_rows = pool_data[
    pool_data$Outcome %in% primary_outcomes &
      pool_data$Protocol_category == "Main" &
      pool_data$Role == "POOL",
    , drop = FALSE
  ]
  duplicate_pool = primary_source_rows %>%
    dplyr::group_by(
      Outcome, Definition_signature, Study_design, Protocol_category,
      Mortality_window, Analysis_measure
    ) %>%
    dplyr::summarise(
      k_records = dplyr::n(),
      k_studies = dplyr::n_distinct(Study),
      duplicate_study = k_records > k_studies,
      .groups = "drop"
    )
  duplicate_bad = duplicate_pool[duplicate_pool$duplicate_study, , drop = FALSE]
  add_qa(
    "Independent-study contribution rule",
    if (!nrow(duplicate_bad)) "PASS" else "FAIL",
    if (!nrow(duplicate_bad)) "No primary pooled stratum contains repeated study rows treated as independent."
    else "At least one primary pooled stratum contains duplicate study contributions."
  )

  small_pool = primary_pool[primary_pool$k_studies < 2, , drop = FALSE]
  add_qa(
    "Minimum pooled evidence base",
    if (!nrow(small_pool)) "PASS" else "FAIL",
    if (!nrow(small_pool)) "Every reported primary pooled model has at least two independent studies."
    else "A primary model with fewer than two independent studies was reported as pooled."
  )

  if (nrow(crosscheck_df)) {
    crosscheck_df$Estimate_difference = abs(
      crosscheck_df$meta_REML_estimate - crosscheck_df$metafor_REML_estimate
    )
    crosscheck_df$CI_low_difference = abs(
      crosscheck_df$meta_CI95_low - crosscheck_df$metafor_CI95_low
    )
    crosscheck_df$CI_high_difference = abs(
      crosscheck_df$meta_CI95_high - crosscheck_df$metafor_CI95_high
    )
    max_crosscheck_difference = max(
      c(
        crosscheck_df$Estimate_difference,
        crosscheck_df$CI_low_difference,
        crosscheck_df$CI_high_difference
      ),
      na.rm = TRUE
    )
    crosscheck_status = if (is.finite(max_crosscheck_difference) &&
                            max_crosscheck_difference <= 1e-6) "PASS" else "REVIEW"
    add_qa(
      "Independent REML/Hartung-Knapp cross-check",
      crosscheck_status,
      paste0(
        "Maximum absolute difference between meta and metafor estimates/limits = ",
        formatC(max_crosscheck_difference, digits = 8, format = "g"),
        "."
      )
    )
  } else {
    add_qa(
      "Independent REML/Hartung-Knapp cross-check",
      "REVIEW",
      "No cross-check rows were generated."
    )
  }

  primary_figure_base = file.path(
    output_path, "004_Pooled Plot", "Fig2_primary_outcomes_combined"
  )
  figure_paths = paste0(primary_figure_base, c(".png", ".pdf", ".tiff"))
  figure_ok = all(file.exists(figure_paths))
  add_qa(
    "Primary publication figure exports",
    if (figure_ok) "PASS" else "FAIL",
    if (figure_ok) {
      paste0(
        "PNG, vector PDF and 600-dpi TIFF are present. TIFF size = ",
        round(file.info(figure_paths[3])$size / 1024, 1), " KiB."
      )
    } else {
      paste0("Missing: ", paste(basename(figure_paths[!file.exists(figure_paths)]), collapse = ", "))
    }
  )

  workbook_path = file.path(output_path, "all_tables.xlsx")
  workbook_ok = file.exists(workbook_path) && file.info(workbook_path)$size > 10000
  add_qa(
    "Master workbook",
    if (workbook_ok) "PASS" else "FAIL",
    if (workbook_ok) "Master workbook exists and is non-trivial in size."
    else "Master workbook is missing or unexpectedly small."
  )

  legacy_r_files = list.files(
    file.path(output_path, "009_Previous AI Analyses"),
    pattern = "\\.(R|Rmd)$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE
  )
  add_qa(
    "Legacy executable source exclusion",
    if (!length(legacy_r_files)) "PASS" else "FAIL",
    if (!length(legacy_r_files)) "Historical result artefacts are retained without executable legacy R source."
    else paste0("Legacy R source found: ", paste(legacy_r_files, collapse = "; "))
  )

  current_version_ok = identical(analyze_version, "V1.4.0")
  add_qa(
    "Analysis version",
    if (current_version_ok) "PASS" else "FAIL",
    paste0("Current analysis version = ", analyze_version, ".")
  )
}

qa_failures = qa_checks[qa_checks$Status == "FAIL", , drop = FALSE]
qa_review = qa_checks[qa_checks$Status == "REVIEW", , drop = FALSE]
save_tab(qa_checks, "99_quality_gate", "008_Protocol Audit")

qa_text = c(
  paste0("Publication-readiness quality gate: ", if (nrow(qa_failures)) "FAIL" else "PASS"),
  paste0("Review flags: ", nrow(qa_review)),
  "",
  apply(qa_checks, 1, function(z) paste(z[1], z[2], z[3], sep = " | "))
)
writeLines(qa_text, file.path(output_path, "008_Protocol Audit", "99_quality_gate.txt"), useBytes = TRUE)

# Add the final gate to the workbook after the main workbook has been assembled.
# This keeps the workbook self-contained without changing any analysis estimate.
workbook_path = file.path(output_path, "all_tables.xlsx")
if (file.exists(workbook_path)) {
  wb_qa = openxlsx::loadWorkbook(workbook_path)
  if ("99_quality_gate" %in% names(wb_qa)) openxlsx::removeWorksheet(wb_qa, "99_quality_gate")
  openxlsx::addWorksheet(wb_qa, "99_quality_gate")
  openxlsx::writeData(wb_qa, "99_quality_gate", qa_checks, headerStyle = openxlsx::createStyle(textDecoration = "bold"))
  openxlsx::freezePane(wb_qa, "99_quality_gate", firstRow = TRUE)
  openxlsx::setColWidths(wb_qa, "99_quality_gate", cols = 1:3, widths = "auto")
  openxlsx::saveWorkbook(wb_qa, workbook_path, overwrite = TRUE)
}

if (nrow(qa_failures)) {
  stop(
    "Publication-readiness quality gate failed: ",
    paste(qa_failures$Check, collapse = "; "),
    call. = FALSE
  )
}

cat(
  "\nQUALITY GATE: PASS",
  if (nrow(qa_review)) paste0(" (", nrow(qa_review), " review flag(s))") else "",
  "\n",
  sep = ""
)
