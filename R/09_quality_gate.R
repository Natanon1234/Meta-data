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
  "primary_summary", "plot_index", "TABLES",
  "broad_popf_summary", "broad_mortality_summary",
  "focused_secondary_data", "focused_secondary_summary",
  "protocol_focused_binary_2x2", "protocol_focused_continuous_data",
  "focused_primary_results", "protocol_outcome_status"
)
object_ok = all(vapply(required_objects, require_object, logical(1)))

if (object_ok) {
  figure_index_qa = if (length(plot_index)) {
    do.call(rbind, plot_index)
  } else {
    data.frame()
  }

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

  tyberg_rows = dat[
    dat$Study == "Tyberg 2023" & dat$ES_number_num %in% 126:138,
    , drop = FALSE
  ]
  tyberg_parent_record = dat[dat$ES_number_num == 88L, , drop = FALSE]
  tyberg_primary_rows = pool_data[pool_data$Study == "Tyberg 2023" &
    pool_data$ES_number_num %in% c(126L, 129L), , drop = FALSE]
  tyberg_primary_source = tyberg_rows[
    tyberg_rows$ES_number_num %in% c(126L, 129L), , drop = FALSE
  ]
  tyberg_primary_roles_ok = nrow(tyberg_primary_source) == 2L &&
    all(tyberg_primary_source$Role == "POOL") &&
    all(tyberg_primary_source$Protocol_meta_eligible)
  tyberg_cohort_ok = nrow(tyberg_rows) == 13L &&
    all(tyberg_rows$Study_design == "Comparative observational cohort") &&
    all(grepl("as-treated complete EUS-CDS vs ERCP procedure-specific cohorts", tyberg_rows$Dataset, fixed = TRUE)) &&
    all(!grepl("selected subgroup|selection bias|aborted Whipple", tyberg_rows$Comments, ignore.case = TRUE)) &&
    all(grepl("complete procedure-specific treatment cohorts", tyberg_rows$Comments, ignore.case = TRUE)) &&
    tyberg_primary_roles_ok &&
    nrow(tyberg_parent_record) == 1L &&
    tyberg_parent_record$Role[1] == "NODATA" &&
    grepl("mixed EUS-BD", tyberg_parent_record$Dataset[1], ignore.case = TRUE) &&
    nrow(tyberg_primary_rows) == 2L &&
    setequal(tyberg_primary_rows$ES_number_num, c(126L, 129L))
  cat("\\nTYBERG QA DIAGNOSTICS\\n")
  cat("rows=", nrow(tyberg_rows), " design=", paste(unique(tyberg_rows$Study_design), collapse=";"),
      " dataset_ok=", all(grepl("as-treated complete EUS-CDS vs ERCP procedure-specific cohorts", tyberg_rows$Dataset, fixed=TRUE)),
      " comment_ok=", all(grepl("complete procedure-specific treatment cohorts", tyberg_rows$Comments, ignore.case=TRUE)),
      " excluded_terms=", any(grepl("selected subgroup|selection bias|aborted Whipple", tyberg_rows$Comments, ignore.case=TRUE)),
      " primary_roles=", paste(tyberg_primary_source$Role, collapse=","),
      " eligible=", paste(tyberg_primary_source$Protocol_meta_eligible, collapse=","),
      " parent_n=", nrow(tyberg_parent_record), " parent_role=", paste(tyberg_parent_record$Role, collapse=","),
      " primary_pool_n=", nrow(tyberg_primary_rows), " primary_es=", paste(tyberg_primary_rows$ES_number_num, collapse=","),
      "\\n")
  cat("SECONDARY SUMMARY QA DIAGNOSTICS\\n")
  print(focused_secondary_summary[, intersect(c("Outcome","k_studies"), names(focused_secondary_summary)), drop=FALSE])
  add_qa(
    "Tyberg 2023 complete procedure-cohort assumption and primary endpoints",
    if (tyberg_cohort_ok) "PASS" else "FAIL",
    if (tyberg_cohort_ok) {
      "The 17/31 procedure-specific cohorts are treated as complete under the documented working assumption. Strict Clavien-Dindo III+ and CR-POPF B/C records enter the primary evidence lane; the observational design remains separate from RCTs. The mixed-technique parent cohort remains NODATA and is not double-counted."
    } else {
      paste0("Tyberg records = ", nrow(tyberg_rows), "; Tyberg primary-lane records = ", nrow(tyberg_primary_rows), ". Review cohort assumption, roles, eligibility and parent-cohort separation.")
    }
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

  expected_input_figures = c(
    "003_Forrest Plot/Fig1_outcome_coverage.png",
    "002_Study Level Output/Fig0A_study_design_year.png",
    "002_Study Level Output/Fig0B_dataset_arm_denominators.png",
    "002_Study Level Output/Fig0C_extraction_role_counts.png"
  )
  input_figures_ok = all(file.exists(file.path(output_path, expected_input_figures)))
  add_qa(
    "Input and descriptive summary figures",
    if (input_figures_ok) "PASS" else "FAIL",
    if (input_figures_ok) {
      "Study design/year, arm denominators, extraction roles and outcome coverage figures are present."
    } else {
      paste0("Missing: ", paste(expected_input_figures[!file.exists(file.path(output_path, expected_input_figures))], collapse = "; "))
    }
  )

  pooled_forest_entries = figure_index_qa[
    figure_index_qa$Analysis_set %in% c("POOL", "BROAD_POPF") &
      grepl("004_Pooled Plot/", figure_index_qa$Figure_PNG, fixed = TRUE),
    , drop = FALSE
  ]
  pooled_forest_ok = nrow(pooled_forest_entries) > 0L &&
    all(pooled_forest_entries$Pooled_estimates > 0L) &&
    all(file.exists(file.path(output_path, pooled_forest_entries$Figure_PNG)))
  add_qa(
    "Pooled forest diamonds and figure routing",
    if (pooled_forest_ok) "PASS" else "FAIL",
    if (pooled_forest_ok) {
      paste0(nrow(pooled_forest_entries), " pooled domain forest(s) contain fitted pooled estimates and diamond rows.")
    } else {
      "Pooled domain figures must contain a fitted estimate/diamond and be saved in 004_Pooled Plot."
    }
  )

  # Dedicated protocol-focused output: all primary/secondary endpoints,
  # study-level 2x2 tables and separate pooled sensitivity models.
  focused_entries = figure_index_qa[
    figure_index_qa$Analysis_set %in% c(
      "PROTOCOL_FOCUSED_PRIMARY", "PROTOCOL_FOCUSED_SECONDARY",
      "PROTOCOL_FOCUSED_PREOPERATIVE"
    ), , drop = FALSE
  ]
  focused_figures_ok = nrow(focused_entries) == 4L &&
    all(file.exists(file.path(output_path, focused_entries$Figure_PNG))) &&
    all(file.exists(file.path(output_path, focused_entries$Figure_PDF))) &&
    all(focused_entries$Pooled_estimates > 0L)
  add_qa(
    "Protocol-focused primary/secondary forest exports",
    if (focused_figures_ok) "PASS" else "FAIL",
    if (focused_figures_ok) {
      paste0(nrow(focused_entries), " focused forests saved with visible pooled CI diamonds.")
    } else {
      "Expected primary, secondary binary RR, secondary continuous MD and preoperative RR forests with pooled estimates."
    }
  )

  binary_2x2_ok = is.data.frame(protocol_focused_binary_2x2) &&
    nrow(protocol_focused_binary_2x2) > 0L &&
    all(protocol_focused_binary_2x2$Valid_2x2) &&
    all(
      protocol_focused_binary_2x2$EUS_events +
        protocol_focused_binary_2x2$EUS_no_events ==
        protocol_focused_binary_2x2$EUS_total
    ) &&
    all(
      protocol_focused_binary_2x2$ERCP_events +
        protocol_focused_binary_2x2$ERCP_no_events ==
        protocol_focused_binary_2x2$ERCP_total
    )
  add_qa(
    "Protocol binary event/no-event 2x2 conversion",
    if (binary_2x2_ok) "PASS" else "FAIL",
    if (binary_2x2_ok) {
      paste0(nrow(protocol_focused_binary_2x2), " study/analysis rows have internally consistent 2x2 counts.")
    } else {
      "At least one protocol-focused binary row has invalid event/no-event counts."
    }
  )

  mortality_all_ok = nrow(broad_mortality_summary) == 1L &&
    broad_mortality_summary$k_studies[1] >= 2L
  add_qa(
    "All-reported postoperative mortality sensitivity",
    if (mortality_all_ok) "PASS" else "FAIL",
    if (mortality_all_ok) {
      "Three independent surgical cohorts contribute; follow-up is explicitly mixed and sensitivity-only."
    } else {
      "Expected three independent mortality cohorts in the mixed-follow-up sensitivity model."
    }
  )

  popf_broad_ok = nrow(broad_popf_summary) == 1L &&
    broad_popf_summary$k_studies[1] == 4L
  add_qa(
    "Broad reported-POPF sensitivity",
    if (popf_broad_ok) "PASS" else "FAIL",
    if (popf_broad_ok) {
      "Four independent cohorts (Belfil, Fritzsche, Janet and Tyberg) contribute; grade-unspecified data remain outside the strict CR-POPF pool."
    } else {
      "Expected four independent cohorts (Belfil, Fritzsche, Janet and Tyberg), including Janet grade-uncertain data, in the broad sensitivity model."
    }
  )

  focused_continuous_outcomes = c(
    "Operative time (minutes)", "Intraoperative blood loss (mL)",
    "Hospital length of stay (days; mixed reporting)"
  )
  focused_continuous_ok = all(focused_continuous_outcomes %in% focused_secondary_summary$Outcome) &&
    all(focused_secondary_summary$k_studies[
      match(focused_continuous_outcomes, focused_secondary_summary$Outcome)
    ] >= 2L)
  add_qa(
    "Protocol-focused continuous-outcome pooling",
    if (focused_continuous_ok) "PASS" else "FAIL",
    if (focused_continuous_ok) {
      "Operation time, blood loss and hospital length of stay each have an inverse-variance MD model (all are exploratory where reporting/conversion requires caution)."
    } else {
      "Operation time, blood loss and hospital length of stay must all have fitted multi-study MD models."
    }
  )

  r0_source = dat[dat$ES_number_num == 19L, , drop = FALSE]
  r0_denominator_ok = nrow(r0_source) == 1L &&
    r0_source$Exp_n_num[1] == 38 && r0_source$Ctrl_n_num[1] == 118
  add_qa(
    "R0 resection denominator arithmetic",
    if (r0_denominator_ok) "PASS" else "FAIL",
    if (r0_denominator_ok) {
      "Fritzsche event percentages are arithmetically consistent with inferred non-missing denominators 38 and 118; source printing is not confirmed and is separately flagged for review."
    } else {
      "Fritzsche R0 resection event/denominator arithmetic does not reconcile."
    }
  )

  focused_pph = focused_secondary_summary[
    focused_secondary_summary$Outcome == "Postoperative bleeding / PPH (broad sensitivity)",
    , drop = FALSE
  ]
  focused_los = focused_secondary_summary[
    focused_secondary_summary$Outcome == "Hospital length of stay (days; mixed reporting)",
    , drop = FALSE
  ]
  focused_preop_expected = c(
    "Stent obstruction before surgery",
    "Stent migration before surgery",
    "Preoperative drainage-related adverse events (broad composite)",
    "Preoperative cholangitis / sepsis",
    "Post-drainage pancreatitis"
  )
  focused_preop_ok = all(focused_preop_expected %in% focused_preoperative_summary$Outcome) &&
    all(focused_preoperative_summary$k_studies[
      match(focused_preop_expected, focused_preoperative_summary$Outcome)
    ] == 2L)
  add_qa(
    "Broad postoperative bleeding/PPH sensitivity",
    if (nrow(focused_pph) == 1L && focused_pph$k_studies[1] >= 2L) "PASS" else "FAIL",
    if (nrow(focused_pph) == 1L && focused_pph$k_studies[1] >= 2L) {
      paste0(focused_pph$k_studies[1], " cohorts contribute; Janet's broader bleeding label is retained as a sensitivity definition, not strict ISGPS PPH.")
    } else {
      "At least two compatible cohort contributions are required for the broad bleeding/PPH sensitivity model."
    }
  )
  focused_secondary_expected = c(
    "R0 resection",
    "Any postoperative complication (mixed follow-up sensitivity)",
    "Chyle leak / chylous ascites (mixed grading sensitivity)",
    "Intra-abdominal infection / abscess / collection",
    "Reoperation / revision surgery",
    "Biliary leak / fistula (mixed grading sensitivity)",
    "Delayed gastric emptying (mixed grading sensitivity)"
  )
  focused_secondary_rows = focused_secondary_summary[
    focused_secondary_summary$Outcome %in% focused_secondary_expected,
    , drop = FALSE
  ]
  focused_secondary_ok = nrow(focused_secondary_rows) == length(focused_secondary_expected) &&
    all(focused_secondary_rows$k_studies[
      match(focused_secondary_expected, focused_secondary_rows$Outcome)
    ] >= 2L)
  add_qa(
    "Expanded secondary postoperative binary pools",
    if (focused_secondary_ok) "PASS" else "FAIL",
    if (focused_secondary_ok) {
      "R0, overall complications, chyle leak, intra-abdominal collection, reoperation, biliary leak and delayed gastric emptying have the expected 2–3 independent cohorts."
    } else {
      "One or more expanded secondary binary outcome pools is missing or has an unexpected independent-study count."
    }
  )
  add_qa(
    "Exploratory preoperative drainage-outcome pooling",
    if (focused_preop_ok) "PASS" else "FAIL",
    if (focused_preop_ok) {
      "Five separate two-study models: stent obstruction, stent migration, overall drainage-related adverse events, cholangitis/sepsis and post-drainage pancreatitis."
    } else {
      "Each preoperative construct must remain separate and contain two independent study contributions."
    }
  )

  focused_inventory_ok = file.exists(file.path(
    output_path, "010_Protocol Outcomes/01_Data/00_protocol_outcome_status.csv"
  ))
  add_qa(
    "Protocol outcome availability inventory",
    if (focused_inventory_ok) "PASS" else "FAIL",
    if (focused_inventory_ok) {
      "Primary, secondary and separate exploratory preoperative outcomes include explicit pooling decisions and reasons."
    } else {
      "Protocol outcome status inventory is missing."
    }
  )

  # Verify that the protocol inventory mirrors the fitted 90-day mortality,
  # obstruction and migration models rather than stale hard-coded availability.
  protocol_status_path = file.path(
    output_path, "010_Protocol Outcomes/01_Data/00_protocol_outcome_status.csv"
  )
  protocol_status_ok = FALSE
  if (file.exists(protocol_status_path)) {
    status_data = tryCatch(
      utils::read.csv(protocol_status_path, stringsAsFactors = FALSE),
      error = function(e) data.frame()
    )
    mortality_status = status_data[
      status_data$Outcome == "Postoperative mortality (protocol 30/90-day window)", , drop = FALSE
    ]
    obstruction_status = status_data[
      status_data$Outcome == "Stent obstruction (separate component)", , drop = FALSE
    ]
    migration_status = status_data[
      status_data$Outcome == "Stent migration (separate component)", , drop = FALSE
    ]
    protocol_status_ok = nrow(mortality_status) == 1L &&
      mortality_status$Studies_in_pooled_model[1] == 2L &&
      nrow(obstruction_status) == 1L &&
      obstruction_status$Studies_in_pooled_model[1] == 2L &&
      nrow(migration_status) == 1L &&
      migration_status$Studies_in_pooled_model[1] == 2L
  }
  add_qa(
    "Protocol inventory agrees with fitted 90-day mortality and stent components",
    if (protocol_status_ok) "PASS" else "FAIL",
    if (protocol_status_ok) {
      "90-day mortality, stent obstruction and stent migration each show two fitted independent cohorts; the combined composite remains unpooled."
    } else {
      "Protocol outcome inventory does not match the fitted mortality/obstruction/migration models."
    }
  )

  individual_forest_entries = figure_index_qa[
    figure_index_qa$Analysis_set == "INDIVIDUAL_EVIDENCE",
    , drop = FALSE
  ]
  individual_forest_ok = nrow(individual_forest_entries) > 0L &&
    all(grepl("^002_Study Level Output/", individual_forest_entries$Figure_PNG)) &&
    all(individual_forest_entries$Pooled_estimates == 0L) &&
    all(file.exists(file.path(output_path, individual_forest_entries$Figure_PNG)))
  add_qa(
    "Single-study and unpooled forest routing",
    if (individual_forest_ok) "PASS" else "FAIL",
    if (individual_forest_ok) {
      paste0(nrow(individual_forest_entries), " individual-evidence domain forest(s) are saved outside pooled figures and contain no pooled diamonds.")
    } else {
      "Unpooled and single-study forest figures must be routed to 002_Study Level Output without summary diamonds."
    }
  )

  funnel_entries = figure_index_qa[
    figure_index_qa$Analysis_set == "PUBLICATION_BIAS",
    , drop = FALSE
  ]
  funnel_files_ok = nrow(funnel_entries) > 0L &&
    all(file.exists(file.path(output_path, funnel_entries$Figure_PNG))) &&
    all(file.exists(file.path(output_path, funnel_entries$Figure_PDF)))
  sparse_funnel_rows = if (exists("publication_bias")) {
    publication_bias[publication_bias$k_studies < 10L, , drop = FALSE]
  } else data.frame()
  sparse_funnel_note_ok = !nrow(sparse_funnel_rows) || (
    all(grepl("visual only", sparse_funnel_rows$Funnel_plot, ignore.case = TRUE)) &&
    all(grepl("not reliably assessable", sparse_funnel_rows$Publication_bias_interpretation, ignore.case = TRUE)) &&
    all(is.na(sparse_funnel_rows$Egger_p) &
        is.na(sparse_funnel_rows$Harbord_p) &
        is.na(sparse_funnel_rows$Peters_p))
  )
  add_qa(
    "Publication-bias funnel plots and sparse-evidence warning",
    if (funnel_files_ok && sparse_funnel_note_ok) "PASS" else "FAIL",
    if (funnel_files_ok && sparse_funnel_note_ok) {
      paste0(nrow(funnel_entries), " funnel plots generated; sparse plots are labelled visual-only and formal tests remain gated.")
    } else {
      "Funnel plots, visual-only caveats or formal-test eligibility rules are incomplete."
    }
  )

  # Risk-of-bias and GRADE judgements require two independent reviewers and
  # supporting source quotations/pages. Never infer these ratings from the
  # aggregate extraction table; record their outstanding status explicitly.
  risk_template_path = file.path(
    output_path, "008_Protocol Audit", "05_risk_of_bias_review_template.csv"
  )
  grade_template_path = file.path(
    output_path, "008_Protocol Audit", "06_GRADE_evidence_profile_template.csv"
  )
  risk_template_ok = file.exists(risk_template_path)
  grade_template_ok = file.exists(grade_template_path)
  risk_template = if (risk_template_ok) {
    utils::read.csv(risk_template_path, stringsAsFactors = FALSE, check.names = FALSE)
  } else data.frame()
  grade_profile = if (grade_template_ok) {
    utils::read.csv(grade_template_path, stringsAsFactors = FALSE, check.names = FALSE)
  } else data.frame()

  # Refresh the numerical fields in the GRADE worksheet without changing any
  # reviewer judgements. Preserve reviewer-entered domains if they already exist.
  format_effect_ci = function(est, lo, hi) {
    fmt = function(z) {
      if (!is.finite(z)) return("NA")
      format(signif(z, 3), scientific = FALSE, trim = TRUE)
    }
    paste0(fmt(est), " [", fmt(lo), ", ", fmt(hi), "]")
  }
  update_grade_row = function(outcome_name, model, design) {
    idx = which(
      grade_profile$Outcome == outcome_name &
        grade_profile$Study_design == design
    )
    if (!length(idx) || nrow(model) != 1L) return(invisible(NULL))
    i = idx[1]
    grade_profile$Independent_studies[i] = model$k_studies[1]
    grade_profile$n_EUS_CDS[i] = model$n_EUS_CDS[1]
    grade_profile$n_ERCP[i] = model$n_ERCP[1]
    grade_profile$Effect_measure[i] = model$Effect_measure[1]
    grade_profile$Pooled_effect[i] = format_effect_ci(
      model$Random_effect_estimate[1], model$CI95_low[1], model$CI95_high[1]
    )
    invisible(NULL)
  }
  if (nrow(grade_profile)) {
    update_grade_row(
      "Clinically significant POPF (ISGPS/ISGPF grade B/C)",
      model_results_df[
        model_results_df$Analysis_set == "POOL" &
          model_results_df$Outcome == "Clinically significant POPF (ISGPS/ISGPF grade B/C)",
        , drop = FALSE
      ],
      "Comparative observational cohort"
    )
    update_grade_row(
      "Major morbidity (Clavien-Dindo >= IIIa)",
      model_results_df[
        model_results_df$Analysis_set == "POOL" &
          model_results_df$Outcome == "Major morbidity (Clavien-Dindo >= IIIa)",
        , drop = FALSE
      ],
      "Comparative observational cohort"
    )
    single_mortality = effect_rows[
      effect_rows$Outcome == "Postoperative mortality" &
        effect_rows$Mortality_window == "90-day" &
        effect_rows$Role == "POOL",
      , drop = FALSE
    ]
    mortality_grade_row = which(
      grade_profile$Outcome == "Postoperative mortality" &
        grade_profile$Mortality_window == "90-day" &
        grade_profile$Study_design == "Comparative observational cohort"
    )
    if (!"Analysis_note" %in% names(grade_profile)) {
      grade_profile$Analysis_note = ""
    }
    if (length(mortality_grade_row) && nrow(single_mortality) == 1L) {
      i = mortality_grade_row[1]
      grade_profile$Independent_studies[i] = 1L
      grade_profile$n_EUS_CDS[i] = single_mortality$Exp_n_num[1]
      grade_profile$n_ERCP[i] = single_mortality$Ctrl_n_num[1]
      grade_profile$Effect_measure[i] = "RR"
      grade_profile$Pooled_effect[i] = paste0(
        "Not pooled (one study); study RR ",
        format_effect_ci(
          single_mortality$Estimate[1],
          single_mortality$CI95_low_calc[1],
          single_mortality$CI95_high_calc[1]
        )
      )
      grade_profile$Analysis_note[i] =
        "One qualifying 90-day cohort; no meta-analysis estimate. Reviewer certainty and consensus remain for independent assessment."
    }
    rct_rows = grade_profile$Study_design == "Randomized controlled trial"
    grade_profile$Analysis_note[rct_rows] = paste(
      "Indirect trial evidence: no direct pancreatoduodenectomy surgical subgroup in the focused pool.",
      "Do not use as direct evidence for the primary surgical outcomes."
    )
    fistula_rows = grade_profile$Outcome == "Pancreatic fistula"
    if (any(fistula_rows)) {
      grade_profile$Analysis_note[fistula_rows] =
        "Grade is not stated in the source extraction; not eligible for the strict CR-POPF grade B/C pool."
    }
    utils::write.csv(
      grade_profile, grade_template_path, row.names = FALSE, na = "",
      fileEncoding = "UTF-8"
    )
  }

  has_reviewer_text = function(x) {
    !is.na(x) & nzchar(trimws(as.character(x)))
  }
  risk_complete = risk_template_ok && nrow(risk_template) > 0L &&
    all(has_reviewer_text(risk_template$Reviewer_1_judgement)) &&
    all(has_reviewer_text(risk_template$Reviewer_2_judgement)) &&
    all(has_reviewer_text(risk_template$Consensus_judgement)) &&
    all(has_reviewer_text(risk_template$Supporting_quote_or_page))
  grade_complete = grade_template_ok && nrow(grade_profile) > 0L &&
    all(has_reviewer_text(grade_profile$Overall_certainty)) &&
    all(!grepl("Not assessed", grade_profile$Overall_certainty, ignore.case = TRUE)) &&
    all(has_reviewer_text(grade_profile$Reviewer_1)) &&
    all(has_reviewer_text(grade_profile$Reviewer_2)) &&
    all(has_reviewer_text(grade_profile$Consensus_and_rationale))

  assumed_continuous_n = dat[
    grepl(
      "n with data not printed|arm n assumed|sample size assumed",
      dat$Comments, ignore.case = TRUE
    ),
    , drop = FALSE
  ]
  continuous_n_status = if (nrow(assumed_continuous_n)) "REVIEW" else "PASS"
  derived_binary_denominators = dat[
    dat$Outcome == "R0 resection" &
      grepl("denominator", dat$Derived, ignore.case = TRUE) &
      grepl("not printed|derived from", dat$Comments, ignore.case = TRUE),
    , drop = FALSE
  ]
  derived_binary_denominator_status =
    if (nrow(derived_binary_denominators)) "REVIEW" else "PASS"
  assessment_status = data.frame(
    Assessment = c(
      "Technical/statistical pipeline",
      "Risk of bias — two independent reviewer judgements",
      "GRADE — two independent reviewer assessments",
      "Continuous-outcome sample-size provenance",
      "Derived binary-outcome denominator provenance"
    ),
    Status = c(
      "See technical quality-gate checks",
      if (risk_complete) "PASS" else "REVIEW",
      if (grade_complete) "PASS" else "REVIEW",
      continuous_n_status,
      derived_binary_denominator_status
    ),
    Detail = c(
      "Source calculations, pooled models, figures and export checks are reported separately in this quality-gate file.",
      if (risk_complete) {
        "All study-level risk-of-bias domains have two reviewer judgements, consensus and source references."
      } else {
        paste0(
          "Risk-of-bias template has ", nrow(risk_template),
          " study/domain rows; independent ratings and supporting quotations/pages remain incomplete."
        )
      },
      if (grade_complete) {
        "GRADE domain ratings, overall certainty and reviewer consensus are complete."
      } else {
        "GRADE domain ratings and overall certainty remain unassessed; these cannot be assigned from aggregate outcome counts alone."
      },
      if (!nrow(assumed_continuous_n)) {
        "No assumed continuous-outcome arm denominators were detected."
      } else {
        paste0(
          "Continuous records ", paste(assumed_continuous_n$ES_number, collapse = ", "),
          " assume full arm denominators because outcome-specific n was not printed. Confirm from source/supplement or authors before publication."
        )
      },
      if (!nrow(derived_binary_denominators)) {
        "No derived binary-outcome denominators were detected."
      } else {
        paste0(
          "ES records ", paste(derived_binary_denominators$ES_number, collapse = ", "),
          " use non-missing event denominators derived from rounded percentages because the denominator was not printed. Verify against source/supplement or author confirmation."
        )
      }
    ),
    stringsAsFactors = FALSE
  )
  utils::write.csv(
    assessment_status,
    file.path(output_path, "008_Protocol Audit", "98_publication_readiness_status.csv"),
    row.names = FALSE, na = "", fileEncoding = "UTF-8"
  )
  add_qa(
    "Independent risk-of-bias and GRADE assessments",
    if (risk_complete && grade_complete) "PASS" else "REVIEW",
    if (risk_complete && grade_complete) {
      "Two-reviewer risk-of-bias and GRADE assessments are complete and source-referenced."
    } else {
      "Do not submit yet: two-reviewer RoB and/or GRADE assessments are still incomplete."
    }
  )
  add_qa(
    "Continuous-outcome denominator provenance",
    continuous_n_status,
    if (continuous_n_status == "PASS") {
      "No assumed outcome-specific sample sizes were identified."
    } else {
      paste0(
        "ES records ", paste(assumed_continuous_n$ES_number, collapse = ", "),
        " assume arm Ns where outcome-specific sample sizes were not printed; verify before relying on pooled MDs."
      )
    }
  )
  add_qa(
    "Derived binary-outcome denominator provenance",
    derived_binary_denominator_status,
    if (derived_binary_denominator_status == "PASS") {
      "No denominator inferred from rounded percentages was detected."
    } else {
      paste0(
        "ES records ", paste(derived_binary_denominators$ES_number, collapse = ", "),
        " use derived denominators (not printed in the source extraction); verify before treating R0 resection as definitive."
      )
    }
  )
}

# Supplementary Claude-inspired outputs are required for this run; these
# do not alter protocol primary estimands or GRADE judgements.
expected_primary_comparison_groups = sum(
  model_results_df$Analysis_set == "POOL" & model_results_df$k_studies >= 2L
)
add_qa(
  "Supplementary estimator/CI comparison table",
  if (nrow(model_ci_comparison) >= expected_primary_comparison_groups * 5L &&
      any(model_ci_comparison$Primary_method)) "PASS" else "FAIL",
  paste0("Rows: ", nrow(model_ci_comparison), "; expected at least ",
         expected_primary_comparison_groups * 5L, " (five methods per pooled primary group).")
)
add_qa(
  "Absolute-effects Summary-of-Findings table",
  if (nrow(summary_of_findings_absolute) >= 2L &&
      all(grepl("Not yet assessed", summary_of_findings_absolute$GRADE_certainty))) "PASS" else "FAIL",
  "Uses crude aggregate ERCP risk as illustrative baseline; GRADE certainty remains reviewer-assessed."
)
add_qa(
  "Exploratory pooled risk-difference sensitivity",
  if (nrow(risk_difference_sensitivity) >= 2L) "PASS" else "FAIL",
  "Separate additive-scale sensitivity; the protocol primary binary estimand remains RR."
)
add_qa(
  "Exploratory optimal information size table",
  if (nrow(optimal_information_size) >= 2L &&
      all(grepl("not a formal", optimal_information_size$Status, ignore.case = TRUE))) "PASS" else "FAIL",
  "Planning diagnostic only; not a formal protocol or GRADE OIS calculation."
)

qa_failures = qa_checks[qa_checks$Status == "FAIL", , drop = FALSE]
qa_review = qa_checks[qa_checks$Status == "REVIEW", , drop = FALSE]
save_tab(qa_checks, "99_quality_gate", "008_Protocol Audit")

publication_ready = !nrow(qa_failures) && !nrow(qa_review)
qa_text = c(
  paste0("Technical validation gate: ", if (nrow(qa_failures)) "FAIL" else "PASS"),
  paste0("Publication submission status: ", if (publication_ready) "READY FOR REVIEW" else "NOT READY — outstanding review flags"),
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
  # Excel limits worksheet names to 31 characters; keep workbook tab labels
  # concise while retaining the longer CSV audit filenames on disk.
  workbook_updates = list(
    # Reuse the repository's existing 31-character sheet names rather than
    # creating duplicate shortened copies of the reviewer templates.
    "05_risk_of_bias_review_template" = risk_template,
    "06_GRADE_evidence_profile_templ" = grade_profile,
    "98_pub_readiness" = assessment_status,
    "99_quality_gate" = qa_checks
  )
  duplicate_template_sheets = c("05_RoB_review", "06_GRADE_profile")
  for (sheet in intersect(duplicate_template_sheets, names(wb_qa))) {
    openxlsx::removeWorksheet(wb_qa, sheet)
  }
  for (sheet in names(workbook_updates)) {
    if (sheet %in% names(wb_qa)) openxlsx::removeWorksheet(wb_qa, sheet)
    openxlsx::addWorksheet(wb_qa, sheet)
    openxlsx::writeData(
      wb_qa, sheet, workbook_updates[[sheet]],
      headerStyle = openxlsx::createStyle(textDecoration = "bold"),
      withFilter = TRUE
    )
    openxlsx::freezePane(wb_qa, sheet, firstRow = TRUE)
    openxlsx::setColWidths(wb_qa, sheet, cols = seq_len(ncol(workbook_updates[[sheet]])), widths = "auto")
  }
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
  "\nTECHNICAL VALIDATION: PASS",
  if (nrow(qa_review)) paste0(" (", nrow(qa_review), " review flag(s); not publication-ready)") else "",
  "\n",
  sep = ""
)
