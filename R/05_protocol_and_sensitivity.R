# =============================================================================
# PROTOCOL + SENSITIVITY LANES
# This module is sourced by Tai_Analyze.R in the documented execution order.
# Keep analysis logic here; do not execute this file independently.
# =============================================================================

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
