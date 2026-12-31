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
# from a comparative resected-PD cohort. This is a separate sensitivity lane:
# it may include both POOL and SENS records, but never changes the strict
# primary pool. Tyberg's provisional 17/31 subgroup data are admitted here
# only as sensitivity evidence until source-level cohort flow is confirmed.
# Grade-uncertain records remain explicitly labelled as broad reported POPF.
broad_popf_data = effect_rows[
  grepl("pancreatic fistula|cr[- ]?popf|popf", tolower(paste(effect_rows$Outcome_source,
      effect_rows$Outcome)), perl = TRUE) &
    (
      effect_rows$Role == "POOL" |
        (effect_rows$Study == "Tyberg 2023" &
           effect_rows$ES_number_num == 129L & effect_rows$Role == "SENS")
    ) &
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

# Broad mortality sensitivity: retain every extractable postoperative-death
# comparison in the surgical cohort, regardless of the reported follow-up
# window. This is explicitly separate from the protocol-compatible 30/90-day
# endpoint and must be interpreted as a mixed-follow-up sensitivity analysis.
broad_mortality_data = effect_rows[
  effect_rows$Outcome == "Postoperative mortality" &
    effect_rows$Role == "POOL" &
    effect_rows$Data_type == "binary" &
    effect_rows$Analysis_measure == "RR" &
    effect_rows$Study_design == "Comparative observational cohort",
  , drop = FALSE
]
if (nrow(broad_mortality_data)) {
  broad_mortality_data$Outcome = "Postoperative mortality (mixed reported follow-up)"
  broad_mortality_data$Definition_label =
    "Mixed follow-up: in-hospital, unspecified, and 90-day"
  broad_mortality_data$Protocol_category = "Main — mixed-follow-up sensitivity"
  broad_mortality_data$Mortality_window = "Mixed follow-up"
  broad_mortality_data$Definition_signature = paste(
    "binary", "All reported postoperative mortality",
    "Mixed follow-up: in-hospital, unspecified, and 90-day",
    "Main — mixed-follow-up sensitivity", "Mixed follow-up",
    sep = " || "
  )
  broad_mortality_data$Pool_compatibility_key = paste(
    broad_mortality_data$Outcome, broad_mortality_data$Definition_signature,
    broad_mortality_data$Study_design, sep = " || "
  )
  broad_mortality_data$Comparability_caution = TRUE
}
if (nrow(broad_mortality_data) &&
    dplyr::n_distinct(broad_mortality_data$Study) != nrow(broad_mortality_data)) {
  stop("Broad mortality sensitivity contains more than one record per study.", call. = FALSE)
}

# Protocol-focused secondary outcomes are harmonised only where the event
# concept or measurement unit is defensibly comparable. Each binary study is
# represented as events / total in both arms (the complementary no-event cells
# are exported in the focused 2x2 table). Mixed grading or follow-up is
# explicitly labelled as a sensitivity analysis rather than strict grade B/C.
focus_pool_rows = function(mask) {
  out = effect_rows[
    mask &
      effect_rows$Role == "POOL" &
      effect_rows$Study_design == "Comparative observational cohort" &
      effect_rows$Numeric_meta_eligible,
    , drop = FALSE
  ]
  out
}
harmonise_focus_rows = function(x, outcome, definition, caution = FALSE) {
  if (!nrow(x)) return(x)
  x$Outcome = outcome
  x$Definition_label = definition
  x$Protocol_category = "Additional — protocol-focused harmonisation"
  x$Mortality_window = "not applicable"
  x$Definition_signature = paste(
    x$Data_type, definition, "Protocol-focused compatible outcome",
    "not applicable", "not applicable", sep = " || "
  )
  x$Pool_compatibility_key = paste(
    x$Outcome, x$Definition_signature, x$Study_design, sep = " || "
  )
  x$Outcome_definition_scope = definition
  x$Outcome_harmonization_rule = paste(
    "Protocol-focused harmonisation; source-level event counts retained."
  )
  x$Protocol_meta_eligible = TRUE
  x$Role = "POOL"
  if (caution) x$Comparability_caution = TRUE
  x
}

focused_secondary_data = dplyr::bind_rows(
  harmonise_focus_rows(
    focus_pool_rows(effect_rows$Outcome == "R0 resection"),
    "R0 resection", "R0 resection; denominator may be derived from non-missing cases"
  ),
  harmonise_focus_rows(
    focus_pool_rows(effect_rows$Outcome == "Reoperation / revision surgery"),
    "Reoperation / revision surgery", "Reoperation / revision surgery; source labels harmonised"
  ),
  harmonise_focus_rows(
    focus_pool_rows(effect_rows$Outcome == "Intra-abdominal infection or collection"),
    "Intra-abdominal infection / abscess / collection",
    "Broad intra-abdominal infection or collection", caution = TRUE
  ),
  harmonise_focus_rows(
    focus_pool_rows(effect_rows$Outcome == "Any postoperative complication"),
    "Any postoperative complication (mixed follow-up sensitivity)",
    "Any Clavien-Dindo grade I-V complication; follow-up varies between 30 and 90 days",
    caution = TRUE
  ),
  harmonise_focus_rows(
    focus_pool_rows(grepl(
      "bile leak|biliary leak|biliary fistula",
      tolower(paste(effect_rows$Outcome_source, effect_rows$Outcome)), perl = TRUE
    )),
    "Biliary leak / fistula (mixed grading sensitivity)",
    "Reported biliary leak or fistula; grade B/C not confirmed in every study",
    caution = TRUE
  ),
  harmonise_focus_rows(
    focus_pool_rows(grepl(
      "delayed gastric emptying",
      tolower(paste(effect_rows$Outcome_source, effect_rows$Outcome)), perl = TRUE
    )),
    "Delayed gastric emptying (mixed grading sensitivity)",
    "Reported delayed gastric emptying; grade B/C not confirmed in every study",
    caution = TRUE
  ),
  harmonise_focus_rows(
    focus_pool_rows(grepl(
      "post-pancreatectomy haemorrhage|post-pancreatectomy hemorrhage",
      tolower(paste(effect_rows$Outcome_source, effect_rows$Outcome)), perl = TRUE
    )),
    "Post-pancreatectomy haemorrhage (mixed grading sensitivity)",
    "Reported post-pancreatectomy haemorrhage; grade B/C not confirmed in every study",
    caution = TRUE
  ),
  harmonise_focus_rows(
    focus_pool_rows(grepl(
      "chyle leak|chylous ascites",
      tolower(paste(effect_rows$Outcome_source, effect_rows$Outcome)), perl = TRUE
    )),
    "Chyle leak / chylous ascites (mixed grading sensitivity)",
    "Reported chyle leak or chylous ascites; grading is not comparable",
    caution = TRUE
  ),
  harmonise_focus_rows(
    focus_pool_rows(grepl(
      "post-pancreatectomy haemorrhage|post-pancreatectomy hemorrhage|bleeding",
      tolower(paste(effect_rows$Outcome_source, effect_rows$Outcome)), perl = TRUE
    ) & effect_rows$Protocol_category == "Additional: postoperative"),
    "Postoperative bleeding / PPH (broad sensitivity)",
    "Reported postoperative bleeding; ISGPS PPH grade B/C is confirmed in one cohort; broader bleeding definitions in the others",
    caution = TRUE
  ),
  harmonise_focus_rows(
    focus_pool_rows(grepl(
      "length of .*stay|hospital stay",
      tolower(paste(effect_rows$Outcome_source, effect_rows$Outcome)), perl = TRUE
    )),
    "Hospital length of stay (days; mixed reporting)",
    "Hospital/postoperative stay; mean/CI or median/IQR summaries converted; outcome-specific arm sample sizes assumed where unreported",
    caution = TRUE
  ),
  harmonise_focus_rows(
    focus_pool_rows(effect_rows$Outcome == "Operative time (min)"),
    "Operative time (minutes)", "Operative time; minutes; mean/SD estimated where required",
    caution = TRUE
  ),
  harmonise_focus_rows(
    focus_pool_rows(effect_rows$Outcome == "Blood loss (mL)"),
    "Intraoperative blood loss (mL)", "Blood loss; mL; mean/SD estimated where required",
    caution = TRUE
  )
)
if (nrow(focused_secondary_data)) {
  duplicate_focus = focused_secondary_data %>%
    dplyr::count(Outcome, Study, name = "Records") %>%
    dplyr::filter(Records > 1L)
  if (nrow(duplicate_focus)) {
    stop(
      "Protocol-focused secondary outcome contains repeated study rows: ",
      paste(paste(duplicate_focus$Outcome, duplicate_focus$Study, sep = " / "), collapse = "; "),
      call. = FALSE
    )
  }
}

# Preoperative drainage-related outcomes are synthesised in a separate
# exploratory lane. They are not mixed into postoperative morbidity models.
# Broad composites retain each source's reported definition and are labelled
# as sensitivity analyses; the three outcome constructs remain separate.
focused_preoperative_data = dplyr::bind_rows(
  harmonise_focus_rows(
    focus_pool_rows(effect_rows$Outcome == "Stent obstruction before surgery"),
    "Stent obstruction before surgery",
    "Stent obstruction only; migration remains separate because patient-level overlap is unavailable",
    caution = TRUE
  ),
  harmonise_focus_rows(
    focus_pool_rows(effect_rows$Outcome == "Stent migration before surgery"),
    "Stent migration before surgery",
    "Migration component only; obstruction is analysed separately because patient-level overlap is unavailable",
    caution = TRUE
  ),
  harmonise_focus_rows(
    focus_pool_rows(effect_rows$Outcome %in% c(
      "Overall endoscopic complications",
      "Preoperative (drainage-related) adverse events"
    )),
    "Preoperative drainage-related adverse events (broad composite)",
    "Study-defined endoscopic/preoperative adverse-event composite; components differ by cohort",
    caution = TRUE
  ),
  harmonise_focus_rows(
    focus_pool_rows(grepl(
      "cholangitis before surgery",
      tolower(paste(effect_rows$Outcome_source, effect_rows$Outcome)), perl = TRUE
    )),
    "Preoperative cholangitis / sepsis",
    "Cholangitis before surgery; sepsis is included in the Janet 2023 definition",
    caution = TRUE
  ),
  harmonise_focus_rows(
    focus_pool_rows(grepl(
      "pancreatitis",
      tolower(paste(effect_rows$Outcome_source, effect_rows$Outcome)), perl = TRUE
    ) & effect_rows$Protocol_category == "Exploratory (not in amended list)"),
    "Post-drainage pancreatitis",
    "Acute pancreatitis reported after biliary drainage and before surgery",
    caution = TRUE
  )
)
if (nrow(focused_preoperative_data)) {
  duplicate_preop = focused_preoperative_data %>%
    dplyr::count(Outcome, Study, name = "Records") %>%
    dplyr::filter(Records > 1L)
  if (nrow(duplicate_preop)) {
    stop(
      "Focused preoperative outcome contains repeated study rows: ",
      paste(paste(duplicate_preop$Outcome, duplicate_preop$Study, sep = " / "), collapse = "; "),
      call. = FALSE
    )
  }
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
  make_model_plan(broad_mortality_data, "BROAD_MORTALITY"),
  make_model_plan(focused_secondary_data, "FOCUSED_SECONDARY"),
  make_model_plan(focused_preoperative_data, "FOCUSED_PREOPERATIVE"),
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
broad_mortality_record_match = dat$ES_number %in% broad_mortality_data$ES_number
focused_secondary_record_match = dat$ES_number %in% focused_secondary_data$ES_number
focused_preoperative_record_match = dat$ES_number %in% focused_preoperative_data$ES_number
pooling_audit_data = dat
pooling_audit_data$Broad_POPF_sensitivity_candidate = broad_popf_record_match
pooling_audit_data$Broad_POPF_sensitivity_definition = ifelse(
  broad_popf_record_match,
  paste("Reported POPF; source definition:", dat$Definition_label),
  ""
)
pooling_audit_data$Broad_mortality_sensitivity_candidate = broad_mortality_record_match
pooling_audit_data$Broad_mortality_sensitivity_definition = ifelse(
  broad_mortality_record_match,
  paste("All reported postoperative mortality; follow-up:", dat$Mortality_window),
  ""
)
pooling_audit_data$Focused_secondary_candidate = focused_secondary_record_match
pooling_audit_data$Focused_secondary_definition = ifelse(
  focused_secondary_record_match,
  paste("Protocol-focused secondary harmonisation:", dat$Outcome),
  ""
)
pooling_audit_data$Focused_preoperative_candidate = focused_preoperative_record_match
pooling_audit_data$Focused_preoperative_definition = ifelse(
  focused_preoperative_record_match,
  paste("Focused preoperative exploratory harmonisation:", dat$Outcome),
  ""
)
pooling_record_audit = pooling_audit_data %>%
  dplyr::mutate(
    Pooling_lane = dplyr::case_when(
      !Numeric_meta_eligible ~ "Not meta-analysis eligible",
      broad_mortality_record_match ~ "BROAD_MORTALITY — mixed follow-up sensitivity",
      focused_secondary_record_match ~ "FOCUSED_SECONDARY — protocol outcome harmonisation",
      focused_preoperative_record_match ~ "FOCUSED_PREOPERATIVE — exploratory drainage outcome",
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
      broad_mortality_record_match ~ paste(
        "Included only in a separately labelled sensitivity estimate because follow-up varies:",
        Mortality_window
      ),
      focused_secondary_record_match ~ "Included in the protocol-focused secondary synthesis after harmonising the comparable outcome construct.",
      focused_preoperative_record_match ~ "Included only in a separate exploratory preoperative synthesis; definitions and cohort selection are explicitly cautioned.",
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
    Broad_mortality_sensitivity_candidate, Broad_mortality_sensitivity_definition,
    Focused_secondary_candidate, Focused_secondary_definition,
    Focused_preoperative_candidate, Focused_preoperative_definition,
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
run_lane("BROAD_MORTALITY", broad_mortality_data)
run_lane("FOCUSED_SECONDARY", focused_secondary_data)
run_lane("FOCUSED_PREOPERATIVE", focused_preoperative_data)
run_lane("POOL_NO_DERIVED", no_derived_data)
run_lane("POOL_STRICT", strict_data)
run_lane("POOL_NO_MEDIAN_CONVERSION", no_median_data)
