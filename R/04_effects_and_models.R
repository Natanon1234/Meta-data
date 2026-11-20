# =============================================================================
# EFFECTS + MODELS
# This module is sourced by Tai_Analyze.R in the documented execution order.
# Keep analysis logic here; do not execute this file independently.
# =============================================================================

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
  # Sparse evidence is retained but explicitly flagged in the exported model results.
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
pooling_quality_results = list()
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
      Inference_warning = if (k < 3L) "Very small evidence base (<3 independent studies): pooled inference and heterogeneity estimates are unstable; prediction interval not reported." else if (k < 5L) "Small evidence base (<5 independent studies): pooled inference and heterogeneity estimates should be interpreted cautiously." else "",
      Pooling_quality = if (any(x$Comparability_caution)) "CAUTION: source comparability caveat present" else if (any(x$Derived_flag)) "CAUTION: derived values present" else if (any(x$Median_conversion_flag)) "CAUTION: median/IQR or range conversion present" else "No flagged extraction caveat",
      stringsAsFactors = FALSE
    )

    pooling_quality_results[[length(pooling_quality_results) + 1L]] <<- data.frame(
      Analysis_set = lane, Outcome = x$Outcome[1], Definition_label = x$Definition_label[1],
      Protocol_category = x$Protocol_category[1], Study_design = x$Study_design[1], Effect_measure = measure,
      Independent_studies = k, Extraction_records = nrow(x), Duplicate_study_rows = anyDuplicated(x$Study) > 0L,
      Derived_records = sum(x$Derived_flag), Median_conversion_records = sum(x$Median_conversion_flag),
      Comparability_caution_records = sum(x$Comparability_caution), Tau2_REML = extract_value(fit, "tau2"),
      I2_pct = extract_value(fit, "I2"), Q_p = extract_value(fit, "pval.Q"),
      Inference_warning = if (k < 3L) "Very small evidence base (<3 independent studies)" else if (k < 5L) "Small evidence base (<5 independent studies)" else "",
      Pooling_decision = "Random-effects model fitted", stringsAsFactors = FALSE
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
