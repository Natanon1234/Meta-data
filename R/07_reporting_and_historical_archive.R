# =============================================================================
# REPORTING + HISTORICAL ARCHIVE
# This module is sourced by Tai_Analyze.R in the documented execution order.
# Keep analysis logic here; do not execute this file independently.
# =============================================================================

# Publication-bias diagnostics are deliberately gated by evidence size; the
# pipeline does not manufacture asymmetry tests for sparse primary pools.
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

# ---- Supplementary robustness and absolute-effects outputs ----------------
# Selected Claude-analysis features are supplementary; registered primary
# inference remains REML with the modified/ad hoc Hartung-Knapp confidence interval.
model_ci_comparison_rows = list()
primary_model_rows = model_results_df[
  model_results_df$Analysis_set == "POOL" & model_results_df$k_studies >= 2L,
  , drop = FALSE
]
same_scalar = function(x, value) {
  if (length(value) == 0L || is.na(value[1])) is.na(x) else !is.na(x) & x == value[1]
}
for (i in seq_len(nrow(primary_model_rows))) {
  g = primary_model_rows[i, , drop = FALSE]
  z = pool_data[
    pool_data$Outcome == g$Outcome[1] &
      pool_data$Definition_signature == g$Definition_signature[1] &
      pool_data$Study_design == g$Study_design[1] &
      pool_data$Protocol_category == g$Protocol_category[1] &
      same_scalar(pool_data$Mortality_window, g$Mortality_window[1]),
    , drop = FALSE
  ]
  z = order_studies(z)
  if (nrow(z) < 2L || anyDuplicated(z$Study) ||
      length(unique(z$Analysis_measure)) != 1L) next
  measure = g$Effect_measure[1]
  add_model_comparison = function(label, estimate, lower, upper, status = "Fitted") {
    model_ci_comparison_rows[[length(model_ci_comparison_rows) + 1L]] <<- data.frame(
      Outcome = g$Outcome[1], Definition_label = g$Definition_label[1],
      Protocol_category = g$Protocol_category[1], Study_design = g$Study_design[1],
      Mortality_window = g$Mortality_window[1], Effect_measure = measure,
      k_studies = g$k_studies[1], Method = label,
      Estimate = estimate, CI95_low = lower, CI95_high = upper,
      Status = status,
      Primary_method = identical(label, "REML + modified Hartung-Knapp (primary)"),
      stringsAsFactors = FALSE
    )
  }
  add_model_comparison(
    "REML + modified Hartung-Knapp (primary)",
    g$Random_effect_estimate[1], g$CI95_low[1], g$CI95_high[1]
  )
  fit_alt = function(method, test) {
    tryCatch(
      metafor::rma.uni(yi = z$TE, vi = z$Variance, method = method, test = test),
      error = function(e) e
    )
  }
  alternatives = list(
    "REML + unmodified Hartung-Knapp" = fit_alt("REML", "knha"),
    "REML + Wald" = fit_alt("REML", "z"),
    "DerSimonian-Laird + modified Hartung-Knapp" = fit_alt("DL", "adhoc"),
    "Common-effect inverse-variance" = fit_alt("EE", "z")
  )
  for (label in names(alternatives)) {
    fit = alternatives[[label]]
    if (inherits(fit, "error")) {
      add_model_comparison(label, NA_real_, NA_real_, NA_real_,
                           paste("Not fitted:", conditionMessage(fit)))
    } else {
      natural = function(value) to_natural(as.numeric(value[1]), measure)
      add_model_comparison(label, natural(fit$b), natural(fit$ci.lb), natural(fit$ci.ub))
    }
  }
}
model_ci_comparison = if (length(model_ci_comparison_rows)) {
  do.call(rbind, model_ci_comparison_rows)
} else {
  data.frame()
}
save_tab(model_ci_comparison, "17_model_CI_comparison", "007_Additional")

# Illustrative absolute effects for the three protocol primary adverse outcomes.
# The ERCP baseline is the crude aggregate event rate in included ERCP arms;
# transformed EUS-CDS risks are not adjusted or standardized. GRADE certainty
# remains reviewer-led and is not inferred from these calculations.
sof_inputs = primary_summary[
  primary_summary$Protocol_category == "Main" &
    primary_summary$Effect_measure == "RR" &
    primary_summary$Outcome %in% c(
      "Clinically significant POPF (ISGPS/ISGPF grade B/C)",
      "Major morbidity (Clavien-Dindo >= IIIa)",
      "Postoperative mortality"
    ),
  , drop = FALSE
]
summary_of_findings_absolute = if (nrow(sof_inputs)) {
  do.call(rbind, lapply(seq_len(nrow(sof_inputs)), function(i) {
    g = sof_inputs[i, , drop = FALSE]
    baseline = if (is.finite(g$events_ERCP[1]) && is.finite(g$n_ERCP[1]) &&
                    g$n_ERCP[1] > 0) g$events_ERCP[1] / g$n_ERCP[1] else NA_real_
    clamp = function(x) pmin(1, pmax(0, x))
    eus = clamp(baseline * g$Random_effect_estimate[1])
    eus_low = clamp(baseline * g$CI95_low[1])
    eus_high = clamp(baseline * g$CI95_high[1])
    rd = (eus - baseline) * 1000
    rd_low = (eus_low - baseline) * 1000
    rd_high = (eus_high - baseline) * 1000
    data.frame(
      Outcome = g$Outcome[1], k_studies = g$k_studies[1],
      Participants_EUS_CDS = g$n_EUS_CDS[1], Participants_ERCP = g$n_ERCP[1],
      ERCP_events = g$events_ERCP[1], EUS_CDS_events = g$events_EUS_CDS[1],
      RR = g$Random_effect_estimate[1],
      RR_CI95_low = g$CI95_low[1], RR_CI95_high = g$CI95_high[1],
      ERCP_crude_baseline_per_1000 = round(1000 * baseline),
      EUS_CDS_expected_per_1000 = round(1000 * eus),
      EUS_CDS_expected_95CI_per_1000 = sprintf("[%s, %s]", round(1000 * eus_low), round(1000 * eus_high)),
      Difference_EUS_minus_ERCP_per_1000 = round(rd),
      Difference_95CI_per_1000 = sprintf("[%s, %s]", round(rd_low), round(rd_high)),
      Absolute_effect_basis = "Crude aggregate ERCP event risk multiplied by pooled RR; illustrative, unadjusted",
      GRADE_certainty = "Not yet assessed by independent reviewers",
      stringsAsFactors = FALSE
    )
  }))
} else {
  data.frame()
}
save_tab(summary_of_findings_absolute, "18_summary_findings_abs_effect", "006_Summary")

# Additive-scale pooled risk difference is a separate sensitivity, not a
# replacement for the protocol's primary risk ratio.
risk_difference_rows = list()
for (ii in split(seq_len(nrow(pool_data)), analysis_key(pool_data))) {
  z = order_studies(pool_data[ii, , drop = FALSE])
  if (unique(z$Analysis_measure)[1] != "RR" ||
      unique(z$Protocol_category)[1] != "Main" ||
      length(unique(z$Study)) < 2L || anyDuplicated(z$Study)) next
  rd_es = tryCatch(
    metafor::escalc(
      measure = "RD",
      ai = z$Exp_value_num, n1i = z$Exp_n_num,
      ci = z$Ctrl_value_num, n2i = z$Ctrl_n_num
    ),
    error = function(e) NULL
  )
  if (is.null(rd_es) || any(!is.finite(rd_es$yi)) || any(!is.finite(rd_es$vi))) next
  rd_fit = tryCatch(
    metafor::rma.uni(yi = rd_es$yi, vi = rd_es$vi, method = "REML", test = "adhoc"),
    error = function(e) NULL
  )
  if (is.null(rd_fit)) next
  risk_difference_rows[[length(risk_difference_rows) + 1L]] = data.frame(
    Outcome = z$Outcome[1], Definition_label = z$Definition_label[1],
    k_studies = length(unique(z$Study)),
    Risk_difference = as.numeric(rd_fit$b[1, 1]),
    CI95_low = as.numeric(rd_fit$ci.lb), CI95_high = as.numeric(rd_fit$ci.ub),
    Difference_per_1000 = round(1000 * as.numeric(rd_fit$b[1, 1])),
    Difference_95CI_per_1000 = sprintf("[%s, %s]",
                                       round(1000 * as.numeric(rd_fit$ci.lb)),
                                       round(1000 * as.numeric(rd_fit$ci.ub))),
    Method = "REML random effects; modified Hartung-Knapp; exploratory",
    Interpretation = "Negative values indicate fewer events with EUS-CDS",
    stringsAsFactors = FALSE
  )
}
risk_difference_sensitivity = if (length(risk_difference_rows)) {
  do.call(rbind, risk_difference_rows)
} else {
  data.frame()
}
save_tab(risk_difference_sensitivity, "19_exploratory_RD_sensitivity", "007_Additional")

# Exploratory information-size diagnostic: 80% power to detect a 25% relative
# risk reduction from crude ERCP risk, alpha 0.05 two-sided. Not a formal GRADE
# OIS calculation and not used to rate imprecision or certainty.
ois_inputs = sof_inputs
optimal_information_size = if (nrow(ois_inputs)) {
  do.call(rbind, lapply(seq_len(nrow(ois_inputs)), function(i) {
    g = ois_inputs[i, , drop = FALSE]
    p_control = if (is.finite(g$events_ERCP[1]) && is.finite(g$n_ERCP[1]) &&
                    g$n_ERCP[1] > 0) g$events_ERCP[1] / g$n_ERCP[1] else NA_real_
    test = if (is.finite(p_control) && p_control > 0 && p_control < 1) {
      tryCatch(
        stats::power.prop.test(
          p1 = p_control, p2 = p_control * 0.75,
          power = 0.80, sig.level = 0.05, alternative = "two.sided"
        ),
        error = function(e) NULL
      )
    } else NULL
    ois_per_arm = if (is.null(test)) NA_real_ else ceiling(test$n)
    ois_total = if (is.na(ois_per_arm)) NA_real_ else 2 * ois_per_arm
    available = g$n_EUS_CDS[1] + g$n_ERCP[1]
    data.frame(
      Outcome = g$Outcome[1], k_studies = g$k_studies[1],
      Assumed_ERCP_risk = p_control, Assumed_RR = 0.75,
      Power = 0.80, Alpha_two_sided = 0.05,
      OIS_per_arm = ois_per_arm, OIS_total = ois_total,
      Participants_available = available,
      Information_fraction = ifelse(is.finite(ois_total) && ois_total > 0, available / ois_total, NA_real_),
      OIS_met = ifelse(is.na(ois_total), NA, available >= ois_total),
      Status = "Exploratory planning diagnostic; not a formal protocol/GRADE OIS",
      stringsAsFactors = FALSE
    )
  }))
} else {
  data.frame()
}
save_tab(optimal_information_size, "20_optimal_information_size", "007_Additional")


old_funnel_files = list.files(
  file.path(output_path, "005_Publication Bias"),
  pattern = "^Funnel_.*\\.(png|pdf)$", full.names = TRUE, ignore.case = TRUE
)
if (length(old_funnel_files)) unlink(old_funnel_files)

# Include the primary, recorded sensitivity, exploratory and broad-POPF
# synthesis lanes. Robustness-only model variants are not separate bias plots.
publication_bias_lanes = list(
  POOL = pool_data,
  SENS = sens_data,
  EXPLORATORY_POOL = exploratory_pool_data,
  EXPLORATORY_SENS = exploratory_sens_data,
  BROAD_POPF = broad_popf_data
)
publication_bias_summaries = model_results_df[
  model_results_df$Analysis_set %in% names(publication_bias_lanes),
  , drop = FALSE
]

publication_bias_rows = list()
if (nrow(publication_bias_summaries)) {
  for (i in seq_len(nrow(publication_bias_summaries))) {
    summary_row = publication_bias_summaries[i, , drop = FALSE]
    lane_rows_for_bias = publication_bias_lanes[[summary_row$Analysis_set]]
    same_mortality_window = if (is.na(summary_row$Mortality_window[1])) {
      is.na(lane_rows_for_bias$Mortality_window)
    } else {
      lane_rows_for_bias$Mortality_window == summary_row$Mortality_window[1]
    }
    z = lane_rows_for_bias[
      lane_rows_for_bias$Outcome == summary_row$Outcome &
        lane_rows_for_bias$Definition_signature == summary_row$Definition_signature &
        lane_rows_for_bias$Study_design == summary_row$Study_design &
        lane_rows_for_bias$Protocol_category == summary_row$Protocol_category &
        same_mortality_window,
      , drop = FALSE
    ]
    k = dplyr::n_distinct(z$Study)
    result_row = data.frame(
      Analysis_set = summary_row$Analysis_set,
      Outcome = summary_row$Outcome,
      Definition_label = summary_row$Definition_label,
      Protocol_category = summary_row$Protocol_category,
      Study_design = summary_row$Study_design,
      Mortality_window = summary_row$Mortality_window,
      Effect_measure = summary_row$Effect_measure,
      k_studies = k,
      Funnel_plot = "Not generated",
      Publication_bias_interpretation = if (k < 10L) {
        paste0("Visual only: k=", k, ". Funnel asymmetry and publication bias are not reliably assessable.")
      } else {
        "Visual funnel plot; formal asymmetry tests are eligible."
      },
      Egger_p = NA_real_, Harbord_p = NA_real_, Peters_p = NA_real_,
      Asymmetry_detected = NA,
      Trimfill_k0 = NA_real_, Trimfill_estimate = NA_real_,
      Trimfill_CI95_low = NA_real_, Trimfill_CI95_high = NA_real_,
      Trimfill_status = ifelse(k < 10L, "Not performed: fewer than 10 studies", "Pending"),
      stringsAsFactors = FALSE
    )

    # Funnel plots are generated for inspection at k >= 2. Below ten studies,
    # they are visual-only and must not be interpreted as tests for publication
    # bias. Formal asymmetry tests retain the k >= 10 gate.
    fit = if (k >= 2L) {
      tryCatch(fit_model(z, summary_row$Effect_measure, "REML"), error = function(e) NULL)
    } else {
      NULL
    }

    if (!is.null(fit) && all(is.finite(z$TE)) &&
        all(is.finite(z$seTE)) && all(z$seTE > 0)) {
      if (k >= 10L) {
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
      }

      se_grid = seq(0, max(z$seTE, na.rm = TRUE) * 1.1, length.out = 100)
      pooled_te = as.numeric(fit$TE.random)
      funnel_band = data.frame(
        se = rep(se_grid, 2),
        effect = c(pooled_te - 1.96 * se_grid, pooled_te + 1.96 * se_grid),
        boundary = rep(c("Lower 95% boundary", "Upper 95% boundary"), each = length(se_grid))
      )
      effect_label = switch(
        summary_row$Effect_measure,
        RR = "Log risk ratio",
        HR = "Log hazard ratio",
        SMD = "Standardised mean difference",
        "Mean difference"
      )
      funnel_filename = paste(
        "Funnel", safe_name(summary_row$Analysis_set),
        safe_name(summary_row$Outcome), safe_name(summary_row$Definition_label),
        safe_name(summary_row$Study_design), safe_name(summary_row$Protocol_category),
        safe_name(summary_row$Mortality_window), sep = "_"
      )
      visual_note = if (k < 10L) {
        paste0("Visual only (k = ", k, "); publication-bias assessment is not reliable.")
      } else {
        paste0("k = ", k, "; formal asymmetry tests are reported where estimable.")
      }
      funnel_title = if (summary_row$Outcome == "Postoperative mortality") {
        paste(summary_row$Outcome, summary_row$Mortality_window, "funnel plot")
      } else {
        paste(summary_row$Outcome, "funnel plot")
      }
      funnel_title = paste(strwrap(funnel_title, width = 52), collapse = "\n")
      p_funnel = ggplot2::ggplot(z, ggplot2::aes(x = TE, y = seTE)) +
        ggplot2::geom_line(
          data = funnel_band,
          ggplot2::aes(x = effect, y = se, group = boundary),
          inherit.aes = FALSE, colour = col_grey, linewidth = 0.5
        ) +
        ggplot2::geom_point(colour = col_eus, size = 2.4) +
        ggplot2::geom_vline(xintercept = pooled_te, linetype = 2, colour = col_pool) +
        ggplot2::scale_y_reverse() +
        ggplot2::labs(
          title = funnel_title,
          subtitle = visual_note,
          x = effect_label, y = "Standard error"
        ) +
        theme_pub(9) +
        ggplot2::theme(
          plot.title = ggplot2::element_text(size = 10),
          plot.subtitle = ggplot2::element_text(size = 7.5, colour = col_grey)
        )
      save_plot(p_funnel, funnel_filename, "005_Publication Bias", 7.5, 6)
      result_row$Funnel_plot = if (k < 10L) {
        paste0("Generated: visual only; k=", k)
      } else {
        "Generated: formal-test eligible"
      }
      plot_index[[length(plot_index) + 1L]] = data.frame(
        Analysis_set = "PUBLICATION_BIAS",
        Outcome = paste(summary_row$Analysis_set, summary_row$Outcome, sep = " — "),
        Effect_measure = summary_row$Effect_measure,
        Definition_panels = 1L,
        Study_effects = k,
        Pooled_estimates = 0L,
        Figure_PNG = file.path("005_Publication Bias", paste0(funnel_filename, ".png")),
        Figure_PDF = file.path("005_Publication Bias", paste0(funnel_filename, ".pdf")),
        Figure_TIFF = NA_character_,
        stringsAsFactors = FALSE
      )
    } else {
      result_row$Funnel_plot = if (k < 2L) {
        "Not generated: fewer than two independent studies"
      } else {
        "Not generated: model or standard errors unavailable"
      }
      if (k >= 10L) result_row$Trimfill_status = "Not performed: random-effects fit unavailable"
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
  "Prediction intervals are reported only when at least three independent studies contribute. Funnel plots are generated for eligible pooled strata for visual inspection; with fewer than 10 studies they are visual-only and publication bias cannot be assessed reliably. Formal Egger/Harbord/Peters tests require at least 10 independent studies.",
  "Supplementary outcome-specific forest plots retain detailed endpoint definitions and study-design strata. A combined manuscript figure brings together the protocol-specified postoperative endpoints without pooling across outcomes; protocol POOL/SENS and exploratory lanes remain separate.",
  "Exploratory outcomes outside the amended protocol are analyzed in separate EXPLORATORY_POOL and EXPLORATORY_SENS lanes and never enter the protocol primary summary. The extraction lacks device subtype, initial EUS indication, neoadjuvant-treatment, and geographic fields; these subgroup analyses are not inferred.",
  "Dataset-level descriptive characteristics are exported by study and dataset. Arm N values are outcome-level denominators and are not summed because cohort structures can overlap.",
  "The dataset contains overlapping cohort structures and derived/caveated values. Review dataset comparability, eligibility, mortality-window, and strict-sensitivity tables before interpreting pooled estimates.",
  "Risk-of-bias, study-eligibility, PRISMA, GRADE, and missing-data author-contact templates are exported for independent reviewer completion; no reviewer judgements or certainty ratings are inferred from the outcome CSV.",
  "The current extraction does not contain adjusted ORs/effect estimates or the clinical covariates needed for the planned device, neoadjuvant, indication, and region subgroup analyses."
)
writeLines(protocol_notes, file.path(output_path, "008_Protocol Audit", "methods_and_interpretation_notes.txt"), useBytes = TRUE)
writeLines(capture.output(sessionInfo()), file.path(output_path, "sessionInfo.txt"))

# Preserve historical Claude and Gemini result artefacts for traceability.
# Executable legacy R source is intentionally excluded from the single-pipeline repository.
# Historical aggregate estimates are never mixed into current V1.4.0 models.
copy_legacy_results = function(source_dir, target_dir) {
  source_path = file.path(project_dir, source_dir)
  source_name = if (grepl("claude", source_dir, ignore.case = TRUE)) "Claude" else "Gemini"
  if (!dir.exists(source_path)) {
    return(data.frame(
      Source_analysis = source_name, Original_folder = source_dir,
      Archived_folder = substring(target_dir, nchar(output_path) + 2L),
      Files_archived = 0L, CSV_files = 0L, PDF_files = 0L, PNG_files = 0L,
      Workbook_files = 0L, Source_status = "Optional historical outputs not supplied",
      stringsAsFactors = FALSE
    ))
  }
  files = list.files(source_path, recursive = TRUE, full.names = TRUE,
                     all.files = TRUE, no.. = TRUE)
  files = files[!is.na(file.info(files)$isdir) & !file.info(files)$isdir]
  # Keep historical result artefacts for traceability, but never copy executable
  # legacy analysis code into the current output package.
  files = files[!grepl("\\.(r|rmd|rds|rdata)$", files, ignore.case = TRUE)]
  for (src in files) {
    rel = substring(src, nchar(source_path) + 2L)
    dst = file.path(target_dir, rel)
    dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
    copied = file.copy(src, dst, overwrite = TRUE, copy.mode = FALSE, copy.date = TRUE)
    if (!isTRUE(copied)) stop("Could not archive historical result file: ", src)
  }
  data.frame(
    Source_analysis = source_name,
    Original_folder = source_dir,
    Archived_folder = substring(target_dir, nchar(output_path) + 2L),
    Files_archived = length(files),
    CSV_files = sum(grepl("\\.csv$", files, ignore.case = TRUE)),
    PDF_files = sum(grepl("\\.pdf$", files, ignore.case = TRUE)),
    PNG_files = sum(grepl("\\.png$", files, ignore.case = TRUE)),
    Workbook_files = sum(grepl("\\.xlsx$", files, ignore.case = TRUE)),
    Source_status = if (length(files)) "Historical result outputs archived; source code excluded" else "No historical result outputs supplied",
    stringsAsFactors = FALSE
  )
}
legacy_archive_root = file.path(output_path, "009_Previous AI Analyses")
legacy_inventory = rbind(
  copy_legacy_results("claude analysis", file.path(legacy_archive_root, "Claude")),
  copy_legacy_results("gemini analysis", file.path(legacy_archive_root, "Gemini"))
)
save_tab(legacy_inventory, "01_legacy_analysis_inventory", "009_Previous AI Analyses")
legacy_readme = c(
  "HISTORICAL CLAUDE AND GEMINI RESULTS — AUDIT-ONLY ARCHIVE",
  "",
  "This directory preserves historical CSV tables, Excel workbooks, figures (PNG/PDF), session information and manifests when those result files are available in the project.",
  "",
  "Executable Claude/Gemini R scripts are deliberately not copied or retained. Tai_Analyze.R is the single supported analysis pipeline and recalculates all current estimates from maindata.csv.",
  "Historical pooled estimates are comparison-only. They are never re-entered as observations or combined with current study-level data.",
  "Source attribution and discrepancies remain visible in the descriptive crosswalk and standardized comparison tables.",
  "",
  "Archive inventory: 01_legacy_analysis_inventory.csv and the matching workbook sheet."
)
writeLines(legacy_readme, file.path(legacy_archive_root, "README.txt"), useBytes = TRUE)
