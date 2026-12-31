# =============================================================================
# FIGURES
# This module is sourced by Tai_Analyze.R in the documented execution order.
# Keep analysis logic here; do not execute this file independently.
# =============================================================================

# ---- 12 | Forest-plot generation ------------------------------------------
section("STEP 4  Create outcome-specific figures")

forest_axis_label = function(measure) {
  if (measure == "RR") return("Risk ratio, EUS-CDS versus ERCP (log scale)")
  if (measure == "HR") return("Hazard ratio, EUS-CDS versus ERCP (log scale)")
  if (measure == "SMD") return("Hedges' g (standardised mean difference)")
  "Mean difference (EUS-CDS − ERCP; outcome-specific units)"
}
forest_direction_label = function(outcome, measure = "RR") {
  outcome_text = as.character(outcome)
  success_outcome = grepl(
    "success|r0 resection|successful drainage|patency",
    outcome_text, ignore.case = TRUE
  )
  lower_is_better = grepl(
    "operative time|operation time|blood loss|length of stay|hospital stay",
    outcome_text, ignore.case = TRUE
  )

  if (measure == "RR") {
    if (success_outcome) {
      return("LEFT: RR < 1 indicates a higher success rate with ERCP  |  RIGHT: RR > 1 indicates a higher success rate with EUS-CDS")
    }
    return("LEFT: RR < 1 indicates lower event risk with EUS-CDS  |  RIGHT: RR > 1 indicates lower event risk with ERCP")
  }
  if (measure == "HR") {
    return("LEFT: HR < 1 means lower event hazard with EUS-CDS  |  RIGHT: HR > 1 means lower event hazard with ERCP")
  }
  if (measure %in% c("MD", "SMD")) {
    if (lower_is_better) {
      return("LEFT: negative MD = lower values with EUS-CDS  |  RIGHT: positive MD = lower values with ERCP (clinical benefit remains outcome-specific)")
    }
    return("LEFT: negative MD = lower with EUS-CDS  |  RIGHT: positive MD = lower with ERCP (clinical benefit is outcome-specific)")
  }
  ""
}

# Concise directional labels are drawn beneath each pooled diamond, within
# the corresponding outcome/definition panel. Keep explanatory text out of
# the facet strips so it cannot appear as a random second title at the top.
forest_direction_sides = function(outcome, measure) {
  success_outcome = grepl(
    "success|r0 resection|successful drainage|patency",
    outcome, ignore.case = TRUE
  )
  lower_is_better = grepl(
    "operative time|operation time|blood loss|length of stay|hospital stay",
    outcome, ignore.case = TRUE
  )
  if (measure == "RR") {
    if (success_outcome) return(c(left = "Higher success rate with ERCP", right = "Higher success rate with EUS-CDS"))
    return(c(left = "Lower event risk with EUS-CDS", right = "Lower event risk with ERCP"))
  }
  if (measure == "HR") {
    return(c(left = "Lower hazard with EUS-CDS", right = "Lower hazard with ERCP"))
  }
  if (measure %in% c("MD", "SMD")) {
    return(c(left = "Lower with EUS-CDS", right = "Lower with ERCP"))
  }
  c(left = "EUS-CDS", right = "ERCP")
}

make_forest_direction_data = function(plot_data, panel_field, panel_outcomes, measure) {
  if (!nrow(plot_data)) return(data.frame())
  panels = unique(as.character(plot_data[[panel_field]]))
  parts = lapply(panels, function(panel) {
    z = plot_data[as.character(plot_data[[panel_field]]) == panel, , drop = FALSE]
    outcome = as.character(panel_outcomes$Outcome[
      match(panel, as.character(panel_outcomes[[panel_field]]))
    ])[1]
    if (!length(outcome) || is.na(outcome) || !nzchar(outcome)) return(NULL)
    sides = forest_direction_sides(outcome, measure)
    xmin = min(z$CI_low, na.rm = TRUE)
    xmax = max(z$CI_high, na.rm = TRUE)
    if (!is.finite(xmin) || !is.finite(xmax)) return(NULL)
    data.frame(
      Panel_key = panel,
      X = c(xmin, xmax),
      Y = min(z$Y_position, na.rm = TRUE) - 1.15,
      Label = c(paste0("\u2190 ", sides["left"]), paste0(sides["right"], " \u2192")),
      Hjust = c(0, 1),
      stringsAsFactors = FALSE
    )
  })
  parts = Filter(function(z) !is.null(z) && nrow(z), parts)
  if (!length(parts)) return(data.frame())
  out = do.call(rbind, parts)
  names(out)[names(out) == "Panel_key"] = panel_field
  panel_values = plot_data[[panel_field]]
  if (is.factor(panel_values)) {
    out[[panel_field]] = factor(out[[panel_field]], levels = levels(panel_values))
  }
  out
}

forest_panel_label = function(base_label, outcome, measure) {
  direction = forest_direction_label(outcome, measure)
  if (!nzchar(direction)) return(base_label)
  paste(base_label, direction, sep = "\n")
}

forest_direction_caption = function(measure, outcome = NULL, composite = FALSE) {
  if (measure == "RR") {
    if (composite) {
      return(paste(
        "Direction is outcome-specific. Adverse-event panels: LEFT of RR = 1 (RR < 1) indicates lower event risk with EUS-CDS;",
        "RIGHT of RR = 1 (RR > 1) indicates lower event risk with ERCP. Success panels (including R0 resection) indicate higher success rates with ERCP on the left and EUS-CDS on the right."
      ))
    }
    if (!is.null(outcome) && grepl(
      "success|r0 resection|successful drainage|patency",
      outcome, ignore.case = TRUE
    )) {
      return("LEFT of RR = 1 (RR < 1): higher success rate with ERCP; RIGHT of RR = 1 (RR > 1): higher success rate with EUS-CDS.")
    }
    return("LEFT of RR = 1 (RR < 1): lower event risk with EUS-CDS; RIGHT of RR = 1 (RR > 1): lower event risk with ERCP.")
  }
  if (measure == "HR") {
    return("LEFT of HR = 1 (HR < 1): lower hazard with EUS-CDS; RIGHT of HR = 1 (HR > 1): lower hazard with ERCP.")
  }
  if (measure %in% c("MD", "SMD")) {
    if (composite) {
      return("LEFT of zero (negative MD): lower values with EUS-CDS; RIGHT of zero (positive MD): lower values with ERCP. Clinical benefit is outcome-specific.")
    }
    if (!is.null(outcome) && grepl(
      "operative time|blood loss|length of stay|hospital stay",
      outcome, ignore.case = TRUE
    )) {
      return("LEFT of zero (negative MD): lower values with EUS-CDS; RIGHT of zero (positive MD): lower values with ERCP. For operative time and blood loss, lower is favourable.")
    }
    return("LEFT of zero (negative MD): lower values with EUS-CDS; RIGHT of zero (positive MD): lower values with ERCP. Clinical benefit is outcome-specific.")
  }
  "Effect direction is outcome-specific; see the outcome-specific axis label."
}
forest_ci_caption = "Squares = studies; diamonds = pooled estimates; dashed line = no effect."

compact_study_label = function(study, dataset = NULL) {
  study = as.character(study)
  dataset = as.character(dataset)
  dataset[is.na(dataset)] = ""
  dataset_short = dataset
  dataset_short[grepl("propensity-score matched", dataset, ignore.case = TRUE)] = "PSM"
  dataset_short[grepl("intention-to-treat", dataset, ignore.case = TRUE)] = "ITT"
  dataset_short[grepl("other / unclear", dataset, ignore.case = TRUE)] = "cohort"
  dataset_short[grepl("as-treated", dataset, ignore.case = TRUE)] = "as-treated"
  dataset_short[grepl("unmatched", dataset, ignore.case = TRUE)] = "unmatched"
  dataset_short[grepl("per attempt", dataset, ignore.case = TRUE)] = "per attempt"
  dataset = dataset_short
  out = study
  dup = duplicated(study) | duplicated(study, fromLast = TRUE)
  out[dup & nzchar(dataset)] = paste0(study[dup & nzchar(dataset)], " (", dataset[dup & nzchar(dataset)], ")")
  out
}

wrap_forest_strip = function(x, width = 34) {
  vapply(strsplit(as.character(x), "\n", fixed = TRUE), function(parts) {
    paste(vapply(parts, function(z) {
      paste(strwrap(z, width = width), collapse = "\n")
    }, character(1)), collapse = "\n")
  }, character(1))
}

# Disambiguate repeated records only within the same displayed endpoint panel.
# This avoids overloading labels when one cohort contributes to several outcomes.
disambiguate_panel_study_labels = function(panel, label, series) {
  key = paste(as.character(panel), as.character(label), as.character(series), sep = " ||| ")
  duplicated_key = duplicated(key) | duplicated(key, fromLast = TRUE)
  occurrence = ave(seq_along(key), key, FUN = seq_along)
  use_suffix = duplicated_key & as.character(series) == "Study"
  label[use_suffix] = paste0(label[use_suffix], " [", occurrence[use_suffix], "]")
  label
}

compact_definition_label = function(outcome, definition) {
  outcome = tolower(as.character(outcome))
  definition = trimws(as.character(definition))
  z = tolower(definition)
  out = definition

  out[is.na(z) | !nzchar(z) | grepl("^definition not stated$", z)] = ""
  out[grepl("grade definition not confirmed|grades? not stated", z)] = "Grade unspecified"
  out[grepl("clavien-dindo.*grades? 1-5|grades? 1-5.*any", z)] = "All grades"
  out[grepl("grade b/c", z) & grepl("grade b/c", outcome)] = ""
  out[grepl("clavien-dindo grade iii or higher", z) &
        grepl("clavien-dindo", outcome)] = ""
  out[grepl("^(30-day|90-day|in-hospital|unclear / not stated) mortality$", z)] = ""
  out[grepl("^not applicable$", z)] = ""
  out[is.na(out)] = ""
  out
}

# Add study-design/protocol text only when it distinguishes otherwise
# identical outcome-definition panels.
compact_outcome_panel = function(x) {
  outcome = as.character(x$Outcome)
  definition = compact_definition_label(outcome, x$Definition_label)
  window = as.character(x$Mortality_window)
  window[is.na(window) | !nzchar(window) | window == "not applicable"] = ""
  window[outcome != "Postoperative mortality"] = ""

  panel_text = vapply(seq_len(nrow(x)), function(i) {
    bits = c(outcome[i], definition[i], window[i])
    paste(bits[nzchar(bits)], collapse = "\n")
  }, character(1))
  base_key = paste(outcome, definition, window, sep = " ||| ")
  design = as.character(x$Study_design)
  protocol = as.character(x$Protocol_category)
  signature = as.character(x$Definition_signature)
  design[is.na(design)] = ""
  protocol[is.na(protocol)] = ""
  signature[is.na(signature)] = ""

  for (key in unique(base_key)) {
    idx = which(base_key == key)
    designs = unique(design[idx][nzchar(design[idx])])
    protocols = unique(protocol[idx][nzchar(protocol[idx])])
    if (length(designs) > 1L) {
      panel_text[idx] = paste(panel_text[idx], design[idx], sep = "\n")
    }
    if (length(protocols) > 1L) {
      panel_text[idx] = paste(panel_text[idx], protocol[idx], sep = "\n")
    }

    stratum_key = paste(base_key, design, protocol, sep = " ||| ")
    for (subkey in unique(stratum_key[idx])) {
      j = idx[stratum_key[idx] == subkey]
      signatures = unique(signature[j][nzchar(signature[j])])
      if (length(signatures) > 1L) {
        for (m in seq_along(signatures)) {
          k = j[signature[j] == signatures[m]]
          panel_text[k] = paste(panel_text[k], paste0("Definition ", m), sep = "\n")
        }
      }
    }
  }
  panel_text
}

# Match extraction rows to actual fitted models. Only these strata can carry
# pooled diamonds or appear in pooled composite figures.
pooled_stratum_key = function(x, effect_field) {
  fields = c("Outcome", "Definition_signature", "Study_design",
             "Protocol_category", "Mortality_window")
  values = lapply(fields, function(nm) {
    z = if (nm %in% names(x)) as.character(x[[nm]]) else rep("", nrow(x))
    z[is.na(z)] = ""
    z
  })
  effect = if (effect_field %in% names(x)) as.character(x[[effect_field]]) else rep("", nrow(x))
  effect[is.na(effect)] = ""
  do.call(paste, c(values, list(effect), sep = " ||| "))
}

rows_with_pooled_summary = function(rows, summaries) {
  if (!nrow(rows) || !nrow(summaries)) return(rows[0, , drop = FALSE])
  row_keys = pooled_stratum_key(rows, "Analysis_measure")
  summary_keys = unique(pooled_stratum_key(summaries, "Effect_measure"))
  rows[row_keys %in% summary_keys, , drop = FALSE]
}

rows_without_pooled_summary = function(rows, summaries) {
  if (!nrow(rows)) return(rows)
  if (!nrow(summaries)) return(rows)
  row_keys = pooled_stratum_key(rows, "Analysis_measure")
  summary_keys = unique(pooled_stratum_key(summaries, "Effect_measure"))
  rows[!row_keys %in% summary_keys, , drop = FALSE]
}

make_summary_diamonds = function(x, panel_field, half_height = 0.30) {
  if (!nrow(x)) {
    out = data.frame(
      Diamond_group = character(), Diamond_x = numeric(), Diamond_y = numeric()
    )
    out[[panel_field]] = x[[panel_field]][0]
    return(out[c(panel_field, "Diamond_group", "Diamond_x", "Diamond_y")])
  }
  parts = lapply(seq_len(nrow(x)), function(i) {
    y = x$Y_position[i]
    z = data.frame(
      Diamond_group = paste0("pooled_", i),
      Diamond_x = c(x$CI_low[i], x$Estimate[i], x$CI_high[i], x$Estimate[i]),
      Diamond_y = c(y, y + half_height, y, y - half_height)
    )
    z[[panel_field]] = x[[panel_field]][i]
    z[c(panel_field, "Diamond_group", "Diamond_x", "Diamond_y")]
  })
  out = do.call(rbind, parts)
  rownames(out) = NULL
  out
}

# Assign unique numeric y coordinates per forest row so the summary marker
# can be drawn as a true four-point confidence-interval diamond.
add_forest_y_positions = function(x, panel_field, label_field = "Study_label") {
  x$Y_position = NA_real_
  cursor = 0
  panels = unique(as.character(x[[panel_field]]))
  for (panel in panels) {
    idx = which(as.character(x[[panel_field]]) == panel)
    pooled_idx = idx[as.character(x$Series[idx]) == "Pooled"]
    study_idx = idx[as.character(x$Series[idx]) == "Study"]
    if (length(pooled_idx)) {
      x$Y_position[pooled_idx] = cursor
      cursor = cursor + 1
    }
    if (length(study_idx)) {
      x$Y_position[study_idx] = cursor + rev(seq_along(study_idx))
      cursor = cursor + length(study_idx) + 2
    }
  }
  x
}
make_forest_ci_diamonds = function(x, panel_field = NULL, half_height = 0.30) {
  x = x[as.character(x$Series) == "Pooled", , drop = FALSE]
  if (!nrow(x)) {
    out = data.frame(
      Diamond_group = character(), Diamond_x = numeric(), Diamond_y = numeric()
    )
    if (!is.null(panel_field)) out[[panel_field]] = x[[panel_field]][0]
    return(out)
  }
  parts = lapply(seq_len(nrow(x)), function(i) {
    y = x$Y_position[i]
    z = data.frame(
      Diamond_group = paste0("pooled_", i),
      Diamond_x = c(x$CI_low[i], x$Estimate[i], x$CI_high[i], x$Estimate[i]),
      Diamond_y = c(y, y + half_height, y, y - half_height)
    )
    # Keep each polygon attached to its facet so free scales remain local.
    if (!is.null(panel_field)) z[[panel_field]] = x[[panel_field]][i]
    z
  })
  do.call(rbind, parts)
}

write_outcome_figures = function(lane, lane_rows, lane_summary, folder) {
  if (!nrow(lane_rows)) return(invisible(NULL))
  figure_groups = split(seq_len(nrow(lane_rows)),
                        paste(lane_rows$Outcome, lane_rows$Analysis_measure, sep = " || "))
  for (ii in figure_groups) {
    x = lane_rows[ii, , drop = FALSE]
    outcome = unique(x$Outcome)[1]
    measure = unique(x$Analysis_measure)[1]
    if (length(measure) != 1L || is.na(measure)) next
    plot_data = data.frame(
      Panel_label = paste(x$Definition_label, x$Study_design, sep = "\n"),
      Outcome = x$Outcome,
      Study_label = compact_study_label(x$Study, x$Dataset_class),
      Estimate = x$Estimate, CI_low = x$CI95_low_calc, CI_high = x$CI95_high_calc,
      Series = "Study", stringsAsFactors = FALSE
    )
    exact_groups = split(
      seq_len(nrow(x)),
      paste(x$Definition_signature, x$Study_design, x$Protocol_category, sep = " || ")
    )
    pooled_parts = lapply(exact_groups, function(gi) {
      g = x[gi[1], , drop = FALSE]
      pooled = lane_summary[
        lane_summary$Outcome == outcome &
          lane_summary$Effect_measure == measure &
          lane_summary$Definition_signature == g$Definition_signature &
          lane_summary$Study_design == g$Study_design &
          lane_summary$Protocol_category == g$Protocol_category,
        , drop = FALSE
      ]
      if (!nrow(pooled)) return(NULL)
      data.frame(
        Panel_label = paste(g$Definition_label, g$Study_design, sep = "\n"),
        Outcome = outcome,
        Study_label = "Pooled estimate",
        Estimate = pooled$Random_effect_estimate[1],
        CI_low = pooled$CI95_low[1], CI_high = pooled$CI95_high[1],
        Series = "Pooled", stringsAsFactors = FALSE
      )
    })
    pooled_parts = Filter(function(z) !is.null(z) && nrow(z) > 0, pooled_parts)
    if (length(pooled_parts)) plot_data = rbind(plot_data, do.call(rbind, pooled_parts))
    plot_data = plot_data[
      is.finite(plot_data$Estimate) & is.finite(plot_data$CI_low) &
        is.finite(plot_data$CI_high), , drop = FALSE
    ]
    if (!nrow(plot_data)) next
    plot_data$Series = factor(plot_data$Series, levels = c("Study", "Pooled"))
    plot_data$Panel_label = factor(plot_data$Panel_label, levels = unique(plot_data$Panel_label))
    plot_data = add_forest_y_positions(plot_data, "Panel_label")
    y_breaks = plot_data$Y_position
    y_labels = plot_data$Study_label
    study_plot_data = plot_data[plot_data$Series == "Study", , drop = FALSE]
    pooled_plot_data = plot_data[plot_data$Series == "Pooled", , drop = FALSE]
    diamond_data = make_forest_ci_diamonds(plot_data, "Panel_label")
    direction_data = make_forest_direction_data(
      plot_data, "Panel_label", unique(plot_data[, c("Panel_label", "Outcome")]), measure
    )
    null_value = if (measure %in% c("RR", "HR")) 1 else 0

    p = ggplot2::ggplot(
      plot_data,
      ggplot2::aes(x = Estimate, y = Y_position, colour = Series, shape = Series)
    ) +
      ggplot2::geom_vline(xintercept = null_value, linetype = 2, colour = col_grey, linewidth = 0.4) +
      ggplot2::geom_errorbar(
        data = study_plot_data,
        ggplot2::aes(xmin = CI_low, xmax = CI_high),
        width = 0.18, orientation = "y", linewidth = 0.55
      ) +
      ggplot2::geom_point(data = study_plot_data, size = 2.5, shape = 15) +
      ggplot2::geom_polygon(
        data = diamond_data,
        ggplot2::aes(x = Diamond_x, y = Diamond_y, group = Diamond_group),
        inherit.aes = FALSE, fill = col_pool, colour = col_pool, linewidth = 0.7
      ) +
      ggplot2::geom_text(
        data = direction_data,
        ggplot2::aes(x = X, y = Y, label = Label, hjust = Hjust),
        inherit.aes = FALSE, size = 2.55, colour = "black"
      ) +
      ggplot2::geom_point(
        data = pooled_plot_data,
        ggplot2::aes(x = Estimate, y = Y_position, colour = Series, shape = Series),
        size = 2.8, fill = col_pool
      ) +
      ggplot2::scale_y_continuous(
        breaks = y_breaks, labels = y_labels,
        expand = ggplot2::expansion(add = 0.45)
      ) +
      ggplot2::scale_colour_manual(
        values = c("Study" = col_eus, "Pooled" = col_pool),
        labels = c("Study" = "Individual study", "Pooled" = "Pooled estimate"), drop = FALSE
      ) +
      ggplot2::scale_shape_manual(
        values = c("Study" = 15, "Pooled" = 23),
        labels = c("Study" = "Individual study", "Pooled" = "Pooled estimate"), drop = FALSE
      ) +
      ggplot2::facet_grid(
        Panel_label ~ ., scales = "free_y", space = "free_y",
        drop = TRUE, switch = "y"
      ) +
      ggplot2::labs(
        title = outcome,
        subtitle = NULL,
        x = forest_axis_label(measure),
        y = NULL,
        caption = forest_ci_caption,
        colour = NULL, shape = NULL
      ) +
      theme_pub(9) +
      ggplot2::theme(
        legend.title = ggplot2::element_blank(),
        strip.text = ggplot2::element_text(hjust = 0),
        panel.spacing = grid::unit(0.8, "lines")
      )
    if (measure %in% c("RR", "HR")) p = p + ggplot2::scale_x_log10()
    panel_n = length(unique(plot_data$Panel_label))
    height = max(3.8, 2.2 + 0.48 * nrow(plot_data) + 1.1 * panel_n)
    filename = paste(lane, measure, safe_name(outcome), sep = "_")
    save_plot(p, filename, folder, width = 10.5, height = min(height, 24))
    plot_index[[length(plot_index) + 1L]] <<- data.frame(
      Analysis_set = lane, Outcome = outcome, Effect_measure = measure,
      Definition_panels = panel_n,
      Study_effects = sum(plot_data$Series == "Study"),
      Pooled_estimates = sum(plot_data$Series == "Pooled"),
      Figure_PNG = file.path(folder, paste0(filename, ".png")),
      Figure_PDF = file.path(folder, paste0(filename, ".pdf")),
      Figure_TIFF = NA_character_,
      stringsAsFactors = FALSE
    )
  }
  invisible(NULL)
}


# Domain-level composite figures. Binary RRs and time-to-event HRs share a
# ratio scale; MD/SMD figures use outcome-specific x scales to avoid comparing
# different clinical units or constructs on one common axis.
classify_composite_domain = function(outcome) {
  # Group supplementary outcomes by clinical question rather than by the
  # arbitrary order in the extraction sheet. The grouping is only for display:
  # it never changes the statistical pooling key or eligibility rules.
  z = tolower(as.character(outcome))

  if (grepl(
    "technical success|clinical success|r0 resection|successful drainage|drainage success",
    z, perl = TRUE
  )) return("Efficacy and technical success")

  if (grepl(
    "operative time|operation time|blood loss|transfusion|intraoperative",
    z, perl = TRUE
  )) return("Operative outcomes")

  if (grepl(
    "length of hospital stay|hospital stay|icu admission|readmission|days from drainage|time to surgery|time from drainage",
    z, perl = TRUE
  )) return("Recovery and healthcare utilisation")

  if (grepl(
    "pancreatic fistula|cr-popf|popf|major morbidity|mortality|bile leak|biliary leak|biliary fistula|chyle leak|chylous ascites|delayed gastric emptying|haemorrhage|hemorrhage|infection|collection|reoperation|revision surgery|surgical site|pneumonia|post-pancreatectomy|complication",
    z, perl = TRUE
  )) return("Postoperative complications and safety")

  if (grepl(
    "cholangitis|stent dysfunction|biliary obstruction|preoperative|pre-operative|before surgery|before operation|drainage",
    z, perl = TRUE
  )) return("Preoperative biliary outcomes")

  "Other outcomes"
}

write_domain_composite_figures = function(lane, lane_rows, lane_summary, folder = NULL) {
  if (!nrow(lane_rows)) return(invisible(NULL))
  if (nrow(lane_summary)) lane_rows = rows_with_pooled_summary(lane_rows, lane_summary)
  if (!nrow(lane_rows)) return(invisible(NULL))
  if (is.null(folder)) {
    folder = if (lane %in% c("POOL", "BROAD_POPF")) "004_Pooled Plot" else
      if (lane == "INDIVIDUAL_EVIDENCE") "002_Study Level Output" else "007_Additional"
  }
  lane_rows$Composite_domain = vapply(
    lane_rows$Outcome, classify_composite_domain, character(1)
  )
  domain_levels = c(
    "Efficacy and technical success",
    "Preoperative biliary outcomes",
    "Operative outcomes",
    "Postoperative complications and safety",
    "Recovery and healthcare utilisation",
    "Other outcomes"
  )
  for (domain in domain_levels) {
    domain_rows = lane_rows[lane_rows$Composite_domain == domain, , drop = FALSE]
    if (!nrow(domain_rows)) next
    measures = sort(unique(domain_rows$Analysis_measure[!is.na(domain_rows$Analysis_measure)]))
    for (measure in measures) {
      x = domain_rows[domain_rows$Analysis_measure == measure, , drop = FALSE]
      if (!nrow(x)) next

      x$Outcome_section = compact_outcome_panel(x)
      study_plot = data.frame(
        Outcome_section = x$Outcome_section,
        Outcome = x$Outcome,
        Study_label = compact_study_label(x$Study, x$Dataset_class),
        Estimate = x$Estimate,
        CI_low = x$CI95_low_calc,
        CI_high = x$CI95_high_calc,
        Series = "Study",
        stringsAsFactors = FALSE
      )

      pooled_parts = list()
      if (nrow(lane_summary)) {
        strata = unique(x[, c(
          "Outcome", "Definition_signature", "Definition_label",
          "Study_design", "Protocol_category", "Mortality_window", "Outcome_section"
        ), drop = FALSE])
        for (j in seq_len(nrow(strata))) {
          g = strata[j, , drop = FALSE]
          pooled = lane_summary[
            lane_summary$Outcome == g$Outcome &
              lane_summary$Effect_measure == measure &
              lane_summary$Definition_signature == g$Definition_signature &
              lane_summary$Study_design == g$Study_design &
              lane_summary$Protocol_category == g$Protocol_category &
              lane_summary$Mortality_window == g$Mortality_window,
            , drop = FALSE
          ]
          if (!nrow(pooled)) next
          pooled_parts[[length(pooled_parts) + 1L]] = data.frame(
            Outcome_section = g$Outcome_section,
            Outcome = g$Outcome,
            Study_label = "Pooled estimate",
            Estimate = pooled$Random_effect_estimate[1],
            CI_low = pooled$CI95_low[1],
            CI_high = pooled$CI95_high[1],
            Series = "Pooled",
            stringsAsFactors = FALSE
          )
        }
        if (!length(pooled_parts)) {
          stop("Eligible pooled rows produced no pooled diamonds for ", domain, " (", lane, ").", call. = FALSE)
        }
      }
      study_plot$Study_label = disambiguate_panel_study_labels(
        study_plot$Outcome_section, study_plot$Study_label, study_plot$Series
      )
      plot_data = study_plot
      if (length(pooled_parts)) plot_data = rbind(plot_data, do.call(rbind, pooled_parts))
      valid_effect = is.finite(plot_data$Estimate) &
        is.finite(plot_data$CI_low) & is.finite(plot_data$CI_high)
      if (measure %in% c("RR", "HR")) {
        valid_effect = valid_effect & plot_data$Estimate > 0 &
          plot_data$CI_low > 0 & plot_data$CI_high > 0
      }
      plot_data = plot_data[valid_effect, , drop = FALSE]
      if (!nrow(plot_data)) next

      plot_data$Series = factor(plot_data$Series, levels = c("Study", "Pooled"))
      wrapped_sections = wrap_forest_strip(plot_data$Outcome_section, 34)
      wrapped_levels = unique(wrap_forest_strip(sort(unique(plot_data$Outcome_section)), 34))
      plot_data$Outcome_section = factor(
        wrapped_sections,
        levels = wrapped_levels
      )
      plot_data = add_forest_y_positions(plot_data, "Outcome_section")
      y_breaks = plot_data$Y_position
      y_labels = plot_data$Study_label

      study_plot_data = plot_data[plot_data$Series == "Study", , drop = FALSE]
      pooled_plot_data = plot_data[plot_data$Series == "Pooled", , drop = FALSE]
      diamond_data = make_forest_ci_diamonds(plot_data, "Outcome_section")
      direction_data = make_forest_direction_data(
        plot_data, "Outcome_section", unique(plot_data[, c("Outcome_section", "Outcome")]), measure
      )

      null_value = if (measure %in% c("RR", "HR")) 1 else 0
      p = ggplot2::ggplot(
        plot_data,
        ggplot2::aes(x = Estimate, y = Y_position, colour = Series, shape = Series)
      ) +
        ggplot2::geom_vline(
          xintercept = null_value, linetype = 2, colour = col_grey, linewidth = 0.4
        ) +
        ggplot2::geom_errorbar(
          data = study_plot_data,
          ggplot2::aes(xmin = CI_low, xmax = CI_high),
          width = 0.18, orientation = "y", linewidth = 0.5
        ) +
        ggplot2::geom_point(data = study_plot_data, size = 2.2, shape = 15) +
        ggplot2::geom_polygon(
          data = diamond_data,
          ggplot2::aes(x = Diamond_x, y = Diamond_y, group = Diamond_group),
          inherit.aes = FALSE, fill = col_pool, colour = col_pool, linewidth = 0.7
        ) +
        ggplot2::geom_text(
          data = direction_data,
          ggplot2::aes(x = X, y = Y, label = Label, hjust = Hjust),
          inherit.aes = FALSE, size = 2.35, colour = "black"
        ) +
        ggplot2::geom_point(
          data = pooled_plot_data,
          ggplot2::aes(x = Estimate, y = Y_position, colour = Series, shape = Series),
          size = 2.8, fill = col_pool
        ) +
        ggplot2::scale_y_continuous(
          breaks = y_breaks, labels = y_labels,
          expand = ggplot2::expansion(add = 0.45)
        ) +
        ggplot2::scale_colour_manual(
          values = c("Study" = col_eus, "Pooled" = col_pool),
          labels = c("Study" = "Individual study", "Pooled" = "Pooled estimate"),
          drop = TRUE
        ) +
        ggplot2::scale_shape_manual(
          values = c("Study" = 15, "Pooled" = 23),
          labels = c("Study" = "Individual study", "Pooled" = "Pooled estimate"),
          drop = TRUE
        ) +
        ggplot2::facet_wrap(
          ~Outcome_section,
          ncol = 2,
          scales = "free",
          strip.position = "top"
        ) +
        ggplot2::labs(
          title = if (lane == "INDIVIDUAL_EVIDENCE") {
            paste(domain, "— individual-study evidence")
          } else {
            paste(domain, "outcomes", ifelse(lane == "POOL", "", paste0("— ", tolower(lane), " analysis")))
          },
          x = forest_axis_label(measure), y = NULL, colour = NULL, shape = NULL,
          caption = if (lane == "INDIVIDUAL_EVIDENCE") {
            "Squares = individual study estimates; dashed line = no effect."
          } else {
            forest_ci_caption
          }
        ) +
        theme_pub(8.5) +
        ggplot2::theme(
          axis.text.y = ggplot2::element_text(size = 7.0),
          strip.text = ggplot2::element_text(hjust = 0, face = "bold", size = 8.5),
          panel.spacing = grid::unit(0.9, "lines"),
          legend.position = if (lane == "INDIVIDUAL_EVIDENCE") "none" else "bottom"
        )
      if (measure %in% c("RR", "HR")) p = p + ggplot2::scale_x_log10()

      n_sections = dplyr::n_distinct(plot_data$Outcome_section)
      n_rows_per_col = ceiling(n_sections / 2)
      height = min(20, max(6.5, 2.6 + 0.62 * n_rows_per_col + 0.32 * nrow(plot_data)))
      filename = paste(lane, measure, safe_name(domain), "combined", sep = "_")
      save_plot(p, filename, folder, width = 12.5, height = height)
      plot_index[[length(plot_index) + 1L]] <<- data.frame(
        Analysis_set = lane,
        Outcome = paste(domain, "combined outcomes"),
        Effect_measure = measure,
        Definition_panels = n_sections,
        Study_effects = sum(plot_data$Series == "Study"),
        Pooled_estimates = sum(plot_data$Series == "Pooled"),
        Figure_PNG = file.path(folder, paste0(filename, ".png")),
        Figure_PDF = file.path(folder, paste0(filename, ".pdf")),
        Figure_TIFF = NA_character_,
        stringsAsFactors = FALSE
      )
      domain_plot_count <<- domain_plot_count + 1L
    }
  }
  invisible(NULL)
}


# Compact manuscript figure: protocol-specified postoperative outcomes in one
# forest plot. Endpoints remain separate facets; study-design and definition
# strata are retained, and only the POOL lane contributes pooled diamonds.
write_primary_outcomes_figure = function(lane_rows, lane_summary) {
  outcomes = c(
    "Clinically significant POPF (ISGPS/ISGPF grade B/C)",
    "Major morbidity (Clavien-Dindo >= IIIa)"
  )
  x = rows_with_pooled_summary(lane_rows, lane_summary)
  x = x[
    x$Outcome %in% outcomes &
      x$Protocol_category == "Main" &
      x$Analysis_measure == "RR",
    , drop = FALSE
  ]
  if (!nrow(x)) return(invisible(NULL))

  p = write_protocol_focused_forest(
    x, lane_summary,
    "Fig2_primary_outcomes_combined",
    "004_Pooled Plot",
    "Primary postoperative outcomes",
    "RR",
    ncol = 1L,
    index = FALSE
  )
  if (is.null(p)) return(invisible(NULL))

  height = min(28, max(7.2, 2.15 + 1.78 * dplyr::n_distinct(x$Outcome)))
  tiff_path = save_publication_plot(
    p, "Fig2_primary_outcomes_combined", "004_Pooled Plot",
    width = 15.0, height = height
  )
  plot_index[[length(plot_index) + 1L]] <<- data.frame(
    Analysis_set = "POOL_PRIMARY_COMBINED",
    Outcome = "Primary postoperative outcomes",
    Effect_measure = "RR",
    Definition_panels = dplyr::n_distinct(x$Outcome),
    Study_effects = nrow(x),
    Pooled_estimates = sum(lane_summary$Outcome %in% outcomes &
                             lane_summary$Protocol_category == "Main" &
                             lane_summary$Effect_measure == "RR"),
    Figure_PNG = file.path("004_Pooled Plot", "Fig2_primary_outcomes_combined.png"),
    Figure_PDF = file.path("004_Pooled Plot", "Fig2_primary_outcomes_combined.pdf"),
    Figure_TIFF = file.path("004_Pooled Plot", basename(tiff_path)),
    stringsAsFactors = FALSE
  )
  invisible(tiff_path)
}

# Focused, protocol-ordered forests. Unlike the compact overview plots, these
# figures draw the pooled confidence interval as a filled four-point diamond,
# so the summary estimate is visibly distinct from each study square.
write_protocol_focused_forest = function(rows, summaries, filename, folder,
                                         title, measure, direction_caption = "",
                                         ncol = 1L, index = TRUE) {
  if (is.null(rows) || !nrow(rows)) return(invisible(NULL))

  # Short, stable panel names. Source definitions remain available in the
  # accompanying CSV/workbook; the figure carries only the label needed to
  # understand the estimand.
  short_panel = function(z) {
    map = c(
      "Clinically significant POPF (ISGPS/ISGPF grade B/C)" = "CR-POPF (grade B/C)",
      "Major morbidity (Clavien-Dindo >= IIIa)" = "Major morbidity (CD III+)",
      "Reported POPF (mixed grading certainty)" = "Reported POPF (mixed grading)",
      "Postoperative mortality (mixed reported follow-up)" = "Mortality (mixed follow-up)",
      "Postoperative mortality" = "90-day mortality",
      "R0 resection" = "R0 resection†",
      "Reoperation / revision surgery" = "Reoperation / revision",
      "Intra-abdominal infection / abscess / collection" = "Abscess/collection*",
      "Any postoperative complication (mixed follow-up sensitivity)" = "Any postoperative complication*",
      "Biliary leak / fistula (mixed grading sensitivity)" = "Biliary leak/fistula*",
      "Delayed gastric emptying (mixed grading sensitivity)" = "Delayed gastric emptying*",
      "Chyle leak / chylous ascites (mixed grading sensitivity)" = "Chyle leak/ascites*",
      "Post-pancreatectomy haemorrhage (mixed grading sensitivity)" = "PPH (mixed grading)*",
      "Postoperative bleeding / PPH (broad sensitivity)" = "Postoperative bleeding/PPH*",
      "Hospital length of stay (days; mixed reporting)" = "Hospital length of stay†",
      "Operative time (minutes)" = "Operative time†",
      "Intraoperative blood loss (mL)" = "Blood loss†",
      "Stent obstruction before surgery" = "Stent obstruction†",
      "Stent migration before surgery" = "Stent migration†",
      "Preoperative drainage-related adverse events (broad composite)" = "Preoperative adverse events*",
      "Preoperative cholangitis / sepsis" = "Cholangitis/sepsis*",
      "Post-drainage pancreatitis" = "Post-drainage pancreatitis"
    )
    out = unname(map[z])
    out[is.na(out)] = z[is.na(out)]
    out
  }
  fmt_num = function(z, digits = 3L) {
    if (!is.finite(z)) return("NA")
    format(signif(z, digits), scientific = FALSE, trim = TRUE)
  }
  fmt_effect = function(est, lo, hi, measure) {
    paste0(measure, " ", fmt_num(est), " [", fmt_num(lo), ", ", fmt_num(hi), "]")
  }
  fmt_binary_source = function(events, total) {
    if (!is.finite(events) || !is.finite(total) || total <= 0) return("")
    paste0(
      as.integer(round(events)), "/", as.integer(round(total)),
      " (", format(round(100 * events / total, 1), nsmall = 1), "%)"
    )
  }
  fmt_cont_source = function(value, sd, n) {
    if (!is.finite(value) || !is.finite(sd) || !is.finite(n)) return("")
    paste0(fmt_num(value, 3L), " (", fmt_num(sd, 3L), "); n=", as.integer(n))
  }
  direction_sides = function(outcome, measure) {
    success = grepl("success|r0 resection|successful drainage|patency",
                    outcome, ignore.case = TRUE)
    lower_is_better = grepl(
      "operative time|operation time|blood loss|length of stay|hospital stay",
      outcome, ignore.case = TRUE
    )
    if (measure == "RR") {
      if (success) return(c(left = "Higher success rate with ERCP", right = "Higher success rate with EUS-CDS"))
      return(c(left = "Lower event risk with EUS-CDS", right = "Lower event risk with ERCP"))
    }
    if (measure %in% c("MD", "SMD")) {
      return(c(left = "Lower with EUS-CDS", right = "Lower with ERCP"))
    }
    c(left = "EUS-CDS", right = "ERCP")
  }

  rows$Panel = short_panel(as.character(rows$Outcome))
  panel_names = unique(rows$Panel)
  table_rows = list()
  table_rule_rows = list()
  plot_rows = list()
  diamond_rows = list()
  null_rows = list()
  tick_rows = list()
  direction_rows = list()
  x_study = -3.88
  x_eus = -2.68
  x_ercp = -1.38
  x_effect = 1.08

  for (panel in panel_names) {
    z = rows[rows$Panel == panel, , drop = FALSE]
    z = order_studies(z)
    z$Y_position = rev(seq_len(nrow(z)))
    if (measure == "RR") {
      z = z[is.finite(z$Estimate) & is.finite(z$CI95_low_calc) &
              is.finite(z$CI95_high_calc) & z$Estimate > 0 &
              z$CI95_low_calc > 0 & z$CI95_high_calc > 0, , drop = FALSE]
    } else {
      z = z[is.finite(z$Estimate) & is.finite(z$CI95_low_calc) &
              is.finite(z$CI95_high_calc), , drop = FALSE]
    }
    if (!nrow(z)) next
    z$Y_position = rev(seq_len(nrow(z)))

    study_part = data.frame(
      Panel = panel, Y_position = z$Y_position,
      X_estimate = NA_real_, X_low = NA_real_, X_high = NA_real_,
      Estimate = z$Estimate, CI_low = z$CI95_low_calc, CI_high = z$CI95_high_calc,
      Series = "Study", stringsAsFactors = FALSE
    )
    plot_rows[[length(plot_rows) + 1L]] = study_part

    if (measure == "RR") {
      source_eus = vapply(seq_len(nrow(z)), function(i) {
        fmt_binary_source(z$Exp_value_num[i], z$Exp_n_num[i])
      }, character(1))
      source_ercp = vapply(seq_len(nrow(z)), function(i) {
        fmt_binary_source(z$Ctrl_value_num[i], z$Ctrl_n_num[i])
      }, character(1))
    } else {
      source_eus = vapply(seq_len(nrow(z)), function(i) {
        fmt_cont_source(z$Exp_analysis_value_num[i], z$Exp_analysis_SD_num[i], z$Exp_n_num[i])
      }, character(1))
      source_ercp = vapply(seq_len(nrow(z)), function(i) {
        fmt_cont_source(z$Ctrl_analysis_value_num[i], z$Ctrl_analysis_SD_num[i], z$Ctrl_n_num[i])
      }, character(1))
    }
    table_rows[[length(table_rows) + 1L]] = data.frame(
      Panel = panel, Y_position = z$Y_position,
      Study_text = z$Study,
      EUS_text = source_eus,
      ERCP_text = source_ercp,
      Effect_text = vapply(seq_len(nrow(z)), function(i) {
        fmt_effect(z$Estimate[i], z$CI95_low_calc[i], z$CI95_high_calc[i], measure)
      }, character(1)),
      Header = FALSE, stringsAsFactors = FALSE
    )

    pooled = summaries[
      summaries$Outcome == z$Outcome[1] &
        summaries$Definition_signature == z$Definition_signature[1] &
        summaries$Study_design == z$Study_design[1] &
        summaries$Effect_measure == measure,
      , drop = FALSE
    ]
    if (nrow(pooled)) {
      pooled_est = pooled$Random_effect_estimate[1]
      pooled_low = pooled$CI95_low[1]
      pooled_high = pooled$CI95_high[1]
      if (measure == "RR") {
        pooled_eus = fmt_binary_source(sum(z$Exp_value_num, na.rm = TRUE),
                                       sum(z$Exp_n_num, na.rm = TRUE))
        pooled_ercp = fmt_binary_source(sum(z$Ctrl_value_num, na.rm = TRUE),
                                        sum(z$Ctrl_n_num, na.rm = TRUE))
      } else {
        pooled_eus = ""
        pooled_ercp = ""
      }
      table_rows[[length(table_rows) + 1L]] = data.frame(
        Panel = panel, Y_position = 0,
        Study_text = "Random-effects model",
        EUS_text = pooled_eus,
        ERCP_text = pooled_ercp,
        Effect_text = fmt_effect(pooled_est, pooled_low, pooled_high, measure),
        Header = TRUE, stringsAsFactors = FALSE
      )
      plot_rows[[length(plot_rows) + 1L]] = data.frame(
        Panel = panel, Y_position = 0,
        X_estimate = NA_real_, X_low = NA_real_, X_high = NA_real_,
        Estimate = pooled_est, CI_low = pooled_low, CI_high = pooled_high,
        Series = "Pooled", stringsAsFactors = FALSE
      )
    }

    # Outcome-specific log/linear scaling keeps the source table fixed while
    # allowing each endpoint to use a clinically readable forest range.
    range_values = c(z$CI95_low_calc, z$CI95_high_calc, z$Estimate)
    if (nrow(pooled)) {
      range_values = c(
        range_values, pooled$CI95_low[1], pooled$CI95_high[1],
        pooled$Random_effect_estimate[1]
      )
    }
    null_value = if (measure == "RR") 1 else 0
    if (measure == "RR") {
      range_values = log10(c(range_values, null_value))
    } else {
      range_values = c(range_values, null_value)
    }
    panel_range = range(range_values[is.finite(range_values)])
    span = diff(panel_range)
    if (!is.finite(span) || span <= 0) span = 1
    panel_range = panel_range + c(-0.10, 0.10) * span
    map_x = function(value) {
      value_t = if (measure == "RR") log10(value) else value
      (value_t - panel_range[1]) / diff(panel_range)
    }
    x_null = map_x(null_value)

    panel_plot_idx = which(vapply(plot_rows, function(x) unique(x$Panel)[1] == panel, logical(1)))
    if (length(panel_plot_idx)) {
      x_part = do.call(rbind, plot_rows[panel_plot_idx])
      x_part$X_estimate = map_x(x_part$Estimate)
      x_part$X_low = map_x(x_part$CI_low)
      x_part$X_high = map_x(x_part$CI_high)
      if (length(panel_plot_idx) > 1L) {
        for (idx_remove in rev(panel_plot_idx[-1L])) plot_rows[[idx_remove]] = NULL
      }
      plot_rows[[panel_plot_idx[1L]]] = x_part
      pooled_part = x_part[x_part$Series == "Pooled", , drop = FALSE]
      if (nrow(pooled_part)) {
        diamond_rows[[length(diamond_rows) + 1L]] = do.call(rbind, lapply(seq_len(nrow(pooled_part)), function(i) {
          y = pooled_part$Y_position[i]
          data.frame(
            Panel = panel,
            Diamond_group = paste0(gsub("[^A-Za-z0-9]", "", panel), "_", i),
            X = c(pooled_part$X_low[i], pooled_part$X_estimate[i],
                  pooled_part$X_high[i], pooled_part$X_estimate[i]),
            Y = c(y, y + 0.22, y, y - 0.22),
            stringsAsFactors = FALSE
          )
        }))
      }
    }

    table_rows[[length(table_rows) + 1L]] = data.frame(
      Panel = panel, Y_position = nrow(z) + 1.2,
      Study_text = "Study",
      EUS_text = if (measure == "RR") "EUS-CDS n/N (%)" else "EUS-CDS mean (SD); n",
      ERCP_text = if (measure == "RR") "ERCP n/N (%)" else "ERCP mean (SD); n",
      Effect_text = if (measure == "RR") "RR [95% CI]" else "MD [95% CI]",
      Header = TRUE, stringsAsFactors = FALSE
    )

    # Publication-style source-data table rules: top/header rules, subtle
    # separators between study rows, and a clear bracket around the pooled row.
    rule_y = c(
      nrow(z) + 1.62, nrow(z) + 0.62,
      if (nrow(z) > 1L) seq(1.5, nrow(z) - 0.5, by = 1) else numeric(),
      if (nrow(pooled)) c(0.48, -0.48) else numeric()
    )
    rule_type = c(
      "major", "major",
      if (nrow(z) > 1L) rep("minor", nrow(z) - 1L) else character(),
      if (nrow(pooled)) c("major", "major") else character()
    )
    table_rule_rows[[length(table_rule_rows) + 1L]] = data.frame(
      Panel = panel, X_start = x_study - 0.08, X_end = x_ercp + 0.62,
      Y = rule_y, Rule_type = rule_type, stringsAsFactors = FALSE
    )

    null_rows[[length(null_rows) + 1L]] = data.frame(
      Panel = panel, X_null = x_null,
      Y_min = -0.30, Y_max = nrow(z) + 0.75
    )
    if (measure == "RR") {
      candidate_ticks = c(0.001, 0.01, 0.1, 0.2, 0.5, 1, 2, 5, 10, 100, 1000)
      tick_t = log10(candidate_ticks)
      valid_ticks = tick_t >= panel_range[1] & tick_t <= panel_range[2]
      if (sum(valid_ticks) < 3L) {
        tick_t = pretty(panel_range, n = 5L)
        candidate_ticks = 10^tick_t
        valid_ticks = tick_t >= panel_range[1] & tick_t <= panel_range[2]
      }
      tick_positions = (tick_t[valid_ticks] - panel_range[1]) / diff(panel_range)
      tick_labels = vapply(candidate_ticks[valid_ticks], fmt_num, character(1), digits = 2L)
      axis_title = "Risk ratio"
    } else {
      tick_t = pretty(panel_range, n = 5L)
      valid_ticks = tick_t >= panel_range[1] & tick_t <= panel_range[2]
      tick_t = tick_t[valid_ticks]
      tick_positions = (tick_t - panel_range[1]) / diff(panel_range)
      tick_labels = vapply(tick_t, function(x) format(round(x, 1), trim = TRUE), character(1))
      axis_title = "Mean difference"
    }
    tick_rows[[length(tick_rows) + 1L]] = data.frame(
      Panel = panel, X = tick_positions, Label = tick_labels,
      Y_position = -0.78, stringsAsFactors = FALSE
    )
    side_labels = direction_sides(z$Outcome[1], measure)
    direction_rows[[length(direction_rows) + 1L]] = data.frame(
      Panel = panel,
      X = c(0.02, 0.98),
      Y_position = -1.32,
      Label = c(paste0("\u2190 ", side_labels["left"]),
                paste0(side_labels["right"], " \u2192")),
      Hjust = c(0, 1),
      Axis_title = axis_title,
      stringsAsFactors = FALSE
    )
  }

  if (!length(plot_rows)) return(invisible(NULL))
  plot_data = do.call(rbind, plot_rows)
  table_data = do.call(rbind, table_rows)
  null_data = do.call(rbind, null_rows)
  tick_data = do.call(rbind, tick_rows)
  direction_data = do.call(rbind, direction_rows)
  if (identical(filename, "Fig2_primary_outcomes_combined")) {
    required_direction_labels = c(
      "\u2190 Lower event risk with EUS-CDS",
      "Lower event risk with ERCP \u2192"
    )
    observed_labels = as.character(direction_data$Label)
    missing_labels = setdiff(required_direction_labels, unique(observed_labels))
    if (length(missing_labels) || any(grepl("favour", observed_labels, ignore.case = TRUE))) {
      stop(
        "Primary figure direction-label data failed validation: ",
        paste(missing_labels, collapse = "; "),
        call. = FALSE
      )
    }
    direction_label_audit = unique(direction_data[, c("Panel", "Label"), drop = FALSE])
    utils::write.csv(
      direction_label_audit,
      file.path(output_path, folder, paste0(filename, "_direction_labels.csv")),
      row.names = FALSE, fileEncoding = "UTF-8"
    )
  }
  diamond_data = if (length(diamond_rows)) do.call(rbind, diamond_rows) else data.frame()
  table_rule_data = do.call(rbind, table_rule_rows)

  study_data = plot_data[plot_data$Series == "Study", , drop = FALSE]
  pooled_data = plot_data[plot_data$Series == "Pooled", , drop = FALSE]
  p = ggplot2::ggplot() +
    ggplot2::geom_segment(
      data = table_rule_data[table_rule_data$Rule_type == "major", , drop = FALSE],
      ggplot2::aes(x = X_start, xend = X_end, y = Y, yend = Y),
      inherit.aes = FALSE, colour = col_grey, linewidth = 0.52
    ) +
    ggplot2::geom_segment(
      data = table_rule_data[table_rule_data$Rule_type == "minor", , drop = FALSE],
      ggplot2::aes(x = X_start, xend = X_end, y = Y, yend = Y),
      inherit.aes = FALSE, colour = "grey82", linewidth = 0.30
    ) +
    ggplot2::geom_vline(
      data = null_data,
      ggplot2::aes(xintercept = X_null),
      linetype = 2, colour = col_grey, linewidth = 0.45,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_segment(
      data = study_data,
      ggplot2::aes(x = X_low, xend = X_high, y = Y_position, yend = Y_position),
      colour = col_eus, linewidth = 0.55
    ) +
    ggplot2::geom_segment(
      data = study_data,
      ggplot2::aes(x = X_low, xend = X_low, y = Y_position - 0.08, yend = Y_position + 0.08),
      colour = col_eus, linewidth = 0.45
    ) +
    ggplot2::geom_segment(
      data = study_data,
      ggplot2::aes(x = X_high, xend = X_high, y = Y_position - 0.08, yend = Y_position + 0.08),
      colour = col_eus, linewidth = 0.45
    ) +
    ggplot2::geom_point(
      data = study_data,
      ggplot2::aes(x = X_estimate, y = Y_position),
      shape = 15, size = 2.15, colour = col_eus
    ) +
    ggplot2::geom_polygon(
      data = diamond_data,
      ggplot2::aes(x = X, y = Y, group = Diamond_group),
      fill = col_pool, colour = col_pool, linewidth = 0.55
    ) +
    ggplot2::geom_segment(
      data = data.frame(Panel = unique(table_data$Panel), y = -0.52),
      ggplot2::aes(x = 0, xend = 1, y = y, yend = y),
      colour = col_grey, linewidth = 0.35,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_segment(
      data = tick_data,
      ggplot2::aes(x = X, xend = X, y = -0.52, yend = -0.43),
      colour = col_grey, linewidth = 0.35
    ) +
    ggplot2::geom_text(
      data = tick_data,
      ggplot2::aes(x = X, y = Y_position, label = Label),
      size = 2.45, colour = "black", vjust = 1
    ) +
    ggplot2::geom_text(
      data = table_data,
      ggplot2::aes(x = x_study, y = Y_position, label = Study_text,
                   fontface = ifelse(Header, "bold", "plain")),
      hjust = 0, size = 2.55, colour = "black"
    ) +
    ggplot2::geom_text(
      data = table_data,
      ggplot2::aes(x = x_eus, y = Y_position, label = EUS_text,
                   fontface = ifelse(Header, "bold", "plain")),
      hjust = 0.5, size = 2.35, colour = "black"
    ) +
    ggplot2::geom_text(
      data = table_data,
      ggplot2::aes(x = x_ercp, y = Y_position, label = ERCP_text,
                   fontface = ifelse(Header, "bold", "plain")),
      hjust = 0.5, size = 2.35, colour = "black"
    ) +
    ggplot2::geom_text(
      data = table_data,
      ggplot2::aes(x = x_effect, y = Y_position, label = Effect_text,
                   fontface = ifelse(Header, "bold", "plain")),
      hjust = 0, size = 2.35, colour = "black"
    ) +
    ggplot2::facet_wrap(~Panel, ncol = ncol, scales = "free_y", strip.position = "top") +
    ggplot2::scale_x_continuous(limits = c(-4.05, 1.88), breaks = NULL,
                                expand = ggplot2::expansion(mult = 0)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(add = c(0.08, 0.10))) +
    ggplot2::labs(
      title = title,
      subtitle = if (identical(filename, "Fig2_primary_outcomes_combined")) {
        "RR < 1: lower event risk with EUS-CDS  |  RR > 1: lower event risk with ERCP"
      } else NULL,
      x = NULL, y = NULL,
      caption = paste(
        c(
          "Squares: studies; diamonds: pooled 95% CIs; dashed line: no effect.",
          if (any(grepl("\\*", plot_data$Panel))) "* Mixed definitions, grading or follow-up.",
          if (any(grepl("†", plot_data$Panel, fixed = TRUE))) "† Converted summaries, assumed n or derived denominator; verify source."
        ),
        collapse = " "
      )
    ) +
    theme_pub(8.5) +
    ggplot2::theme(
      strip.text = ggplot2::element_text(hjust = 0, face = "bold", size = 8.2),
      strip.background = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      axis.line = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      panel.spacing = grid::unit(0.8, "lines"),
      legend.position = "none",
      plot.title = ggplot2::element_text(face = "bold", size = 11),
      plot.caption = ggplot2::element_text(size = 6.8, hjust = 0),
      plot.margin = ggplot2::margin(8, 20, 8, 8)
    ) +
    ggplot2::coord_cartesian(clip = "off")

  # The primary combined figure already explains left/right direction in its
  # subtitle. Avoid repeating direction labels beneath the x-axis, where they
  # crowd the tick labels and CI axis; retain the structured label audit above.
  if (!identical(filename, "Fig2_primary_outcomes_combined")) {
    p = p +
      ggplot2::geom_text(
        data = direction_data,
        ggplot2::aes(x = X, y = Y_position, label = Label, hjust = Hjust),
        size = 2.7, colour = "black"
      ) +
      ggplot2::geom_text(
        data = direction_data[!duplicated(direction_data$Panel), , drop = FALSE],
        ggplot2::aes(x = 0.5, y = -1.68, label = Axis_title),
        inherit.aes = FALSE, size = 2.35, colour = col_grey
      )
  }

  height = min(28, max(7.2, 2.15 + 1.78 * dplyr::n_distinct(plot_data$Panel)))
  save_plot(p, filename, folder, width = 15.0, height = height)

  if (isTRUE(index)) {
    analysis_set = if (grepl("primary", filename, ignore.case = TRUE)) {
      "PROTOCOL_FOCUSED_PRIMARY"
    } else if (grepl("preoperative", filename, ignore.case = TRUE)) {
      "PROTOCOL_FOCUSED_PREOPERATIVE"
    } else {
      "PROTOCOL_FOCUSED_SECONDARY"
    }
    plot_index[[length(plot_index) + 1L]] <<- data.frame(
      Analysis_set = analysis_set,
      Outcome = title, Effect_measure = measure,
      Definition_panels = dplyr::n_distinct(plot_data$Panel),
      Study_effects = sum(plot_data$Series == "Study"),
      Pooled_estimates = sum(plot_data$Series == "Pooled"),
      Figure_PNG = file.path(folder, paste0(filename, ".png")),
      Figure_PDF = file.path(folder, paste0(filename, ".pdf")),
      Figure_TIFF = NA_character_, stringsAsFactors = FALSE
    )
  }
  invisible(p)
}
model_results_df = if (length(model_results)) do.call(rbind, model_results) else data.frame()
pooling_quality_df = if (length(pooling_quality_results)) do.call(rbind, pooling_quality_results) else data.frame()
if (nrow(pooling_quality_df)) save_tab(pooling_quality_df, "13_pooling_quality_audit", "008_Protocol Audit")
study_results_df = if (length(study_results)) do.call(rbind, study_results) else data.frame()
crosscheck_df = if (length(crosscheck_results)) do.call(rbind, crosscheck_results) else data.frame()

pool_plot_rows = protocol_rows[protocol_rows$Role == "POOL", , drop = FALSE]
sens_plot_rows = protocol_rows[protocol_rows$Role == "SENS", , drop = FALSE]
exploratory_pool_plot_rows = exploratory_pool_data
exploratory_sens_plot_rows = exploratory_sens_data
unpooled_plot_rows = effect_rows[effect_rows$Role %in% c("SINGLE", "DESC", "INDIRECT"), , drop = FALSE]
primary_summary = if (nrow(model_results_df)) model_results_df[model_results_df$Analysis_set == "POOL", , drop = FALSE] else data.frame()
broad_popf_summary = if (nrow(model_results_df)) {
  model_results_df[model_results_df$Analysis_set == "BROAD_POPF", , drop = FALSE]
} else data.frame()
sens_summary = if (nrow(model_results_df)) model_results_df[model_results_df$Analysis_set == "SENS", , drop = FALSE] else data.frame()
broad_mortality_summary = if (nrow(model_results_df)) {
  model_results_df[model_results_df$Analysis_set == "BROAD_MORTALITY", , drop = FALSE]
} else data.frame()
focused_secondary_summary = if (nrow(model_results_df)) {
  model_results_df[model_results_df$Analysis_set == "FOCUSED_SECONDARY", , drop = FALSE]
} else data.frame()
focused_preoperative_summary = if (nrow(model_results_df)) {
  model_results_df[model_results_df$Analysis_set == "FOCUSED_PREOPERATIVE", , drop = FALSE]
} else data.frame()
exploratory_pool_summary = if (nrow(model_results_df)) model_results_df[model_results_df$Analysis_set == "EXPLORATORY_POOL", , drop = FALSE] else data.frame()
exploratory_sens_summary = if (nrow(model_results_df)) model_results_df[model_results_df$Analysis_set == "EXPLORATORY_SENS", , drop = FALSE] else data.frame()
broad_popf_summary = if (nrow(model_results_df)) {
  model_results_df[model_results_df$Analysis_set == "BROAD_POPF", , drop = FALSE]
} else data.frame()

popf_primary = primary_summary[
  primary_summary$Outcome == "Clinically significant POPF (ISGPS/ISGPF grade B/C)" &
    primary_summary$Protocol_category == "Main", , drop = FALSE
]
morbidity_primary = primary_summary[
  primary_summary$Outcome == "Major morbidity (Clavien-Dindo >= IIIa)" &
    primary_summary$Protocol_category == "Main", , drop = FALSE
]
# A mortality estimate is pooled only when at least two independent cohorts
# report a protocol-eligible 30-/90-day window. If only one eligible cohort is
# available, retain it as a single-study result and do not create a pooled row.
eligible_mortality_pool_rows = pool_data[
  pool_data$Outcome == "Postoperative mortality" &
    pool_data$Protocol_category == "Main" &
    pool_data$Mortality_window_eligible,
  , drop = FALSE
]
eligible_mortality_k = dplyr::n_distinct(eligible_mortality_pool_rows$Study)
mortality_primary = primary_summary[
  primary_summary$Outcome == "Postoperative mortality" &
    primary_summary$Protocol_category == "Main" &
    primary_summary$Mortality_window %in% c("30-day", "90-day"),
  , drop = FALSE
]
mortality_pool_ok = if (eligible_mortality_k >= 2L) {
  nrow(mortality_primary) == 1L &&
    mortality_primary$k_studies[1] == eligible_mortality_k
} else {
  nrow(mortality_primary) == 0L
}

# Primary endpoints may now have both randomized and observational evidence.
# Validate each design stratum independently rather than requiring one pooled
# row across all designs or hard-coding the historical two-study total.
primary_design_strata_ok = function(outcome) {
  eligible = pool_data[
    pool_data$Outcome == outcome &
      pool_data$Protocol_category == "Main" &
      pool_data$Role == "POOL",
    , drop = FALSE
  ]
  expected = eligible %>%
    dplyr::group_by(Study_design, Definition_signature, Analysis_measure) %>%
    dplyr::summarise(k_studies = dplyr::n_distinct(Study), .groups = "drop") %>%
    dplyr::filter(k_studies >= 2L)
  actual = primary_summary[
    primary_summary$Outcome == outcome &
      primary_summary$Protocol_category == "Main",
    , drop = FALSE
  ]
  if (nrow(actual) != nrow(expected)) return(FALSE)
  if (!nrow(expected)) return(TRUE)
  expected_key = paste(
    expected$Study_design, expected$Definition_signature,
    expected$Analysis_measure, expected$k_studies, sep = " || "
  )
  actual_key = paste(
    actual$Study_design, actual$Definition_signature,
    actual$Effect_measure, actual$k_studies, sep = " || "
  )
  setequal(expected_key, actual_key)
}
popf_primary_strata_ok = primary_design_strata_ok(
  "Clinically significant POPF (ISGPS/ISGPF grade B/C)"
)
morbidity_primary_strata_ok = primary_design_strata_ok(
  "Major morbidity (Clavien-Dindo >= IIIa)"
)

runtime_invariants = data.frame(
  Check = c(
    "Source record identifiers are present and unique",
    "Exploratory outcomes are excluded from protocol POOL",
    "Protocol mortality models use 30- or 90-day follow-up only",
    "CR-POPF primary models preserve design strata and include all eligible independent studies",
    "Major morbidity primary models preserve design strata and include all eligible independent studies",
    "Eligible 30-/90-day mortality is pooled only when at least two independent cohorts are available",
    "Pooled model records are independent by study",
    "All pooled estimates and confidence limits are finite"
  ),
  Status = c(
    "PASS",
    if (all(pool_data$Protocol_category != "Exploratory (not in amended list)")) "PASS" else "FAIL",
    if (!any(pool_data$Outcome == "Postoperative mortality" & !pool_data$Mortality_window_eligible)) "PASS" else "FAIL",
    if (popf_primary_strata_ok) "PASS" else "FAIL",
    if (morbidity_primary_strata_ok) "PASS" else "FAIL",
    if (mortality_pool_ok) "PASS" else "FAIL",
    if (!nrow(model_results_df) || all(model_results_df$k_records == model_results_df$k_studies)) "PASS" else "FAIL",
    if (!nrow(model_results_df) || all(
      is.finite(model_results_df$Random_effect_estimate) &
        is.finite(model_results_df$CI95_low) &
        is.finite(model_results_df$CI95_high)
    )) "PASS" else "FAIL"
  ),
  stringsAsFactors = FALSE
)
if (any(runtime_invariants$Status != "PASS")) {
  failed_checks = runtime_invariants$Check[runtime_invariants$Status != "PASS"]
  stop("Runtime protocol validation failed: ", paste(failed_checks, collapse = "; "), call. = FALSE)
}
save_tab(runtime_invariants, "11_runtime_protocol_invariants", "008_Protocol Audit")

# Remove stale forest figures from prior runs so the figure package reflects
# the current compact design rather than leaving superseded one-outcome plots.
for (folder in c("002_Study Level Output", "003_Forrest Plot",
                 "004_Pooled Plot", "007_Additional")) {
  old_figures = list.files(
    file.path(output_path, folder),
    pattern = "\\.(png|pdf|tiff)$", full.names = TRUE, ignore.case = TRUE
  )
  if (length(old_figures)) unlink(old_figures)
}

pool_pooled_rows = rows_with_pooled_summary(pool_plot_rows, primary_summary)
pool_individual_rows = rows_without_pooled_summary(pool_plot_rows, primary_summary)
sens_pooled_rows = rows_with_pooled_summary(sens_plot_rows, sens_summary)
sens_individual_rows = rows_without_pooled_summary(sens_plot_rows, sens_summary)
exploratory_pool_pooled_rows = rows_with_pooled_summary(
  exploratory_pool_plot_rows, exploratory_pool_summary
)
exploratory_pool_individual_rows = rows_without_pooled_summary(
  exploratory_pool_plot_rows, exploratory_pool_summary
)
exploratory_sens_pooled_rows = rows_with_pooled_summary(
  exploratory_sens_plot_rows, exploratory_sens_summary
)
exploratory_sens_individual_rows = rows_without_pooled_summary(
  exploratory_sens_plot_rows, exploratory_sens_summary
)

# Pooled forests combine compatible outcomes by clinical domain. The primary
# figure contains only endpoints with an actual multi-study pooled estimate.
write_primary_outcomes_figure(pool_pooled_rows, primary_summary)
write_domain_composite_figures("POOL", pool_pooled_rows, primary_summary, "004_Pooled Plot")
write_domain_composite_figures("BROAD_POPF", broad_popf_data, broad_popf_summary, "004_Pooled Plot")
write_domain_composite_figures("SENS", sens_pooled_rows, sens_summary, "007_Additional")
write_domain_composite_figures(
  "EXPLORATORY_POOL", exploratory_pool_pooled_rows,
  exploratory_pool_summary, "007_Additional"
)
write_domain_composite_figures(
  "EXPLORATORY_SENS", exploratory_sens_pooled_rows,
  exploratory_sens_summary, "007_Additional"
)

# One compact domain forest per measure holds all non-pooled individual evidence.
# Single-study outcomes therefore live with individual-study outputs, not in
# pooled folders; they receive no artificial summary diamond.
individual_evidence_rows = dplyr::bind_rows(
  pool_individual_rows, sens_individual_rows,
  exploratory_pool_individual_rows, exploratory_sens_individual_rows,
  unpooled_plot_rows
)
write_domain_composite_figures(
  "INDIVIDUAL_EVIDENCE", individual_evidence_rows, data.frame(),
  "002_Study Level Output"
)

# Dedicated, protocol-ordered evidence package. Clinical outcomes remain
# separate panels; standardisation harmonises the data structure, not distinct
# clinical constructs into one shared effect estimate.
protocol_output_root = "010_Protocol Outcomes"
primary_outcome_names = c(
  "Clinically significant POPF (ISGPS/ISGPF grade B/C)",
  "Major morbidity (Clavien-Dindo >= IIIa)",
  "Postoperative mortality"
)
primary_focus_rows = pool_data[
  pool_data$Outcome %in% primary_outcome_names &
    pool_data$Role == "POOL", , drop = FALSE
]
primary_focus_rows$Protocol_panel = dplyr::case_when(
  primary_focus_rows$Outcome == primary_outcome_names[1] ~
    "CR-POPF — confirmed ISGPS/ISGPF grade B/C",
  primary_focus_rows$Outcome == primary_outcome_names[2] ~
    "Major morbidity — Clavien-Dindo grade III or higher",
  primary_focus_rows$Outcome == primary_outcome_names[3] ~
    paste0("Postoperative mortality — ", primary_focus_rows$Mortality_window),
  TRUE ~ primary_focus_rows$Outcome
)
broad_popf_focus_rows = broad_popf_data
broad_popf_focus_rows$Protocol_panel =
  "POPF — any reported grade (mixed-grading sensitivity)"
broad_mortality_focus_rows = broad_mortality_data
broad_mortality_focus_rows$Protocol_panel =
  "Mortality — all reported follow-up windows (sensitivity)"
primary_focus_rows_all = dplyr::bind_rows(
  primary_focus_rows, broad_popf_focus_rows, broad_mortality_focus_rows
)
primary_focus_summary = dplyr::bind_rows(
  primary_summary[
    primary_summary$Outcome %in% primary_outcome_names &
      primary_summary$Protocol_category == "Main", , drop = FALSE
  ],
  broad_popf_summary,
  broad_mortality_summary
)

# Save the study-level 2x2 tables explicitly as event/no-event counts. The
# primary and broad sensitivity rows can overlap by design, but their
# Analysis_set labels make each estimand and population definition auditable.
primary_2x2_rows = primary_focus_rows
primary_2x2_rows$Analysis_set = "POOL_PRIMARY"
broad_popf_2x2_rows = broad_popf_data
broad_popf_2x2_rows$Analysis_set = "BROAD_POPF"
broad_mortality_2x2_rows = broad_mortality_data
broad_mortality_2x2_rows$Analysis_set = "BROAD_MORTALITY"
secondary_2x2_rows = focused_secondary_data[
  focused_secondary_data$Data_type == "binary", , drop = FALSE
]
secondary_2x2_rows$Analysis_set = "FOCUSED_SECONDARY"
preoperative_2x2_rows = focused_preoperative_data[
  focused_preoperative_data$Data_type == "binary", , drop = FALSE
]
preoperative_2x2_rows$Analysis_set = "FOCUSED_PREOPERATIVE"
protocol_focused_binary_rows = dplyr::bind_rows(
  primary_2x2_rows, broad_popf_2x2_rows,
  broad_mortality_2x2_rows, secondary_2x2_rows,
  preoperative_2x2_rows
)
protocol_focused_binary_2x2 = protocol_focused_binary_rows %>%
  dplyr::transmute(
    Analysis_set, ES_number, Study, Study_year, Study_design, Outcome,
    Definition_label, Protocol_category, Dataset, Effect_measure = Analysis_measure,
    EUS_events = Exp_value_num,
    EUS_no_events = Exp_n_num - Exp_value_num,
    EUS_total = Exp_n_num,
    ERCP_events = Ctrl_value_num,
    ERCP_no_events = Ctrl_n_num - Ctrl_value_num,
    ERCP_total = Ctrl_n_num,
    Source_URL, Source_location, Comments, Derived_flag, Comparability_caution
  )
protocol_focused_binary_2x2$Valid_2x2 = with(
  protocol_focused_binary_2x2,
  is.finite(EUS_events) & is.finite(EUS_no_events) &
    is.finite(ERCP_events) & is.finite(ERCP_no_events) &
    EUS_events >= 0 & EUS_no_events >= 0 &
    ERCP_events >= 0 & ERCP_no_events >= 0 &
    EUS_total >= 5 & ERCP_total >= 5 &
    EUS_events + EUS_no_events == EUS_total &
    ERCP_events + ERCP_no_events == ERCP_total
)
if (nrow(protocol_focused_binary_2x2) &&
    any(!protocol_focused_binary_2x2$Valid_2x2)) {
  stop("Protocol-focused binary data contain an invalid event/no-event 2x2 table.", call. = FALSE)
}
save_tab(
  protocol_focused_binary_2x2, "01_binary_2x2_data",
  file.path(protocol_output_root, "01_Data")
)

protocol_focused_continuous_data = focused_secondary_data[
  focused_secondary_data$Data_type == "continuous", , drop = FALSE
] %>%
  dplyr::transmute(
    ES_number, Study, Study_year, Study_design, Outcome, Definition_label,
    Dataset, Exp_n = Exp_n_num, EUS_mean = Exp_analysis_value_num,
    EUS_SD = Exp_analysis_SD_num, ERCP_n = Ctrl_n_num,
    ERCP_mean = Ctrl_analysis_value_num, ERCP_SD = Ctrl_analysis_SD_num,
    Statistic, Conversion, Median_conversion_status, Source_URL,
    Source_location, Comments
  )
save_tab(
  protocol_focused_continuous_data, "02_continuous_study_data",
  file.path(protocol_output_root, "01_Data")
)

focused_secondary_summary = model_results_df[
  model_results_df$Analysis_set == "FOCUSED_SECONDARY", , drop = FALSE
]
focused_primary_results = dplyr::bind_rows(
  primary_focus_summary, focused_secondary_summary,
  focused_preoperative_summary
)
save_tab(
  focused_primary_results, "03_protocol_focused_pooled_results",
  file.path(protocol_output_root, "01_Data")
)

# Protocol outcome inventory: document which outcomes can be pooled now and
# why others remain narrative/unpooled. Counts are computed from independent
# surgical studies, never from repeated cohort rows.
count_focus_studies = function(x) {
  if (is.null(x) || !nrow(x)) return(0L)
  dplyr::n_distinct(x$Study)
}
strict_popf_rows = primary_focus_rows[
  primary_focus_rows$Outcome == primary_outcome_names[1], , drop = FALSE
]
major_morbidity_rows = primary_focus_rows[
  primary_focus_rows$Outcome == primary_outcome_names[2], , drop = FALSE
]
protocol_mortality_rows = primary_focus_rows[
  primary_focus_rows$Outcome == primary_outcome_names[3], , drop = FALSE
]
obstruction_records = dat[
  dat$Protocol_category == "Additional: preoperative" &
    grepl("obstruction|stent dysfunction|migration",
          tolower(paste(dat$Outcome_source, dat$Outcome)), perl = TRUE),
  , drop = FALSE
]
ssi_records = dat[
  grepl("surgical site infection", tolower(paste(dat$Outcome_source, dat$Outcome))),
  , drop = FALSE
]
intraop_comp_records = dat[
  dat$Protocol_category == "Additional: intraoperative" &
    grepl("intraoperative complication", tolower(dat$Outcome_source)),
  , drop = FALSE
]
protocol_outcome_status = data.frame(
  Priority = c(
    "Primary", "Primary sensitivity", "Primary", "Primary sensitivity",
    "Primary", rep("Secondary", 13)
  ),
  Outcome = c(
    "CR-POPF, grade B/C (strict)",
    "Reported POPF, all available grades (broad sensitivity)",
    "Major morbidity, Clavien-Dindo III+",
    "Postoperative mortality (all reported follow-up windows)",
    "Postoperative mortality (protocol 30/90-day window)",
    "Recurrent biliary obstruction / stent dysfunction composite (components may overlap)",
    "Stent obstruction (separate component)",
    "Stent migration (separate component)",
    "Operation time",
    "Intraoperative blood loss",
    "Intraoperative complications",
    "R0 resection",
    "Any postoperative complication",
    "Biliary leak / fistula",
    "Chyle leak / chylous ascites",
    "Postoperative bleeding / PPH (broad sensitivity)",
    "Intra-abdominal infection / collection",
    "Surgical site infection"
  ),
  Studies_with_extractable_or_relevant_records = c(
    count_focus_studies(strict_popf_rows),
    count_focus_studies(broad_popf_data),
    count_focus_studies(major_morbidity_rows),
    count_focus_studies(broad_mortality_data),
    count_focus_studies(protocol_mortality_rows),
    dplyr::n_distinct(obstruction_records$Study),
    count_focus_studies(focused_preoperative_data[focused_preoperative_data$Outcome == "Stent obstruction before surgery", , drop = FALSE]),
    count_focus_studies(focused_preoperative_data[focused_preoperative_data$Outcome == "Stent migration before surgery", , drop = FALSE]),
    count_focus_studies(focused_secondary_data[focused_secondary_data$Outcome == "Operative time (minutes)", ]),
    count_focus_studies(focused_secondary_data[focused_secondary_data$Outcome == "Intraoperative blood loss (mL)", ]),
    dplyr::n_distinct(intraop_comp_records$Study),
    count_focus_studies(focused_secondary_data[focused_secondary_data$Outcome == "R0 resection", ]),
    count_focus_studies(focused_secondary_data[grepl("^Any postoperative complication", focused_secondary_data$Outcome), ]),
    count_focus_studies(focused_secondary_data[grepl("^Biliary leak", focused_secondary_data$Outcome), ]),
    count_focus_studies(focused_secondary_data[grepl("^Chyle leak", focused_secondary_data$Outcome), ]),
    count_focus_studies(focused_secondary_data[focused_secondary_data$Outcome == "Postoperative bleeding / PPH (broad sensitivity)", , drop = FALSE]),
    count_focus_studies(focused_secondary_data[grepl("^Intra-abdominal infection", focused_secondary_data$Outcome), ]),
    dplyr::n_distinct(ssi_records$Study)
  ),
  Studies_in_pooled_model = c(
    if (nrow(popf_primary)) popf_primary$k_studies[1] else 0L,
    if (nrow(broad_popf_summary)) broad_popf_summary$k_studies[1] else 0L,
    if (nrow(morbidity_primary)) morbidity_primary$k_studies[1] else 0L,
    if (nrow(broad_mortality_summary)) broad_mortality_summary$k_studies[1] else 0L,
    if (nrow(mortality_primary)) mortality_primary$k_studies[1] else 0L,
    0L,
    if (any(focused_preoperative_summary$Outcome == "Stent obstruction before surgery")) focused_preoperative_summary$k_studies[focused_preoperative_summary$Outcome == "Stent obstruction before surgery"][1] else 0L,
    if (any(focused_preoperative_summary$Outcome == "Stent migration before surgery")) focused_preoperative_summary$k_studies[focused_preoperative_summary$Outcome == "Stent migration before surgery"][1] else 0L,
    if (any(focused_secondary_summary$Outcome == "Operative time (minutes)")) focused_secondary_summary$k_studies[focused_secondary_summary$Outcome == "Operative time (minutes)"][1] else 0L,
    if (any(focused_secondary_summary$Outcome == "Intraoperative blood loss (mL)")) focused_secondary_summary$k_studies[focused_secondary_summary$Outcome == "Intraoperative blood loss (mL)"][1] else 0L,
    0L,
    if (any(focused_secondary_summary$Outcome == "R0 resection")) focused_secondary_summary$k_studies[focused_secondary_summary$Outcome == "R0 resection"][1] else 0L,
    if (any(grepl("^Any postoperative complication", focused_secondary_summary$Outcome))) focused_secondary_summary$k_studies[grepl("^Any postoperative complication", focused_secondary_summary$Outcome)][1] else 0L,
    if (any(grepl("^Biliary leak", focused_secondary_summary$Outcome))) focused_secondary_summary$k_studies[grepl("^Biliary leak", focused_secondary_summary$Outcome)][1] else 0L,
    if (any(grepl("^Chyle leak", focused_secondary_summary$Outcome))) focused_secondary_summary$k_studies[grepl("^Chyle leak", focused_secondary_summary$Outcome)][1] else 0L,
    if (any(focused_secondary_summary$Outcome == "Postoperative bleeding / PPH (broad sensitivity)")) focused_secondary_summary$k_studies[focused_secondary_summary$Outcome == "Postoperative bleeding / PPH (broad sensitivity)"][1] else 0L,
    if (any(grepl("^Intra-abdominal infection", focused_secondary_summary$Outcome))) focused_secondary_summary$k_studies[grepl("^Intra-abdominal infection", focused_secondary_summary$Outcome)][1] else 0L,
    0L
  ),
  Decision = c(
    "Pool strict grade B/C only",
    "Pool separately; do not relabel as strict CR-POPF",
    "Pool strict Clavien-Dindo III+",
    "Pool as sensitivity only; mixed in-hospital / unknown / 90-day follow-up",
    "Pool protocol 90-day mortality; two independent cohorts contribute",
    "Do not pool as a single composite: obstruction and migration may overlap at patient level",
    "Pool obstruction separately; do not add migration events",
    "Pool migration separately; do not add obstruction events",
    "Pool MD in minutes; medians converted to means/SDs",
    "Pool MD in mL; medians converted to means/SDs",
    "Not poolable: no comparative event counts extracted",
    "Pool RR; denominators are non-missing resection-margin assessments",
    "Pool separately as mixed 30-/90-day follow-up sensitivity",
    "Pool broad leak/fistula sensitivity; grade B/C is not confirmed in all cohorts",
    "Pool broad sensitivity; grade definitions differ or are unstated",
    "Pool broad postoperative bleeding/PPH sensitivity; Janet uses a broader bleeding label",
    "Pool broad infection/collection category; interpretation cautious",
    "Not poolable: one usable study and a second internally inconsistent extraction"
  ),
  stringsAsFactors = FALSE
)
extra_outcome_status = data.frame(
  Priority = c("Secondary", "Preoperative exploratory", "Preoperative exploratory", "Preoperative exploratory"),
  Outcome = c(
    "Hospital length of stay (days)",
    "Preoperative drainage-related adverse events",
    "Preoperative cholangitis / sepsis",
    "Post-drainage pancreatitis"
  ),
  Studies_with_extractable_or_relevant_records = c(
    count_focus_studies(focused_secondary_data[focused_secondary_data$Outcome == "Hospital length of stay (days; mixed reporting)", , drop = FALSE]),
    count_focus_studies(focused_preoperative_data[focused_preoperative_data$Outcome == "Preoperative drainage-related adverse events (broad composite)", , drop = FALSE]),
    count_focus_studies(focused_preoperative_data[focused_preoperative_data$Outcome == "Preoperative cholangitis / sepsis", , drop = FALSE]),
    count_focus_studies(focused_preoperative_data[focused_preoperative_data$Outcome == "Post-drainage pancreatitis", , drop = FALSE])
  ),
  Studies_in_pooled_model = c(
    if (any(focused_secondary_summary$Outcome == "Hospital length of stay (days; mixed reporting)")) focused_secondary_summary$k_studies[focused_secondary_summary$Outcome == "Hospital length of stay (days; mixed reporting)"][1] else 0L,
    if (any(focused_preoperative_summary$Outcome == "Preoperative drainage-related adverse events (broad composite)")) focused_preoperative_summary$k_studies[focused_preoperative_summary$Outcome == "Preoperative drainage-related adverse events (broad composite)"][1] else 0L,
    if (any(focused_preoperative_summary$Outcome == "Preoperative cholangitis / sepsis")) focused_preoperative_summary$k_studies[focused_preoperative_summary$Outcome == "Preoperative cholangitis / sepsis"][1] else 0L,
    if (any(focused_preoperative_summary$Outcome == "Post-drainage pancreatitis")) focused_preoperative_summary$k_studies[focused_preoperative_summary$Outcome == "Post-drainage pancreatitis"][1] else 0L
  ),
  Decision = c(
    "Pool as exploratory MD; converted/assumed arm summaries require source verification",
    "Separate exploratory pool; source composite definitions differ",
    "Separate exploratory pool; Janet 2023 includes sepsis",
    "Separate exploratory pool; drainage-related, before surgery"
  ),
  stringsAsFactors = FALSE
)
protocol_outcome_status = rbind(protocol_outcome_status, extra_outcome_status)
save_tab(
  protocol_outcome_status, "00_protocol_outcome_status",
  file.path(protocol_output_root, "01_Data")
)

write_protocol_focused_forest(
  primary_focus_rows_all, primary_focus_summary,
  "Protocol_Primary_Outcomes_RR", file.path(protocol_output_root, "02_Figures/01_Primary"),
  "Primary outcomes and sensitivities", "RR", ncol = 1L
)
secondary_binary_rows = focused_secondary_data[
  focused_secondary_data$Data_type == "binary", , drop = FALSE
]
secondary_binary_rows$Protocol_panel = secondary_binary_rows$Outcome
write_protocol_focused_forest(
  secondary_binary_rows, focused_secondary_summary,
  "Protocol_Secondary_Binary_Outcomes_RR",
  file.path(protocol_output_root, "02_Figures/02_Secondary"),
  "Secondary postoperative outcomes", "RR", ncol = 1L
)
secondary_continuous_rows = focused_secondary_data[
  focused_secondary_data$Data_type == "continuous", , drop = FALSE
]
secondary_continuous_rows$Protocol_panel = secondary_continuous_rows$Outcome
write_protocol_focused_forest(
  secondary_continuous_rows, focused_secondary_summary,
  "Protocol_Secondary_Continuous_Outcomes_MD",
  file.path(protocol_output_root, "02_Figures/02_Secondary"),
  "Secondary continuous outcomes", "MD", ncol = 1L
)
write_protocol_focused_forest(
  focused_preoperative_data[focused_preoperative_data$Data_type == "binary", , drop = FALSE],
  focused_preoperative_summary,
  "Protocol_Preoperative_Outcomes_RR",
  file.path(protocol_output_root, "02_Figures/03_Preoperative"),
  "Preoperative drainage outcomes", "RR", ncol = 1L
)

# ---- 13 | Data coverage visualisation -------------------------------------
role_levels = c("POOL", "SENS", "SINGLE", "DESC", "INDIRECT", "NODATA")
coverage = dat %>%
  dplyr::mutate(Role_rank = match(Role, role_levels)) %>%
  dplyr::mutate(Outcome_panel = compact_outcome_panel(.)) %>%
  dplyr::group_by(Outcome_panel, Study) %>%
  dplyr::slice_min(order_by = Role_rank, n = 1, with_ties = FALSE) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(Role = factor(Role, levels = role_levels),
                Outcome_panel = Outcome_panel)
wrapped_coverage = wrap_forest_strip(coverage$Outcome_panel, 40)
coverage$Outcome_panel = factor(
  wrapped_coverage,
  levels = rev(unique(wrapped_coverage))
)
p_coverage = ggplot2::ggplot(coverage, ggplot2::aes(x = Study, y = Outcome_panel, fill = Role)) +
  ggplot2::geom_tile(colour = "white", linewidth = 0.7) +
  ggplot2::scale_fill_manual(
    values = c(
      "POOL" = col_eus, "SENS" = "#6BAED6", "SINGLE" = "#9ECAE1",
      "DESC" = "#D9D9D9", "INDIRECT" = "#FDD0A2", "NODATA" = "#F7F7F7"
    ),
    drop = FALSE, name = "Extraction role"
  ) +
  ggplot2::scale_x_discrete(position = "top") +
  ggplot2::labs(
    title = "Outcome coverage by study",
    x = NULL, y = NULL,
    caption = NULL
  ) +
  theme_pub(8.5) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(angle = 30, hjust = 0),
    axis.line = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
    legend.key.size = grid::unit(0.35, "cm"),
    panel.grid = ggplot2::element_blank()
  )
fig1_tiff_path = save_publication_plot(
  p_coverage, "Fig1_outcome_coverage", "003_Forrest Plot", 10,
  max(7, 0.30 * nlevels(coverage$Outcome_panel) + 2)
)
plot_index[[length(plot_index) + 1L]] = data.frame(
  Analysis_set = "INPUT_SUMMARY", Outcome = "Outcome coverage by study",
  Effect_measure = "Coverage", Definition_panels = nlevels(coverage$Outcome_panel),
  Study_effects = dplyr::n_distinct(coverage$Study), Pooled_estimates = 0L,
  Figure_PNG = file.path("003_Forrest Plot", "Fig1_outcome_coverage.png"),
  Figure_PDF = file.path("003_Forrest Plot", "Fig1_outcome_coverage.pdf"),
  Figure_TIFF = file.path("003_Forrest Plot", basename(fig1_tiff_path)),
  stringsAsFactors = FALSE
)

# Study design and publication year overview.
study_overview_plot = study_overview %>%
  dplyr::distinct(Study, Study_year, Study_design) %>%
  dplyr::mutate(Study = factor(Study, levels = rev(study_overview$Study[order(study_overview$Study_year)])))
p_study_design = ggplot2::ggplot(
  study_overview_plot,
  ggplot2::aes(x = Study_year, y = Study, colour = Study_design)
) +
  ggplot2::geom_point(size = 3) +
  ggplot2::scale_x_continuous(breaks = sort(unique(study_overview_plot$Study_year))) +
  ggplot2::labs(title = "Included studies", x = "Publication year", y = NULL, colour = "Design") +
  theme_pub(9) +
  ggplot2::theme(axis.text.y = ggplot2::element_text(size = 8))
save_plot(p_study_design, "Fig0A_study_design_year", "002_Study Level Output", 9, 4.8)
plot_index[[length(plot_index) + 1L]] = data.frame(
  Analysis_set = "INPUT_SUMMARY", Outcome = "Study design and publication year",
  Effect_measure = "Descriptive", Definition_panels = 1L, Study_effects = nrow(study_overview_plot),
  Pooled_estimates = 0L, Figure_PNG = file.path("002_Study Level Output", "Fig0A_study_design_year.png"),
  Figure_PDF = file.path("002_Study Level Output", "Fig0A_study_design_year.pdf"),
  Figure_TIFF = NA_character_, stringsAsFactors = FALSE
)

# Largest observed outcome-level arm denominators within each extracted dataset.
# Values are not summed across outcomes or overlapping dataset definitions.
dataset_plot_data = dataset_characteristics %>%
  dplyr::mutate(
    Dataset_class = ifelse(is.na(Dataset_class) | !nzchar(Dataset_class), "Other/unclear", Dataset_class),
    Dataset_short = dplyr::case_when(
      grepl("whole randomized cohort", Dataset, ignore.case = TRUE) ~ "Whole RCT (ITT)",
      grepl("PD subgroup by randomized arm", Dataset, ignore.case = TRUE) ~ "PD subgroup by arm",
      grepl("^PD subgroup$", trimws(Dataset), ignore.case = TRUE) ~ "PD subgroup",
      grepl("ITT and as-treated", Dataset, ignore.case = TRUE) ~ "ITT / as-treated",
      grepl("ITT: first-intent", Dataset, ignore.case = TRUE) ~ "ITT (PD-only)",
      grepl("PSM.*PDAC", Dataset, ignore.case = TRUE) ~ "Matched PDAC",
      grepl("unmatched", Dataset, ignore.case = TRUE) ~ "Unmatched PD-only",
      grepl("PSM|matched", Dataset, ignore.case = TRUE) ~ "Matched PD-only",
      grepl("as-treated", Dataset, ignore.case = TRUE) ~ "As-treated PD-only",
      grepl("per attempt", Dataset, ignore.case = TRUE) ~ "Per attempt",
      grepl("mixed EUS-BD", Dataset, ignore.case = TRUE) ~ "Mixed EUS-BD",
      grepl("EUS-CDS arm only", Dataset, ignore.case = TRUE) ~ "EUS-CDS only",
      grepl("all-comer", Dataset, ignore.case = TRUE) ~ "All-comer RCT",
      grepl("^all$", trimws(Dataset), ignore.case = TRUE) ~ "All cohort",
      TRUE ~ "Other cohort"
    ),
    Dataset_label = paste0(Study, " — ", Dataset_short),
    EUS_CDS_N_max = as.numeric(EUS_CDS_N_max),
    ERCP_N_max = as.numeric(ERCP_N_max)
  )
dataset_n_long = dplyr::bind_rows(
  dataset_plot_data %>%
    dplyr::transmute(Dataset_label, Study, Arm = "EUS arm", N = EUS_CDS_N_max),
  dataset_plot_data %>%
    dplyr::transmute(Dataset_label, Study, Arm = "ERCP", N = ERCP_N_max)
) %>% dplyr::filter(is.finite(N), N > 0)
dataset_n_levels = rev(unique(dataset_plot_data$Dataset_label[
  dataset_plot_data$Dataset_label %in% unique(as.character(dataset_n_long$Dataset_label))
]))
dataset_n_long$Dataset_label = factor(dataset_n_long$Dataset_label, levels = dataset_n_levels)
p_dataset_n = ggplot2::ggplot(
  dataset_n_long,
  ggplot2::aes(x = N, y = Dataset_label, colour = Arm, shape = Arm)
) +
  ggplot2::geom_point(size = 2.7, position = ggplot2::position_dodge(width = 0.48)) +
  ggplot2::scale_x_log10(
    breaks = c(4, 5, 10, 25, 50, 100, 250, 500, 1000),
    labels = c("4", "5", "10", "25", "50", "100", "250", "500", "1,000")
  ) +
  ggplot2::scale_colour_manual(values = c("EUS arm" = col_eus, "ERCP" = col_pool)) +
  ggplot2::labs(
    title = "Reported arm sizes by cohort",
    x = "Participants (log scale)", y = NULL, colour = NULL, shape = NULL,
    caption = "Largest outcome-level N per arm; overlapping cohorts are not summed."
  ) +
  theme_pub(8.5) +
  ggplot2::theme(axis.text.y = ggplot2::element_text(size = 7.2))
dataset_n_height = max(7.5, 0.34 * nlevels(dataset_n_long$Dataset_label) + 2.5)
save_plot(p_dataset_n, "Fig0B_dataset_arm_denominators", "002_Study Level Output", 10.5, dataset_n_height)
plot_index[[length(plot_index) + 1L]] = data.frame(
  Analysis_set = "INPUT_SUMMARY", Outcome = "Largest arm denominators by dataset",
  Effect_measure = "Descriptive", Definition_panels = nlevels(dataset_n_long$Dataset_label),
  Study_effects = dplyr::n_distinct(dataset_n_long$Study), Pooled_estimates = 0L,
  Figure_PNG = file.path("002_Study Level Output", "Fig0B_dataset_arm_denominators.png"),
  Figure_PDF = file.path("002_Study Level Output", "Fig0B_dataset_arm_denominators.pdf"),
  Figure_TIFF = NA_character_, stringsAsFactors = FALSE
)

# Extraction-record composition: source rows are counted, not participants.
role_order = c("POOL", "SENS", "SINGLE", "DESC", "INDIRECT", "NODATA")
role_summary = dat %>%
  dplyr::count(Study, Role, name = "Records") %>%
  dplyr::mutate(Role = factor(Role, levels = role_order))
p_roles = ggplot2::ggplot(
  role_summary, ggplot2::aes(x = Study, y = Records, fill = Role)
) +
  ggplot2::geom_col(width = 0.72) +
  ggplot2::scale_fill_brewer(palette = "Set2", drop = FALSE) +
  ggplot2::labs(
    title = "Extraction records by study",
    x = NULL, y = "Source records", fill = NULL
  ) +
  theme_pub(8.5) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(angle = 28, hjust = 1, size = 7.5),
    legend.position = "bottom"
  )
save_plot(p_roles, "Fig0C_extraction_role_counts", "002_Study Level Output", 9.5, 5.2)
plot_index[[length(plot_index) + 1L]] = data.frame(
  Analysis_set = "INPUT_SUMMARY", Outcome = "Extraction records by study and role",
  Effect_measure = "Counts", Definition_panels = 1L, Study_effects = dplyr::n_distinct(role_summary$Study),
  Pooled_estimates = 0L, Figure_PNG = file.path("002_Study Level Output", "Fig0C_extraction_role_counts.png"),
  Figure_PDF = file.path("002_Study Level Output", "Fig0C_extraction_role_counts.pdf"),
  Figure_TIFF = NA_character_, stringsAsFactors = FALSE
)

# ---- 14 | Additional statistical analyses ---------------------------------