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
      return("LEFT: RR < 1 favours ERCP  |  RIGHT: RR > 1 favours EUS-CDS")
    }
    return("LEFT: RR < 1 favours EUS-CDS  |  RIGHT: RR > 1 favours ERCP")
  }
  if (measure == "HR") {
    return("LEFT: HR < 1 means lower event hazard with EUS-CDS  |  RIGHT: HR > 1 means lower event hazard with ERCP")
  }
  if (measure %in% c("MD", "SMD")) {
    if (lower_is_better) {
      return("LEFT: negative MD = lower with EUS-CDS (favours EUS-CDS)  |  RIGHT: positive MD = lower with ERCP (favours ERCP)")
    }
    return("LEFT: negative MD = lower with EUS-CDS  |  RIGHT: positive MD = lower with ERCP (clinical benefit is outcome-specific)")
  }
  ""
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
        "Direction is outcome-specific. Adverse-event panels: LEFT of RR = 1 (RR < 1) favours EUS-CDS;",
        "RIGHT of RR = 1 (RR > 1) favours ERCP. Success panels (including R0 resection) are reversed."
      ))
    }
    if (!is.null(outcome) && grepl(
      "success|r0 resection|successful drainage|patency",
      outcome, ignore.case = TRUE
    )) {
      return("LEFT of RR = 1 (RR < 1) favours ERCP; RIGHT of RR = 1 (RR > 1) favours EUS-CDS.")
    }
    return("LEFT of RR = 1 (RR < 1) favours EUS-CDS; RIGHT of RR = 1 (RR > 1) favours ERCP.")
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
      Panel_label = vapply(seq_len(nrow(x)), function(i) {
        forest_panel_label(
          paste(x$Definition_label[i], x$Study_design[i], sep = "\n"),
          x$Outcome[i], measure
        )
      }, character(1)),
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
        Panel_label = forest_panel_label(
          paste(g$Definition_label, g$Study_design, sep = "\n"),
          outcome, measure
        ),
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
        caption = paste(forest_direction_caption(measure, outcome), forest_ci_caption),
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
      if (measure %in% c("RR", "HR", "MD", "SMD")) {
        direction_by_outcome = vapply(
          x$Outcome, function(z) forest_direction_label(z, measure), character(1)
        )
        x$Outcome_section = paste(x$Outcome_section, direction_by_outcome, sep = "\n")
      }
      study_plot = data.frame(
        Outcome_section = x$Outcome_section,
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
      plot_data$Outcome_section = factor(
        wrap_forest_strip(plot_data$Outcome_section, 34),
        levels = wrap_forest_strip(sort(unique(plot_data$Outcome_section)), 34)
      )
      plot_data = add_forest_y_positions(plot_data, "Outcome_section")
      y_breaks = plot_data$Y_position
      y_labels = plot_data$Study_label

      study_plot_data = plot_data[plot_data$Series == "Study", , drop = FALSE]
      pooled_plot_data = plot_data[plot_data$Series == "Pooled", , drop = FALSE]
      diamond_data = make_forest_ci_diamonds(plot_data, "Outcome_section")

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
          caption = paste(
            forest_direction_caption(measure, composite = TRUE),
            if (lane == "INDIVIDUAL_EVIDENCE") {
              "Squares = study estimates; dashed line = no effect."
            } else {
              forest_ci_caption
            }
          )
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
  # Publication-oriented summary forest plot.
  # Each endpoint is its own panel; rows are study-level estimates followed by
  # the pooled estimate. The y scale is discrete within each facet so study
  # labels do not become detached from their confidence intervals.
  outcomes = c(
    "Clinically significant POPF (ISGPS/ISGPF grade B/C)",
    "Major morbidity (Clavien-Dindo >= IIIa)",
    "Postoperative mortality"
  )

  x = rows_with_pooled_summary(lane_rows, lane_summary)
  x = x[
    x$Outcome %in% outcomes &
      x$Protocol_category == "Main" &
      x$Analysis_measure == "RR",
    , drop = FALSE
  ]
  if (!nrow(x)) return(invisible(NULL))

  x$Endpoint_panel = paste(
    compact_outcome_panel(x),
    vapply(x$Outcome, function(z) forest_direction_label(z, "RR"), character(1)),
    sep = "\n"
  )

  study_plot = data.frame(
    Endpoint_panel = x$Endpoint_panel,
    Study_label = compact_study_label(x$Study, x$Dataset_class),
    Estimate = x$Estimate,
    CI_low = x$CI95_low_calc,
    CI_high = x$CI95_high_calc,
    Series = "Study",
    stringsAsFactors = FALSE
  )

  pooled_parts = list()
  strata = unique(x[, c(
    "Outcome", "Definition_signature", "Definition_label",
    "Study_design", "Protocol_category", "Mortality_window", "Endpoint_panel"
  ), drop = FALSE])

  for (j in seq_len(nrow(strata))) {
    g = strata[j, , drop = FALSE]
    pooled = lane_summary[
      lane_summary$Outcome == g$Outcome &
        lane_summary$Effect_measure == "RR" &
        lane_summary$Definition_signature == g$Definition_signature &
        lane_summary$Study_design == g$Study_design &
        lane_summary$Protocol_category == g$Protocol_category &
        lane_summary$Mortality_window == g$Mortality_window,
      , drop = FALSE
    ]
    if (!nrow(pooled)) next

    pooled_parts[[length(pooled_parts) + 1L]] = data.frame(
      Endpoint_panel = g$Endpoint_panel,
      Study_label = "Pooled estimate",
      Estimate = pooled$Random_effect_estimate[1],
      CI_low = pooled$CI95_low[1],
      CI_high = pooled$CI95_high[1],
      Series = "Pooled",
      stringsAsFactors = FALSE
    )
  }

  if (!length(pooled_parts)) {
    stop("Primary endpoints have study rows but no matched pooled summary estimates.", call. = FALSE)
  }
  study_plot$Study_label = disambiguate_panel_study_labels(
    study_plot$Endpoint_panel, study_plot$Study_label, study_plot$Series
  )
  plot_data = study_plot
  if (length(pooled_parts)) {
    plot_data = rbind(plot_data, do.call(rbind, pooled_parts))
  }

  plot_data = plot_data[
    is.finite(plot_data$Estimate) &
      is.finite(plot_data$CI_low) &
      is.finite(plot_data$CI_high) &
      plot_data$Estimate > 0 &
      plot_data$CI_low > 0 &
      plot_data$CI_high > 0,
    , drop = FALSE
  ]
  if (!nrow(plot_data)) return(invisible(NULL))

  plot_data$Endpoint_panel = factor(
    wrap_forest_strip(plot_data$Endpoint_panel, 52),
    levels = wrap_forest_strip(unique(study_plot$Endpoint_panel), 52)
  )
  plot_data$Series = factor(plot_data$Series, levels = c("Study", "Pooled"))
  plot_data = add_forest_y_positions(plot_data, "Endpoint_panel")
  y_breaks = plot_data$Y_position
  y_labels = plot_data$Study_label

  study_data = plot_data[plot_data$Series == "Study", , drop = FALSE]
  pooled_data = plot_data[plot_data$Series == "Pooled", , drop = FALSE]
  diamond_data = make_forest_ci_diamonds(plot_data, "Endpoint_panel")

  p = ggplot2::ggplot(
    plot_data,
    ggplot2::aes(x = Estimate, y = Y_position, colour = Series, shape = Series)
  ) +
    ggplot2::geom_vline(
      xintercept = 1,
      linetype = 2,
      colour = col_grey,
      linewidth = 0.45
    ) +
    ggplot2::geom_errorbar(
      data = study_data,
      ggplot2::aes(xmin = CI_low, xmax = CI_high),
      width = 0.16,
      orientation = "y",
      linewidth = 0.5
    ) +
    ggplot2::geom_point(
      data = study_data,
      size = 2.5,
      shape = 15
    ) +
    ggplot2::geom_polygon(
      data = diamond_data,
      ggplot2::aes(x = Diamond_x, y = Diamond_y, group = Diamond_group),
      inherit.aes = FALSE, fill = col_pool, colour = col_pool, linewidth = 0.7
    ) +
    ggplot2::geom_point(
      data = pooled_data,
      ggplot2::aes(x = Estimate, y = Y_position, colour = Series, shape = Series),
      size = 2.8, fill = col_pool
    ) +
    ggplot2::facet_wrap(
      ~Endpoint_panel,
      ncol = 1,
      scales = "free_y",
      strip.position = "top"
    ) +
    ggplot2::scale_y_continuous(
      breaks = y_breaks, labels = y_labels,
      expand = ggplot2::expansion(add = 0.45)
    ) +
    ggplot2::scale_x_log10(
      breaks = c(0.25, 0.5, 1, 2, 4, 8),
      labels = c("0.25", "0.5", "1", "2", "4", "8"),
      minor_breaks = NULL
    ) +
    ggplot2::scale_colour_manual(
      values = c("Study" = col_eus, "Pooled" = col_pool),
      labels = c(
        "Study" = "Individual study",
        "Pooled" = "Random-effects estimate"
      ),
      drop = FALSE
    ) +
    ggplot2::scale_shape_manual(
      values = c("Study" = 15, "Pooled" = 23),
      labels = c(
        "Study" = "Individual study",
        "Pooled" = "Random-effects estimate"
      ),
      drop = FALSE
    ) +
    ggplot2::labs(
      title = "Primary postoperative outcomes",
      subtitle = NULL,
      x = "Risk ratio (EUS-CDS versus ERCP)",
      y = NULL,
      colour = NULL,
      shape = NULL,
      caption = paste(
        "Adverse events: RR < 1 favours EUS-CDS; RR > 1 favours ERCP.",
        "Squares = studies; diamonds = pooled estimates; dashed line = no effect."
      )
    ) +
    theme_pub(9) +
    ggplot2::theme(
      strip.text = ggplot2::element_text(
        hjust = 0,
        face = "bold",
        size = 8.5
      ),
      axis.text.y = ggplot2::element_text(size = 7.5),
      axis.title.x = ggplot2::element_text(size = 9),
      panel.spacing = grid::unit(0.75, "lines"),
      legend.position = "bottom",
      plot.title = ggplot2::element_text(face = "bold", size = 12),
      plot.subtitle = ggplot2::element_blank(),
      plot.caption = ggplot2::element_text(size = 7.0, hjust = 0)
    )

  filename = "Fig2_primary_outcomes_combined"
  height = max(
    6.2,
    min(
      13.5,
      3.0 + 0.48 * nrow(plot_data) +
        1.15 * dplyr::n_distinct(plot_data$Endpoint_panel)
    )
  )

  tiff_path = save_publication_plot(
    p,
    filename,
    "004_Pooled Plot",
    width = 10.5,
    height = height
  )

  plot_index[[length(plot_index) + 1L]] <<- data.frame(
    Analysis_set = "POOL_PRIMARY_COMBINED",
    Outcome = "Protocol-specified postoperative outcomes",
    Effect_measure = "RR",
    Definition_panels = dplyr::n_distinct(plot_data$Endpoint_panel),
    Study_effects = sum(plot_data$Series == "Study"),
    Pooled_estimates = sum(plot_data$Series == "Pooled"),
    Figure_PNG = file.path("004_Pooled Plot", paste0(filename, ".png")),
    Figure_PDF = file.path("004_Pooled Plot", paste0(filename, ".pdf")),
    Figure_TIFF = file.path("004_Pooled Plot", basename(tiff_path)),
    stringsAsFactors = FALSE
  )

  invisible(tiff_path)
}

# Focused, protocol-ordered forests. Unlike the compact overview plots, these
# figures draw the pooled confidence interval as a filled four-point diamond,
# so the summary estimate is visibly distinct from each study square.
write_protocol_focused_forest = function(rows, summaries, filename, folder,
                                         title, measure, direction_caption,
                                         ncol = 1L) {
  if (is.null(rows) || !nrow(rows)) return(invisible(NULL))
  if (!"Protocol_panel" %in% names(rows)) rows$Protocol_panel = rows$Outcome
  if (measure %in% c("RR", "HR", "MD", "SMD")) {
    direction_by_outcome = vapply(
      rows$Outcome, function(z) forest_direction_label(z, measure), character(1)
    )
    rows$Protocol_panel = paste(rows$Protocol_panel, direction_by_outcome, sep = "\n")
  }
  study_plot = data.frame(
    Panel = rows$Protocol_panel,
    Study = rows$Study,
    Dataset_class = rows$Dataset_class,
    Study_label = compact_study_label(rows$Study, rows$Dataset_class),
    Estimate = rows$Estimate,
    CI_low = rows$CI95_low_calc,
    CI_high = rows$CI95_high_calc,
    Series = "Study",
    stringsAsFactors = FALSE
  )
  pooled_parts = list()
  strata = unique(rows[, c(
    "Outcome", "Definition_signature", "Study_design",
    "Analysis_measure", "Protocol_panel"
  ), drop = FALSE])
  for (j in seq_len(nrow(strata))) {
    g = strata[j, , drop = FALSE]
    pooled = summaries[
      summaries$Outcome == g$Outcome &
        summaries$Definition_signature == g$Definition_signature &
        summaries$Study_design == g$Study_design &
        summaries$Effect_measure == measure,
      , drop = FALSE
    ]
    if (!nrow(pooled)) next
    pooled_parts[[length(pooled_parts) + 1L]] = data.frame(
      Panel = g$Protocol_panel,
      Study = "Pooled estimate",
      Dataset_class = "",
      Study_label = "Pooled estimate",
      Estimate = pooled$Random_effect_estimate[1],
      CI_low = pooled$CI95_low[1],
      CI_high = pooled$CI95_high[1],
      Series = "Pooled",
      stringsAsFactors = FALSE
    )
  }
  plot_data = study_plot
  if (length(pooled_parts)) plot_data = rbind(plot_data, do.call(rbind, pooled_parts))
  valid = is.finite(plot_data$Estimate) &
    is.finite(plot_data$CI_low) & is.finite(plot_data$CI_high)
  if (measure %in% c("RR", "HR")) {
    valid = valid & plot_data$Estimate > 0 & plot_data$CI_low > 0 & plot_data$CI_high > 0
  }
  plot_data = plot_data[valid, , drop = FALSE]
  if (!nrow(plot_data)) return(invisible(NULL))
  plot_data$Study_label = disambiguate_panel_study_labels(
    plot_data$Panel, plot_data$Study_label, plot_data$Series
  )
  plot_data$Series = factor(plot_data$Series, levels = c("Study", "Pooled"))

  # Use panel-specific numeric y coordinates. This lets geom_polygon draw the
  # full confidence-interval diamond while retaining independent facet labels.
  plot_data$Y_position = NA_real_
  next_position = 0L
  for (panel in unique(plot_data$Panel)) {
    idx = which(plot_data$Panel == panel)
    study_idx = idx[plot_data$Series[idx] == "Study"]
    pooled_idx = idx[plot_data$Series[idx] == "Pooled"]
    if (length(pooled_idx)) plot_data$Y_position[pooled_idx] = next_position
    if (length(study_idx)) {
      plot_data$Y_position[study_idx] =
        next_position + rev(seq_len(length(study_idx)))
    }
    next_position = next_position + length(study_idx) + 2L
  }
  y_labels = setNames(plot_data$Study_label, as.character(plot_data$Y_position))
  study_data = plot_data[plot_data$Series == "Study", , drop = FALSE]
  pooled_data = plot_data[plot_data$Series == "Pooled", , drop = FALSE]
  diamond_parts = lapply(seq_len(nrow(pooled_data)), function(i) {
    y = pooled_data$Y_position[i]
    data.frame(
      Panel = pooled_data$Panel[i],
      Diamond_group = paste0("pooled_", i),
      Diamond_x = c(
        pooled_data$CI_low[i], pooled_data$Estimate[i],
        pooled_data$CI_high[i], pooled_data$Estimate[i]
      ),
      Diamond_y = c(y, y + 0.28, y, y - 0.28)
    )
  })
  diamond_data = if (length(diamond_parts)) do.call(rbind, diamond_parts) else data.frame()

  null_value = if (measure %in% c("RR", "HR")) 1 else 0
  p = ggplot2::ggplot() +
    ggplot2::geom_vline(
      xintercept = null_value, linetype = 2,
      colour = col_grey, linewidth = 0.45
    ) +
    ggplot2::geom_errorbar(
      data = study_data,
      ggplot2::aes(
        x = Estimate, y = Y_position,
        xmin = CI_low, xmax = CI_high, colour = Series
      ),
      width = 0.16, orientation = "y", linewidth = 0.55
    ) +
    ggplot2::geom_point(
      data = study_data,
      ggplot2::aes(x = Estimate, y = Y_position, colour = Series, shape = Series),
      size = 2.7
    ) +
    ggplot2::geom_polygon(
      data = diamond_data,
      ggplot2::aes(x = Diamond_x, y = Diamond_y, group = Diamond_group),
      fill = col_pool, colour = col_pool, linewidth = 0.7
    ) +
    ggplot2::geom_point(
      data = pooled_data,
      ggplot2::aes(x = Estimate, y = Y_position, colour = Series, shape = Series),
      size = 2.8, fill = col_pool, show.legend = TRUE
    ) +
    ggplot2::facet_wrap(
      ~Panel, ncol = ncol, scales = "free",
      strip.position = "top"
    ) +
    ggplot2::scale_y_continuous(
      breaks = function(limits) {
        z = as.numeric(names(y_labels))
        z[z >= floor(limits[1]) & z <= ceiling(limits[2])]
      },
      labels = function(breaks) unname(y_labels[as.character(as.integer(round(breaks)))]),
      expand = ggplot2::expansion(add = 0.45)
    ) +
    ggplot2::scale_colour_manual(
      values = c("Study" = col_eus, "Pooled" = col_pool),
      labels = c("Study" = "Individual study", "Pooled" = "Random-effects estimate"),
      drop = FALSE
    ) +
    ggplot2::scale_shape_manual(
      values = c("Study" = 15, "Pooled" = 23),
      labels = c("Study" = "Individual study", "Pooled" = "Random-effects estimate"),
      drop = FALSE
    ) +
    ggplot2::labs(
      title = title, x = forest_axis_label(measure), y = NULL,
      colour = NULL, shape = NULL,
      caption = paste(
        direction_caption,
        "Squares = study estimates; filled diamonds span the pooled 95% CI."
      )
    ) +
    theme_pub(9) +
    ggplot2::theme(
      strip.text = ggplot2::element_text(hjust = 0, face = "bold", size = 8.5),
      axis.text.y = ggplot2::element_text(size = 7.2),
      panel.spacing = grid::unit(0.9, "lines"),
      legend.position = "bottom",
      plot.title = ggplot2::element_text(face = "bold", size = 12),
      plot.caption = ggplot2::element_text(size = 7.2, hjust = 0)
    )
  if (measure %in% c("RR", "HR")) p = p + ggplot2::scale_x_log10()
  height = min(20, max(6.5, 2.8 + 1.05 * dplyr::n_distinct(plot_data$Panel) +
                        0.28 * nrow(plot_data)))
  save_plot(p, filename, folder, width = if (ncol > 1L) 13 else 10.5, height = height)
  plot_index[[length(plot_index) + 1L]] <<- data.frame(
    Analysis_set = if (grepl("primary", filename, ignore.case = TRUE)) {
      "PROTOCOL_FOCUSED_PRIMARY"
    } else {
      "PROTOCOL_FOCUSED_SECONDARY"
    },
    Outcome = title, Effect_measure = measure,
    Definition_panels = dplyr::n_distinct(plot_data$Panel),
    Study_effects = sum(plot_data$Series == "Study"),
    Pooled_estimates = sum(plot_data$Series == "Pooled"),
    Figure_PNG = file.path(folder, paste0(filename, ".png")),
    Figure_PDF = file.path(folder, paste0(filename, ".pdf")),
    Figure_TIFF = NA_character_, stringsAsFactors = FALSE
  )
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
runtime_invariants = data.frame(
  Check = c(
    "Source record identifiers are present and unique",
    "Exploratory outcomes are excluded from protocol POOL",
    "Protocol mortality models use 30- or 90-day follow-up only",
    "CR-POPF main outcome has two independent contributing studies",
    "Major morbidity main outcome has two independent contributing studies",
    "Single-study 90-day mortality is not pooled",
    "Pooled model records are independent by study",
    "All pooled estimates and confidence limits are finite"
  ),
  Status = c(
    "PASS",
    if (all(pool_data$Protocol_category != "Exploratory (not in amended list)")) "PASS" else "FAIL",
    if (!any(pool_data$Outcome == "Postoperative mortality" & !pool_data$Mortality_window_eligible)) "PASS" else "FAIL",
    if (nrow(popf_primary) == 1L && popf_primary$k_studies[1] == 2L) "PASS" else "FAIL",
    if (nrow(morbidity_primary) == 1L && morbidity_primary$k_studies[1] == 2L) "PASS" else "FAIL",
    if (!any(primary_summary$Outcome == "Postoperative mortality")) "PASS" else "FAIL",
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
    primary_summary$Outcome %in% primary_outcome_names[1:2] &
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
protocol_focused_binary_rows = dplyr::bind_rows(
  primary_2x2_rows, broad_popf_2x2_rows,
  broad_mortality_2x2_rows, secondary_2x2_rows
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
  primary_focus_summary, focused_secondary_summary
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
    rep("Secondary", 12)
  ),
  Outcome = c(
    "CR-POPF, grade B/C (strict)",
    "Reported POPF, all available grades (broad sensitivity)",
    "Major morbidity, Clavien-Dindo III+",
    "Postoperative mortality (all reported follow-up windows)",
    "Postoperative mortality (protocol 30/90-day window)",
    "Recurrent biliary obstruction / stent dysfunction",
    "Operation time",
    "Intraoperative blood loss",
    "Intraoperative complications",
    "R0 resection",
    "Any postoperative complication",
    "Biliary leak / fistula",
    "Chyle leak / chylous ascites",
    "Post-pancreatectomy haemorrhage",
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
    count_focus_studies(focused_secondary_data[focused_secondary_data$Outcome == "Operative time (minutes)", ]),
    count_focus_studies(focused_secondary_data[focused_secondary_data$Outcome == "Intraoperative blood loss (mL)", ]),
    dplyr::n_distinct(intraop_comp_records$Study),
    count_focus_studies(focused_secondary_data[focused_secondary_data$Outcome == "R0 resection", ]),
    count_focus_studies(focused_secondary_data[grepl("^Any postoperative complication", focused_secondary_data$Outcome), ]),
    count_focus_studies(focused_secondary_data[grepl("^Biliary leak", focused_secondary_data$Outcome), ]),
    count_focus_studies(focused_secondary_data[grepl("^Chyle leak", focused_secondary_data$Outcome), ]),
    count_focus_studies(focused_secondary_data[grepl("^Post-pancreatectomy haemorrhage", focused_secondary_data$Outcome), ]),
    count_focus_studies(focused_secondary_data[grepl("^Intra-abdominal infection", focused_secondary_data$Outcome), ]),
    dplyr::n_distinct(ssi_records$Study)
  ),
  Studies_in_pooled_model = c(
    if (nrow(popf_primary)) popf_primary$k_studies[1] else 0L,
    if (nrow(broad_popf_summary)) broad_popf_summary$k_studies[1] else 0L,
    if (nrow(morbidity_primary)) morbidity_primary$k_studies[1] else 0L,
    if (nrow(broad_mortality_summary)) broad_mortality_summary$k_studies[1] else 0L,
    0L,
    0L,
    if (any(focused_secondary_summary$Outcome == "Operative time (minutes)")) focused_secondary_summary$k_studies[focused_secondary_summary$Outcome == "Operative time (minutes)"][1] else 0L,
    if (any(focused_secondary_summary$Outcome == "Intraoperative blood loss (mL)")) focused_secondary_summary$k_studies[focused_secondary_summary$Outcome == "Intraoperative blood loss (mL)"][1] else 0L,
    0L,
    if (any(focused_secondary_summary$Outcome == "R0 resection")) focused_secondary_summary$k_studies[focused_secondary_summary$Outcome == "R0 resection"][1] else 0L,
    if (any(grepl("^Any postoperative complication", focused_secondary_summary$Outcome))) focused_secondary_summary$k_studies[grepl("^Any postoperative complication", focused_secondary_summary$Outcome)][1] else 0L,
    if (any(grepl("^Biliary leak", focused_secondary_summary$Outcome))) focused_secondary_summary$k_studies[grepl("^Biliary leak", focused_secondary_summary$Outcome)][1] else 0L,
    if (any(grepl("^Chyle leak", focused_secondary_summary$Outcome))) focused_secondary_summary$k_studies[grepl("^Chyle leak", focused_secondary_summary$Outcome)][1] else 0L,
    if (any(grepl("^Post-pancreatectomy haemorrhage", focused_secondary_summary$Outcome))) focused_secondary_summary$k_studies[grepl("^Post-pancreatectomy haemorrhage", focused_secondary_summary$Outcome)][1] else 0L,
    if (any(grepl("^Intra-abdominal infection", focused_secondary_summary$Outcome))) focused_secondary_summary$k_studies[grepl("^Intra-abdominal infection", focused_secondary_summary$Outcome)][1] else 0L,
    0L
  ),
  Decision = c(
    "Pool strict grade B/C only",
    "Pool separately; do not relabel as strict CR-POPF",
    "Pool strict Clavien-Dindo III+",
    "Pool as sensitivity only; mixed in-hospital / unknown / 90-day follow-up",
    "Only one qualifying 90-day cohort; retain study-level estimate",
    "Do not pool: Janet composite adds obstruction and migration without overlap data",
    "Pool MD in minutes; medians converted to means/SDs",
    "Pool MD in mL; medians converted to means/SDs",
    "Not poolable: no comparative event counts extracted",
    "Pool RR; denominators are non-missing resection-margin assessments",
    "Pool separately as mixed 30-/90-day follow-up sensitivity",
    "Pool broad leak/fistula sensitivity; grade B/C is not confirmed in all cohorts",
    "Pool broad sensitivity; grade definitions differ or are unstated",
    "Pool broad sensitivity; grade B/C is not confirmed in all cohorts",
    "Pool broad infection/collection category; interpretation cautious",
    "Not poolable: one usable study and a second internally inconsistent extraction"
  ),
  stringsAsFactors = FALSE
)
save_tab(
  protocol_outcome_status, "00_protocol_outcome_status",
  file.path(protocol_output_root, "01_Data")
)

write_protocol_focused_forest(
  primary_focus_rows_all, primary_focus_summary,
  "Protocol_Primary_Outcomes_RR", file.path(protocol_output_root, "02_Figures/01_Primary"),
  "Primary outcomes and prespecified sensitivity analyses", "RR",
  "LEFT of RR = 1 (RR < 1) favours EUS-CDS; RIGHT of RR = 1 (RR > 1) favours ERCP.", ncol = 1L
)
secondary_binary_rows = focused_secondary_data[
  focused_secondary_data$Data_type == "binary", , drop = FALSE
]
secondary_binary_rows$Protocol_panel = secondary_binary_rows$Outcome
write_protocol_focused_forest(
  secondary_binary_rows, focused_secondary_summary,
  "Protocol_Secondary_Binary_Outcomes_RR",
  file.path(protocol_output_root, "02_Figures/02_Secondary"),
  "Secondary binary outcomes", "RR",
  "Direction labels are shown in each panel. Adverse events: LEFT RR < 1 favours EUS-CDS and RIGHT RR > 1 favours ERCP. R0 resection reverses this direction.",
  ncol = 2L
)
secondary_continuous_rows = focused_secondary_data[
  focused_secondary_data$Data_type == "continuous", , drop = FALSE
]
secondary_continuous_rows$Protocol_panel = secondary_continuous_rows$Outcome
write_protocol_focused_forest(
  secondary_continuous_rows, focused_secondary_summary,
  "Protocol_Secondary_Continuous_Outcomes_MD",
  file.path(protocol_output_root, "02_Figures/02_Secondary"),
  "Secondary continuous outcomes", "MD",
  "LEFT of zero (negative MD): lower values with EUS-CDS. RIGHT of zero (positive MD): lower values with ERCP. For operation time and blood loss, lower values favour EUS-CDS.",
  ncol = 1L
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
coverage$Outcome_panel = factor(
  wrap_forest_strip(coverage$Outcome_panel, 40),
  levels = rev(wrap_forest_strip(unique(coverage$Outcome_panel), 40))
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
save_plot(p_coverage, "Fig1_outcome_coverage", "003_Forrest Plot", 10,
          max(7, 0.30 * nlevels(coverage$Outcome_panel) + 2))
plot_index[[length(plot_index) + 1L]] = data.frame(
  Analysis_set = "INPUT_SUMMARY", Outcome = "Outcome coverage by study",
  Effect_measure = "Coverage", Definition_panels = nlevels(coverage$Outcome_panel),
  Study_effects = dplyr::n_distinct(coverage$Study), Pooled_estimates = 0L,
  Figure_PNG = file.path("003_Forrest Plot", "Fig1_outcome_coverage.png"),
  Figure_PDF = file.path("003_Forrest Plot", "Fig1_outcome_coverage.pdf"),
  Figure_TIFF = NA_character_, stringsAsFactors = FALSE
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
dataset_n_levels = rev(dataset_plot_data$Dataset_label[
  dataset_plot_data$Dataset_label %in% unique(as.character(dataset_n_long$Dataset_label))
])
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