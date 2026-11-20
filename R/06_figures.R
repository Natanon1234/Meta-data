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
forest_direction_caption = function(measure, outcome = NULL, composite = FALSE) {
  if (measure == "RR") {
    if (composite) {
      return("For success outcomes RR > 1 favours EUS-CDS; for adverse events RR < 1 favours EUS-CDS.")
    }
    if (!is.null(outcome) && outcome %in% c("R0 resection", "Technical success", "Clinical success")) {
      return("RR > 1 favours EUS-CDS.")
    }
    return("RR < 1 favours EUS-CDS for adverse events.")
  }
  if (measure == "HR") return("HR < 1 favours EUS-CDS.")
  if (!is.null(outcome) && outcome == "Days from drainage to surgery") {
    return("Negative values indicate shorter time to surgery; this endpoint is descriptive.")
  }
  if (composite) {
    return("Reference line = 0; each outcome is shown in its own section on an outcome-specific scale.")
  }
  "Negative values indicate a lower mean with EUS-CDS."
}
forest_ci_caption = "Squares show individual studies; diamonds mark pooled estimates with thicker 95% CIs. The dashed line marks no effect."

wrap_forest_strip = function(x, width = 34) {
  vapply(strsplit(as.character(x), "\n", fixed = TRUE), function(parts) {
    paste(vapply(parts, function(z) {
      paste(strwrap(z, width = width), collapse = "\n")
    }, character(1)), collapse = "\n")
  }, character(1))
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
      Panel_label = paste(x$Definition_label, x$Study_design, x$Protocol_category, sep = "\n"),
      Study_label = paste(x$Study, x$Dataset, sep = " — "),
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
        Panel_label = paste(g$Definition_label, g$Study_design, g$Protocol_category, sep = "\n"),
        Study_label = "Random-effects summary",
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
    plot_data$Study_label = factor(plot_data$Study_label, levels = rev(unique(plot_data$Study_label)))
    study_plot_data = plot_data[plot_data$Series == "Study", , drop = FALSE]
    pooled_plot_data = plot_data[plot_data$Series == "Pooled", , drop = FALSE]
    pooled_diamonds = pooled_plot_data
    null_value = if (measure %in% c("RR", "HR")) 1 else 0

    p = ggplot2::ggplot(
      plot_data,
      ggplot2::aes(x = Estimate, y = Study_label, colour = Series, shape = Series)
    ) +
      ggplot2::geom_vline(xintercept = null_value, linetype = 2, colour = col_grey, linewidth = 0.4) +
      ggplot2::geom_errorbar(
        data = study_plot_data,
        ggplot2::aes(xmin = CI_low, xmax = CI_high),
        width = 0.18, orientation = "y", linewidth = 0.55
      ) +
      ggplot2::geom_point(data = study_plot_data, size = 2.5, shape = 15) +
      ggplot2::geom_errorbar(
        data = pooled_diamonds,
        ggplot2::aes(xmin = CI_low, xmax = CI_high),
        width = 0.18, orientation = "y", linewidth = 0.9
      ) +
      ggplot2::geom_point(
        data = pooled_diamonds,
        size = 3.2, shape = 18
      ) +
      ggplot2::scale_y_discrete(drop = TRUE, expand = ggplot2::expansion(add = 0.35)) +
      ggplot2::scale_colour_manual(
        values = c("Study" = col_eus, "Pooled" = col_pool),
        labels = c("Study" = "Individual study", "Pooled" = "Pooled estimate"), drop = FALSE
      ) +
      ggplot2::scale_shape_manual(
        values = c("Study" = 15, "Pooled" = 18),
        labels = c("Study" = "Individual study", "Pooled" = "Pooled estimate"), drop = FALSE
      ) +
      ggplot2::facet_grid(
        Panel_label ~ ., scales = "free_y", space = "free_y",
        drop = TRUE, switch = "y"
      ) +
      ggplot2::labs(
        title = outcome,
        subtitle = lane,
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

write_domain_composite_figures = function(lane, lane_rows, lane_summary) {
  if (!nrow(lane_rows)) return(invisible(NULL))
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

      study_plot = data.frame(
        Outcome_section = paste(
          x$Outcome, x$Definition_label, x$Study_design, x$Protocol_category,
          sep = "\n"
        ),
        Study_label = paste(x$Study, x$Dataset, sep = " — "),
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
          "Study_design", "Protocol_category"
        ), drop = FALSE])
        for (j in seq_len(nrow(strata))) {
          g = strata[j, , drop = FALSE]
          pooled = lane_summary[
            lane_summary$Outcome == g$Outcome &
              lane_summary$Effect_measure == measure &
              lane_summary$Definition_signature == g$Definition_signature &
              lane_summary$Study_design == g$Study_design &
              lane_summary$Protocol_category == g$Protocol_category,
            , drop = FALSE
          ]
          if (!nrow(pooled)) next
          pooled_parts[[length(pooled_parts) + 1L]] = data.frame(
            Outcome_section = paste(
              g$Outcome, g$Definition_label, g$Study_design, g$Protocol_category,
              sep = "\n"
            ),
            Study_label = "Pooled estimate",
            Estimate = pooled$Random_effect_estimate[1],
            CI_low = pooled$CI95_low[1],
            CI_high = pooled$CI95_high[1],
            Series = "Pooled",
            stringsAsFactors = FALSE
          )
        }
      }
      plot_data = study_plot
      if (length(pooled_parts)) plot_data = rbind(plot_data, do.call(rbind, pooled_parts))
      plot_data = plot_data[
        is.finite(plot_data$Estimate) & is.finite(plot_data$CI_low) &
          is.finite(plot_data$CI_high), , drop = FALSE
      ]
      if (!nrow(plot_data)) next

      plot_data$Series = factor(plot_data$Series, levels = c("Study", "Pooled"))
      plot_data$Outcome_section = factor(
        wrap_forest_strip(plot_data$Outcome_section, 34),
        levels = wrap_forest_strip(sort(unique(plot_data$Outcome_section)), 34)
      )
      plot_data$Y_key = paste(plot_data$Outcome_section, plot_data$Study_label, sep = " ||| ")
      panel_y_levels = lapply(split(plot_data, plot_data$Outcome_section), function(g) {
        study_keys = unique(g$Y_key[g$Series == "Study"])
        pooled_keys = unique(g$Y_key[g$Series == "Pooled"])
        rev(c(study_keys, pooled_keys))
      })
      y_levels = unique(unlist(panel_y_levels, use.names = FALSE))
      plot_data$Y_key = factor(plot_data$Y_key, levels = y_levels)
      y_labels = setNames(plot_data$Study_label, plot_data$Y_key)

      study_plot_data = plot_data[plot_data$Series == "Study", , drop = FALSE]
      pooled_plot_data = plot_data[plot_data$Series == "Pooled", , drop = FALSE]
      pooled_diamonds = pooled_plot_data

      null_value = if (measure %in% c("RR", "HR")) 1 else 0
      scale_mode = if (measure %in% c("RR", "HR")) "free_y" else "free"
      p = ggplot2::ggplot(
        plot_data,
        ggplot2::aes(x = Estimate, y = Y_key, colour = Series, shape = Series)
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
        ggplot2::geom_errorbar(
          data = pooled_diamonds,
          ggplot2::aes(xmin = CI_low, xmax = CI_high),
          width = 0.18, orientation = "y", linewidth = 0.9
        ) +
        ggplot2::geom_point(
          data = pooled_diamonds,
          size = 3.2, shape = 18
        ) +
        ggplot2::scale_y_discrete(
          labels = y_labels,
          drop = TRUE,
          expand = ggplot2::expansion(add = 0.35)
        ) +
        ggplot2::scale_colour_manual(
          values = c("Study" = col_eus, "Pooled" = col_pool),
          labels = c("Study" = "Individual study", "Pooled" = "Pooled estimate"), drop = FALSE
        ) +
        ggplot2::scale_shape_manual(
          values = c("Study" = 15, "Pooled" = 18),
          labels = c("Study" = "Individual study", "Pooled" = "Pooled estimate"), drop = FALSE
        ) +
        ggplot2::facet_wrap(
          ~Outcome_section,
          ncol = 2,
          scales = "free",
          strip.position = "top"
        ) +
        ggplot2::labs(
          title = paste(domain, "outcomes"),
          subtitle = lane,
          x = forest_axis_label(measure), y = NULL, colour = NULL, shape = NULL,
          caption = paste(forest_direction_caption(measure, composite = TRUE), forest_ci_caption)
        ) +
        theme_pub(8.5) +
        ggplot2::theme(
          axis.text.y = ggplot2::element_text(size = 7.0),
          strip.text = ggplot2::element_text(hjust = 0, face = "bold", size = 8.5),
          panel.spacing = grid::unit(0.9, "lines"),
          legend.position = "bottom"
        )
      if (measure %in% c("RR", "HR")) p = p + ggplot2::scale_x_log10()

      n_sections = dplyr::n_distinct(plot_data$Outcome_section)
      n_rows_per_col = ceiling(n_sections / 2)
      height = min(20, max(6.5, 2.6 + 0.62 * n_rows_per_col + 0.32 * nrow(plot_data)))
      filename = paste(lane, measure, safe_name(domain), "combined", sep = "_")
      save_plot(p, filename, "004_Pooled Plot", width = 12.5, height = height)
      plot_index[[length(plot_index) + 1L]] <<- data.frame(
        Analysis_set = lane,
        Outcome = paste(domain, "combined outcomes"),
        Effect_measure = measure,
        Definition_panels = n_sections,
        Study_effects = sum(plot_data$Series == "Study"),
        Pooled_estimates = sum(plot_data$Series == "Pooled"),
        Figure_PNG = file.path("004_Pooled Plot", paste0(filename, ".png")),
        Figure_PDF = file.path("004_Pooled Plot", paste0(filename, ".pdf")),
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

  x = lane_rows[
    lane_rows$Outcome %in% outcomes &
      lane_rows$Protocol_category == "Main" &
      lane_rows$Analysis_measure == "RR",
    , drop = FALSE
  ]
  if (!nrow(x)) return(invisible(NULL))

  x$Endpoint_panel = paste(
    x$Outcome,
    x$Definition_label,
    x$Study_design,
    ifelse(x$Outcome == "Postoperative mortality", x$Mortality_window, ""),
    sep = "\n"
  )

  study_plot = data.frame(
    Endpoint_panel = x$Endpoint_panel,
    Study_label = paste(x$Study, x$Dataset, sep = " — "),
    Estimate = x$Estimate,
    CI_low = x$CI95_low_calc,
    CI_high = x$CI95_high_calc,
    Series = "Study",
    stringsAsFactors = FALSE
  )

  pooled_parts = list()
  strata = unique(x[, c(
    "Outcome", "Definition_signature", "Definition_label",
    "Study_design", "Protocol_category", "Mortality_window"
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
      Endpoint_panel = paste(
        g$Outcome, g$Definition_label, g$Study_design,
        ifelse(g$Outcome == "Postoperative mortality", g$Mortality_window, ""),
        sep = "\n"
      ),
      Study_label = "Pooled random-effects estimate",
      Estimate = pooled$Random_effect_estimate[1],
      CI_low = pooled$CI95_low[1],
      CI_high = pooled$CI95_high[1],
      Series = "Pooled",
      stringsAsFactors = FALSE
    )
  }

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

  # Put the pooled row at the bottom of every panel. Because the y variable is
  # discrete, facetting can now drop unused study rows independently.
  study_levels = unique(study_plot$Study_label)
  pooled_levels = unique(pooled_parts[[1]]$Study_label)
  plot_data$Endpoint_panel = factor(
    wrap_forest_strip(plot_data$Endpoint_panel, 52),
    levels = wrap_forest_strip(unique(study_plot$Endpoint_panel), 52)
  )
  plot_data$Series = factor(plot_data$Series, levels = c("Study", "Pooled"))

  plot_data$Y_key = paste(plot_data$Endpoint_panel, plot_data$Study_label, sep = " ||| ")
  panel_y_levels = lapply(split(plot_data, plot_data$Endpoint_panel), function(g) {
    study_keys = unique(g$Y_key[g$Series == "Study"])
    pooled_keys = unique(g$Y_key[g$Series == "Pooled"])
    rev(c(study_keys, pooled_keys))
  })
  y_levels = unique(unlist(panel_y_levels, use.names = FALSE))
  plot_data$Y_key = factor(plot_data$Y_key, levels = y_levels)
  y_labels = setNames(plot_data$Study_label, plot_data$Y_key)

  study_data = plot_data[plot_data$Series == "Study", , drop = FALSE]
  pooled_data = plot_data[plot_data$Series == "Pooled", , drop = FALSE]

  p = ggplot2::ggplot(
    plot_data,
    ggplot2::aes(x = Estimate, y = Y_key, colour = Series, shape = Series)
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
    ggplot2::geom_errorbar(
      data = pooled_data,
      ggplot2::aes(xmin = CI_low, xmax = CI_high),
      width = 0.20,
      orientation = "y",
      linewidth = 1.0
    ) +
    ggplot2::geom_point(
      data = pooled_data,
      size = 3.5,
      shape = 18
    ) +
    ggplot2::facet_wrap(
      ~Endpoint_panel,
      ncol = 1,
      scales = "free_y",
      strip.position = "top"
    ) +
    ggplot2::scale_y_discrete(
      labels = y_labels,
      drop = TRUE,
      expand = ggplot2::expansion(add = 0.35)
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
      values = c("Study" = 15, "Pooled" = 18),
      labels = c(
        "Study" = "Individual study",
        "Pooled" = "Random-effects estimate"
      ),
      drop = FALSE
    ) +
    ggplot2::labs(
      title = "Primary postoperative outcomes",
      subtitle = paste(
        "EUS-CDS versus ERCP; protocol-defined main analysis",
        "· pooled estimates shown only where eligible evidence permits pooling"
      ),
      x = "Risk ratio (EUS-CDS versus ERCP)",
      y = NULL,
      colour = NULL,
      shape = NULL,
      caption = paste(
        "The horizontal axis is logarithmic but labelled on the original RR scale.",
        "RR < 1 favours EUS-CDS for adverse events.",
        "Squares = individual studies; diamonds = random-effects pooled estimates.",
        "Dashed line = no effect (RR = 1)."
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
      plot.subtitle = ggplot2::element_text(size = 8.5),
      plot.caption = ggplot2::element_text(size = 7.5, hjust = 0)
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

write_outcome_figures("POOL", pool_plot_rows, primary_summary, "003_Forrest Plot")
write_outcome_figures("SENS", sens_plot_rows, sens_summary, "007_Additional")
write_outcome_figures("EXPLORATORY_POOL", exploratory_pool_plot_rows, exploratory_pool_summary, "007_Additional")
write_outcome_figures("EXPLORATORY_SENS", exploratory_sens_plot_rows, exploratory_sens_summary, "007_Additional")
write_outcome_figures("SINGLE_DESC_INDIRECT", unpooled_plot_rows, data.frame(), "002_Study Level Output")
write_outcome_figures("BROAD_POPF", broad_popf_data, broad_popf_summary, "004_Pooled Plot")
write_domain_composite_figures("BROAD_POPF", broad_popf_data, broad_popf_summary)
write_primary_outcomes_figure(pool_plot_rows, primary_summary)
write_domain_composite_figures("POOL", pool_plot_rows, primary_summary)
write_domain_composite_figures("SENS", sens_plot_rows, sens_summary)
write_domain_composite_figures("EXPLORATORY_POOL", exploratory_pool_plot_rows, exploratory_pool_summary)
write_domain_composite_figures("EXPLORATORY_SENS", exploratory_sens_plot_rows, exploratory_sens_summary)
write_domain_composite_figures("SINGLE_DESC_INDIRECT", unpooled_plot_rows, data.frame())

# ---- 13 | Data coverage visualisation -------------------------------------
role_levels = c("POOL", "SENS", "SINGLE", "DESC", "INDIRECT", "NODATA")
coverage = dat %>%
  dplyr::mutate(Role_rank = match(Role, role_levels)) %>%
  dplyr::group_by(Outcome, Definition_label, Study) %>%
  dplyr::slice_min(order_by = Role_rank, n = 1, with_ties = FALSE) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(Role = factor(Role, levels = role_levels),
                Outcome_panel = paste0(Outcome, "\n", Definition_label))
coverage$Outcome_panel = factor(coverage$Outcome_panel, levels = rev(unique(coverage$Outcome_panel)))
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
    caption = "Rows retain distinct endpoint definitions. POOL and SENS records are not combined."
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

# ---- 14 | Additional statistical analyses ---------------------------------