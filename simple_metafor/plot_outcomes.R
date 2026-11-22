# =============================================================================
# GROUPED, PUBLICATION-READY METAFOR FOREST PLOTS
#
# Binary key outcomes are shown in one long forest plot on a common log-RR
# scale. Each endpoint is fitted separately; coloured blocks and diamonds
# identify the separate outcome-specific random-effects models.
#
# Run from the repository root:
#   Rscript --vanilla simple_metafor/plot_outcomes.R
#
# Output:
#   Figure_1_Key_binary_outcomes.pdf/.png/.tiff
#   Figure_S1_Supplementary_binary_outcomes.pdf/.png/.tiff
#   Figure_S2_Continuous_outcomes.pdf/.png/.tiff
# =============================================================================

options(stringsAsFactors = FALSE, scipen = 999, width = 160)

if (!requireNamespace("metafor", quietly = TRUE)) {
  stop('Install metafor first: install.packages("metafor")')
}
suppressPackageStartupMessages(library(metafor))

script_args = commandArgs(trailingOnly = FALSE)
file_arg = grep("^--file=", script_args, value = TRUE)
script_path = if (length(file_arg)) {
  sub("^--file=", "", file_arg[1])
} else {
  file.path("simple_metafor", "plot_outcomes.R")
}
script_dir = dirname(normalizePath(script_path, winslash = "/", mustWork = TRUE))
major_file = file.path(script_dir, "major_outcomes.csv")
secondary_file = file.path(script_dir, "secondary_outcomes.csv")
figure_dir = file.path(script_dir, "figures")
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

read_outcomes = function(path) {
  if (!file.exists(path)) stop("Cannot find input: ", path)
  dat = read.csv(path, stringsAsFactors = FALSE, na.strings = c("", "NA"),
                 check.names = FALSE)
  numeric_cols = c(
    "events_eus", "total_eus", "events_ercp", "total_ercp",
    "mean_eus", "sd_eus", "n_eus", "mean_ercp", "sd_ercp", "n_ercp"
  )
  for (nm in numeric_cols) dat[[nm]] = suppressWarnings(as.numeric(dat[[nm]]))
  required = c("outcome", "study", "year", "analysis_lane", "data_type",
               "direction", "definition", "pooling_caveat")
  missing = setdiff(required, names(dat))
  if (length(missing)) stop("Missing CSV column(s): ", paste(missing, collapse = ", "))
  dat
}

fmtx = function(x, digits = 2) {
  if (length(x) == 0L || is.na(x)) return("NA")
  formatC(x, format = "f", digits = digits)
}
fmtp = function(x) {
  if (length(x) == 0L || is.na(x)) return("NA")
  if (x < 0.001) return("<0.001")
  formatC(x, format = "f", digits = 3)
}
p_stars = function(p) {
  if (length(p) == 0L || is.na(p)) return("p NA")
  if (p < 0.001) return("***")
  if (p < 0.01) return("**")
  if (p < 0.05) return("*")
  "ns"
}
short_followup = function(x) {
  if (is.na(x) || !nzchar(x)) return("")
  if (grepl("in-hospital only", x, ignore.case = TRUE)) return("in-hosp")
  if (grepl("in-hospital", x, ignore.case = TRUE) &&
      grepl("30", x, ignore.case = TRUE)) return("<=30d")
  if (grepl("90", x, ignore.case = TRUE)) return("90d")
  x
}
study_slab = function(dat) {
  author = sub("[[:space:]]+20[0-9]{2}.*$", "", dat$study)
  paste(author, dat$year, sep = ", ")
}

# Colour-blind-aware qualitative palette. The same colour identifies the
# individual studies, pooled diamond and left-side annotation for an outcome.
outcome_colours = c(
  "#4477AA", "#EE6677", "#228833", "#CCBB44", "#66CCEE",
  "#AA3377", "#332288", "#44AA99", "#BB5566", "#882255"
)

prepare_binary = function(d, outcome) {
  d = d[d$outcome == outcome & d$data_type == "binary", , drop = FALSE]
  if (!nrow(d)) stop("No binary records for outcome: ", outcome)
  d = d[order(as.numeric(d$year), d$study), , drop = FALSE]

  valid = with(d,
    !is.na(events_eus) & !is.na(total_eus) &
    !is.na(events_ercp) & !is.na(total_ercp) &
    total_eus > 0 & total_ercp > 0 &
    events_eus >= 0 & events_ercp >= 0 &
    events_eus <= total_eus & events_ercp <= total_ercp
  )
  d = d[valid, , drop = FALSE]
  if (!nrow(d)) stop("No valid event/denominator data for: ", outcome)

  no_eus = d$total_eus - d$events_eus
  no_ercp = d$total_ercp - d$events_ercp
  informative = !((d$events_eus == 0 & d$events_ercp == 0) |
                  (no_eus == 0 & no_ercp == 0))
  d = d[informative, , drop = FALSE]
  if (!nrow(d)) stop("No informative 2x2 tables for: ", outcome)

  d$slab = study_slab(d)
  dat = escalc(
    measure = "RR",
    ai = events_eus, bi = total_eus - events_eus,
    ci = events_ercp, di = total_ercp - events_ercp,
    data = d, slab = slab, add = 0.5, to = "only0"
  )

  # Protocol-aligned random-effects model with Hartung-Knapp inference.
  res = rma(yi, vi, data = dat, method = "REML", test = "knha")
  list(d = d, dat = dat, res = res,
       counts = cbind(d$events_eus, d$total_eus - d$events_eus,
                      d$events_ercp, d$total_ercp - d$events_ercp))
}

make_long_binary_figure = function(dat, specifications, filename, figure_title,
                                   subtitle, width = 20, height = 21,
                                   dpi = 450, footer_extra = "") {
  groups = vector("list", length(specifications))
  cursor = 0

  # Allocate a heading row, study rows, pooled row and heterogeneity row
  # for every endpoint, leaving a visible gap between outcome blocks.
  for (i in seq_along(specifications)) {
    spec = specifications[[i]]
    obj = prepare_binary(dat, spec$outcome)
    k = obj$res$k
    header_y = cursor
    study_y = seq(header_y - 1, by = -1, length.out = k)
    pooled_y = min(study_y) - 0.75
    hetero_y = pooled_y - 0.85
    groups[[i]] = c(obj, list(
      label = spec$label,
      section = spec$section,
      colour = outcome_colours[(i - 1) %% length(outcome_colours) + 1],
      header_y = header_y,
      study_y = study_y,
      pooled_y = pooled_y,
      hetero_y = hetero_y
    ))
    cursor = hetero_y - 1.45
  }

  # Shift the complete layout into positive plot coordinates.
  min_y = min(vapply(groups, function(g) g$hetero_y, numeric(1)))
  offset = 3 - min_y
  for (i in seq_along(groups)) {
    groups[[i]]$header_y = groups[[i]]$header_y + offset
    groups[[i]]$study_y = groups[[i]]$study_y + offset
    groups[[i]]$pooled_y = groups[[i]]$pooled_y + offset
    groups[[i]]$hetero_y = groups[[i]]$hetero_y + offset
  }

  yi_all = unlist(lapply(groups, function(g) as.numeric(g$dat$yi)))
  vi_all = unlist(lapply(groups, function(g) as.numeric(g$dat$vi)))
  slab_all = unlist(lapply(groups, function(g) as.character(g$dat$slab)))
  rows_all = unlist(lapply(groups, function(g) g$study_y))
  ilab_all = do.call(rbind, lapply(groups, function(g) g$counts))
  col_all = unlist(lapply(groups, function(g) rep(g$colour, g$res$k)))
  max_header = max(vapply(groups, function(g) g$header_y, numeric(1)))

  draw = function() {
    par(
      mar = c(6.1, 0.5, 4.3, 0.5),
      oma = c(5.2, 0.7, 3.0, 0.7),
      xpd = NA, family = "sans", cex = 1.0, lend = "butt"
    )

    # One common binary scale; no overall pooled estimate is calculated.
    forest(
      yi_all, vi = vi_all,
      slab = slab_all, rows = rows_all,
      atransf = exp,
      at = log(c(0.05, 0.25, 1, 4, 20)),
      alim = log(c(0.05, 20)),
      xlim = c(-27, 6),
      ylim = c(0, max_header + 3.0),
      ilab = ilab_all,
      ilab.xpos = c(-15.6, -14.2, -11.4, -10.0),
      ilab.pos = 2,
      textpos = c(-19.0, 5.55),
      header = FALSE,
      pch = 15, col = col_all, colci = col_all,
      cex = 1.15, cex.axis = 1.15,
      digits = 2, refline = 0,
      shade = FALSE, xlab = ""
    )

    # Three clear header tiers: author, treatment groups, then 2x2 cells.
    text(-19.0, max_header + 1.55, "Author(s), year",
         adj = c(0, 0.5), cex = 1.08, font = 2)
    text(5.55, max_header + 1.55, "RR [95% CI]",
         adj = c(1, 0.5), cex = 1.08, font = 2)
    text(c(-14.9, -10.7), max_header + 2.35,
         c("EUS-CDS", "ERCP"), cex = 1.24, font = 2)
    text(c(-15.6, -14.2, -11.4, -10.0), max_header + 1.55,
         c("Events", "No events", "Events", "No events"),
         cex = 1.02, font = 2)
    text(-26.05, max_header + 1.55, "OUTCOME",
         adj = c(0, 0.5), cex = 1.03, font = 2)

    for (g in groups) {
      # Coloured left-side bracket and outcome label.
      segments(-26.55, g$header_y + 0.28,
               -26.55, g$hetero_y - 0.32,
               col = g$colour, lwd = 4.2)
      text(-26.05, g$header_y,
           paste0(g$section, " | ", g$label),
           adj = c(0, 0.5), cex = 1.12, font = 2, col = g$colour)

      # Each endpoint has its own model and its own coloured pooled diamond.
      star = p_stars(g$res$pval)
      pooled_label = if (star == "p NA") "Pooled (p unavailable)" else {
        paste0("Pooled ", star)
      }
      addpoly(
        g$res, row = g$pooled_y, atransf = exp,
        mlab = pooled_label, annotate = TRUE,
        col = g$colour, border = g$colour,
        efac = 1.15, cex = 0.98, digits = 2
      )

      hetero = paste0(
        "Effect p=", fmtp(g$res$pval), " (", star, ");  ",
        "Q=", fmtx(g$res$QE), ", df=", g$res$k - g$res$p,
        ", p(Q)=", fmtp(g$res$QEp),
        "; I2=", fmtx(g$res$I2, 1), "%; tau2=", fmtx(g$res$tau2, 3),
        "; k=", g$res$k
      )
      text(-2.85, g$hetero_y, hetero,
           adj = c(0, 0.5), cex = 0.92, col = "grey20")

      # Subtle horizontal separator after each endpoint block.
      segments(-26.6, g$hetero_y - 0.62, 5.8, g$hetero_y - 0.62,
               col = "grey78", lwd = 0.7, lty = 3)
    }

    mtext(figure_title, side = 3, outer = TRUE, line = 1.25,
          cex = 1.58, font = 2)
    mtext(subtitle, side = 3, outer = TRUE, line = 0.05,
          cex = 1.02, font = 1)

    # Direction is outcome-dependent because R0 is a success outcome.
    mtext(
      "LEFT of RR=1: RR < 1 favours EUS-CDS for adverse events. RIGHT of RR=1: RR > 1 favours ERCP. R0 is reversed (RR > 1 favours EUS-CDS).",
      side = 1, line = 2.15, cex = 1.00, font = 2
    )
    mtext("Risk ratio (EUS-CDS / ERCP)", side = 1, line = 4.0,
          cex = 1.05, font = 1)

    mtext(
      "Nominal pooled-effect p-values (no multiplicity correction): * p < 0.05; ** p < 0.01; *** p < 0.001; ns = p >= 0.05. Stars do not denote heterogeneity tests.",
      side = 1, outer = TRUE, line = 2.35, cex = 0.86, adj = 0
    )
    mtext(
      "Models fitted separately by outcome using REML and Hartung-Knapp inference. Each block has its own pooled diamond; there is no across-outcome pooled effect.",
      side = 1, outer = TRUE, line = 1.05, cex = 0.86, adj = 0
    )
    mtext(
      paste0("Outcomes may overlap and are not additive. ", footer_extra),
      side = 1, outer = TRUE, line = -0.25, cex = 0.82, adj = 0
    )
  }

  stem = file.path(figure_dir, filename)
  pdf(paste0(stem, ".pdf"), width = width, height = height,
      onefile = FALSE, useDingbats = FALSE, family = "Helvetica")
  draw()
  dev.off()

  png(paste0(stem, ".png"), width = width, height = height,
      units = "in", res = dpi, type = "cairo", bg = "white")
  draw()
  dev.off()

  tiff(paste0(stem, ".tiff"), width = width, height = height,
       units = "in", res = dpi, compression = "lzw",
       type = "cairo", bg = "white")
  draw()
  dev.off()

  summary_lines = c(
    figure_title,
    "Each outcome has a separate REML random-effects model with Hartung-Knapp inference.",
    "Nominal pooled effect p-values are not multiplicity-adjusted: * <0.05, ** <0.01, *** <0.001; ns >=0.05.",
    "No overall pooled estimate across unlike outcome definitions is calculated.",
    "All estimates are crude from extracted observational 2x2 tables; matched/per-protocol/unmatched sets differ.",
    vapply(groups, function(g) {
      ci_lower = exp(g$res$ci.lb)
      ci_lower_text = if (ci_lower < 0.005) "<0.005" else fmtx(ci_lower, 2)
      paste0(
        g$label, ": k=", g$res$k,
        "; RR=", fmtx(exp(g$res$b), 2),
        " [", ci_lower_text, ", ", fmtx(exp(g$res$ci.ub), 2), "]",
        "; p=", fmtp(g$res$pval), " ", p_stars(g$res$pval),
        "; Q=", fmtx(g$res$QE), "; df=", g$res$k - g$res$p,
        "; p(Q)=", fmtp(g$res$QEp), "; I2=", fmtx(g$res$I2, 1),
        "%; tau2=", fmtx(g$res$tau2, 3),
        "; cohort datasets: ", paste(unique(paste(g$d$study, g$d$dataset, sep = ": ")), collapse = " | "), "; pooling caveat: ", unique(g$d$pooling_caveat)[1]
      )
    }, character(1))
  )
  writeLines(summary_lines, con = paste0(stem, "_model_summaries.txt"))
  message("Created ", filename, " with ", length(groups), " separately pooled outcome blocks.")
  invisible(groups)
}

key_binary_specifications = list(
  list(outcome = "CR-POPF (ISGPS/ISGPF grade B/C)",
       section = "PRIMARY", label = "CR-POPF (grade B/C)"),
  list(outcome = "Major morbidity (Clavien-Dindo grade III or higher)",
       section = "PRIMARY", label = "Major morbidity (CD III+)"),
  list(outcome = "All-cause postoperative mortality (all reported follow-up)",
       section = "SENSITIVITY", label = "All-cause mortality (mixed follow-up)"),
  list(outcome = "Any postoperative complication (all grades; mixed follow-up)",
       section = "KEY SECONDARY", label = "Any postoperative complication (mixed FU)"),
  list(outcome = "Biliary leak / fistula (mixed grading)",
       section = "KEY SECONDARY", label = "Biliary leak / fistula (mixed grades)"),
  list(outcome = "Delayed gastric emptying (mixed grading)",
       section = "KEY SECONDARY", label = "Delayed gastric emptying (mixed grades)"),
  list(outcome = "Postoperative bleeding / PPH (mixed definition)",
       section = "KEY SECONDARY", label = "Bleeding / PPH (mixed definitions)"),
  list(outcome = "Reoperation / revision surgery",
       section = "KEY SECONDARY", label = "Reoperation / revision"),
  list(outcome = "R0 resection",
       section = "KEY SECONDARY", label = "R0 resection (derived denominators)")
)

supplementary_binary_specifications = list(
  list(outcome = "POPF (all reported grades; broad sensitivity)",
       section = "SUPPLEMENTARY", label = "POPF (all reported grades)"),
  list(outcome = "Chyle leak / chylous ascites (mixed grading)",
       section = "SUPPLEMENTARY", label = "Chyle leak / chylous ascites"),
  list(outcome = "Intra-abdominal infection / abscess / collection",
       section = "SUPPLEMENTARY", label = "Intra-abdominal collection / abscess"),
  list(outcome = "Stent obstruction before surgery",
       section = "PREOPERATIVE", label = "Stent obstruction"),
  list(outcome = "Stent migration before surgery",
       section = "PREOPERATIVE", label = "Stent migration"),
  list(outcome = "Preoperative cholangitis / biliary infection",
       section = "PREOPERATIVE", label = "Cholangitis / biliary infection"),
  list(outcome = "Post-drainage pancreatitis",
       section = "PREOPERATIVE", label = "Post-drainage pancreatitis")
)

prepare_continuous = function(d, outcome) {
  d = d[d$outcome == outcome & d$data_type == "continuous", , drop = FALSE]
  if (!nrow(d)) stop("No continuous records for outcome: ", outcome)
  d = d[order(as.numeric(d$year), d$study), , drop = FALSE]
  valid = with(d,
    !is.na(mean_eus) & !is.na(sd_eus) & !is.na(n_eus) &
    !is.na(mean_ercp) & !is.na(sd_ercp) & !is.na(n_ercp) &
    sd_eus >= 0 & sd_ercp >= 0 & n_eus > 1 & n_ercp > 1
  )
  d = d[valid, , drop = FALSE]
  if (!nrow(d)) stop("No valid mean/SD/n data for: ", outcome)
  d$slab = study_slab(d)
  dat = escalc(
    measure = "MD",
    m1i = mean_eus, sd1i = sd_eus, n1i = n_eus,
    m2i = mean_ercp, sd2i = sd_ercp, n2i = n_ercp,
    data = d, slab = slab
  )
  res = rma(yi, vi, data = dat, method = "REML", test = "knha")
  list(d = d, dat = dat, res = res)
}

make_continuous_figure = function(dat, specifications, filename, figure_title,
                                  width = 18, height = 24, dpi = 400) {
  stem = file.path(figure_dir, filename)

  n = length(specifications)
  model_summaries = character(n)

  draw = function() {
    par(mfrow = c(n, 1),
        mar = c(8.0, 0.7, 4.2, 0.8),
        oma = c(1.0, 0.4, 3.0, 0.4),
        xpd = NA, family = "sans", cex = 1.0)

    for (i in seq_along(specifications)) {
      spec = specifications[[i]]
      obj = prepare_continuous(dat, spec$outcome)
      d = obj$d
      res = obj$res
      k = res$k
      colour = outcome_colours[(i - 1) %% length(outcome_colours) + 1]

      study_se = sqrt(obj$dat$vi)
      effect_range = range(c(obj$dat$yi - 1.96 * study_se,
                             obj$dat$yi + 1.96 * study_se,
                             res$ci.lb, res$ci.ub, 0), finite = TRUE)
      span = diff(effect_range)
      if (!is.finite(span) || span <= 0) span = max(abs(effect_range), 1)
      alim = effect_range + c(-0.12, 0.12) * span
      ilab_xpos = min(alim) - span * c(2.8, 2.3, 1.8, 1.0, 0.5, 0.12)
      xlim = c(min(alim) - 4.7 * span, max(alim) + 2.0 * span)
      textpos = c(min(alim) - 4.4 * span, max(alim) + 1.8 * span)

      star = p_stars(res$pval)
      forest(
        res, rows = seq(k, 1),
        at = pretty(alim, n = 5), alim = alim, xlim = xlim,
        ylim = c(-4.3, k + 3.4),
        ilab = cbind(d$mean_eus, d$sd_eus, d$n_eus,
                     d$mean_ercp, d$sd_ercp, d$n_ercp),
        ilab.xpos = ilab_xpos, ilab.pos = 2,
        textpos = textpos,
        header = FALSE,
        addfit = TRUE,
        mlab = paste0("Pooled ", star),
        pch = 15, col = colour, colout = colour,
        colci = colour, border = colour, shade = FALSE,
        cex = 1.0, cex.axis = 1.0, digits = 2,
        refline = 0, xlab = ""
      )

      text(textpos[1], k + 2.65, "Author(s), year",
           adj = c(0, 0.5), cex = 1.03, font = 2)
      text(textpos[2], k + 2.65, "MD [95% CI]",
           adj = c(1, 0.5), cex = 1.03, font = 2)
      text(c(mean(ilab_xpos[1:3]), mean(ilab_xpos[4:6])),
           k + 2.65, c("EUS-CDS", "ERCP"), cex = 0.98, font = 2)
      text(ilab_xpos, k + 1.75,
           c("Mean", "SD", "n", "Mean", "SD", "n"),
           cex = 0.98, font = 2)
      mtext(paste0(LETTERS[i], ". ", spec$label),
            side = 3, line = 2.85, adj = 0, cex = 1.24, font = 2)
      mtext(spec$definition, side = 3, line = 1.95, adj = 0, cex = 0.98)

      q_line = bquote(paste(
        "RE Model (p = ", .(fmtp(res$pval)), " ", .(star),
        "; Q = ", .(fmtx(res$QE, 2)),
        ", df = ", .(res$k - res$p), ", ",
        .(fmtp(res$QEp)), "; ",
        I^2, " = ", .(fmtx(res$I2, 1)), "%, ",
        tau^2, " = ", .(fmtx(res$tau2, 3)), ")"
      ))
      text(xlim[1], -2.6, q_line, pos = 4, cex = 0.96)

      mtext("Favours EUS-CDS", side = 1, at = alim[1] + 0.04 * diff(alim),
            line = 2.0, cex = 0.91, font = 2)
      mtext("Favours ERCP", side = 1, at = alim[2] - 0.04 * diff(alim),
            line = 2.0, cex = 0.91, font = 2)
      mtext("Mean difference (EUS-CDS minus ERCP)",
            side = 1, line = 3.8, cex = 0.98)
      caveat = paste(strwrap(paste("Pooling note:", unique(d$pooling_caveat)[1]), width = 145),
                     collapse = "\n")
      mtext(caveat, side = 1, line = 5.5, adj = 0, cex = 0.82)

      model_summaries[i] <<- paste0(
        spec$label, ": k=", k,
        "; MD=", fmtx(as.numeric(res$b), 2),
        " [", fmtx(res$ci.lb, 2), ", ", fmtx(res$ci.ub, 2), "]",
        "; p=", fmtp(res$pval), " ", star,
        "; Q=", fmtx(res$QE), "; df=", k - res$p,
        "; p(Q)=", fmtp(res$QEp), "; I2=", fmtx(res$I2, 1),
        "%; tau2=", fmtx(res$tau2, 3),
        "; pooling caveat=", unique(d$pooling_caveat)[1],
        "; source notes=", paste(unique(d$notes[nzchar(d$notes)]), collapse = " | ")
      )
    }
    mtext(figure_title, side = 3, outer = TRUE, line = 1.15,
          cex = 1.4, font = 2)
  }

  pdf(paste0(stem, ".pdf"), width = width, height = height,
      onefile = FALSE, useDingbats = FALSE, family = "Helvetica")
  draw()
  dev.off()

  png(paste0(stem, ".png"), width = width, height = height, units = "in",
      res = dpi, type = "cairo", bg = "white")
  draw()
  dev.off()

  tiff(paste0(stem, ".tiff"), width = width, height = height, units = "in",
       res = dpi, compression = "lzw", type = "cairo", bg = "white")
  draw()
  dev.off()

  writeLines(c(
    figure_title,
    "Continuous endpoints are plotted on separate native-unit mean-difference axes; no cross-unit pooling.",
    "Models use REML random effects with Hartung-Knapp inference.",
    "Nominal (unadjusted) significance stars: * <0.05, ** <0.01, *** <0.001; ns >=0.05. No multiple-outcome adjustment was applied.",
    model_summaries
  ), con = paste0(stem, "_model_summaries.txt"))
  message("Created ", filename, " with ", length(specifications), " separate continuous outcomes.")
}


# =============================================================================
# ABSTRACT / SHORT PRESENTATION FIGURE
# =============================================================================

# A restrained four-outcome summary: two primary surgical outcomes, the
# all-reported mortality sensitivity outcome, and overall complications.
# Study counts, heterogeneity statistics, source datasets and long caveats are
# intentionally omitted from the graphic and retained in the audit files.
abstract_specifications = list(
  list(outcome = "CR-POPF (ISGPS/ISGPF grade B/C)",
       section = "PRIMARY", label = "Clinically relevant POPF (grade B/C)",
       colour = "#24527A"),
  list(outcome = "Major morbidity (Clavien-Dindo grade III or higher)",
       section = "PRIMARY", label = "Major morbidity (Clavien-Dindo III+)",
       colour = "#24766F"),
  list(outcome = "All-cause postoperative mortality (all reported follow-up)",
       section = "SENSITIVITY", label = "All-cause postoperative mortality†",
       colour = "#72558A"),
  list(outcome = "Any postoperative complication (all grades; mixed follow-up)",
       section = "KEY SECONDARY", label = "Any postoperative complication",
       colour = "#A65B35")
)

make_abstract_figure = function(dat, specifications,
                                filename = "Figure_Abstract_Key_results",
                                width = 14, height = 12.4, dpi = 450) {
  groups = vector("list", length(specifications))
  cursor = 0

  for (i in seq_along(specifications)) {
    spec = specifications[[i]]
    obj = prepare_binary(dat, spec$outcome)
    k = obj$res$k
    header_y = cursor
    study_y = seq(header_y - 1, by = -1, length.out = k)
    pooled_y = min(study_y) - 0.62
    separator_y = pooled_y - 0.65
    groups[[i]] = c(obj, list(
      label = spec$label,
      section = spec$section,
      colour = spec$colour,
      header_y = header_y,
      study_y = study_y,
      pooled_y = pooled_y,
      separator_y = separator_y
    ))
    cursor = separator_y - 1.05
  }

  min_y = min(vapply(groups, function(g) g$separator_y, numeric(1)))
  offset = 2.1 - min_y
  for (i in seq_along(groups)) {
    groups[[i]]$header_y = groups[[i]]$header_y + offset
    groups[[i]]$study_y = groups[[i]]$study_y + offset
    groups[[i]]$pooled_y = groups[[i]]$pooled_y + offset
    groups[[i]]$separator_y = groups[[i]]$separator_y + offset
  }

  yi_all = unlist(lapply(groups, function(g) as.numeric(g$dat$yi)))
  vi_all = unlist(lapply(groups, function(g) as.numeric(g$dat$vi)))
  slab_all = unlist(lapply(groups, function(g) as.character(g$dat$slab)))
  rows_all = unlist(lapply(groups, function(g) g$study_y))
  col_study = "#34495E"
  max_header = max(vapply(groups, function(g) g$header_y, numeric(1)))

  draw = function() {
    par(
      mar = c(5.0, 0.5, 2.8, 0.5),
      oma = c(4.0, 0.6, 1.4, 0.6),
      xpd = NA, family = "sans", cex = 1.0, lend = "butt"
    )

    # All four endpoints share a display scale, but each has its own model.
    # There is deliberately no overall effect across different outcomes.
    forest(
      yi_all, vi = vi_all,
      slab = slab_all, rows = rows_all,
      atransf = exp,
      at = log(c(0.05, 0.25, 0.5, 1, 2, 4, 20)),
      alim = log(c(0.05, 20)),
      xlim = c(-18.2, 8.7),
      ylim = c(0, max_header + 2.65),
      textpos = c(-13.15, 8.15),
      header = FALSE,
      pch = 15, col = col_study, colci = col_study,
      cex = 1.12, cex.axis = 1.05,
      digits = 2, refline = 0,
      shade = FALSE, xlab = ""
    )

    # Minimal two-column header; no arm counts or redundant table columns.
    text(-13.15, max_header + 1.65, "Study",
         adj = c(0, 0.5), cex = 1.04, font = 2)
    text(8.15, max_header + 1.65, "RR [95% CI]",
         adj = c(1, 0.5), cex = 1.04, font = 2)

    for (g in groups) {
      # Category marker and endpoint heading on the left.
      segments(-17.55, g$header_y + 0.22,
               -17.55, min(g$study_y) - 0.92,
               col = g$colour, lwd = 3.2)
      text(-17.1, g$header_y,
           paste0(g$section, "  |  ", g$label),
           adj = c(0, 0.5), cex = 1.03, font = 2, col = g$colour)

      # A smaller, compact pooled diamond for presentation use.
      pooled_label = paste0(
        "Pooled (p=", fmtp(g$res$pval), "; ",
        p_stars(g$res$pval), ")"
      )
      addpoly(
        g$res, row = g$pooled_y, atransf = exp,
        mlab = pooled_label, annotate = FALSE,
        col = g$colour, border = g$colour,
        efac = 0.62, cex = 0.84, digits = 2
      )
      pooled_low = exp(g$res$ci.lb)
      pooled_high = exp(g$res$ci.ub)
      low_label = if (pooled_low < 0.005) "<0.005" else fmtx(pooled_low, 2)
      pooled_annotation = paste0(
        fmtx(exp(g$res$b), 2), " [", low_label, ", ",
        fmtx(pooled_high, 2), "]"
      )
      text(8.15, g$pooled_y, pooled_annotation,
           adj = c(1, 0.5), cex = 0.86)

      segments(-17.55, g$separator_y, 8.35, g$separator_y,
               col = "grey82", lwd = 0.65, lty = 1)
    }

    mtext(
      "Key outcomes after EUS-CDS versus ERCP",
      side = 3, outer = TRUE, line = 0.45, cex = 1.48, font = 2
    )
    mtext(
      "Study estimates and separate outcome-specific random-effects estimates",
      side = 3, outer = TRUE, line = -0.35, cex = 1.00
    )
    mtext(
      "RR < 1 favours EUS-CDS for adverse outcomes. Diamonds are pooled estimates; each outcome is analysed separately.",
      side = 1, line = 2.0, cex = 0.94, font = 2
    )
    mtext("Risk ratio (EUS-CDS vs ERCP)", side = 1, line = 3.65,
          cex = 0.96, font = 1)
    mtext(
      "† Mortality follow-up differs by study (in-hospital or 90-day). Very small confidence limits use threshold notation in the right-hand column; intervals may extend beyond the displayed axis. * p<0.05; ** p<0.01; *** p<0.001; nominal, unadjusted.",
      side = 1, outer = TRUE, line = 1.65, cex = 0.82, adj = 0
    )
    mtext(
      "Crude observational associations; not adjusted causal effects. No estimate is pooled across different outcome definitions.",
      side = 1, outer = TRUE, line = 0.45, cex = 0.82, adj = 0
    )
  }

  stem = file.path(figure_dir, filename)
  pdf(paste0(stem, ".pdf"), width = width, height = height,
      onefile = FALSE, useDingbats = FALSE, family = "Helvetica")
  draw()
  dev.off()

  png(paste0(stem, ".png"), width = width, height = height,
      units = "in", res = dpi, type = "cairo", bg = "white")
  draw()
  dev.off()

  tiff(paste0(stem, ".tiff"), width = width, height = height,
       units = "in", res = dpi, compression = "lzw",
       type = "cairo", bg = "white")
  draw()
  dev.off()

  # Keep the omitted methodological detail available for audit/review.
  summary_lines = c(
    "Abstract / presentation figure - full outcome-specific model summaries",
    "The graphic suppresses counts, Q, df, p(Q), I-squared, tau-squared, source dataset and pooling caveat to improve presentation clarity.",
    "All four analyses remain separate REML random-effects models with Hartung-Knapp inference.",
    "Stars refer to nominal treatment-effect p-values only; no multiplicity adjustment.",
    vapply(groups, function(g) {
      paste0(
        g$label, ": k=", g$res$k,
        "; RR=", fmtx(exp(g$res$b), 2),
        " [", fmtx(exp(g$res$ci.lb), 2), ", ", fmtx(exp(g$res$ci.ub), 2), "]",
        "; p=", fmtp(g$res$pval), " ", p_stars(g$res$pval),
        "; Q=", fmtx(g$res$QE), "; df=", g$res$k - g$res$p,
        "; p(Q)=", fmtp(g$res$QEp), "; I2=", fmtx(g$res$I2, 1),
        "%; tau2=", fmtx(g$res$tau2, 3),
        "; cohorts=", paste(unique(paste(g$d$study, g$d$dataset, sep = ": ")), collapse = " | "),
        "; caveat=", unique(g$d$pooling_caveat)[1]
      )
    }, character(1))
  )
  writeLines(summary_lines, con = paste0(stem, "_model_summaries.txt"))
  message("Created abstract figure with ", length(groups), " concise endpoint blocks.")
}


# =============================================================================
# INPUTS AND FIGURE SELECTION
# =============================================================================

major = read_outcomes(major_file)
secondary = read_outcomes(secondary_file)

check_duplicates = function(dat, label) {
  dup = duplicated(dat[c("outcome", "study")])
  if (any(dup)) {
    stop(label, " contains repeated study contributions: ",
         paste(unique(dat$outcome[dup]), collapse = "; "))
  }
}
check_duplicates(major, "major_outcomes.csv")
check_duplicates(secondary, "secondary_outcomes.csv")

all_continuous = secondary[secondary$data_type == "continuous", , drop = FALSE]

key_binary = rbind(
  major[major$outcome %in% c(
    "CR-POPF (ISGPS/ISGPF grade B/C)",
    "Major morbidity (Clavien-Dindo grade III or higher)",
    "All-cause postoperative mortality (all reported follow-up)"
  ), , drop = FALSE],
  secondary[secondary$outcome %in% c(
    "Any postoperative complication (all grades; mixed follow-up)",
    "Biliary leak / fistula (mixed grading)",
    "Delayed gastric emptying (mixed grading)",
    "Postoperative bleeding / PPH (mixed definition)",
    "Reoperation / revision surgery",
    "R0 resection"
  ), , drop = FALSE]
)

supplementary_binary = rbind(
  major[major$outcome == "POPF (all reported grades; broad sensitivity)", , drop = FALSE],
  secondary[secondary$outcome %in% c(
    "Chyle leak / chylous ascites (mixed grading)",
    "Intra-abdominal infection / abscess / collection",
    "Stent obstruction before surgery",
    "Stent migration before surgery",
    "Preoperative cholangitis / biliary infection",
    "Post-drainage pancreatitis"
  ), , drop = FALSE]
)

make_abstract_figure(
  key_binary, abstract_specifications,
  "Figure_Abstract_Key_results",
  width = 14, height = 12.4, dpi = 450
)

make_long_binary_figure(
  key_binary, key_binary_specifications,
  "Figure_1_Key_binary_outcomes",
  "Figure 1. Key binary outcomes: EUS-CDS versus ERCP",
  "One long RR forest plot; each coloured block is a separate outcome-specific meta-analysis.",
  width = 20, height = 21, dpi = 450,
  footer_extra = "Crude 2x2 RRs from observational cohorts (matched, per-protocol and unmatched sets); interpret as associations, not adjusted causal effects. Mortality combines in-hospital and 90-day reports and is not a uniform 90-day endpoint."
)

make_long_binary_figure(
  supplementary_binary, supplementary_binary_specifications,
  "Figure_S1_Supplementary_binary_outcomes",
  "Supplementary Figure S1. Additional binary outcomes",
  "Separate outcome-specific pooled estimates on a common log-RR scale.",
  width = 20, height = 18, dpi = 400,
  footer_extra = "Crude observational 2x2 RRs. Stent obstruction and migration are not combined because the same patient may experience both."
)

continuous_specifications = list(
  list(outcome = "Operative time (minutes)", label = "Operative time (minutes)",
       definition = "Mean difference in operative duration, minutes."),
  list(outcome = "Intraoperative blood loss (mL)", label = "Intraoperative blood loss (mL)",
       definition = "Mean difference in intraoperative blood loss, mL."),
  list(outcome = "Hospital length of stay (days; mixed reporting)",
       label = "Hospital length of stay (days)",
       definition = "Mean difference in hospital or postoperative length of stay, days."),
  list(outcome = "Time from drainage to surgery (no neoadjuvant therapy)",
       label = "Time from drainage to surgery (days)",
       definition = "Mean difference among patients without neoadjuvant therapy, days.")
)
make_continuous_figure(
  all_continuous, continuous_specifications,
  "Figure_S2_Continuous_outcomes",
  "Supplementary Figure S2. Continuous perioperative outcomes",
  width = 18, height = 24, dpi = 400
)

writeLines(c(
  paste("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
  paste("R:", getRversion()),
  paste("metafor:", as.character(packageVersion("metafor"))),
  "Binary endpoints: escalc(measure='RR') followed by a separate rma(REML, Hartung-Knapp) model per endpoint.",
  "Long forest plots use forest() for all study-level RRs and addpoly() for each separate outcome-specific pooled diamond.",
  "No overall meta-analysis across distinct outcome definitions is calculated.",
  "Significance stars apply only to two-sided pooled treatment-effect p-values: * <0.05, ** <0.01, *** <0.001; ns >=0.05.",
  "Stars are not assigned based on heterogeneity p-values.",
  "Prediction intervals are not shown because each outcome has only two or three independent cohorts.",
  "Study and pooled estimates are shown; outcome-level model summaries are saved as sidecar text files.",
  "Continuous outcomes use native-unit mean differences on separate panels because minutes, mL and days cannot share one scale.",
  "All outcome definitions, data conversions, and follow-up differences remain documented in the two CSV inputs."
), con = file.path(figure_dir, "figure_run_notes.txt"))

message("Key binary, supplementary binary, and continuous forest figures created successfully.")
