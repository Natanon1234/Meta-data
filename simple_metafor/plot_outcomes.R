# Two BCG-style graphical-abstract forest plots.
# Run from the repository root: Rscript --vanilla simple_metafor/plot_outcomes.R

library(metafor)

input_dir <- "simple_metafor"
figure_dir <- file.path(input_dir, "figures")
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

binary <- read.csv(file.path(input_dir, "plot_data_binary.csv"), stringsAsFactors = FALSE)
continuous <- read.csv(file.path(input_dir, "plot_data_continuous.csv"), stringsAsFactors = FALSE)

fmt <- function(x, d = 2) sprintf(paste0("%.", d, "f"), as.numeric(x))
fmtp <- function(p) ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
fmt_rr <- function(x) if (x < 0.005) "<0.005" else fmt(x, 2)

# Each endpoint is fitted separately. Never pool unlike outcomes together.
binary_models <- lapply(unique(binary$outcome), function(label) {
  d <- binary[binary$outcome == label, ]
  d$no_eus <- d$total_eus - d$events_eus
  d$no_ercp <- d$total_ercp - d$events_ercp
  es <- escalc(measure = "RR", ai = events_eus, bi = no_eus,
               ci = events_ercp, di = no_ercp, data = d,
               add = 0.5, to = "only0")
  list(label = label, data = es,
       fit = rma(yi, vi, data = es, method = "REML", test = "knha"))
})

continuous_models <- lapply(unique(continuous$outcome), function(label) {
  d <- continuous[continuous$outcome == label, ]
  es <- escalc(measure = "MD", m1i = mean_eus, sd1i = sd_eus, n1i = n_eus,
               m2i = mean_ercp, sd2i = sd_ercp, n2i = n_ercp, data = d)
  list(label = label, data = es,
       fit = rma(yi, vi, data = es, method = "REML", test = "knha"))
})

# -------------------------------------------------------------------------
# Figure 1: binary postoperative outcomes (shared log risk-ratio axis).
# -------------------------------------------------------------------------
plot_binary <- function() {
  colours <- c("#24527A", "#24766F", "#A65B35", "#72558A")
  groups <- vector("list", length(binary_models))
  y <- 0
  for (i in seq_along(binary_models)) {
    z <- binary_models[[i]]
    study_y <- seq(y - 1, by = -1, length.out = z$fit$k)
    pooled_y <- min(study_y) - 0.75
    groups[[i]] <- c(z, list(study_y = study_y, pooled_y = pooled_y,
                             colour = colours[i]))
    y <- pooled_y - 1.35
  }
  offset <- 2.1 - min(vapply(groups, function(z) z$pooled_y, numeric(1)))
  for (i in seq_along(groups)) {
    groups[[i]]$study_y <- groups[[i]]$study_y + offset
    groups[[i]]$pooled_y <- groups[[i]]$pooled_y + offset
  }

  yi <- unlist(lapply(groups, function(z) z$data$yi))
  vi <- unlist(lapply(groups, function(z) z$data$vi))
  rows <- unlist(lapply(groups, function(z) z$study_y))
  slabs <- unlist(lapply(groups, function(z) z$data$study))
  ilab <- do.call(rbind, lapply(groups, function(z)
    cbind(z$data$events_eus, z$data$total_eus - z$data$events_eus,
          z$data$events_ercp, z$data$total_ercp - z$data$events_ercp)))
  section_y <- vapply(groups, function(z) max(z$study_y) + 0.85, numeric(1))
  header_y <- max(section_y)
  xpos <- c(-10.2, -8.8, -5.8, -4.4)

  draw <- function() {
    par(mar = c(5.2, 0.5, 2.3, 0.5), oma = c(3.4, 0.4, 1.4, 0.4),
        xpd = NA, family = "sans", cex = 0.9, lend = "butt")
    forest(yi, vi = vi, slab = slabs, rows = rows,
           atransf = exp, at = log(c(0.1, 0.25, 0.5, 1, 2, 4, 10)),
           alim = log(c(0.05, 20)), xlim = c(-18.2, 8.7),
           ylim = c(0, header_y + 2.5), ilab = ilab, ilab.xpos = xpos,
           ilab.pos = 2, textpos = c(-13.5, 8.2), header = FALSE,
           pch = 15, col = "#34495E", colci = "#34495E",
           cex = 0.88, cex.axis = 0.9, digits = 2,
           refline = 0, shade = TRUE, xlab = "")
    text(-13.5, header_y + 1.4, "Author(s), year", adj = c(0, 0.5), font = 2)
    text(c(-9.5, -5.1), header_y + 2.05, c("EUS-CDS", "ERCP"), font = 2)
    text(xpos, header_y + 1.4,
         c("Events", "No events", "Events", "No events"), font = 2, cex = 0.85)
    text(8.2, header_y + 1.4, "RR [95% CI]", adj = c(1, 0.5), font = 2)

    for (z in groups) {
      top <- max(z$study_y) + 0.85
      segments(-17.75, top + 0.20, -17.75, z$pooled_y - 0.35,
               col = z$colour, lwd = 3.5)
      text(-17.35, top, z$label, adj = c(0, 0.5),
           font = 2, col = z$colour, cex = 0.84)
      addpoly(z$fit, row = z$pooled_y, atransf = exp,
              mlab = "", annotate = FALSE, col = z$colour,
              border = z$colour, efac = 0.55, cex = 0.82)
      text(-13.5, z$pooled_y,
           paste0("Pooled (p = ", fmtp(z$fit$pval), ")"),
           adj = c(0, 0.5), cex = 0.82)
      text(8.2, z$pooled_y,
           paste0(fmt(exp(z$fit$b)), " [", fmt_rr(exp(z$fit$ci.lb)), ", ",
                  fmt(exp(z$fit$ci.ub)), "]"),
           adj = c(1, 0.5), cex = 0.82)
      segments(-17.9, z$pooled_y - 0.48, 8.4, z$pooled_y - 0.48,
               col = "grey82", lwd = 0.6)
    }
    mtext("Key postoperative outcomes: EUS-CDS versus ERCP",
          side = 3, outer = TRUE, line = 0.25, cex = 1.35, font = 2)
    mtext("Favours EUS-CDS", side = 1, at = log(0.25), line = 1.8,
          font = 2, cex = 0.88)
    mtext("Favours ERCP", side = 1, at = log(4), line = 1.8,
          font = 2, cex = 0.88)
    mtext("Risk ratio (EUS-CDS / ERCP)", side = 1, line = 3.3, cex = 0.95)
    mtext("RR < 1 favours EUS-CDS for these adverse outcomes. Each outcome has its own REML model with Hartung-Knapp inference; no cross-outcome pooling.",
          side = 1, outer = TRUE, line = 1.75, adj = 0, cex = 0.78)
    mtext("Crude observational comparisons. Any-complication follow-up varies (up to 30 days versus 90 days); mortality windows are mixed (in-hospital, unspecified, and 90 days).",
          side = 1, outer = TRUE, line = 0.55, adj = 0, cex = 0.76)
  }

  pdf(file.path(figure_dir, "Graphical_Abstract_Clinical_Outcomes.pdf"),
      width = 15, height = 12, useDingbats = FALSE)
  draw(); dev.off()
  png(file.path(figure_dir, "Graphical_Abstract_Clinical_Outcomes.png"),
      width = 15, height = 12, units = "in", res = 450, type = "cairo", bg = "white")
  draw(); dev.off()
  tiff(file.path(figure_dir, "Graphical_Abstract_Clinical_Outcomes.tiff"),
       width = 15, height = 12, units = "in", res = 450,
       compression = "lzw", type = "cairo", bg = "white")
  draw(); dev.off()

  writeLines(c("Key postoperative outcomes; separate REML models with Hartung-Knapp inference.",
    "Crude observational event-count comparisons; not adjusted causal effects.",
    "Follow-up caveats: any complications up to 30 days vs day 90; mortality in-hospital, unspecified, and 90-day.",
    vapply(groups, function(z) paste0(z$label, ": k=", z$fit$k,
      "; RR=", fmt(exp(z$fit$b)), " [", fmt_rr(exp(z$fit$ci.lb)), ", ",
      fmt(exp(z$fit$ci.ub)), "]; p=", fmtp(z$fit$pval),
      "; I2=", fmt(z$fit$I2, 1), "%"), character(1))),
    file.path(figure_dir, "Graphical_Abstract_Clinical_Outcomes_summary.txt"))
}

# -------------------------------------------------------------------------
# Figure 2: four vertically stacked continuous panels, each on its own scale.
plot_continuous <- function() {
  colours <- c("#24527A", "#24766F", "#72558A", "#A65B35")

  draw <- function() {
    par(mfrow = c(4, 1), mar = c(4.5, 0.5, 2.6, 0.5),
        oma = c(5.5, 0.3, 1.7, 0.3), xpd = NA,
        family = "sans", cex = 0.9, lend = "butt")

    for (i in seq_along(continuous_models)) {
      z <- continuous_models[[i]]
      d <- z$data
      r <- z$fit
      se <- sqrt(d$vi)
      limits <- range(c(d$yi - 1.96 * se, d$yi + 1.96 * se,
                        r$ci.lb, r$ci.ub, 0), finite = TRUE)
      span <- diff(limits)
      if (!is.finite(span) || span <= 0) span <- 1
      alim <- limits + c(-0.12, 0.12) * span
      left <- min(alim)
      right <- max(alim)
      xlim <- c(left - 5.2 * span, right + 2.0 * span)
      textpos <- c(left - 4.9 * span, right + 1.8 * span)
      xpos <- left - span * c(3.45, 2.85, 2.35, 1.55, 0.95, 0.40)

      forest(d$yi, vi = d$vi, slab = d$study, rows = seq(r$k, 1),
             at = pretty(alim, n = 4), alim = alim, xlim = xlim,
             ylim = c(-3.0, r$k + 3.0), textpos = textpos,
             ilab = cbind(d$mean_eus, d$sd_eus, d$n_eus,
                          d$mean_ercp, d$sd_ercp, d$n_ercp),
             ilab.xpos = xpos, ilab.pos = 2,
             header = FALSE, pch = 15, col = "#34495E",
             colci = "#34495E", shade = TRUE, refline = 0,
             cex = 0.88, cex.axis = 0.82, digits = 1,
             xlab = "Mean difference (EUS-CDS minus ERCP)", cex.lab = 0.82)

      text(textpos[1], r$k + 2.25, "Study", adj = c(0, 0.5),
           font = 2, cex = 0.86)
      text(c(mean(xpos[1:3]), mean(xpos[4:6])), r$k + 2.25,
           c("EUS-CDS", "ERCP"), font = 2, cex = 0.88)
      text(xpos, r$k + 1.55, rep(c("Mean", "SD", "n"), 2),
           font = 2, cex = 0.78)
      text(textpos[2], r$k + 2.25, "MD [95% CI]",
           adj = c(1, 0.5), font = 2, cex = 0.86)

      addpoly(r, row = 0, mlab = "", annotate = FALSE,
              col = colours[i], border = colours[i],
              efac = 0.55, cex = 0.82)
      text(textpos[1], 0, paste0("Pooled (p = ", fmtp(r$pval), ")"),
           adj = c(0, 0.5), cex = 0.82)
      text(textpos[2], 0,
           paste0(fmt(r$b, 1), " [", fmt(r$ci.lb, 1), ", ",
                  fmt(r$ci.ub, 1), "]"),
           adj = c(1, 0.5), cex = 0.82)
      mtext(z$label, side = 3, line = 1.55, adj = 0,
            cex = 0.98, font = 2, col = colours[i])
    }

    mtext("Perioperative and process outcomes",
          side = 3, outer = TRUE, line = 0.25, cex = 1.3, font = 2)
    mtext("NEGATIVE / LEFT favours EUS-CDS                         POSITIVE / RIGHT favours ERCP",
          side = 1, outer = TRUE, line = 3.65, cex = 0.94, font = 2)
    mtext("Mean difference = EUS-CDS minus ERCP. Each outcome has a separate REML random-effects model with Hartung-Knapp inference; axes are outcome-specific.",
          side = 1, outer = TRUE, line = 2.35, adj = 0, cex = 0.78)
    mtext("Median/IQR values were converted to means/SDs. Belfil Ns for operative time, blood loss and length of stay are assumed; Fritzsche length-of-stay SD was reconstructed. Interpret as exploratory.",
          side = 1, outer = TRUE, line = 0.85, adj = 0, cex = 0.74)
  }

  pdf(file.path(figure_dir, "Graphical_Abstract_Continuous_Outcomes.pdf"),
      width = 16, height = 19, useDingbats = FALSE)
  draw(); dev.off()
  png(file.path(figure_dir, "Graphical_Abstract_Continuous_Outcomes.png"),
      width = 16, height = 19, units = "in", res = 450,
      type = "cairo", bg = "white")
  draw(); dev.off()
  tiff(file.path(figure_dir, "Graphical_Abstract_Continuous_Outcomes.tiff"),
       width = 16, height = 19, units = "in", res = 450,
       compression = "lzw", type = "cairo", bg = "white")
  draw(); dev.off()

  writeLines(c("Continuous outcomes; separate REML models with Hartung-Knapp inference.",
    "Mean difference is EUS-CDS minus ERCP; negative values favour EUS-CDS for lower-is-better outcomes; positive values favour ERCP.",
    "Medians/IQRs were converted to means/SDs. Belfil Ns for operative time, blood loss and length of stay are assumed; Fritzsche length-of-stay SD was reconstructed.",
    vapply(continuous_models, function(z) paste0(z$label, ": k=", z$fit$k,
      "; MD=", fmt(z$fit$b), " [", fmt(z$fit$ci.lb), ", ",
      fmt(z$fit$ci.ub), "]; p=", fmtp(z$fit$pval),
      "; I2=", fmt(z$fit$I2, 1), "%"), character(1))),
    file.path(figure_dir, "Graphical_Abstract_Continuous_Outcomes_summary.txt"))
}

plot_binary()
plot_continuous()

# -------------------------------------------------------------------------
# One-page graphical abstract: clinical forest plot + concise process summary.
# -------------------------------------------------------------------------
plot_one_page_abstract <- function() {
  colours <- c("#24527A", "#24766F", "#A65B35", "#72558A")
  groups <- vector("list", length(binary_models))
  cursor <- 0

  for (i in seq_along(binary_models)) {
    z <- binary_models[[i]]
    k <- z$fit$k
    study_y <- seq(cursor - 1, by = -1, length.out = k)
    pooled_y <- min(study_y) - 0.62
    groups[[i]] <- c(z, list(
      study_y = study_y, pooled_y = pooled_y,
      header_y = cursor, colour = colours[i]
    ))
    cursor <- pooled_y - 1.05
  }

  min_y <- min(vapply(groups, function(z) z$pooled_y, numeric(1)))
  offset <- 2.5 - min_y
  for (i in seq_along(groups)) {
    groups[[i]]$study_y <- groups[[i]]$study_y + offset
    groups[[i]]$pooled_y <- groups[[i]]$pooled_y + offset
    groups[[i]]$header_y <- groups[[i]]$header_y + offset
  }

  yi <- unlist(lapply(groups, function(z) as.numeric(z$data$yi)))
  vi <- unlist(lapply(groups, function(z) as.numeric(z$data$vi)))
  rows <- unlist(lapply(groups, function(z) z$study_y))
  slabs <- unlist(lapply(groups, function(z) as.character(z$data$study)))
  max_y <- max(vapply(groups, function(z) z$header_y, numeric(1)))
  min_y <- min(vapply(groups, function(z) z$pooled_y, numeric(1)))

  fmt_signed <- function(x, digits = 1) {
    sign <- if (x < 0) "\u2212" else if (x > 0) "+" else ""
    paste0(sign, fmt(abs(x), digits))
  }
  rr_lower <- function(x) if (x < 0.005) "<0.005" else fmt(x, 2)

  draw <- function() {
    # Full-page coordinate system for title and conclusion.
    par(fig = c(0, 1, 0, 1), mar = c(0, 0, 0, 0), xpd = NA)
    plot.new()
    plot.window(xlim = c(0, 1), ylim = c(0, 1))
    rect(0, 0.86, 1, 1, col = "#F3F6F9", border = NA)
    text(0.035, 0.955, "EUS-CDS vs ERCP before pancreatoduodenectomy",
         adj = c(0, 0.5), cex = 1.55, font = 2, col = "#172B3A")
    text(0.035, 0.895,
         "Comparative observational evidence | Postoperative safety and perioperative outcomes",
         adj = c(0, 0.5), cex = 0.91, col = "#526575")

    # Large clinical forest plot: study effects and separate pooled estimates.
    par(fig = c(0.025, 0.655, 0.225, 0.845),
        mar = c(4.6, 0.1, 1.0, 0.1), xpd = NA, new = TRUE,
        family = "sans", cex = 0.9, lend = "butt")
    forest(
      yi, vi = vi, slab = slabs, rows = rows,
      atransf = exp,
      at = log(c(0.1, 0.25, 0.5, 1, 2, 4, 10)),
      alim = log(c(0.1, 10)),
      xlim = c(-15.5, 6.4),
      ylim = c(min_y - 1.0, max_y + 1.65),
      textpos = c(-12.9, 6.15),
      header = FALSE, pch = 15,
      col = "#34495E", colci = "#34495E",
      cex = 0.82, cex.axis = 0.82,
      digits = 2, refline = 0, shade = TRUE, xlab = ""
    )
    text(-12.9, max_y + 1.15, "STUDY", adj = c(0, 0.5),
         cex = 0.78, font = 2)
    text(6.15, max_y + 1.15, "RR [95% CI]", adj = c(1, 0.5),
         cex = 0.78, font = 2)

    for (z in groups) {
      text(-15.15, z$header_y, z$label, adj = c(0, 0.5),
           cex = 0.86, font = 2, col = z$colour)
      segments(-15.35, z$header_y - 0.12, -15.35,
               z$pooled_y - 0.32, col = z$colour, lwd = 3)
      addpoly(z$fit, row = z$pooled_y, atransf = exp,
              mlab = "", annotate = FALSE, col = z$colour,
              border = z$colour, efac = 0.48, cex = 0.78)
      text(-12.9, z$pooled_y,
           paste0("Pooled  (p=", fmtp(z$fit$pval), ")"),
           adj = c(0, 0.5), cex = 0.77, font = 2)
      lo <- exp(z$fit$ci.lb)
      hi <- exp(z$fit$ci.ub)
      text(6.15, z$pooled_y,
           paste0(fmt(exp(z$fit$b)), " [", rr_lower(lo), ", ",
                  fmt(hi), "]"),
           adj = c(1, 0.5), cex = 0.77, font = 2)
      segments(-15.2, z$pooled_y - 0.38, 6.2, z$pooled_y - 0.38,
               col = "grey85", lwd = 0.6)
    }

    mtext("RR < 1 favours EUS-CDS                         RR > 1 favours ERCP",
          side = 1, line = 1.45, cex = 0.84, font = 2)
    mtext("Risk ratio (EUS-CDS / ERCP)", side = 1, line = 3.0, cex = 0.88)

    # Compact continuous-outcome summaries rather than a second dense forest.
    par(fig = c(0.68, 0.975, 0.225, 0.845),
        mar = c(0.15, 0.12, 0.15, 0.12), xpd = NA, new = TRUE,
        family = "sans")
    plot.new()
    plot.window(xlim = c(0, 1), ylim = c(0, 1))
    rect(0, 0, 1, 1, col = "#F5F7F9", border = "#DCE3E9")
    text(0.06, 0.95, "PERIOPERATIVE", adj = c(0, 0.5),
         cex = 1.08, font = 2, col = "#172B3A")
    text(0.06, 0.895, "Exploratory pooled mean differences",
         adj = c(0, 0.5), cex = 0.79, col = "#526575")

    short_labels <- c("Operative time", "Blood loss",
                      "Drainage to surgery", "Length of stay")
    units <- c("min", "mL", "days", "days")
    card_y <- c(0.78, 0.59, 0.40, 0.21)
    for (i in seq_along(continuous_models)) {
      z <- continuous_models[[i]]
      r <- z$fit
      y <- card_y[i]
      rect(0.045, y - 0.075, 0.955, y + 0.065,
           col = "white", border = "#E0E6EB")
      text(0.075, y + 0.027, short_labels[i], adj = c(0, 0.5),
           cex = 0.85, font = 2, col = colours[i])
      result <- paste0(
        fmt_signed(as.numeric(r$b), 1), " ", units[i],
        "  (", fmt_signed(r$ci.lb, 1), " to ",
        fmt_signed(r$ci.ub, 1), ")"
      )
      text(0.075, y - 0.027, result, adj = c(0, 0.5),
           cex = 0.78, col = "#263746")
    }
    text(0.06, 0.075,
         "All 95% CIs include no difference (MD=0).",
         adj = c(0, 0.5), cex = 0.78, font = 2, col = "#526575")
    text(0.06, 0.027,
         "MD = EUS-CDS minus ERCP; negative = lower value with EUS-CDS.",
         adj = c(0, 0.5), cex = 0.66, col = "#526575")

    # The conclusion is the dominant, immediately readable takeaway.
    par(fig = c(0.025, 0.975, 0.025, 0.195),
        mar = c(0, 0, 0, 0), xpd = NA, new = TRUE,
        family = "sans")
    plot.new()
    plot.window(xlim = c(0, 1), ylim = c(0, 1))
    rect(0, 0, 1, 1, col = "#EAF1F6", border = NA)
    text(0.025, 0.76, "NO CLEAR DIFFERENCE DETECTED",
         adj = c(0, 0.5), cex = 1.22, font = 2, col = "#173B57")
    text(0.025, 0.46,
         "All pooled clinical CIs cross RR=1; all perioperative CIs cross MD=0.",
         adj = c(0, 0.5), cex = 0.91, font = 2, col = "#263746")
    text(0.025, 0.20,
         "Small observational evidence base: results are imprecise and do not establish equivalence or non-inferiority.",
         adj = c(0, 0.5), cex = 0.78, col = "#526575")
    text(0.975, 0.20,
         "3 cohorts | 2-3 studies per outcome | crude estimates",
         adj = c(1, 0.5), cex = 0.68, col = "#526575")
  }

  stem <- file.path(figure_dir, "Graphical_Abstract_OnePage")
  pdf(paste0(stem, ".pdf"), width = 18, height = 10.5,
      onefile = FALSE, useDingbats = FALSE, family = "Helvetica")
  draw()
  dev.off()
  png(paste0(stem, ".png"), width = 18, height = 10.5,
      units = "in", res = 400, type = "cairo", bg = "white")
  draw()
  dev.off()
  tiff(paste0(stem, ".tiff"), width = 18, height = 10.5,
       units = "in", res = 400, compression = "lzw",
       type = "cairo", bg = "white")
  draw()
  dev.off()

  writeLines(c(
    "CONCLUSION: No clear difference was detected in the selected clinical or perioperative outcomes.",
    "All pooled clinical confidence intervals include RR=1; all continuous confidence intervals include MD=0.",
    "The small observational evidence base and wide intervals do not establish equivalence or non-inferiority.",
    "Crude comparisons; 2-3 studies per outcome. Follow-up differs across cohorts; continuous estimates include converted or assumed inputs.",
    vapply(binary_models, function(z) paste0(
      z$label, ": RR=", fmt(exp(z$fit$b)), " [",
      rr_lower(exp(z$fit$ci.lb)), ", ", fmt(exp(z$fit$ci.ub)),
      "]; p=", fmtp(z$fit$pval)
    ), character(1)),
    vapply(continuous_models, function(z) paste0(
      z$label, ": MD=", fmt(as.numeric(z$fit$b)), " [",
      fmt(z$fit$ci.lb), ", ", fmt(z$fit$ci.ub),
      "]; p=", fmtp(z$fit$pval)
    ), character(1))
  ), file.path(figure_dir, "Graphical_Abstract_OnePage_summary.txt"))
}

plot_one_page_abstract()

plot_one_page_abstract()
message("Created the graphical-abstract figures.")
