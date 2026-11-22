# =============================================================================
# Simple forest plots for the EUS-CDS versus ERCP systematic review
# Inputs: major_outcomes.csv and secondary_outcomes.csv
# Run: Rscript --vanilla plot_outcomes.R
# =============================================================================

options(stringsAsFactors = FALSE, scipen = 999, width = 120)

if (!requireNamespace("metafor", quietly = TRUE)) {
  stop('Install metafor first: install.packages("metafor")')
}
suppressPackageStartupMessages(library(metafor))

script_args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", script_args, value = TRUE)
script_path <- if (length(file_arg)) sub("^--file=", "", file_arg[1]) else "plot_outcomes.R"
work_dir <- dirname(normalizePath(script_path, winslash = "/", mustWork = TRUE))
plot_dir <- file.path(work_dir, "figures")
dir.create(plot_dir, showWarnings = FALSE, recursive = TRUE)

read_input <- function(file) {
  x <- read.csv(file.path(work_dir, file), stringsAsFactors = FALSE,
                na.strings = c("", "NA"), check.names = FALSE)
  numeric_cols <- c("events_eus", "total_eus", "events_ercp", "total_ercp",
                    "mean_eus", "sd_eus", "n_eus", "mean_ercp", "sd_ercp", "n_ercp")
  for (nm in numeric_cols) x[[nm]] <- suppressWarnings(as.numeric(x[[nm]]))
  x
}

fmt <- function(x, digits = 2) {
  ifelse(is.na(x), "NA", formatC(x, digits = digits, format = "f"))
}
safe_name <- function(x) {
  x <- gsub("[^A-Za-z0-9]+", "_", x)
  gsub("^_+|_+$", "", x)
}

plot_one <- function(d) {
  d <- d[order(d$study, d$year), , drop = FALSE]
  outcome <- unique(d$outcome)[1]
  lane <- unique(d$analysis_lane)[1]
  definition <- unique(d$definition)[1]
  caveat <- unique(d$pooling_caveat[nzchar(d$pooling_caveat)])
  study_labels <- paste(d$study, d$year, sep = ", ")

  if (length(unique(d$data_type)) != 1) stop("Mixed data types in: ", outcome)

  if (d$data_type[1] == "binary") {
    valid <- with(d,
      !is.na(events_eus) & !is.na(total_eus) &
      !is.na(events_ercp) & !is.na(total_ercp) &
      total_eus > 0 & total_ercp > 0 &
      events_eus >= 0 & events_ercp >= 0 &
      events_eus <= total_eus & events_ercp <= total_ercp
    )
    d <- d[valid, , drop = FALSE]
    if (!nrow(d)) return(invisible(NULL))

    # Do not pool double-zero or double-all-event comparisons.
    no_eus <- d$total_eus - d$events_eus
    no_ercp <- d$total_ercp - d$events_ercp
    informative <- !((d$events_eus == 0 & d$events_ercp == 0) |
                     (no_eus == 0 & no_ercp == 0))
    d <- d[informative, , drop = FALSE]
    no_eus <- d$total_eus - d$events_eus
    no_ercp <- d$total_ercp - d$events_ercp
    if (!nrow(d)) return(invisible(NULL))

    es <- escalc(
      measure = "RR",
      ai = d$events_eus, bi = no_eus,
      ci = d$events_ercp, di = no_ercp,
      add = 0.5, to = "only0",
      slab = paste(d$study, d$year, sep = ", ")
    )
    k <- nrow(es)
    res <- if (k >= 2) rma(yi, vi, data = es, method = "REML", test = "knha") else NULL

    main <- paste0(outcome, "\n", lane, " | k = ", k)
    if (!is.null(res)) {
      forest(
        res, slab = es$slab, atransf = exp,
        at = log(c(0.1, 0.25, 0.5, 1, 2, 4, 10)),
        alim = log(c(0.1, 10)), xlim = c(-12, 6),
        ilab = cbind(d$events_eus, no_eus, d$events_ercp, no_ercp),
        ilab.xpos = c(-9.5, -8.0, -6.0, -4.5),
        refline = 0, header = "Study",
        ilab.lab = c("Event", "No event", "Event", "No event"),
        xlab = "Risk ratio (EUS-CDS vs ERCP)", main = main,
        cex = 0.82, mlab = ""
      )
      text(c(-8.75, -5.25), k + 2.7, c("EUS-CDS", "ERCP"), cex = 0.78, font = 2)
      q_text <- paste0(
        "REML random effects (Q = ", fmt(res$QE),
        ", df = ", res$k - res$p,
        ", p = ", format.pval(res$QEp, digits = 2, eps = 0.001),
        "; I2 = ", fmt(res$I2, 1), "%; tau2 = ", fmt(res$tau2), ")"
      )
      text(-11.8, -1.3, q_text, pos = 4, cex = 0.68)
    } else {
      forest(
        es$yi, vi = es$vi, slab = es$slab, atransf = exp,
        at = log(c(0.1, 0.25, 0.5, 1, 2, 4, 10)),
        alim = log(c(0.1, 10)), xlim = c(-10, 6),
        ilab = cbind(d$events_eus, no_eus, d$events_ercp, no_ercp),
        ilab.xpos = c(-8.0, -6.7, -4.8, -3.5),
        refline = 0, header = "Study",
        xlab = "Risk ratio (EUS-CDS vs ERCP)",
        main = paste0(main, "\nSingle-study estimate; no pooled model"),
        cex = 0.82
      )
    }
    dir_lab <- unique(d$direction)[1]
    left <- if (dir_lab == "higher_better") "Favours ERCP" else "Favours EUS-CDS"
    right <- if (dir_lab == "higher_better") "Favours EUS-CDS" else "Favours ERCP"
    mtext(paste(left, "| RR = 1 |", right), side = 1, line = 2.6, cex = 0.7)

  } else if (d$data_type[1] == "continuous") {
    valid <- with(d,
      !is.na(mean_eus) & !is.na(sd_eus) & !is.na(n_eus) &
      !is.na(mean_ercp) & !is.na(sd_ercp) & !is.na(n_ercp) &
      sd_eus >= 0 & sd_ercp >= 0 & n_eus > 1 & n_ercp > 1
    )
    d <- d[valid, , drop = FALSE]
    if (!nrow(d)) return(invisible(NULL))

    es <- escalc(
      measure = "MD",
      m1i = d$mean_eus, sd1i = d$sd_eus, n1i = d$n_eus,
      m2i = d$mean_ercp, sd2i = d$sd_ercp, n2i = d$n_ercp,
      slab = paste(d$study, d$year, sep = ", ")
    )
    k <- nrow(es)
    res <- if (k >= 2) rma(yi, vi, data = es, method = "REML", test = "knha") else NULL
    main <- paste0(outcome, "\n", lane, " | k = ", k)

    if (!is.null(res)) {
      forest(res, slab = es$slab, refline = 0,
             xlab = "Mean difference (EUS-CDS minus ERCP)",
             main = main, cex = 0.82, mlab = "")
      q_text <- paste0(
        "REML random effects (Q = ", fmt(res$QE),
        ", df = ", res$k - res$p,
        ", p = ", format.pval(res$QEp, digits = 2, eps = 0.001),
        "; I2 = ", fmt(res$I2, 1), "%; tau2 = ", fmt(res$tau2), ")"
      )
      mtext(q_text, side = 1, line = 3.0, adj = 0, cex = 0.68)
    } else {
      forest(es$yi, vi = es$vi, slab = es$slab, refline = 0,
             xlab = "Mean difference (EUS-CDS minus ERCP)",
             main = paste0(main, "\nSingle-study estimate; no pooled model"),
             cex = 0.82)
    }
    dir_lab <- unique(d$direction)[1]
    left <- if (dir_lab == "higher_better") "Favours ERCP" else "Favours EUS-CDS"
    right <- if (dir_lab == "higher_better") "Favours EUS-CDS" else "Favours ERCP"
    mtext(paste(left, "| MD = 0 |", right), side = 1, line = 2.0, cex = 0.7)
  } else {
    stop("Unknown data_type in outcome: ", d$data_type[1])
  }

  mtext(paste0("Definition: ", definition), side = 3, line = 0.2, adj = 0, cex = 0.62)
  if (length(caveat)) {
    wrapped <- paste(strwrap(paste(caveat, collapse = " "), width = 150), collapse = "\n")
    mtext(paste0("Pooling note: ", wrapped), side = 1, line = 5.0, adj = 0, cex = 0.56)
  }
}

plot_file <- function(file, pdf_name) {
  x <- read_input(file)
  groups <- unique(x[c("analysis_lane", "outcome", "data_type")])
  pdf(file.path(plot_dir, pdf_name), width = 11.5, height = 8.5,
      onefile = TRUE, useDingbats = FALSE)
  for (i in seq_len(nrow(groups))) {
    g <- groups[i, , drop = FALSE]
    d <- x[x$analysis_lane == g$analysis_lane &
           x$outcome == g$outcome &
           x$data_type == g$data_type, , drop = FALSE]
    par(mar = c(8.2, 4.5, 5.0, 2.0))
    plot_one(d)
    png_name <- paste0(safe_name(g$outcome), "_", safe_name(g$analysis_lane), ".png")
    png(file.path(plot_dir, png_name), width = 3450, height = 2550, res = 300)
    par(mar = c(8.2, 4.5, 5.0, 2.0))
    plot_one(d)
    dev.off()
  }
  dev.off()
  message("Saved: ", file.path(plot_dir, pdf_name))
}

plot_file("major_outcomes.csv", "major_outcomes_forest.pdf")
plot_file("secondary_outcomes.csv", "secondary_outcomes_forest.pdf")
message("Finished. Each PDF contains one page per outcome; individual pages are also saved as PNG.")
