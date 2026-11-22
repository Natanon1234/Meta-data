# =============================================================================
# Minimal forest plots for the EUS-CDS versus ERCP systematic review
# Inputs: major_outcomes.csv and secondary_outcomes.csv in this folder.
# Run from this folder with: Rscript --vanilla plot_outcomes.R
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
major_file <- file.path(work_dir, "major_outcomes.csv")
secondary_file <- file.path(work_dir, "secondary_outcomes.csv")
plot_dir <- file.path(work_dir, "figures")
dir.create(plot_dir, showWarnings = FALSE, recursive = TRUE)

read_input <- function(path) {
  if (!file.exists(path)) stop("Cannot find input file: ", path)
  x <- read.csv(path, stringsAsFactors = FALSE, na.strings = c("", "NA"), check.names = FALSE)
  numeric_cols <- c("events_eus", "total_eus", "events_ercp", "total_ercp",
                    "mean_eus", "sd_eus", "n_eus", "mean_ercp", "sd_ercp", "n_ercp")
  for (nm in numeric_cols) x[[nm]] <- suppressWarnings(as.numeric(x[[nm]]))
  x
}

fmt_num <- function(x, digits = 2) {
  ifelse(is.na(x), "NA", formatC(x, digits = digits, format = "f"))
}

plot_one <- function(d, file_label) {
  d <- d[order(d$study, d$year), , drop = FALSE]
  outcome <- unique(d$outcome)[1]
  lane <- unique(d$analysis_lane)[1]
  definition <- unique(d$definition)[1]
  type <- unique(d$data_type)[1]
  study_labels <- paste(d$study, d$year, sep = ", ")

  if (type == "binary") {
    valid <- with(d,
      !is.na(events_eus) & !is.na(total_eus) &
      !is.na(events_ercp) & !is.na(total_ercp) &
      total_eus > 0 & total_ercp > 0 &
      events_eus >= 0 & events_ercp >= 0 &
      events_eus <= total_eus & events_ercp <= total_ercp
    )
    d <- d[valid, , drop = FALSE]
    if (!nrow(d)) return(invisible(NULL))

    # Exclude non-informative double-zero and double-all-event comparisons.
    non_events_eus <- d$total_eus - d$events_eus
    non_events_ercp <- d$total_ercp - d$events_ercp
    informative <- !((d$events_eus == 0 & d$events_ercp == 0) |
                     (non_events_eus == 0 & non_events_ercp == 0))
    d <- d[informative, , drop = FALSE]
    if (!nrow(d)) return(invisible(NULL))

    es <- escalc(
      measure = "RR",
      ai = d$events_eus, bi = d$total_eus - d$events_eus,
      ci = d$events_ercp, di = d$total_ercp - d$events_ercp,
      add = 0.5, to = "only0",
      slab = study_labels[informative][seq_len(nrow(d))]
    )
    # Rebuild labels after the exclusions above to keep rows aligned.
    es$slab <- paste(d$study, d$year, sep = ", ")
    k <- nrow(es)
    res <- if (k >= 2) rma(yi, vi, data = es, method = "REML", test = "knha") else NULL

    plot_title <- paste0(outcome, "\n", lane, " | k = ", k)
    if (!is.null(res)) {
      forest(
        res, slab = es$slab, atransf = exp,
        at = log(c(0.1, 0.25, 0.5, 1, 2, 4, 10)),
        alim = log(c(0.1, 10)), xlim = c(-9.5, 4.5),
        ilab = cbind(d$events_eus, non_events_eus[informative][seq_len(nrow(d))],
                     d$events_ercp, non_events_ercp[informative][seq_len(nrow(d))]),
        ilab.xpos = c(-7.4, -6.1, -4.3, -3.0),
        refline = 0, header = FALSE, xlab = "Risk ratio (EUS-CDS vs ERCP)",
        main = plot_title, cex = 0.85, mlab = ""
      )
      text(c(-6.75, -3.65), k + 2.0, c("EUS-CDS", "ERCP"), font = 2, cex = 0.8)
      text(c(-7.4, -6.1, -4.3, -3.0), k + 1.2,
           c("Event", "No event", "Event", "No event"), font = 2, cex = 0.72)
      q_text <- paste0(
        "REML random-effects model (Q = ", fmt_num(res$QE),
        ", df = ", res$k - res$p,
        ", p = ", format.pval(res$QEp, digits = 2, eps = 0.001),
        "; I-squared = ", fmt_num(res$I2, 1), "%; tau-squared = ",
        fmt_num(res$tau2), ")."
      )
      text(-9.3, -1.1, q_text, pos = 4, cex = 0.68)
    } else {
      forest(
        es$yi, vi = es$vi, slab = es$slab, atransf = exp,
        at = log(c(0.1, 0.25, 0.5, 1, 2, 4, 10)),
        alim = log(c(0.1, 10)), xlim = c(-8.5, 4.5),
        refline = 0, xlab = "Risk ratio (EUS-CDS vs ERCP)",
        main = paste0(plot_title, "\nSingle-study estimate; no pooled model"),
        cex = 0.85
      )
    }
    direction <- unique(d$direction)[1]
    left_lab <- if (direction == "higher_better") "Favours ERCP" else "Favours EUS-CDS"
    right_lab <- if (direction == "higher_better") "Favours EUS-CDS" else "Favours ERCP"
    mtext(paste0(left_lab, "  |  RR = 1  |  ", right_lab), side = 1, line = 2.6, cex = 0.72)
  } else if (type == "continuous") {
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
    plot_title <- paste0(outcome, "\n", lane, " | k = ", k)
    if (!is.null(res)) {
      forest(res, slab = es$slab, refline = 0, xlab = "Mean difference (EUS-CDS minus ERCP)",
             main = plot_title, cex = 0.85, mlab = "")
      q_text <- paste0(
        "REML random-effects model (Q = ", fmt_num(res$QE),
        ", df = ", res$k - res$p,
        ", p = ", format.pval(res$QEp, digits = 2, eps = 0.001),
        "; I-squared = ", fmt_num(res$I2, 1), "%; tau-squared = ",
        fmt_num(res$tau2), ")."
      )
      mtext(q_text, side = 1, line = 3.2, adj = 0, cex = 0.68)
    } else {
      forest(es$yi, vi = es$vi, slab = es$slab, refline = 0,
             xlab = "Mean difference (EUS-CDS minus ERCP)",
             main = paste0(plot_title, "\nSingle-study estimate; no pooled model"),
             cex = 0.85)
    }
    direction <- unique(d$direction)[1]
    left_lab <- if (direction == "higher_better") "Favours ERCP" else "Favours EUS-CDS"
    right_lab <- if (direction == "higher_better") "Favours EUS-CDS" else "Favours ERCP"
    mtext(paste0(left_lab, "  |  MD = 0  |  ", right_lab), side = 1, line = 2.1, cex = 0.72)
  } else {
    stop("Unknown data_type in outcome: ", type)
  }

  mtext(paste0("Definition: ", definition), side = 3, line = 0.2, adj = 0, cex = 0.64, outer = FALSE)
  if (any(grepl("assum|derived|converted|not stated|not confirmed|mixed", d$notes, ignore.case = TRUE))) {
    caution <- paste(unique(d$notes[nzchar(d$notes)]), collapse = " | ")
    mtext(paste0("Data notes: ", substr(caution, 1, 500)), side = 1, line = 4.1, adj = 0, cex = 0.58)
  }
}

plot_file <- function(path, output_name, section_title) {
  x <- read_input(path)
  groups <- unique(x[c("analysis_lane", "outcome", "data_type", "study_design")])
  pdf_path <- file.path(plot_dir, output_name)
  pdf(pdf_path, width = 11.5, height = 8.2, onefile = TRUE, useDingbats = FALSE)
  on.exit(dev.off(), add = TRUE)
  for (i in seq_len(nrow(groups))) {
    g <- groups[i, , drop = FALSE]
    d <- x[x$analysis_lane == g$analysis_lane &
             x$outcome == g$outcome &
             x$data_type == g$data_type &
             x$study_design == g$study_design, , drop = FALSE]
    par(mar = c(5.5, 4, 4.2, 2), oma = c(0, 0, 0, 0))
    plot_one(d, section_title)
  }
  message("Saved: ", pdf_path)
}

plot_file(major_file, "major_outcomes_forest.pdf", "Major outcomes")
plot_file(secondary_file, "secondary_outcomes_forest.pdf", "Secondary outcomes")
message("Finished. Each PDF contains one page per outcome/analysis lane.")
