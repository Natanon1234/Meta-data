# =============================================================================
# Publication-ready forest figures - EUS-CDS versus ERCP
#
# This deliberately follows the simple base-R metafor workflow:
#   escalc() -> rma() -> forest() -> text() annotations
#
# Run from the repository root:
#   Rscript --vanilla simple_metafor/plot_outcomes.R
#
# Output:
#   simple_metafor/figures/Figure_1_Main_outcomes.pdf/.png/.tiff
#   simple_metafor/figures/Figure_2_Secondary_outcomes.pdf/.png/.tiff
# =============================================================================

options(stringsAsFactors = FALSE, scipen = 999, width = 140)

if (!requireNamespace("metafor", quietly = TRUE)) {
  stop('Install metafor first: install.packages("metafor")')
}
suppressPackageStartupMessages(library(metafor))

script_args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", script_args, value = TRUE)
script_path <- if (length(file_arg)) {
  sub("^--file=", "", file_arg[1])
} else {
  file.path("simple_metafor", "plot_outcomes.R")
}
script_dir <- dirname(normalizePath(script_path, winslash = "/", mustWork = TRUE))
major_file <- file.path(script_dir, "major_outcomes.csv")
secondary_file <- file.path(script_dir, "secondary_outcomes.csv")
figure_dir <- file.path(script_dir, "figures")
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

read_outcomes <- function(path) {
  if (!file.exists(path)) stop("Cannot find input: ", path)
  dat <- read.csv(path, stringsAsFactors = FALSE, na.strings = c("", "NA"),
                  check.names = FALSE)
  numeric_cols <- c(
    "events_eus", "total_eus", "events_ercp", "total_ercp",
    "mean_eus", "sd_eus", "n_eus", "mean_ercp", "sd_ercp", "n_ercp"
  )
  for (nm in numeric_cols) dat[[nm]] <- suppressWarnings(as.numeric(dat[[nm]]))
  required <- c("outcome", "study", "analysis_lane", "data_type", "direction",
                "definition", "pooling_caveat")
  missing <- setdiff(required, names(dat))
  if (length(missing)) stop("Missing CSV column(s): ", paste(missing, collapse = ", "))
  dat
}

fmtx <- function(x, digits = 2) {
  if (length(x) == 0L || is.na(x)) return("NA")
  formatC(x, format = "f", digits = digits)
}
fmtp2 <- function(x) {
  if (length(x) == 0L || is.na(x)) return("NA")
  format.pval(x, digits = 2, eps = 0.001)
}
safe_filename <- function(x) {
  x <- gsub("[^A-Za-z0-9]+", "_", x)
  gsub("^_+|_+$", "", x)
}

add_direction_labels <- function(direction, binary = TRUE, axis_limit = NULL) {
  left_label <- if (identical(direction, "higher_better")) "Favours ERCP" else "Favours EUS-CDS"
  right_label <- if (identical(direction, "higher_better")) "Favours EUS-CDS" else "Favours ERCP"

  if (binary) {
    # RR is displayed on a log scale: RR < 1 is left of the null; RR > 1 is right.
    mtext(left_label, side = 1, at = log(0.06), adj = 0, line = 2.35, cex = 0.62, font = 2)
    mtext(right_label, side = 1, at = log(15), adj = 1, line = 2.35, cex = 0.62, font = 2)
    mtext("Risk ratio (EUS-CDS vs ERCP)", side = 1, line = 4.25, cex = 0.70)
  } else {
    # For mean differences, negative values are left and positive values are right.
    a <- axis_limit
    mtext(left_label, side = 1, at = -0.90 * a, adj = 0, line = 2.35, cex = 0.62, font = 2)
    mtext(right_label, side = 1, at = 0.90 * a, adj = 1, line = 2.35, cex = 0.62, font = 2)
    mtext("Mean difference (EUS-CDS minus ERCP)", side = 1, line = 4.25, cex = 0.70)
  }
}

plot_binary_outcome <- function(d, panel_letter = "") {
  d <- d[order(d$study, d$year), , drop = FALSE]
  outcome <- unique(d$outcome)[1]
  definition <- unique(d$definition)[1]
  pooling_note <- unique(d$pooling_caveat)[1]
  direction <- unique(d$direction)[1]

  valid <- with(d,
    !is.na(events_eus) & !is.na(total_eus) &
    !is.na(events_ercp) & !is.na(total_ercp) &
    total_eus > 0 & total_ercp > 0 &
    events_eus >= 0 & events_ercp >= 0 &
    events_eus <= total_eus & events_ercp <= total_ercp
  )
  d <- d[valid, , drop = FALSE]
  if (!nrow(d)) {
    plot.new()
    title(main = paste(panel_letter, outcome, sep = " "))
    text(0.5, 0.5, "No usable event/denominator data")
    return(invisible(NULL))
  }

  non_eus <- d$total_eus - d$events_eus
  non_ercp <- d$total_ercp - d$events_ercp
  informative <- !((d$events_eus == 0 & d$events_ercp == 0) |
                   (non_eus == 0 & non_ercp == 0))
  d <- d[informative, , drop = FALSE]
  non_eus <- d$total_eus - d$events_eus
  non_ercp <- d$total_ercp - d$events_ercp
  if (!nrow(d)) {
    plot.new()
    title(main = paste(panel_letter, outcome, sep = " "))
    text(0.5, 0.5, "All studies had non-informative event tables")
    return(invisible(NULL))
  }

  # Copy of the supplied BCG-style analysis, with EUS-CDS as experimental arm.
  dat <- d
  dat$slab <- as.character(dat$study)
  dat <- escalc(
    measure = "RR",
    ai = events_eus, bi = total_eus - events_eus,
    ci = events_ercp, di = total_ercp - events_ercp,
    data = dat, add = 0.5, to = "only0", slab = slab
  )
  res <- rma(yi, vi, data = dat, method = "REML", test = "knha")

  forest(
    res, atransf = exp,
    at = log(c(0.05, 0.1, 0.25, 0.5, 1, 2, 4, 10, 20)),
    alim = log(c(0.05, 20)),
    xlim = c(-16, 6),
    ylim = c(-4.4, res$k + 3.4),
    ilab = cbind(d$events_eus, non_eus, d$events_ercp, non_ercp),
    ilab.xpos = c(-9.5, -8, -6, -4.5),
    ilab.lab = c("Events", "No events", "Events", "No events"),
    cex = 0.70, header = "Author(s) and Year",
    shade = TRUE, mlab = "", refline = 0,
    xlab = "", main = ""
  )

  # Treatment headings and study-level 2 x 2 data columns.
  text(c(-8.75, -5.25), res$k + 2.65,
       c("EUS-CDS", "ERCP"), cex = 0.72, font = 2)

  # Outcome title and concise definition.
  title(main = paste(panel_letter, outcome), line = 1.0,
        cex.main = 0.84, font.main = 2)
  mtext(definition, side = 3, line = 0.05, adj = 0, cex = 0.57)

  add_direction_labels(direction, binary = TRUE)

  # Heterogeneity annotation, matching the supplied example.
  q_line <- bquote(
    paste(
      "RE Model (Q = ", .(fmtx(res$QE, 2)),
      ", df = ", .(res$k - res$p), ", ",
      .(fmtp2(res$QEp)), "; ",
      I^2, " = ", .(fmtx(res$I2, 1)), "%, ",
      tau^2, " = ", .(fmtx(res$tau2, 2)), ")"
    )
  )
  text(-15.8, -2.75, q_line, pos = 4, cex = 0.60)

  # Explicit pooling caveat below the model annotation.
  caveat <- paste(strwrap(paste("Pooling note:", pooling_note), width = 105),
                  collapse = "\n")
  mtext(caveat, side = 1, line = 7.75, adj = 0, cex = 0.43)
  invisible(res)
}

plot_continuous_outcome <- function(d, panel_letter = "") {
  d <- d[order(d$study, d$year), , drop = FALSE]
  outcome <- unique(d$outcome)[1]
  definition <- unique(d$definition)[1]
  pooling_note <- unique(d$pooling_caveat)[1]
  direction <- unique(d$direction)[1]

  valid <- with(d,
    !is.na(mean_eus) & !is.na(sd_eus) & !is.na(n_eus) &
    !is.na(mean_ercp) & !is.na(sd_ercp) & !is.na(n_ercp) &
    sd_eus >= 0 & sd_ercp >= 0 & n_eus > 1 & n_ercp > 1
  )
  d <- d[valid, , drop = FALSE]
  if (!nrow(d)) {
    plot.new()
    title(main = paste(panel_letter, outcome, sep = " "))
    text(0.5, 0.5, "No usable mean/SD/n data")
    return(invisible(NULL))
  }

  dat <- d
  dat$slab <- as.character(dat$study)
  dat <- escalc(
    measure = "MD",
    m1i = mean_eus, sd1i = sd_eus, n1i = n_eus,
    m2i = mean_ercp, sd2i = sd_ercp, n2i = n_ercp,
    data = dat, slab = slab
  )
  res <- rma(yi, vi, data = dat, method = "REML", test = "knha")

  axis_limit <- max(abs(c(dat$yi, dat$yi - 1.96 * sqrt(dat$vi),
                          dat$yi + 1.96 * sqrt(dat$vi),
                          res$ci.lb, res$ci.ub, 0)), na.rm = TRUE)
  axis_limit <- max(axis_limit * 1.20, 1)
  xlim <- c(-7.0 * axis_limit, 2.2 * axis_limit)

  forest(
    res,
    alim = c(-1.6 * axis_limit, 1.6 * axis_limit),
    at = pretty(c(-1.6 * axis_limit, 1.6 * axis_limit), n = 5),
    xlim = xlim, ylim = c(-4.4, res$k + 3.4),
    ilab = cbind(d$mean_eus, d$sd_eus, d$n_eus,
                 d$mean_ercp, d$sd_ercp, d$n_ercp),
    ilab.xpos = axis_limit * c(-5.7, -5.0, -4.3, -3.0, -2.3, -1.6),
    cex = 0.70, header = "Author(s) and Year",
    shade = TRUE, mlab = "", refline = 0,
    xlab = "", main = ""
  )

  text(axis_limit * c(-5.0, -2.3), res$k + 2.65,
       c("EUS-CDS", "ERCP"), cex = 0.72, font = 2)
  text(axis_limit * c(-5.7, -5.0, -4.3, -3.0, -2.3, -1.6),
       res$k + 1.75, c("Mean", "SD", "n", "Mean", "SD", "n"),
       cex = 0.61, font = 2)
  title(main = paste(panel_letter, outcome), line = 1.0,
        cex.main = 0.84, font.main = 2)
  mtext(definition, side = 3, line = 0.05, adj = 0, cex = 0.57)
  add_direction_labels(direction, binary = FALSE, axis_limit = 1.6 * axis_limit)

  q_line <- bquote(
    paste(
      "RE Model (Q = ", .(fmtx(res$QE, 2)),
      ", df = ", .(res$k - res$p), ", ",
      .(fmtp2(res$QEp)), "; ",
      I^2, " = ", .(fmtx(res$I2, 1)), "%, ",
      tau^2, " = ", .(fmtx(res$tau2, 2)), ")"
    )
  )
  text(xlim[1] + 0.04 * diff(xlim), -2.75, q_line, pos = 4, cex = 0.60)
  caveat <- paste(strwrap(paste("Pooling note:", pooling_note), width = 105),
                  collapse = "\n")
  mtext(caveat, side = 1, line = 7.75, adj = 0, cex = 0.43)
  invisible(res)
}

plot_outcome_panel <- function(d, letter) {
  stopifnot(length(unique(d$outcome)) == 1L)
  stopifnot(length(unique(d$analysis_lane)) == 1L)
  stopifnot(length(unique(d$data_type)) == 1L)
  if (d$data_type[1] == "binary") {
    plot_binary_outcome(d, letter)
  } else if (d$data_type[1] == "continuous") {
    plot_continuous_outcome(d, letter)
  } else {
    plot.new()
    title(main = paste(letter, unique(d$outcome)))
    text(0.5, 0.5, "This endpoint is not a binary or continuous comparison")
  }
}

make_composite <- function(dat, filename, figure_title, nrow_panels, ncol_panels,
                           width, height, png_dpi = 450, tiff_dpi = 300) {
  keys <- unique(dat[c("analysis_lane", "outcome", "data_type")])
  main_order <- c(
    "CR-POPF (ISGPS/ISGPF grade B/C)",
    "Major morbidity (Clavien-Dindo grade III or higher)",
    "All-cause postoperative mortality (all reported follow-up)",
    "POPF (all reported grades; broad sensitivity)"
  )
  if (all(main_order %in% keys$outcome)) {
    keys <- keys[match(main_order, keys$outcome), , drop = FALSE]
  } else {
    keys <- keys[order(match(keys$analysis_lane,
                              unique(dat$analysis_lane)), keys$outcome), , drop = FALSE]
  }
  n <- nrow(keys)
  pdf(file.path(figure_dir, paste0(filename, ".pdf")),
      width = width, height = height, onefile = TRUE, useDingbats = FALSE)
  par(mfrow = c(nrow_panels, ncol_panels),
      mar = c(11.5, 2.8, 4.0, 0.7),
      oma = c(0.4, 0.3, 2.7, 0.3),
      xpd = NA, cex = 0.75)
  for (i in seq_len(n)) {
    key <- keys[i, , drop = FALSE]
    d <- dat[dat$analysis_lane == key$analysis_lane &
             dat$outcome == key$outcome &
             dat$data_type == key$data_type, , drop = FALSE]
    plot_outcome_panel(d, paste0(LETTERS[(i - 1) %% 26 + 1], "."))
  }
  if (n < nrow_panels * ncol_panels) {
    for (i in seq_len(nrow_panels * ncol_panels - n)) plot.new()
  }
  mtext(figure_title, side = 3, outer = TRUE, line = 1.0,
        cex = 1.20, font = 2)
  dev.off()

  png(file.path(figure_dir, paste0(filename, ".png")),
      width = width, height = height, units = "in", res = png_dpi,
      type = "cairo", bg = "white")
  par(mfrow = c(nrow_panels, ncol_panels),
      mar = c(11.5, 2.8, 4.0, 0.7),
      oma = c(0.4, 0.3, 2.7, 0.3),
      xpd = NA, cex = 0.75)
  for (i in seq_len(n)) {
    key <- keys[i, , drop = FALSE]
    d <- dat[dat$analysis_lane == key$analysis_lane &
             dat$outcome == key$outcome &
             dat$data_type == key$data_type, , drop = FALSE]
    plot_outcome_panel(d, paste0(LETTERS[(i - 1) %% 26 + 1], "."))
  }
  if (n < nrow_panels * ncol_panels) {
    for (i in seq_len(nrow_panels * ncol_panels - n)) plot.new()
  }
  mtext(figure_title, side = 3, outer = TRUE, line = 1.0,
        cex = 1.20, font = 2)
  dev.off()

  tiff(file.path(figure_dir, paste0(filename, ".tiff")),
       width = width, height = height, units = "in", res = tiff_dpi,
       compression = "lzw", type = "cairo", bg = "white")
  par(mfrow = c(nrow_panels, ncol_panels),
      mar = c(11.5, 2.8, 4.0, 0.7),
      oma = c(0.4, 0.3, 2.7, 0.3),
      xpd = NA, cex = 0.75)
  for (i in seq_len(n)) {
    key <- keys[i, , drop = FALSE]
    d <- dat[dat$analysis_lane == key$analysis_lane &
             dat$outcome == key$outcome &
             dat$data_type == key$data_type, , drop = FALSE]
    plot_outcome_panel(d, paste0(LETTERS[(i - 1) %% 26 + 1], "."))
  }
  if (n < nrow_panels * ncol_panels) {
    for (i in seq_len(nrow_panels * ncol_panels - n)) plot.new()
  }
  mtext(figure_title, side = 3, outer = TRUE, line = 1.0,
        cex = 1.20, font = 2)
  dev.off()

  message("Created ", filename, " with ", n, " outcome panels.")
}

major <- read_outcomes(major_file)
secondary <- read_outcomes(secondary_file)

# One row per study per outcome is required before any pooling.
check_duplicates <- function(dat, label) {
  dup <- duplicated(dat[c("outcome", "study")])
  if (any(dup)) {
    stop(label, " has repeated study contributions: ",
         paste(unique(dat$outcome[dup]), collapse = "; "))
  }
}
check_duplicates(major, "major_outcomes.csv")
check_duplicates(secondary, "secondary_outcomes.csv")

# Main figure: the three primary endpoints plus the clearly marked broad POPF
# sensitivity. Mortality appears only once: all reported postoperative deaths.
make_composite(
  major, "Figure_1_Main_outcomes",
  "Figure 1. Main postoperative outcomes: EUS-CDS versus ERCP",
  nrow_panels = 2, ncol_panels = 2, width = 15.5, height = 17,
  png_dpi = 450, tiff_dpi = 450
)

# Secondary figure: two columns, eight rows; one panel per harmonised endpoint.
# The tall vector PDF is the preferred publication/supplement file.
make_composite(
  secondary, "Figure_2_Secondary_outcomes",
  "Figure 2. Secondary surgical and perioperative outcomes: EUS-CDS versus ERCP",
  nrow_panels = 8, ncol_panels = 2, width = 15.5, height = 48,
  png_dpi = 300, tiff_dpi = 300
)

# Record reproducibility details beside the figures.
writeLines(c(
  paste("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
  paste("metafor:", as.character(packageVersion("metafor"))),
  paste("Major outcome panels:", length(unique(major$outcome))),
  paste("Secondary outcome panels:", length(unique(secondary$outcome))),
  "Effect measures: risk ratios for binary outcomes; mean differences for continuous outcomes.",
  "Model: random-effects REML with Hartung-Knapp adjustment.",
  "Direction labels are displayed below each effect axis.",
  "Full endpoint definitions and pooling caveats are stored in the two input CSV files."
), con = file.path(figure_dir, "figure_run_notes.txt"))

message("All composite figures were created successfully.")
