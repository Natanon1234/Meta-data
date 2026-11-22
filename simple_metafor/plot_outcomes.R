# =============================================================================
# Publication forest plots - written in the same structure as the supplied BCG
# example: escalc() -> rma() -> forest() -> text() annotations.
#
# Run from the repository root:
#   Rscript --vanilla simple_metafor/plot_outcomes.R
#
# Exactly two combined figures are written:
#   Figure_1_Main_outcomes.pdf / .png / .tiff
#   Figure_2_Secondary_outcomes.pdf / .png / .tiff
# =============================================================================

options(stringsAsFactors = FALSE, scipen = 999, width = 140)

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
fmtp2 = function(x) {
  if (length(x) == 0L || is.na(x)) return("NA")
  format.pval(x, digits = 2, eps = 0.001)
}

study_slab = function(dat) {
  author = sub("[[:space:]]+20[0-9]{2}.*$", "", dat$study)
  paste(author, dat$year, sep = ", ")
}

direction_labels = function(direction, at_left, at_right, line = 2.1) {
  left_label = if (identical(direction, "higher_better")) "Favours ERCP" else "Favours EUS-CDS"
  right_label = if (identical(direction, "higher_better")) "Favours EUS-CDS" else "Favours ERCP"
  mtext(left_label, side = 1, at = at_left, line = line, cex = 0.68, font = 2)
  mtext(right_label, side = 1, at = at_right, line = line, cex = 0.68, font = 2)
}

panel_title_and_note = function(letter, outcome, definition, pooling_caveat) {
  mtext(paste(letter, outcome), side = 3, line = 3.25, adj = 0,
        cex = 0.88, font = 2)
  mtext(definition, side = 3, line = 2.35, adj = 0, cex = 0.62)
  note = paste(strwrap(paste("Pooling note:", pooling_caveat), width = 125),
               collapse = "\n")
  mtext(note, side = 1, line = 5.3, adj = 0, cex = 0.54)
}

# -----------------------------------------------------------------------------
# Binary outcomes: same escalc() -> rma() -> forest() -> text() structure as
# the supplied BCG example, with EUS-CDS and ERCP replacing vaccinated/control.
# -----------------------------------------------------------------------------
plot_binary_outcome = function(d, panel_letter = "") {
  d = d[order(d$study, d$year), , drop = FALSE]
  outcome = unique(d$outcome)[1]
  definition = unique(d$definition)[1]
  pooling_caveat = unique(d$pooling_caveat)[1]
  direction = unique(d$direction)[1]

  valid = with(d,
    !is.na(events_eus) & !is.na(total_eus) &
    !is.na(events_ercp) & !is.na(total_ercp) &
    total_eus > 0 & total_ercp > 0 &
    events_eus >= 0 & events_ercp >= 0 &
    events_eus <= total_eus & events_ercp <= total_ercp
  )
  d = d[valid, , drop = FALSE]
  if (!nrow(d)) stop("No valid binary data for outcome: ", outcome)

  # Exclude non-informative double-zero and double-all-event rows.
  no_eus = d$total_eus - d$events_eus
  no_ercp = d$total_ercp - d$events_ercp
  informative = !((d$events_eus == 0 & d$events_ercp == 0) |
                  (no_eus == 0 & no_ercp == 0))
  d = d[informative, , drop = FALSE]
  no_eus = d$total_eus - d$events_eus
  no_ercp = d$total_ercp - d$events_ercp
  if (!nrow(d)) stop("No informative binary comparisons for outcome: ", outcome)

  # Calculate log risk ratios and sampling variances.
  d$slab = study_slab(d)
  dat = escalc(
    measure = "RR",
    ai = events_eus, bi = total_eus - events_eus,
    ci = events_ercp, di = total_ercp - events_ercp,
    data = d, slab = slab, add = 0.5, to = "only0"
  )

  # Fit random-effects model.
  res = rma(yi, vi, data = dat)

  # Forest plot with extra annotations (the supplied example's structure).
  forest(
    res, atransf = exp, at = log(c(0.05, 0.25, 1, 4)),
    xlim = c(-16, 6), ylim = c(-3.5, res$k + 3.5),
    ilab = cbind(d$events_eus, no_eus, d$events_ercp, no_ercp),
    ilab.lab = c("Events", "No events", "Events", "No events"),
    ilab.xpos = c(-9.5, -8, -6, -4.5),
    cex = 0.75, header = "Author(s) and Year",
    mlab = "", shade = TRUE, xlab = ""
  )

  # Treatment group headings, exactly analogous to the BCG example.
  text(c(-8.75, -5.25), res$k + 2.8,
       c("EUS-CDS", "ERCP"), cex = 0.75, font = 2)

  # Q-value, degrees of freedom, p-value, I-squared and tau-squared.
  q_line = bquote(paste(
    "RE Model (Q = ", .(fmtx(res$QE, digits = 2)),
    ", df = ", .(res$k - res$p), ", ",
    .(fmtp2(res$QEp)), "; ",
    I^2, " = ", .(fmtx(res$I2, digits = 1)), "%, ",
    tau^2, " = ", .(fmtx(res$tau2, digits = 2)), ")"
  ))
  text(-16, -1, pos = 4, cex = 0.68, q_line)

  # Direction labels sit directly below the RR scale.
  direction_labels(direction, at_left = log(0.16), at_right = log(3.0), line = 2.1)

  panel_title_and_note(panel_letter, outcome, definition, pooling_caveat)
  invisible(res)
}

# -----------------------------------------------------------------------------
# Continuous outcomes: same forest()/text() layout, but with MD and mean/SD/n.
# -----------------------------------------------------------------------------
plot_continuous_outcome = function(d, panel_letter = "") {
  d = d[order(d$study, d$year), , drop = FALSE]
  outcome = unique(d$outcome)[1]
  definition = unique(d$definition)[1]
  pooling_caveat = unique(d$pooling_caveat)[1]
  direction = unique(d$direction)[1]

  valid = with(d,
    !is.na(mean_eus) & !is.na(sd_eus) & !is.na(n_eus) &
    !is.na(mean_ercp) & !is.na(sd_ercp) & !is.na(n_ercp) &
    sd_eus >= 0 & sd_ercp >= 0 & n_eus > 1 & n_ercp > 1
  )
  d = d[valid, , drop = FALSE]
  if (!nrow(d)) stop("No valid continuous data for outcome: ", outcome)

  d$slab = study_slab(d)
  dat = escalc(
    measure = "MD",
    m1i = mean_eus, sd1i = sd_eus, n1i = n_eus,
    m2i = mean_ercp, sd2i = sd_ercp, n2i = n_ercp,
    data = d, slab = slab
  )
  res = rma(yi, vi, data = dat)

  # Dynamic effect axis leaves the same left-hand data-table structure.
  effect_range = range(c(dat$yi - 1.96 * sqrt(dat$vi),
                         dat$yi + 1.96 * sqrt(dat$vi),
                         res$ci.lb, res$ci.ub, 0), finite = TRUE)
  effect_span = diff(effect_range)
  if (!is.finite(effect_span) || effect_span <= 0) effect_span = 1
  alim = effect_range + c(-0.08, 0.08) * effect_span
  ilab_xpos = min(alim) - effect_span * c(5.7, 5.0, 4.3, 3.0, 2.3, 1.6)
  xlim = c(min(ilab_xpos) - 1.8 * effect_span, max(alim) + 0.25 * effect_span)

  forest(
    res, at = pretty(alim, n = 4), alim = alim, xlim = xlim,
    ylim = c(-3.5, res$k + 3.5),
    ilab = cbind(d$mean_eus, d$sd_eus, d$n_eus,
                 d$mean_ercp, d$sd_ercp, d$n_ercp),
    ilab.lab = c("Mean", "SD", "n", "Mean", "SD", "n"),
    ilab.xpos = ilab_xpos,
    cex = 0.75, header = "Author(s) and Year",
    mlab = "", shade = TRUE, xlab = ""
  )

  text(c(mean(ilab_xpos[1:3]), mean(ilab_xpos[4:6])),
       res$k + 2.8, c("EUS-CDS", "ERCP"), cex = 0.75, font = 2)

  q_line = bquote(paste(
    "RE Model (Q = ", .(fmtx(res$QE, digits = 2)),
    ", df = ", .(res$k - res$p), ", ",
    .(fmtp2(res$QEp)), "; ",
    I^2, " = ", .(fmtx(res$I2, digits = 1)), "%, ",
    tau^2, " = ", .(fmtx(res$tau2, digits = 2)), ")"
  ))
  text(xlim[1], -1, pos = 4, cex = 0.68, q_line)

  left_label = if (identical(direction, "higher_better")) "Favours ERCP" else "Favours EUS-CDS"
  right_label = if (identical(direction, "higher_better")) "Favours EUS-CDS" else "Favours ERCP"
  direction_labels(
    direction,
    at_left = alim[1] + 0.14 * diff(alim),
    at_right = alim[2] - 0.14 * diff(alim),
    line = 2.1
  )
  mtext("Mean difference (EUS-CDS minus ERCP)", side = 1, line = 4.0, cex = 0.68)

  panel_title_and_note(panel_letter, outcome, definition, pooling_caveat)
  invisible(res)
}

plot_outcome_panel = function(d, letter) {
  stopifnot(length(unique(d$outcome)) == 1L)
  stopifnot(length(unique(d$analysis_lane)) == 1L)
  stopifnot(length(unique(d$data_type)) == 1L)
  if (d$data_type[1] == "binary") {
    plot_binary_outcome(d, letter)
  } else if (d$data_type[1] == "continuous") {
    plot_continuous_outcome(d, letter)
  } else {
    stop("Unsupported data type for outcome: ", unique(d$outcome)[1])
  }
}

# One combined page per outcome file, with the same forest panel structure
# repeated for each outcome.
make_composite = function(dat, outcomes, filename, figure_title, nrow_panels, ncol_panels,
                          width, height, png_dpi = 450, tiff_dpi = 450) {
  keys = unique(dat[c("analysis_lane", "outcome", "data_type")])
  keys = keys[match(outcomes, keys$outcome), , drop = FALSE]
  if (anyNA(keys$outcome)) {
    missing_outcomes = outcomes[is.na(keys$outcome)]
    stop("Requested outcome(s) absent from input: ", paste(missing_outcomes, collapse = "; "))
  }
  n = nrow(keys)
  if (n > nrow_panels * ncol_panels) {
    stop("Figure layout has fewer panels than selected outcomes: ", filename)
  }

  draw_once = function() {
    par(
      mfrow = c(nrow_panels, ncol_panels),
      mar = c(9.2, 2.6, 5.4, 1.2),
      oma = c(0.6, 0.5, 3.0, 0.5),
      xpd = NA, cex = 0.75
    )
    for (i in seq_len(n)) {
      key = keys[i, , drop = FALSE]
      d = dat[dat$analysis_lane == key$analysis_lane &
              dat$outcome == key$outcome &
              dat$data_type == key$data_type, , drop = FALSE]
      plot_outcome_panel(d, paste0(LETTERS[i], "."))
    }
    if (n < nrow_panels * ncol_panels) {
      for (i in seq_len(nrow_panels * ncol_panels - n)) plot.new()
    }
    mtext(figure_title, side = 3, outer = TRUE, line = 1.0,
          cex = 1.15, font = 2)
  }

  pdf(file.path(figure_dir, paste0(filename, ".pdf")),
      width = width, height = height, onefile = FALSE, useDingbats = FALSE)
  draw_once()
  dev.off()

  png(file.path(figure_dir, paste0(filename, ".png")),
      width = width, height = height, units = "in", res = png_dpi,
      type = "cairo", bg = "white")
  draw_once()
  dev.off()

  tiff(file.path(figure_dir, paste0(filename, ".tiff")),
       width = width, height = height, units = "in", res = tiff_dpi,
       compression = "lzw", type = "cairo", bg = "white")
  draw_once()
  dev.off()

  message("Created ", filename, " with ", n, " selected outcome panels.")
}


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

# Main Figure 1: only the three prespecified primary clinical conclusions.
main_outcomes = c(
  "CR-POPF (ISGPS/ISGPF grade B/C)",
  "Major morbidity (Clavien-Dindo grade III or higher)",
  "All-cause postoperative mortality (all reported follow-up)"
)
# Main Figure 1: only the three prespecified primary clinical conclusions.
main_outcomes = c(
  "CR-POPF (ISGPS/ISGPF grade B/C)",
  "Major morbidity (Clavien-Dindo grade III or higher)",
  "All-cause postoperative mortality (all reported follow-up)"
)
make_composite(
  major, main_outcomes, "Figure_1_Main_outcomes",
  "Figure 1. Main outcomes: EUS-CDS versus ERCP",
  nrow_panels = 2, ncol_panels = 2,
  width = 16, height = 15,
  png_dpi = 450, tiff_dpi = 450
)

# Main Figure 2: key postoperative secondary conclusions only.
key_secondary_outcomes = c(
  "Any postoperative complication (all grades; mixed follow-up)",
  "Biliary leak / fistula (mixed grading)",
  "Delayed gastric emptying (mixed grading)",
  "Postoperative bleeding / PPH (mixed definition)",
  "Reoperation / revision surgery",
  "R0 resection"
)
make_composite(
  secondary, key_secondary_outcomes, "Figure_2_Key_secondary_outcomes",
  "Figure 2. Key secondary outcomes: EUS-CDS versus ERCP",
  nrow_panels = 3, ncol_panels = 2,
  width = 16, height = 22,
  png_dpi = 400, tiff_dpi = 400
)

# Supplementary Figure S1: remaining secondary/exploratory endpoints plus
# broad all-grade POPF sensitivity, all retained rather than discarded.
supplementary_dat = rbind(
  major[major$outcome == "POPF (all reported grades; broad sensitivity)", , drop = FALSE],
  secondary[!secondary$outcome %in% key_secondary_outcomes, , drop = FALSE]
)
supplementary_outcomes = c(
  "POPF (all reported grades; broad sensitivity)",
  "Chyle leak / chylous ascites (mixed grading)",
  "Intra-abdominal infection / abscess / collection",
  "Operative time (minutes)",
  "Intraoperative blood loss (mL)",
  "Hospital length of stay (days; mixed reporting)",
  "Stent obstruction before surgery",
  "Stent migration before surgery",
  "Preoperative cholangitis / biliary infection",
  "Post-drainage pancreatitis",
  "Time from drainage to surgery (no neoadjuvant therapy)"
)
make_composite(
  supplementary_dat, supplementary_outcomes, "Figure_S1_Supplementary_outcomes",
  "Supplementary Figure S1. Additional secondary and exploratory outcomes",
  nrow_panels = 6, ncol_panels = 2,
  width = 16, height = 36,
  png_dpi = 300, tiff_dpi = 300
)

writeLines(c(
  paste("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
  paste("R:", getRversion()),
  paste("metafor:", as.character(packageVersion("metafor"))),
  paste("Main panels:", length(unique(major$outcome))),
  paste("Key secondary panels:", length(key_secondary_outcomes)),
  paste("Supplementary panels:", length(supplementary_outcomes)),
  "Binary outcomes: escalc(measure='RR') and rma(yi, vi, data=dat).",
  "Continuous outcomes: escalc(measure='MD') and rma(yi, vi, data=dat).",
  "Each panel uses the supplied example's forest(), treatment headers, ilab columns and Q/df/p/I2/tau2 annotation structure.",
  "All estimates are EUS-CDS relative to ERCP.",
  "Main figures contain only the prespecified primary and key secondary outcome panels.",
  "All remaining secondary/exploratory outcomes are reported in Supplementary Figure S1.",
  "Main figures contain only the prespecified primary and key secondary outcome panels.",
  "All remaining secondary/exploratory outcomes are reported in Supplementary Figure S1.",
  "Direction labels and the endpoint-specific pooling caveat are printed below each panel."
), con = file.path(figure_dir, "figure_run_notes.txt"))

message("Both combined publication figures were created successfully.")
