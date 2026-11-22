# Exploratory outcome forests + two abstract summary figures.
# Run from the repository root:
#   Rscript --vanilla newdata_analysis/plot_all_outcomes.R

suppressPackageStartupMessages({
  library(metafor)
  library(estmeansd)
})

dir.create("newdata_analysis/figures/exploratory", recursive = TRUE, showWarnings = FALSE)
dir.create("newdata_analysis/figures/summary", recursive = TRUE, showWarnings = FALSE)

dat <- read.csv("newdata.csv", stringsAsFactors = FALSE, check.names = FALSE,
                na.strings = c("", "NA"))
needed <- c("ES_number", "Study", "Outcome", "Type", "Exp_value", "Exp_disp",
            "Exp_n", "Ctrl_value", "Ctrl_disp", "Ctrl_n", "note")
stopifnot(all(needed %in% names(dat)))
dat$ES_number <- as.integer(dat$ES_number)
for (nm in c("Exp_value", "Exp_n", "Ctrl_value", "Ctrl_n"))
  dat[[nm]] <- as.numeric(dat[[nm]])

# One palette colour per outcome; repeated consistently in every figure.
outcome_cols <- c(
  "#24527A", "#24766F", "#A65B35", "#72558A", "#4C78A8",
  "#B45F06", "#2A9D8F", "#8C564B", "#6C757D", "#7A5195",
  "#3B7A57", "#C44536", "#567189", "#9C755F", "#4D908E",
  "#BC6C25", "#577590", "#8D6E63", "#355070", "#6A994E",
  "#9A6D38", "#4361A8", "#AA4465", "#588157", "#7B6D8D",
  "#A44A3F", "#52796F", "#9C6644"
)
outcomes <- unique(dat$Outcome)
colour_for <- function(x) outcome_cols[(match(x, outcomes) - 1L) %% length(outcome_cols) + 1L]
fmt <- function(x, d = 2) sprintf(paste0("%.", d, "f"), as.numeric(x))
fmtp <- function(p) ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
fmt_rr <- function(x) if (x < 0.005) "<0.005" else fmt(x, 2)
safe_name <- function(x) gsub("[^A-Za-z0-9]+", "_", tolower(x))

# -------------------------------------------------------------------------
# Convert continuous arms once, using the same documented method each time.
# QE (McGrath et al.) converts median/IQR; a mean 95% bootstrap CI is
# converted approximately to SD with z=1.96; mean+SD rows stay unchanged.
# -------------------------------------------------------------------------
parse_iqr <- function(x) {
  z <- as.numeric(strsplit(gsub("[–—−]", "-", gsub(" ", "", x)), "-", fixed = TRUE)[[1]])
  if (length(z) != 2L || any(!is.finite(z)) || z[1] >= z[2])
    stop("Cannot parse IQR: ", x)
  z
}

estimate_arm <- function(row, arm, arm_index) {
  value <- as.numeric(row[[paste0(arm, "_value")]])
  n <- as.numeric(row[[paste0(arm, "_n")]])
  disp <- as.character(row[[paste0(arm, "_disp")]])
  if (!is.finite(value) || !is.finite(n) || n <= 1)
    stop("Missing mean/median or valid n for ES_number ", row$ES_number)

  if (row$Type == "mean+sd") {
    sd <- as.numeric(disp)
    method <- "Reported mean and SD"
    distribution <- "reported"
  } else if (row$Type == "mean+ci") {
    ci <- parse_iqr(disp)
    if (grepl("bootstrap", row$note, ignore.case = TRUE)) {
      sd <- (ci[2] - ci[1]) / (2 * qnorm(0.975)) * sqrt(n)
      method <- "SD approximated from 95% bootstrap CI using z=1.96"
    } else {
      sd <- (ci[2] - ci[1]) / (2 * qt(0.975, df = n - 1)) * sqrt(n)
      method <- "SD derived from 95% CI using t(n-1)"
    }
    distribution <- "not applicable"
  } else if (row$Type == "med-iqr") {
    q <- parse_iqr(disp)
    set.seed(20261122 + as.integer(row$ES_number) * 10L + arm_index)
    est <- estmeansd::qe.mean.sd(q1.val = q[1], med.val = value,
                                 q3.val = q[2], n = n)
    value <- as.numeric(est$est.mean)
    sd <- as.numeric(est$est.sd)
    method <- "estmeansd QE (McGrath et al.) from median, Q1, Q3 and n"
    distribution <- as.character(est$selected.dist)
  } else {
    stop("Unsupported continuous Type '", row$Type, "' for ES_number ", row$ES_number)
  }

  if (!is.finite(sd) || sd <= 0)
    stop("Invalid/absent SD for ES_number ", row$ES_number, " arm ", arm)
  data.frame(mean = value, sd = sd, n = n, method = method,
             selected_distribution = distribution, stringsAsFactors = FALSE)
}

cont_raw <- dat[dat$Type != "counts", , drop = FALSE]
if (nrow(cont_raw) == 0) stop("No continuous outcomes found.")
cont_rows <- vector("list", nrow(cont_raw))
audit_rows <- vector("list", nrow(cont_raw) * 2L)
for (i in seq_len(nrow(cont_raw))) {
  r <- cont_raw[i, ]
  e <- estimate_arm(r, "Exp", 1L)
  c <- estimate_arm(r, "Ctrl", 2L)
  cont_rows[[i]] <- data.frame(
    ES_number = r$ES_number, Study = r$Study, Outcome = r$Outcome,
    mean_eus = e$mean, sd_eus = e$sd, n_eus = e$n,
    mean_ercp = c$mean, sd_ercp = c$sd, n_ercp = c$n,
    note = r$note, stringsAsFactors = FALSE
  )
  audit_rows[[(i - 1L) * 2L + 1L]] <- data.frame(
    ES_number = r$ES_number, Study = r$Study, Outcome = r$Outcome,
    arm = "EUS-CDS", input_type = r$Type, source_value = r$Exp_value,
    source_dispersion = r$Exp_disp, n = r$Exp_n, estimated_mean = e$mean,
    estimated_sd = e$sd, method = e$method,
    selected_distribution = e$selected_distribution
  )
  audit_rows[[(i - 1L) * 2L + 2L]] <- data.frame(
    ES_number = r$ES_number, Study = r$Study, Outcome = r$Outcome,
    arm = "ERCP", input_type = r$Type, source_value = r$Ctrl_value,
    source_dispersion = r$Ctrl_disp, n = r$Ctrl_n, estimated_mean = c$mean,
    estimated_sd = c$sd, method = c$method,
    selected_distribution = c$selected_distribution
  )
}
cont <- do.call(rbind, cont_rows)
audit <- do.call(rbind, audit_rows)
write.csv(cont, "newdata_analysis/continuous_analysis_data.csv", row.names = FALSE)
write.csv(audit, "newdata_analysis/conversion_audit.csv", row.names = FALSE)

# -------------------------------------------------------------------------
# Prepare separate outcome-specific models. No estimate is pooled across
# unlike outcomes. Single-study outcomes are plotted but not meta-analysed.
# -------------------------------------------------------------------------
binary <- dat[dat$Type == "counts", , drop = FALSE]
if (any(binary$Exp_value < 0 | binary$Ctrl_value < 0 |
        binary$Exp_value > binary$Exp_n | binary$Ctrl_value > binary$Ctrl_n))
  stop("At least one count is outside its arm denominator.")

binary_models <- list()
for (label in unique(binary$Outcome)) {
  d <- binary[binary$Outcome == label, , drop = FALSE]
  es <- metafor::escalc(
    measure = "RR", ai = Exp_value, bi = Exp_n - Exp_value,
    ci = Ctrl_value, di = Ctrl_n - Ctrl_value,
    data = d, slab = Study, add = 0.5, to = "only0"
  )

  # Drainage AE and pancreatitis may be recurrent event counts, not patients
  # with >=1 event. Show per-participant event-count ratios by study only;
  # do not present binomial risk ratios or pool these outcomes.
  event_count_only <- label %in% c("Drainage AE", "Drainage pancreatitis")
  if (event_count_only) {
    a <- d$Exp_value
    b <- d$Ctrl_value
    zero <- (a == 0 | b == 0)
    aa <- a + ifelse(zero, 0.5, 0)
    bb <- b + ifelse(zero, 0.5, 0)
    es$yi <- log((aa / d$Exp_n) / (bb / d$Ctrl_n))
    es$vi <- 1 / aa + 1 / bb
    pool_data <- es[0, , drop = FALSE]
    fit <- NULL
    measure_label <- "Event-count ratio per participant (exploratory)"
  } else {
    # Chen stent-dysfunction data are from a 1-year resectable-only subset
    # (n=31/25); show that row, but pool only the full-population cohorts.
    if (label == "Stent dysfunction") {
      pool_data <- es[d$Study != "Chen 2023 (ELEMENT)", , drop = FALSE]
    } else {
      pool_data <- es
    }
    fit <- if (nrow(pool_data) >= 2)
      metafor::rma(yi, vi, data = pool_data, method = "REML", test = "knha") else NULL
    measure_label <- "Risk ratio (EUS-CDS / ERCP)"
  }
  binary_models[[label]] <- list(label = label, data = es, pool_data = pool_data,
                                 fit = fit, event_count_only = event_count_only,
                                 measure_label = measure_label)
}

continuous_models <- list()
for (label in unique(cont$Outcome)) {
  d <- cont[cont$Outcome == label, , drop = FALSE]
  es <- metafor::escalc(
    measure = "MD", m1i = mean_eus, sd1i = sd_eus, n1i = n_eus,
    m2i = mean_ercp, sd2i = sd_ercp, n2i = n_ercp, data = d, slab = Study
  )
  pool_data <- es
  fit <- if (nrow(pool_data) >= 2)
    metafor::rma(yi, vi, data = pool_data, method = "REML", test = "knha") else NULL
  smd <- metafor::escalc(
    measure = "SMD", m1i = mean_eus, sd1i = sd_eus, n1i = n_eus,
    m2i = mean_ercp, sd2i = sd_ercp, n2i = n_ercp, data = d, slab = Study
  )
  smd_pool_data <- smd
  smd_fit <- if (nrow(smd_pool_data) >= 2)
    metafor::rma(yi, vi, data = smd_pool_data, method = "REML", test = "knha") else NULL
  continuous_models[[label]] <- list(label = label, data = es, pool_data = pool_data,
                                      fit = fit, smd_data = smd,
                                      smd_pool_data = smd_pool_data, smd_fit = smd_fit)
}

# Strict POPF grade B/C sensitivity (Janet's row is ungraded; broad main
# analysis above includes it at the user's request).
popf_label <- "Postoperative pancreatic fistula (POPF; grade B/C where specified)"
popf_strict <- NULL
if (popf_label %in% names(binary_models)) {
  d <- binary[binary$Outcome == popf_label & binary$Study != "Janet 2023", , drop = FALSE]
  if (nrow(d) >= 2) {
    popf_strict <- metafor::escalc(
      measure = "RR", ai = Exp_value, bi = Exp_n - Exp_value,
      ci = Ctrl_value, di = Ctrl_n - Ctrl_value,
      data = d, slab = Study, add = 0.5, to = "only0"
    )
    popf_strict <- metafor::rma(yi, vi, data = popf_strict,
                                method = "REML", test = "knha")
  }
}

# -------------------------------------------------------------------------
# Detailed exploratory forest plots: one page per labelled outcome.
# -------------------------------------------------------------------------
plot_binary_detail <- function(z) {
  d <- z$data
  k <- nrow(d)
  rows <- seq(k, 1)
  if (z$event_count_only) {
    ilab <- cbind(d$Exp_value, d$Exp_n, d$Ctrl_value, d$Ctrl_n)
  } else {
    ilab <- cbind(d$Exp_value, d$Exp_n - d$Exp_value,
                  d$Ctrl_value, d$Ctrl_n - d$Ctrl_value)
  }
  par(mar = c(6.5, 0.6, 3.0, 0.6), xpd = NA, family = "sans", cex = 0.9)
  forest(
    d$yi, vi = d$vi, slab = d$Study, rows = rows,
    atransf = exp, at = log(c(0.1, 0.25, 0.5, 1, 2, 4, 10)),
    alim = log(c(0.05, 20)), xlim = c(-16.0, 6.0),
    ylim = c(-2.2, k + 3.2), ilab = ilab,
    ilab.xpos = c(-9.5, -8.0, -6.0, -4.5), ilab.pos = 2,
    textpos = c(-15.3, 5.6), header = FALSE,
    pch = 15, col = "#34495E", colci = "#34495E",
    cex = 0.95, cex.axis = 0.9, digits = 2,
    refline = 0, shade = TRUE, xlab = ""
  )
  text(-15.3, k + 2.25, "Study", adj = c(0, 0.5), font = 2)
  text(c(-8.75, -5.25), k + 2.9, c("EUS-CDS", "ERCP"), font = 2)
  column_headers <- if (z$event_count_only) c("Events", "n", "Events", "n") else
    c("Events", "No events", "Events", "No events")
  text(c(-9.5, -8.0, -6.0, -4.5), k + 2.25,
       column_headers, cex = 0.85, font = 2)
  text(5.6, k + 2.25,
       if (z$event_count_only) "Rate ratio [95% CI]" else "RR [95% CI]",
       adj = c(1, 0.5), font = 2)

  if (is.null(z$fit)) {
    msg <- if (z$event_count_only) "Descriptive event counts; not pooled" else
      "Single study; no pooled estimate"
    text(-15.3, 0, msg, adj = c(0, 0.5),
         cex = 0.80, font = 2, col = "grey30")
  } else {
    label <- if (z$label == "Stent dysfunction")
      "Pooled (Belfil + Janet; Chen subset excluded)" else
      paste0("RE Model (k=", z$fit$k, ")")
    addpoly(z$fit, row = 0, atransf = exp, mlab = label,
            annotate = TRUE, col = colour_for(z$label),
            border = colour_for(z$label), efac = 0.55, cex = 0.82, digits = 2)
  }

  title(z$label, cex.main = 1.25, font.main = 2, line = 1)
  if (z$event_count_only) {
    mtext("Event-count ratios are descriptive only; repeat events may occur and person-time is unavailable. No pooled risk estimate.",
          side = 1, line = 3.5, cex = 0.78, font = 2)
    mtext("Event-count ratio per participant (EUS-CDS / ERCP)", side = 1, line = 4.6, cex = 0.85)
  } else {
    success_outcomes <- c("Clinical success (stent)", "Technical success (stent)",
                          "R0 resection rate")
    direction_note <- if (z$label %in% success_outcomes)
      "RR > 1 favours EUS-CDS; RR < 1 favours ERCP (success outcome)." else
      "RR < 1 favours EUS-CDS; RR > 1 favours ERCP (adverse outcome)."
    mtext(direction_note, side = 1, line = 3.5, cex = 0.83, font = 2)
    if (z$label == popf_label)
      mtext("Broad reported POPF includes Janet 2023, where grade was not specified; strict B/C sensitivity excludes Janet.",
            side = 1, line = 4.6, cex = 0.75)
    if (z$label == "Stent dysfunction")
      mtext("Chen is a 1-year resectable-only subset and is displayed but excluded from the pooled estimate.",
            side = 1, line = 4.6, cex = 0.75)
  }
}

plot_cont_detail <- function(z) {
  d <- z$data
  k <- nrow(d)
  se <- sqrt(d$vi)
  lim <- range(c(d$yi - 1.96 * se, d$yi + 1.96 * se,
                 if (!is.null(z$fit)) z$fit$ci.lb else 0,
                 if (!is.null(z$fit)) z$fit$ci.ub else 0, 0), finite = TRUE)
  span <- diff(lim); if (!is.finite(span) || span <= 0) span <- 1
  alim <- lim + c(-0.12, 0.12) * span
  left <- min(alim); right <- max(alim)
  xpos <- left - span * c(3.35, 2.8, 2.25, 1.55, 1.0, 0.4)
  xlim <- c(left - 4.8 * span, right + 1.8 * span)
  textpos <- c(left - 4.55 * span, right + 1.65 * span)
  ilab <- cbind(fmt(d$mean_eus, 1), fmt(d$sd_eus, 1), d$n_eus,
                fmt(d$mean_ercp, 1), fmt(d$sd_ercp, 1), d$n_ercp)
  par(mar = c(6.3, 0.6, 3.0, 0.6), xpd = NA, family = "sans", cex = 0.9)
  forest(
    d$yi, vi = d$vi, slab = d$Study, rows = seq(k, 1),
    at = pretty(alim, n = 5), alim = alim, xlim = xlim,
    ylim = c(-2.2, k + 3.2), ilab = ilab, ilab.xpos = xpos, ilab.pos = 2,
    textpos = textpos, header = FALSE,
    pch = 15, col = "#34495E", colci = "#34495E",
    cex = 0.9, cex.axis = 0.9, digits = 1,
    refline = 0, shade = TRUE, xlab = ""
  )
  text(textpos[1], k + 2.25, "Study", adj = c(0, 0.5), font = 2)
  text(c(mean(xpos[1:3]), mean(xpos[4:6])), k + 2.9, c("EUS-CDS", "ERCP"), font = 2)
  text(xpos, k + 2.25, rep(c("Mean", "SD", "n"), 2), cex = 0.82, font = 2)
  text(textpos[2], k + 2.25, "MD [95% CI]", adj = c(1, 0.5), font = 2)
  if (is.null(z$fit)) {
    text(0, 0, "Single study; no pooled estimate", cex = 0.85, font = 2)
  } else {
    addpoly(z$fit, row = 0, mlab = paste0("RE Model (k=", z$fit$k, ")"),
            annotate = TRUE, col = colour_for(z$label),
            border = colour_for(z$label), efac = 0.55, cex = 0.82, digits = 1)
  }
  title(z$label, cex.main = 1.25, font.main = 2, line = 1)
  mtext("Mean difference = EUS-CDS minus ERCP; negative = lower with EUS-CDS.",
        side = 1, line = 3.4, cex = 0.82, font = 2)
  mtext(if (z$label == "Operative time (min)")
          "Chen n=73/71 retained as reported in Supplementary Table 4; medians/IQR converted using estmeansd QE."
        else "Medians/IQR converted using estmeansd QE; Fritzsche bootstrap CI converted approximately to SD.",
        side = 1, line = 4.45, cex = 0.75)
}

# Multipage PDF plus one high-resolution PNG per outcome.
pdf("newdata_analysis/figures/exploratory/All_Exploratory_Outcomes.pdf",
    width = 13.5, height = 8.5, onefile = TRUE, useDingbats = FALSE)
for (label in names(binary_models)) {
  z <- binary_models[[label]]
  plot_binary_detail(z)
}
for (label in names(continuous_models)) {
  z <- continuous_models[[label]]
  plot_cont_detail(z)
}
dev.off()

for (label in names(binary_models)) {
  z <- binary_models[[label]]
  png(file.path("newdata_analysis/figures/exploratory",
                paste0(safe_name(label), ".png")),
      width = 13.5, height = 8.5, units = "in", res = 250, type = "cairo", bg = "white")
  plot_binary_detail(z); dev.off()
}
for (label in names(continuous_models)) {
  z <- continuous_models[[label]]
  png(file.path("newdata_analysis/figures/exploratory",
                paste0(safe_name(label), ".png")),
      width = 13.5, height = 8.5, units = "in", res = 250, type = "cairo", bg = "white")
  plot_cont_detail(z); dev.off()
}

# Additional strict POPF sensitivity forest (two studies, confirmed grade B/C).
if (!is.null(popf_strict)) {
  png("newdata_analysis/figures/exploratory/popf_strict_grade_BC_sensitivity.png",
      width = 13.5, height = 8.5, units = "in", res = 250, type = "cairo", bg = "white")
  forest(popf_strict, atransf = exp, at = log(c(0.1, 0.25, 0.5, 1, 2, 4, 10)),
         xlim = c(-7, 5), ylim = c(-2, popf_strict$k + 3),
         header = "Strict POPF grade B/C sensitivity (Janet excluded)",
         shade = TRUE, xlab = "Risk ratio (EUS-CDS / ERCP)")
  dev.off()
}

# -------------------------------------------------------------------------
# Abstract summaries: two figures, each with two independent forest panels.
# -------------------------------------------------------------------------
binary_summary_panel <- function(labels, panel_title, direction = c("adverse", "success")) {
  direction <- match.arg(direction)
  z <- lapply(labels, function(x) binary_models[[x]])
  z <- Filter(function(x) !is.null(x) && !is.null(x$fit), z)
  if (!length(z)) {
    plot.new(); title(panel_title); text(0.5, 0.5, "No eligible pooled outcomes")
    return(invisible(NULL))
  }
  n <- length(z)
  yi <- vapply(z, function(x) as.numeric(x$fit$b), numeric(1))
  vi <- vapply(z, function(x) as.numeric(x$fit$se)^2, numeric(1))
  labs <- vapply(z, function(x) x$label, character(1))
  rows <- seq(n, 1)
  at <- log(c(0.1, 0.25, 0.5, 1, 2, 4, 10))
  par(mar = c(6.0, 0.4, 2.4, 0.4), xpd = NA, family = "sans", cex = 0.88)
  forest(yi, vi = vi, slab = rep("", n), rows = rows,
         atransf = exp, at = at, alim = log(c(0.1, 10)),
         xlim = c(-9.2, 6.3), ylim = c(-1.7, n + 2.6),
         textpos = c(-6.0, 6.05), header = FALSE,
         pch = 15, col = "white", colci = "white",
         cex = 0.9, cex.axis = 0.88, digits = 2, refline = 0,
         shade = TRUE, xlab = "")
  text(-6.0, n + 1.85, "Outcome", adj = c(0, 0.5), font = 2)
  text(6.05, n + 1.85, "RR [95% CI]", adj = c(1, 0.5), font = 2)
  for (i in seq_along(z)) {
    addpoly(z[[i]]$fit, row = rows[i], atransf = exp, mlab = "",
            annotate = FALSE, col = colour_for(z[[i]]$label),
            border = colour_for(z[[i]]$label), efac = 0.55, cex = 0.82)
    lo <- exp(z[[i]]$fit$ci.lb); hi <- exp(z[[i]]$fit$ci.ub)
    text(6.05, rows[i],
         paste0(fmt(exp(z[[i]]$fit$b)), " [", fmt_rr(lo), ", ", fmt(hi),
                "]; p=", fmtp(z[[i]]$fit$pval)),
         adj = c(1, 0.5), cex = 0.78)
    text(-6.0, rows[i], z[[i]]$label, adj = c(0, 0.5),
         col = colour_for(z[[i]]$label), cex = 0.82, font = 2)
  }
  title(panel_title, cex.main = 1.12, font.main = 2, line = 0.7)
  if (direction == "adverse") {
    mtext("Favours EUS-CDS", side = 1, at = log(0.25), line = 1.65, cex = 0.84, font = 2)
    mtext("Favours ERCP", side = 1, at = log(4), line = 1.65, cex = 0.84, font = 2)
  } else {
    mtext("Favours ERCP", side = 1, at = log(0.25), line = 1.65, cex = 0.84, font = 2)
    mtext("Favours EUS-CDS", side = 1, at = log(4), line = 1.65, cex = 0.84, font = 2)
  }
  mtext("Risk ratio (EUS-CDS / ERCP)", side = 1, line = 3.5, cex = 0.82)
}

continuous_summary_panel <- function(panel_title) {
  z <- Filter(function(x) !is.null(x$smd_fit), continuous_models)
  n <- length(z)
  yi <- vapply(z, function(x) as.numeric(x$smd_fit$b), numeric(1))
  vi <- vapply(z, function(x) as.numeric(x$smd_fit$se)^2, numeric(1))
  labs <- vapply(z, function(x) x$label, character(1))
  rows <- seq(n, 1)
  ci_range <- range(c(vapply(z, function(x) x$smd_fit$ci.lb, numeric(1)),
                      vapply(z, function(x) x$smd_fit$ci.ub, numeric(1)), 0))
  span <- diff(ci_range); if (!is.finite(span) || span <= 0) span <- 1
  alim <- ci_range + c(-0.08, 0.08) * span
  at <- pretty(alim, n = 5)
  par(mar = c(6.0, 0.4, 2.4, 0.4), xpd = NA, family = "sans", cex = 0.88)
  forest(yi, vi = vi, slab = rep("", n), rows = rows,
         at = at, alim = alim, xlim = c(-8.8, 6.2),
         ylim = c(-1.7, n + 2.6), textpos = c(-5.8, 6.0),
         header = FALSE, pch = 15, col = "white",
         colci = "white",
         cex = 0.9, cex.axis = 0.88, digits = 2, refline = 0,
         shade = TRUE, xlab = "")
  text(-5.8, n + 1.85, "Outcome", adj = c(0, 0.5), font = 2)
  text(6.0, n + 1.85, "SMD [95% CI]", adj = c(1, 0.5), font = 2)
  for (i in seq_along(z)) {
    addpoly(z[[i]]$smd_fit, row = rows[i], mlab = "",
            annotate = FALSE, col = colour_for(z[[i]]$label),
            border = colour_for(z[[i]]$label), efac = 0.55, cex = 0.82)
    text(6.0, rows[i],
         paste0(fmt(z[[i]]$smd_fit$b), " [", fmt(z[[i]]$smd_fit$ci.lb), ", ",
                fmt(z[[i]]$smd_fit$ci.ub), "]; p=", fmtp(z[[i]]$smd_fit$pval)),
         adj = c(1, 0.5), cex = 0.78)
    text(-5.8, rows[i], z[[i]]$label, adj = c(0, 0.5),
         col = colour_for(z[[i]]$label), cex = 0.82, font = 2)
  }
  title(panel_title, cex.main = 1.12, font.main = 2, line = 0.7)
  mtext("Favours EUS-CDS (lower value)", side = 1,
        at = alim[1] + 0.08 * diff(alim), line = 1.65,
        cex = 0.8, font = 2, adj = 0)
  mtext("Favours ERCP (lower value)", side = 1,
        at = alim[2] - 0.08 * diff(alim), line = 1.65,
        cex = 0.8, font = 2, adj = 1)
  mtext("Hedges g / SMD (EUS-CDS minus ERCP)", side = 1, line = 3.5, cex = 0.82)
}

# Figure 1: postoperative outcomes; two panels, each with separate diamonds.
pdf("newdata_analysis/figures/summary/Summary_Figure_1_Postoperative.pdf",
    width = 16, height = 12, useDingbats = FALSE)
par(mfrow = c(2, 1), oma = c(1.0, 0.5, 2.3, 0.5))
binary_summary_panel(
  c(popf_label, "Major postoperative complications",
    "Any postoperative complication", "Postoperative mortality after PD"),
  "A. Core postoperative outcomes", "adverse"
)
binary_summary_panel(
  c("Minor postoperative complications", "Biliary leak", "Stent dysfunction",
    "Delayed gastric emptying", "Postoperative hemorrhage",
    "Gastric/biliary/digestive fistula (PD)",
    "Intra-abdominal infection/abscess (PD)", "Readmission"),
  "B. Other postoperative outcomes", "adverse"
)
mtext("Postoperative outcomes: EUS-CDS versus ERCP",
      side = 3, outer = TRUE, line = 0.75, cex = 1.35, font = 2)
mtext("Each diamond is a separate REML model; no cross-outcome pooling. POPF includes Janet 2023 (grade not stated); stent-dysfunction definitions and follow-up, mortality windows, leak severity and readmission windows vary.",
      side = 1, outer = TRUE, line = 0.25, cex = 0.74, adj = 0)
dev.off()
png("newdata_analysis/figures/summary/Summary_Figure_1_Postoperative.png",
    width = 16, height = 12, units = "in", res = 400, type = "cairo", bg = "white")
par(mfrow = c(2, 1), oma = c(1.0, 0.5, 2.3, 0.5))
binary_summary_panel(
  c(popf_label, "Major postoperative complications",
    "Any postoperative complication", "Postoperative mortality after PD"),
  "A. Core postoperative outcomes", "adverse"
)
binary_summary_panel(
  c("Minor postoperative complications", "Biliary leak", "Stent dysfunction",
    "Delayed gastric emptying", "Postoperative hemorrhage",
    "Gastric/biliary/digestive fistula (PD)",
    "Intra-abdominal infection/abscess (PD)", "Readmission"),
  "B. Other postoperative outcomes", "adverse"
)
mtext("Postoperative outcomes: EUS-CDS versus ERCP",
      side = 3, outer = TRUE, line = 0.75, cex = 1.35, font = 2)
mtext("Each diamond is a separate REML model; no pooling across outcomes. POPF includes Janet 2023 (grade not stated); mortality, leak severity and readmission follow-up vary.",
      side = 1, outer = TRUE, line = 0.25, cex = 0.74, adj = 0)
dev.off()

# Figure 2: success and perioperative measures, in two independent panels.
pdf("newdata_analysis/figures/summary/Summary_Figure_2_Procedural.pdf",
    width = 16, height = 11, useDingbats = FALSE)
par(mfrow = c(2, 1), oma = c(2.0, 0.5, 2.3, 0.5))
binary_summary_panel(
  c("Clinical success (stent)", "Technical success (stent)", "R0 resection rate"),
  "A. Treatment / resection success", "success"
)
continuous_summary_panel("B. Continuous perioperative outcomes (Hedges g / SMD)")
mtext("Procedural and perioperative outcomes: EUS-CDS versus ERCP",
      side = 3, outer = TRUE, line = 0.75, cex = 1.35, font = 2)
mtext("Success outcomes: RR > 1 favours EUS-CDS. Continuous outcomes: negative SMD means a lower value with EUS-CDS. Days to surgery is a process measure, not necessarily a clinical benefit.",
      side = 1, outer = TRUE, line = 0.25, cex = 0.74, adj = 0)
dev.off()
png("newdata_analysis/figures/summary/Summary_Figure_2_Procedural.png",
    width = 16, height = 11, units = "in", res = 400, type = "cairo", bg = "white")
par(mfrow = c(2, 1), oma = c(2.0, 0.5, 2.3, 0.5))
binary_summary_panel(
  c("Clinical success (stent)", "Technical success (stent)", "R0 resection rate"),
  "A. Treatment / resection success", "success"
)
continuous_summary_panel("B. Continuous perioperative outcomes (Hedges g / SMD)")
mtext("Procedural and perioperative outcomes: EUS-CDS versus ERCP",
      side = 3, outer = TRUE, line = 0.75, cex = 1.35, font = 2)
mtext("Success outcomes: RR > 1 favours EUS-CDS. Continuous outcomes: negative SMD means a lower value with EUS-CDS. Days to surgery is a process measure, not necessarily a clinical benefit.",
      side = 1, outer = TRUE, line = 0.25, cex = 0.74, adj = 0)
dev.off()
tiff("newdata_analysis/figures/summary/Summary_Figure_1_Postoperative.tiff",
     width = 16, height = 12, units = "in", res = 400,
     compression = "lzw", type = "cairo", bg = "white")
par(mfrow = c(2, 1), oma = c(2.0, 0.5, 2.3, 0.5))
binary_summary_panel(
  c(popf_label, "Major postoperative complications",
    "Any postoperative complication", "Postoperative mortality after PD"),
  "A. Core postoperative outcomes", "adverse"
)
binary_summary_panel(
  c("Minor postoperative complications", "Biliary leak",
    "Delayed gastric emptying", "Postoperative hemorrhage",
    "Gastric/biliary/digestive fistula (PD)",
    "Intra-abdominal infection/abscess (PD)", "Readmission"),
  "B. Other postoperative outcomes", "adverse"
)
mtext("Postoperative outcomes: EUS-CDS versus ERCP",
      side = 3, outer = TRUE, line = 0.75, cex = 1.35, font = 2)
mtext("Each diamond is a separate REML model; no pooling across outcomes. POPF includes Janet 2023 (grade not stated); mortality, leak severity and readmission follow-up vary.",
      side = 1, outer = TRUE, line = 0.25, cex = 0.74, adj = 0)
dev.off()
tiff("newdata_analysis/figures/summary/Summary_Figure_2_Procedural.tiff",
     width = 16, height = 11, units = "in", res = 400,
     compression = "lzw", type = "cairo", bg = "white")
par(mfrow = c(2, 1), oma = c(2.0, 0.5, 2.3, 0.5))
binary_summary_panel(
  c("Clinical success (stent)", "Technical success (stent)", "R0 resection rate"),
  "A. Treatment / resection success", "success"
)
continuous_summary_panel("B. Continuous perioperative outcomes (Hedges g / SMD)")
mtext("Procedural and perioperative outcomes: EUS-CDS versus ERCP",
      side = 3, outer = TRUE, line = 0.75, cex = 1.35, font = 2)
mtext("Success outcomes: RR > 1 favours EUS-CDS. Continuous outcomes: negative SMD means a lower value with EUS-CDS. Days to surgery is a process measure, not necessarily a clinical benefit.",
      side = 1, outer = TRUE, line = 0.25, cex = 0.74, adj = 0)
dev.off()

# Sidecar pooled model results for transparent interpretation.
summary_rows <- list()
for (z in binary_models) if (!is.null(z$fit)) {
  summary_rows[[length(summary_rows) + 1L]] <- data.frame(
    outcome = z$label, measure = "RR", k = z$fit$k,
    estimate = exp(as.numeric(z$fit$b)),
    ci_low = exp(z$fit$ci.lb), ci_high = exp(z$fit$ci.ub),
    p = z$fit$pval, I2 = z$fit$I2, tau2 = z$fit$tau2,
    pooled_studies = paste(z$pool_data$Study, collapse = " | ")
  )
}
for (z in continuous_models) if (!is.null(z$fit)) {
  summary_rows[[length(summary_rows) + 1L]] <- data.frame(
    outcome = z$label, measure = "MD", k = z$fit$k,
    estimate = as.numeric(z$fit$b),
    ci_low = z$fit$ci.lb, ci_high = z$fit$ci.ub,
    p = z$fit$pval, I2 = z$fit$I2, tau2 = z$fit$tau2,
    pooled_studies = paste(z$pool_data$Study, collapse = " | ")
  )
  if (!is.null(z$smd_fit)) {
    summary_rows[[length(summary_rows) + 1L]] <- data.frame(
      outcome = z$label, measure = "SMD", k = z$smd_fit$k,
      estimate = as.numeric(z$smd_fit$b),
      ci_low = z$smd_fit$ci.lb, ci_high = z$smd_fit$ci.ub,
      p = z$smd_fit$pval, I2 = z$smd_fit$I2, tau2 = z$smd_fit$tau2,
      pooled_studies = paste(z$smd_pool_data$Study, collapse = " | ")
    )
  }
}
if (!is.null(popf_strict)) {
  summary_rows[[length(summary_rows) + 1L]] <- data.frame(
    outcome = "Strict POPF grade B/C (Janet excluded)", measure = "RR",
    k = popf_strict$k, estimate = exp(as.numeric(popf_strict$b)),
    ci_low = exp(popf_strict$ci.lb), ci_high = exp(popf_strict$ci.ub),
    p = popf_strict$pval, I2 = popf_strict$I2, tau2 = popf_strict$tau2,
    pooled_studies = "Belfil 2026 | Fritzsche 2025"
  )
}
model_summary <- do.call(rbind, summary_rows)
write.csv(model_summary, "newdata_analysis/model_summary.csv", row.names = FALSE)

quality <- c(
  "SOURCE: newdata.csv (corrected on GitHub; 63 records after duplicate removal).",
  "Continuous conversions: estmeansd QE (McGrath et al.) from median/Q1/Q3/n; Fritzsche mean+95% bootstrap CI converted approximately to SD using z=1.96; mean+SD used as reported.",
  "Chen 2023 control-arm postoperative length-of-stay SD=9.3 was supplied by the user and entered in newdata.csv.",
  "Broad POPF includes Janet 2023 at user request although grade was not stated. A strict grade B/C sensitivity excluding Janet is exported separately.",
  "Stent dysfunction: Chen 2023 is a 1-year resectable-only subset and is shown but excluded from the pooled estimate; summary estimate uses Belfil and Janet.",

  "Operative time: Chen 2023 uses n=73/71 as reported in Supplementary Table 4; the time values were converted to minutes and are included in pooled MD/SMD estimates.",
  "Fritzsche postoperative length of stay uses n=42/126 as confirmed for this extraction; its reported 95% bootstrap CI is converted approximately to SD.",
  "Drainage AE and drainage pancreatitis are treated as event counts per participant, not patient-level binary risks; study-level event-count ratios are exploratory only and are not pooled.",
  "Fritzsche duplicate blood-loss and abdominal-infection rows were removed. Outcomes were harmonised while original labels are retained in Source_outcome.",
  "Readmission follow-up differs (30 vs 90 days). Mortality follow-up differs or is incompletely stated. Bile leak and hemorrhage severity definitions differ.",
  "All binary contrasts are crude observational comparisons; no adjusted causal effect is estimated.",
  "Each outcome is modelled separately with REML random effects and Hartung-Knapp inference; there is no cross-outcome pooled estimate.",
  "Single-study outcomes are plotted but are not pooled. A non-significant estimate is not evidence of equivalence or non-inferiority.",
  "Summary figure 2 uses Hedges g / SMD only to display continuous outcomes on a shared standardised axis; native-unit MDs and CIs remain in model_summary.csv."
)
writeLines(quality, "newdata_analysis/data_quality_and_methods.txt")
message("Done: ", length(binary_models) + length(continuous_models),
        " exploratory outcome plots and two two-panel summary figures.")
