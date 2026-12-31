options(stringsAsFactors = FALSE, scipen = 999, width = 140)

input_file <- "maindata.csv"
out_dir <- Sys.getenv("OUTPUT_DIR", "analyze_NK V1.4.0")
audit_dir <- file.path(out_dir, "008_Protocol Audit")
model_file <- file.path(out_dir, "006_Summary", "02_model_results_all_lanes.csv")
pool_file <- file.path(audit_dir, "02_source_record_pooling_audit.csv")
prisma_file <- file.path(audit_dir, "04_PRISMA_2020_flow_template.csv")
rob_file <- file.path(audit_dir, "05_risk_of_bias_review_template.csv")

required <- c(input_file, model_file, pool_file, prisma_file, rob_file)
missing <- required[!file.exists(required)]
if (length(missing)) stop("Missing validation input(s): ", paste(missing, collapse = "; "))

read_csv <- function(path) utils::read.csv(path, stringsAsFactors = FALSE,
                                           check.names = FALSE, na.strings = c("", "NA"))
dat <- read_csv(input_file)
models <- read_csv(model_file)
pool <- read_csv(pool_file)
prisma <- read_csv(prisma_file)
rob <- read_csv(rob_file)
legacy <- if (file.exists("newdata.csv")) read_csv("newdata.csv") else data.frame()
legacy_chemo_rows <- if (nrow(legacy)) {
  legacy[grepl("time from drainage to neoadjuvant therapy", legacy$Outcome, ignore.case = TRUE), , drop = FALSE]
} else data.frame()

get_model <- function(lane, outcome, window = NULL) {
  x <- models[models$Analysis_set == lane & models$Outcome == outcome, , drop = FALSE]
  if (!is.null(window)) x <- x[x$Mortality_window == window, , drop = FALSE]
  if (nrow(x) != 1L) stop("Expected one model for ", lane, " / ", outcome,
                          "; found ", nrow(x))
  x
}
pct <- function(events, n) ifelse(is.finite(n) & n > 0, 100 * events / n, NA_real_)
fmt <- function(x, d = 2) ifelse(is.finite(x), formatC(x, digits = d, format = "f"), "NA")
rr_text <- function(x) {
  paste0("RR ", fmt(x$Random_effect_estimate, 3), " [",
         fmt(x$CI95_low, 3), ", ", fmt(x$CI95_high, 3),
         "]; k=", x$k_studies)
}
md_text <- function(x) {
  paste0("MD ", fmt(x$Random_effect_estimate, 2), " days [",
         fmt(x$CI95_low, 2), ", ", fmt(x$CI95_high, 2),
         "]; k=", x$k_studies)
}
checks <- list()
add_check <- function(section, claim, abstract_value, verified_value, status, reason) {
  checks[[length(checks) + 1L]] <<- data.frame(
    Section = section, Claim = claim, Abstract_value = abstract_value,
    Verified_value = verified_value, Status = status, Explanation = reason,
    stringsAsFactors = FALSE
  )
}

broad_popf <- get_model("BROAD_POPF", "Reported POPF (mixed grading certainty)")
strict_popf <- get_model("POOL", "Clinically significant POPF (ISGPS/ISGPF grade B/C)")
major <- get_model("POOL", "Major morbidity (Clavien-Dindo >= IIIa)")
mortality_90 <- get_model("POOL", "Postoperative mortality", "90-day")
mortality_mixed <- get_model("BROAD_MORTALITY", "Postoperative mortality (mixed reported follow-up)")
los <- get_model("FOCUSED_SECONDARY", "Hospital length of stay (days; mixed reporting)")
obstruction <- get_model("FOCUSED_PREOPERATIVE", "Stent obstruction before surgery")
migration <- get_model("FOCUSED_PREOPERATIVE", "Stent migration before surgery")

broad_studies <- pool[pool$Broad_POPF_sensitivity_candidate %in% TRUE, , drop = FALSE]
n_cohorts <- length(unique(broad_studies$Study))
psm_studies <- unique(broad_studies$Study[
  grepl("propensity-score matched", broad_studies$Dataset_class, ignore.case = TRUE)
])
input_rct <- unique(pool$Study[grepl("randomized controlled trial", pool$Study_design, ignore.case = TRUE)])
rct_pd <- dat[grepl("PD subgroup|resected", dat$Dataset, ignore.case = TRUE) |
              grepl("PD subgroup|resected", dat$Comments, ignore.case = TRUE), , drop = FALSE]
rct_sens <- rct_pd[grepl("^SENS$", rct_pd$Role) & rct_pd$Study %in% input_rct, , drop = FALSE]

add_check("Methods", "Records identified in searches", "Not claimed; source search log required",
          if (all(is.na(prisma$Count))) "PRISMA flow counts blank" else
            paste(prisma$PRISMA_stage, prisma$Count, collapse = "; "),
          "NOT CLAIMED",
          "The 1,013 search-record count is omitted from the revised abstract until the database search log and deduplication flow are verified.")
add_check("Methods", "PROSPERO registration", "Not claimed; registry record required",
          "Not recorded in current CSV/model outputs", "NOT CLAIMED",
          "The registration identifier is omitted from the revised abstract until checked directly against the PROSPERO record.")
add_check("Methods", "Search end date", "Not claimed; source search log required",
          "Not recorded in current CSV/model outputs", "NOT CLAIMED",
          "The stated search end date is omitted from the revised abstract until the final database search log is checked.")
add_check("Methods", "Cohorts contributing to broad reported-POPF sensitivity", "4 observational cohorts; 1 propensity-matched",
          paste0(n_cohorts, " cohorts: ", paste(sort(unique(broad_studies$Study)), collapse = "; "),
                 "; propensity-matched: ", if (length(psm_studies)) paste(psm_studies, collapse = "; ") else "none"),
          if (n_cohorts == 4L && length(psm_studies) == 1L) "VERIFIED" else "MISMATCH",
          "Four cohorts contribute to the separately labelled broad reported-POPF sensitivity. Tyberg's subgroup denominators remain provisional and the Tyberg row is excluded from strict primary pools.")
add_check("Results", "Universal cohort-wide participant total", "Not reported; endpoint-specific denominators vary",
          paste0("Broad POPF sensitivity denominator only: ", broad_popf$n_EUS_CDS,
                 " EUS-CDS and ", broad_popf$n_ERCP, " ERCP across four cohort contributions."),
          "NOT CLAIMED",
          "The 135/347 denominators are specific to the broad reported-POPF sensitivity and must not be presented as one universal participant denominator across all endpoints.")
add_check("Results", "Strict CR-POPF rates and pooled estimate",
          "18.9% vs 22.5%; RR 0.847 [0.027, 26.388]; I2 0%; k=2",
          paste0(fmt(pct(strict_popf$events_EUS_CDS, strict_popf$n_EUS_CDS), 1), "% (",
                 strict_popf$events_EUS_CDS, "/", strict_popf$n_EUS_CDS, ") vs ",
                 fmt(pct(strict_popf$events_ERCP, strict_popf$n_ERCP), 1), "% (",
                 strict_popf$events_ERCP, "/", strict_popf$n_ERCP, "); ",
                 rr_text(strict_popf), "; I2=", fmt(strict_popf$I2_pct, 1), "%"),
          if (strict_popf$k_studies == 2L &&
              abs(strict_popf$Random_effect_estimate - 0.847) < .002 &&
              abs(strict_popf$CI95_low - 0.027) < .003 &&
              abs(strict_popf$CI95_high - 26.388) < .02) "VERIFIED" else "MISMATCH",
          "Strict primary CR-POPF uses only the two source-verified, definition-compatible observational cohorts. Tyberg's provisional 17/31 subgroup record is held outside this model; the broad four-cohort sensitivity is reported separately." )
add_check("Results", "Major Clavien-Dindo >=IIIa morbidity",
          "28.4% vs 30.9%; RR 0.932 [0.005, 181.513]; k=2",
          paste0(fmt(pct(major$events_EUS_CDS, major$n_EUS_CDS), 1), "% (",
                 major$events_EUS_CDS, "/", major$n_EUS_CDS, ") vs ",
                 fmt(pct(major$events_ERCP, major$n_ERCP), 1), "% (",
                 major$events_ERCP, "/", major$n_ERCP, "); ", rr_text(major)),
          if (major$k_studies == 2L &&
              abs(major$Random_effect_estimate - 0.932) < .002 &&
              abs(major$CI95_low - 0.005) < .002 &&
              abs(major$CI95_high - 181.513) < .05) "VERIFIED" else "MISMATCH",
          "Two source-verified cohorts contribute. The Hartung-Knapp interval is extremely wide, so the estimate does not establish equivalence or comparative benefit.")
add_check("Results", "Postoperative mortality (mixed follow-up)", "6.0% vs 3.5%; RR 1.765 [0.208, 14.968]; k=3",
          paste0(fmt(pct(mortality_mixed$events_EUS_CDS, mortality_mixed$n_EUS_CDS), 1), "% (",
                 mortality_mixed$events_EUS_CDS, "/", mortality_mixed$n_EUS_CDS, ") vs ",
                 fmt(pct(mortality_mixed$events_ERCP, mortality_mixed$n_ERCP), 1), "% (",
                 mortality_mixed$events_ERCP, "/", mortality_mixed$n_ERCP, "); ",
                 rr_text(mortality_mixed)),
          if (abs(mortality_mixed$Random_effect_estimate - 1.765) < .002 &&
              abs(mortality_mixed$CI95_low - .208) < .002 &&
              abs(mortality_mixed$CI95_high - 14.968) < .03) "VERIFIED" else "MISMATCH",
          "This is a mixed-follow-up sensitivity, not the protocol-compatible 90-day mortality model.")
add_check("Results", "Protocol-compatible 90-day mortality", "Not separately reported",
          paste0(fmt(pct(mortality_90$events_EUS_CDS, mortality_90$n_EUS_CDS), 1), "% (",
                 mortality_90$events_EUS_CDS, "/", mortality_90$n_EUS_CDS, ") vs ",
                 fmt(pct(mortality_90$events_ERCP, mortality_90$n_ERCP), 1), "% (",
                 mortality_90$events_ERCP, "/", mortality_90$n_ERCP, "); ",
                 rr_text(mortality_90)),
          "ADDITIONAL CURRENT RESULT",
          "The canonical primary model keeps 90-day mortality separate; in-hospital mortality is only in a mixed-follow-up sensitivity.")
add_check("Results", "Postoperative length of stay", "MD -0.91 days [-11.37, 9.55]; k=3",
          md_text(los),
          if (los$k_studies == 3L && abs(los$Random_effect_estimate - (-0.91)) < .02 &&
              abs(los$CI95_low - (-11.37)) < .05 && abs(los$CI95_high - 9.55) < .05)
            "VERIFIED" else "MISMATCH",
          "The pooled estimate uses three cohorts with mixed reporting; median/IQR conversions are explicitly flagged and this outcome remains secondary.")
add_check("Results", "Preoperative stent dysfunction", "Not claimed; obstruction and migration reported separately",
          paste0("Obstruction only: ", fmt(pct(obstruction$events_EUS_CDS, obstruction$n_EUS_CDS), 1),
                 "% (", obstruction$events_EUS_CDS, "/", obstruction$n_EUS_CDS, ") vs ",
                 fmt(pct(obstruction$events_ERCP, obstruction$n_ERCP), 1), "% (",
                 obstruction$events_ERCP, "/", obstruction$n_ERCP, "); ",
                 rr_text(obstruction), ". Migration separate: ",
                 fmt(pct(migration$events_EUS_CDS, migration$n_EUS_CDS), 1), "% vs ",
                 fmt(pct(migration$events_ERCP, migration$n_ERCP), 1), "%; ",
                 rr_text(migration)),
          "NOT CLAIMED",
          "Obstruction and migration are reported separately because the same patient may contribute to both components; no composite rate is presented.")
add_check("Methods", "Hartung-Knapp 95% CIs", "Hartung-Knapp",
          paste(unique(models$Method), collapse = " | "),
          if (all(grepl("Hartung-Knapp", models$Method))) "VERIFIED" else "MISMATCH",
          "The current pipeline uses REML with Hartung-Knapp CIs and the ad hoc SE safeguard; this differs from the older metafor Wald model.")
add_check("Methods", "Prediction intervals for outcomes with >=3 studies",
          "Calculated for k>=3",
          if (all(is.finite(models$Prediction_low[models$k_studies >= 3]) &
                  is.finite(models$Prediction_high[models$k_studies >= 3])))
            paste(sum(models$k_studies >= 3), "models with prediction intervals") else
            "One or more k>=3 models missing prediction interval",
          if (all(is.finite(models$Prediction_low[models$k_studies >= 3]) &
                  is.finite(models$Prediction_high[models$k_studies >= 3]))) "VERIFIED" else "REVIEW",
          "Prediction intervals are exported only for groups with at least three independent studies.")
add_check("Methods", "Risk-of-bias summary: 1 moderate, 2 serious",
          "Not claimed; two independent reviewer assessments remain outstanding",
          if (all(c("Reviewer_1_judgement", "Reviewer_2_judgement", "Consensus_judgement") %in% names(rob)) &&
              all(vapply(c("Reviewer_1_judgement", "Reviewer_2_judgement", "Consensus_judgement"),
                         function(nm) all(is.na(rob[[nm]]) | !nzchar(rob[[nm]])), logical(1))))
            "Review template has no ratings" else "Review template contains entered ratings",
          "NOT VERIFIED",
          "The current reviewer template is blank and the quality gate marks independent risk-of-bias assessments as REVIEW. Do not report numerical RoB categories until completed.")
add_check("Methods", "Sensitivity analyses: PSM, ITT, RCT subgroup, leave-one-out",
          "Not all claimed in revised abstract; implementation remains partial",
          paste0("PSM cohorts: ", length(psm_studies),
                 "; ITT records: ", sum(grepl("ITT|first-intent", dat$Dataset, ignore.case = TRUE)),
                 "; RCT PD-subgroup SENS records: ", nrow(rct_sens)),
          "PARTIALLY IMPLEMENTED",
          "PSM and ITT records are present. RCT surgical subgroup records are sparse and some fall below the minimum arm-size rule or have outcomes unreported. Leave-one-out must be verified from executable code; it is not assumed by the sensitivity lanes.")
add_check("Methods", "Formal small-study-effects testing not performed",
          "Not performed due to limited k",
          "Model groups have k < 10; pipeline gates Egger/Harbord/Peters tests at k >= 10",
          if (max(models$k_studies, na.rm = TRUE) < 10) "VERIFIED" else "REVIEW",
          "Funnel plots with these study counts are visual-only; they cannot reliably assess publication bias.")
add_check("Conclusion", "Patients undergoing PD after EUS-CDS (broad cohort denominator)",
          "No universal cohort-wide denominator claimed",
          paste0("Broad POPF sensitivity EUS-CDS denominator = ", broad_popf$n_EUS_CDS),
          "NOT CLAIMED",
          "Outcome-specific denominators vary; the broad-POPF sensitivity denominator is not a universal cohort total.")

if (nrow(legacy_chemo_rows) == 1L) {
  z <- legacy_chemo_rows[1, ]
  add_check(
    "Pathway — legacy extraction only",
    "Time from biliary drainage to start of neoadjuvant therapy",
    "Not reported in the current canonical maindata.csv",
    paste0("Janet 2023 ITT: EUS-CDS ", z$Exp_value, " days (IQR ", z$Exp_disp,
           "; n=", z$Exp_n, ") vs ERCP ", z$Ctrl_value, " days (IQR ",
           z$Ctrl_disp, "; n=", z$Ctrl_n, "); source thesis p=0.06. ",
           "Per-protocol: 18 vs 41 days; p=0.002."),
    "LEGACY SOURCE EXTRACT; NOT IN CURRENT MODEL",
    "This is a time-interval comparison, not proof that stent dysfunction caused chemotherapy delay. The current canonical maindata.csv has no chemotherapy-start interval row."
  )
}

# Source-level pathway records: do not add obstruction and migration into a
# composite because the same patient may appear in both component rows.
evidence_text <- paste(dat$Outcome, dat$Dataset, dat$Verbatim_snippet,
                       dat$Comments, sep = " | ")
evidence_rows <- grepl("stent dysfunction|stent obstruction|stent migration|coaxial|chemotherapy|neoadjuvant|reintervention",
                       evidence_text, ignore.case = TRUE)
source_evidence <- dat[evidence_rows, , drop = FALSE]
chemo_timing_rows <- dat[grepl("time from drainage to neoadjuvant|delay between biliary drainage and.*neoadjuvant|time to.*chemotherapy",
                               paste(dat$Outcome, dat$Comments, sep = " | "),
                               ignore.case = TRUE), , drop = FALSE]
preop_stent_rows <- dat[grepl("stent obstruction before surgery|stent migration before surgery|recurrent biliary obstruction|stent dysfunction",
                              paste(dat$Outcome, sep = " | "),
                              ignore.case = TRUE), , drop = FALSE]
reintervention_rows <- dat[grepl("reintervention|coaxial", evidence_text, ignore.case = TRUE), , drop = FALSE]

r_files <- list.files("R", pattern = "\\.R$", recursive = TRUE, full.names = TRUE)
r_text <- unlist(lapply(r_files, function(f) tryCatch(readLines(f, warn = FALSE),
                                                      error = function(e) character())))
loo_code <- any(grepl("leave[ _-]?one[ _-]?out|leave1out|metafor::leave1out",
                      r_text, ignore.case = TRUE))
loo_file <- file.path(out_dir, "007_Additional", "01_leave_one_out.csv")
loo_results <- if (file.exists(loo_file)) read_csv(loo_file) else data.frame()
loo_generated <- nrow(loo_results) > 0L && !"Note" %in% names(loo_results)
if (length(checks)) {
  i <- which(vapply(checks, function(x) x$Claim == "Sensitivity analyses: PSM, ITT, RCT subgroup, leave-one-out", logical(1)))
  if (length(i)) {
    checks[[i]]$Verified_value <- paste0(
      checks[[i]]$Verified_value,
      "; routine in source: ", if (loo_code) "yes" else "no",
      "; LOO estimates generated: ", if (loo_generated) nrow(loo_results) else "no"
    )
    checks[[i]]$Explanation <- paste0(
      "PSM and ITT records are present. RCT surgical-subgroup records are sparse; some are below the minimum arm-size rule or have outcomes unreported. ",
      if (loo_code) "A leave-one-out routine exists, but it skips primary groups with fewer than three independent studies. "
      else "No leave-one-out routine was found. ",
      if (loo_generated) paste0(nrow(loo_results), " leave-one-out estimates were generated.")
      else "The current leave-one-out output says it is not applicable because no primary analysis group has at least three independent studies; therefore no leave-one-out estimates were generated."
    )
  }
}

# Report source-level stent event components by study and the data gap for
# treatment-delay attribution.
source_summary <- data.frame(
  Item = c("Stent obstruction rows in primary POOL lane",
           "Stent migration rows in primary POOL lane",
           "Rows explicitly measuring drainage-to-neoadjuvant/chemotherapy interval in current input",
           "Rows mentioning reintervention or coaxial rescue",
           "Legacy Janet chemotherapy-delay row (not in canonical input)"),
  Count = c(
    sum(preop_stent_rows$Outcome == "Stent obstruction before surgery" & preop_stent_rows$Role == "POOL"),
    sum(preop_stent_rows$Outcome == "Stent migration before surgery" & preop_stent_rows$Role == "POOL"),
    nrow(chemo_timing_rows),
    nrow(reintervention_rows),
    nrow(legacy_chemo_rows)
  ),
  Interpretation = c(
    "Analyse obstruction separately; do not combine with migration.",
    "Analyse migration separately; do not combine with obstruction.",
    "No direct chemotherapy-start interval is currently entered in maindata.csv.",
    "Inspect the source rows: postoperative reintervention and preoperative coaxial rescue are different endpoints.",
    if (nrow(legacy_chemo_rows) == 1L) "13.5 vs 27 days (first-LAMS vs first-cannulation; n=5 vs 31); p=0.06 in source thesis ITT table. PP comparison 18 vs 41 days; p=0.002." else "No matching row found in legacy newdata.csv."
  ),
  stringsAsFactors = FALSE
)

claim_table <- do.call(rbind, checks)
dir.create(audit_dir, recursive = TRUE, showWarnings = FALSE)
utils::write.csv(claim_table, file.path(audit_dir, "abstract_numeric_validation.csv"),
                 row.names = FALSE, na = "", fileEncoding = "UTF-8")
utils::write.csv(source_evidence, file.path(audit_dir, "abstract_source_evidence.csv"),
                 row.names = FALSE, na = "", fileEncoding = "UTF-8")
utils::write.csv(source_summary, file.path(audit_dir, "abstract_pathway_evidence_summary.csv"),
                 row.names = FALSE, na = "", fileEncoding = "UTF-8")

report <- c(
  "ABSTRACT NUMERIC VALIDATION",
  paste0("Input: ", input_file, " (", nrow(dat), " source records; ",
         length(unique(dat$Study)), " studies overall)"),
  paste0("Generated models: ", model_file),
  "",
  "KEY MODEL RESULTS",
  paste0("Broad POPF sensitivity: ", broad_popf$events_EUS_CDS, "/", broad_popf$n_EUS_CDS,
         " vs ", broad_popf$events_ERCP, "/", broad_popf$n_ERCP, "; ",
         rr_text(broad_popf), "; I2=", fmt(broad_popf$I2_pct, 1), "%."),
  paste0("Strict CR-POPF: ", strict_popf$events_EUS_CDS, "/", strict_popf$n_EUS_CDS,
         " vs ", strict_popf$events_ERCP, "/", strict_popf$n_ERCP, "; ",
         rr_text(strict_popf), "."),
  paste0("Major morbidity: ", major$events_EUS_CDS, "/", major$n_EUS_CDS,
         " vs ", major$events_ERCP, "/", major$n_ERCP, "; ", rr_text(major), "."),
  paste0("90-day mortality: ", mortality_90$events_EUS_CDS, "/", mortality_90$n_EUS_CDS,
         " vs ", mortality_90$events_ERCP, "/", mortality_90$n_ERCP, "; ",
         rr_text(mortality_90), "."),
  paste0("Mixed-follow-up mortality: ", mortality_mixed$events_EUS_CDS, "/", mortality_mixed$n_EUS_CDS,
         " vs ", mortality_mixed$events_ERCP, "/", mortality_mixed$n_ERCP, "; ",
         rr_text(mortality_mixed), "."),
  paste0("Hospital length of stay: ", md_text(los), "."),
  paste0("Stent obstruction: ", rr_text(obstruction), "."),
  paste0("Stent migration: ", rr_text(migration), "."),
  "",
  "PATHWAY EVIDENCE",
  paste0("Source rows matching stent/chemo/reintervention terms: ", nrow(source_evidence)),
  paste0("Direct chemo-start interval records in maindata.csv: ", nrow(chemo_timing_rows)),
  paste0("Legacy Janet ITT chemotherapy-interval rows: ", nrow(legacy_chemo_rows)),
  if (nrow(legacy_chemo_rows) == 1L) paste0(
    "Legacy Janet ITT: EUS-CDS ", legacy_chemo_rows$Exp_value, " days (IQR ",
    legacy_chemo_rows$Exp_disp, "; n=", legacy_chemo_rows$Exp_n, ") vs ERCP ",
    legacy_chemo_rows$Ctrl_value, " days (IQR ", legacy_chemo_rows$Ctrl_disp,
    "; n=", legacy_chemo_rows$Ctrl_n, "); p=0.06. PP: 18 vs 41 days; p=0.002."
  ) else "No legacy neoadjuvant-treatment interval found.",
  paste0("Reintervention/coaxial rescue source records: ", nrow(reintervention_rows)),
  "Obstruction and migration remain separate because patient-level overlap is not available.",
  "The Fritzsche source record describes four EUS-CDS patients receiving a coaxial stent after dysfunction; it is not a comparative reintervention rate.",
  "The Janet interval comparison does not identify stent dysfunction as the cause of the chemotherapy-start difference.",
  "",
  "CLAIM-BY-CLAIM CHECKS",
  apply(claim_table, 1, function(x) paste(x["Status"], x["Claim"],
                                         "ABSTRACT:", x["Abstract_value"],
                                         "CURRENT:", x["Verified_value"],
                                         "NOTE:", x["Explanation"], sep = " | ")),
  "",
  "IMPORTANT",
  "This validator checks the abstract against the current canonical maindata.csv and generated V1.4.0 model outputs.",
  "It does not validate the database search count or PROSPERO registration without the search log and registry record.",
  "A mismatch does not stop the statistical pipeline; it is reported for author correction."
)
writeLines(report, file.path(audit_dir, "abstract_numeric_validation.txt"), useBytes = TRUE)
cat(paste(report, collapse = "\n"), "\n")
