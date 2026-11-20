# =============================================================================
# Preoperative EUS-guided choledochoduodenostomy (EUS-CDS) versus ERCP
# before pancreatoduodenectomy: systematic review and meta-analysis
#
# Input : maindata.csv (study-level extraction, one row per effect size)
# Output: "claude analysis/" (figures as 300-dpi PNG + vector PDF, tables as CSV + one .xlsx)
#
# Protocol (PROSPERO, amended 18 Nov 2026):
#   effect measures RR (binary) and MD (continuous); random effects, REML tau^2,
#   Hartung-Knapp CI; Q, I^2, tau^2, 95% PI (k >= 3); leave-one-out; funnel/Egger only if k >= 10.
# The HK CI uses the ad hoc correction (Knapp & Hartung 2003; Rover 2015): when studies agree more closely than
# their SEs predict, plain HK gives a CI narrower than the standard one. Unmodified HK is kept in the tables.
# Experimental arm = EUS-CDS ("Exp_*"); ERCP is the standard treatment and the reference ("Ctrl_*").
# RR < 1 / MD < 0 = fewer events / lower values with EUS-CDS than with ERCP.
# =============================================================================

# ---- Step 0. Environment ------------------------------------------------------
pkgs <- c("metafor", "dplyr", "tidyr", "readr", "stringr", "purrr", "tibble",
          "ggplot2", "patchwork", "scales", "ragg", "openxlsx")
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs)) install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
suppressPackageStartupMessages(invisible(lapply(pkgs, library, character.only = TRUE)))

if (!l10n_info()[["UTF-8"]]) for (loc in c("C.UTF-8", "en_US.UTF-8", "English_United States.utf8"))
  if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", loc)))) break
options(stringsAsFactors = FALSE, dplyr.summarise.inform = FALSE, width = 120)
set.seed(20261119)

IN_FILE <- "maindata.csv"
OUT     <- "claude analysis"
DIR_FIG <- file.path(OUT, "figures")
DIR_TAB <- file.path(OUT, "tables")
for (d in c(OUT, DIR_FIG, DIR_TAB,
            file.path(DIR_FIG, c("1_data_overview", "2_study_forests", "4_pooled_forests",
                                 "5_summary", "6_publication_bias", "7_additional"))))
  dir.create(d, showWarnings = FALSE, recursive = TRUE)

COL_EUS <- "#1F4E79"; COL_ERCP <- "#C55A11"; COL_POOL <- "#B2182B"; COL_GREY <- "grey45"

theme_pub <- function(base = 10) {
  theme_classic(base_size = base, base_family = "sans") +
    theme(axis.text = element_text(colour = "black"),
          axis.line = element_line(linewidth = 0.4), axis.ticks = element_line(linewidth = 0.4),
          plot.title = element_text(face = "bold", size = base + 1),
          plot.caption = element_text(colour = COL_GREY, hjust = 0, size = base - 2),
          strip.background = element_blank(), strip.text = element_text(face = "bold"),
          legend.position = "bottom")
}

# Every base-graphics figure is drawn twice: PNG (ragg, 300 dpi) and PDF (cairo, vector).
save_base <- function(name, dir, width, height, draw) {
  f <- file.path(dir, name)
  ragg::agg_png(paste0(f, ".png"), width = width, height = height, units = "in", res = 300)
  par(family = "sans"); draw(); invisible(dev.off())
  grDevices::cairo_pdf(paste0(f, ".pdf"), width = width, height = height)
  par(family = "sans"); draw(); invisible(dev.off())
}
save_gg <- function(p, name, dir, width, height) {
  f <- file.path(dir, name)
  ggsave(paste0(f, ".png"), p, width = width, height = height, dpi = 300, device = ragg::agg_png)
  ggsave(paste0(f, ".pdf"), p, width = width, height = height, device = grDevices::cairo_pdf)
}
TABLES <- list()                                       # everything also goes into one workbook
save_tab <- function(x, name) {
  readr::write_csv(x, file.path(DIR_TAB, paste0(name, ".csv")), na = "")
  TABLES[[substr(name, 1, 31)]] <<- x
  invisible(x)
}
fmt  <- function(x, d = 2) ifelse(is.na(x), "", formatC(x, format = "f", digits = d))
fmtci <- function(est, lo, hi, d = 2) ifelse(is.na(est), "", sprintf("%s [%s, %s]", fmt(est, d), fmt(lo, d), fmt(hi, d)))
safe_name <- function(x) gsub("^_|_$", "", gsub("_+", "_", gsub("[^A-Za-z0-9]+", "_", x)))
section <- function(x) cat("\n", strrep("=", 78), "\n", x, "\n", strrep("=", 78), "\n", sep = "")

# Which direction is good for the patient. ERCP is the reference arm throughout.
BENEFIT_OUTCOMES <- c("R0 resection", "Technical success", "Clinical success")   # higher = better
NEUTRAL_OUTCOMES <- c("Days from drainage to surgery")                           # neither direction is a benefit
favour_labels <- function(outcome, measure) {
  if (outcome %in% NEUTRAL_OUTCOMES) return(c("Shorter with EUS-CDS", "Longer with EUS-CDS"))
  if (outcome %in% BENEFIT_OUTCOMES) return(c("Favours ERCP", "Favours EUS-CDS"))
  c("Favours EUS-CDS", "Favours ERCP")
}
# Plain-language reading of an estimate from the CI supplied (the protocol HK CI for pooled results).
interpret <- function(outcome, measure, lo, hi) {
  measure <- rep_len(measure, length(outcome))
  null <- ifelse(measure == "RR", 1, 0)
  out <- rep("No clear difference (CI includes no effect)", length(outcome))
  below <- !is.na(hi) & hi < null; above <- !is.na(lo) & lo > null
  for (i in which(below | above)) out[i] <- favour_labels(outcome[i], measure[i])[if (below[i]) 1 else 2]
  out[is.na(lo) | is.na(hi)] <- NA_character_
  out
}

# ---- Step 1. Parse, harmonise and describe ------------------------------------
section("STEP 1  Parse and describe the extraction file")
num <- function(x) suppressWarnings(as.numeric(x))

raw <- read.csv(IN_FILE, check.names = FALSE, na.strings = c("", "NA"), stringsAsFactors = FALSE)
names(raw)[startsWith(names(raw), "Grades_counted")] <- "Grades_counted"
stopifnot(all(c("ES_number", "Study", "Outcome", "Data_type", "Dataset", "Role",
                "Exp_n", "Ctrl_n", "Exp_analysis_value", "Ctrl_analysis_value") %in% names(raw)))

# Exact outcome strings in the file -> analysis outcome. Rows sharing a canonical name are pooled.
OUTCOME_MAP <- tribble(
  ~Outcome,                                                          ~outcome,                                        ~order,
  "CR-POPF grade B/C",                                               "CR-POPF (ISGPS grade B/C)",                      1,
  "Clavien-Dindo >= IIIa",                                           "Major morbidity (Clavien-Dindo >= IIIa)",        2,
  "Perioperative mortality",                                         "Postoperative mortality",                        3,
  "Recurrent biliary obstruction / stent dysfunction before surgery","Stent dysfunction before surgery",               4,
  "Recurrent biliary obstruction / stent dysfunction",               "Stent dysfunction before surgery",               4,
  "Operative time (min)",                                            "Operative time (min)",                           5,
  "Blood loss (mL)",                                                 "Intraoperative blood loss (mL)",                 6,
  "Intraoperative complications",                                    "Intraoperative complications",                   7,
  "R0 resection",                                                    "R0 resection",                                   8,
  "Overall postoperative complications",                             "Any postoperative complication",                 9,
  "Bile leak grade B/C",                                             "Bile leak (grade B/C)",                          10,
  "Chyle leak grade B/C",                                            "Chyle leak (grade B/C)",                         11,
  "Post-pancreatectomy haemorrhage grade B/C",                       "Post-pancreatectomy haemorrhage (grade B/C)",    12,
  "Intra-abdominal infection or collection",                         "Intra-abdominal infection or collection",        13,
  "Surgical site infection",                                         "Surgical site infection",                        14,
  "Delayed gastric emptying grade B/C",                              "Delayed gastric emptying (grade B/C)",           15,
  "Reoperation",                                                     "Reoperation",                                    16,
  "Gastric or digestive fistula",                                    "Gastric or digestive fistula",                   17,
  "Pneumonia",                                                       "Pneumonia",                                      18,
  "ICU admission",                                                   "ICU admission",                                  19,
  "Postoperative reintervention (any)",                              "Postoperative reintervention (any)",             20,
  "Readmission within 30 days",                                      "Readmission",                                    21,
  "Readmission within 90 days",                                      "Readmission",                                    21,
  "Days from drainage to surgery (no neoadjuvant)",                  "Days from drainage to surgery",                  22,
  "Days from drainage to surgery (all patients)",                    "Days from drainage to surgery",                  22,
  "Days from drainage to surgery",                                   "Days from drainage to surgery",                  22,
  "Postoperative length of stay (days)",                             "Postoperative length of stay (days)",            23,
  "Post-drainage pancreatitis",                                      "Post-drainage pancreatitis",                     24,
  "Cholangitis before surgery",                                      "Cholangitis before surgery",                     25,
  "Preoperative (drainage-related) adverse events",                  "Drainage-related adverse events",                26,
  "Technical success",                                               "Technical success",                              27,
  "Clinical success",                                                "Clinical success",                               28,
  "RBC transfusion",                                                 "RBC transfusion",                                29,
  "Overall survival (PDAC, PSM)",                                    "Overall survival",                               30,
  "R0 resection; OS; PFS",                                           "No resected-PD outcome data reported",           98,
  "All surgical outcomes",                                           "No resected-PD outcome data reported",           98,
  "All outcomes",                                                    "No resected-PD outcome data reported",           98)

CATEGORY <- c(setNames(rep("Main", 3), OUTCOME_MAP$outcome[1:3]),
              "Stent dysfunction before surgery" = "Additional: preoperative",
              "Operative time (min)" = "Additional: intraoperative", "Intraoperative blood loss (mL)" = "Additional: intraoperative",
              "Intraoperative complications" = "Additional: intraoperative")
cat_of <- function(o, file_cat) dplyr::case_when(o %in% names(CATEGORY) ~ unname(CATEGORY[o]),
                                                 grepl("^Additional", file_cat) ~ file_cat,
                                                 TRUE ~ "Exploratory (not in amended list)")

dataset_label <- function(x) dplyr::case_when(
  grepl("PSM-matched", x)           ~ "Matched (PSM)",
  grepl("^unmatched", x)            ~ "Unmatched",
  grepl("as-treated, UNMATCHED", x) ~ "As-treated, unmatched",
  grepl("as-treated", x)            ~ "As-treated",
  grepl("^ITT: first-intent", x)    ~ "Intention-to-treat",
  grepl("per attempt", x)           ~ "Per attempt",
  grepl("PD subgroup", x)           ~ "RCT, resected subgroup",
  grepl("whole randomized", x)      ~ "Whole RCT cohort",
  TRUE ~ x)

unmapped <- setdiff(unique(raw$Outcome), OUTCOME_MAP$Outcome)
if (length(unmapped)) cat("Outcome strings without a mapping (kept, not pooled):\n ", paste(unmapped, collapse = "\n  "), "\n")

d <- raw %>%
  left_join(OUTCOME_MAP, by = "Outcome") %>%
  mutate(outcome   = coalesce(outcome, Outcome),
         order     = coalesce(order, 99),
         category  = cat_of(outcome, Protocol_category),
         dataset   = dataset_label(Dataset),
         year      = as.integer(str_extract(Study, "\\d{4}")),
         n1 = num(Exp_n), n2 = num(Ctrl_n),
         # analysis columns already hold events (binary) or converted mean/SD (continuous)
         v1 = num(Exp_analysis_value), v2 = num(Ctrl_analysis_value),
         s1 = num(Exp_analysis_SD),    s2 = num(Ctrl_analysis_SD),
         raw1 = num(Exp_value), raw2 = num(Ctrl_value),
         analysable = Role %in% c("POOL", "SENS", "SINGLE") & Data_type %in% c("binary", "continuous"))

# Data-quality audit: anything a reviewer should look at before trusting a number.
dq <- bind_rows(
  d %>% filter(Statistic == "events", Data_type == "binary", !is.na(Exp_value), is.na(raw1)) %>%
    transmute(ES_number, Study, Outcome, issue = "Exp_value is not numeric",
              detail = sprintf("Exp_value = '%s'; analysis uses Exp_analysis_value = %s", Exp_value, Exp_analysis_value)),
  d %>% filter(Statistic == "events", Data_type == "binary", !is.na(raw1), !is.na(v1), raw1 != v1) %>%
    transmute(ES_number, Study, Outcome, issue = "Exp_value differs from Exp_analysis_value", detail = sprintf("%s vs %s", raw1, v1)),
  d %>% filter(analysable, Data_type == "binary", (v1 > n1) | (v2 > n2)) %>%
    transmute(ES_number, Study, Outcome, issue = "Events exceed denominator", detail = sprintf("%s/%s vs %s/%s", v1, n1, v2, n2)),
  d %>% filter(analysable, Data_type == "binary", v1 == 0 | v2 == 0) %>%
    transmute(ES_number, Study, Outcome, issue = "Zero cell",
              detail = ifelse(v1 == 0 & v2 == 0, "Zero events in both arms: excluded from the RR analysis",
                              "0.5 added to every cell of this 2x2 table for the RR")),
  d %>% filter(analysable, Derived != "no") %>%
    transmute(ES_number, Study, Outcome, issue = "Derived value", detail = paste("Derived:", Derived)),
  d %>% filter(analysable, Data_type == "continuous", Statistic != "mean_sd") %>%
    transmute(ES_number, Study, Outcome, issue = "Converted to mean/SD", detail = Conversion),
  d %>% filter(analysable, (Data_type == "binary" & (is.na(v1) | is.na(v2) | is.na(n1) | is.na(n2))) |
                 (Data_type == "continuous" & (is.na(v1) | is.na(s1) | is.na(v2) | is.na(s2)))) %>%
    transmute(ES_number, Study, Outcome, issue = "Analysable row with missing input", detail = "Row dropped from analysis")
) %>% arrange(ES_number)
save_tab(dq, "1c_data_quality_flags")
cat("\nData-quality flags:\n"); print(as.data.frame(count(dq, issue)), row.names = FALSE)
if (any(dq$issue == "Exp_value is not numeric"))
  cat("\n*** CHECK: non-numeric Exp_value found (see 1c_data_quality_flags.csv). The analysis value column is used instead.\n")

d <- d %>% filter(!(ES_number %in% dq$ES_number[dq$issue == "Analysable row with missing input"]) | !analysable)

role_desc <- c(POOL = "Primary pooled analysis", SENS = "Sensitivity analysis", SINGLE = "Single-study estimate",
               DESC = "Recorded, not analysed", INDIRECT = "Not the protocol population", NODATA = "Not reported")
cat("\nRows by role:\n"); print(table(factor(d$Role, levels = names(role_desc))))

study_overview <- d %>%
  group_by(Study) %>%
  summarise(year = first(year),
            datasets = paste(sort(unique(dataset[analysable])), collapse = "; "),
            max_EUS_CDS_n = suppressWarnings(max(n1[analysable], na.rm = TRUE)),
            max_ERCP_n    = suppressWarnings(max(n2[analysable], na.rm = TRUE)),
            outcomes_primary = n_distinct(outcome[Role == "POOL"]),
            outcomes_any_data = n_distinct(outcome[analysable]),
            rows_not_reported = sum(Role == "NODATA"),
            contributes = ifelse(any(Role == "POOL"), "Primary analysis",
                                 ifelse(any(Role %in% c("SENS", "SINGLE")), "Sensitivity only", "No usable data"))) %>%
  mutate(across(starts_with("max_"), ~ ifelse(is.finite(.x), .x, NA))) %>%
  arrange(year)
save_tab(study_overview, "1a_study_overview")
cat("\nStudies:\n"); print(as.data.frame(study_overview), row.names = FALSE)

availability <- d %>%
  mutate(cell = factor(Role, levels = names(role_desc))) %>%
  group_by(outcome, order, category, Study) %>%
  summarise(role = levels(cell)[min(as.integer(cell))]) %>% ungroup()
avail_wide <- availability %>% select(-order) %>%
  pivot_wider(names_from = Study, values_from = role, values_fill = "") %>%
  left_join(distinct(availability, outcome, order), by = "outcome") %>% arrange(order) %>% select(-order)
save_tab(avail_wide, "1b_outcome_by_study_availability")

# Coverage heatmap: best role per study x outcome.
study_levels <- study_overview$Study
p_cov <- availability %>%
  mutate(role = factor(role_desc[role], levels = role_desc),
         Study = factor(Study, levels = study_levels),
         outcome = reorder(outcome, -order)) %>%
  ggplot(aes(Study, outcome, fill = role)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  scale_fill_manual(values = c("Primary pooled analysis" = "#1F4E79", "Sensitivity analysis" = "#6BAED6",
                               "Single-study estimate" = "#9ECAE1", "Recorded, not analysed" = "#D9D9D9",
                               "Not the protocol population" = "#FDD0A2", "Not reported" = "#F7F7F7"),
                    drop = FALSE, name = NULL) +
  scale_x_discrete(position = "top") +
  labs(x = NULL, y = NULL, title = "Outcome data available from each study",
       caption = "Cell shows the most usable data a study provides for the outcome.\n'Not the protocol population': whole RCT cohorts in which most patients were never resected.") +
  theme_pub(9) + theme(axis.text.x = element_text(angle = 30, hjust = 0), axis.line = element_blank(),
                       axis.ticks = element_blank(), legend.key.size = unit(0.35, "cm")) +
  guides(fill = guide_legend(nrow = 2))
save_gg(p_cov, "Fig1_outcome_coverage", file.path(DIR_FIG, "1_data_overview"), 8.5, 8)

# ---- Effect sizes for every analysable row -------------------------------------
an <- d %>% filter(analysable)
es_bin <- an %>% filter(Data_type == "binary") %>%
  { escalc("RR", ai = v1, n1i = n1, ci = v2, n2i = n2, add = 0.5, to = "only0", drop00 = TRUE, data = ., slab = Study) } %>%
  mutate(measure = "RR")
es_con <- an %>% filter(Data_type == "continuous") %>%
  { escalc("MD", m1i = v1, sd1i = s1, n1i = n1, m2i = v2, sd2i = s2, n2i = n2, data = ., slab = Study) } %>%
  mutate(measure = "MD")
es_smd <- an %>% filter(Data_type == "continuous") %>%
  { escalc("SMD", m1i = v1, sd1i = s1, n1i = n1, m2i = v2, sd2i = s2, n2i = n2, data = .) } %>%
  transmute(ES_number, smd = as.numeric(yi), smd_v = as.numeric(vi))
es <- bind_rows(as.data.frame(es_bin), as.data.frame(es_con)) %>%
  mutate(yi = as.numeric(yi), vi = as.numeric(vi), sei = sqrt(vi),
         ci.lb = yi - qnorm(.975) * sei, ci.ub = yi + qnorm(.975) * sei,
         est_nat = ifelse(measure == "RR", exp(yi), yi),
         lo_nat  = ifelse(measure == "RR", exp(ci.lb), ci.lb),
         hi_nat  = ifelse(measure == "RR", exp(ci.ub), ci.ub),
         arm1 = ifelse(measure == "RR", sprintf("%d/%d", as.integer(v1), as.integer(n1)), sprintf("%.1f (%.1f), %d", v1, s1, as.integer(n1))),
         arm2 = ifelse(measure == "RR", sprintf("%d/%d", as.integer(v2), as.integer(n2)), sprintf("%.1f (%.1f), %d", v2, s2, as.integer(n2)))) %>%
  left_join(es_smd, by = "ES_number") %>%
  filter(!is.na(yi)) %>%                                         # double-zero tables dropped by escalc
  mutate(favours = interpret(outcome, measure, lo_nat, hi_nat))

save_tab(es %>% arrange(order, year) %>%
           transmute(ES_number, Study, outcome, category, dataset, Role, measure,
                     EUS_CDS = arm1, ERCP_reference = arm2, estimate = round(est_nat, 3), ci_low = round(lo_nat, 3), ci_high = round(hi_nat, 3),
                     interpretation = favours),
         "2a_individual_effect_sizes")

# ---- Step 2. Per-study data and forest plots ----------------------------------
section("STEP 2  Individual study results")

study_forest_binary <- function(x, study) {
  x <- x %>% arrange(order, dataset)
  k <- nrow(x); lims <- range(c(x$ci.lb, x$ci.ub))
  alim <- log(c(min(0.02, exp(lims[1])), max(10, exp(lims[2]))))
  alim <- c(max(alim[1], log(0.01)), min(alim[2], log(50)))
  at   <- log(c(0.01, 0.05, 0.1, 0.25, 0.5, 1, 2, 4, 10, 50)); at <- at[at >= alim[1] - 1e-9 & at <= alim[2] + 1e-9]
  w <- diff(alim); xl <- c(alim[1] - 3.6 * w, alim[2] + 0.75 * w)
  ipos <- xl[1] + w * c(1.3, 2.1, 2.5, 2.9)
  draw <- function() {
    par(mar = c(5.5, 0.5, 1.5, 0.5))
    forest(x$yi, x$vi, slab = x$outcome, atransf = exp, at = at, alim = alim, xlim = xl,
           ilab = cbind(x$dataset, x$arm1, x$arm2, sub(" \\(CI.*", "", x$favours)), ilab.xpos = ipos, ilab.pos = 4,
           header = c("Outcome", "Risk ratio [95% CI]"), refline = 0, cex = 0.72, psize = 1, pch = 15,
           xlab = "Risk ratio, EUS-CDS vs ERCP (log scale)", rows = rev(seq_len(k)), ylim = c(-1, k + 3), efac = c(0, 1))
    text(ipos, k + 2, c("Dataset", "EUS-CDS n/N", "ERCP n/N", "Interpretation"), pos = 4, font = 2, cex = 0.72)
    mtext("Lower with EUS-CDS", side = 1, line = 3.6, at = -w * 0.02, adj = 1, cex = 0.6, col = COL_GREY)
    mtext("Higher with EUS-CDS", side = 1, line = 3.6, at = w * 0.02, adj = 0, cex = 0.6, col = COL_GREY)
    mtext("ERCP = reference. Interpretation uses the 95% CI and each outcome's clinical direction (higher R0 / success rates favour that arm).",
          side = 1, line = 4.6, adj = 0, at = xl[1], cex = 0.55, col = COL_GREY)
    mtext(sprintf("%s: binary outcomes", study), side = 3, line = 0.2, adj = 0, font = 2, cex = 0.85)
  }
  save_base(paste0(safe_name(study), "_binary"), file.path(DIR_FIG, "2_study_forests"), 13, 1.9 + 0.26 * k, draw)
}
study_forest_continuous <- function(x, study) {
  x <- x %>% arrange(order, dataset); k <- nrow(x)
  lims <- range(c(x$smd - 1.96 * sqrt(x$smd_v), x$smd + 1.96 * sqrt(x$smd_v)))
  alim <- c(floor(min(-1, lims[1]) * 2) / 2, ceiling(max(1, lims[2]) * 2) / 2); w <- diff(alim)
  xl <- c(alim[1] - 3.6 * w, alim[2] + 0.75 * w)
  draw <- function() {
    par(mar = c(5, 0.5, 1.5, 0.5))
    forest(x$smd, x$smd_v, slab = x$outcome, alim = alim, xlim = xl, at = seq(alim[1], alim[2], by = 0.5),
           ilab = cbind(x$dataset, x$arm1, x$arm2, fmtci(x$est_nat, x$lo_nat, x$hi_nat, 1)),
           ilab.xpos = xl[1] + w * c(1.15, 1.85, 2.4, 2.95), ilab.pos = 4,
           header = c("Outcome", "SMD [95% CI]"), refline = 0, cex = 0.7, pch = 15,
           xlab = "Standardised mean difference, EUS-CDS vs ERCP (Hedges' g)", rows = rev(seq_len(k)), ylim = c(-1, k + 3))
    text(xl[1] + w * c(1.15, 1.85, 2.4, 2.95), k + 2,
         c("Dataset", "EUS-CDS mean (SD), n", "ERCP mean (SD), n", "MD [95% CI]") |> sub(pattern = " mean", replacement = "\nmean"), pos = 4, font = 2, cex = 0.7)
    mtext("Lower with EUS-CDS", side = 1, line = 3.6, at = -w * 0.02, adj = 1, cex = 0.6, col = COL_GREY)
    mtext("Higher with EUS-CDS", side = 1, line = 3.6, at = w * 0.02, adj = 0, cex = 0.6, col = COL_GREY)
    mtext(sprintf("%s: continuous outcomes", study), side = 3, line = 0.2, adj = 0, font = 2, cex = 0.85)
  }
  save_base(paste0(safe_name(study), "_continuous"), file.path(DIR_FIG, "2_study_forests"), 12.5, 1.6 + 0.26 * k, draw)
}
for (s in unique(es$Study)) {
  xs <- es %>% filter(Study == s) %>%
    mutate(dataset = ifelse(Role == "SENS" & Statistic == "median_iqr" & grepl("Matched", dataset), "PSM, median/IQR", dataset),
           dataset = ifelse(Role == "SENS", paste0(dataset, " (sens.)"), dataset),
           dataset = ifelse(Role == "SENS" & grepl("grade 3-4 only", Comments, ignore.case = TRUE),
                            "Deaths excluded (sens.)", dataset))
  if (any(xs$measure == "RR")) study_forest_binary(xs %>% filter(measure == "RR"), s)
  if (any(xs$measure == "MD")) study_forest_continuous(xs %>% filter(measure == "MD"), s)
  cat(sprintf("  %-22s %2d binary, %2d continuous effect sizes plotted\n", s, sum(xs$measure == "RR"), sum(xs$measure == "MD")))
}

# ---- Step 3. Assemble analysis sets per outcome --------------------------------
section("STEP 3  Analysis sets per outcome")
# Primary set: Role == POOL (one row per study). SINGLE = only one study, reported unpooled.
# Every SENS row defines one sensitivity scenario: it replaces that study's POOL row, or is added if the study has none.
primary <- es %>% filter(Role %in% c("POOL", "SINGLE"))
stopifnot(!any(duplicated(primary[, c("outcome", "Study")])))
sets <- primary %>% group_by(outcome, order, category, measure) %>%
  summarise(k = n_distinct(Study), studies = paste(Study, collapse = "; "),
            datasets = paste(sprintf("%s (%s)", Study, dataset), collapse = "; ")) %>%
  ungroup() %>% arrange(order)
save_tab(sets, "3a_analysis_sets")
print(as.data.frame(sets %>% select(outcome, measure, k, studies)), row.names = FALSE)

scenarios <- list()
for (o in unique(es$outcome)) {
  base_o <- primary %>% filter(outcome == o)
  for (i in which(es$outcome == o & es$Role == "SENS")) {
    r <- es[i, ]
    rows <- bind_rows(base_o %>% filter(Study != r$Study), r)
    lab  <- if (r$Study %in% base_o$Study) sprintf("%s: %s data", r$Study, r$dataset) else sprintf("Adding %s (%s)", r$Study, r$dataset)
    if (grepl("grade 3-4 only", r$Comments, ignore.case = TRUE)) lab <- sprintf("%s: grade III-IV only (deaths excluded)", r$Study)
    if (r$Statistic == "median_iqr" && any(base_o$Study == r$Study & base_o$Statistic == "mean_ci"))
      lab <- sprintf("%s: median/IQR converted instead of reported mean", r$Study)
    if (grepl("all patients", r$Outcome)) lab <- sprintf("Adding %s (all patients, incl. neoadjuvant)", r$Study)
    scenarios[[length(scenarios) + 1]] <- list(outcome = o, label = lab, rows = rows)
  }
}

# Protocol prefers 90-day mortality; only Belfil 2026 reports a 90-day window.
mort_90 <- primary %>% filter(outcome == "Postoperative mortality", Study == "Belfil 2026")
if (nrow(mort_90)) scenarios[[length(scenarios) + 1]] <- list(outcome = "Postoperative mortality", label = "90-day mortality only (Belfil 2026)", rows = mort_90)

# ---- Step 4. Pooled analysis (protocol model) ----------------------------------
section("STEP 4  Pooled random-effects analyses")
PRIMARY_TEST <- "adhoc"   # "knha" = unmodified Hartung-Knapp
fit_re <- function(x, test = PRIMARY_TEST, method = "REML") {
  ctrl <- list(stepadj = 0.5, maxiter = 1000)
  out <- tryCatch(rma(yi, vi, data = x, method = method, test = test, control = ctrl, slab = Study),
                  error = function(e) tryCatch(rma(yi, vi, data = x, method = "PM", test = test, slab = Study),
                                               error = function(e) NULL))
  out
}
tr <- function(m) if (m == "RR") exp else identity

pool_one <- function(x, label = "Primary") {
  k <- nrow(x); m <- x$measure[1]; f <- tr(m)
  base <- tibble(outcome = x$outcome[1], analysis = label, measure = m, k = k,
                 n_EUS_CDS = sum(x$n1), n_ERCP = sum(x$n2),
                 events_EUS_CDS = if (m == "RR") sum(x$v1) else NA, events_ERCP = if (m == "RR") sum(x$v2) else NA)
  if (k == 1)
    return(base %>% mutate(model = "Single study", est = x$est_nat, lo = x$lo_nat, hi = x$hi_nat,
                           lo_wald = x$lo_nat, hi_wald = x$hi_nat, p = 2 * pnorm(-abs(x$yi / x$sei)),
                           tau2 = NA, I2 = NA, Q = NA, pQ = NA, pi_lo = NA, pi_hi = NA))
  hk <- fit_re(x); wz <- fit_re(x, "z"); hk0 <- fit_re(x, "knha")
  pr <- predict(hk)
  base %>% mutate(model = sprintf("RE (%s%s), modified Hartung-Knapp", hk$method, ifelse(hk$method == "REML", "", "; REML did not converge")),
                  est = f(hk$b[1]), lo = f(hk$ci.lb), hi = f(hk$ci.ub),
                  lo_wald = f(wz$ci.lb), hi_wald = f(wz$ci.ub), p = hk$pval,
                  tau2 = hk$tau2, I2 = hk$I2, Q = hk$QE, pQ = hk$QEp,
                  pi_lo = if (k >= 3) f(pr$pi.lb) else NA, pi_hi = if (k >= 3) f(pr$pi.ub) else NA,
                  lo_hk0 = f(hk0$ci.lb), hi_hk0 = f(hk0$ci.ub),
                  hk_narrower_than_wald = (hk0$ci.ub - hk0$ci.lb) < (wz$ci.ub - wz$ci.lb))
}

res_primary <- primary %>% group_split(outcome) %>% map_dfr(pool_one) %>%
  left_join(distinct(primary, outcome, order, category), by = "outcome") %>% arrange(order)
res_primary_out <- res_primary %>%
  transmute(category, outcome, measure, k, model, events_EUS_CDS, n_EUS_CDS, events_ERCP, n_ERCP,
            estimate = round(est, 3), modHK_CI = fmtci(est, lo, hi, 3), Wald_CI = fmtci(est, lo_wald, hi_wald, 3),
            HK_unmodified_CI = fmtci(est, lo_hk0, hi_hk0, 3), p_value = signif(p, 3), tau2 = round(tau2, 4), I2_pct = round(I2, 1), Q = round(Q, 2), p_Q = signif(pQ, 3),
            PI_95 = ifelse(is.na(pi_lo), "", fmtci(est, pi_lo, pi_hi, 3) %>% sub("^[^ ]+ ", "", .)),
            interpretation_HK = interpret(outcome, measure, lo, hi),
            interpretation_Wald = interpret(outcome, measure, lo_wald, hi_wald),
            note = ifelse(coalesce(hk_narrower_than_wald, FALSE),
                          "Unmodified HK CI narrower than Wald CI; the ad hoc correction was applied", ""))
save_tab(res_primary_out, "4a_pooled_results_primary")
print(as.data.frame(res_primary_out %>% select(outcome, k, modHK_CI, I2_pct, interpretation_HK)), row.names = FALSE)

pooled_forest <- function(x, name) {
  x <- x %>% arrange(year); k <- nrow(x); m <- x$measure[1]; isRR <- m == "RR"
  res <- fit_re(x); if (is.null(res)) return(invisible())
  wz <- fit_re(x, "z")
  lims <- range(c(x$ci.lb, x$ci.ub, res$ci.lb, res$ci.ub))
  if (isRR) {
    alim <- log(c(min(0.1, exp(lims[1])), max(10, exp(lims[2])))); alim <- c(max(alim[1], log(0.01)), min(alim[2], log(100)))
    at <- log(c(0.01, 0.05, 0.1, 0.25, 0.5, 1, 2, 4, 10, 25, 100)); at <- at[at >= alim[1] - 1e-9 & at <= alim[2] + 1e-9]
  } else {
    pr <- pretty(c(lims, 0), n = 6); alim <- range(pr); at <- pr
  }
  w <- diff(alim); xl <- c(alim[1] - (if (isRR) 2.4 else 2.75) * w, alim[2] + 0.95 * w)
  ip <- xl[1] + w * (if (isRR) c(0.62, 1.32, 1.82) else c(0.52, 1.25, 1.95))
  het <- sprintf("Heterogeneity: tau² = %.3f; I² = %.0f%%; Q = %.2f (df = %d, p = %s)",
                 res$tau2, res$I2, res$QE, k - 1, format.pval(res$QEp, digits = 2, eps = 0.001))
  wald <- sprintf("Wald 95%% CI: %s", sub("^[^ ]+ ", "", fmtci(tr(m)(wz$b[1]), tr(m)(wz$ci.lb), tr(m)(wz$ci.ub))))
  draw <- function() {
    par(mar = c(5.2, 0.5, 2.8, 0.5))
    forest(res, atransf = if (isRR) exp else NULL, at = at, alim = alim, xlim = xl,
           ilab = cbind(x$dataset, x$arm1, x$arm2), ilab.xpos = ip, ilab.pos = 4,
           slab = x$Study, showweights = TRUE, addpred = k >= 3, header = c("Study", sprintf("Weight   %s [95%% CI]", m)),
           mlab = "Random effects (REML, modified Hartung-Knapp)", refline = if (isRR) 0 else 0,
           xlab = if (isRR) "Risk ratio, EUS-CDS vs ERCP (log scale)" else sprintf("Mean difference, EUS-CDS minus ERCP (%s)", sub(".*\\((.*)\\)$", "\\1", x$outcome[1])),
           cex = 0.78, pch = 15, colout = COL_EUS, col = COL_POOL, border = COL_POOL,
           ylim = c(-2.6, k + 3))
    text(ip, k + 2, c("Dataset", ifelse(isRR, "EUS-CDS n/N", "EUS-CDS mean (SD), n"), ifelse(isRR, "ERCP n/N", "ERCP mean (SD), n")),
         pos = 4, font = 2, cex = 0.78)
    text(xl[1], -1.75, het, pos = 4, cex = 0.66)
    text(xl[1], -2.35, paste0(wald, if (k >= 3) "; dotted line = 95% prediction interval" else "; prediction interval needs k >= 3"), pos = 4, cex = 0.66)
    lab <- favour_labels(x$outcome[1], m)
    mtext(lab[1], side = 1, line = 3.9, at = -w * 0.02, adj = 1, cex = 0.62, col = COL_GREY)
    mtext(lab[2], side = 1, line = 3.9, at =  w * 0.02, adj = 0, cex = 0.62, col = COL_GREY)
    mtext(x$outcome[1], side = 3, line = 1.4, adj = 0, font = 2, cex = 0.95)
    mtext(sprintf("EUS-CDS vs ERCP (reference). Pooled result: %s", interpret(x$outcome[1], m, tr(m)(res$ci.lb), tr(m)(res$ci.ub))),
          side = 3, line = 0.4, adj = 0, cex = 0.7, col = COL_GREY)
  }
  save_base(name, file.path(DIR_FIG, "4_pooled_forests"), 11, 2.9 + 0.32 * k, draw)
}
for (o in unique(primary$outcome[duplicated(primary$outcome)])) {
  x <- primary %>% filter(outcome == o)
  ord <- unique(x$order)
  pooled_forest(x, sprintf("Fig4_%02d_%s", ord, safe_name(o)))
}
cat("  Forest plots written for", sum(res_primary$k >= 2), "pooled outcomes\n")

# ---- Step 5. Summary figures and absolute effects ------------------------------
section("STEP 5  Summary of results")
summ_rr <- res_primary %>% filter(measure == "RR") %>%
  mutate(label = factor(outcome, levels = rev(outcome)),
         cat2  = factor(ifelse(category == "Main", "Main outcomes",
                               ifelse(grepl("^Additional", category), "Additional outcomes", "Exploratory outcomes")),
                        levels = c("Main outcomes", "Additional outcomes", "Exploratory outcomes")),
         txt_l = sprintf("%d", k),
         txt_n = ifelse(is.na(events_EUS_CDS), "", sprintf("%d/%d   %d/%d", events_EUS_CDS, n_EUS_CDS, events_ERCP, n_ERCP)),
         txt_r = sprintf("%s  %s", fmtci(est, lo, hi), ifelse(is.na(I2), "", sprintf("%.0f%%", I2))),
         txt_f = sub(" \\(CI.*", "", interpret(outcome, measure, lo, hi)),
         outcome_lab = ifelse(outcome %in% BENEFIT_OUTCOMES, paste0(outcome, "\u2020"), outcome),
         lo_plot = pmax(lo, 0.02), hi_plot = pmin(hi, 50),
         clipped = lo < 0.02 | hi > 50)

panel_text <- function(df, var, title, hjust = 0) {
  ggplot(df, aes(y = label)) + geom_text(aes(x = ifelse(hjust == 0 & var == "outcome_lab", 0.07, hjust), label = .data[[var]]), hjust = hjust, size = 2.9) +
    facet_grid(cat2 ~ ., scales = "free_y", space = "free_y") +
    scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + labs(x = NULL, y = NULL, title = title) +
    theme_void(base_size = 9) +
    theme(plot.title = element_text(face = "bold", size = 8.5, hjust = hjust, margin = margin(l = if (var == "outcome_lab") 14 else 0)), strip.text = element_blank(),
          panel.spacing = unit(0.6, "lines"), plot.margin = margin(2, 2, 2, 2))
}
p_forest <- ggplot(summ_rr, aes(y = label, x = est)) +
  geom_vline(xintercept = 1, linetype = 2, colour = COL_GREY, linewidth = 0.4) +
  geom_errorbarh(aes(xmin = lo_plot, xmax = hi_plot), height = 0.25, linewidth = 0.5, colour = COL_EUS) +
  geom_point(aes(shape = k >= 2), size = 2.6, colour = COL_EUS, fill = COL_EUS) +
  geom_text(data = filter(summ_rr, clipped), aes(x = ifelse(hi > 50, 50, 0.02), label = ifelse(hi > 50, "▶", "◀")),
            size = 2.4, colour = COL_EUS) +
  scale_shape_manual(values = c(`TRUE` = 18, `FALSE` = 15), labels = c(`TRUE` = "Pooled (k >= 2)", `FALSE` = "Single study"), name = NULL) +
  scale_x_log10(breaks = c(0.05, 0.1, 0.25, 0.5, 1, 2, 4, 10, 25), labels = c("0.05", "0.1", "0.25", "0.5", "1", "2", "4", "10", "25")) +
  coord_cartesian(xlim = c(0.02, 50)) +
  facet_grid(cat2 ~ ., scales = "free_y", space = "free_y") +
  labs(x = "Risk ratio, EUS-CDS vs ERCP (reference), log scale\n\u2190 fewer events with EUS-CDS          more events with EUS-CDS \u2192", y = NULL) +
  theme_pub(9) + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), axis.line.y = element_blank(),
                       strip.text.y = element_blank(), panel.spacing = unit(0.6, "lines"),
                       legend.position = "bottom")
p_sum <- (panel_text(summ_rr, "outcome_lab", "Outcome") + facet_grid(cat2 ~ ., scales = "free_y", space = "free_y", switch = "y") +
            theme(strip.text.y.left = element_text(angle = 90, face = "bold", size = 8), strip.placement = "outside")) + panel_text(summ_rr, "txt_l", "k", 0.5) +
  panel_text(summ_rr, "txt_n", "EUS-CDS   ERCP\nevents/N", 0) + p_forest + panel_text(summ_rr, "txt_r", "RR [mHK 95% CI]   I\u00b2") + panel_text(summ_rr, "txt_f", "Interpretation") +
  plot_layout(widths = c(3.4, 0.35, 1.7, 3.6, 2.2, 1.7)) +
  plot_annotation(title = "Summary of pooled binary outcomes",
                  caption = "ERCP is the reference (standard treatment). RR < 1 favours EUS-CDS, except for outcomes marked \u2020 (R0 resection, technical and clinical success), where RR > 1 favours EUS-CDS.\nRandom-effects (REML) with modified Hartung-Knapp 95% CI; single-study outcomes with their Wald CI. Arrows: CI truncated at the axis limit. With 2 studies the HK CI uses t(1) and is very wide;\nWald CIs are in 4a_pooled_results_primary.csv. Interpretation is based on the modified HK CI.",
                  theme = theme(plot.title = element_text(face = "bold", size = 11), plot.caption = element_text(size = 7, colour = COL_GREY, hjust = 0)))
save_gg(p_sum, "Fig5a_summary_binary_outcomes", file.path(DIR_FIG, "5_summary"), 15, 0.32 * nrow(summ_rr) + 2.6)

summ_md <- res_primary %>% filter(measure == "MD") %>%
  left_join(primary %>% select(outcome, Study, est_nat, lo_nat, hi_nat, dataset), by = "outcome", relationship = "many-to-many") %>%
  mutate(outcome = sprintf("%s\n%s", outcome, sub(" \\(CI.*", "", interpret(outcome, measure, lo, hi))))
p_md <- ggplot(summ_md, aes(y = Study)) +
  geom_vline(xintercept = 0, linetype = 2, colour = COL_GREY, linewidth = 0.4) +
  geom_errorbarh(aes(xmin = lo_nat, xmax = hi_nat), height = 0.2, colour = COL_GREY, linewidth = 0.5) +
  geom_point(aes(x = est_nat), shape = 15, size = 2.2, colour = COL_EUS) +
  geom_errorbarh(data = distinct(summ_md, outcome, est, lo, hi, k), aes(y = "Pooled", xmin = pmax(lo, -500), xmax = pmin(hi, 500)),
                 height = 0.25, colour = COL_POOL, linewidth = 0.7, inherit.aes = FALSE) +
  geom_point(data = distinct(summ_md, outcome, est, k), aes(y = "Pooled", x = est), shape = 18, size = 3.4, colour = COL_POOL, inherit.aes = FALSE) +
  facet_wrap(~ outcome, scales = "free", ncol = 2) +
  scale_y_discrete(limits = function(l) c("Pooled", setdiff(sort(l, decreasing = TRUE), "Pooled"))) +
  labs(x = "Mean difference, EUS-CDS minus ERCP (outcome units); negative = lower with EUS-CDS", y = NULL,
       title = "Continuous outcomes: study estimates and pooled mean difference",
       caption = "ERCP is the reference. Lower operative time, blood loss and length of stay favour EUS-CDS; days to surgery is descriptive.\nRed: random-effects pooled MD with modified Hartung-Knapp 95% CI (truncated at +/-500 units where wider). Grey: individual studies (Wald 95% CI).\nMedians/IQR converted to mean/SD (Luo 2018; Wan 2014).") +
  theme_pub(9)
save_gg(p_md, "Fig5b_summary_continuous_outcomes", file.path(DIR_FIG, "5_summary"), 9, 6)

# Absolute effects (GRADE summary-of-findings style): assumed ERCP risk = pooled ERCP risk across studies.
sof <- res_primary %>% filter(measure == "RR", !is.na(events_ERCP)) %>%
  mutate(assumed_risk_ERCP_per1000 = 1000 * events_ERCP / n_ERCP,
         corresponding_EUS_per1000 = assumed_risk_ERCP_per1000 * est,
         diff_per1000 = corresponding_EUS_per1000 - assumed_risk_ERCP_per1000,
         diff_lo = assumed_risk_ERCP_per1000 * (lo - 1), diff_hi = assumed_risk_ERCP_per1000 * (hi - 1)) %>%
  transmute(category, outcome, k, participants = n_EUS_CDS + n_ERCP,
            RR_HK = fmtci(est, lo, hi),
            `ERCP (reference) risk per 1000` = round(assumed_risk_ERCP_per1000),
            `EUS-CDS risk per 1000` = round(corresponding_EUS_per1000),
            `Difference per 1000 [HK 95% CI]` = sprintf("%+.0f [%+.0f, %+.0f]", diff_per1000, pmax(diff_lo, -1000), pmin(diff_hi, 1000 - assumed_risk_ERCP_per1000)),
            Interpretation = interpret(outcome, "RR", lo, hi),
            `Certainty (GRADE)` = "To be rated by reviewers")
save_tab(sof, "5a_summary_of_findings")
print(as.data.frame(sof %>% select(outcome, RR_HK, `Difference per 1000 [HK 95% CI]`)), row.names = FALSE)

# ---- Step 6. Publication bias / small-study effects -----------------------------
section("STEP 6  Small-study effects")
pb <- res_primary %>% filter(k >= 2) %>%
  transmute(outcome, k,
            `Egger regression` = ifelse(k >= 10, "performed", "not performed (k < 10; Cochrane Handbook 13.3.5.4)"),
            `Funnel plot` = ifelse(k >= 3, "drawn (descriptive only)", "not drawn (k < 3)"))
pb$egger_p <- NA_real_
for (i in which(pb$k >= 10)) {
  x <- primary %>% filter(outcome == pb$outcome[i])
  pb$egger_p[i] <- regtest(fit_re(x, "z"), model = "rma", predictor = "sei")$pval
}
save_tab(pb, "6a_small_study_effects")
fun_out <- res_primary %>% filter(k >= 3) %>% pull(outcome)
if (length(fun_out)) {
  nc <- min(3, length(fun_out)); nr <- ceiling((length(fun_out) + 1) / nc)   # +1 panel for the legend
  draw <- function() {
    par(mfrow = c(nr, nc), mar = c(4, 4, 2.2, 1), mgp = c(2.3, 0.7, 0), cex = 0.8)
    for (o in fun_out) {
      x <- primary %>% filter(outcome == o); r <- fit_re(x, "z")
      funnel(r, level = c(90, 95, 99), shade = c("white", "grey85", "grey70"), refline = 0, legend = FALSE,
             atransf = if (x$measure[1] == "RR") exp else NULL, pch = 19, col = COL_EUS, digits = c(2, 2),
             at = if (x$measure[1] == "RR") log(c(0.05, 0.1, 0.25, 0.5, 1, 2, 4, 10, 20)) else NULL,
             xlab = if (x$measure[1] == "RR") "Risk ratio, EUS-CDS vs ERCP (log scale)" else "Mean difference, EUS-CDS minus ERCP", back = "white")
      abline(v = r$b[1], lty = 2, col = COL_POOL)
      title(main = o, cex.main = 0.85, font.main = 2, adj = 0)
    }
    plot.new(); legend("center", fill = c("white", "grey85", "grey70"), border = "grey40",
                       legend = c("p > 0.10", "0.05 < p < 0.10", "0.01 < p < 0.05"), title = "Contour (two-sided p)", bty = "n", cex = 0.8)
  }
  save_base("Fig6_contour_funnel_plots", file.path(DIR_FIG, "6_publication_bias"), 3.6 * nc, 3.3 * ceiling((length(fun_out) + 1) / nc), draw)
}
cat("  Egger test not run for any outcome: maximum k =", max(res_primary$k), "(threshold 10).\n")

# ---- Step 7. Additional analyses ------------------------------------------------
section("STEP 7  Sensitivity and robustness analyses")

# 7a. Alternative datasets (matched vs unmatched, ITT vs as-treated, conversions) and leave-one-out.
sens <- map_dfr(scenarios, ~ pool_one(.x$rows, .x$label))
loo <- primary %>% group_by(outcome) %>% filter(n() >= 3) %>% group_split() %>%
  map_dfr(function(x) map_dfr(unique(x$Study), ~ pool_one(filter(x, Study != .x), paste("Leave out", .x))))
sens_all <- bind_rows(res_primary %>% mutate(analysis = "Primary analysis"), sens, loo) %>%
  group_by(outcome) %>% mutate(order = first(na.omit(order))) %>% ungroup() %>%
  left_join(distinct(primary, outcome, category), by = "outcome", suffix = c("", ".y")) %>%
  mutate(category = coalesce(category, category.y)) %>% select(-category.y) %>%
  filter(outcome %in% res_primary$outcome) %>% arrange(order)
save_tab(sens_all %>% transmute(outcome, analysis, measure, k, estimate = round(est, 3), modHK_CI = fmtci(est, lo, hi, 3),
                                Wald_CI = fmtci(est, lo_wald, hi_wald, 3), I2_pct = round(I2, 1),
                                interpretation_HK = interpret(outcome, measure, lo, hi)),
         "7a_sensitivity_and_leave_one_out")

# 7b. Estimator and CI-method comparison: is the conclusion an artefact of the model choice?
est_cmp <- primary %>% group_by(outcome) %>% filter(n() >= 2) %>% group_split() %>% map_dfr(function(x) {
  m <- x$measure[1]; f <- tr(m)
  fits <- list(`REML + modified HK (primary)`    = fit_re(x, "adhoc"),
               `REML + Hartung-Knapp, unmodified`= fit_re(x, "knha"),
               `REML + Wald`                     = fit_re(x, "z"),
               `DerSimonian-Laird + Wald`        = fit_re(x, "z", "DL"),
               `Common effect (inverse variance)`= tryCatch(rma(yi, vi, data = x, method = "EE"), error = function(e) NULL))
  out <- imap_dfr(fits, ~ if (is.null(.x)) NULL else tibble(method = .y, est = f(.x$b[1]), lo = f(.x$ci.lb), hi = f(.x$ci.ub)))
  if (m == "RR") {
    mh <- tryCatch(rma.mh(measure = "RR", ai = x$v1, n1i = x$n1, ci = x$v2, n2i = x$n2, add = 0.5, to = "only0"), error = function(e) NULL)
    if (!is.null(mh)) out <- bind_rows(out, tibble(method = "Mantel-Haenszel (common effect)", est = exp(mh$b[1]), lo = exp(mh$ci.lb), hi = exp(mh$ci.ub)))
  }
  out %>% mutate(outcome = x$outcome[1], measure = m, k = nrow(x))
}) %>% left_join(distinct(res_primary, outcome, order), by = "outcome") %>% arrange(order)
save_tab(est_cmp %>% transmute(outcome, k, method, estimate = round(est, 3), CI = fmtci(est, lo, hi, 3)), "7b_model_comparison")

robust_plot <- function(df, measure, file, title) {
  df <- df %>% filter(measure == !!measure) %>% group_by(outcome) %>% filter(n() > 1) %>% ungroup() %>%
    mutate(outcome = factor(outcome, levels = unique(outcome)),
           analysis = ifelse(analysis == "Primary analysis", "Primary analysis", analysis))
  if (!nrow(df)) return(invisible())
  isRR <- measure == "RR"
  lim <- if (isRR) c(0.02, 50) else NULL
  p <- ggplot(df, aes(x = est, y = reorder(analysis, desc(analysis == "Primary analysis")))) +
    geom_vline(xintercept = if (isRR) 1 else 0, linetype = 2, colour = COL_GREY, linewidth = 0.4) +
    geom_errorbarh(aes(xmin = if (isRR) pmax(lo, 0.02) else lo, xmax = if (isRR) pmin(hi, 50) else hi,
                       colour = analysis == "Primary analysis"), height = 0.2, linewidth = 0.5) +
    geom_point(aes(colour = analysis == "Primary analysis", shape = analysis == "Primary analysis"), size = 2) +
    scale_colour_manual(values = c(`TRUE` = COL_POOL, `FALSE` = COL_EUS), guide = "none") +
    scale_shape_manual(values = c(`TRUE` = 18, `FALSE` = 16), guide = "none") +
    facet_wrap(~ outcome, scales = if (isRR) "free_y" else "free", ncol = 2) +
    labs(x = if (isRR) "Risk ratio, EUS-CDS vs ERCP (log scale); RR < 1 = fewer events with EUS-CDS. HK 95% CI truncated to 0.02-50"
         else "Mean difference, EUS-CDS minus ERCP (outcome units); negative = lower with EUS-CDS", y = NULL, title = title) +
    theme_pub(8)
  if (isRR) p <- p + scale_x_log10(breaks = c(0.05, 0.25, 1, 4, 25), labels = c("0.05", "0.25", "1", "4", "25")) + coord_cartesian(xlim = lim)
  n_out <- n_distinct(df$outcome); h <- 1.3 + 0.95 * ceiling(n_out / 2) + 0.12 * nrow(df) / 2
  save_gg(p, file, file.path(DIR_FIG, "7_additional"), 11, min(h, 22))
}
robust_plot(sens_all, "RR", "Fig7a_sensitivity_binary", "Sensitivity and leave-one-out analyses: binary outcomes")
robust_plot(sens_all, "MD", "Fig7b_sensitivity_continuous", "Sensitivity and leave-one-out analyses: continuous outcomes")

p_model <- est_cmp %>% filter(measure == "RR", outcome %in% res_primary$outcome[res_primary$category == "Main" | res_primary$k >= 3]) %>%
  mutate(method = factor(method, levels = rev(unique(method))), outcome = factor(outcome, levels = unique(outcome))) %>%
  ggplot(aes(x = est, y = method)) +
  geom_vline(xintercept = 1, linetype = 2, colour = COL_GREY, linewidth = 0.4) +
  geom_errorbarh(aes(xmin = pmax(lo, 0.02), xmax = pmin(hi, 50)), height = 0.2, linewidth = 0.5, colour = COL_EUS) +
  geom_point(shape = 16, size = 2, colour = COL_EUS) +
  scale_x_log10(breaks = c(0.05, 0.25, 1, 4, 25), labels = c("0.05", "0.25", "1", "4", "25")) + coord_cartesian(xlim = c(0.02, 50)) +
  facet_wrap(~ outcome, ncol = 2) +
  labs(x = "Risk ratio, EUS-CDS vs ERCP (log scale); RR < 1 = fewer events with EUS-CDS", y = NULL, title = "Effect of the pooling model on the main and three-study outcomes",
       caption = "Point estimates are stable across models; only the width of the interval depends on the CI method when k is 2-3.") +
  theme_pub(8)
save_gg(p_model, "Fig7c_model_comparison", file.path(DIR_FIG, "7_additional"), 10, 6.5)

# 7c. Pooled risk difference (absolute scale handles zero cells without correction).
rd <- primary %>% filter(measure == "RR") %>% group_by(outcome) %>% filter(n() >= 2) %>% group_split() %>% map_dfr(function(x) {
  e <- escalc("RD", ai = x$v1, n1i = x$n1, ci = x$v2, n2i = x$n2)
  r <- tryCatch(rma(yi, vi, data = e, method = "REML", test = PRIMARY_TEST), error = function(e) NULL)
  if (is.null(r)) return(NULL)
  tibble(outcome = x$outcome[1], k = nrow(x), RD = r$b[1], lo = r$ci.lb, hi = r$ci.ub, I2 = r$I2)
}) %>% left_join(distinct(res_primary, outcome, order), by = "outcome") %>% arrange(order)
save_tab(rd %>% transmute(outcome, k, `RD (%), EUS-CDS minus ERCP` = round(100 * RD, 1), `HK 95% CI (%)` = fmtci(100 * RD, 100 * lo, 100 * hi, 1),
                          I2_pct = round(I2, 1), interpretation_HK = interpret(outcome, "MD", lo, hi)),
         "7c_risk_difference")

# 7d. Optimal information size: patients needed for 80% power to detect a 25% relative risk reduction
#     at the pooled ERCP risk, versus patients available (GRADE imprecision check).
ois <- res_primary %>% filter(measure == "RR", !is.na(events_ERCP), !outcome %in% BENEFIT_OUTCOMES) %>%   # 25% RRR target suits adverse events only
  mutate(p_ctrl = events_ERCP / n_ERCP) %>% rowwise() %>%
  mutate(OIS_total = if (p_ctrl > 0 && p_ctrl < 1) 2 * ceiling(power.prop.test(p1 = p_ctrl, p2 = p_ctrl * 0.75, power = 0.8)$n) else NA_real_,
         available = n_EUS_CDS + n_ERCP, fraction = available / OIS_total) %>% ungroup() %>%
  transmute(category, outcome, `ERCP risk` = round(p_ctrl, 3), `OIS (RRR 25%, 80% power)` = OIS_total,
            `Patients available` = available, `Fraction of OIS` = round(fraction, 2),
            `Imprecision flag` = ifelse(fraction < 1, "OIS not met", "OIS met"))
save_tab(ois, "7d_optimal_information_size")
p_ois <- ois %>% filter(!is.na(`Fraction of OIS`)) %>%
  mutate(outcome = reorder(outcome, `Fraction of OIS`)) %>%
  ggplot(aes(x = pmin(`Fraction of OIS`, 1.5), y = outcome)) +
  geom_col(width = 0.65, fill = COL_EUS) + geom_vline(xintercept = 1, linetype = 2, colour = COL_POOL) +
  geom_text(aes(label = sprintf("%d / %s", `Patients available`, format(`OIS (RRR 25%, 80% power)`, big.mark = ","))), hjust = -0.08, size = 2.6) +
  scale_x_continuous(labels = percent, limits = c(0, 1.95), breaks = seq(0, 1.5, 0.25), expand = c(0, 0)) +
  labs(x = "Patients available as a fraction of the optimal information size", y = NULL,
       title = "Information size for binary outcomes",
       caption = "Optimal information size: total sample for 80% power (two-sided alpha 0.05) to detect a 25% relative risk reduction\nat the pooled ERCP risk. Bars capped at 150%. Labels: patients available / OIS.") +
  theme_pub(9)
save_gg(p_ois, "Fig7d_optimal_information_size", file.path(DIR_FIG, "7_additional"), 8.5, 5)

# 7e. Characteristics that may explain differences between studies (no meta-regression: k <= 3).
mods <- tibble(Study = c("Fritzsche 2025", "Janet 2023", "Belfil 2026"),
               design = c("National audit, PSM 1:3", "Multicentre cohort, unadjusted", "Multicentre cohort, unadjusted outcomes"),
               rescue_EUS_CDS = c("25/42 (60%)", "16/44 (36%; as-treated 44 minus ITT 28)", "11/32 (34%)"),
               complication_window = c("In hospital / 30 days", "90 days", "90 days"),
               mortality_window = c("In hospital", "Not stated", "90 days"),
               fistula_grade_stated = c("Yes (ISGPS B/C)", "No", "Yes (ISGPF B/C)"))
save_tab(mods, "7e_study_level_modifiers")

# ---- Export ---------------------------------------------------------------------
section("Export")
wb <- createWorkbook()
hs <- createStyle(textDecoration = "bold", fgFill = "#D9E1F2", border = "bottom", fontName = "Arial", fontSize = 10)
for (nm in names(TABLES)) {
  addWorksheet(wb, nm); writeData(wb, nm, TABLES[[nm]], headerStyle = hs)
  setColWidths(wb, nm, cols = seq_len(ncol(TABLES[[nm]])), widths = "auto"); freezePane(wb, nm, firstRow = TRUE)
}
saveWorkbook(wb, file.path(DIR_TAB, "all_tables.xlsx"), overwrite = TRUE)
writeLines(capture.output(sessionInfo()), file.path(OUT, "sessionInfo.txt"))
cat("Figures:", length(list.files(DIR_FIG, pattern = "\\.png$", recursive = TRUE)),
    "| Tables:", length(TABLES), "| Output folder:", normalizePath(OUT), "\n")

