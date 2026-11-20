# ==============================================================================
# Preoperative EUS-CDS vs ERCP Biliary Drainage Prior to Pancreatoduodenectomy
# Publication-Ready Systematic Review & Meta-Analysis Pipeline (Steps 0 - 7)
# Input  : ./maindata.csv
# Output : ./gemini analysis/ (Tables [.csv] & Figures [Vector PDF + 400 DPI PNG])
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 0: Environment & Package Setup
# ------------------------------------------------------------------------------
# Remove any leftover custom wrappers in .GlobalEnv that could mask package functions
conflict_objs <- intersect(
  ls(envir = .GlobalEnv),
  c("write_csv", "read_csv", "file.path", "ggsave", "filter", "select", "rma", "escalc")
)
if (length(conflict_objs) > 0) rm(list = conflict_objs, envir = .GlobalEnv)

required_pkgs <- c(
  "metafor", "readr", "dplyr", "tidyr", "stringr", "purrr",
  "tibble", "ggplot2", "patchwork", "scales", "ggrepel"
)

missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs, repos = "https://cloud.r-project.org", dependencies = TRUE)
}

suppressPackageStartupMessages({
  library(metafor)
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(tibble)
  library(ggplot2)
  library(patchwork)
  library(scales)
  library(ggrepel)
})

# Output directory hierarchy (corrected spelling: "gemini analysis")
out_root   <- base::file.path(getwd(), "gemini analysis")
dir_tables <- base::file.path(out_root, "01_tables")
dir_step2  <- base::file.path(out_root, "02_study_forests")
dir_step5  <- base::file.path(out_root, "05_outcome_figures")
dir_master <- base::file.path(out_root, "05_domain_forests")
dir_bias   <- base::file.path(out_root, "06_pub_bias")
dir_extra  <- base::file.path(out_root, "07_sensitivity_grade")

purrr::walk(
  c(out_root, dir_tables, dir_step2, dir_step5, dir_master, dir_bias, dir_extra),
  ~ dir.create(.x, recursive = TRUE, showWarnings = FALSE)
)

pal_pub <- list(
  navy   = "#1B365D",
  blue   = "#0072B5",
  red    = "#BC3C29",
  teal   = "#20854E",
  amber  = "#E18727",
  purple = "#7876B1",
  slate  = "#4A5568",
  grid   = "#E2E8F0"
)

theme_pub <- function(base_size = 10) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title       = element_text(face = "bold", size = base_size + 2, colour = "#111827", hjust = 0),
      plot.subtitle    = element_text(size = base_size - 0.5, colour = "#4B5563", hjust = 0, margin = margin(b = 8)),
      plot.caption     = element_text(size = base_size - 2, colour = "#6B7280", hjust = 0, margin = margin(t = 8)),
      axis.title       = element_text(face = "bold", size = base_size, colour = "#1F2937"),
      axis.text        = element_text(size = base_size - 0.5, colour = "#1F2937"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = pal_pub$grid, linewidth = 0.35),
      strip.text       = element_text(face = "bold", size = base_size, colour = "#111827"),
      legend.position  = "bottom",
      plot.background  = element_rect(fill = "white", colour = NA),
      panel.background = element_rect(fill = "white", colour = NA)
    )
}

# Dual vector-PDF + 400-DPI PNG saver with Windows MAX_PATH truncation safety
save_pub_figure <- function(plot_obj, stem, folder, width = 13, height = 6.5, dpi = 400) {
  safe_stem <- stem |>
    stringr::str_replace_all("[^A-Za-z0-9_\\-]", "_") |>
    stringr::str_replace_all("_+", "_") |>
    stringr::str_replace("^_|_$", "") |>
    stringr::str_trunc(65, side = "right", ellipsis = "")
  
  pdf_file <- base::file.path(folder, paste0(safe_stem, ".pdf"))
  png_file <- base::file.path(folder, paste0(safe_stem, ".png"))
  pdf_dev  <- if (capabilities("cairo")) grDevices::cairo_pdf else "pdf"
  
  ggplot2::ggsave(filename = pdf_file, plot = plot_obj, width = width, height = height, units = "in", device = pdf_dev)
  ggplot2::ggsave(filename = png_file, plot = plot_obj, width = width, height = height, units = "in", dpi = dpi, bg = "white")
}

safe_num <- function(x) suppressWarnings(as.numeric(x))
fmt_p    <- function(p) ifelse(is.na(p), "NA", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))

# ------------------------------------------------------------------------------
# STEP 1: Parse CSV, Compute Effect Sizes, Categorize by Paper & Metric
# ------------------------------------------------------------------------------
csv_path <- "maindata.csv"
if (!file.exists(csv_path)) stop("maindata.csv not found in working directory: ", getwd())

# Read as character first to handle string tokens ("events" in ES #2, "NR", "4 months")
raw_df <- readr::read_csv(csv_path, col_types = readr::cols(.default = readr::col_character()), trim_ws = TRUE)

study_metadata <- tibble::tribble(
  ~Study,                 ~Study_Design,                        ~Stent_Type,         ~Protocol_Status,
  "Fritzsche 2025",       "PSM 1:3 Retrospective Cohort (PD)",  "EC-LAMS",           "Primary Resected Cohort",
  "Janet 2023",           "Multicenter Comparative Cohort (PD)","LAMS / EC-LAMS",    "Primary Resected Cohort",
  "Belfil 2026",          "Multicenter Comparative Cohort (PD)","LAMS / EC-LAMS",    "Primary Resected Cohort",
  "Chen 2023 (ELEMENT)",  "Multicenter RCT (PD Subgroup/ITT)",  "LAMS",              "Sensitivity (PD n=4<5) / Indirect",
  "Bang 2018",            "Single-Center RCT (PD Subgroup/ITT)","FCSEMS (non-LAMS)", "Descriptive / Indirect",
  "Anderloni 2026",       "Multicenter RCT (All-comer MDBO)",   "LAMS",              "No Resected PD Subgroup Data",
  "Tyberg 2023",          "Multicenter Cohort (Mixed EUS-BD)",  "Mixed CDS/HGS/RV",  "Excluded (Mixed Routes/Surgeries)"
)

dat <- raw_df |>
  dplyr::mutate(
    ES_number       = as.integer(ES_number),
    exp_n           = safe_num(Exp_n),
    ctrl_n          = safe_num(Ctrl_n),
    exp_ana_val     = safe_num(Exp_analysis_value),
    exp_ana_sd      = safe_num(Exp_analysis_SD),
    ctrl_ana_val    = safe_num(Ctrl_analysis_value),
    ctrl_ana_sd     = safe_num(Ctrl_analysis_SD),
    csv_est         = safe_num(Effect_estimate),
    csv_ci_low      = safe_num(CI95_low),
    csv_ci_high     = safe_num(CI95_high),
    source_flag_bad = stringr::str_detect(dplyr::coalesce(Comments, ""), stringr::regex("SOURCE INCONSISTENCY", ignore_case = TRUE)),
    ai_bin          = ifelse(Data_type == "binary", dplyr::coalesce(exp_ana_val, safe_num(Exp_value)), NA_real_),
    ci_bin          = ifelse(Data_type == "binary", dplyr::coalesce(ctrl_ana_val, safe_num(Ctrl_value)), NA_real_)
  ) |>
  dplyr::left_join(study_metadata, by = "Study")

dat$yi <- NA_real_
dat$vi <- NA_real_

idx_bin <- which(dat$Data_type == "binary" & !is.na(dat$ai_bin) & !is.na(dat$exp_n) &
                   !is.na(dat$ci_bin) & !is.na(dat$ctrl_n) & !dat$source_flag_bad)
if (length(idx_bin) > 0) {
  es_b <- metafor::escalc(
    measure = "RR",
    ai  = dat$ai_bin[idx_bin], n1i = dat$exp_n[idx_bin],
    ci  = dat$ci_bin[idx_bin], n2i = dat$ctrl_n[idx_bin],
    add = 0.5, to = "only0"
  )
  dat$yi[idx_bin] <- as.numeric(es_b$yi)
  dat$vi[idx_bin] <- as.numeric(es_b$vi)
}

idx_cont <- which(dat$Data_type == "continuous" & !is.na(dat$exp_ana_val) & !is.na(dat$exp_ana_sd) &
                    !is.na(dat$exp_n) & !is.na(dat$ctrl_ana_val) & !is.na(dat$ctrl_ana_sd) & !is.na(dat$ctrl_n))
if (length(idx_cont) > 0) {
  es_c <- metafor::escalc(
    measure = "MD",
    m1i = dat$exp_ana_val[idx_cont],  sd1i = dat$exp_ana_sd[idx_cont],  n1i = dat$exp_n[idx_cont],
    m2i = dat$ctrl_ana_val[idx_cont], sd2i = dat$ctrl_ana_sd[idx_cont], n2i = dat$ctrl_n[idx_cont]
  )
  dat$yi[idx_cont] <- as.numeric(es_c$yi)
  dat$vi[idx_cont] <- as.numeric(es_c$vi)
}

idx_hr <- which(dat$Data_type == "time-to-event" & dat$Statistic == "HR")
if (length(idx_hr) > 0) {
  bounds <- stringr::str_split_fixed(dat$Exp_disp[idx_hr], "-", 2)
  hr_est <- safe_num(dat$Exp_value[idx_hr])
  hr_lo  <- safe_num(bounds[, 1])
  hr_hi  <- safe_num(bounds[, 2])
  dat$yi[idx_hr] <- log(hr_est)
  dat$vi[idx_hr] <- ((log(hr_hi) - log(hr_lo)) / (2 * qnorm(0.975)))^2
}

dat <- dat |>
  dplyr::mutate(
    sei          = sqrt(vi),
    is_log_scale = Data_type %in% c("binary", "time-to-event"),
    metric_label = dplyr::case_when(
      Data_type == "binary"        ~ "RR",
      Data_type == "continuous"    ~ "MD",
      Data_type == "time-to-event" ~ "HR",
      TRUE                         ~ "NR"
    ),
    calc_est     = ifelse(is_log_scale, exp(yi), yi),
    calc_ci_low  = ifelse(is_log_scale, exp(yi - qnorm(0.975) * sei), yi - qnorm(0.975) * sei),
    calc_ci_high = ifelse(is_log_scale, exp(yi + qnorm(0.975) * sei), yi + qnorm(0.975) * sei),
    exp_arm_str  = dplyr::case_when(
      Data_type == "binary" & !is.na(ai_bin) & !is.na(exp_n) ~
        sprintf("%d/%d (%.1f%%)", as.integer(ai_bin), as.integer(exp_n), 100 * ai_bin / exp_n),
      Data_type == "continuous" & !is.na(exp_ana_val) ~
        sprintf("%.1f +/- %.1f (n=%d)", exp_ana_val, exp_ana_sd, as.integer(exp_n)),
      Data_type == "time-to-event" ~ sprintf("HR %s (%s)", Exp_value, Exp_disp),
      TRUE ~ paste0(dplyr::coalesce(Exp_value, "NR"), "/", dplyr::coalesce(Exp_n, "NR"))
    ),
    ctrl_arm_str = dplyr::case_when(
      Data_type == "binary" & !is.na(ci_bin) & !is.na(ctrl_n) ~
        sprintf("%d/%d (%.1f%%)", as.integer(ci_bin), as.integer(ctrl_n), 100 * ci_bin / ctrl_n),
      Data_type == "continuous" & !is.na(ctrl_ana_val) ~
        sprintf("%.1f +/- %.1f (n=%d)", ctrl_ana_val, ctrl_ana_sd, as.integer(ctrl_n)),
      Data_type == "time-to-event" ~ "1.00 (Reference)",
      TRUE ~ paste0(dplyr::coalesce(Ctrl_value, "NR"), "/", dplyr::coalesce(Ctrl_n, "NR"))
    ),
    est_ci_str   = ifelse(
      !is.na(calc_est),
      sprintf("%.2f [%.2f, %.2f]", calc_est, calc_ci_low, calc_ci_high),
      "Not estimable"
    )
  )

tbl_study_inventory <- dat |>
  dplyr::count(Study, Study_Design, Stent_Type, Protocol_Status, Role) |>
  tidyr::pivot_wider(names_from = Role, values_from = n, values_fill = 0) |>
  dplyr::mutate(Total_Extracted_Rows = rowSums(dplyr::across(dplyr::any_of(c("POOL", "SENS", "SINGLE", "DESC", "INDIRECT", "NODATA"))))) |>
  dplyr::arrange(dplyr::desc(POOL), dplyr::desc(Total_Extracted_Rows))

tbl_outcome_inventory <- dat |>
  dplyr::count(Protocol_category, Domain, Outcome, Data_type, metric_label, Role) |>
  tidyr::pivot_wider(names_from = Role, values_from = n, values_fill = 0) |>
  dplyr::arrange(Protocol_category, Outcome)

tbl_escalc_audit <- dat |>
  dplyr::filter(!is.na(csv_est) & !is.na(calc_est)) |>
  dplyr::transmute(
    ES_number, Study, Role, Outcome, metric_label,
    CSV_Estimate = csv_est, Calc_Estimate = round(calc_est, 4),
    Abs_Diff_Est = round(abs(calc_est - csv_est), 5)
  )

readr::write_csv(tbl_study_inventory,   file = base::file.path(dir_tables, "Step1_Study_Paper_Inventory.csv"))
readr::write_csv(tbl_outcome_inventory, file = base::file.path(dir_tables, "Step1_Outcome_Metric_Categorization.csv"))
readr::write_csv(tbl_escalc_audit,      file = base::file.path(dir_tables, "Step1_Escalc_vs_CSV_Audit.csv"))

message("=== STEP 1 SUMMARY ===")
message(sprintf("Parsed %d rows across %d studies and %d unique exact Outcome strings.",
                nrow(dat), dplyr::n_distinct(dat$Study), dplyr::n_distinct(dat$Outcome)))
print(tbl_study_inventory)

role_priority <- c("POOL" = 1, "SENS" = 2, "SINGLE" = 3, "DESC" = 4, "INDIRECT" = 5, "NODATA" = 6)
heat_df <- dat |>
  dplyr::mutate(role_rank = role_priority[Role]) |>
  dplyr::group_by(Study, Outcome, Protocol_category) |>
  dplyr::slice_min(order_by = role_rank, n = 1, with_ties = FALSE) |>
  dplyr::ungroup() |>
  dplyr::mutate(
    Role  = factor(Role, levels = names(role_priority)),
    Study = factor(Study, levels = c("Fritzsche 2025", "Janet 2023", "Belfil 2026",
                                     "Chen 2023 (ELEMENT)", "Bang 2018", "Anderloni 2026", "Tyberg 2023"))
  )

p_evidence_map <- ggplot(heat_df, aes(x = Study, y = stats::reorder(Outcome, dplyr::desc(Outcome)), fill = Role)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = Role), size = 2.4, fontface = "bold", colour = "white") +
  facet_grid(Protocol_category ~ ., scales = "free_y", space = "free_y") +
  scale_fill_manual(values = c(
    "POOL"     = pal_pub$navy,
    "SENS"     = pal_pub$blue,
    "SINGLE"   = pal_pub$teal,
    "DESC"     = pal_pub$amber,
    "INDIRECT" = pal_pub$purple,
    "NODATA"   = "#9CA3AF"
  )) +
  labs(
    title    = "Evidence Availability & Analytical Role Matrix Across Extracted Studies",
    subtitle = "Highest-priority analytical role shown per Study x Exact Outcome string (122 extracted rows; 37 unique strings)",
    x = NULL, y = NULL, fill = "Analytical Role"
  ) +
  theme_pub(base_size = 9.5) +
  theme(
    axis.text.x  = element_text(angle = 25, hjust = 1, face = "bold"),
    strip.text.y = element_text(angle = 0, hjust = 0, face = "bold", size = 8.5)
  )

save_pub_figure(p_evidence_map, "Step1_Evidence_Availability_Matrix", dir_tables, width = 13.5, height = 12)

# ------------------------------------------------------------------------------
# STEP 2: Publication-Ready Forest Plot Engine (Left Metric Table + Right Forest)
# ------------------------------------------------------------------------------
readr::write_csv(
  dat |> dplyr::select(ES_number, Study, Study_Design, Role, Protocol_category, Domain,
                       Outcome, Dataset, Data_type, metric_label, exp_arm_str, ctrl_arm_str,
                       calc_est, calc_ci_low, calc_ci_high, est_ci_str, Comments),
  file = base::file.path(dir_tables, "Step2_All_Study_Level_Metrics.csv")
)

build_left_table_forest <- function(
    study_rows,
    meta_fit      = NULL,
    title_text    = "",
    subtitle_text = "",
    caption_text  = NULL,
    is_log        = TRUE,
    effect_name   = "Risk Ratio (RR)",
    higher_better = FALSE,
    col_headers   = c("Study / Cohort", "EUS-CDS", "ERCP", "Weight", "Effect [95% CI]")
) {
  df_p <- study_rows |>
    dplyr::mutate(
      row_label  = ifelse(is.na(Dataset) | Dataset == "", Study,
                          paste0(Study, "  [", stringr::str_trunc(Dataset, 26), "]")),
      weight_str = if (!is.null(meta_fit)) sprintf("%.1f%%", meta_fit$weights) else "--"
    )
  
  n_studies <- nrow(df_p)
  has_pool  <- !is.null(meta_fit) && meta_fit$k >= 2
  y_offset  <- if (has_pool) 2.2 else 0.6
  df_p$y    <- rev(seq_len(n_studies)) + y_offset
  y_header  <- max(df_p$y) + 1.15
  y_min_lim <- if (has_pool) 0.2 else 0.5
  y_max_lim <- y_header + 0.65
  
  null_val <- 0
  plot_yi  <- df_p$yi
  plot_lb  <- df_p$yi - qnorm(0.975) * df_p$sei
  plot_ub  <- df_p$yi + qnorm(0.975) * df_p$sei
  
  all_vals <- c(plot_lb, plot_ub, null_val)
  if (has_pool) {
    all_vals <- c(all_vals, meta_fit$reml_lb, meta_fit$reml_ub)
    if (is.finite(meta_fit$hk_mod_lb) &&
        abs(meta_fit$hk_mod_lb - meta_fit$b) < 3.5 * diff(range(c(plot_lb, plot_ub, 0.2)))) {
      all_vals <- c(all_vals, meta_fit$hk_mod_lb, meta_fit$hk_mod_ub)
    }
  }
  span <- max(diff(range(all_vals, na.rm = TRUE)), ifelse(is_log, 0.8, 2.0))
  x_lo <- min(all_vals, na.rm = TRUE) - 0.14 * span
  x_hi <- max(all_vals, na.rm = TRUE) + 0.14 * span
  if (is_log) {
    x_lo <- max(x_lo, log(0.01))
    x_hi <- min(x_hi, log(50))
  }
  
  df_p <- df_p |>
    dplyr::mutate(
      lb_clip = pmax(plot_lb, x_lo),
      ub_clip = pmin(plot_ub, x_hi),
      clip_l  = plot_lb < x_lo,
      clip_r  = plot_ub > x_hi,
      pt_size = if (!is.null(meta_fit) && length(unique(meta_fit$weights)) > 1) {
        scales::rescale(meta_fit$weights, to = c(2.8, 5.2))
      } else {
        rep(3.4, dplyr::n())
      }
    )
  
  zebra_df <- df_p |> dplyr::filter(dplyr::row_number() %% 2 == 1)
  
  # LEFT PANEL: Structured Individual Metric Table
  x_cols <- c(0.01, 0.43, 0.60, 0.76, 0.86)
  p_left <- ggplot() +
    geom_rect(
      data = zebra_df,
      aes(xmin = 0, xmax = 1, ymin = y - 0.42, ymax = y + 0.42),
      fill = "#F8FAFC", colour = NA
    ) +
    geom_hline(yintercept = y_header - 0.48, colour = "#1E293B", linewidth = 0.7) +
    geom_hline(yintercept = y_header + 0.48, colour = "#1E293B", linewidth = 0.9) +
    annotate("text", x = x_cols[1], y = y_header, label = col_headers[1], hjust = 0, fontface = "bold", size = 3.15, colour = "#0F172A") +
    annotate("text", x = x_cols[2], y = y_header, label = col_headers[2], hjust = 0, fontface = "bold", size = 3.15, colour = "#0F172A") +
    annotate("text", x = x_cols[3], y = y_header, label = col_headers[3], hjust = 0, fontface = "bold", size = 3.15, colour = "#0F172A") +
    annotate("text", x = x_cols[4], y = y_header, label = col_headers[4], hjust = 0, fontface = "bold", size = 3.15, colour = "#0F172A") +
    annotate("text", x = x_cols[5], y = y_header, label = col_headers[5], hjust = 0, fontface = "bold", size = 3.15, colour = "#0F172A") +
    geom_text(data = df_p, aes(x = x_cols[1], y = y, label = row_label),    hjust = 0, size = 2.95, colour = "#1E293B") +
    geom_text(data = df_p, aes(x = x_cols[2], y = y, label = exp_arm_str),  hjust = 0, size = 2.90, colour = "#1E293B") +
    geom_text(data = df_p, aes(x = x_cols[3], y = y, label = ctrl_arm_str), hjust = 0, size = 2.90, colour = "#1E293B") +
    geom_text(data = df_p, aes(x = x_cols[4], y = y, label = weight_str),   hjust = 0, size = 2.90, colour = "#334155") +
    geom_text(data = df_p, aes(x = x_cols[5], y = y, label = est_ci_str),   hjust = 0, size = 2.95, fontface = "bold", colour = "#0F172A")
  
  if (has_pool) {
    pool_y   <- 1.15
    tr_fn    <- if (is_log) exp else identity
    reml_str <- sprintf("%.2f [%.2f, %.2f]", tr_fn(meta_fit$b), tr_fn(meta_fit$reml_lb), tr_fn(meta_fit$reml_ub))
    het_line <- sprintf(
      "Heterogeneity: Tau2 = %.3f | I2 = %.1f%% | Q = %.2f (p = %s)  |  REML p = %s ; Mod-HKSJ 95%% CI [%.2f, %.2f] (p = %s)",
      meta_fit$tau2, meta_fit$I2, meta_fit$Q, fmt_p(meta_fit$Qp),
      fmt_p(meta_fit$reml_p), tr_fn(meta_fit$hk_mod_lb), tr_fn(meta_fit$hk_mod_ub), fmt_p(meta_fit$hk_mod_p)
    )
    p_left <- p_left +
      geom_hline(yintercept = pool_y + 0.55, colour = "#64748B", linewidth = 0.5) +
      annotate("rect", xmin = 0, xmax = 1, ymin = pool_y - 0.38, ymax = pool_y + 0.42, fill = "#EFF6FF", colour = NA) +
      annotate("text", x = x_cols[1], y = pool_y, label = sprintf("Pooled Random-Effects (REML, k = %d)", meta_fit$k),
               hjust = 0, fontface = "bold", size = 3.05, colour = pal_pub$navy) +
      annotate("text", x = x_cols[2], y = pool_y, label = meta_fit$exp_tot_str,  hjust = 0, fontface = "bold", size = 2.90, colour = pal_pub$navy) +
      annotate("text", x = x_cols[3], y = pool_y, label = meta_fit$ctrl_tot_str, hjust = 0, fontface = "bold", size = 2.90, colour = pal_pub$navy) +
      annotate("text", x = x_cols[4], y = pool_y, label = "100.0%",              hjust = 0, fontface = "bold", size = 2.90, colour = pal_pub$navy) +
      annotate("text", x = x_cols[5], y = pool_y, label = reml_str,              hjust = 0, fontface = "bold", size = 3.05, colour = pal_pub$navy) +
      annotate("text", x = x_cols[1], y = 0.42, label = het_line, hjust = 0, size = 2.6, colour = "#475569", fontface = "italic")
  }
  
  p_left <- p_left +
    scale_x_continuous(limits = c(0, 1.03), expand = c(0, 0)) +
    scale_y_continuous(limits = c(y_min_lim, y_max_lim), expand = c(0, 0)) +
    theme_void() +
    theme(plot.margin = margin(5, 2, 5, 8))
  
  # RIGHT PANEL: Forest Plot
  left_dir_lbl  <- if (higher_better) "<-- Favours ERCP" else "<-- Favours EUS-CDS"
  right_dir_lbl <- if (higher_better) "Favours EUS-CDS -->" else "Favours ERCP -->"
  
  p_right <- ggplot() +
    geom_rect(
      data = zebra_df,
      aes(xmin = x_lo, xmax = x_hi, ymin = y - 0.42, ymax = y + 0.42),
      fill = "#F8FAFC", colour = NA
    ) +
    geom_hline(yintercept = y_header - 0.48, colour = "#1E293B", linewidth = 0.7) +
    geom_hline(yintercept = y_header + 0.48, colour = "#1E293B", linewidth = 0.9) +
    geom_vline(xintercept = null_val, linetype = "dashed", colour = "#64748B", linewidth = 0.6) +
    annotate("text", x = (x_lo + x_hi) / 2, y = y_header, label = effect_name,
             fontface = "bold", size = 3.15, colour = "#0F172A") +
    geom_segment(
      data = df_p,
      aes(x = lb_clip, xend = ub_clip, y = y, yend = y),
      colour = "#1E293B", linewidth = 0.65
    ) +
    geom_point(
      data = df_p,
      aes(x = yi, y = y, size = pt_size),
      shape = 15, colour = pal_pub$blue
    ) +
    scale_size_identity()
  
  if (any(df_p$clip_l)) {
    p_right <- p_right + geom_segment(
      data = dplyr::filter(df_p, clip_l),
      aes(x = x_lo + 0.04 * (x_hi - x_lo), xend = x_lo, y = y, yend = y),
      colour = "#1E293B", linewidth = 0.65, arrow = arrow(length = unit(0.12, "cm"), type = "closed")
    )
  }
  if (any(df_p$clip_r)) {
    p_right <- p_right + geom_segment(
      data = dplyr::filter(df_p, clip_r),
      aes(x = x_hi - 0.04 * (x_hi - x_lo), xend = x_hi, y = y, yend = y),
      colour = "#1E293B", linewidth = 0.65, arrow = arrow(length = unit(0.12, "cm"), type = "closed")
    )
  }
  
  if (has_pool) {
    pool_y  <- 1.15
    diam_df <- tibble::tibble(
      x = c(max(meta_fit$reml_lb, x_lo), meta_fit$b, min(meta_fit$reml_ub, x_hi), meta_fit$b),
      y = c(pool_y, pool_y + 0.28, pool_y, pool_y - 0.28)
    )
    p_right <- p_right +
      geom_hline(yintercept = pool_y + 0.55, colour = "#64748B", linewidth = 0.5) +
      annotate("rect", xmin = x_lo, xmax = x_hi, ymin = pool_y - 0.38, ymax = pool_y + 0.42, fill = "#EFF6FF", colour = NA) +
      geom_vline(xintercept = meta_fit$b, linetype = "dotted", colour = pal_pub$red, linewidth = 0.5) +
      geom_polygon(data = diam_df, aes(x = x, y = y), fill = pal_pub$red, colour = "#7F1D1D", linewidth = 0.45)
    
    if (meta_fit$k >= 3 && is.finite(meta_fit$pi_lb) && is.finite(meta_fit$pi_ub)) {
      p_right <- p_right +
        annotate(
          "segment",
          x = max(meta_fit$pi_lb, x_lo), xend = min(meta_fit$pi_ub, x_hi),
          y = 0.42, yend = 0.42, colour = pal_pub$purple, linewidth = 0.95
        )
    }
  }
  
  if (is_log) {
    candidate_ticks <- c(0.02, 0.05, 0.1, 0.2, 0.5, 1, 2, 5, 10, 20)
    keep_ticks <- candidate_ticks[log(candidate_ticks) >= x_lo & log(candidate_ticks) <= x_hi]
    if (!1 %in% keep_ticks) keep_ticks <- sort(unique(c(keep_ticks, 1)))
    p_right <- p_right +
      scale_x_continuous(
        limits = c(x_lo, x_hi), expand = c(0, 0),
        breaks = log(keep_ticks), labels = as.character(keep_ticks)
      )
  } else {
    p_right <- p_right + scale_x_continuous(limits = c(x_lo, x_hi), expand = c(0, 0))
  }
  
  p_right <- p_right +
    scale_y_continuous(limits = c(y_min_lim, y_max_lim), expand = c(0, 0)) +
    labs(x = paste0(left_dir_lbl, "        |        ", right_dir_lbl), y = NULL) +
    theme_minimal(base_size = 9.5) +
    theme(
      axis.text.y        = element_blank(),
      axis.ticks.y       = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_line(colour = "#E2E8F0", linewidth = 0.35),
      axis.line.x        = element_line(colour = "#1E293B", linewidth = 0.6),
      axis.title.x       = element_text(size = 8.8, face = "bold", colour = "#334155", margin = margin(t = 6)),
      plot.margin        = margin(5, 12, 5, 2)
    )
  
  (p_left + p_right + patchwork::plot_layout(widths = c(1.6, 1.0))) +
    patchwork::plot_annotation(
      title    = title_text,
      subtitle = subtitle_text,
      caption  = caption_text,
      theme    = theme(
        plot.title    = element_text(face = "bold", size = 12.5, colour = "#0F172A"),
        plot.subtitle = element_text(size = 9.5, colour = "#475569"),
        plot.caption  = element_text(size = 8.2, colour = "#64748B", hjust = 0)
      )
    )
}

for (st_name in c("Fritzsche 2025", "Janet 2023", "Belfil 2026")) {
  sub_bin <- dat |>
    dplyr::filter(Study == st_name, Role %in% c("POOL", "SINGLE", "DESC"), Data_type == "binary", !is.na(yi)) |>
    dplyr::distinct(Outcome, .keep_all = TRUE) |>
    dplyr::mutate(Study = Outcome)
  if (nrow(sub_bin) > 0) {
    fig_s2 <- build_left_table_forest(
      study_rows    = sub_bin,
      meta_fit      = NULL,
      title_text    = paste0("Study-Level Binary Outcomes Profile: ", st_name),
      subtitle_text = "Individual study Risk Ratios (RR [95% CI]) across primary & descriptive endpoints (unpooled study profile)",
      is_log        = TRUE,
      effect_name   = "Risk Ratio (RR, log scale)",
      higher_better = FALSE,
      col_headers   = c("Outcome [Cohort]", "EUS-CDS", "ERCP", "Weight", "RR [95% CI]")
    )
    save_pub_figure(fig_s2, paste0("Step2_StudyProfile_Binary_", st_name),
                    dir_step2, width = 14.2, height = max(5.5, 0.42 * nrow(sub_bin) + 2.5))
  }
}

sub_cont_all <- dat |>
  dplyr::filter(Role %in% c("POOL", "SENS"), Data_type == "continuous", !is.na(yi)) |>
  dplyr::mutate(Study = paste0(Study, " -- ", Outcome))
fig_s2_cont <- build_left_table_forest(
  study_rows    = sub_cont_all,
  meta_fit      = NULL,
  title_text    = "Study-Level Continuous Outcomes Across All Extracted Cohorts (Primary & Sensitivity)",
  subtitle_text = "Mean Differences (MD [95% CI], EUS-CDS minus ERCP) for operative time, blood loss, time to surgery, and LOS",
  is_log        = FALSE,
  effect_name   = "Mean Difference (MD)",
  higher_better = FALSE,
  col_headers   = c("Study -- Outcome [Cohort]", "EUS-CDS (Mean +/- SD)", "ERCP (Mean +/- SD)", "Weight", "MD [95% CI]")
)
save_pub_figure(fig_s2_cont, "Step2_StudyProfile_All_Continuous_MD", dir_step2, width = 15, height = 9.5)

# ------------------------------------------------------------------------------
# STEP 3: Exact Outcome String Registry (All 37 Strings) & Harmonized Combining
# ------------------------------------------------------------------------------
outcome_registry <- tibble::tribble(
  ~Outcome,                                                           ~Clinical_Group,              ~Higher_Better, ~Harmonized_Cluster,
  "CR-POPF grade B/C",                                                "Main Co-Primary",            FALSE, "CR-POPF grade B/C",
  "Clavien-Dindo >= IIIa",                                            "Main Co-Primary",            FALSE, "Clavien-Dindo >= IIIa",
  "Perioperative mortality",                                          "Main Safety",                FALSE, "Perioperative mortality",
  "Recurrent biliary obstruction / stent dysfunction before surgery", "Preoperative Co-Primary",    FALSE, "Harmonized: Recurrent biliary obstruction / stent dysfunction (PD + Indirect RCT)",
  "Operative time (min)",                                             "Intraoperative",             FALSE, "Harmonized: Operative time incl. ELEMENT PD subgroup (min)",
  "Blood loss (mL)",                                                  "Intraoperative",             FALSE, "Blood loss (mL)",
  "Overall postoperative complications",                              "Postoperative Morbidity",    FALSE, "Overall postoperative complications",
  "Bile leak grade B/C",                                              "Postoperative Morbidity",    FALSE, "Bile leak grade B/C",
  "Chyle leak grade B/C",                                             "Postoperative Morbidity",    FALSE, "Chyle leak grade B/C",
  "Post-pancreatectomy haemorrhage grade B/C",                        "Postoperative Morbidity",    FALSE, "Post-pancreatectomy haemorrhage grade B/C",
  "Intra-abdominal infection or collection",                          "Postoperative Morbidity",    FALSE, "Intra-abdominal infection or collection",
  "R0 resection",                                                     "Oncological / Pathological", TRUE,  "R0 resection",
  "Delayed gastric emptying grade B/C",                               "Postoperative Morbidity",    FALSE, "Delayed gastric emptying grade B/C",
  "Reoperation",                                                      "Postoperative Morbidity",    FALSE, "Reoperation",
  "Technical success",                                                "Preoperative Drainage",      TRUE,  "Harmonized: Technical success (PD + Indirect RCT)",
  "Clinical success",                                                 "Preoperative Drainage",      TRUE,  "Harmonized: Clinical success (PD + Indirect RCT)",
  "Preoperative (drainage-related) adverse events",                   "Preoperative Drainage",      FALSE, "Harmonized: Preoperative drainage-related AEs (PD + Indirect RCT)",
  "Post-drainage pancreatitis",                                       "Preoperative Drainage",      FALSE, "Harmonized: Post-drainage pancreatitis (PD + Indirect RCT)",
  "Cholangitis before surgery",                                       "Preoperative Drainage",      FALSE, "Cholangitis before surgery",
  "Days from drainage to surgery (no neoadjuvant)",                   "Surgical Timing & Recovery", FALSE, "Harmonized: Days from drainage to surgery (Combined PD Cohorts)",
  "Postoperative length of stay (days)",                              "Surgical Timing & Recovery", FALSE, "Harmonized: Postoperative LOS incl. ELEMENT PD subgroup (days)",
  "Days from drainage to surgery (all patients)",                     "Surgical Timing & Recovery", FALSE, "Harmonized: Days from drainage to surgery (Combined PD Cohorts)",
  "Days from drainage to surgery",                                    "Surgical Timing & Recovery", FALSE, "Non-poolable (Reported in months, n=5/arm)",
  "Recurrent biliary obstruction / stent dysfunction",                "Preoperative Drainage",      FALSE, "Harmonized: Recurrent biliary obstruction / stent dysfunction (PD + Indirect RCT)",
  "Readmission within 30 days",                                       "Surgical Timing & Recovery", FALSE, "Harmonized: Hospital readmission (30- to 90-day)",
  "Readmission within 90 days",                                       "Surgical Timing & Recovery", FALSE, "Harmonized: Hospital readmission (30- to 90-day)",
  "Gastric or digestive fistula",                                     "Postoperative Morbidity",    FALSE, "Harmonized: Gastric or digestive fistula (Exploratory PD)",
  "Postoperative reintervention (any)",                               "Postoperative Morbidity",    FALSE, "Single-Study Descriptive",
  "Pneumonia",                                                        "Postoperative Morbidity",    FALSE, "Single-Study Descriptive",
  "ICU admission",                                                    "Surgical Timing & Recovery", FALSE, "Single-Study Descriptive",
  "Surgical site infection",                                          "Postoperative Morbidity",    FALSE, "Single-Study (Unmatched; PSM flagged inconsistent)",
  "RBC transfusion",                                                  "Intraoperative",             FALSE, "Single-Study Only",
  "Overall survival (PDAC, PSM)",                                     "Oncological / Pathological", FALSE, "Single-Study HR Only",
  "Intraoperative complications",                                     "Intraoperative",             FALSE, "No Extractable Study Data (NODATA)",
  "R0 resection; OS; PFS",                                            "Oncological / Pathological", TRUE,  "No Extractable Study Data (NODATA)",
  "All surgical outcomes",                                            "Exclude / Missing Subgroup", FALSE, "No Extractable Study Data (NODATA)",
  "All outcomes",                                                     "Exclude / Mixed Cohort",     FALSE, "No Extractable Study Data (NODATA)"
)

unmapped_strings <- setdiff(unique(dat$Outcome), outcome_registry$Outcome)
if (length(unmapped_strings) > 0) {
  stop("Unmapped Outcome strings detected: ", paste(unmapped_strings, collapse = "; "))
}
message("Step 3 Check Passed: 100% of all 37 exact Outcome strings verified in registry.")

dat <- dat |> dplyr::left_join(outcome_registry, by = "Outcome")

harmonized_sets <- list(
  "Harmonized: Days from drainage to surgery (Combined PD Cohorts)" = dat |>
    dplyr::filter((Outcome == "Days from drainage to surgery (no neoadjuvant)" & Role == "POOL") |
                    (Outcome == "Days from drainage to surgery (all patients)" & Study == "Belfil 2026" & Role == "SENS")),
  "Harmonized: Gastric or digestive fistula (Exploratory PD)" = dat |>
    dplyr::filter(Outcome == "Gastric or digestive fistula" & Role == "DESC"),
  "Harmonized: Hospital readmission (30- to 90-day)" = dat |>
    dplyr::filter((Outcome == "Readmission within 30 days" & ES_number == 29) |
                    (Outcome == "Readmission within 90 days" & ES_number == 119)),
  "Harmonized: Operative time incl. ELEMENT PD subgroup (min)" = dat |>
    dplyr::filter(Outcome == "Operative time (min)" & (Role == "POOL" | Study == "Chen 2023 (ELEMENT)")),
  "Harmonized: Postoperative LOS incl. ELEMENT PD subgroup (days)" = dat |>
    dplyr::filter(Outcome == "Postoperative length of stay (days)" & (Role == "POOL" | Study == "Chen 2023 (ELEMENT)")),
  "Harmonized: Recurrent biliary obstruction / stent dysfunction (PD + Indirect RCT)" = dat |>
    dplyr::filter((Outcome == "Recurrent biliary obstruction / stent dysfunction before surgery" & Role == "POOL") |
                    (Outcome == "Recurrent biliary obstruction / stent dysfunction" & Role == "INDIRECT")),
  "Harmonized: Technical success (PD + Indirect RCT)" = dat |>
    dplyr::filter(Outcome == "Technical success" & Role %in% c("POOL", "INDIRECT")),
  "Harmonized: Clinical success (PD + Indirect RCT)" = dat |>
    dplyr::filter(Outcome == "Clinical success" & Role %in% c("POOL", "INDIRECT")),
  "Harmonized: Post-drainage pancreatitis (PD + Indirect RCT)" = dat |>
    dplyr::filter(Outcome == "Post-drainage pancreatitis" & Role %in% c("POOL", "INDIRECT")),
  "Harmonized: Preoperative drainage-related AEs (PD + Indirect RCT)" = dat |>
    dplyr::filter(Outcome == "Preoperative (drainage-related) adverse events" & Role %in% c("POOL", "INDIRECT"))
)

# ------------------------------------------------------------------------------
# STEP 4: Protocol-Compliant Pooled Meta-Analysis Engine
# ------------------------------------------------------------------------------
fit_protocol_meta <- function(sub_df, label_override = NULL) {
  sub_df <- sub_df |> dplyr::filter(!is.na(yi), !is.na(vi))
  k <- nrow(sub_df)
  if (k == 0) return(NULL)
  
  out_name <- dplyr::coalesce(label_override, sub_df$Outcome[1])
  dtype    <- sub_df$Data_type[1]
  is_log   <- dtype == "binary"
  tr_fn    <- if (is_log) exp else identity
  meas     <- if (is_log) "RR" else "MD"
  
  exp_tot_str <- if (is_log) {
    sprintf("%d/%d (%.1f%%)", sum(as.integer(sub_df$ai_bin)), sum(as.integer(sub_df$exp_n)),
            100 * sum(sub_df$ai_bin) / sum(sub_df$exp_n))
  } else {
    sprintf("N = %d", sum(as.integer(sub_df$exp_n)))
  }
  ctrl_tot_str <- if (is_log) {
    sprintf("%d/%d (%.1f%%)", sum(as.integer(sub_df$ci_bin)), sum(as.integer(sub_df$ctrl_n)),
            100 * sum(sub_df$ci_bin) / sum(sub_df$ctrl_n))
  } else {
    sprintf("N = %d", sum(as.integer(sub_df$ctrl_n)))
  }
  
  if (k == 1) {
    return(list(
      outcome = out_name, Protocol_cat = sub_df$Protocol_category[1],
      Clinical_grp = sub_df$Clinical_Group[1], higher_bet = sub_df$Higher_Better[1],
      data_type = dtype, measure = meas, is_log = is_log, k = 1,
      studies_str = sub_df$Study[1],
      b = sub_df$yi[1], reml_se = sub_df$sei[1],
      reml_lb = sub_df$yi[1] - qnorm(0.975) * sub_df$sei[1],
      reml_ub = sub_df$yi[1] + qnorm(0.975) * sub_df$sei[1],
      reml_p  = 2 * pnorm(abs(sub_df$yi[1] / sub_df$sei[1]), lower.tail = FALSE),
      hksj_lb = NA_real_, hksj_ub = NA_real_, hksj_p = NA_real_,
      hk_mod_lb = NA_real_, hk_mod_ub = NA_real_, hk_mod_p = NA_real_,
      dl_est = NA_real_, dl_lb = NA_real_, dl_ub = NA_real_, dl_p = NA_real_,
      mh_est = NA_real_, mh_lb = NA_real_, mh_ub = NA_real_, mh_p = NA_real_,
      tau2 = 0, I2 = 0, H2 = 1, Q = 0, Qp = 1,
      pi_lb = NA_real_, pi_ub = NA_real_,
      weights = 100, exp_tot_str = exp_tot_str, ctrl_tot_str = ctrl_tot_str,
      rma_reml = NULL, rma_knha = NULL, data = sub_df
    ))
  }
  
  ctrl_opt <- list(stepadj = 0.5, maxiter = 1000)
  m_reml <- tryCatch(metafor::rma(yi = yi, vi = vi, data = sub_df, method = "REML", test = "z", control = ctrl_opt),
                     error = function(e) metafor::rma(yi = yi, vi = vi, data = sub_df, method = "DL", test = "z"))
  m_knha <- tryCatch(metafor::rma(yi = yi, vi = vi, data = sub_df, method = "REML", test = "knha", control = ctrl_opt),
                     error = function(e) metafor::rma(yi = yi, vi = vi, data = sub_df, method = "DL", test = "knha"))
  m_dl   <- metafor::rma(yi = yi, vi = vi, data = sub_df, method = "DL", test = "z")
  
  # IQWiG / Rover-Knapp-Hartung variance floor: prevents artificial HKSJ narrowing when Q << k-1
  b_hat     <- as.numeric(m_reml$b)
  se_hk_mod <- max(as.numeric(m_reml$se), as.numeric(m_knha$se))
  t_crit    <- qt(0.975, df = k - 1)
  hk_mod_lb <- b_hat - t_crit * se_hk_mod
  hk_mod_ub <- b_hat + t_crit * se_hk_mod
  hk_mod_p  <- 2 * pt(abs(b_hat / se_hk_mod), df = k - 1, lower.tail = FALSE)
  
  mh_vals <- c(NA_real_, NA_real_, NA_real_, NA_real_)
  if (is_log) {
    m_mh <- tryCatch(
      metafor::rma.mh(ai = ai_bin, n1i = exp_n, ci = ci_bin, n2i = ctrl_n,
                      data = sub_df, measure = "RR", add = 0.5, to = "only0"),
      error = function(e) NULL
    )
    if (!is.null(m_mh)) {
      mh_vals <- c(exp(as.numeric(m_mh$b)), exp(as.numeric(m_mh$ci.lb)), exp(as.numeric(m_mh$ci.ub)), as.numeric(m_mh$pval))
    }
  }
  
  pi_lb <- NA_real_
  pi_ub <- NA_real_
  if (k >= 3) {
    pr    <- stats::predict(m_knha)
    pi_lb <- if (!is.null(pr$pi.lb)) as.numeric(pr$pi.lb) else as.numeric(pr$cr.lb)
    pi_ub <- if (!is.null(pr$pi.ub)) as.numeric(pr$pi.ub) else as.numeric(pr$cr.ub)
  }
  
  list(
    outcome      = out_name,
    Protocol_cat = sub_df$Protocol_category[1],
    Clinical_grp = sub_df$Clinical_Group[1],
    higher_bet   = sub_df$Higher_Better[1],
    data_type    = dtype,
    measure      = meas,
    is_log       = is_log,
    k            = k,
    studies_str  = paste(sub_df$Study, collapse = "; "),
    b            = b_hat,
    reml_se      = as.numeric(m_reml$se),
    reml_lb      = as.numeric(m_reml$ci.lb),
    reml_ub      = as.numeric(m_reml$ci.ub),
    reml_p       = as.numeric(m_reml$pval),
    hksj_lb      = as.numeric(m_knha$ci.lb),
    hksj_ub      = as.numeric(m_knha$ci.ub),
    hksj_p       = as.numeric(m_knha$pval),
    hk_mod_lb    = hk_mod_lb,
    hk_mod_ub    = hk_mod_ub,
    hk_mod_p     = hk_mod_p,
    dl_est       = tr_fn(as.numeric(m_dl$b)),
    dl_lb        = tr_fn(as.numeric(m_dl$ci.lb)),
    dl_ub        = tr_fn(as.numeric(m_dl$ci.ub)),
    dl_p         = as.numeric(m_dl$pval),
    mh_est       = mh_vals[1],
    mh_lb        = mh_vals[2],
    mh_ub        = mh_vals[3],
    mh_p         = mh_vals[4],
    tau2         = as.numeric(m_reml$tau2),
    I2           = as.numeric(m_reml$I2),
    H2           = as.numeric(m_reml$H2),
    Q            = as.numeric(m_reml$QE),
    Qp           = as.numeric(m_reml$QEp),
    pi_lb        = pi_lb,
    pi_ub        = pi_ub,
    weights      = as.numeric(stats::weights(m_reml)),
    exp_tot_str  = exp_tot_str,
    ctrl_tot_str = ctrl_tot_str,
    rma_reml     = m_reml,
    rma_knha     = m_knha,
    data         = sub_df
  )
}

summarize_fit_row <- function(fit) {
  tr_fn <- if (fit$is_log) exp else identity
  tibble::tibble(
    Outcome            = fit$outcome,
    Protocol_Category  = fit$Protocol_cat,
    Clinical_Group     = fit$Clinical_grp,
    Measure            = fit$measure,
    k_Studies          = fit$k,
    Studies            = fit$studies_str,
    EUS_CDS_Pooled     = fit$exp_tot_str,
    ERCP_Pooled        = fit$ctrl_tot_str,
    REML_Estimate      = round(tr_fn(fit$b), 3),
    REML_Z_95CI_Low    = round(tr_fn(fit$reml_lb), 3),
    REML_Z_95CI_High   = round(tr_fn(fit$reml_ub), 3),
    REML_Z_p           = round(fit$reml_p, 4),
    HKSJ_95CI_Low      = round(tr_fn(fit$hksj_lb), 3),
    HKSJ_95CI_High     = round(tr_fn(fit$hksj_ub), 3),
    HKSJ_p             = round(fit$hksj_p, 4),
    Mod_HKSJ_95CI_Low  = round(tr_fn(fit$hk_mod_lb), 3),
    Mod_HKSJ_95CI_High = round(tr_fn(fit$hk_mod_ub), 3),
    Mod_HKSJ_p         = round(fit$hk_mod_p, 4),
    DL_Estimate        = round(fit$dl_est, 3),
    DL_95CI_Low        = round(fit$dl_lb, 3),
    DL_95CI_High       = round(fit$dl_ub, 3),
    MH_RR_Exact        = round(fit$mh_est, 3),
    MH_95CI_Low        = round(fit$mh_lb, 3),
    MH_95CI_High       = round(fit$mh_ub, 3),
    tau2               = round(fit$tau2, 4),
    I2_pct             = round(fit$I2, 1),
    Cochran_Q          = round(fit$Q, 2),
    Q_pval             = round(fit$Qp, 4),
    PI95_Low           = ifelse(is.na(fit$pi_lb), NA_real_, round(tr_fn(fit$pi_lb), 3)),
    PI95_High          = ifelse(is.na(fit$pi_ub), NA_real_, round(tr_fn(fit$pi_ub), 3))
  )
}

primary_outcomes_order <- outcome_registry |>
  dplyr::filter(Outcome %in% unique(dat$Outcome[dat$Role == "POOL"])) |>
  dplyr::pull(Outcome)

primary_fits <- purrr::set_names(primary_outcomes_order) |>
  purrr::map(~ fit_protocol_meta(dplyr::filter(dat, Role == "POOL", Outcome == .x), label_override = .x))

tbl_primary_pooled <- purrr::map_dfr(primary_fits, summarize_fit_row)
readr::write_csv(tbl_primary_pooled, file = base::file.path(dir_tables, "Step4_Primary_Pooled_MetaAnalysis_21_Outcomes.csv"))

harmonized_fits <- purrr::imap(harmonized_sets, ~ fit_protocol_meta(.x, label_override = .y))
tbl_harmonized_pooled <- purrr::map_dfr(harmonized_fits, summarize_fit_row)
readr::write_csv(tbl_harmonized_pooled, file = base::file.path(dir_tables, "Step4_Harmonized_Combined_Outcomes.csv"))

message("=== STEP 4 POOLED PRIMARY RESULTS (REML & MODIFIED HKSJ) ===")
print(tbl_primary_pooled |> dplyr::select(Outcome, Measure, k_Studies, REML_Estimate,
                                          REML_Z_95CI_Low, REML_Z_95CI_High, REML_Z_p,
                                          Mod_HKSJ_p, I2_pct))

# ------------------------------------------------------------------------------
# STEP 5: One Publication-Ready Summary Figure Per Result + Master Domain Forests
# ------------------------------------------------------------------------------
all_result_fits <- c(primary_fits, harmonized_fits)

purrr::iwalk(all_result_fits, function(fit_obj, nm) {
  prefix  <- ifelse(stringr::str_starts(nm, "Harmonized:"), "Harm_", "Prim_")
  eff_lbl <- ifelse(fit_obj$is_log, "Risk Ratio (RR, log scale)", paste0("Mean Difference (", fit_obj$outcome, ")"))
  cap_txt <- paste0(
    "Model: Random-effects REML diamond (95% Wald CI); Modified HKSJ small-sample inference reported in summary row.",
    if (fit_obj$k >= 3) " Purple bar denotes 95% Prediction Interval." else " Prediction interval omitted (requires k >= 3).",
    if (fit_obj$is_log) " Continuity correction (+0.5) applied only to zero-event cells." else " Medians/IQRs converted to Mean +/- SD per protocol."
  )
  
  fig_res <- build_left_table_forest(
    study_rows    = fit_obj$data,
    meta_fit      = fit_obj,
    title_text    = fit_obj$outcome,
    subtitle_text = sprintf("Protocol Category: %s   |   Clinical Domain: %s   |   Studies Pooled: k = %d",
                            fit_obj$Protocol_cat, fit_obj$Clinical_grp, fit_obj$k),
    caption_text  = cap_txt,
    is_log        = fit_obj$is_log,
    effect_name   = eff_lbl,
    higher_better = fit_obj$higher_bet,
    col_headers   = c("Study [Analyzed Cohort]", "EUS-CDS", "ERCP", "REML Wt", paste0(fit_obj$measure, " [95% CI]"))
  )
  save_pub_figure(fig_res, paste0(prefix, nm), dir_step5,
                  width = 14.2, height = max(4.6, 0.52 * fit_obj$k + 3.1))
})

bin_summary_df <- tbl_primary_pooled |>
  dplyr::filter(Measure == "RR") |>
  dplyr::left_join(dplyr::select(outcome_registry, Outcome, Higher_Better), by = "Outcome") |>
  dplyr::mutate(
    Direction_Note = ifelse(Higher_Better, "(>1 Favours EUS-CDS)", "(<1 Favours EUS-CDS)"),
    Display_Label  = sprintf("%s %s", Outcome, Direction_Note),
    Est_Label      = sprintf("%.2f [%.2f, %.2f]", REML_Estimate, REML_Z_95CI_Low, REML_Z_95CI_High),
    Het_Label      = sprintf("k=%d | I2=%.0f%%", k_Studies, I2_pct),
    Sig_Flag       = ifelse(REML_Z_p < 0.05, "REML p < 0.05", "Non-significant")
  ) |>
  dplyr::arrange(Clinical_Group, dplyr::desc(Outcome)) |>
  dplyr::mutate(y_idx = dplyr::row_number())

p_master_bin_tbl <- ggplot(bin_summary_df, aes(y = y_idx)) +
  geom_hline(yintercept = max(bin_summary_df$y_idx) + 0.65, linewidth = 0.8, colour = "#0F172A") +
  annotate("text", x = 0.01, y = max(bin_summary_df$y_idx) + 1.1, label = "Pooled Binary Outcome", hjust = 0, fontface = "bold", size = 3.2) +
  annotate("text", x = 0.54, y = max(bin_summary_df$y_idx) + 1.1, label = "EUS-CDS", hjust = 0, fontface = "bold", size = 3.2) +
  annotate("text", x = 0.68, y = max(bin_summary_df$y_idx) + 1.1, label = "ERCP", hjust = 0, fontface = "bold", size = 3.2) +
  annotate("text", x = 0.82, y = max(bin_summary_df$y_idx) + 1.1, label = "RR [95% CI]", hjust = 0, fontface = "bold", size = 3.2) +
  geom_text(aes(x = 0.01, label = Display_Label),   hjust = 0, size = 2.95, colour = "#1E293B") +
  geom_text(aes(x = 0.54, label = EUS_CDS_Pooled),  hjust = 0, size = 2.85, colour = "#334155") +
  geom_text(aes(x = 0.68, label = ERCP_Pooled),     hjust = 0, size = 2.85, colour = "#334155") +
  geom_text(aes(x = 0.82, label = Est_Label),       hjust = 0, size = 2.95, fontface = "bold", colour = "#0F172A") +
  scale_x_continuous(limits = c(0, 1.02), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0.4, max(bin_summary_df$y_idx) + 1.6), expand = c(0, 0)) +
  theme_void()

p_master_bin_for <- ggplot(bin_summary_df, aes(y = y_idx)) +
  geom_hline(yintercept = max(bin_summary_df$y_idx) + 0.65, linewidth = 0.8, colour = "#0F172A") +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "#64748B", linewidth = 0.6) +
  geom_segment(aes(x = pmax(REML_Z_95CI_Low, 0.02), xend = pmin(REML_Z_95CI_High, 10), yend = y_idx, colour = Sig_Flag),
               linewidth = 0.8) +
  geom_point(aes(x = REML_Estimate, colour = Sig_Flag), shape = 18, size = 3.8) +
  geom_text(aes(x = 9.8, label = Het_Label), hjust = 1, size = 2.65, colour = "#475569") +
  scale_x_log10(limits = c(0.02, 11), breaks = c(0.05, 0.1, 0.2, 0.5, 1, 2, 5)) +
  scale_y_continuous(limits = c(0.4, max(bin_summary_df$y_idx) + 1.6), expand = c(0, 0)) +
  scale_colour_manual(values = c("REML p < 0.05" = pal_pub$red, "Non-significant" = pal_pub$navy)) +
  labs(x = "Pooled Risk Ratio (log scale)", y = NULL, colour = NULL) +
  theme_minimal(base_size = 9.5) +
  theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        legend.position = "bottom", axis.line.x = element_line(colour = "#1E293B"))

fig_master_bin <- (p_master_bin_tbl + p_master_bin_for + patchwork::plot_layout(widths = c(1.65, 1.0))) +
  patchwork::plot_annotation(
    title    = "Master Pooled Summary: All 17 Binary Endpoints (EUS-CDS vs ERCP Before Pancreatoduodenectomy)",
    subtitle = "Random-effects REML Risk Ratios (RR [95% CI]). Note directional orientation per outcome label."
  )
save_pub_figure(fig_master_bin, "Step5_Master_Overview_Binary_Outcomes", dir_master, width = 15, height = 9.5)

cont_summary_df <- tbl_primary_pooled |>
  dplyr::filter(Measure == "MD") |>
  dplyr::mutate(Facet_Title = sprintf("%s\n(k = %d, I2 = %.1f%%)", Outcome, k_Studies, I2_pct))

p_master_cont <- ggplot(cont_summary_df, aes(x = REML_Estimate, y = Facet_Title)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "#64748B", linewidth = 0.6) +
  geom_segment(aes(x = REML_Z_95CI_Low, xend = REML_Z_95CI_High, yend = Facet_Title),
               colour = pal_pub$navy, linewidth = 1.1) +
  geom_point(shape = 18, size = 4.5, colour = pal_pub$red) +
  geom_label(aes(label = sprintf("MD %.1f [%.1f, %.1f]\nREML p = %s | Mod-HKSJ p = %s",
                                 REML_Estimate, REML_Z_95CI_Low, REML_Z_95CI_High,
                                 fmt_p(REML_Z_p), fmt_p(Mod_HKSJ_p))),
             nudge_y = 0.28, size = 2.8, linewidth = 0.2, fill = "#F8FAFC") +
  facet_wrap(~ Outcome, scales = "free", ncol = 2) +
  labs(
    title    = "Master Pooled Summary: Continuous Intraoperative & Recovery Endpoints",
    subtitle = "Random-effects REML Mean Differences (EUS-CDS minus ERCP; negative values favour EUS-CDS)",
    x        = "Pooled Mean Difference (MD [95% CI])", y = NULL
  ) +
  theme_pub(base_size = 10) +
  theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank())

save_pub_figure(p_master_cont, "Step5_Master_Overview_Continuous_Outcomes", dir_master, width = 12.5, height = 7.5)

# ------------------------------------------------------------------------------
# STEP 6: Publication Bias & Small-Study Effects (Funnel Plots + Doi/LFK Index)
# ------------------------------------------------------------------------------
# Inverse-variance cumulative-weight Doi plot & LFK Index (Furuya-Kanamori et al., 2018)
compute_doi_lfk <- function(yi, vi) {
  ord  <- order(yi)
  yi_s <- yi[ord]
  vi_s <- vi[ord]
  se_s <- sqrt(vi_s)
  w_s  <- 1 / vi_s
  k    <- length(yi_s)
  
  cum_pct  <- (cumsum(w_s) - 0.5 * w_s) / sum(w_s)
  z_signed <- qnorm(pmin(pmax(cum_pct, 1e-6), 1 - 1e-6))
  z_abs    <- abs(z_signed)
  anchor   <- mean(yi_s[which.min(z_abs)])
  
  # Trapezoidal integration of effect deviation across folded |Z|
  dz  <- diff(z_signed)
  dev <- (yi_s - anchor) / se_s
  lfk <- if (k >= 2 && diff(range(z_signed)) > 0) {
    (5 / (2 * diff(range(z_signed)))) * sum(0.5 * (dev[-1] + dev[-k]) * dz)
  } else {
    0
  }
  
  asym_cat <- dplyr::case_when(
    abs(lfk) <= 1 ~ "No asymmetry (|LFK| <= 1)",
    abs(lfk) <= 2 ~ "Minor asymmetry (1 < |LFK| <= 2)",
    TRUE          ~ "Major asymmetry (|LFK| > 2)"
  )
  list(lfk = lfk, category = asym_cat, df = tibble::tibble(es = yi_s, z_abs = z_abs, anchor = anchor))
}

k3_fits <- purrr::keep(c(primary_fits, harmonized_fits), ~ .x$k >= 3)

bias_rows <- purrr::imap_dfr(k3_fits, function(fit_obj, nm) {
  eg <- tryCatch(metafor::regtest(fit_obj$rma_reml, model = "lm"), error = function(e) NULL)
  bg <- tryCatch(metafor::ranktest(fit_obj$rma_reml), error = function(e) NULL)
  tf <- tryCatch(metafor::trimfill(fit_obj$rma_reml), error = function(e) NULL)
  dl <- compute_doi_lfk(fit_obj$data$yi, fit_obj$data$vi)
  
  peters_p <- NA_real_
  if (fit_obj$is_log && fit_obj$k >= 3) {
    inv_n <- 1 / (fit_obj$data$exp_n + fit_obj$data$ctrl_n)
    pt_m  <- tryCatch(stats::lm(fit_obj$data$yi ~ inv_n, weights = 1 / fit_obj$data$vi), error = function(e) NULL)
    if (!is.null(pt_m) && nrow(summary(pt_m)$coefficients) >= 2) {
      peters_p <- summary(pt_m)$coefficients[2, 4]
    }
  }
  
  tr_fn <- if (fit_obj$is_log) exp else identity
  tibble::tibble(
    Outcome            = nm,
    k_Studies          = fit_obj$k,
    Measure            = fit_obj$measure,
    Original_Est       = round(tr_fn(fit_obj$b), 3),
    Egger_z            = if (!is.null(eg)) round(as.numeric(eg$zval), 3) else NA_real_,
    Egger_p            = if (!is.null(eg)) round(as.numeric(eg$pval), 4) else NA_real_,
    Peters_p           = round(peters_p, 4),
    Begg_Kendall_tau   = if (!is.null(bg)) round(as.numeric(bg$tau), 3) else NA_real_,
    Begg_p             = if (!is.null(bg)) round(as.numeric(bg$pval), 4) else NA_real_,
    LFK_Index          = round(dl$lfk, 2),
    LFK_Interpretation = dl$category,
    TrimFill_Imputed_k = if (!is.null(tf)) as.integer(tf$k0) else NA_integer_,
    TrimFill_Adj_Est   = if (!is.null(tf)) round(tr_fn(as.numeric(tf$b)), 3) else NA_real_
  )
})

readr::write_csv(bias_rows, file = base::file.path(dir_tables, "Step6_Publication_Bias_SmallStudy_Metrics.csv"))

primary_k3_fits <- purrr::keep(primary_fits, ~ .x$k >= 3)

funnel_panels <- purrr::imap(primary_k3_fits, function(fit_obj, nm) {
  df_f   <- fit_obj$data
  max_se <- max(df_f$sei) * 1.22
  se_seq <- seq(0, max_se, length.out = 200)
  
  poly_p01 <- tibble::tibble(x = c(-qnorm(0.995) * se_seq, rev(qnorm(0.995) * se_seq)), y = c(se_seq, rev(se_seq)))
  poly_p05 <- tibble::tibble(x = c(-qnorm(0.975) * se_seq, rev(qnorm(0.975) * se_seq)), y = c(se_seq, rev(se_seq)))
  poly_p10 <- tibble::tibble(x = c(-qnorm(0.950) * se_seq, rev(qnorm(0.950) * se_seq)), y = c(se_seq, rev(se_seq)))
  
  tf <- tryCatch(metafor::trimfill(fit_obj$rma_reml), error = function(e) NULL)
  tf_df <- if (!is.null(tf) && any(tf$fill)) {
    tibble::tibble(yi = as.numeric(tf$yi)[tf$fill], sei = sqrt(as.numeric(tf$vi)[tf$fill]))
  } else {
    tibble::tibble(yi = numeric(0), sei = numeric(0))
  }
  
  b_row   <- dplyr::filter(bias_rows, Outcome == nm)
  sub_lbl <- sprintf("Egger p = %s | LFK = %.2f | Trim-Fill k0 = %s",
                     fmt_p(b_row$Egger_p), b_row$LFK_Index, as.character(b_row$TrimFill_Imputed_k))
  x_lim   <- max(abs(c(df_f$yi, fit_obj$b)), qnorm(0.995) * max_se) * 1.08
  
  p_f <- ggplot() +
    geom_polygon(data = poly_p01, aes(x = x, y = y), fill = "#E2E8F0", alpha = 0.55) +
    geom_polygon(data = poly_p05, aes(x = x, y = y), fill = "#CBD5E1", alpha = 0.65) +
    geom_polygon(data = poly_p10, aes(x = x, y = y), fill = "white") +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "#64748B", linewidth = 0.5) +
    geom_vline(xintercept = fit_obj$b, linetype = "solid", colour = pal_pub$red, linewidth = 0.65) +
    geom_line(data = tibble::tibble(x = fit_obj$b - 1.96 * se_seq, y = se_seq), aes(x = x, y = y),
              linetype = "dotted", colour = pal_pub$navy, linewidth = 0.5) +
    geom_line(data = tibble::tibble(x = fit_obj$b + 1.96 * se_seq, y = se_seq), aes(x = x, y = y),
              linetype = "dotted", colour = pal_pub$navy, linewidth = 0.5) +
    geom_point(data = df_f, aes(x = yi, y = sei), size = 3.2, colour = pal_pub$navy) +
    ggrepel::geom_text_repel(data = df_f, aes(x = yi, y = sei, label = Study), size = 2.6, max.overlaps = 10)
  
  if (nrow(tf_df) > 0) {
    p_f <- p_f + geom_point(data = tf_df, aes(x = yi, y = sei), size = 3.2, shape = 21,
                            fill = "white", colour = pal_pub$red, stroke = 1)
  }
  
  p_f +
    scale_y_reverse(limits = c(max_se, 0), expand = c(0, 0)) +
    scale_x_continuous(limits = c(-x_lim, x_lim)) +
    labs(
      title    = stringr::str_trunc(nm, 42),
      subtitle = sub_lbl,
      x        = ifelse(fit_obj$is_log, "Log Risk Ratio", "Mean Difference"),
      y        = "Standard Error"
    ) +
    theme_pub(base_size = 8.8)
})

fig_funnels <- patchwork::wrap_plots(funnel_panels, ncol = 3) +
  patchwork::plot_annotation(
    title    = "Contour-Enhanced Funnel Plots & Trim-and-Fill Small-Study Assessment (Outcomes with k >= 3)",
    subtitle = "White cone: p > 0.10 | Medium grey: 0.05 < p <= 0.10 | Light grey: 0.01 < p <= 0.05 | Outer white: p <= 0.01. Open red circles = Trim-and-Fill imputed.",
    caption  = "Note: Per Cochrane Handbook, regression asymmetry tests have low statistical power when k < 10; interpret alongside LFK index."
  )
save_pub_figure(fig_funnels, "Step6_Contour_Enhanced_Funnel_Plots", dir_bias, width = 15, height = 11.5)

doi_panels <- purrr::imap(primary_k3_fits, function(fit_obj, nm) {
  dl <- compute_doi_lfk(fit_obj$data$yi, fit_obj$data$vi)
  ggplot(dl$df, aes(x = es, y = z_abs)) +
    geom_vline(xintercept = dl$df$anchor[1], linetype = "dashed", colour = pal_pub$red, linewidth = 0.6) +
    geom_line(colour = pal_pub$navy, linewidth = 0.75) +
    geom_point(size = 3, colour = pal_pub$blue) +
    scale_y_reverse() +
    labs(
      title    = stringr::str_trunc(nm, 42),
      subtitle = sprintf("LFK = %.2f (%s)", dl$lfk, dl$category),
      x        = ifelse(fit_obj$is_log, "Log Risk Ratio", "Mean Difference"),
      y        = "|Z|-Score"
    ) +
    theme_pub(base_size = 8.8)
})

fig_doi <- patchwork::wrap_plots(doi_panels, ncol = 3) +
  patchwork::plot_annotation(
    title    = "Doi Plots & LFK Asymmetry Index Across Primary Pooled Outcomes (k >= 3)",
    subtitle = "Doi plots visualize precision-rank symmetry when k < 10 (|LFK| <= 1: symmetric; 1-2: minor asymmetry; >2: major asymmetry)"
  )
save_pub_figure(fig_doi, "Step6_Doi_Plots_LFK_Index", dir_bias, width = 15, height = 11)

# ------------------------------------------------------------------------------
# STEP 7: Advanced Discretional Analyses for Clinical & Methodological Rigor
# ------------------------------------------------------------------------------
build_scenario_dataset <- function(outcome_str, fritzsche_mode = "PSM", janet_mode = "AsTreated", belfil_surv = FALSE, fritz_iqr = FALSE) {
  rows     <- dat |> dplyr::filter(Outcome == outcome_str, Role %in% c("POOL", "SENS"))
  out_list <- list()
  
  f_rows <- dplyr::filter(rows, Study == "Fritzsche 2025")
  if (nrow(f_rows) > 0) {
    if (fritz_iqr && any(f_rows$ES_number == 39)) {
      out_list$f <- dplyr::filter(f_rows, ES_number == 39)
    } else if (fritzsche_mode == "Unmatched" && any(stringr::str_detect(f_rows$Dataset, "^unmatched"))) {
      out_list$f <- dplyr::filter(f_rows, stringr::str_detect(Dataset, "^unmatched")) |> dplyr::slice(1)
    } else {
      out_list$f <- dplyr::filter(f_rows, Role == "POOL") |> dplyr::slice(1)
    }
  }
  
  j_rows <- dplyr::filter(rows, Study == "Janet 2023")
  if (nrow(j_rows) > 0) {
    if (janet_mode == "ITT" && any(stringr::str_detect(j_rows$Dataset, "^ITT"))) {
      out_list$j <- dplyr::filter(j_rows, stringr::str_detect(Dataset, "^ITT")) |> dplyr::slice(1)
    } else {
      out_list$j <- dplyr::filter(j_rows, Role == "POOL") |> dplyr::slice(1)
    }
  }
  
  b_rows <- dplyr::filter(rows, Study == "Belfil 2026")
  if (nrow(b_rows) > 0) {
    if (belfil_surv && any(b_rows$ES_number == 91)) {
      out_list$b <- dplyr::filter(b_rows, ES_number == 91)
    } else {
      out_list$b <- dplyr::filter(b_rows, Role == "POOL") |> dplyr::slice(1)
    }
  }
  
  dplyr::bind_rows(out_list)
}

sens_scenarios <- tibble::tribble(
  ~Scenario_ID, ~Scenario_Label,                             ~f_mode,     ~j_mode,     ~b_surv, ~f_iqr,
  "S0_Primary", "Primary (Fritzsche PSM + Janet As-Treated)", "PSM",       "AsTreated", FALSE,   FALSE,
  "S1_Unmatch", "Sens 1: Fritzsche Unmatched Cohort",         "Unmatched", "AsTreated", FALSE,   FALSE,
  "S2_ITT",     "Sens 2: Janet First-Intent (ITT) Cohort",    "PSM",       "ITT",       FALSE,   FALSE,
  "S3_Both",    "Sens 3: Unmatched Fritzsche + ITT Janet",    "Unmatched", "ITT",       FALSE,   FALSE,
  "S4_AltDef",  "Sens 4: Alt Definitions (IQR LOS / Surv CD)","PSM",       "AsTreated", TRUE,    TRUE
)

key_sens_outcomes <- c(
  "CR-POPF grade B/C", "Clavien-Dindo >= IIIa", "Perioperative mortality",
  "Recurrent biliary obstruction / stent dysfunction before surgery",
  "Overall postoperative complications", "Delayed gastric emptying grade B/C",
  "Post-pancreatectomy haemorrhage grade B/C", "Preoperative (drainage-related) adverse events",
  "Postoperative length of stay (days)", "Operative time (min)"
)

sens_matrix_df <- tidyr::expand_grid(Outcome = key_sens_outcomes, Scenario_ID = sens_scenarios$Scenario_ID) |>
  dplyr::left_join(sens_scenarios, by = "Scenario_ID") |>
  purrr::pmap_dfr(function(Outcome, Scenario_ID, Scenario_Label, f_mode, j_mode, b_surv, f_iqr) {
    s_dat <- build_scenario_dataset(Outcome, f_mode, j_mode, b_surv, f_iqr)
    fit   <- fit_protocol_meta(s_dat, label_override = Outcome)
    if (is.null(fit) || fit$k < 2) return(NULL)
    tr_fn <- if (fit$is_log) exp else identity
    tibble::tibble(
      Outcome        = Outcome,
      Scenario_ID    = Scenario_ID,
      Scenario_Label = Scenario_Label,
      Measure        = fit$measure,
      k              = fit$k,
      Estimate       = round(tr_fn(fit$b), 3),
      CI_Low         = round(tr_fn(fit$reml_lb), 3),
      CI_High        = round(tr_fn(fit$reml_ub), 3),
      REML_p         = round(fit$reml_p, 4),
      I2_pct         = round(fit$I2, 1)
    )
  })

readr::write_csv(sens_matrix_df, file = base::file.path(dir_tables, "Step7A_Sensitivity_Cohort_Matrix.csv"))

p_sens_bin <- sens_matrix_df |>
  dplyr::filter(Measure == "RR") |>
  ggplot(aes(x = Estimate, y = Scenario_Label, colour = Scenario_ID)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "#64748B", linewidth = 0.5) +
  geom_segment(aes(x = pmax(CI_Low, 0.015), xend = pmin(CI_High, 12), yend = Scenario_Label), linewidth = 0.8) +
  geom_point(size = 2.8) +
  scale_x_log10(breaks = c(0.05, 0.2, 0.5, 1, 2, 5)) +
  scale_colour_manual(values = c(pal_pub$navy, pal_pub$blue, pal_pub$teal, pal_pub$amber, pal_pub$purple)) +
  facet_wrap(~ Outcome, scales = "free_x", ncol = 2) +
  labs(
    title    = "Sensitivity Robustness Across Cohort Definitions (PSM vs Unmatched; As-Treated vs ITT)",
    subtitle = "Evaluating stability of pooled REML Risk Ratios (RR [95% CI]) across all alternative extraction tiers",
    x = "Pooled Risk Ratio (log scale)", y = NULL
  ) +
  theme_pub(base_size = 9) +
  theme(legend.position = "none")

save_pub_figure(p_sens_bin, "Step7A_Sensitivity_Robustness_Binary", dir_extra, width = 14, height = 10)

loo_df <- purrr::imap_dfr(primary_k3_fits, function(fit_obj, nm) {
  l_res <- metafor::leave1out(fit_obj$rma_reml)
  tr_fn <- if (fit_obj$is_log) exp else identity
  tibble::tibble(
    Outcome       = nm,
    Measure       = fit_obj$measure,
    Omitted_Study = fit_obj$data$Study,
    Estimate      = round(tr_fn(as.numeric(l_res$estimate)), 3),
    CI_Low        = round(tr_fn(as.numeric(l_res$ci.lb)), 3),
    CI_High       = round(tr_fn(as.numeric(l_res$ci.ub)), 3),
    pval          = round(as.numeric(l_res$pval), 4),
    I2_Remaining  = round(as.numeric(l_res$I2), 1)
  )
})

readr::write_csv(loo_df, file = base::file.path(dir_tables, "Step7B_Leave_One_Out_Diagnostics.csv"))

p_loo <- ggplot(loo_df, aes(x = Estimate, y = paste0("Omit ", Omitted_Study))) +
  geom_vline(
    data = tibble::tibble(Outcome = names(primary_k3_fits), ref = ifelse(purrr::map_lgl(primary_k3_fits, "is_log"), 1, 0)),
    aes(xintercept = ref), linetype = "dashed", colour = "#64748B"
  ) +
  geom_segment(aes(x = CI_Low, xend = CI_High, yend = paste0("Omit ", Omitted_Study)),
               colour = pal_pub$blue, linewidth = 0.9) +
  geom_point(size = 3.2, colour = pal_pub$red) +
  geom_text(aes(label = sprintf("I2=%.0f%% (p=%s)", I2_Remaining, fmt_p(pval))),
            vjust = -0.85, size = 2.6, colour = "#334155") +
  facet_wrap(~ Outcome, scales = "free", ncol = 3) +
  labs(
    title    = "Leave-One-Out Sensitivity & Heterogeneity Diagnostics (All Primary Outcomes with k = 3)",
    subtitle = "Note: Omitting Belfil 2026 resolves Postoperative LOS heterogeneity from I2 = 78.5% to I2 = 0% (MD -3.50 days, p = 0.015)",
    x = "Recalculated Pooled Estimate [95% CI]", y = NULL
  ) +
  theme_pub(base_size = 9)

save_pub_figure(p_loo, "Step7B_Leave_One_Out_Influence_Plot", dir_extra, width = 14.5, height = 9.5)

sof_df <- purrr::map_dfr(purrr::keep(primary_fits, "is_log"), function(fit_obj) {
  cer <- sum(fit_obj$data$ci_bin) / sum(fit_obj$data$ctrl_n)
  rr  <- exp(fit_obj$b)
  lo  <- exp(fit_obj$reml_lb)
  hi  <- exp(fit_obj$reml_ub)
  
  ard_1000    <- 1000 * cer * (rr - 1)
  ard_lo_1000 <- 1000 * cer * (lo - 1)
  ard_hi_1000 <- 1000 * cer * (hi - 1)
  arr_abs     <- abs(cer * (rr - 1))
  
  tibble::tibble(
    Outcome                  = fit_obj$outcome,
    Clinical_Group           = fit_obj$Clinical_grp,
    Higher_Better            = fit_obj$higher_bet,
    k_Studies                = fit_obj$k,
    Total_Patients           = sum(fit_obj$data$exp_n + fit_obj$data$ctrl_n),
    ERCP_Baseline_per_1000   = round(1000 * cer, 1),
    EUSCDS_Expected_per_1000 = round(1000 * cer * rr, 1),
    Abs_Diff_per_1000        = round(ard_1000, 1),
    Abs_Diff_95CI_Low        = round(ard_lo_1000, 1),
    Abs_Diff_95CI_High       = round(ard_hi_1000, 1),
    Point_NNT_or_NNH         = ifelse(arr_abs > 0.001, ceiling(1 / arr_abs), NA_real_),
    Direction                = dplyr::case_when(
      (!fit_obj$higher_bet & ard_1000 < 0) | (fit_obj$higher_bet & ard_1000 > 0) ~ "Favours EUS-CDS",
      TRUE ~ "Favours ERCP / Neutral"
    )
  )
})

readr::write_csv(sof_df, file = base::file.path(dir_tables, "Step7C_Clinical_Translation_GRADE_SOF_per1000.csv"))

p_sof <- ggplot(sof_df, aes(x = Abs_Diff_per_1000, y = stats::reorder(Outcome, -Abs_Diff_per_1000), colour = Direction)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "#475569", linewidth = 0.6) +
  geom_segment(aes(x = pmax(Abs_Diff_95CI_Low, -450), xend = pmin(Abs_Diff_95CI_High, 450),
                   yend = stats::reorder(Outcome, -Abs_Diff_per_1000)), linewidth = 0.85) +
  geom_point(size = 3.4) +
  geom_text(aes(label = sprintf("%+.0f / 1,000", Abs_Diff_per_1000),
                hjust = ifelse(Abs_Diff_per_1000 < 0, 1.25, -0.25)),
            size = 2.8, fontface = "bold", show.legend = FALSE) +
  scale_x_continuous(limits = c(-480, 480)) +
  scale_colour_manual(values = c("Favours EUS-CDS" = pal_pub$teal, "Favours ERCP / Neutral" = pal_pub$amber)) +
  labs(
    title    = "GRADE Clinical Risk Translation: Anticipated Absolute Event Difference per 1,000 Resected PD Patients",
    subtitle = "Derived from pooled REML Risk Ratios applied to pooled ERCP transpapillary baseline event rates",
    x        = "Anticipated Absolute Difference with EUS-CDS vs ERCP (Events per 1,000 Patients [95% CI])",
    y        = NULL, colour = "Point Estimate Clinical Direction"
  ) +
  theme_pub(base_size = 9.5)

save_pub_figure(p_sof, "Step7C_GRADE_Absolute_Risk_Translation_per1000", dir_extra, width = 14, height = 8.5)

all_generated_files <- list.files(out_root, recursive = TRUE)
writeLines(all_generated_files, base::file.path(out_root, "00_MANIFEST_GENERATED_FILES.txt"))
message(sprintf("\nPipeline complete. %d publication-ready tables and figures saved to: %s",
                length(all_generated_files), out_root))
