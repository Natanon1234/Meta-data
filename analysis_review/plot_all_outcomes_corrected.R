# Reproducible EUS-CDS vs ERCP meta-analysis using verified source extraction.
# Run from repository root:
#   Rscript --vanilla analysis_review/plot_all_outcomes_corrected.R
# Requires package: metafor

suppressPackageStartupMessages(library(metafor))

base_dir <- "analysis_review"
fig_dir <- file.path(base_dir, "figures_v3")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

file_in <- file.path(base_dir, "newdata_corrected.csv")
dat <- read.csv(file_in, stringsAsFactors = FALSE, check.names = FALSE,
                na.strings = c("", "NA"))
required <- c("ES_number", "Study", "Outcome", "Type", "Exp_value", "Exp_n",
              "Ctrl_value", "Ctrl_n", "Analysis_set", "Source_location")
stopifnot(all(required %in% names(dat)), !anyDuplicated(dat$ES_number))
for (v in c("ES_number", "Exp_value", "Exp_n", "Ctrl_value", "Ctrl_n")) {
  dat[[v]] <- as.numeric(dat[[v]])
}
stopifnot(all(dat$Type[!is.na(dat$Type)] %in%
                c("counts", "mean+sd", "mean+ci", "med-iqr")))

primary_specs <- list(
  "Strict CR-POPF (grade B/C)" = c(8, 31),
  "Broad reported pancreatic fistula (exploratory)" = c(8, 31, 74),
  "Major morbidity (Clavien-Dindo >=III)" = c(10, 38),
  "Any postoperative morbidity" = c(11, 39, 73),
  "Reported postoperative mortality" = c(18, 45, 82),
  "R0 resection" = c(21, 48),
  "Drainage technical success" = c(26, 53, 66),
  "Drainage clinical success" = c(25, 52, 3)
)
sensitivity_specs <- list(
  "Any postoperative morbidity (Janet ITT sensitivity)" = c(11, 39, 56),
  "Reported postoperative mortality (Janet ITT sensitivity)" = c(18, 45, 57),
  "Broad reported pancreatic fistula (Janet ITT sensitivity)" = c(8, 31, 61)
)

fit_one <- function(label, es_ids) {
  d <- dat[match(es_ids, dat$ES_number), , drop = FALSE]
  stopifnot(!any(is.na(d$ES_number)), all(d$Type == "counts"),
            all(d$Exp_value >= 0 & d$Exp_value <= d$Exp_n),
            all(d$Ctrl_value >= 0 & d$Ctrl_value <= d$Ctrl_n))
  es <- escalc(measure = "RR", ai = Exp_value, bi = Exp_n - Exp_value,
               ci = Ctrl_value, di = Ctrl_n - Ctrl_value, data = d,
               slab = d$Study)
  fit <- rma(yi, vi, data = es, method = "DL", test = "z")
  list(data = d, es = es, fit = fit, label = label)
}
collect_summary <- function(fits, analysis_label) {
  do.call(rbind, lapply(fits, function(x) {
    r <- x$fit
    data.frame(analysis_set=analysis_label, outcome=x$label, k=r$k,
      eus_events=sum(x$data$Exp_value), eus_n=sum(x$data$Exp_n),
      ercp_events=sum(x$data$Ctrl_value), ercp_n=sum(x$data$Ctrl_n),
      eus_rate=sum(x$data$Exp_value)/sum(x$data$Exp_n),
      ercp_rate=sum(x$data$Ctrl_value)/sum(x$data$Ctrl_n),
      RR=exp(as.numeric(r$b)), CI_low=exp(r$ci.lb), CI_high=exp(r$ci.ub),
      p=r$pval, Q=r$QE, Q_df=r$k-r$p, Q_p=r$QEp, I2=r$I2, tau2_DL=r$tau2,
      studies=paste(x$data$Study,collapse=" | "),
      ES_numbers=paste(x$data$ES_number,collapse=","),
      stringsAsFactors=FALSE)
  }))
}
primary_fits <- lapply(names(primary_specs), function(nm) fit_one(nm, primary_specs[[nm]]))
sensitivity_fits <- lapply(names(sensitivity_specs), function(nm) fit_one(nm, sensitivity_specs[[nm]]))
write.csv(collect_summary(primary_fits,"Primary actual-treatment / drainage ITT"),
          file.path(base_dir,"model_summary.csv"),row.names=FALSE)
write.csv(collect_summary(sensitivity_fits,"Janet ITT sensitivity"),
          file.path(base_dir,"model_summary_ITT_sensitivity.csv"),row.names=FALSE)

pdf(file.path(fig_dir,"primary_pooled_outcomes.pdf"),width=10,height=7,
    onefile=TRUE,useDingbats=FALSE)
for (x in primary_fits) forest(x$fit,slab=x$data$Study,atransf=exp,
  xlab="Risk ratio (EUS-CDS vs ERCP)",refline=0,main=x$label)
dev.off()
pdf(file.path(fig_dir,"janet_ITT_sensitivity.pdf"),width=10,height=7,
    onefile=TRUE,useDingbats=FALSE)
for (x in sensitivity_fits) forest(x$fit,slab=x$data$Study,atransf=exp,
  xlab="Risk ratio (EUS-CDS vs ERCP)",refline=0,main=x$label)
dev.off()

not_pooled <- data.frame(
 outcome=c("Preoperative stent dysfunction","Bile leak / PPH / DGE",
           "Postoperative length of stay","Infection / collection"),
 reason=c(
  "Obstruction and migration are reported separately; a de-duplicated patient-level composite is unavailable.",
  "Grades and endpoint definitions are not aligned across studies.",
  "Medians/IQRs and mean/bootstrap CI formats differ; conversions would be assumption-dependent.",
  "Belfil reports abdominal abscess, Janet intra-abdominal collection, and Fritzsche surgical-site infection."
 ),stringsAsFactors=FALSE)
write.csv(not_pooled,file.path(base_dir,"outcomes_not_pooled.csv"),row.names=FALSE)
message("Completed primary and Janet ITT sensitivity models. Non-harmonized outcomes were not pooled.")
