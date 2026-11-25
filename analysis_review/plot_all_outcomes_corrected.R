# EUS-CDS vs ERCP before pancreatoduodenectomy
# Full-text-verified study extraction; original 16-column layout retained.
# Run from repository root:
#   Rscript --vanilla analysis_review/plot_all_outcomes_corrected.R
# Requires: metafor

suppressPackageStartupMessages(library(metafor))

infile <- "analysis_review/newdata_corrected.csv"
outdir <- "analysis_review/results"
dir.create(outdir, recursive=TRUE, showWarnings=FALSE)

d <- read.csv(infile, stringsAsFactors=FALSE, check.names=FALSE,
              na.strings=c("", "NA"))
need <- c("ES_number","Study","Outcome","Source_outcome","Type",
          "Exp_value","Exp_disp","Exp_n","Ctrl_value","Ctrl_disp","Ctrl_n",
          "Analysis_set","note")
stopifnot(all(need %in% names(d)))
d$ES_number <- as.numeric(d$ES_number)
for (v in c("Exp_value","Exp_n","Ctrl_value","Ctrl_n")) d[[v]] <- as.numeric(d[[v]])
stopifnot(!anyDuplicated(d$ES_number))

get_rows <- function(ids) {
  x <- d[match(ids,d$ES_number),,drop=FALSE]
  if (anyNA(x$ES_number)) stop("Missing ES_number: ",paste(ids[is.na(x$ES_number)],collapse=","))
  x
}

fit_rr <- function(label, ids, note="") {
  x <- get_rows(ids)
  stopifnot(all(x$Type=="counts"))
  es <- escalc(measure="RR",ai=Exp_value,bi=Exp_n-Exp_value,
               ci=Ctrl_value,di=Ctrl_n-Ctrl_value,
               data=x,add=0.5,to="only0")
  m <- rma(yi,vi,data=es,method="DL",test="z")
  list(label=label,data=x,es=es,fit=m,note=note)
}

rr_specs <- list(
  list("Strict CR-POPF (grade B/C)",c(8,31),
       "Janet excluded because fistula grade was not reported."),
  list("Broad pancreatic fistula (exploratory)",c(8,31,74),
       "Generalized fistula endpoint; Janet PP events ungraded; not strict CR-POPF."),
  list("Major morbidity (Clavien-Dindo >=III)",c(10,38),
       "Two studies; grade definitions preserved in extraction notes."),
  list("Minor morbidity (Clavien-Dindo I-II)",c(9,37),
       "Two studies; grade definitions preserved in extraction notes."),
  list("Any postoperative morbidity",c(11,39,73),
       "Generalized any-grade morbidity; Janet Table 7 PP."),
  list("Postoperative mortality",c(18,45,82),
       "Follow-up windows differ; Janet EUS denominator inferred."),
  list("Biliary leak/fistula",c(12,34,75),
       "Generalized biliary leak/fistula; grading differs."),
  list("Postoperative hemorrhage/bleeding",c(14,33,78),
       "Generalized postoperative bleeding/PPH; not every study grade B/C."),
  list("Delayed gastric emptying",c(13,32,77),
       "Generalized DGE; Janet denominators inferred from published percentages."),
  list("Intra-abdominal abscess/collection",c(19,80),
       "Belfil abscess generalized with Janet collection; Fritzsche SSI excluded."),
  list("Chyle leak/ascites",c(36,79),
       "Fritzsche chyle leak generalized with Janet chylous ascites."),
  list("Readmission",c(20,42),
       "Belfil 90-day and Fritzsche 30-day windows differ."),
  list("R0 resection",c(21,48),
       "Outcome-specific denominators inferred from published percentages."),
  list("Digestive/gastric fistula",c(15,76),
       "Generalized digestive/gastric fistula; rare events."),
  list("Any endoscopic complication",c(28,54),
       "Preoperative drainage complications; Janet Table 4 has a printed percentage inconsistency."),
  list("Drainage technical success",c(66,26,53),
       "Generalized technical success; procedure/evaluable denominators differ or are inferred."),
  list("Drainage clinical success",c(3,25,52),
       "Generalized clinical success; definitions and denominators differ."),
  list("Stent obstruction",c(30,85),
       "Obstruction component only."),
  list("Stent migration",c(72,86),
       "Migration component only."),
  list("ITT sensitivity - broad pancreatic fistula",c(8,31,61),
       "Sensitivity replaces Janet PP with first-intent Table 6."),
  list("ITT sensitivity - any postoperative morbidity",c(11,39,56),
       "Sensitivity replaces Janet PP with first-intent Table 6."),
  list("ITT sensitivity - postoperative mortality",c(18,45,57),
       "Sensitivity replaces Janet PP with first-intent Table 6; follow-up windows differ.")
)
rr_fits <- lapply(rr_specs,function(s) fit_rr(s[[1]],s[[2]],s[[3]]))

# Composite of separately reported obstruction and migration events.
# This assumes that a patient was not counted in both components.
b_ob <- get_rows(30); b_mig <- get_rows(72)
j_ob <- get_rows(85); j_mig <- get_rows(86)
composite <- data.frame(
  Study=c("Belfil 2026","Janet 2023 PP"),
  Exp_value=c(b_ob$Exp_value+b_mig$Exp_value,j_ob$Exp_value+j_mig$Exp_value),
  Exp_n=c(b_ob$Exp_n,j_ob$Exp_n),
  Ctrl_value=c(b_ob$Ctrl_value+b_mig$Ctrl_value,j_ob$Ctrl_value+j_mig$Ctrl_value),
  Ctrl_n=c(b_ob$Ctrl_n,j_ob$Ctrl_n),
  stringsAsFactors=FALSE
)
comp_es <- escalc(measure="RR",ai=Exp_value,bi=Exp_n-Exp_value,
                  ci=Ctrl_value,di=Ctrl_n-Ctrl_value,
                  data=composite,add=0.5,to="only0")
comp_fit <- rma(yi,vi,data=comp_es,method="DL",test="z")
rr_fits <- append(rr_fits,list(list(
  label="Stent dysfunction composite (obstruction + migration)",
  data=composite,es=comp_es,fit=comp_fit,
  note="Constructed composite; assumes no patient overlap between obstruction and migration."
)))

rr_summary <- do.call(rbind,lapply(rr_fits,function(x) {
  f <- x$fit
  if ("Study" %in% names(x$data)) {
    ae <- sum(x$data$Exp_value); an <- sum(x$data$Exp_n)
    ce <- sum(x$data$Ctrl_value); cn <- sum(x$data$Ctrl_n)
  } else { ae<-an<-ce<-cn<-NA_real_ }
  data.frame(outcome=x$label,k=f$k,eus_events=ae,eus_n=an,
    ercp_events=ce,ercp_n=cn,eus_rate=ae/an,ercp_rate=ce/cn,
    RR=exp(as.numeric(f$b)),CI_low=exp(f$ci.lb),CI_high=exp(f$ci.ub),
    p=f$pval,Q=f$QE,I2=f$I2,tau2_DL=f$tau2,note=x$note,
    stringsAsFactors=FALSE)
}))
write.csv(rr_summary,file.path(outdir,"binary_model_summary.csv"),row.names=FALSE)

# Approximate conversions for continuous medians/IQRs; all converted
# values are flagged exploratory in the output notes.
median_iqr_to_mean_sd <- function(m,q1,q3,n) {
  z <- qnorm((0.75*n-0.125)/(n+0.25))
  c(mean=(q1+m+q3)/3,sd=(q3-q1)/(2*z))
}
parse_iqr <- function(x) {
  x <- gsub("[–—]","-",as.character(x))
  v <- as.numeric(strsplit(x,"-",fixed=TRUE)[[1]])
  if(length(v)!=2 || anyNA(v)) stop("Cannot parse IQR: ",x)
  v
}
get_cont <- function(id) {
  x <- get_rows(id)
  if(nrow(x)!=1) stop("Expected one row for ES ",id)
  if(x$Type=="mean+sd") {
    a <- c(mean=as.numeric(x$Exp_value),sd=as.numeric(x$Exp_disp))
    b <- c(mean=as.numeric(x$Ctrl_value),sd=as.numeric(x$Ctrl_disp))
  } else if(x$Type=="med-iqr") {
    q1 <- parse_iqr(x$Exp_disp); q0 <- parse_iqr(x$Ctrl_disp)
    a <- median_iqr_to_mean_sd(as.numeric(x$Exp_value),q1[1],q1[2],as.numeric(x$Exp_n))
    b <- median_iqr_to_mean_sd(as.numeric(x$Ctrl_value),q0[1],q0[2],as.numeric(x$Ctrl_n))
  } else stop("Unsupported continuous type at ES ",id)
  data.frame(Study=x$Study,ES_number=id,m1=as.numeric(a["mean"]),
    sd1=as.numeric(a["sd"]),n1=as.numeric(x$Exp_n),
    m0=as.numeric(b["mean"]),sd0=as.numeric(b["sd"]),
    n0=as.numeric(x$Ctrl_n),stringsAsFactors=FALSE)
}
fit_md <- function(label,ids,note="") {
  x <- do.call(rbind,lapply(ids,get_cont))
  es <- escalc(measure="MD",m1i=m1,sd1i=sd1,n1i=n1,
               m2i=m0,sd2i=sd0,n2i=n0,data=x)
  m <- rma(yi,vi,data=es,method="DL",test="z")
  list(label=label,data=x,es=es,fit=m,note=note)
}
md_specs <- list(
  list("Operative time (min)",c(16,49),"Two cohorts; median/IQR conversion is approximate."),
  list("Operative time incl. Chen sensitivity",c(16,49,1),"Adds Chen PD subgroup n=6/4 inferred from trial PD rates."),
  list("Postoperative length of stay (days)",c(17,41,81),"Three cohorts; median/IQR conversion is approximate."),
  list("Postoperative length of stay incl. Chen sensitivity",c(17,41,81,2),"Adds Chen PD subgroup n=6/4 inferred from trial PD rates."),
  list("Intraoperative blood loss (mL)",c(23,40),"Two cohorts; median/IQR conversion is approximate."),
  list("Time to surgery without neoadjuvant therapy (days)",c(51,87),"Fritzsche and Janet PP no-neoadjuvant subgroups.")
)
md_fits <- lapply(md_specs,function(s) fit_md(s[[1]],s[[2]],s[[3]]))
md_summary <- do.call(rbind,lapply(md_fits,function(x) {
  f <- x$fit
  data.frame(outcome=x$label,k=f$k,MD=as.numeric(f$b),CI_low=f$ci.lb,
    CI_high=f$ci.ub,p=f$pval,Q=f$QE,I2=f$I2,tau2_DL=f$tau2,
    note=x$note,studies=paste(x$data$Study,collapse=" | "),
    stringsAsFactors=FALSE)
}))
write.csv(md_summary,file.path(outdir,"continuous_model_summary.csv"),row.names=FALSE)

# Forest plot PDFs (one endpoint per page); the combined PNG summaries
# delivered separately in this project use the same workbook calculations.
pdf(file.path(outdir,"binary_forest_plots.pdf"),width=9,height=6,onefile=TRUE)
for(x in rr_fits) forest(x$fit,slab=x$data$Study,atransf=exp,
  xlab="Risk ratio (EUS-CDS vs ERCP)",main=x$label)
dev.off()
pdf(file.path(outdir,"continuous_forest_plots.pdf"),width=9,height=6,onefile=TRUE)
for(x in md_fits) forest(x$fit,slab=x$data$Study,
  xlab="Mean difference (EUS-CDS minus ERCP)",main=x$label)
dev.off()

notes <- data.frame(
  outcome=c("CR-POPF","Broad pancreatic fistula","Biliary leak/fistula",
    "Haemorrhage/PPH","Abscess/collection","SSI",
    "Stent dysfunction composite","Length of stay"),
  decision=c("Strict grade B/C analysis; Janet excluded",
    "Exploratory; Janet grade unspecified",
    "Generalized biliary leak/fistula",
    "Generalized postoperative bleeding/PPH",
    "Belfil abscess + Janet collection; Fritzsche SSI excluded",
    "Kept separately; not pooled with abscess/collection",
    "Components summed; within-patient overlap unknown",
    "Median/IQR conversion; exploratory"),
  stringsAsFactors=FALSE)
write.csv(notes,file.path(outdir,"endpoint_generalization_notes.csv"),row.names=FALSE)
message("Complete. See analysis_review/results for model tables and forest plots.")
