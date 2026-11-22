# Outcome-specific forests and two abstract summary figures.
# Run from the repository root: Rscript --vanilla newdata_analysis/plot_all_outcomes.R

suppressPackageStartupMessages({
  library(metafor)
  library(estmeansd)
})

out <- "newdata_analysis"
dir.create(file.path(out, "figures/exploratory"), recursive=TRUE, showWarnings=FALSE)
dir.create(file.path(out, "figures/summary"), recursive=TRUE, showWarnings=FALSE)

dat <- read.csv("newdata.csv", stringsAsFactors=FALSE, check.names=FALSE,
                na.strings=c("", "NA"))
need <- c("ES_number","Study","Outcome","Type","Exp_value","Exp_disp","Exp_n",
          "Ctrl_value","Ctrl_disp","Ctrl_n","note")
stopifnot(all(need %in% names(dat)), !anyDuplicated(dat$ES_number))
for (v in c("Exp_value","Exp_n","Ctrl_value","Ctrl_n")) dat[[v]] <- as.numeric(dat[[v]])
stopifnot(all(dat$Type %in% c("counts","mean+sd","mean+ci","med-iqr")))

fmt <- function(x,d=2) sprintf(paste0("%.",d,"f"), as.numeric(x))
fmtp <- function(p) ifelse(p < .001, "<0.001", sprintf("%.3f",p))
cols <- c("#24527A","#24766F","#A65B35","#72558A","#4C78A8","#B45F06",
          "#2A9D8F","#8C564B","#6C757D","#7A5195","#3B7A57","#C44536",
          "#567189","#9C755F","#4D908E","#BC6C25","#577590","#8D6E63",
          "#355070","#6A994E","#9A6D38","#4361A8","#AA4465","#588157")
labs <- unique(dat$Outcome)
col_for <- function(x) setNames(rep(cols,length.out=length(labs)),labs)[[x]]

# Continuous-arm conversions: reported mean/SD; QE median/IQR; or approximate
# SD from a reported 95% CI. The arm-level decisions are written to an audit.
rng <- function(x) {
  z <- as.numeric(strsplit(gsub("[–—−]","-",gsub("\\s+","",x)),"-",fixed=TRUE)[[1]])
  if (length(z)!=2 || any(!is.finite(z)) || z[1]>=z[2]) stop("Bad IQR/CI: ",x)
  z
}
arm <- function(r,which,seed) {
  m <- as.numeric(r[[paste0(which,"_value")]])
  n <- as.numeric(r[[paste0(which,"_n")]])
  d <- as.character(r[[paste0(which,"_disp")]])
  if (!is.finite(m) || !is.finite(n) || n<=1) stop("Missing value/n: ES ",r$ES_number)
  if (r$Type=="mean+sd") {
    s <- as.numeric(d); method <- "Reported mean and SD"; dist <- "reported"
  } else if (r$Type=="mean+ci") {
    q <- rng(d); s <- diff(q)/(2*qnorm(.975))*sqrt(n)
    method <- "Approximate SD from 95% CI (normal 1.96)"; dist <- "not applicable"
  } else if (r$Type=="med-iqr") {
    q <- rng(d); set.seed(seed)
    e <- estmeansd::qe.mean.sd(q1.val=q[1],med.val=m,q3.val=q[2],n=n)
    m <- as.numeric(e$est.mean); s <- as.numeric(e$est.sd)
    method <- "estmeansd QE median/IQR conversion"; dist <- as.character(e$selected.dist)
  } else stop("Unexpected type: ",r$Type)
  if (!is.finite(s) || s<=0) stop("Invalid SD: ES ",r$ES_number)
  data.frame(mean=m,sd=s,n=n,method=method,distribution=dist)
}

rawc <- dat[dat$Type!="counts",,drop=FALSE]
cont <- audit <- vector("list",nrow(rawc))
for (i in seq_len(nrow(rawc))) {
  r <- rawc[i,]
  e <- arm(r,"Exp",20261122+r$ES_number*10+1)
  c <- arm(r,"Ctrl",20261122+r$ES_number*10+2)
  cont[[i]] <- data.frame(ES_number=r$ES_number,Study=r$Study,Outcome=r$Outcome,
    mean_eus=e$mean,sd_eus=e$sd,n_eus=e$n,mean_ercp=c$mean,sd_ercp=c$sd,n_ercp=c$n,
    note=r$note)
  audit[[2*i-1]] <- data.frame(ES_number=r$ES_number,Study=r$Study,Outcome=r$Outcome,
    arm="EUS-CDS",type=r$Type,source_value=r$Exp_value,dispersion=r$Exp_disp,
    n=e$n,mean=e$mean,sd=e$sd,method=e$method,distribution=e$distribution)
  audit[[2*i]] <- data.frame(ES_number=r$ES_number,Study=r$Study,Outcome=r$Outcome,
    arm="ERCP",type=r$Type,source_value=r$Ctrl_value,dispersion=r$Ctrl_disp,
    n=c$n,mean=c$mean,sd=c$sd,method=c$method,distribution=c$distribution)
}
cont <- do.call(rbind,cont)
write.csv(cont,file.path(out,"continuous_analysis_data.csv"),row.names=FALSE)
write.csv(do.call(rbind,audit),file.path(out,"conversion_audit.csv"),row.names=FALSE)

# Fit one model per outcome. Use the supplied example's default rma() call:
# REML random effects with the default normal-based inference (no KH override).
bin <- dat[dat$Type=="counts",,drop=FALSE]
stopifnot(all(bin$Exp_value>=0),all(bin$Ctrl_value>=0),
          all(bin$Exp_value<=bin$Exp_n),all(bin$Ctrl_value<=bin$Ctrl_n))
binary <- list()
for (nm in unique(bin$Outcome)) {
  d <- bin[bin$Outcome==nm,,drop=FALSE]
  event_only <- nm %in% c("Drainage AE","Drainage pancreatitis")
  if (event_only) {
    # The source warns these may be recurrent event counts, not patients with >=1 event.
    cc <- ifelse(d$Exp_value==0 | d$Ctrl_value==0,.5,0)
    es <- data.frame(yi=log(((d$Exp_value+cc)/d$Exp_n)/
                            ((d$Ctrl_value+cc)/d$Ctrl_n)),
                     vi=1/(d$Exp_value+cc)+1/(d$Ctrl_value+cc),
                     slab=d$Study)
    pool <- es[0,,drop=FALSE]
  } else {
    es <- escalc(measure="RR",ai=Exp_value,bi=Exp_n-Exp_value,
                 ci=Ctrl_value,di=Ctrl_n-Ctrl_value,data=d,
                 slab=paste(Study),add=.5,to="only0")
    pool <- es
    # Chen's 1-y resectable-only subset is shown, not pooled with full cohorts.
    if (nm=="Stent dysfunction")
      pool <- es[d$Study!="Chen 2023 (ELEMENT)",,drop=FALSE]
  }
  fit <- if (!event_only && nrow(pool)>=2) rma(yi,vi,data=pool) else NULL
  binary[[nm]] <- list(label=nm,data=es,raw=d,pool=pool,fit=fit,event_only=event_only)
}

continuous <- list()
for (nm in unique(cont$Outcome)) {
  d <- cont[cont$Outcome==nm,,drop=FALSE]
  es <- escalc(measure="MD",m1i=mean_eus,sd1i=sd_eus,n1i=n_eus,
               m2i=mean_ercp,sd2i=sd_ercp,n2i=n_ercp,data=d,
               slab=paste(Study))
  res <- if (nrow(es)>=2) rma(yi,vi,data=es) else NULL
  hs <- escalc(measure="SMD",m1i=mean_eus,sd1i=sd_eus,n1i=n_eus,
               m2i=mean_ercp,sd2i=sd_ercp,n2i=n_ercp,data=d,
               slab=paste(Study))
  hrs <- if (nrow(hs)>=2) rma(yi,vi,data=hs) else NULL
  continuous[[nm]] <- list(label=nm,data=es,fit=res,smd=hs,smd_fit=hrs)
}

# Broad POPF includes Janet as requested; strict grade B/C sensitivity omits Janet.
popf <- "Postoperative pancreatic fistula (POPF; grade B/C where specified)"
d <- bin[bin$Outcome==popf & bin$Study!="Janet 2023",,drop=FALSE]
strict_popf <- if (nrow(d)>=2) {
  e <- escalc(measure="RR",ai=Exp_value,bi=Exp_n-Exp_value,
              ci=Ctrl_value,di=Ctrl_n-Ctrl_value,data=d,
              slab=paste(Study),add=.5,to="only0")
  rma(yi,vi,data=e)
} else NULL

# Exploratory forest plots: one page for each labelled outcome.
plot_binary <- function(z) {
  d <- z$data; raw <- z$raw; k <- nrow(d); rows <- seq(k,1)
  count <- if (z$event_only) cbind(raw$Exp_value,raw$Exp_n,raw$Ctrl_value,raw$Ctrl_n) else
    cbind(raw$Exp_value,raw$Exp_n-raw$Exp_value,raw$Ctrl_value,raw$Ctrl_n-raw$Ctrl_value)
  par(mar=c(5.8,.5,2.5,.5),xpd=NA,family="sans",cex=.9)
  args <- list(slab=raw$Study,rows=rows,atransf=exp,
    at=log(c(.05,.25,1,4)),alim=log(c(.05,20)),xlim=c(-16,6),
    ylim=c(-2.2,k+3.2),ilab=count,
    ilab.lab=if (z$event_only) c("Events","n","Events","n") else c("Events","No events","Events","No events"),
    ilab.xpos=c(-9.5,-8,-6,-4.5),cex=.75,header="Author(s) and Year",
    shade=TRUE,refline=0)
  if (!is.null(z$fit) && nrow(z$pool)==k)
    do.call(forest,c(list(x=z$fit),args,list(mlab="",efac=.55)))
  else {
    do.call(forest,c(list(x=d$yi,vi=d$vi),args))
    if (!is.null(z$fit)) addpoly(z$fit,row=-1,atransf=exp,mlab="",
                                 col=col_for(z$label),border=col_for(z$label),
                                 efac=.55,cex=.82)
  }
  text(c(-8.75,-5.25),k+2.8,c("EUS-CDS","ERCP"),cex=.75,font=2)
  if (!is.null(z$fit))
    text(-16,-1,pos=4,cex=.72,bquote(paste(
      "RE Model (Q = ",.(fmt(z$fit$QE)),", df = ",.(z$fit$k-z$fit$p),
      ", p = ",.(fmtp(z$fit$QEp)),"; ",I^2," = ",.(fmt(z$fit$I2,1)),
      "%, ",tau^2," = ",.(fmt(z$fit$tau2)),")")))
  else text(-16,-1,pos=4,cex=.75,
            if (z$event_only) "Descriptive event-count ratio only; not pooled"
            else "Single study; no pooled estimate")
  title(z$label,cex.main=1.15,font.main=2,line=.7)
  if (!z$event_only && z$label != "PD rate") {
    success <- z$label %in% c("Clinical success (stent)","Technical success (stent)","R0 resection rate")
    mtext(if (success) "Favours ERCP (control)" else "Favours EUS-CDS",
          side=1,at=log(.05),line=1.55,adj=0,cex=.78,font=2)
    mtext(if (success) "Favours EUS-CDS" else "Favours ERCP (control)",
          side=1,at=log(4),line=1.55,adj=1,cex=.78,font=2)
    mtext(if (success) "Risk ratio (EUS-CDS / ERCP): higher values favour EUS-CDS."
          else "Risk ratio (EUS-CDS / ERCP): lower values favour EUS-CDS.",
          side=1,line=3.2,cex=.74)
  } else if (z$event_only) {
    mtext("Event counts may include repeat events; descriptive only, not pooled as patient-level risks.",
          side=1,line=3.2,cex=.75)
  } else {
    mtext("Single-study PD rate; descriptive only, not a measure of treatment benefit.",
          side=1,line=3.2,cex=.75)
  }
  if (z$label==popf)
    mtext("Broad analysis includes Janet 2023 (grade not stated); strict grade B/C sensitivity excludes Janet.",
          side=1,line=4.2,cex=.72)
  if (z$label=="Stent dysfunction")
    mtext("Chen's 1-year resectable-only subset is displayed but excluded from the pooled estimate.",
          side=1,line=4.2,cex=.72)
}

plot_cont <- function(z) {
  d <- z$data; k <- nrow(d)
  ci <- c(d$yi-1.96*sqrt(d$vi),d$yi+1.96*sqrt(d$vi),0)
  if (!is.null(z$fit)) ci <- c(ci,z$fit$ci.lb,z$fit$ci.ub)
  lim <- range(ci,finite=TRUE); span <- diff(lim); if (!is.finite(span)||span<=0) span<-1
  alim <- lim+c(-.12,.12)*span
  left <- min(alim); right <- max(alim)
  xpos <- left-span*c(3.35,2.8,2.25,1.55,1,.4)
  par(mar=c(5.8,.5,2.5,.5),xpd=NA,family="sans",cex=.9)
  ilab <- cbind(fmt(d$mean_eus,1),fmt(d$sd_eus,1),d$n_eus,
                fmt(d$mean_ercp,1),fmt(d$sd_ercp,1),d$n_ercp)
  if (!is.null(z$fit)) {
    forest(z$fit,slab=d$Study,rows=seq(k,1),at=pretty(alim,5),
      xlim=c(left-4.8*span,right+1.8*span),ylim=c(-2.2,k+3.2),
      textpos=c(left-4.55*span,right+1.65*span),ilab=ilab,ilab.xpos=xpos,
      ilab.lab=rep(c("Mean","SD","n"),2),cex=.78,header="Author(s) and Year",
      mlab="",shade=TRUE,refline=0,efac=.55)
  } else {
    forest(d$yi,vi=d$vi,slab=d$Study,rows=seq(k,1),at=pretty(alim,5),
      alim=alim,xlim=c(left-4.8*span,right+1.8*span),ylim=c(-2.2,k+3.2),
      textpos=c(left-4.55*span,right+1.65*span),ilab=ilab,ilab.xpos=xpos,
      ilab.lab=rep(c("Mean","SD","n"),2),cex=.78,header="Author(s) and Year",
      shade=TRUE,refline=0)
  }
  text(c(mean(xpos[1:3]),mean(xpos[4:6])),k+2.8,c("EUS-CDS","ERCP"),cex=.78,font=2)
  title(z$label,cex.main=1.15,font.main=2,line=.7)
  mtext("Mean difference = EUS-CDS minus ERCP; negative values indicate lower values with EUS-CDS.",
        side=1,line=3.2,cex=.78)
}

pdf(file.path(out,"figures/exploratory/All_Exploratory_Outcomes.pdf"),
    width=13.5,height=8.5,onefile=TRUE,useDingbats=FALSE)
for (nm in names(binary)) plot_binary(binary[[nm]])
for (nm in names(continuous)) plot_cont(continuous[[nm]])
dev.off()
safe <- function(x) gsub("[^A-Za-z0-9]+","_",tolower(x))
for (nm in names(binary)) {
  png(file.path(out,"figures/exploratory",paste0(safe(nm),".png")),
      width=13.5,height=8.5,units="in",res=250,type="cairo",bg="white")
  plot_binary(binary[[nm]]); dev.off()
}
for (nm in names(continuous)) {
  png(file.path(out,"figures/exploratory",paste0(safe(nm),".png")),
      width=13.5,height=8.5,units="in",res=250,type="cairo",bg="white")
  plot_cont(continuous[[nm]]); dev.off()
}
if (!is.null(strict_popf)) {
  png(file.path(out,"figures/exploratory","popf_strict_grade_BC_sensitivity.png"),
      width=13.5,height=8.5,units="in",res=250,type="cairo",bg="white")
  forest(strict_popf,atransf=exp,at=log(c(.05,.25,1,4)),
    xlim=c(-7,5),ylim=c(-2,strict_popf$k+3),
    header="Strict POPF grade B/C sensitivity (Janet excluded)",shade=TRUE,
    mlab="",efac=.55,xlab="Risk ratio (EUS-CDS / ERCP)")
  dev.off()
}

# Compact abstract panels. Each row is its own outcome-specific pooled model.
panel_binary <- function(labels,title_text,direction="adverse") {
  z <- Filter(function(x)!is.null(x) && !is.null(x$fit),binary[labels])
  if (!length(z)) { plot.new(); title(title_text); return() }
  n <- length(z); rows <- seq(n,1)
  yi <- vapply(z,function(x)as.numeric(x$fit$b),numeric(1))
  vi <- vapply(z,function(x)as.numeric(x$fit$se)^2,numeric(1))
  par(mar=c(4.8,.5,2.2,.5),xpd=NA,family="sans",cex=.88)
  forest(yi,vi=vi,slab=rep("",n),rows=rows,atransf=exp,
    at=log(c(.05,.25,1,4)),alim=log(c(.05,20)),
    xlim=c(-13,7.5),ylim=c(-1.8,n+2.5),textpos=c(-9.2,7.1),
    header=FALSE,pch=15,col="white",colci="white",shade=TRUE,
    refline=0,xlab="",cex.axis=.86)
  text(-9.2,n+1.8,"Outcome",adj=c(0,.5),font=2)
  text(7.1,n+1.8,"RR [95% CI]",adj=c(1,.5),font=2)
  for (i in seq_along(z)) {
    f <- z[[i]]$fit; cl <- col_for(z[[i]]$label)
    addpoly(f,row=rows[i],atransf=exp,mlab="",annotate=FALSE,
            col=cl,border=cl,efac=.55,cex=.82)
    text(-9.2,rows[i],z[[i]]$label,adj=c(0,.5),col=cl,font=2,cex=.79)
    text(7.1,rows[i],paste0(fmt(exp(f$b))," [",fmt(exp(f$ci.lb)),", ",
         fmt(exp(f$ci.ub)),"]; p=",fmtp(f$pval)),adj=c(1,.5),cex=.76)
  }
  title(title_text,cex.main=1.05,font.main=2,line=.6)
  if (direction=="adverse") {
    mtext("Favours EUS-CDS",side=1,at=log(.05),line=1.55,adj=0,cex=.8,font=2)
    mtext("Favours ERCP (control)",side=1,at=log(4),line=1.55,adj=1,cex=.8,font=2)
  } else {
    mtext("Favours ERCP (control)",side=1,at=log(.05),line=1.55,adj=0,cex=.8,font=2)
    mtext("Favours EUS-CDS",side=1,at=log(4),line=1.55,adj=1,cex=.8,font=2)
  }
  mtext("Risk ratio (EUS-CDS / ERCP)",side=1,line=3.25,cex=.79)
}

panel_smd <- function(title_text) {
  z <- Filter(function(x)!is.null(x$smd_fit),continuous)
  n <- length(z); rows <- seq(n,1)
  yi <- vapply(z,function(x)as.numeric(x$smd_fit$b),numeric(1))
  vi <- vapply(z,function(x)as.numeric(x$smd_fit$se)^2,numeric(1))
  lim <- range(c(vapply(z,function(x)x$smd_fit$ci.lb,numeric(1)),
                 vapply(z,function(x)x$smd_fit$ci.ub,numeric(1)),0))
  span <- diff(lim); if (!is.finite(span)||span<=0) span<-1
  alim <- lim+c(-.08,.08)*span
  left <- min(alim); right <- max(alim)
  xlim <- c(left-4.6*span,right+1.9*span)
  tp <- c(left-4.4*span,right+1.7*span)
  par(mar=c(4.8,.5,2.2,.5),xpd=NA,family="sans",cex=.88)
  forest(yi,vi=vi,slab=rep("",n),rows=rows,at=pretty(alim,5),alim=alim,
    xlim=xlim,ylim=c(-1.8,n+2.5),textpos=tp,header=FALSE,
    pch=15,col="white",colci="white",shade=TRUE,refline=0,xlab="",cex.axis=.86)
  text(tp[1],n+1.8,"Outcome",adj=c(0,.5),font=2)
  text(tp[2],n+1.8,"Hedges g [95% CI]",adj=c(1,.5),font=2)
  for (i in seq_along(z)) {
    f <- z[[i]]$smd_fit; cl <- col_for(z[[i]]$label)
    addpoly(f,row=rows[i],mlab="",annotate=FALSE,col=cl,border=cl,efac=.55,cex=.82)
    text(tp[1],rows[i],z[[i]]$label,adj=c(0,.5),col=cl,font=2,cex=.79)
    text(tp[2],rows[i],paste0(fmt(f$b)," [",fmt(f$ci.lb),", ",
         fmt(f$ci.ub),"]; p=",fmtp(f$pval)),adj=c(1,.5),cex=.76)
  }
  title(title_text,cex.main=1.05,font.main=2,line=.6)
  mtext("Negative values indicate lower values with EUS-CDS; drainage-to-surgery is a process measure.",
        side=1,line=1.75,cex=.76)
  mtext("Hedges g / standardised mean difference (EUS-CDS minus ERCP)",
        side=1,line=3.05,cex=.79)
}

save_summary <- function(stem,draw,w,h) {
  pdf(paste0(stem,".pdf"),width=w,height=h,useDingbats=FALSE)
  draw(); dev.off()
  png(paste0(stem,".png"),width=w,height=h,units="in",res=400,type="cairo",bg="white")
  draw(); dev.off()
  tiff(paste0(stem,".tiff"),width=w,height=h,units="in",res=400,
       compression="lzw",type="cairo",bg="white")
  draw(); dev.off()
}

f1 <- function() {
  par(mfrow=c(2,1),oma=c(2.0,.5,2.1,.5))
  panel_binary(c(popf,"Major postoperative complications",
    "Any postoperative complication","Postoperative mortality after PD"),
    "A. Core post-Whipple outcomes","adverse")
  panel_binary(c("Minor postoperative complications","Biliary leak","Stent dysfunction",
    "Delayed gastric emptying","Postoperative hemorrhage",
    "Gastric/biliary/digestive fistula (PD)",
    "Intra-abdominal infection/abscess (PD)","Readmission"),
    "B. Other post-Whipple and drainage-related adverse outcomes","adverse")
  mtext("Whipple (pancreatoduodenectomy) outcomes: EUS-CDS versus ERCP",
    side=3,outer=TRUE,line=.55,cex=1.25,font=2)
  mtext("Broad POPF includes Janet 2023 (grade not stated); strict B/C sensitivity excludes Janet. Definitions and follow-up differ across cohorts. Crude observational comparisons.",
    side=1,outer=TRUE,line=.35,adj=0,cex=.71)
}
f2 <- function() {
  par(mfrow=c(2,1),oma=c(2.0,.5,2.1,.5))
  panel_binary(c("Clinical success (stent)","Technical success (stent)",
                 "R0 resection rate"),
    "A. Endoscopic and surgical success outcomes","success")
  panel_smd("B. Continuous perioperative and post-Whipple outcomes")
  mtext("Procedural and perioperative context: EUS-CDS versus ERCP",
    side=3,outer=TRUE,line=.55,cex=1.25,font=2)
  mtext("Success denominators/definitions vary; Chen's resectable-only stent subgroup is excluded from pooled dysfunction. Continuous values include standard median/IQR and CI-to-SD conversions.",
    side=1,outer=TRUE,line=.35,adj=0,cex=.71)
}
save_summary(file.path(out,"figures/summary/Summary_Figure_1_Postoperative"),f1,16,12)
save_summary(file.path(out,"figures/summary/Summary_Figure_2_Procedural"),f2,16,11)

# Export all model estimates, CIs and heterogeneity statistics.
tab <- list()
add_row <- function(label,measure,f,studies) data.frame(
  outcome=label,measure=measure,k=f$k,estimate=if(measure=="RR")exp(as.numeric(f$b)) else as.numeric(f$b),
  ci_low=if(measure=="RR")exp(f$ci.lb) else f$ci.lb,
  ci_high=if(measure=="RR")exp(f$ci.ub) else f$ci.ub,
  p=f$pval,Q=f$QE,Q_df=f$k-f$p,Q_p=f$QEp,I2=f$I2,tau2=f$tau2,
  pooled_studies=paste(studies,collapse=" | "))
for (z in binary) if (!is.null(z$fit))
  tab[[length(tab)+1]] <- add_row(z$label,"RR",z$fit,z$pool$Study)
for (z in continuous) if (!is.null(z$fit)) {
  tab[[length(tab)+1]] <- add_row(z$label,"MD",z$fit,z$data$Study)
  if (!is.null(z$smd_fit)) tab[[length(tab)+1]] <- add_row(z$label,"Hedges g",z$smd_fit,z$smd$Study)
}
if (!is.null(strict_popf))
  tab[[length(tab)+1]] <- add_row("Strict POPF grade B/C (Janet excluded)","RR",
    strict_popf,c("Belfil 2026","Fritzsche 2025"))
write.csv(do.call(rbind,tab),file.path(out,"model_summary.csv"),row.names=FALSE)

writeLines(c(
  paste("Source: newdata.csv;",nrow(dat),"outcome rows."),
  "Each outcome is analysed separately. No effect is pooled across different outcomes.",
  "Binary outcomes: risk ratios from event counts and denominators; 0.5 continuity correction only for zero cells.",
  "Continuous data: reported mean/SD unchanged; medians/IQR converted by estmeansd QE; Fritzsche mean 95% bootstrap CI converted approximately to SD.",
  "Models use the supplied BCG template call rma(yi, vi, data=...). This is REML with default normal-based inference; Hartung-Knapp is not applied.",
  "Broad POPF includes Janet 2023 although grade is not stated; strict B/C sensitivity excludes Janet.",
  "Chen operative time and postoperative length of stay use n=73/71 as specified in newdata.csv. Chen postoperative LOS control SD=9.3.",
  "Fritzsche postoperative LOS uses n=42/126; SD is approximated from its 95% bootstrap CI.",
  "Janet postoperative LOS uses n=28/128 as entered in newdata.csv (ITT of first groups).",
  "Chen stent dysfunction (n=31/25, resectable-only, 1-year) is shown descriptively and excluded from that pooled estimate; pooled dysfunction is displayed among drainage-related adverse endpoints.",
  "Drainage AE and drainage pancreatitis may include repeat events: shown descriptively only, never pooled as patient-level risks.",
  "Only outcomes with at least two comparable study contributions receive summary diamonds. Single-study outcomes remain in exploratory figures only.",
  "All binary comparisons are crude; cohort design, analysis populations, definitions and follow-up vary. Small k and non-randomised data limit inference; non-significance is not equivalence."
),file.path(out,"data_quality_and_methods.txt"))
message("Finished ",length(binary)+length(continuous)," outcome-specific exploratory forests and two two-panel summary figures.")
