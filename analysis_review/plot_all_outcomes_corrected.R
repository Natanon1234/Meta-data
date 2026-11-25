# Whipple outcome meta-analysis and BCG-style forest plots.
# Run from the repository root:
#   Rscript --vanilla newdata_analysis/plot_all_outcomes.R

suppressPackageStartupMessages({
  library(metafor)
  library(estmeansd)
})

out <- "analysis_review"
dir.create(file.path(out, "figures/exploratory"), recursive=TRUE, showWarnings=FALSE)
dir.create(file.path(out, "figures/summary"), recursive=TRUE, showWarnings=FALSE)

dat <- read.csv("analysis_review/newdata_corrected.csv", stringsAsFactors=FALSE, check.names=FALSE,
                na.strings=c("", "NA"))
required <- c("ES_number","Study","Outcome","Source_outcome","Type",
              "Exp_value","Exp_disp","Exp_n","Ctrl_value","Ctrl_disp","Ctrl_n","note","Analysis_set","Verification_status","Source_URL")
stopifnot(all(required %in% names(dat)), !anyDuplicated(dat$ES_number),
          !anyDuplicated(paste(dat$Study,dat$Outcome,sep="|")))
for (v in c("Exp_value","Exp_n","Ctrl_value","Ctrl_n")) dat[[v]] <- as.numeric(dat[[v]])
stopifnot(all(dat$Type %in% c("counts","mean+sd","mean+ci","med-iqr")))

fmtx <- function(x, digits=2) sprintf(paste0("%.",digits,"f"), as.numeric(x))
fmtp2 <- function(p) ifelse(p < .001, "p < 0.001", paste0("p = ",sprintf("%.3f",p)))

parse_range <- function(x) {
  z <- as.numeric(strsplit(gsub("[–—−]","-",gsub("\\s+","",x)),"-",fixed=TRUE)[[1]])
  if (length(z)!=2L || any(!is.finite(z)) || z[1]>=z[2]) stop("Cannot parse: ",x)
  z
}
arm_stats <- function(r, arm, seed) {
  m <- as.numeric(r[[paste0(arm,"_value")]])
  n <- as.numeric(r[[paste0(arm,"_n")]])
  d <- as.character(r[[paste0(arm,"_disp")]])
  if (!is.finite(m) || !is.finite(n) || n<=1) stop("Missing value/n for ES ",r$ES_number)

  if (r$Type=="mean+sd") {
    sd <- as.numeric(d); method <- "Reported mean and SD"; distribution <- "reported"
  } else if (r$Type=="mean+ci") {
    q <- parse_range(d)
    sd <- diff(q)/(2*qnorm(.975))*sqrt(n)
    method <- "Approximate SD from 95% bootstrap CI (normal 1.96)"
    distribution <- "not applicable"
  } else if (r$Type=="med-iqr") {
    q <- parse_range(d)
    set.seed(seed)
    est <- estmeansd::qe.mean.sd(q1.val=q[1],med.val=m,q3.val=q[2],n=n)
    m <- as.numeric(est$est.mean); sd <- as.numeric(est$est.sd)
    method <- "estmeansd QE median/IQR conversion"
    distribution <- as.character(est$selected.dist)
  } else stop("Unsupported type for ES ",r$ES_number)

  if (!is.finite(sd) || sd<=0) stop("Invalid SD for ES ",r$ES_number)
  data.frame(mean=m,sd=sd,n=n,method=method,distribution=distribution)
}

rawc <- dat[dat$Type!="counts" & dat$Analysis_set!="EXCLUDE_PD_CONTINUOUS",,drop=FALSE]
excluded_continuous <- dat[dat$Type!="counts" & dat$Analysis_set=="EXCLUDE_PD_CONTINUOUS",,drop=FALSE]
write.csv(excluded_continuous,file.path(out,"continuous_excluded_from_PD_models.csv"),row.names=FALSE)
continuous <- vector("list",nrow(rawc))
audit <- vector("list",2*nrow(rawc))
for (i in seq_len(nrow(rawc))) {
  r <- rawc[i,]
  e <- arm_stats(r,"Exp",20261122+r$ES_number*10+1)
  c <- arm_stats(r,"Ctrl",20261122+r$ES_number*10+2)
  continuous[[i]] <- data.frame(ES_number=r$ES_number,Study=r$Study,Outcome=r$Outcome,
    mean_eus=e$mean,sd_eus=e$sd,n_eus=e$n,
    mean_ercp=c$mean,sd_ercp=c$sd,n_ercp=c$n,note=r$note)
  audit[[2*i-1]] <- data.frame(ES_number=r$ES_number,Study=r$Study,Outcome=r$Outcome,
    arm="EUS-CDS",type=r$Type,source_value=r$Exp_value,dispersion=r$Exp_disp,
    n=e$n,mean=e$mean,sd=e$sd,method=e$method,distribution=e$distribution)
  audit[[2*i]] <- data.frame(ES_number=r$ES_number,Study=r$Study,Outcome=r$Outcome,
    arm="ERCP",type=r$Type,source_value=r$Ctrl_value,dispersion=r$Ctrl_disp,
    n=c$n,mean=c$mean,sd=c$sd,method=c$method,distribution=c$distribution)
}
continuous <- do.call(rbind,continuous)
write.csv(continuous,file.path(out,"continuous_analysis_data.csv"),row.names=FALSE)
write.csv(do.call(rbind,audit),file.path(out,"conversion_audit.csv"),row.names=FALSE)

bin <- dat[dat$Type=="counts",,drop=FALSE]
stopifnot(all(bin$Exp_value>=0),all(bin$Ctrl_value>=0),
          all(bin$Exp_value<=bin$Exp_n),all(bin$Ctrl_value<=bin$Ctrl_n))
binary <- list()
for (nm in unique(bin$Outcome)) {
  d <- bin[bin$Outcome==nm,,drop=FALSE]
  event_only <- nm %in% c("Drainage AE","Drainage pancreatitis")

  if (event_only) {
    cc <- ifelse(d$Exp_value==0 | d$Ctrl_value==0,.5,0)
    es <- data.frame(yi=log(((d$Exp_value+cc)/d$Exp_n)/
                            ((d$Ctrl_value+cc)/d$Ctrl_n)),
                     vi=1/(d$Exp_value+cc)+1/(d$Ctrl_value+cc),
                     Study=d$Study)
    pool <- es[0,,drop=FALSE]; res <- NULL
  } else {
    es <- escalc(measure="RR", ai=Exp_value, bi=Exp_n-Exp_value,
                 ci=Ctrl_value, di=Ctrl_n-Ctrl_value, data=d,
                 slab=paste(Study))
    pool <- es

    if (nm=="Stent dysfunction")
      pool <- es[d$Study!="Chen 2023 (ELEMENT)",,drop=FALSE]

    res <- if (nrow(pool)>=2) rma(yi,vi,data=pool) else NULL
  }
  binary[[nm]] <- list(label=nm,raw=d,data=es,pool=pool,res=res,event_only=event_only)
}

cont_models <- list()
for (nm in unique(continuous$Outcome)) {
  d <- continuous[continuous$Outcome==nm,,drop=FALSE]
  es <- escalc(measure="MD",m1i=mean_eus,sd1i=sd_eus,n1i=n_eus,
               m2i=mean_ercp,sd2i=sd_ercp,n2i=n_ercp,data=d,slab=paste(Study))
  res <- if (nrow(es)>=2) rma(yi,vi,data=es) else NULL
  hs <- escalc(measure="SMD",m1i=mean_eus,sd1i=sd_eus,n1i=n_eus,
               m2i=mean_ercp,sd2i=sd_ercp,n2i=n_ercp,data=d,slab=paste(Study))
  hres <- if (nrow(hs)>=2) rma(yi,vi,data=hs) else NULL
  cont_models[[nm]] <- list(label=nm,data=es,res=res,smd=hs,smd_res=hres,raw=d)
}

popf <- "Reported pancreatic fistula (grade B/C reported in 2 studies; ungraded in Janet)"
popf_strict <- NULL
if (popf %in% names(binary)) {
  d <- bin[bin$Outcome==popf & bin$Study!="Janet 2023",,drop=FALSE]
  if (nrow(d)>=2) {
    es <- escalc(measure="RR",ai=Exp_value,bi=Exp_n-Exp_value,
                 ci=Ctrl_value,di=Ctrl_n-Ctrl_value,data=d,slab=paste(Study))
    popf_strict <- rma(yi,vi,data=es)
  }
}

heterogeneity_text <- function(res) {
  bquote(paste("RE Model (Q = ",.(fmtx(res$QE,digits=2)),
    ", df = ",.(res$k-res$p),", ",.(fmtp2(res$QEp)),"; ",
    I^2," = ",.(fmtx(res$I2,digits=1)),"%, ",
    tau^2," = ",.(fmtx(res$tau2,digits=2)),")"))
}
favours_rr <- function(success=FALSE) {
  left <- if (success) "Favours ERCP" else "Favours EUS-CDS"
  right <- if (success) "Favours EUS-CDS" else "Favours ERCP"
  mtext(left,side=1,at=log(.05),line=2.4,adj=0,cex=.78,font=2)
  mtext(right,side=1,at=log(4),line=2.4,adj=1,cex=.78,font=2)
}

add_header_rule <- function(plot, top=3.5) {
  abline(h=plot$ylim[2]-(top-1),lty="solid")
}

plot_binary <- function(z) {
  d <- z$data; raw <- z$raw
  ilab <- if (z$event_only) {
    cbind(raw$Exp_value,raw$Exp_n,raw$Ctrl_value,raw$Ctrl_n)
  } else {
    cbind(raw$Exp_value,raw$Exp_n-raw$Exp_value,
          raw$Ctrl_value,raw$Ctrl_n-raw$Ctrl_value)
  }
  ilab_labels <- if (z$event_only) c("Events","n","Events","n") else
    c("Events","No events","Events","No events")
  par(mar=c(6.2,.5,5.0,.5),family="sans")
  if (!is.null(z$res) && nrow(z$pool)==nrow(d)) {
    res <- z$res
    fp <- forest(res,atransf=exp,at=log(c(0.05,0.25,1,4)),xlim=c(-16,6),
      ilab=ilab,ilab.lab=ilab_labels,
      ilab.xpos=c(-9.5,-8,-6,-4.5),cex=0.75,
      header="First Author and Year",mlab="",shade=TRUE,xlab="",
      ylim=c(min(-3,nrow(d)-5),nrow(d)+3),top=3.5,
      lty=c("solid","dotted","blank"))
    add_header_rule(fp)
    text(c(-8.75,-5.25),res$k+2.8,c("EUS-CDS","ERCP"),cex=0.75,font=2)
    text(-16,-1,labels=heterogeneity_text(res),pos=4,cex=0.75)
  } else {
    forest(d$yi,vi=d$vi,slab=paste(raw$Study),
      atransf=exp,at=log(c(0.05,0.25,1,4)),xlim=c(-16,6),
      ilab=ilab,ilab.lab=ilab_labels,
      ilab.xpos=c(-9.5,-8,-6,-4.5),cex=0.75,
      header="First Author and Year",shade=TRUE,xlab="",
      ylim=c(min(-3,nrow(d)-5),nrow(d)+3),top=3.5)
    text(c(-8.75,-5.25),nrow(d)+2.8,c("EUS-CDS","ERCP"),cex=0.75,font=2)
    if (!is.null(z$res)) {
      addpoly(z$res,row=-1,atransf=exp,mlab="",efac=.55,cex=.82)
      text(-16,-2,labels=heterogeneity_text(z$res),pos=4,cex=.75)
    } else {
      text(-16,-1,labels=if (z$event_only)
        "Descriptive event-count ratio only; not pooled"
        else "Single-study outcome; no pooled estimate",pos=4,cex=.75)
    }
  }
  title(z$label,cex.main=1.05,font.main=2,line=3.0)
  if (!z$event_only && z$label!="PD rate") {
    success <- z$label %in% c("Clinical success (stent)","Technical success (stent)","R0 resection rate")
    favours_rr(success)
  }
}

plot_continuous <- function(z) {
  d <- z$data
  ilab <- cbind(paste0(fmtx(z$raw$mean_eus,1)," (",fmtx(z$raw$sd_eus,1),")"),
                z$raw$n_eus,
                paste0(fmtx(z$raw$mean_ercp,1)," (",fmtx(z$raw$sd_ercp,1),")"),
                z$raw$n_ercp)
  lim <- range(c(d$yi-1.96*sqrt(d$vi),d$yi+1.96*sqrt(d$vi),
                 if (!is.null(z$res)) z$res$ci.lb else 0,
                 if (!is.null(z$res)) z$res$ci.ub else 0,0),finite=TRUE)
  span <- diff(lim)
  if (!is.finite(span) || span<=0) span <- 1
  alim <- lim+c(-.12,.12)*span
  left <- min(alim); right <- max(alim)
  xpos <- left-span*c(3.35,2.8,2.25,1.55)
  xlim <- c(left-4.8*span,right+1.8*span)
  textpos <- c(left-4.55*span,right+1.65*span)
  par(mar=c(5.4,.5,5.0,.5),family="sans")

  if (!is.null(z$res)) {
    res <- z$res
    fp <- forest(res,at=pretty(alim,n=4),alim=alim,xlim=xlim,textpos=textpos,
      ilab=ilab,ilab.lab=c("Mean (SD)","n","Mean (SD)","n"),
      ilab.xpos=xpos,cex=0.75,header="First Author and Year",mlab="",shade=TRUE,
      ylim=c(min(-3,nrow(d)-5),nrow(d)+3),top=3.5,
      lty=c("solid","dotted","blank"))
    add_header_rule(fp)
    text(c(mean(xpos[1:2]),mean(xpos[3:4])),res$k+2.8,
         c("EUS-CDS","ERCP"),cex=0.75,font=2)
    text(textpos[1],-1,labels=heterogeneity_text(res),pos=4,cex=0.75)
  } else {
    forest(d$yi,vi=d$vi,slab=paste(z$raw$Study),
      at=pretty(alim,n=4),alim=alim,xlim=xlim,textpos=textpos,
      ilab=ilab,ilab.lab=c("Mean (SD)","n","Mean (SD)","n"),
      ilab.xpos=xpos,cex=0.75,header="First Author and Year",shade=TRUE,
      ylim=c(min(-3,nrow(d)-5),nrow(d)+3),top=3.5)
    text(c(mean(xpos[1:2]),mean(xpos[3:4])),nrow(d)+2.8,
         c("EUS-CDS","ERCP"),cex=0.75,font=2)
    text(textpos[1],-1,labels="Single-study outcome; no pooled estimate",
         pos=4,cex=0.75)
  }
  title(z$label,cex.main=1.05,font.main=2,line=3.0)
}

pdf(file.path(out,"figures/exploratory/All_Exploratory_Outcomes.pdf"),
    width=13.5,height=8.5,onefile=TRUE,useDingbats=FALSE)
for (z in binary) plot_binary(z)
for (z in cont_models) plot_continuous(z)
dev.off()

safe_name <- function(x) gsub("[^A-Za-z0-9]+","_",tolower(x))
for (z in binary) {
  png(file.path(out,"figures/exploratory",paste0(safe_name(z$label),".png")),
      width=13.5,height=8.5,units="in",res=250,type="cairo",bg="white")
  plot_binary(z); dev.off()
}
for (z in cont_models) {
  png(file.path(out,"figures/exploratory",paste0(safe_name(z$label),".png")),
      width=13.5,height=8.5,units="in",res=250,type="cairo",bg="white")
  plot_continuous(z); dev.off()
}
if (!is.null(popf_strict)) {
  png(file.path(out,"figures/exploratory","popf_strict_grade_BC_sensitivity.png"),
      width=13.5,height=8.5,units="in",res=250,type="cairo",bg="white")
  forest(popf_strict,atransf=exp,at=log(c(0.05,0.25,1,4)),xlim=c(-16,6),
    cex=.75,header="Strict POPF grade B/C sensitivity (Janet excluded)",
    mlab="",shade=TRUE)
  dev.off()
}

outcome_cols <- c("#24527A","#24766F","#A65B35","#72558A","#4C78A8",
  "#B45F06","#2A9D8F","#8C564B","#6C757D","#7A5195","#3B7A57","#C44536",
  "#567189","#9C755F","#4D908E","#BC6C25","#577590","#8D6E63",
  "#355070","#6A994E","#9A6D38","#4361A8","#AA4465","#588157")
colour_for <- function(i) outcome_cols[(i-1) %% length(outcome_cols)+1]

binary_summary <- function(labels, direction="adverse", last_panel=FALSE) {
  groups <- Filter(function(z) !is.null(z) && !is.null(z$res),binary[labels])
  groups <- groups[vapply(groups,function(z)nrow(z$pool)>=2,logical(1))]
  if (!length(groups)) { plot.new(); return(invisible(NULL)) }

  cursor <- 0; g <- vector("list",length(groups))
  for (i in seq_along(groups)) {
    z <- groups[[i]]; k <- nrow(z$pool)
    studyrows <- cursor-seq_len(k)
    pooledrow <- min(studyrows)-.85
    heterow <- pooledrow-.85
    g[[i]] <- list(z=z,rows=studyrows,poolrow=pooledrow,
                   hetrow=heterow,col=colour_for(i))
    cursor <- heterow-.5
  }

  yi <- unlist(lapply(g,function(a)a$z$pool$yi))
  vi <- unlist(lapply(g,function(a)a$z$pool$vi))
  slab <- unlist(lapply(g,function(a)paste(a$z$pool$Study)))
  rows <- unlist(lapply(g,function(a)a$rows))
  studycols <- unlist(lapply(g,function(a)rep(a$col,length(a$rows))))
  top <- max(rows)
  bottom <- min(vapply(g,function(a)a$hetrow,numeric(1)))
  par(mar=c(if (last_panel) 6.2 else 3.0,.35,.8,.35),family="sans")
  forest(yi,vi=vi,slab=slab,rows=rows,atransf=exp,
    at=log(c(0.05,0.25,1,4)),xlim=c(-11,6),textpos=c(-10.8,5.2),
    cex=.92,header="First Author and Year",xlab="",
    shade=TRUE,col=studycols,colci=studycols,
    ylim=c(bottom-1.8,top+3.0),top=3.5,lty=c("solid","dotted","blank"))

  for (a in g) {
    text(-10.8,a$poolrow,a$z$label,adj=c(0,.5),cex=.98,font=2,col=a$col)
    addpoly(a$z$res,row=a$poolrow,atransf=exp,mlab="",annotate=TRUE,
            col=a$col,border=a$col,efac=.65,cex=.95)
    text(-10.8,a$hetrow,labels=heterogeneity_text(a$z$res),pos=4,cex=.82)
  }
  favours_rr(direction=="success")
}

continuous_summary <- function() {
  key_continuous <- c("Operative time (min)",
                      "Postoperative length of stay (days)")
  groups <- Filter(function(z)!is.null(z$smd_res) && z$label %in% key_continuous,
                   cont_models)
  cursor <- 0; g <- vector("list",length(groups))
  for (i in seq_along(groups)) {
    z <- groups[[i]]; k <- nrow(z$smd)
    studyrows <- cursor-seq_len(k)
    pooledrow <- min(studyrows)-.85; heterow <- pooledrow-.85
    g[[i]] <- list(z=z,rows=studyrows,poolrow=pooledrow,
                   hetrow=heterow,col=colour_for(i))
    cursor <- heterow-.5
  }
  yi <- unlist(lapply(g,function(a)a$z$smd$yi))
  vi <- unlist(lapply(g,function(a)a$z$smd$vi))
  slab <- unlist(lapply(g,function(a)a$z$raw$Study))
  rows <- unlist(lapply(g,function(a)a$rows))
  studycols <- unlist(lapply(g,function(a)rep(a$col,length(a$rows))))
  top <- max(rows)
  bottom <- min(vapply(g,function(a)a$hetrow,numeric(1)))
  lim <- range(c(yi-1.96*sqrt(vi),yi+1.96*sqrt(vi),
    vapply(g,function(a)a$z$smd_res$ci.lb,numeric(1)),
    vapply(g,function(a)a$z$smd_res$ci.ub,numeric(1)),0))
  alim <- lim+c(-.12,.12)*diff(lim)
  par(mar=c(6.2,.35,.8,.35),family="sans")
  forest(yi,vi=vi,slab=slab,rows=rows,at=pretty(alim,n=5),alim=alim,
    xlim=c(-11,6),textpos=c(-10.8,5.2),cex=.92,annotate=TRUE,
    header="First Author and Year",xlab="Hedges g (EUS-CDS minus ERCP)",
    shade=TRUE,col=studycols,colci=studycols,
    ylim=c(bottom-1.8,top+3.0),top=3.5,lty=c("solid","dotted","blank"))
  for (a in g) {
    text(-10.8,a$poolrow,a$z$label,adj=c(0,.5),cex=.98,font=2,col=a$col)
    addpoly(a$z$smd_res,row=a$poolrow,mlab="",annotate=TRUE,
            col=a$col,border=a$col,efac=.65,cex=.95)
    text(-10.8,a$hetrow,labels=heterogeneity_text(a$z$smd_res),pos=4,cex=.82)
  }

}

save_plot <- function(stem,draw,width,height) {
  pdf(paste0(stem,".pdf"),width=width,height=height,useDingbats=FALSE)
  draw(); dev.off()
  png(paste0(stem,".png"),width=width,height=height,units="in",
      res=400,type="cairo",bg="white")
  draw(); dev.off()
  tiff(paste0(stem,".tiff"),width=width,height=height,units="in",
       res=400,compression="lzw",type="cairo",bg="white")
  draw(); dev.off()
}

figure1 <- function() {
  par(oma=c(.6,.5,2,.5))
  layout(matrix(1:2,ncol=1),heights=c(1,1))
  binary_summary(c(popf,"Major postoperative complications",
                   "Any postoperative complication",
                   "Postoperative mortality after PD"),"adverse",last_panel=FALSE)
  binary_summary(c("Biliary leak","Delayed gastric emptying",
                   "Postoperative hemorrhage",
                   "Intra-abdominal infection/abscess (PD)"),"adverse",last_panel=TRUE)
  mtext("Key postoperative Whipple outcomes: EUS-CDS versus ERCP",
        side=3,outer=TRUE,line=.35,cex=1.35,font=2)
}
figure2 <- function() {
  par(oma=c(.6,.5,2,.5))
  layout(matrix(1:2,ncol=1),heights=c(1,1))
  binary_summary(c("Clinical success (stent)","Technical success (stent)",
                   "R0 resection rate"),"success",last_panel=FALSE)
  continuous_summary()
  mtext("Key procedural and perioperative outcomes: EUS-CDS versus ERCP",
        side=3,outer=TRUE,line=.35,cex=1.35,font=2)
}
save_plot(file.path(out,"figures/summary/Summary_Figure_1_Postoperative"),figure1,13.5,17.8)
save_plot(file.path(out,"figures/summary/Summary_Figure_2_Procedural"),figure2,13.5,14.0)

tab <- list()
add_model <- function(label,measure,res,studies) {
  data.frame(outcome=label,measure=measure,k=res$k,
    estimate=if(measure=="RR")exp(as.numeric(res$b)) else as.numeric(res$b),
    ci_low=if(measure=="RR")exp(res$ci.lb) else res$ci.lb,
    ci_high=if(measure=="RR")exp(res$ci.ub) else res$ci.ub,
    p=res$pval,Q=res$QE,Q_df=res$k-res$p,Q_p=res$QEp,
    I2=res$I2,tau2=res$tau2,studies=paste(studies,collapse=" | "))
}
interpret <- function(measure,est,lo,hi,event_only=FALSE,success=FALSE) {
  if (event_only) return("Descriptive event-count ratio only; repeat events may occur and this is not a patient-level risk.")
  null <- if (measure=="RR") 1 else 0
  if (lo<=null && hi>=null) return("No clear difference detected; the confidence interval includes the null.")
  if (measure=="RR") {
    favours_eus <- if (success) est>1 else est<1
    return(if (favours_eus)
      "The estimate favours EUS-CDS and the confidence interval excludes the null."
    else
      "The estimate favours ERCP (control) and the confidence interval excludes the null.")
  }
  if (est<0) return("The estimate indicates a lower value with EUS-CDS and the confidence interval excludes no difference.")
  "The estimate indicates a lower value with ERCP and the confidence interval excludes no difference."
}
conclusions <- list()
for (z in binary) {
  if (!is.null(z$res)) {
    row <- add_model(z$label,"RR",z$res,z$pool$Study)
    tab[[length(tab)+1]] <- row
    conclusions[[length(conclusions)+1]] <- data.frame(
      outcome=z$label,measure="RR",k=z$res$k,estimate=row$estimate,
      ci_low=row$ci_low,ci_high=row$ci_high,p=row$p,
      conclusion=interpret("RR",row$estimate,row$ci_low,row$ci_high,
        success=z$label %in% c("Clinical success (stent)","Technical success (stent)","R0 resection rate")))
  } else {
    conclusions[[length(conclusions)+1]] <- data.frame(
      outcome=z$label,measure=if(z$event_only)"event-count ratio" else "RR",
      k=nrow(z$data),estimate=NA,ci_low=NA,ci_high=NA,p=NA,
      conclusion=if(z$event_only)interpret("RR",NA,NA,NA,TRUE) else
        "Single-study outcome; no pooled estimate, so no comparative conclusion.")
  }
}
for (z in cont_models) {
  if (!is.null(z$res)) {
    row <- add_model(z$label,"MD",z$res,z$raw$Study)
    tab[[length(tab)+1]] <- row
    tab[[length(tab)+1]] <- add_model(z$label,"Hedges g",z$smd_res,z$raw$Study)
    conclusions[[length(conclusions)+1]] <- data.frame(
      outcome=z$label,measure="MD",k=z$res$k,estimate=row$estimate,
      ci_low=row$ci_low,ci_high=row$ci_high,p=row$p,
      conclusion=interpret("MD",row$estimate,row$ci_low,row$ci_high))
  } else {
    conclusions[[length(conclusions)+1]] <- data.frame(
      outcome=z$label,measure="MD",k=nrow(z$data),estimate=NA,
      ci_low=NA,ci_high=NA,p=NA,
      conclusion="Single-study outcome; displayed descriptively without a pooled estimate.")
  }
}
if (!is.null(popf_strict)) {
  row <- add_model("Strict POPF grade B/C (Janet excluded)","RR",
                   popf_strict,c("Belfil 2026","Fritzsche 2025"))
  tab[[length(tab)+1]] <- row
  conclusions[[length(conclusions)+1]] <- data.frame(
    outcome="Strict POPF grade B/C (Janet excluded)",measure="RR",k=popf_strict$k,
    estimate=row$estimate,ci_low=row$ci_low,ci_high=row$ci_high,p=row$p,
    conclusion=interpret("RR",row$estimate,row$ci_low,row$ci_high))
}
# Sensitivity for key surgical continuous outcomes: omit Chen because PD Ns conflict.
sensitivity <- list()
for (nm in c("Operative time (min)","Postoperative length of stay (days)")) {
  d <- continuous[continuous$Outcome==nm & continuous$Study!="Chen 2023 (ELEMENT)",]
  for (measure in c("MD","SMD")) {
    es <- if (measure=="MD") {
      escalc(measure="MD",m1i=mean_eus,sd1i=sd_eus,n1i=n_eus,
             m2i=mean_ercp,sd2i=sd_ercp,n2i=n_ercp,data=d)
    } else {
      escalc(measure="SMD",m1i=mean_eus,sd1i=sd_eus,n1i=n_eus,
             m2i=mean_ercp,sd2i=sd_ercp,n2i=n_ercp,data=d)
    }
    res <- if (nrow(es)>=2) rma(yi,vi,data=es) else NULL
    if (!is.null(res)) sensitivity[[length(sensitivity)+1]] <- data.frame(
      outcome=nm,analysis="Chen excluded",measure=measure,k=res$k,
      estimate=as.numeric(res$b),ci_low=res$ci.lb,ci_high=res$ci.ub,
      p=res$pval,Q=res$QE,Q_df=res$k-res$p,Q_p=res$QEp,
      I2=res$I2,tau2=res$tau2,studies=paste(d$Study,collapse=" | "))
  }
}
write.csv(do.call(rbind,sensitivity),file.path(out,"continuous_sensitivity_excluding_Chen.csv"),row.names=FALSE)

write.csv(do.call(rbind,tab),file.path(out,"model_summary.csv"),row.names=FALSE)
write.csv(do.call(rbind,conclusions),file.path(out,"outcome_conclusions.csv"),row.names=FALSE)

writeLines(c(
  paste("Source: newdata.csv; ",nrow(dat)," extracted outcomes.",sep=""),
  "Each outcome is modelled separately. Summary figures display all study rows and one outcome-specific diamond when at least two contributions are available.",
  "Binary outcomes: risk ratios from event counts and denominators; continuity correction 0.5 only for zero cells.",
  "Continuous conversions: reported mean/SD retained; medians/IQR use estmeansd QE; Fritzsche mean 95% bootstrap CI converted approximately to SD.",
  "The model call follows the supplied example: rma(yi, vi, data=...). Default REML and normal-based inference; no Hartung-Knapp adjustment.",
  "Broad POPF includes Janet 2023 although grade was not stated; strict grade B/C sensitivity excludes Janet.",
  "Chen operative time and postoperative LOS retain Supplementary Table 4 headings n=73/71, although the main trial reports PD in only 6/73 vs 4/71; interpret cautiously. Chen LOS control SD=9.3. A sensitivity file repeats the MD and Hedges g models without Chen.",
  "Fritzsche postoperative LOS uses n=40/121; time to surgery without neoadjuvant therapy uses n=32/70; R0 denominators 38/118 are inferred from reported percentages. Surgical site infection is kept separate from intra-abdominal infection.",
  "Janet clinical success uses n=28/114 and technical success n=28/127; postoperative LOS remains n=28/128, mortality n=27/128, and delayed gastric emptying n=27/127. Time to neoadjuvant therapy uses n=5/31; surgery intervals are separate for upfront surgery n=23/97 and after neoadjuvant therapy n=5/31. Biliary and gastric fistulas are recorded separately.",
  "Belfil continuous outcome-specific Ns are not reported separately; arm Ns 32/78 are assumed.",
  "Chen 1-year stent dysfunction uses full ITT counts (7/73 vs 7/71); the trial includes patients who did not undergo PD, so it is displayed separately and excluded from PD-only pooled dysfunction.",
  "Drainage AE and drainage pancreatitis may include repeat events; they are descriptive only, not pooled as patient-level risks.",
  "All binary comparisons are crude observational arm-level comparisons. Study populations, definitions, and follow-up differ; non-significance is not equivalence or non-inferiority."
),file.path(out,"data_quality_and_methods.txt"))

message("Completed ",length(binary)+length(cont_models),
        " outcome-specific forests and two BCG-style two-panel summary figures.")
