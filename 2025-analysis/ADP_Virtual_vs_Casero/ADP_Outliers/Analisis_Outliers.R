# ADP: outlier screening and sensitivity (base R; no packages needed)
# Open the Rproj and Source this script. Original data are never overwritten.
input <- 'data-internet-sala.csv'
if (!file.exists(input)) input <- file.choose()
out <- file.path(dirname(input), 'Outlier_analysis'); dir.create(out, showWarnings=FALSE)
writeLines('RUNNING', file.path(out,'run_status.txt'))
run <- function() {
  # Exploratory settings, NOT validated exclusion criteria.
  upper_limit <- 1e6 # meters; only gross input anomalies, not a perceptual bound
  threshold <- 3
  min_n <- 3
  zero_mad_ratio <- 2 # alternative E: > factor 2 from median, only when MAD=0
  x <- read.csv(input, stringsAsFactors=FALSE)
  stopifnot(all(c('subject','trial','target_distance','perc_distance','condition') %in% names(x)))
  stopifnot(all(x$condition %in% c('Controlled environment','Unknown environment')), all(x$target_distance %in% 1:6), !anyNA(x$subject), !anyNA(x$trial))
  x$condition <- factor(x$condition, levels=c('Controlled environment','Unknown environment'),labels=c('Laboratory','Remote'))
  x$id <- interaction(x$condition,x$subject,drop=TRUE); x$row_id <- seq_len(nrow(x))
  stopifnot(!anyDuplicated(x[c('id','trial')]))
  x$invalid <- !is.finite(x$perc_distance) | x$perc_distance<=0
  x$gross <- !x$invalid & x$perc_distance>upper_limit
  x$log_p <- NA_real_; x$log_p[!x$invalid] <- log10(x$perc_distance[!x$invalid]); x$log_d <- log10(x$target_distance)
  x$bias <- x$log_p-x$log_d
  save <- function(d,n) write.csv(d,file.path(out,paste0(n,'.csv')),row.names=FALSE)
  groups <- function(d,cols) split(seq_len(nrow(d)),do.call(interaction,c(unname(as.list(d[cols])),list(drop=TRUE))))
  flag <- function(z, fallback=FALSE) {
    m <- median(z); s <- mad(z,constant=1.4826); n <- length(z)
    f <- rep(FALSE,n)
    if(n>=min_n && s>0) f <- abs(z-m)>threshold*s
    if(n>=min_n && s==0 && fallback) f <- abs(z-m)>log10(zero_mad_ratio)
    list(flag=f,median=m,mad=s,n=n)
  }
  screen <- function(base,fallback=FALSE) {
    d <- x[base,]; d$trial_flag <- FALSE; d$trial_mad <- d$trial_median <- d$trial_n <- NA_real_
    for(i in groups(d,c('id','target_distance'))) {
      a <- flag(d$log_p[i],fallback); d$trial_flag[i] <- a$flag; d$trial_mad[i] <- a$mad; d$trial_median[i] <- a$median; d$trial_n[i] <- a$n
    }
    t <- d[!d$trial_flag,]; cells <- make_cells(t); cells$cell_flag <- FALSE; cells$cell_mad <- cells$cell_median <- NA_real_
    for(i in groups(cells,c('condition','target_distance'))) {
      a <- flag(cells$bias[i],FALSE); cells$cell_flag[i] <- a$flag; cells$cell_mad[i] <- a$mad; cells$cell_median[i] <- a$median
    }
    key <- function(d) paste(d$id,d$target_distance,sep=':')
    d$cell_flag <- key(d) %in% key(cells[cells$cell_flag,]); list(audit=d,cells=cells,trial=t,both=t[!key(t) %in% key(cells[cells$cell_flag,]),])
  }
  make_cells <- function(d) do.call(rbind,lapply(groups(d,c('id','target_distance')),function(i) {
    a <- d[i,]; data.frame(id=a$id[1],condition=a$condition[1],target_distance=a$target_distance[1],log_d=a$log_d[1],n=nrow(a),log_p=mean(a$log_p),bias=mean(a$bias),abs_bias=mean(abs(a$bias)),sd_log=sd(a$log_p))
  }))
  A <- x[!x$invalid,]; B <- x[!x$invalid & !x$gross,]; s <- screen(!x$invalid & !x$gross); e <- screen(!x$invalid & !x$gross,TRUE); old <- screen(!x$invalid)
  sets <- list(A=A,B=B,C=s$trial,D=s$both,E=e$both,Legacy=old$both)
  audit <- x
  for(nm in names(sets)) audit[[paste0('keep_',nm)]] <- x$row_id %in% sets[[nm]]$row_id
  save(audit,'trial_audit_all_methods'); save(s$audit,'trial_MAD_audit'); save(s$cells,'cell_MAD_audit'); save(e$audit,'zero_MAD_alternative_audit'); save(e$cells,'zero_MAD_alternative_cells'); save(x[x$invalid|x$gross,],'invalid_and_gross'); save(x[order(-x$perc_distance),][seq_len(min(50,nrow(x))),],'largest_responses')
  z <- unique(s$audit[c('id','condition','target_distance','trial_mad','trial_n')]); save(z,'MAD_zero_diagnostics'); save(aggregate(cbind(zero=as.integer(z$trial_mad==0),cells=rep(1,nrow(z)))~condition,z,sum),'MAD_zero_counts')
  counts <- list(); desc <- list(); params <- list(); variability <- list(); coverage <- list()
  for(nm in names(sets)) {
    d <- sets[[nm]]; c <- make_cells(d); save(d,paste0('trials_',nm)); save(c,paste0('cells_',nm))
    for(g in levels(x$condition)) {
      orig <- x[x$condition==g,]; a <- d[d$condition==g,]; b <- c[c$condition==g,]
      counts[[length(counts)+1]] <- data.frame(method=nm,condition=g,original=nrow(orig),retained=nrow(a),excluded=nrow(orig)-nrow(a),percent_excluded=100*(1-nrow(a)/nrow(orig)),participants=length(unique(a$id)),cells=nrow(b))
      for(j in 1:6) { v <- b[b$target_distance==j,]; desc[[length(desc)+1]] <- data.frame(method=nm,condition=g,distance=j,n=nrow(v),geometric_mean=10^mean(v$log_p),between_sd=sd(v$log_p),within_sd=mean(v$sd_log,na.rm=TRUE),mean_abs_log_bias=mean(v$abs_bias)) }
      for(id in unique(as.character(b$id))) { v <- b[as.character(b$id)==id,]; coverage[[length(coverage)+1]] <- data.frame(method=nm,condition=g,id=id,cells=nrow(v),trials=sum(v$n)); if(nrow(v)>=3) { co <- coef(lm(log_p~log_d,v)); params[[length(params)+1]] <- data.frame(method=nm,condition=g,id=id,cells=nrow(v),intercept=unname(co[1]),exponent=unname(co[2]),within_sd=mean(v$sd_log,na.rm=TRUE)) } }
    }
  }
  counts <- do.call(rbind,counts); desc <- do.call(rbind,desc); params <- do.call(rbind,params); save(counts,'exclusion_counts'); save(desc,'descriptive_sensitivity'); save(params,'individual_parameters'); save(do.call(rbind,coverage),'participant_coverage')
  for(i in groups(params,c('method','condition'))) { v <- params[i,]; variability[[length(variability)+1]] <- data.frame(method=v$method[1],condition=v$condition[1],n=nrow(v),mean_exponent=mean(v$exponent),sd_exponent=sd(v$exponent),mean_intercept=mean(v$intercept),sd_intercept=sd(v$intercept),mean_within_sd=mean(v$within_sd,na.rm=TRUE)) }
  save(do.call(rbind,variability),'parameter_sensitivity_descriptive')
  # Optional mixed models: only if packages already installed; no automatic installation.
  if(all(vapply(c('lmerTest','emmeans','lme4'),requireNamespace,logical(1),quietly=TRUE))) {
    for(nm in names(sets)) tryCatch({ c <- make_cells(sets[[nm]]); m <- lmerTest::lmer(log_p~log_d*condition+(1+log_d|id),data=c,REML=TRUE); sl <- emmeans::emtrends(m,~condition,var='log_d',lmer.df='satterthwaite'); it <- emmeans::emmeans(m,~condition,at=list(log_d=0),lmer.df='satterthwaite'); capture.output(summary(m),lme4::isSingular(m),m@optinfo$conv,summary(sl,infer=TRUE),summary(pairs(sl),infer=TRUE),summary(it,infer=TRUE),summary(pairs(it),infer=TRUE),file=file.path(out,paste0('LMM_',nm,'.txt'))) },error=function(err) writeLines(conditionMessage(err),file.path(out,paste0('LMM_error_',nm,'.txt'))))
  } else writeLines('Optional LMM skipped: install lmerTest, emmeans and lme4 to enable.',file.path(out,'LMM_status.txt'))
  png(file.path(out,'01_exclusion_percent.png'),width=1500,height=900,res=150); mat <- xtabs(percent_excluded~condition+method,counts); barplot(mat,beside=TRUE,col=c('steelblue','darkorange'),ylab='Excluded trials (%)',legend.text=rownames(mat),args.legend=list(x='topleft',bty='n')); dev.off()
  png(file.path(out,'02_ADP_sensitivity.png'),width=1600,height=850,res=150); par(mfrow=c(1,2)); cols <- seq_along(sets); for(g in levels(x$condition)) { v <- desc[desc$condition==g,]; plot(1:6,1:6,type='n',ylim=range(c(1:6,v$geometric_mean),finite=TRUE),xlab='Simulated distance (m)',ylab='Geometric mean perceived distance (m)',main=g); abline(0,1,lty=2,col='grey'); for(j in seq_along(sets)) { a <- v[v$method==names(sets)[j],]; lines(a$distance,a$geometric_mean,type='b',col=cols[j],pch=j) }; legend('topleft',names(sets),col=cols,pch=seq_along(sets),lty=1,bty='n',cex=.75) }; dev.off()
  png(file.path(out,'03_trial_flags.png'),width=1600,height=850,res=150); par(mfrow=c(1,2)); for(g in levels(x$condition)) { v <- s$audit[s$audit$condition==g,]; plot(jitter(v$target_distance),v$log_p,col=ifelse(v$trial_flag,'red',ifelse(v$cell_flag,'orange','grey50')),pch=16,cex=.6,xlab='Simulated distance (m)',ylab='log10 perceived distance',main=g); legend('topleft',c('Trial MAD','Cell MAD','Retained'),col=c('red','orange','grey50'),pch=16,bty='n',cex=.8) }; dev.off()
  writeLines(c(paste('Upper limit:',upper_limit),paste('MAD threshold:',threshold),paste('Minimum n:',min_n),paste('Zero MAD fallback ratio:',zero_mad_ratio),'Legacy = original two-stage MAD without gross limit. E fallback applies only at trial level. All comparisons exploratory.'),file.path(out,'settings.txt'))
  capture.output(sessionInfo(),file=file.path(out,'session_info.txt')); print(counts)
}
tryCatch({run(); writeLines('COMPLETE',file.path(out,'run_status.txt'))},error=function(e){writeLines(paste('ERROR:',conditionMessage(e)),file.path(out,'run_status.txt')); stop(e)})
