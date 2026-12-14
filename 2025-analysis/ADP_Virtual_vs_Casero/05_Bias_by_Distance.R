# Run from RStudio. Uses the corrected CSV and the latest matching complementary run.
options(contrasts=c('contr.sum','contr.poly'),width=120)
PROJECT_DIR <- path.expand('~/GitHub/adp-julio-unq/2025-analysis/ADP_Virtual_vs_Casero')
if(!dir.exists(PROJECT_DIR)) stop('Edit PROJECT_DIR to your project folder.')
C <- c('Controlled environment','Unknown environment')
packages <- c('glmmTMB','emmeans','car')
missing <- packages[!vapply(packages,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing)
library(glmmTMB); library(emmeans)
input <- file.path(PROJECT_DIR,'data-internet-sala.csv')
raw <- read.csv(input)
stopifnot(nrow(raw)==3240,all(raw$condition %in% C),all(raw$target_distance %in% 1:6),!any(raw$subject==87 & raw$condition==C[2] & raw$perc_distance %in% c(750,820,830,840),na.rm=TRUE))
raw$id <- interaction(factor(raw$condition,levels=C),raw$subject,drop=TRUE)
d <- subset(raw,is.finite(perc_distance)&perc_distance>0&perc_distance<=1e6)
d$log_p <- log10(d$perc_distance)
cells <- aggregate(log_p~id+condition+target_distance,d,mean)
cells$condition <- factor(cells$condition,levels=C); cells$id <- factor(cells$id)
cells$log_d <- log10(cells$target_distance); cells$distance <- factor(cells$target_distance,levels=1:6); cells$bias <- cells$log_p-cells$log_d
stopifnot(nrow(d)==3223,nrow(cells)==647,nlevels(cells$id)==108)
# Match the existing run by participant-distance values, not just modification time.
files <- list.files(PROJECT_DIR,pattern='^Figure_data_complementary\\.rds$',recursive=TRUE,full.names=TRUE)
key <- function(x) paste(x$id,x$target_distance,sep='|')
match_run <- function(f){tryCatch({a<-readRDS(f)$cells; j<-match(key(cells),key(a)); nrow(a)==nrow(cells)&&!anyNA(j)&&max(abs(cells$log_p-a$log_p[j]))<1e-10},error=function(e)FALSE)}
files <- files[vapply(files,match_run,logical(1))]
if(!length(files)) stop('No complementary run matches the corrected CSV.')
root <- dirname(files[which.max(file.info(files)$mtime)])
out <- file.path(root,'BIAS_BY_DISTANCE'); dir.create(out,showWarnings=FALSE)
S <- function(x,n) write.csv(as.data.frame(x),file.path(out,paste0(n,'.csv')),row.names=FALSE)
# Categorical mean; same common random intercept/slope and dispersion as selected PAD run.
sel <- read.csv(file.path(root,'statistics','04_provisional_PAD_selection.csv'))$model[1]
disp <- sub('^[^_]+_','',sel)
df <- switch(disp,interaction=~condition*log_d,combined=~condition+log_d,constant=~1,condition=~condition,distance=~log_d,stop('Unknown dispersion'))
m <- glmmTMB(bias~distance*condition+(1+log_d|id),data=cells,dispformula=df,family=gaussian(),REML=FALSE,control=glmmTMBControl(optCtrl=list(iter.max=2000,eval.max=3000)))
stopifnot(isTRUE(m$sdr$pdHess),m$fit$convergence==0)
saveRDS(m,file.path(out,'bias_model.rds'))
w <- as.data.frame(car::Anova(m,type=3,component='cond')); S(cbind(effect=rownames(w),w),'01_Wald')
e <- emmeans(m,~condition|distance)
zero <- as.data.frame(summary(e,infer=c(TRUE,TRUE),null=0,adjust='none')); zero$p_holm <- p.adjust(zero$p.value,'holm'); S(zero,'02_zero_contrasts')
ct <- as.data.frame(summary(contrast(e,list('Home - Lab'=c(-1,1))),infer=TRUE,adjust='none')); ct$p_holm <- p.adjust(ct$p.value,'holm'); S(ct,'03_between_contrasts')
# Descriptive estimates and cluster bootstrap, retaining all available cells.
# Equal participant weighting at each distance; resample whole participant profiles.
B <- 5000L; set.seed(20261214)
mat <- lapply(C,function(g){a<-cells[cells$condition==g,]; ids<-unique(as.character(a$id)); z<-matrix(NA_real_,length(ids),6); z[cbind(match(a$id,ids),a$target_distance)]<-a$bias; z})
obs <- lapply(mat,colMeans,na.rm=TRUE)
boot <- lapply(mat,function(z) t(replicate(B,colMeans(z[sample.int(nrow(z),nrow(z),replace=TRUE),,drop=FALSE],na.rm=TRUE))))
ci <- function(z) t(apply(z,2,quantile,c(.025,.975),na.rm=TRUE))
pct <- function(x) 100*(10^x-1)
summary_tab <- do.call(rbind,lapply(1:2,function(i){q<-ci(boot[[i]]); data.frame(condition=C[i],distance=1:6,n=colSums(!is.na(mat[[i]])),estimate=pct(obs[[i]]),lower=pct(q[,1]),upper=pct(q[,2]))}))
S(summary_tab,'04_observed_bias')
# Bootstrap simultaneous intervals for six between-condition log-bias contrasts.
delta <- boot[[2]]-boot[[1]]; est <- obs[[2]]-obs[[1]]; se<-apply(delta,2,sd); q<-quantile(apply(abs(sweep(sweep(delta,2,est,'-'),2,se,'/')),1,max),.95); ci_d<-ci(delta)
S(data.frame(distance=1:6,difference=est,lower=ci_d[,1],upper=ci_d[,2],simultaneous_lower=est-q*se,simultaneous_upper=est+q*se),'05_bootstrap_difference')
# Model-based estimates on percentage scale, separate from observed bootstrap estimates.
lo<-grep('lower.CL|asymp.LCL',names(zero),value=TRUE)[1]; hi<-grep('upper.CL|asymp.UCL',names(zero),value=TRUE)[1]
S(data.frame(condition=zero$condition,distance=zero$distance,estimate=pct(zero$emmean),lower=pct(zero[[lo]]),upper=pct(zero[[hi]]),p_holm=zero$p_holm),'06_model_bias')
S(cells,'07_cells'); writeLines(capture.output(sessionInfo()),file.path(out,'sessionInfo.txt'))
writeLines(c('COMPLETE',normalizePath(input),normalizePath(root),paste('Dispersion:',disp)),file.path(out,'RUN_STATUS.txt'))
print(summary_tab); print(ct); print(zero); cat('\nCOMPLETE:',out,'\n')
