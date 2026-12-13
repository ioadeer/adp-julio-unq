# ADP: Laboratory vs Remote | master analysis
# Run from the directory containing data-internet-sala.csv (or edit input).
packages <- c('tidyverse','lme4','lmerTest','emmeans','performance','nlme')
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly=TRUE)]
if(length(missing)) install.packages(missing)
library(tidyverse); library(lmerTest); library(emmeans)
options(contrasts=c('contr.sum','contr.poly'))
input <- 'data-internet-sala.csv'
if(!file.exists(input)) input <- file.choose()
out <- file.path(dirname(input),'ADP_analysis'); dir.create(out,showWarnings=FALSE)
fig <- file.path(out,'figures'); dir.create(fig,showWarnings=FALSE)
save_table <- function(x,name) write_csv(as.data.frame(x),file.path(out,paste0(name,'.csv')))
save_plot <- function(p,name,w=7,h=5) ggsave(file.path(fig,paste0(name,'.png')),p,width=w,height=h,dpi=300)
# 1. Import and validation
raw <- read_csv(input,show_col_types=FALSE)
stopifnot(all(c('subject','trial','target_distance','perc_distance','condition') %in% names(raw)))
stopifnot(all(raw$condition %in% c('Controlled environment','Unknown environment')),all(raw$target_distance %in% 1:6),!anyNA(raw$subject),!anyNA(raw$trial))
raw <- raw %>% mutate(row_id=row_number(),condition=factor(condition,levels=c('Controlled environment','Unknown environment'),labels=c('Laboratory','Remote')),id=interaction(condition,subject,drop=TRUE),invalid=!is.finite(perc_distance)|perc_distance<=0)
stopifnot(!anyDuplicated(raw[c('id','trial')]))
print(raw %>% group_by(condition) %>% summarise(participants=n_distinct(id),trials=n(),invalid=sum(invalid)))
save_table(raw %>% count(condition,id,target_distance),'design_check')
# 2. MAD on log10 responses, then signed mean log bias across subjects.
# Normal-consistent MAD; no flags if MAD=0 or fewer than 3 valid values.
mad_flag <- function(x,k=3) {
  ok <- is.finite(x); flag <- rep(FALSE,length(x)); z <- x[ok]
  if(length(z)<3) return(flag)
  s <- mad(z,constant=1.4826); if(!is.finite(s)||s==0) return(flag)
  flag[ok] <- abs(z-median(z))>k*s; flag
}
valid <- raw %>% filter(!invalid) %>% mutate(log_d=log10(target_distance),log_p=log10(perc_distance),log_bias=log_p-log_d)
trials <- valid %>% group_by(id,condition,target_distance) %>% mutate(flag_trial=mad_flag(log_p),zero_mad_trial=mad(log_p)==0) %>% ungroup()
trial_clean <- trials %>% filter(!flag_trial)
cell_flags <- trial_clean %>% group_by(id,condition,target_distance) %>% summarise(mean_bias=mean(log_bias),n_trials=n(),.groups='drop') %>% group_by(condition,target_distance) %>% mutate(flag_cell=mad_flag(mean_bias)) %>% ungroup()
clean <- trial_clean %>% anti_join(filter(cell_flags,flag_cell),by=c('id','condition','target_distance'))
audit <- raw %>% left_join(select(trials,row_id,flag_trial,zero_mad_trial),by='row_id') %>% left_join(select(cell_flags,id,condition,target_distance,flag_cell),by=c('id','condition','target_distance')) %>% mutate(status=case_when(invalid~'Invalid',flag_trial~'Trial MAD',flag_cell~'Cell MAD',TRUE~'Retained'))
save_table(audit,'trial_audit'); save_table(cell_flags,'cell_audit'); save_table(clean,'clean_trials')
counts <- audit %>% count(condition,status); print(counts); save_table(counts,'exclusion_counts')
print(clean %>% group_by(condition) %>% summarise(participants=n_distinct(id),trials=n()))
# 3. Cell summaries: equal weight per participant-distance, as in prior ADP work.
make_cells <- function(d) d %>% group_by(id,condition,target_distance,log_d) %>% summarise(n_trials=n(),log_p=mean(log_p),log_bias=mean(log_bias),abs_log_bias=mean(abs(log_bias)),sd_log=if(n()>1) sd(log_p) else NA_real_,.groups='drop') %>% mutate(geo_p=10^log_p)
cells <- make_cells(clean); save_table(cells,'clean_cells')
desc <- cells %>% group_by(condition,target_distance) %>% summarise(n=n(),mean_log=mean(log_p),se=sd(log_p)/sqrt(n),lo=10^(mean_log-qt(.975,n-1)*se),hi=10^(mean_log+qt(.975,n-1)*se),geo=10^mean_log,.groups='drop')
save_table(desc,'descriptive')
base_theme <- theme_bw(base_size=12)+theme(legend.position='top')
p <- ggplot(desc,aes(target_distance,geo,colour=condition))+geom_abline(slope=1,intercept=0,linetype=2)+geom_line()+geom_point()+geom_errorbar(aes(ymin=lo,ymax=hi),width=.1)+scale_x_continuous(breaks=1:6)+labs(x='Simulated distance (m)',y='Perceived distance (m)',colour=NULL)+base_theme
save_plot(p,'01_ADP_descriptive')
pa <- ggplot(audit %>% filter(!invalid),aes(target_distance,log10(perc_distance),colour=status))+geom_jitter(width=.12,height=0,alpha=.45)+facet_wrap(~condition)+labs(x='Simulated distance (m)',y='log10 perceived distance',colour=NULL)+base_theme
save_plot(pa,'00_outliers')
# 4. Power-law LMM. log_d=0 corresponds to 1 m.
fit <- function(d,y='log_p') {
 f <- as.formula(paste(y,'~ log_d * condition + (1 + log_d | id)'))
 lmer(f,data=d,REML=TRUE,control=lmerControl(optimizer='bobyqa',optCtrl=list(maxfun=200000)))
}
m <- fit(cells)
report <- function(m,name){
 capture.output(summary(m),anova(m,type=3,ddf='Satterthwaite'),performance::r2_nakagawa(m),file=file.path(out,paste0(name,'.txt')))
 save_table(as.data.frame(anova(m,type=3,ddf='Satterthwaite')) %>% tibble::rownames_to_column('term'),paste0(name,'_anova'))
}
report(m,'main_model'); print(summary(m)); print(anova(m,type=3)); print(lme4::isSingular(m))
# Do not silently change random-effects structure; inspect diagnostics.
sl <- emtrends(m,~condition,var='log_d',lmer.df='satterthwaite')
it <- emmeans(m,~condition,at=list(log_d=0),lmer.df='satterthwaite')
save_table(confint(sl),'exponents'); save_table(summary(pairs(sl),infer=TRUE),'exponent_contrast'); save_table(test(sl,null=1),'exponents_vs_one')
ints <- as.data.frame(confint(it)) %>% mutate(k=10^emmean,k_lower=10^lower.CL,k_upper=10^upper.CL)
save_table(ints,'intercepts'); save_table(summary(pairs(it),infer=TRUE),'intercept_contrast'); save_table(test(it,null=0),'intercepts_vs_zero')
print(sl); print(pairs(sl)); print(ints); print(pairs(it))
grid <- seq(0,log10(6),length.out=100)
pred <- as.data.frame(confint(emmeans(m,~condition*log_d,at=list(log_d=grid),lmer.df='satterthwaite'))) %>% mutate(d=10^log_d,p=10^emmean,lo=10^lower.CL,hi=10^upper.CL)
save_table(pred,'model_predictions')
pp <- ggplot(pred,aes(d,p,colour=condition,fill=condition))+geom_abline(slope=1,intercept=0,linetype=2)+geom_ribbon(aes(ymin=lo,ymax=hi),alpha=.15,colour=NA)+geom_line(linewidth=1)+geom_point(data=desc,aes(target_distance,geo,colour=condition),inherit.aes=FALSE)+scale_x_continuous(breaks=1:6)+labs(x='Simulated distance (m)',y='Perceived distance (m)',colour=NULL,fill=NULL)+base_theme
save_plot(pp,'02_power_law')
png(file.path(fig,'03_diagnostics.png'),width=1600,height=800,res=150); par(mfrow=c(1,2)); plot(fitted(m),resid(m),xlab='Fitted',ylab='Residual'); abline(h=0,lty=2); qqnorm(resid(m)); qqline(resid(m)); dev.off()
# 5. Bias: signed bias is algebraically related to main model; unsigned is exploratory.
mb <- fit(cells,'abs_log_bias'); report(mb,'unsigned_bias_model')
# 6. Within-subject variability: log SD, descriptive including zero SD.
within <- cells %>% group_by(condition,target_distance) %>% summarise(n=sum(!is.na(sd_log)),median_sd=median(sd_log,na.rm=TRUE),mean_sd=mean(sd_log,na.rm=TRUE),.groups='drop')
save_table(within,'within_subject_variability')
# Subject-level mean SD; independent groups, exploratory Welch comparison.
wsub <- cells %>% group_by(id,condition) %>% summarise(mean_sd=mean(sd_log,na.rm=TRUE),.groups='drop') %>% filter(is.finite(mean_sd))
save_table(wsub,'within_subject_by_participant'); capture.output(t.test(mean_sd~condition,data=wsub),file=file.path(out,'within_subject_welch.txt'))
save_plot(ggplot(wsub,aes(condition,mean_sd,colour=condition))+geom_boxplot(outlier.shape=NA)+geom_jitter(width=.12,alpha=.5)+labs(x=NULL,y='Mean within-subject SD (log10 m)')+base_theme,'04_within_subject')
# 7. Between-subject variability: descriptive individual slopes/intercepts.
individual <- cells %>% group_by(id,condition) %>% filter(n_distinct(log_d)>=3) %>% group_modify(~{ b<-coef(lm(log_p~log_d,data=.x)); tibble(intercept=unname(b[1]),exponent=unname(b[2])) }) %>% ungroup()
save_table(individual,'individual_parameters')
save_table(individual %>% group_by(condition) %>% summarise(n=n(),sd_exponent=sd(exponent),sd_intercept=sd(intercept),.groups='drop'),'between_subject_variability')
save_plot(ggplot(individual,aes(condition,exponent,colour=condition))+geom_boxplot(outlier.shape=NA)+geom_jitter(width=.12,alpha=.5)+labs(x=NULL,y='Individual power-law exponent')+base_theme,'05_individual_exponents')
# 8. Sensitivity: no MAD, trial MAD only, both; and trial-level LMM.
sets <- list(valid_only=make_cells(valid),trial_MAD=make_cells(trial_clean),both_MAD=cells,trial_level=clean)
sens <- imap_dfr(sets,function(d,nm){tryCatch({ z<-fit(d); a<-as.data.frame(summary(pairs(emtrends(z,~condition,var='log_d',lmer.df='satterthwaite')),infer=TRUE)); mutate(a,analysis=nm,singular=lme4::isSingular(z),n=nrow(d)) },error=function(e)tibble(analysis=nm,error=conditionMessage(e)))})
save_table(sens,'sensitivity_exponent_contrasts'); print(sens)
# 9. Optional heteroscedastic trial-level model, exploratory.
# Random intercept/slope and residual variance by condition.
tryCatch({ h0<-nlme::lme(log_p~log_d*condition,random=~log_d|id,data=clean,method='ML'); h1<-update(h0,weights=nlme::varIdent(form=~1|condition)); capture.output(anova(h0,h1),summary(h1),coef(h1$modelStruct$varStruct,unconstrained=FALSE),file=file.path(out,'heterogeneous_residual_variance.txt')) },error=function(e) writeLines(conditionMessage(e),file.path(out,'heterogeneous_model_error.txt')))
capture.output(sessionInfo(),file=file.path(out,'session_info.txt'))
message('Results: ',normalizePath(out))
