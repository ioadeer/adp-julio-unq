# ADP complementary analysis -- independent of previous workspace
# Run from RStudio. Existing output folders are not modified.
options(contrasts=c('contr.sum','contr.poly'), width=120)
set.seed(20261206)
B <- 5000L # participant bootstrap; use 50 only for a smoke test
B_PAD <- 2000L # per covariance structure; increase to 5000 if desired
RUN_LOO <- TRUE
pkgs <- c('glmmTMB','lme4','lmerTest','emmeans','car','ggplot2','DHARMa')
missing <- pkgs[!vapply(pkgs,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing)
stopifnot(all(vapply(pkgs,requireNamespace,logical(1),quietly=TRUE)))
library(glmmTMB); library(emmeans); library(ggplot2)
input <- 'data-internet-sala-corrected.csv'; if(!file.exists(input)) input <- file.choose()
stopifnot(basename(input)=='data-internet-sala-corrected.csv')
out <- file.path(dirname(normalizePath(input)),paste0('ADP_CORRECTED_',format(Sys.time(),'%Y%m%d_%H%M%S')))
dir.create(out); for(s in c('statistics','models','figures','data')) dir.create(file.path(out,s))
writeLines('RUNNING',file.path(out,'RUN_STATUS.txt'))
S <- function(x,n) write.csv(as.data.frame(x),file.path(out,'statistics',paste0(n,'.csv')),row.names=FALSE)
M <- function(x,n) saveRDS(x,file.path(out,'models',paste0(n,'.rds')))
P <- function(p,n) ggsave(file.path(out,'figures',paste0(n,'.png')),p,width=8,height=5,dpi=300)
C <- c('Controlled environment','Unknown environment')
raw <- read.csv(input); stopifnot(all(c('subject','trial','target_distance','perc_distance','condition') %in% names(raw)))
stopifnot(all(raw$condition %in% C),all(raw$target_distance %in% 1:6),!anyNA(raw$subject),!anyNA(raw$trial))
stopifnot(nrow(raw)==3240, sum(raw$subject==87 & raw$condition==C[2] & raw$perc_distance %in% c(750,820,830,840))==0)
raw$condition <- factor(raw$condition,levels=C); raw$id <- interaction(raw$condition,raw$subject,drop=TRUE)
stopifnot(!anyDuplicated(raw[c('id','trial')]))
raw$status <- ifelse(!is.finite(raw$perc_distance),'nonfinite',ifelse(raw$perc_distance<0,'negative',ifelse(raw$perc_distance==0,'zero',ifelse(raw$perc_distance>1e6,'extreme','retained'))))
S(as.data.frame(table(raw$condition,raw$status)),'01_screening')
S(aggregate(id~condition,unique(raw[c('id','condition')]),length),'02_participants')
make_data <- function(replacement=NA_real_, arithmetic=FALSE, cap=1e6){
 d <- raw[is.finite(raw$perc_distance)&raw$perc_distance>=0&raw$perc_distance<=cap,]
 if(!arithmetic){if(is.na(replacement)) d<-d[d$perc_distance>0,] else d$perc_distance[d$perc_distance==0]<-replacement}
 d$log_d<-log10(d$target_distance); d$log_p<-log10(d$perc_distance)
 z<-split(d,interaction(d$id,d$target_distance,drop=TRUE))
 a<-do.call(rbind,lapply(z,function(t){v<-t$log_p; data.frame(id=as.character(t$id[1]),condition=as.character(t$condition[1]),target_distance=t$target_distance[1],log_d=t$log_d[1],n=length(v),log_p=if(arithmetic) log10(mean(t$perc_distance)) else mean(v),intra=if(length(v)>1 && all(is.finite(v))) var(v) else NA_real_,abs_error=if(all(is.finite(v))) mean(abs(v-t$log_d)) else NA_real_)}))
 a<-a[is.finite(a$log_p),]; a$condition<-factor(a$condition,levels=C); a$id<-factor(a$id); a$bias<-a$log_p-a$log_d; a
}
cells<-make_data(); write.csv(cells,file.path(out,'data','cells.csv'),row.names=FALSE)
# Separate covariance matrices, with zero design columns outside each group.
prep <- function(d){d$id<-factor(d$id); d$condition<-factor(d$condition,levels=C); d$C0<-as.numeric(d$condition==C[1]); d$C1<-d$C0*d$log_d; d$U0<-1-d$C0; d$U1<-d$U0*d$log_d; d$id_C<-d$id; d$id_U<-d$id; d$cell_id<-interaction(d$id,d$target_distance,drop=TRUE); d}
# Capture optimizer warnings and retain only fits with positive definite Hessian.
fit_safe <- function(expr){w<-character(); m<-tryCatch(withCallingHandlers(expr,warning=function(e){w<<-c(w,conditionMessage(e));invokeRestart('muffleWarning')}),error=function(e)e); list(model=m,warnings=paste(unique(w),collapse=' | '))}
valid <- function(m) inherits(m,'glmmTMB') && isTRUE(m$sdr$pdHess) && isTRUE(m$fit$convergence==0) && is.finite(as.numeric(logLik(m)))
fit_pad <- function(d,structure='common',meanform='power',disp='interaction',trial=FALSE){
 d<-prep(d); re<-if(structure=='common') '(1+log_d|id)' else '(0+C0+C1|id_C)+(0+U0+U1|id_U)'
 fixed<-switch(meanform,power='log_d*condition',quadratic='(log_d+I(log_d^2))*condition',categorical='factor(target_distance)*condition',additive='log_d+condition')
 f<-as.formula(paste('log_p~',fixed,'+',re,if(trial) '+(1|cell_id)' else ''))
 df<-switch(disp,interaction=~condition*log_d,combined=~condition+log_d,constant=~1,condition=~condition,distance=~log_d)
 glmmTMB(f,data=d,dispformula=df,family=gaussian(),REML=FALSE,control=glmmTMBControl(optCtrl=list(iter.max=2000,eval.max=3000)))
}
compare <- function(fits){do.call(rbind,lapply(names(fits),function(n){a<-fits[[n]]; m<-a$model; ok<-valid(m); data.frame(model=n,valid=ok,AIC=if(ok) AIC(m) else NA,BIC=if(ok) BIC(m) else NA,logLik=if(ok) as.numeric(logLik(m)) else NA,warnings=a$warnings,error=if(inherits(m,'error')) conditionMessage(m) else '')}))}
cat('PAD candidate models\n')
fits<-list(); for(r in c('common','separate')) for(d in c('constant','condition','distance','combined','interaction')) fits[[paste(r,d,sep='_')]]<-fit_safe(fit_pad(cells,r,disp=d))
ct<-compare(fits); ct$delta_AIC<-ct$AIC-min(ct$AIC,na.rm=TRUE); S(ct,'03_PAD_candidates'); M(fits,'PAD_candidates')
# Predefined decision: best dispersion by AIC within each structure; retain both
# structures for sensitivity. AIC winner is provisional, not a diagnostic verdict.
stopifnot(any(ct$valid)); best<-ct$model[which.min(ct$AIC)]; parts<-strsplit(best,'_')[[1]]; m<-fits[[best]]$model
S(ct[ct$model==best,],'04_provisional_PAD_selection')
# Refit both covariance structures with the same selected dispersion.
paired<-setNames(lapply(c('common','separate'),function(r) fit_safe(fit_pad(cells,r,disp=parts[2]))),c('common','separate'))
S(compare(paired),'05_covariance_comparison'); M(paired,'PAD_covariance_comparison')
params <- function(m){
 a<-emtrends(m,~condition,var='log_d'); k<-emmeans(m,~condition,at=list(log_d=0)); aa<-as.data.frame(confint(a)); kk<-as.data.frame(confint(k));
 data.frame(condition=aa$condition,alpha=aa[[grep('\\.trend$',names(aa),value=TRUE)[1]]],alpha_lower=aa[[grep('lower.CL|asymp.LCL',names(aa),value=TRUE)[1]]],alpha_upper=aa[[grep('upper.CL|asymp.UCL',names(aa),value=TRUE)[1]]],beta0=kk$emmean,k=10^kk$emmean,k_lower=10^kk[[grep('lower.CL|asymp.LCL',names(kk),value=TRUE)[1]]],k_upper=10^kk[[grep('upper.CL|asymp.UCL',names(kk),value=TRUE)[1]]],p_alpha=as.data.frame(contrast(a,'pairwise'))$p.value[1],p_k=as.data.frame(contrast(k,'pairwise'))$p.value[1])
}
wald <- function(m) as.data.frame(car::Anova(m,type=3,component='cond'))
# Explicit observation-weighted variance decomposition for Gaussian identity model.
r2 <- function(m,d,r){d<-prep(d); vf<-var(predict(m,newdata=d,re.form=NA,type='response')); vc<-VarCorr(m)$cond; Z<-cbind(1,d$log_d); q<-function(Z,G) rowSums((Z%*%as.matrix(G))*Z); vr<-if(r=='common') mean(q(Z,vc$id)) else mean(q(cbind(d$C0,d$C1),vc$id_C)+q(cbind(d$U0,d$U1),vc$id_U)); ve<-mean(predict(m,newdata=d,type='disp',re.form=NA)^2); data.frame(fixed=vf,random=vr,residual=ve,R2m=vf/(vf+vr+ve),R2c=(vf+vr)/(vf+vr+ve))}
# Gaussian glmmTMB type='disp' returns residual SD, not variance.
for(r in names(paired)) if(valid(paired[[r]]$model)){
 mm<-paired[[r]]$model; S(params(mm),paste0('06_parameters_',r)); S(r2(mm,cells,r),paste0('07_R2_',r)); S(cbind(effect=rownames(wald(mm)),wald(mm)),paste0('08_Wald_',r))
 a<-emtrends(mm,~condition,var='log_d'); k<-emmeans(mm,~condition,at=list(log_d=0)); S(as.data.frame(test(a,null=1,adjust='holm')),paste0('09_alpha_vs_one_',r)); S(as.data.frame(test(k,null=0,adjust='holm')),paste0('10_k_vs_one_',r))
 S(as.data.frame(confint(contrast(a,'pairwise'))),paste0('11_alpha_contrast_',r)); S(as.data.frame(confint(contrast(k,'pairwise'))),paste0('12_log_k_contrast_',r))
 # Joint Wald test of intercept=0 and slope=1 for each condition.
 joint<-do.call(rbind,lapply(seq_along(C),function(i){L<-rbind(k@linfct[i,],a@linfct[i,]); b<-fixef(mm)$cond; e<-as.vector(L%*%b)-c(0,1); V<-L%*%vcov(mm)$cond%*%t(L); W<-drop(t(e)%*%solve(V,e)); data.frame(condition=C[i],chisq=W,df=2,p=pchisq(W,2,lower.tail=FALSE))})); joint$p_holm<-p.adjust(joint$p,'holm'); S(joint,paste0('13_joint_veridical_',r))
 e<-emmeans(mm,~condition|log_d,at=list(log_d=log10(1:6))); t<-as.data.frame(summary(contrast(e,'pairwise'),infer=TRUE)); t$p_holm<-p.adjust(t$p.value,'holm'); S(t,paste0('14_distance_contrasts_',r))
 grid<-as.data.frame(confint(emmeans(mm,~condition|log_d,at=list(log_d=seq(0,log10(6),length.out=200))))); S(grid,paste0('15_curve_log_scale_',r))
 nd<-merge(unique(cells[c('id','condition')]),data.frame(log_d=c(0,1))); nd$target_distance<-10^nd$log_d; nd<-prep(nd); nd$pred<-predict(mm,newdata=nd,re.form=NULL); ind<-reshape(nd[c('id','condition','log_d','pred')],idvar=c('id','condition'),timevar='log_d',direction='wide'); ind$alpha<-ind$pred.1-ind$pred.0; ind$k<-10^ind$pred.0; S(ind,paste0('16_individual_parameters_',r))
}
# Mean structure checks: same observations, random and dispersion structure.
meanfits<-list(power=fit_safe(fit_pad(cells,parts[1],disp=parts[2])),quadratic=fit_safe(fit_pad(cells,parts[1],'quadratic',parts[2])),categorical=fit_safe(fit_pad(cells,parts[1],'categorical',parts[2])),additive=fit_safe(fit_pad(cells,parts[1],'additive',parts[2])))
S(compare(meanfits),'17_mean_structure'); M(meanfits,'PAD_mean_structure')
lrt<-function(a,b){if(!valid(a)||!valid(b))return(data.frame(chisq=NA,df=NA,p=NA)); L<-2*(as.numeric(logLik(b))-as.numeric(logLik(a))); df<-attr(logLik(b),'df')-attr(logLik(a),'df'); data.frame(chisq=L,df=df,p=if(df>0&&L>=0)pchisq(L,df,lower.tail=FALSE) else NA)}
S(rbind(cbind(test='quadratic_vs_power',lrt(meanfits$power$model,meanfits$quadratic$model)),cbind(test='categorical_vs_power',lrt(meanfits$power$model,meanfits$categorical$model)),cbind(test='interaction_vs_additive',lrt(meanfits$additive$model,meanfits$power$model))),'18_mean_LRT')
# Diagnostics, including simulated residuals; failure is logged, not hidden.
diag_model<-function(m,d,n){
 if(!valid(m))return(NULL); dd<-d; dd$fitted<-fitted(m); dd$resid<-residuals(m,type='pearson'); S(aggregate(resid~condition+target_distance,dd,function(x)c(mean=mean(x),sd=sd(x))),paste0('diag_residuals_',n));
 P(ggplot(dd,aes(fitted,resid,colour=condition))+geom_point(alpha=.5)+geom_hline(yintercept=0)+geom_smooth(se=FALSE)+theme_bw(),paste0('residual_fitted_',n)); P(ggplot(dd,aes(sample=resid))+stat_qq()+stat_qq_line()+facet_wrap(~condition)+theme_bw(),paste0('QQ_',n)); P(ggplot(dd,aes(factor(target_distance),resid,colour=condition))+geom_boxplot()+geom_hline(yintercept=0)+theme_bw(),paste0('residual_distance_',n));
 tryCatch({set.seed(123); sim<-DHARMa::simulateResiduals(m,n=500); png(file.path(out,'figures',paste0('DHARMa_',n,'.png')),1200,900); tryCatch(plot(sim),finally=dev.off()); tests<-list(uniformity=DHARMa::testUniformity(sim),dispersion=DHARMa::testDispersion(sim),outliers=DHARMa::testOutliers(sim)); S(data.frame(test=names(tests),p=sapply(tests,function(x)x$p.value)),paste0('DHARMa_',n))},error=function(e)writeLines(conditionMessage(e),file.path(out,'statistics',paste0('DHARMa_error_',n,'.txt'))))
}
for(r in names(paired)) diag_model(paired[[r]]$model,cells,paste0('PAD_',r))
for(n in c('quadratic','categorical')) diag_model(meanfits[[n]]$model,cells,paste0('PAD_',n))
# Variability: observed sample variance; squared deviations corrected for finite group size.
inter_data<-function(d){g<-interaction(d$condition,d$target_distance,drop=TRUE); n<-ave(d$log_p,g,FUN=length); mu<-ave(d$log_p,g,FUN=mean); d$inter<-ifelse(n>1,(d$log_p-mu)^2*n/(n-1),NA); d$absolute_deviation<-abs(d$log_p-ave(d$log_p,g,FUN=median)); d}
cells<-inter_data(cells)
# Intra variance is noisy with only 2--5 repeats. Tweedie allows exact zeros.
# Inter GLMM is a working model: bootstrap recomputes group centers.
varfit<-function(d,response,random,family){re<-switch(random,RI='(1|id)',RS='(1+log_d|id)',DIAG='(1+log_d||id)'); glmmTMB(as.formula(paste(response,'~log_d*condition+',re)),data=d,family=if(family=='gaussian') gaussian() else tweedie(link='log'),REML=FALSE,control=glmmTMBControl(optCtrl=list(iter.max=2000,eval.max=3000)))}
varmodels<-list()
for(y in c('intra','inter','absolute_deviation')){
 d<-cells[is.finite(cells[[y]]),]; ff<-list(); for(f in c('gaussian','tweedie')) for(r in c('RI','RS','DIAG')) ff[[paste(f,r,sep='_')]]<-fit_safe(varfit(d,y,r,f)); tab<-compare(ff); S(tab,paste0('19_variability_candidates_',y)); M(ff,paste0('variability_',y));
 # AIC comparisons only within family: Tweedie has a point mass at zero.
 for(f in c('gaussian','tweedie')){ix<-which(tab$valid & startsWith(tab$model,f)); if(!length(ix))next; nm<-tab$model[ix[which.min(tab$AIC[ix])]]; mm<-ff[[nm]]$model; varmodels[[paste(y,f,sep='_')]]<-mm; S(tab[tab$model==nm,],paste0('20_selected_',y,'_',f)); W<-wald(mm); S(cbind(effect=rownames(W),W),paste0('21_Wald_',y,'_',f));
 e<-emmeans(mm,~condition|log_d,at=list(log_d=log10(1:6))); er<-regrid(e,transform='response'); cc<-as.data.frame(summary(contrast(er,'pairwise'),infer=TRUE)); cc$p_holm<-p.adjust(cc$p.value,'holm'); S(cc,paste0('22_distance_',y,'_',f)); S(as.data.frame(confint(er)),paste0('23_predictions_',y,'_',f));
 # Equal-distance average of response-scale conditional means, not average log link.
 eg<-emmeans(er,~condition,weights='equal'); S(as.data.frame(summary(contrast(eg,'pairwise'),infer=TRUE)),paste0('24_global_',y,'_',f)); diag_model(mm,d,paste(y,f,sep='_')); S(data.frame(negative_predictions=sum(fitted(mm)<0)),paste0('25_negative_predictions_',y,'_',f))
 }
}
M(varmodels,'variability_selected')
# Direct bias: mean log ratio per cell, equal distance weights per participant.
# Absolute error: mean absolute trial log ratio per cell, then per participant.
individual<-function(d,complete=TRUE){z<-split(d,d$id); a<-do.call(rbind,lapply(z,function(t)data.frame(id=as.character(t$id[1]),condition=as.character(t$condition[1]),n_dist=nrow(t),bias=mean(t$bias),abs_error=mean(t$abs_error)))); if(complete)a<-a[a$n_dist==6,]; a$condition<-factor(a$condition,levels=C); a}
for(complete in c(TRUE,FALSE)){
 a<-individual(cells,complete); tag<-if(complete)'complete' else 'available'; S(a,paste0('26_individual_bias_',tag));
 for(y in c('bias','abs_error')){z<-lapply(C,function(g)a[a$condition==g,y]); tt<-t.test(z[[1]],z[[2]]); S(data.frame(difference=mean(z[[1]])-mean(z[[2]]),lower=tt$conf.int[1],upper=tt$conf.int[2],t=unname(tt$statistic),df=unname(tt$parameter),p=tt$p.value),paste0('27_Welch_',y,'_',tag)); ss<-do.call(rbind,lapply(1:2,function(i){t<-t.test(z[[i]]); data.frame(condition=C[i],n=length(z[[i]]),mean=mean(z[[i]]),lower=t$conf.int[1],upper=t$conf.int[2],p_zero=t$p.value)})); if(y=='bias'){ss$p_holm<-p.adjust(ss$p_zero,'holm'); ss$percent<-100*(10^ss$mean-1); ss$percent_lower<-100*(10^ss$lower-1); ss$percent_upper<-100*(10^ss$upper-1)}; S(ss,paste0('28_summary_',y,'_',tag))}
}
# Sensitivity to zeros and extreme cutoff; report BOTH covariance structures.
scenarios<-list(exclude=cells,zero_001=make_data(.001),zero_01=make_data(.01),zero_05=make_data(.05),zero_1=make_data(.1),arithmetic=make_data(arithmetic=TRUE),cap_100=make_data(cap=100),cap_1000=make_data(cap=1000))
sens<-list(); for(n in names(scenarios)) for(r in c('common','separate')){cat('Sensitivity',n,r,'\n'); f<-fit_safe(fit_pad(scenarios[[n]],r,disp=parts[2])); sens[[paste(n,r)]]<-if(valid(f$model)) cbind(scenario=n,structure=r,valid=TRUE,params(f$model)) else data.frame(scenario=n,structure=r,valid=FALSE,condition=NA,alpha=NA,alpha_lower=NA,alpha_upper=NA,beta0=NA,k=NA,k_lower=NA,k_upper=NA,p_alpha=NA,p_k=NA)}
S(do.call(rbind,sens),'29_PAD_sensitivity')
# Zero incidence is itself a descriptive outcome; no claim of random missingness.
S(aggregate(I(perc_distance==0)~condition+target_distance,raw,mean),'30_zero_rates')
# Trial-level sensitivity accounts for repeated trials within participant-distance.
tr<-raw[raw$status=='retained',]; tr$log_d<-log10(tr$target_distance); tr$log_p<-log10(tr$perc_distance)
for(r in c('common','separate')){f<-fit_safe(fit_pad(tr,r,disp=parts[2],trial=TRUE)); M(f,paste0('trial_',r)); if(valid(f$model)) S(params(f$model),paste0('31_trial_parameters_',r))}
# Stratified participant resampling. Recompute centers in every resample.
resample<-function(d){z<-split(d,d$id); ids<-lapply(C,function(g)unique(as.character(d$id[d$condition==g]))); a<-do.call(rbind,lapply(1:2,function(i){s<-sample(ids[[i]],length(ids[[i]]),replace=TRUE); do.call(rbind,lapply(seq_along(s),function(j){t<-z[[s[j]]]; t$id<-paste(i,j,sep='_');t}))})); a$id<-factor(a$id); a}
varstat<-function(d){d<-inter_data(d); g<-expand.grid(condition=C,target_distance=1:6,stringsAsFactors=FALSE); g$intra<-g$inter<-NA_real_; for(i in seq_len(nrow(g))){t<-d[d$condition==g$condition[i]&d$target_distance==g$target_distance[i],];g$intra[i]<-mean(t$intra,na.rm=TRUE);g$inter[i]<-mean(t$inter,na.rm=TRUE)}; a<-individual(d,TRUE); b<-sapply(C,function(c)mean(a$bias[a$condition==c])); c(setNames(g$intra,paste0('intra_',rep(c('C','U'),6),'_',g$target_distance)),setNames(g$inter,paste0('inter_',rep(c('C','U'),6),'_',g$target_distance)),bias_C=b[1],bias_U=b[2])}
obs<-varstat(cells); boot<-matrix(NA_real_,B,length(obs),dimnames=list(NULL,names(obs))); for(i in seq_len(B)){set.seed(100000+i); boot[i,]<-varstat(resample(cells)); if(i%%500==0){cat('Descriptive bootstrap',i,'/',B,'\n');saveRDS(boot,file.path(out,'data','bootstrap_descriptive_checkpoint.rds'))}}
ci<-function(x)quantile(x,c(.025,.975),na.rm=TRUE,names=FALSE)
S(data.frame(metric=names(obs),estimate=obs,lower=apply(boot,2,function(x)ci(x)[1]),upper=apply(boot,2,function(x)ci(x)[2])),'32_bootstrap_observed')
for(y in c('intra','inter')){cn<-paste0(y,'_C_',1:6); un<-paste0(y,'_U_',1:6); delta<-boot[,un]-boot[,cn]; est<-obs[un]-obs[cn]; se<-apply(delta,2,sd,na.rm=TRUE); stopifnot(all(se>0)); maxz<-apply(abs(sweep(sweep(delta,2,est,'-'),2,se,'/')),1,max); q<-quantile(maxz,.95,na.rm=TRUE); S(data.frame(distance=1:6,difference=est,lower=apply(delta,2,function(x)ci(x)[1]),upper=apply(delta,2,function(x)ci(x)[2]),simultaneous_lower=est-q*se,simultaneous_upper=est+q*se),paste0('33_bootstrap_difference_',y)); g<-rowMeans(delta); S(data.frame(difference=mean(est),lower=ci(g)[1],upper=ci(g)[2]),paste0('34_bootstrap_global_',y))}
# Bootstrap model parameters; same resamples for both structures; failure reported.
fastpar<-function(m){p<-params(m); c(alpha_C=p$alpha[1],alpha_U=p$alpha[2],delta_alpha=diff(rev(p$alpha)),k_C=p$k[1],k_U=p$k[2],delta_beta0=diff(rev(p$beta0)))}
for(r in c('common','separate')){ bb<-matrix(NA_real_,B_PAD,6,dimnames=list(NULL,c('alpha_C','alpha_U','delta_alpha','k_C','k_U','delta_beta0'))); fail<-rep('',B_PAD); for(i in seq_len(B_PAD)){set.seed(200000+i); f<-fit_safe(fit_pad(resample(cells),r,disp=parts[2])); if(valid(f$model)){p<-tryCatch(fastpar(f$model),error=function(e)NULL); if(!is.null(p))bb[i,]<-p else fail[i]<-'parameter extraction'}else fail[i]<-if(inherits(f$model,'error'))conditionMessage(f$model) else paste('invalid fit',f$warnings); if(i%%100==0){cat('PAD bootstrap',r,i,'/',B_PAD,'\n');saveRDS(list(values=bb,fail=fail),file.path(out,'data',paste0('PAD_bootstrap_',r,'.rds')))}}; ok<-complete.cases(bb); S(data.frame(structure=r,attempted=B_PAD,successful=sum(ok),failed=sum(!ok),failure_fraction=mean(!ok)),paste0('35_bootstrap_status_',r)); S(data.frame(iteration=seq_len(B_PAD),valid=ok,reason=fail),paste0('36_bootstrap_failures_',r)); if(sum(ok)>1)S(data.frame(parameter=colnames(bb),lower=apply(bb[ok,,drop=FALSE],2,function(x)ci(x)[1]),upper=apply(bb[ok,,drop=FALSE],2,function(x)ci(x)[2])),paste0('37_bootstrap_parameters_',r)); saveRDS(bb,file.path(out,'data',paste0('PAD_bootstrap_values_',r,'.rds')))}
if(RUN_LOO)for(r in c('common','separate')){ids<-unique(as.character(cells$id)); a<-lapply(ids,function(id){f<-fit_safe(fit_pad(cells[as.character(cells$id)!=id,],r,disp=parts[2])); if(valid(f$model))cbind(omitted=id,valid=TRUE,as.data.frame(as.list(fastpar(f$model)))) else data.frame(omitted=id,valid=FALSE,alpha_C=NA,alpha_U=NA,delta_alpha=NA,k_C=NA,k_U=NA,delta_beta0=NA)}); S(do.call(rbind,a),paste0('38_LOO_',r))}
# Figure-ready data; old RDS deliberately not overwritten.
saveRDS(list(cells=cells,provisional_model=best,parameters=lapply(paired,function(f)if(valid(f$model))params(f$model) else NULL),observed_variability=obs,bootstrap_variability=boot,bias_complete=individual(cells,TRUE),bias_available=individual(cells,FALSE)),file.path(out,'Figure_data_complementary.rds'))
writeLines(capture.output(sessionInfo()),file.path(out,'statistics','sessionInfo.txt'))
# Consolidated text report (all tables; detailed bootstrap iterations excluded).
files<-list.files(file.path(out,'statistics'),pattern='\\.csv$',full.names=TRUE); files<-files[!grepl('36_bootstrap_failures|26_individual|16_individual',files)]; con<-file(file.path(out,'COMPLETE_COMPLEMENTARY_REPORT.txt'),'wt'); for(f in files){writeLines(c('',basename(f),paste(rep('=',70),collapse='')),con); writeLines(capture.output(print(read.csv(f),row.names=FALSE)),con)};close(con)
writeLines(c('COMPUTATIONAL ANALYSIS COMPLETE',paste('Provisional AIC winner:',best),'Manual diagnostic review and model decision required.','Inter-subject GLMM is a working model; use recentered cluster bootstrap for confirmation.'),file.path(out,'RUN_STATUS.txt')); cat('\nCOMPLETE:',out,'\n')
