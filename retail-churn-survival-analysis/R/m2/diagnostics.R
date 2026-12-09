f <- final$fit
coef_tab <- coefficient_table(final,version)
coef_tab[, `:=`(lo_beta=beta-qnorm(.975)*robust_se,hi_beta=beta+qnorm(.975)*robust_se,
               coefficient_HR=exp(beta),coefficient_lo=exp(beta-qnorm(.975)*robust_se),
               coefficient_hi=exp(beta+qnorm(.975)*robust_se))]
write_table(coef_tab,"model_coefficients.csv")
vc <- vcov(f)
cv_table <- as.data.table(vc,keep.rownames="coefficient")
write_table(cv_table,"robust_covariance.csv")
coefficient_map <- rbindlist(lapply(symbols,function(v) {
  a <- final$spec[[v]]
  ix <- terms_index(final,v)
  data.table(model=version,variable=v,form=a$form,knots=paste(format(a$knots,digits=17),collapse="|"),
    has_time_interaction=v%in%final$varying,cut_seconds=if(v%in%final$varying)final$cut_s else NA_real_,
    coefficient=names(coef(f))[ix],coefficient_index=ix,
    basis_order=seq_along(ix),basis_phase=rep(c("base","late_increment"),c(nbase(a),length(ix)-nbase(a))))
}))
write_table(coefficient_map,"parameters_and_splines.csv")
term_effect <- rbindlist(lapply(symbols,function(v) {
  a <- wald(final,terms_index(final,v))
  data.table(model=version,variable=v,whole_term_Wald=a["wald"],df=a["df"],p=a["p"],
             test="cluster-robust Wald for all basis and time coefficients of variable")
}))
term_effect[,Holm_p:=p.adjust(p,"holm")]
write_table(term_effect,"full_term_effects.csv")

# Effect contrasts use empirical states, not interval row counts.
effect_increments <- c(Z1=1,Z2=1,X1=1,X2=100,X3=1,X4=.1,X5=.1,X6=.5,X7=.5,X8=1,X9=.05)
units <- c(Z1="SKU",Z2="units per SKU",X1="purchase occasion",X2="GBP per basket",
           X3="SKU per basket",X4="log2 GBP per purchase index",X5="log2 SKU per purchase index",
           X6="CV fraction",X7="CV fraction",X8="GBP per unit",X9="fraction; 0.05 = 5 percentage points")
ages_for <- function(v,m=final) {
  if(v%in%m$varying)
    c(early=m$cut_s,late=m$cut_s+1) else c(all=med_event)
}
hr_curve <- rbindlist(lapply(symbols,function(v) {
  ag <- ages_for(v)
  rbindlist(lapply(names(ag),function(k) {
    z <- curve_one(final,version,v,ag[[k]],"recommended_model")
    z[, `:=`(period=k,unit=units[[v]])]
  }))
}))
write_plot(hr_curve,"covariate_hr_curves.csv")
business <- rbindlist(lapply(symbols,function(v) {
  qq <- q(vals[[v]],c(.01,.25,.5,.75,.99))
  ag <- ages_for(v)
  rbindlist(lapply(names(ag),function(k) {
    raw_linear <- final$spec[[v]]$form=="raw" && !(v %in% final$varying)
    requested <- c(qq[2],qq[3],qq[4],qq[3]+effect_increments[[v]])
    label <- c("P25_vs_P50","P50_reference","P75_vs_P50","business_increment_from_P50")
    if(final$spec[[v]]$form=="log2" && !(v%in%final$varying)) {
      requested <- c(requested,qq[3]*2)
      label <- c(label,"doubling_constant_for_log2_linear")
    }
    result <- contrast(final,v,requested,qq[3],ag[[k]])
    result[, `:=`(model=version,variable=v,form=final$spec[[v]]$form,period=k,contrast_label=label,
        original_unit=units[[v]],original_difference=value-reference,
        median_reference=qq[3],within_P01_P99=value>=qq[1] & value<=qq[5],
        constant_per_unit=raw_linear)]
    result
  }))
}))
business <- term_effect[,.(variable,whole_term_Wald,whole_term_df=df,whole_term_p=p,whole_term_Holm=Holm_p)][business,on="variable"]
write_table(business,"covariate_contrasts.csv")
if(length(final$varying)) {
  time_curve <- rbindlist(lapply(final$varying,function(v) {
    ages <- sort(unique(c(g$age_s,final$cut_s,final$cut_s+1)))
    qq <- q(vals[[v]],c(.25,.5,.75))
    z <- contrast(final,v,rep(qq[3],length(ages)),qq[1],ages)
    z[, `:=`(model=version,variable=v,contrast_label="P75_vs_P25",
      age_s=ages,age_days=ages/day,period=ifelse(ages>final$cut_s,"late","early"),
      cut_days=final$cut_s/day)]
    time_support[,.(period,period_events=events,period_min_risk=risk_min,period_median_risk=risk_median)][z,on="period"]
  }))
} else time_curve <- data.table(model=version,status="not applicable: no time-varying coefficients selected")
write_plot(time_curve,"time_varying_hr.csv")
# Support for P1-P99 curves and the distinct event ages used for the time-axis.
support <- rbindlist(lapply(symbols,function(v) {
  qq <- q(vals[[v]],c(.01,.25,.5,.75,.99))
  period <- ifelse(d$stop_s<=med_event,"early","late")
  rbindlist(lapply(c("early","late"),function(k) {
    a <- d[[v]][d$event==1L & period==k]
    data.table(variable=v,period=k,events=length(a),event_distinct_values=uniqueN(a),
      event_below_P01=sum(a<qq[1]),event_above_P99=sum(a>qq[5]),
      event_at_or_below_P25=sum(a<=qq[2]),event_at_or_above_P75=sum(a>=qq[4]),
      q01=qq[1],q25=qq[2],q50=qq[3],q75=qq[4],q99=qq[5])
  }))
}))
write_table(support,"effect_curve_support.csv")
high_count <- q(vals[["X1"]],.75)
high_risk <- d[X1 >= high_count]
early_late_support <- copy(g)
early_late_support[, high_risk_n :=
  findInterval(age_s-1,sort(high_risk$start_s))-findInterval(age_s-1,sort(high_risk$stop_s))]
early_late_support[,period:=ifelse(age_s<=med_event,"early","late")]
high_risk_support <- early_late_support[,.(threshold_X1=high_count, event_ages=.N,
  event_ages_with_high_count_at_risk=sum(high_risk_n>0), high_count_memberships=sum(high_risk_n),
  median_high_count_at_risk=median(high_risk_n), total_memberships=sum(at_risk)),by=period]
high_risk_support[support[variable=="X1",.(period,events_at_high_count=event_at_or_above_P75)],
                  on="period",events_at_high_count:=i.events_at_high_count]
write_table(high_risk_support,"high_purchase_count_support.csv")

# Native scaled Schoenfeld coordinates, whole-term projections and descriptive
# pointwise natural spline smooths. Fit all-phase and within-phase displays.
ph_display <- function(m,ph,id) {
  z <- ph$z
  residual <- rbindlist(lapply(symbols,function(v) {
    ix <- terms_index(m,v)
    data.table(model=id,variable=v,age_s=z$time,age_days=z$time/day,KM_transform=z$x,
      scaled_residual=z$y[,v],reference=if(length(ix)==1L)coef(m$fit)[ix] else 1,
      scale=if(length(ix)==1L)"coefficient scale" else "whole-term projected scale (reference 1)",
      period=if(length(m$varying))ifelse(z$time>m$cut_s,"late","early") else "all")
  }))
  smooth <- rbindlist(lapply(symbols,function(v) {
    s <- residual[variable==v & is.finite(scaled_residual)]
    parts <- c(list(all=s),if(length(m$varying))split(s,s$period))
    rbindlist(lapply(names(parts),function(k) {
      a <- parts[[k]]
      fit <- lm(scaled_residual~splines::ns(age_days,df=4),data=a)
      grid <- seq(min(a$age_days),max(a$age_days),length.out=130)
      pred <- predict(fit,newdata=data.frame(age_days=grid),interval="confidence",level=.95)
      data.table(model=id,variable=v,smooth_scope=k,age_days=grid,estimate=pred[,1],lo=pred[,2],hi=pred[,3],
                 reference=a$reference[1L],scale=a$scale[1L],events=nrow(a),
                 CI_method="descriptive natural-spline regression pointwise 95% band")
    }))
  }))
  list(residual=residual,smooth=smooth)
}
dis1 <- ph_display(final,ph_final,version)
write_plot(dis1$residual,"schoenfeld_residuals.csv")
write_plot(dis1$smooth,"schoenfeld_smooth.csv")
age_breaks <- unique(q(d[event==1L,stop_s],c(0,.25,.5,.75,1)))
ph_bins <- copy(dis1$residual)
ph_bins[, age_band := cut(age_s,age_breaks,include.lowest=TRUE,labels=FALSE)]
ph_bands <- ph_bins[,.(events=.N,age_min_days=min(age_days),age_max_days=max(age_days),
  mean_scaled_residual=mean(scaled_residual),median_scaled_residual=median(scaled_residual),
  mean_centered_on_reference=mean(scaled_residual-reference),reference=reference[1],scale=scale[1]),
  by=.(model,variable,age_band)]
write_table(ph_bands,"schoenfeld_by_age.csv")

# Geometric GVIF from the model-based coefficient correlation matrix.
# Using the cluster sandwich for HR inference stays separate from this metric.
cr <- cov2cor(f$naive.var)
logdet <- function(x) if(nrow(x))as.numeric(determinant(x,logarithm=TRUE)$modulus) else 0
gv <- rbindlist(lapply(symbols,function(v) {
  i <- terms_index(final,v)
  a <- logdet(cr[i,i,drop=FALSE])+logdet(cr[-i,-i,drop=FALSE])-logdet(cr)
  data.table(model=version,variable=v,df=length(i),GVIF=exp(a),adjusted_GVIF=exp(a/(2*length(i))),
             method="observed-information coefficient correlation; all basis/time columns grouped")
}))
write_table(gv,"gvif.csv")
states <- unique(d,by="evaluation_id")
persons <- unique(d,by="customer_id")
corr <- rbindlist(lapply(symbols,function(u)rbindlist(lapply(symbols,function(v) {
  static_pair <- u %in% fixed && v %in% fixed
  a <- if(static_pair)persons else states
  data.table(model=version,variable_1=u,variable_2=v,n=nrow(a),
    spearman=cor(a[[u]],a[[v]],method="spearman"),
    weighting=if(static_pair)"one per customer" else "one per eligible purchase state")
}))))
write_table(corr,"spearman.csv")

# Counting-process interval martingale contributions sum to customer
# martingales; deviance transformation must occur after that collapse.
m <- residuals(f,type="martingale")
deviance_from <- function(m,e) {
  z <- m
  hit <- e>0L
  stopifnot(all(e[hit]-m[hit]>0))
  z[hit] <- m[hit]+e[hit]*log((e[hit]-m[hit])/e[hit])
  sign(m)*sqrt(pmax(0,-2*z))
}
rd <- fd[,.(customer_id,interval_id,evaluation_id,start_s,stop_s,event)]
rd[, `:=`(martingale=as.numeric(m),deviance=deviance_from(as.numeric(m),event),
  linear_predictor=as.numeric(f$linear.predictors),duration_s=stop_s-start_s,model=version)]
stopifnot(max(abs(residuals(f,type="deviance")-rd$deviance))<1e-8)
cd <- rd[,.(start_s=min(start_s),stop_s=max(stop_s),event=sum(event),intervals=.N,
            martingale=sum(martingale),mean_duration_weighted_LP=weighted.mean(linear_predictor,duration_s)),
         by=customer_id]
cd[, `:=`(deviance=deviance_from(martingale,event),model=version)]
write_plot(rbindlist(list(row=rd[,.(model,customer_id,interval_id,evaluation_id,start_s,stop_s,event,martingale)],
  customer=cd[,.(model,customer_id,start_s,stop_s,event,martingale,intervals)]),idcol="level",fill=TRUE),
  "martingale_residuals.csv")
write_plot(rbindlist(list(row=rd[,.(model,customer_id,interval_id,evaluation_id,start_s,stop_s,event,deviance)],
  customer=cd[,.(model,customer_id,start_s,stop_s,event,deviance,intervals)]),idcol="level",fill=TRUE),
  "deviance_residuals.csv")
db <- as.matrix(residuals(f,type="dfbeta",collapse=fd$customer_id))
stopifnot(nrow(db)==uniqueN(d$customer_id),ncol(db)==length(coef(f)))
colnames(db) <- names(coef(f))
influence <- as.data.table(db,keep.rownames="customer_id")
influence <- melt(influence,id.vars="customer_id",variable.name="coefficient",value.name="DFBETA",variable.factor=FALSE)
influence <- coef_tab[,.(coefficient,variable,robust_se)][influence,on="coefficient"]
influence[, `:=`(model=version,DFBETA_over_robust_SE=DFBETA/robust_se)]
write_plot(influence,"customer_dfbeta.csv")
terminal <- fd[, .SD[.N],by=customer_id,.SDcols=symbols]
cd <- terminal[cd,on="customer_id"]
group_res <- rbindlist(lapply(c(symbols,"mean_duration_weighted_LP"),function(v) {
  xx <- cd[[v]]
  breaks <- unique(q(xx,seq(0,1,.1)))
  b <- cut(xx,breaks=breaks,include.lowest=TRUE,labels=FALSE)
  a <- cd[,.(customer_id,event,martingale,deviance)]
  a[, `:=`(group=b,group_value=xx)]
  rbindlist(lapply(c("martingale","deviance"),function(res) {
    a[,.(n=.N,events=sum(event),x_min=min(group_value),x_max=max(group_value),x_mean=mean(group_value),
          mean_residual=mean(get(res)),SE=sd(get(res))/sqrt(.N)),
      by=group][, `:=`(model=version,variable=v,residual=res,
                      x_definition=if(v=="mean_duration_weighted_LP")"duration-weighted LP"
                         else if(v%in%fixed)"fixed at entry" else "last observed at endpoint, descriptive")]
  }))
}))
group_res[, `:=`(lo=mean_residual-qnorm(.975)*SE,hi=mean_residual+qnorm(.975)*SE)]
setorder(group_res,variable,residual,group)
write_plot(group_res,"group_mean_residuals.csv")
x2_cuts <- unique(q(cd$X2,seq(0,1,.1)))
write_plot(cd[,.(customer_id, X2_exact=sprintf("%.17g",X2),
  group=cut(X2,breaks=x2_cuts,include.lowest=TRUE,labels=FALSE))],"x2_residual_bins.csv")
metrics <- function(m,id) {
  ff <- m$fit
  cc <- ff$concordance
  data.table(model=id, log_partial_likelihood=tail(ff$loglik,1),AIC=AIC(ff),df=length(coef(ff)),
    C=unname(cc["concordance"]),C_SE=unname(cc["std"]),concordant=unname(cc["concordant"]),
    discordant=unname(cc["discordant"]),tied_predictor=unname(cc["tied.x"]),
    c_scope="in-sample time-dependent Harrell concordance with attainable risk rows",
    c_weighting="survival::coxph concordance; comparable pairs, event ages and current LP; prediction ties split half",
    fit_rows=ff$n,events=ff$nevent,iterations=ff$iter,usable=ledger[[id]]$usable,
    condition_scaled=ledger[[id]]$information_condition_scaled,
    max_abs_DFBETA_over_robust_SE=if(id==version)max(abs(influence$DFBETA_over_robust_SE)) else NA_real_)
}
write_table(metrics(final,version),"model_fit_metrics.csv")
write_table(rbindlist(ledger),"fit_warnings.csv")
report_hr <- business[(variable=="X1" & contrast_label=="business_increment_from_P50") |
                     (variable=="X2" & contrast_label=="P25_vs_P50")]
cv_q <- q(vals[["X6"]],c(.25,.75))
cv_hr <- rbindlist(lapply(c("early","late"),function(k){
  z <- contrast(final,"X6",cv_q[2],cv_q[1],ages_for("X6")[[k]])
  z[, `:=`(variable="X6",period=k,contrast_label="P75_vs_P25",model=version)]
}))
report_hr <- rbindlist(list(report_hr,cv_hr),fill=TRUE)
write_table(report_hr,"key_business_contrasts.csv")
saveRDS(list(model_version=version,model=final,symbol_units=units,median_event_s=med_event,
             original_interval_ids=d$interval_id,design_interval_ids=fd$interval_id,
             design_start_s=fd$start_s,design_stop_s=fd$stop_s,design_customer_id=fd$customer_id,
             design_event=fd$event),file.path(out,"M2_DEV.rds"),compress="gzip")
stamp("final coefficients, contrasts and diagnostics written")
