# The original baseline hazard jumps and conditional predictions.
s1 <- as.data.table(basehaz(fm1,centered=TRUE)); s1[,time:=round(time*day)]
s2 <- as.data.table(basehaz(old$fit,centered=TRUE))
stopifnot(all(vapply(list(s1,s2),function(x)all(diff(x$hazard)>=0),TRUE)),
          all(vapply(list(s1,s2),function(x)all(x$hazard[x$time<90*day]==0),TRUE)))
bounds <- c(M1=round(max(fm1$y[,1])*day),M2=max(d$stop_s))
write(rbindlist(list(M1=s1,M2=s2),idcol="model"),"frozen_baseline_cumulative_hazard.csv")
write(data.table(model=names(bounds),max_followup_age_s=as.numeric(bounds),
  last_jump_age_s=vapply(list(s1,s2),function(x)max(x$time[c(x$hazard[1],diff(x$hazard))>0]),0)),
  "baseline_support.csv")
H <- function(b,t) c(0,b$hazard)[findInterval(t,b$time)+1L]
delta_H <- function(b,a,z) pmax(0,H(b,z)-H(b,a))
calc <- function(z,b,lp0,lp1=NULL){
  left <- z$age_s; right <- left+z$horizon*day
  if(is.null(lp1)) return(delta_H(b,left,right)*exp(lp0))
  t <- old$cut_s
  delta_H(b,left,pmax(left,pmin(t,right)))*exp(lp0)+
    delta_H(b,pmin(right,pmax(left,t)),right)*exp(lp1)
}
risk_fun <- function(H) -expm1(-H)

first <- orig[origin>=cut,.(customer_id,origin,time,X1,Z1,Z2,P)]
first <- all_y[,.(customer_id,endpoint,event)][first,on="customer_id"]
first[, `:=`(type="new",anchor=origin,age_s=0,last_purchase_s=0,follow_s=endpoint-origin,
  price_source_time=NA_real_,M1_eligible=TRUE,M2_eligible=FALSE,LP=score(Z1,Z2,P))]
stopifnot(all(first$follow_s>=0),all(first[event==1L,follow_s]>=90*day))

tasks <- data.table(scenario=c("new_first","new_second",rep("existing",3)),
                    type=c("new","new",rep("existing",3)),horizon=c(90,90,30,60,90))
preds <- flow <- list()
cut_check <- list()
for(i in seq_len(nrow(tasks))){
  task <- tasks[i]; group <- task$type; h <- task$horizon
  first_purchase <- task$scenario=="new_first"
  z <- copy(if(first_purchase)first else land[type==group])
  z[, `:=`(scenario=task$scenario,horizon=h)]
  z[, `:=`(M1_covered=M1_eligible & age_s+h*day<=bounds["M1"],
           M2_covered=M2_eligible & age_s+h*day<=bounds["M2"])]
  z[, common:=M1_covered & M2_covered]
  z[, evaluation:=if(first_purchase)M1_covered else common]
  z[, `:=`(outcome_status=fcase(event==1L & follow_s<=h*day,"event",
    follow_s>=h*day,"observed_event_free",default="censored_before_horizon"),
    seconds_to_earliest=last_purchase_s+90*day-age_s)]
  stopifnot(all(z$seconds_to_earliest>0),all(z[event==1L,follow_s>=seconds_to_earliest]),
            all(z$time<=z$anchor),all(z$price_source_time<=z$time,na.rm=TRUE))
  z[, days_to_earliest:=seconds_to_earliest/day]
  a1 <- z$LP-sum(fm1$means*coef(fm1))
  a2 <- if(first_purchase) rep(NA_real_,nrow(z)) else lp_at(old,z,FALSE,TRUE)
  b2 <- if(first_purchase) rep(NA_real_,nrow(z)) else lp_at(old,z,TRUE,TRUE)
  z[, `:=`(M1=fifelse(M1_covered,risk_fun(calc(z,s1,a1)),NA_real_),
           M2=fifelse(M2_covered,risk_fun(calc(z,s2,a2,b2)),NA_real_))]
  # Audit only. The threshold second itself is admissible and is excluded from this subtotal.
  early <- copy(z)
  early[, horizon:=pmin(h,pmax(0,(seconds_to_earliest-1)/day))]
  z[, `:=`(M1_impossible=fifelse(M1_covered,risk_fun(calc(early,s1,a1)),NA_real_),
           M2_impossible=fifelse(M2_covered,risk_fun(calc(early,s2,a2,b2)),NA_real_))]
  stopifnot(all(z[evaluation==TRUE,is.finite(M1)]),
            all(z[evaluation==TRUE,is.finite(M2)] | first_purchase))
  flow[[i]] <- z[,.(scenario=task$scenario,horizon=h,source=cohort[type==group,.N],
    anchor_n=.N,M1_eligible=sum(M1_eligible),M2_eligible=sum(M2_eligible),
    M1_covered=sum(M1_covered),M2_covered=sum(M2_covered),
    M2_eligible_beyond_DEV_support=sum(M2_eligible & !M2_covered),
    common=sum(common),n_evaluation=sum(evaluation),
    events=sum(evaluation & outcome_status=="event"),
    controls=sum(evaluation & outcome_status=="observed_event_free"),
    early_censored=sum(evaluation & outcome_status=="censored_before_horizon"))]
  preds[[i]] <- z[,.(customer_id,type,scenario,horizon,origin,anchor,age_s,time,price_source_time,
    X1,event,endpoint,follow_s,seconds_to_earliest,days_to_earliest,outcome_status,
    M1_eligible,M2_eligible,M1_covered,M2_covered,common,evaluation,M1,M2,M1_impossible,M2_impossible)]
  # Independent jump-by-jump check: (start,end], the cut jump uses early LP.
  hz <- s2[hazard>0,.(time,hazard)]
  hz[, inc:=hazard-shift(hazard,fill=0)]
  ix <- which(z$M2_covered)
  direct <- vapply(ix,function(j){
    s <- z$age_s[j]; e <- s+h*day
    ii <- hz$time>s & hz$time<=e
    sum(hz$inc[ii]*exp(ifelse(hz$time[ii]<=old$cut_s,a2[j],b2[j])))
  },numeric(1))
  near(risk_fun(direct),z$M2[ix])
  cut_check[[i]] <- data.table(scenario=task$scenario,horizon=h,n_checked=length(ix),
    crosses_cut=sum(z$M2_covered & z$age_s<old$cut_s & z$age_s+h*day>old$cut_s),
    starts_at_cut=sum(z$M2_covered & z$age_s==old$cut_s),
    ends_at_cut=sum(z$M2_covered & z$age_s+h*day==old$cut_s),
    max_absolute_error=if(length(ix))max(abs(risk_fun(direct)-z$M2[ix])) else NA_real_)
}
p <- rbindlist(preds)
stopifnot(!anyDuplicated(p,by=c("customer_id","scenario","horizon")))
for(n in c("M1","M2")){
  r <- p[[n]][!is.na(p[[n]])]
  stopifnot(all(is.finite(r)&r>=0&r<=1),
    all(p[[paste0(n,"_impossible")]]<=p[[n]]+1e-12,na.rm=TRUE))
}
p[, `:=`(anchor_UTC=utc(anchor),snapshot_UTC=utc(time),price_source_UTC=utc(price_source_time),
  earliest_UTC=utc(anchor+seconds_to_earliest),recency_days=(anchor-time)/day,
  horizon_before_deadline=horizon*day<seconds_to_earliest,
  horizon_at_deadline=horizon*day==seconds_to_earliest)]
stopifnot(!any(p$horizon_before_deadline & p$outcome_status=="event"))
flow <- rbindlist(flow)
write(flow,"validation_sample_flow.csv")
write(p,"validation_predictions.csv")
write(rbindlist(cut_check),"time_scale_checks.csv")

# Both original model coverage and comparable evaluation cohorts, all three scenarios.
clock_summary <- rbindlist(lapply(c("model_supported","common_evaluation"),function(scope){
  rbindlist(lapply(c("M1","M2"),function(n){
    z <- p[get(paste0(n,"_covered")) & (scope=="model_supported" | evaluation)]
    z[,.(scope=scope,model=n,n=.N,wholly_impossible=sum(horizon_before_deadline),
      wholly_impossible_positive=sum(horizon_before_deadline & get(n)>0),
      deadline_equals_horizon=sum(horizon_at_deadline),
      positive_before_deadline=sum(get(paste0(n,"_impossible"))>0),
      mean_probability_before_deadline=mean(get(paste0(n,"_impossible"))),
      max_probability_before_deadline=max(get(paste0(n,"_impossible"))),
      observed_events_in_impossible_window=sum(horizon_before_deadline & outcome_status=="event")),
      by=.(scenario,horizon)]
  }))
}))
write(clock_summary,"earliest_event_support.csv")
clock_people <- rbindlist(lapply(c("model_supported","common_evaluation"),function(scope){
  rbindlist(lapply(c("M1","M2"),function(n){
    z <- p[get(paste0(n,"_covered")) & (scope=="model_supported" | evaluation)]
    z[,.(scope=scope,model=n,customers=uniqueN(customer_id),
      positive_before_deadline=uniqueN(customer_id[get(paste0(n,"_impossible"))>0]),
      entirely_impossible_positive=uniqueN(customer_id[horizon_before_deadline & get(n)>0])),by=scenario]
  }))
}))
write(clock_people,"unsupported_predictions_by_customer.csv")
clock_all <- p[,.(anchors=.N,evaluation=sum(evaluation),M1_supported=sum(M1_covered),
  M2_supported=sum(M2_covered),wholly_impossible_all=sum(horizon_before_deadline),
  wholly_impossible_without_M2_probability=sum(horizon_before_deadline & !M2_covered),
  equal_deadline_all=sum(horizon_at_deadline)),by=.(scenario,horizon)]
write(clock_all,"all_anchors_event_support.csv")
write(p[scenario=="existing" & customer_id %chin% c("16292","17730")],
      "case_short_horizon_support.csv")
write(data.table(check=c("Step02 checkout keys equal recomputed keys","M1 held coefficients and DEV LP",
    "M2 held coefficients, intervals, cut and DEV LP","DEV market-history replay",
    "snapshot no later than anchor","price state at/before snapshot and strictly earlier market",
    "no end of follow-up at/before anchor","outcomes cannot precede earliest lawful age",
    "common pairs exact same anchor and horizon","covered risks in [0,1]","zero baseline below 90 elapsed days"),
  outcome="PASS"),"validation_checks.csv")
stamp("original conditional forecast calculated, separate clock audit written",nrow(p))
