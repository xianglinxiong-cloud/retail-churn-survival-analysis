evalq({
  stopifnot(exists("dev02",inherits=FALSE))
  boundary02 <- rbindlist(lapply(list(
    list("gap_below_90",c(0,89),100,FALSE,100),
    list("purchase_at_90_resets",c(0,90),100,FALSE,100),
    list("gap_above_90",c(0,91),100,TRUE,90),
    list("reactivation_keeps_event",c(0,100,101),200,TRUE,90),
    list("one_short_followup",0,89,FALSE,89),
    list("one_observed_90",0,91,TRUE,90),
    list("terminal_gap_short",c(0,50),120,FALSE,120),
    list("full_crossing_at_horizon",0,90,TRUE,90),
    list("purchase_at_full_horizon",c(0,90),90,FALSE,90)
  ),function(row){
    e <- full_first02(row[[2]]*day02,row[[3]]*day02)
    data.table(scenario=row[[1]],scope="full",purchase_days=paste(row[[2]],collapse="|"),
      cutoff_day=row[[3]],expected_event=row[[4]],expected_stop_day=row[[5]],
      actual_event=e$event,actual_stop_day=e$stop/day02)
  }))
  for (v in list(list("DEV_crossing_at_exclusive_cutoff",0,90),list("OOT_event_not_in_DEV",0,89))) {
    u <- dev_endpoint(v[[2]]*day02,v[[3]]*day02)
    boundary02 <- rbind(boundary02,data.table(scenario=v[[1]],scope="DEV",purchase_days="0",
      cutoff_day=v[[3]],expected_event=FALSE,expected_stop_day=v[[3]],
      actual_event=as.logical(u[2]),actual_stop_day=unname(u[1])/day02))
  }
  boundary02[,pass:=actual_event==expected_event & actual_stop_day==expected_stop_day]
  stopifnot(all(boundary02$pass),full_first02(c(0,92)*day02,100*day02)$event)
  independent <- occasions02[,.(purchase_time=as.numeric(purchase_time),
    next_time=as.numeric(shift(purchase_time,type="lead"))),by=customer_id]
  independent[,crossing:=purchase_time+day90]
  counted <- independent[crossing<=full_end02 & (is.na(next_time)|crossing<next_time),
                         .(expected=min(crossing)),by=customer_id]
  ev <- full02[event==TRUE]
  stopifnot(nrow(counted)==nrow(ev),all(ev$stop==counted$expected[match(ev$customer_id,counted$customer_id)]))
  i1 <- full02[gap_type=="between",customer_id][1L]
  i2 <- full02[gap_type=="terminal",customer_id][1L]
  i3 <- full02[event==FALSE,customer_id][1L]
  overt <- full02[event==TRUE & stop>=dev_end,customer_id]
  i4 <- dev02[event==FALSE & customer_id%chin%overt,customer_id][1L]
  case_keys <- data.table(customer_id=c(i1,i2,i3,i4),
    scenario=c("observed_reactivation","terminal_event","right_censor","DEV_censored_OOT_event"))
  stopifnot(!anyNA(case_keys$customer_id))
  case_outcomes02 <- rbindlist(list(full02[case_keys,on="customer_id"],dev02[case_keys,on="customer_id",nomatch=NULL]),fill=TRUE)
  case_path02 <- occasions02[case_keys,on="customer_id",nomatch=NULL]
  case_path02[, after_full_event:=as.numeric(purchase_time)>full02$stop[match(customer_id,full02$customer_id)] &
                               full02$event[match(customer_id,full02$customer_id)]]
  summary02 <- rbindlist(lapply(list(full=full02,DEV=dev02),function(d){
    data.table(n=nrow(d),events=sum(d$event),censored=sum(!d$event),day90_events=sum(d$event&d$followup_days==90),
      zero_followup=sum(d$followup_days==0),followup_missing=sum(is.na(d$followup_days)),
      first_churn_missing=sum(is.na(d$first_churn_time)),min=min(d$followup_days),
      p25=quantile(d$followup_days,.25),median=median(d$followup_days),
      p75=quantile(d$followup_days,.75),max=max(d$followup_days))
  }),idcol="scope")
  field_missing02 <- rbindlist(lapply(list(full=full02,DEV=dev02),function(d)
    data.table(field=names(d),missing=vapply(d,function(v)sum(is.na(v)),integer(1)))),idcol="scope")
  save02 <- function(d,name,times=character()){
    d <- copy(d)
    for(k in times)set(d,j=k,value=format(utc02(d[[k]]),"%Y-%m-%d %H:%M:%S",tz="UTC"))
    fwrite(d,file.path(output02,name),bom=TRUE,na="")
  }
  stopifnot(!file.exists(output02))
  dir.create(output02,recursive=TRUE)
  save02(occasions02,"purchase_occasions_and_gaps.csv.gz",c("purchase_time","previous_purchase"))
  save02(threshold02,"gap_threshold_summary.csv")
  save02(threshold_counts02,"gap_threshold_counts.csv")
  event_dates <- c("origin","stop","horizon","first_churn_time")
  save02(full02,"full_cohort_endpoints.csv.gz",event_dates)
  save02(dev02,"development_endpoints.csv.gz",event_dates)
  save02(summary02,"endpoint_summary.csv")
  audit_timing02 <- data.table(metric=c("DEV_input_at_or_after_cutoff","DEV_events_at_or_after_cutoff",
    "DEV_censor_not_at_cutoff","full_event_exactly_at_data_end","full_gaps_end_in_OOT",
    "full_gaps_cross_DEV_boundary","DEV_censored_then_event_at_or_after_DEV_boundary"),
    count=c(sum(as.numeric(dev_purchases02$purchase_time)>=dev_end),dev02[event==TRUE & stop>=dev_end,.N],
      dev02[event==FALSE & stop!=dev_end,.N],full02[event==TRUE & stop==full_end02,.N],
      intervals02[as.numeric(purchase_time)>=dev_end,.N],
      intervals02[as.numeric(previous_purchase)<dev_end & as.numeric(purchase_time)>=dev_end,.N],
      sum(dev02[event==FALSE,customer_id]%in%overt)))
  stopifnot(all(audit_timing02$count[1:3]==0))
  save02(audit_timing02,"temporal_boundary_checks.csv")
  save02(field_missing02,"endpoint_missingness.csv")
  save02(boundary02,"endpoint_boundary_tests.csv")
  save02(case_outcomes02,"example_outcomes.csv",event_dates)
  save02(case_path02,"example_purchase_timelines.csv",c("purchase_time","previous_purchase"))
  print(summary02)
  cat("09 PASS | stage checks passed\n")
},step02)
