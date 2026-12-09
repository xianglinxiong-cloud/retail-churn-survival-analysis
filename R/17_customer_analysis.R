run_business <- function(project_root){
  root <- normalizePath(project_root,mustWork=TRUE)
  result <- file.path(root,"results","step07")
  if(file.exists(result))stop("results/step07 already exists. Existing outputs were preserved.")
  stopifnot(all(vapply(c("data.table","survival","digest"),requireNamespace,logical(1),quietly=TRUE)))
  out <- tempfile(".step07-",tmpdir=dirname(result))
  stopifnot(dir.create(out),dir.create(file.path(out,"tables")),dir.create(file.path(out,"figures")))
  on.exit(if(dir.exists(out))unlink(out,recursive=TRUE))
  b <- new.env(parent=environment())
  for(f in c("data.table","fread","fwrite","copy","setorder","rbindlist","uniqueN","melt","dcast","fcase","%chin%"))
    b[[f]] <- getExportedValue("data.table",f)
  source(file.path(root,"R","m2","engine.R"),local=b,encoding="UTF-8")
  evalq({
    files <- c(features="step06/tables/validation_anchor_covariates.csv",pred="step06/tables/validation_predictions.csv",
      flow="step06/tables/validation_sample_flow.csv",first="step03/tables/first_purchase_features.csv",
      hr="step05/tables/covariate_contrasts.csv",ph="step05/tables/ph_tests.csv",
      core="step05/tables/key_business_contrasts.csv",curve="step05/plot_data/covariate_hr_curves.csv",fit="step05/M2_DEV.rds")
    paths <- stats::setNames(file.path(root,"results",files),names(files))
    if(!all(file.exists(paths)))stop("Missing prerequisite files: ",paste(files[!file.exists(paths)],collapse="、"))
    read <- function(k){
      p <- paths[[k]]; cols <- names(fread(p,nrows=0L))
      if("customer_id"%in%cols)fread(p,colClasses=list(character="customer_id")) else fread(p)
    }
    save <- function(x,n) fwrite(x,file.path(out,"tables",paste0(n,".csv")),na="")
    day <- 86400
    groups <- paste0("G",1:4)
    vars <- c("X1","X2","X3","X6","X9")
    model <- readRDS(paths[["fit"]])$model
    tau <- model$cut_s
    z <- read("features")[type=="existing" & M2_eligible==TRUE]
    pp <- read("pred")[scenario=="existing"]
    flow <- read("flow")[scenario=="existing" & horizon==30]
    stopifnot(!anyDuplicated(z,by=c("customer_id","anchor")),uniqueN(z$anchor)==1L,
      !anyDuplicated(pp,by=c("customer_id","anchor","horizon")),all(z$time<=z$anchor),
      all(z$price_source_time<=z$time),all(z$age_s==z$anchor-z$origin))
    obs <- pp[horizon==90,.(customer_id,anchor,follow_s,event,endpoint)]
    z <- obs[z,on=.(customer_id,anchor)]
    stopifnot(!anyNA(z$event),all(z$follow_s>90*day|z$event==TRUE))
    # Same calculations and equality policy as the Chapter 5 addendum.
    z[, `:=`(purchase_age_days=age_s/day,recency_days=(anchor-time)/day,
              monthly_GBP=X1*X2/(age_s/day)*30)]
    m_amount <- median(z$monthly_GBP); m_cv <- median(z$X6)
    z[,Group:=fcase(monthly_GBP>=m_amount & X6<m_cv,"G1",monthly_GBP>=m_amount & X6>=m_cv,"G2",
      monthly_GBP<m_amount & X6<m_cv,"G3",default="G4")]
    save(data.table(variable=c("monthly_GBP","X6"),median=c(m_amount,m_cv),n=nrow(z),ties_to="high"),"segment_cutoffs")
    save(z,"customer_segments")
    gp <- z[,.(n=.N,share=.N/nrow(z),mean_monthly_GBP=mean(monthly_GBP)),by=Group][order(Group)]
    save(gp,"segment_summary")
    actual <- rbindlist(lapply(seq_len(3),function(i){
      lo <- (i-1L)*30; hi <- i*30
      z[,.(initial_N=.N,events=sum(event==TRUE & follow_s>lo*day & follow_s<=hi*day),
        cumulative_events=sum(event==TRUE & follow_s<=hi*day)),by=Group][,
          `:=`(start_day=lo,end_day=hi,stage_rate=events/initial_N)]
    }))
    save(actual,"segment_incremental_churn")
    scenario <- copy(z)
    scenario[,contribution:=ifelse(Group%chin%c("G1","G2"),"High","Low")]
    sales <- scenario[,{
      lost <- event==TRUE & follow_s>30*day & follow_s<=60*day
      alive30 <- sum(!(event==TRUE & follow_s<=30*day))
      level <- mean(monthly_GBP[lost])
      .(alive30,events=sum(lost),stage_rate=sum(lost)/alive30,mean_monthly_GBP_of_losses=level,
        assumed_reduction_pp=5,gain_per_customer_GBP=.05*level)
    },by=contribution][order(contribution)]
    save(sales,"revenue_scenario")
    ids <- c("16292","17730")
    c0 <- read("first")[customer_id%chin%ids,.(customer_id,sku_count,units_per_sku,unit_price)]
    cases <- c0[z[customer_id%chin%ids],on="customer_id"]
    case_risk <- pp[customer_id%chin%ids,.(customer_id,anchor,horizon,M1,M2,follow_s,event,outcome_status,
                                         recency_days,days_to_earliest)]
    stopifnot(nrow(cases)==2L,nrow(case_risk)==6L,all(is.finite(case_risk$M1)&is.finite(case_risk$M2)))
    save(cases,"case_features_and_outcomes")
    save(case_risk,"case_predictions_and_outcomes")
    hr <- read("hr"); core <- read("core"); curve <- read("curve"); ph <- read("ph")
    save(hr[variable%chin%c("X3","X9")],"sku_and_price_contrasts")
    save(curve[variable%chin%vars],"m2_hr_curves")
    save(core,"m2_key_contrasts")
    save(ph,"m2_ph_tests")

    # Match the original common evaluation cohort without recomputing either forecast.
    eval <- pp[horizon==30 & evaluation==TRUE]
    joined <- eval[z[,.(customer_id,anchor,Group,X2,X3,X6,X9,monthly_GBP,original_follow=follow_s,
                        original_event=event)],on=.(customer_id,anchor)]
    q <- joined[evaluation==TRUE]
    q[,actual_event:=outcome_status=="event"]
    stopifnot(nrow(q)==nrow(eval),nrow(q)==flow$n_evaluation,sum(q$actual_event)==flow$events,
      sum(q$outcome_status=="observed_event_free")==flow$controls,
      !anyDuplicated(q,by=c("customer_id","anchor")),!anyNA(q$Group),
      all(q$anchor==z$anchor[1L]),all(q$follow_s==q$original_follow & q$event==q$original_event),
      all(q$M1_covered&q$M2_covered&q$common),all(is.finite(q$M1)&is.finite(q$M2)))
    linked <- joined[,.(N_944=.N,N_711=sum(evaluation%in%TRUE),events_711=sum(evaluation%in%TRUE & outcome_status=="event"),
                       remaining_944=sum(!evaluation%in%TRUE)),by=Group][order(Group)]
    save(linked,"segment_evaluation_overlap")
    ranked <- function(a,model_name){
      score <- a[[model_name]]
      a[order(-score,a$customer_id,method="radix")]
    }
    q <- rbindlist(lapply(groups,function(g){
      a <- ranked(q[Group==g],"M2")
      k <- floor(.2*nrow(a))
      a[, `:=`(rank_M2=seq_len(.N),resource_n=k,
        tier=ifelse(seq_len(.N)<=k,"High",ifelse(seq_len(.N)>.N-k,"Low","Middle")))]
    }))
    stopifnot(nrow(q)==nrow(eval))
    q[, anchor_phase:=ifelse(age_s<=tau,"early","late")]
    tiers <- q[,.(n=.N,mean_M2=mean(M2),events=sum(actual_event),actual_rate=mean(actual_event)),by=.(Group,tier)]
    save(q,"customer_risk_tiers")
    save(tiers,"risk_tier_outcomes")
    picks <- list(); lifts <- rbindlist(lapply(groups,function(g){
      a <- q[Group==g]
      k <- unique(a$resource_n); n <- nrow(a); e <- sum(a$actual_event)
      stopifnot(k>0,e>0)
      m <- rbindlist(lapply(c("M1","M2"),function(name){
        s <- head(ranked(a,name),k)
        picks[[paste(g,name)]] <<- s[,.(Group,customer_id,anchor,model=name,actual_event,risk=get(name))]
        data.table(model=name,events_selected=sum(s$actual_event))
      }))
      m <- rbind(data.table(model="Random",events_selected=k*e/n),m)
      m[, `:=`(Group=g,n=n,selected=k,group_events=e,group_rate=e/n,
        selected_rate=events_selected/k,capture_rate=events_selected/e,Lift=(events_selected/k)/(e/n))]
    }))
    save(rbindlist(picks),"top20_selected_customers")
    save(lifts,"segment_lift_and_capture")

    profile <- rbindlist(lapply(vars,function(v)
      q[tier%chin%c("High","Low"),.(n=.N,events=sum(actual_event),rate=mean(actual_event),
         Q1=unname(quantile(get(v),.25)),median=as.numeric(median(get(v))),Q3=unname(quantile(get(v),.75))),
        by=.(Group,tier)][,variable:=v]))
    save(profile,"high_low_profiles")
    age_support <- q[tier%chin%c("High","Low"),.(n=.N,events=sum(actual_event),
      crosses_cut=sum(age_s<tau & age_s+30*day>tau)),by=.(Group,tier,anchor_phase)]
    save(age_support,"profile_period_support")
    # Compare observed medians within an attained-age phase using the saved
    # design/covariance, with other terms held equal. No new fit or p-values.
    hr_link <- rbindlist(lapply(groups,function(g)rbindlist(lapply(vars,function(v)
      rbindlist(lapply(c("early","late"),function(k){
        a <- q[Group==g & anchor_phase==k & tier%chin%c("High","Low")]
        h <- a[tier=="High"][[v]]; l <- a[tier=="Low"][[v]]
        n_h <- length(h); n_l <- length(l); hi <- if(n_h)median(h) else NA_real_; lo <- if(n_l)median(l) else NA_real_
        x <- data.table(Group=g,variable=v,phase=k,n_high=n_h,n_low=n_l,high_median=hi,low_median=lo,
          high_event_rate=if(n_h)mean(a[tier=="High",actual_event]) else NA_real_,
          low_event_rate=if(n_l)mean(a[tier=="Low",actual_event]) else NA_real_)
        support <- curve[variable==v & (period==k|period=="all"),range(value)]
        if(!n_h||!n_l||min(hi,lo)<support[1]||max(hi,lo)>support[2]){
          x[,status:=if(n_h&&n_l)"outside_DEV_curve_range" else "empty_phase_tier"]
          return(x)
        }
        dd <- contrast(model,v,hi,lo,tau+as.integer(k=="late"))
        x[, `:=`(HR=dd$HR,lower=dd$lo,upper=dd$hi,
          point_direction=if(dd$HR>1)"aligned" else if(dd$HR<1)"opposite" else "equal",
          status=if(dd$lo<=1&&dd$hi>=1)"interval_includes_1" else "interval_excludes_1")]
      }),fill=TRUE)),fill=TRUE)),fill=TRUE)
    save(hr_link,"profile_local_hr")
  },b)
  source(file.path(root,"R","business_plots.R"),local=b,encoding="UTF-8")
  b$save_figures(file.path(out,"figures"))
  if(file.exists(result)||!file.rename(out,result))stop("Could not publish stage outputs.")
  b$output <- result
  print(b$linked); print(b$lifts[,.(Group,model,selected,events_selected,Lift)])
  cat("17 PASS | business analysis saved to ",result,"\n",sep="")
  invisible(b)
}
