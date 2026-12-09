evalq({
  stopifnot(exists("km_input03",inherits=FALSE),!file.exists(out03))
  d <- km_input03
  stopifnot(!anyDuplicated(d$customer_id),!anyNA(d[,c("followup","event")]),all(d$followup>=0))
  f <- survfit(Surv(followup,event)~1,d,conf.type="log-log",timefix=FALSE)
  s <- summary(f,times=90)
  km90_03 <- data.table(n=nrow(d),events=sum(d$event),censored=sum(d$event==0),
    survival=s$surv,lower95=s$lower,upper95=s$upper,n_risk=s$n.risk,n_events=s$n.event)
  km_steps03 <- data.table(time=f$time,survival=f$surv,lower=f$lower,upper=f$upper,
    n_risk=f$n.risk,n_event=f$n.event,n_censor=f$n.censor)
  grid <- c(90,180,270,365,540,720)
  risk03 <- data.table(day=grid,n_risk=sapply(grid,function(t)sum(d$followup>=t)))

  spec <- data.frame(panel=c("A","B","C"),feature=c("sku_count","units_per_sku","unit_price"),
    chinese=c("SKU count","Units per SKU","Realized unit price"))
  spec$cut <- vapply(d[spec$feature],median,numeric(1))
  steps <- groups <- marks <- ranks <- group_risk <- list()
  for(i in seq_len(nrow(spec))){
    a <- spec[i,]
    lab <- ifelse(d[[a$feature]]<=a$cut,"Lower","Higher")
    verify <- survdiff(Surv(followup,event)~lab,data=d)
    df <- length(verify$n)-1L
    p <- pchisq(verify$chisq,df,lower.tail=FALSE)
    ranks[[i]] <- data.table(panel=a$panel,feature=a$feature,median_cut=a$cut,
      chisq=unname(verify$chisq),df=df,logrank_p=p)
    for(g in c("Lower","Higher")){
      part <- d[lab==g,]
      sf <- survfit(Surv(followup,event)~1,data=part,conf.type="log-log",timefix=FALSE)
      steps[[length(steps)+1L]] <- data.table(panel=a$panel,feature=a$feature,group=g,
        time_days=sf$time,KM=sf$surv,lower95=sf$lower,upper95=sf$upper,
        n_risk=sf$n.risk,n_event=sf$n.event,n_censor=sf$n.censor)
      groups[[length(groups)+1L]] <- data.table(panel=a$panel,feature=a$feature,variable_label=a$chinese,
        group=g,rule=paste(if(g=="Lower")"<=" else ">",format(a$cut,digits=12)),median_cut=a$cut,
        legend=if(g=="Lower")"Lower / at or below median" else "Higher / above median",
        N=nrow(part),events=sum(part$event),censored=sum(part$event==0))
      at <- summary(sf,times=c(90,180,365))
      marks[[length(marks)+1L]] <- data.table(feature=a$feature,group=g,N=nrow(part),
        events=sum(part$event),censored=sum(part$event==0),time_days=at$time,KM=at$surv,lower95=at$lower,
        upper95=at$upper,n_risk_before_time=sapply(at$time,function(t)sum(part$followup>=t)),
        n_remaining_after_time=sapply(at$time,function(t)sum(part$followup>t)),
        logrank_chisq=unname(verify$chisq),logrank_df=df,logrank_p=p)
      days <- c(90,180,365,540,730)
      group_risk[[length(group_risk)+1L]] <- data.table(panel=a$panel,feature=a$feature,group=g,
        day=days,n_risk=sapply(days,function(t)sum(part$followup>=t)))
    }
  }
  logrank03 <- rbindlist(ranks)
  groups03 <- rbindlist(groups)
  group_steps03 <- rbindlist(steps)
  marks03 <- rbindlist(marks)
  marks03[,max_group_difference_pp:=100*diff(range(KM)),by=.(feature,time_days)]
  risk_groups03 <- rbindlist(group_risk)
  stopifnot(all(groups03[,sum(N),by=panel]$V1==nrow(d)),
            sum(km_steps03$n_event)==sum(d$event),sum(km_steps03$n_censor)==sum(d$event==0),
            all(km90_03$n_risk==risk03[day==90,n_risk]))
  stats03 <- file.path(out03,"km")
  figs03 <- file.path(out03,"figures")
  stopifnot(dir.create(out03,recursive=TRUE),dir.create(stats03),dir.create(figs03))
  fwrite(km_steps03,file.path(stats03,"KM_steps.csv"))
  fwrite(risk03,file.path(stats03,"risk_table.csv"))
  fwrite(group_steps03,file.path(stats03,"group_km_steps.csv"))
  fwrite(groups03,file.path(stats03,"km_groups.csv"))
  fwrite(marks03,file.path(stats03,"group_km_annotations.csv"))
  fwrite(risk_groups03,file.path(stats03,"group_risk_table.csv"))

  source(file.path(root,"R","plots.R"),local=environment(),encoding="UTF-8")
  save_figure03("figure_2-2_baskets",draw_baskets03,12,7)
  save_figure03("figure_2-3_overall_km",draw_overall03,12,8)
  save_figure03("figure_2-4_grouped_km",draw_grouped03,16,7.5)
  print(km90_03)
  print(logrank03)
  cat("12 PASS | stage checks passed\n")
},step03)
