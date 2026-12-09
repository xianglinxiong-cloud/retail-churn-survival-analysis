source(file.path(code_dir,"engine.R"),local=environment(),encoding="UTF-8")
write_table <- function(x,name)fwrite(x,file.path(out,"tables",name),na="")
write_plot <- function(x,name)fwrite(x,file.path(out,"plot_data",name),na="")
stamp <- function(s){cat(format(Sys.time(),tz="UTC"),"|",s,"\n");flush.console()}
q <- function(x,p)as.numeric(quantile(x,p,type=7))
d <- copy(final)
setorder(d,customer_id,start_s)
g <- event_risk(d)
stopifnot(all(complete.cases(d[,..symbols])),all(is.finite(as.matrix(d[,..symbols]))),
          all(d$start_s<d$stop_s),all(d$start_s==round(d$start_s)&d$stop_s==round(d$stop_s)),
          all(d$time<=d$start_time & d$price_source_time<=d$time),
          all(d[event==1L,time<stop_time & price_source_time<stop_time]),
          all(d[,sum(event)<=1L & X1[1L]==2L,by=customer_id]$V1))
write_table(g,"event_risk_sets.csv")
vals <- support_quantiles(d)
med_event <- median(d[event==1L,stop_s])
forms <- c(Z1="log2",Z2="log2_RCS",X1="log2_RCS",X2="log2_RCS",X3="log2",
           X4="raw_RCS",X5="raw_RCS",X6="raw_RCS",X7="raw_RCS",X8="raw",X9="raw")
spec <- setNames(lapply(symbols,function(v){
  form <- forms[[v]]
  x <- if(startsWith(form,"log2"))log2(vals[[v]]) else vals[[v]]
  stopifnot(all(is.finite(x)))
  k <- if(endsWith(form,"RCS"))q(x,c(.1,.5,.9)) else numeric()
  stopifnot(!anyDuplicated(k))
  make_spec(form,k)
}),symbols)
vary <- c("X1","X2","X4","X6","X7")
fd <- split_at(d,med_event)
final <- fit_cox(fd,spec,vary,med_event)
version <- "m2_piecewise"
ledger <- list()
record_fit <- function(m,id,stage,rows) {
  ret <- fit_diag(m,rows)
  ledger[[id]] <<- cbind(data.table(model=id,stage=stage), ret)
  invisible(ret$usable)
}
coefficient_table <- function(m,id) {
  b <- coef(m$fit);se <- sqrt(diag(vcov(m$fit)))
  data.table(model=id, coefficient=names(b),
    variable=rep(names(m$fit$assign),lengths(m$fit$assign)), beta=unname(b), robust_se=se,
    model_se=sqrt(diag(m$fit$naive.var)), z=unname(b/se), p=2*pnorm(-abs(b/se)))
}
curve_one <- function(m,id,v,age=med_event,stage="conditional_raw_adjustment") {
  x <- vals[[v]]
  grid <- if(v %in% c("Z1","X1")) {
    ux <- sort(unique(x[x>=q(x,.01) & x<=q(x,.99)]))
    unique(c(ux,q(x,c(.25,.5,.75))))
  } else unique(c(seq(q(x,.01),q(x,.99),length.out=101),q(x,c(.25,.5,.75))))
  grid <- sort(grid)
  cbind(data.table(model=id,plot_stage=stage,variable=v,form=m$spec[[v]]$form,age_days=age/day),
        contrast(m,v,grid,q(x,.5),age))
}
ph_fit <- function(m,id) {
  z <- cox.zph(m$fit,transform="km",terms=TRUE,singledf=FALSE)
  a <- as.data.table(z$table,keep.rownames="variable")
  a[, `:=`(model=id, test="Schoenfeld whole-term score, KM time transform",
           covariance="model information (not clustered)", Holm_p=NA_real_)]
  a[variable!="GLOBAL",Holm_p:=p.adjust(p,method="holm")]
  list(z=z,table=a)
}
time_support <- rbindlist(lapply(c(FALSE,TRUE),function(late) {
  u <- if(late)g[age_s>med_event] else g[age_s<=med_event]
  a <- if(late)d[stop_s>med_event] else d[start_s<med_event]
  e <- if(late)d[event==1L & stop_s>med_event] else d[event==1L & stop_s<=med_event]
  data.table(period=if(late)"late" else "early",cut_seconds=med_event,cut_days=med_event/day,
     events=nrow(e),event_ages=nrow(u), customers_overlapping_period=uniqueN(a$customer_id),
     risk_min=min(u$at_risk),risk_median=median(u$at_risk),risk_max=max(u$at_risk),
     first_event_day=min(u$age_s)/day,last_event_day=max(u$age_s)/day)
}))
stopifnot(record_fit(final,version,"frozen_main",fd))
write_table(time_support,"period_event_support.csv")
ph_final <- ph_fit(final,version)
write_table(ph_final$table,"ph_tests.csv")
for(v in symbols)stopifnot(length(terms_index(final,v))==nbase(spec[[v]])*(1L+(v%in%vary)))
stopifnot(identical(event_risk(d),event_risk(fd)))
write_table(data.table(variable=symbols,form=unname(forms),time_varying=symbols%in%vary),"model_specification.csv")
stamp(paste("frozen M2 fitted; event cut seconds:",med_event))
residual_shape <- list()
for (v in symbols) {
  f0 <- final$spec
  k0 <- f0[[v]]$knots
  x <- if(startsWith(f0[[v]]$form,"log2")) log2(vals[[v]]) else vals[[v]]
  if(!length(k0)) {
    k <- q(x,c(.1,.5,.9))
    stopifnot(length(unique(k))==3L)
    f0[[v]]$extra <- k
  } else {
    inner <- q(x,c(.25,.75,.35,.65))
    inner <- inner[inner>k0[1] & inner<tail(k0,1) & !inner%in%k0]
    stopifnot(length(inner)>0)
    f0[[v]]$extra <- c(k0[1],inner[1],tail(k0,1))
  }
  m <- fit_cox(fd,f0,final$varying,final$cut_s)
  id <- paste0("check_",v)
  record_fit(m,id,"T02_final_joint_recheck",fd)
  ix <- terms_index(m,v)
  nb <- nbase(f0[[v]])
  ix <- ix[if(v%in%final$varying)c(nb,2L*nb) else nb]
  a <- wald(m,ix)
  lr <- 2*(tail(m$fit$loglik,1)-tail(final$fit$loglik,1))
  residual_shape[[v]] <- data.table(stage="joint_final_recheck",variable=v,form=f0[[v]]$form,
    reference_model=version,model=id,wald=unname(a["wald"]),added_df=unname(a["df"]),
    robust_p=unname(a["p"]),LR=lr,LR_p=pchisq(lr,a["df"],lower.tail=FALSE),
    delta_AIC=AIC(m$fit)-AIC(final$fit),covariance="customer cluster",
    added_basis_knots=paste(format(f0[[v]]$extra,digits=17),collapse="|"))
}
res_shape <- rbindlist(residual_shape)
res_shape[,Holm_p:=p.adjust(robust_p,"holm")]
write_table(res_shape,"residual_nonlinearity.csv")
  ix <- unlist(lapply(vary,function(v) tail(terms_index(final,v),nbase(spec[[v]]))),use.names=FALSE)
  test_time <- function(indices,label) {
    w <- wald(final,indices)
    data.table(variable=label, df=unname(w["df"]), robust_Wald=unname(w["wald"]),
               robust_p=unname(w["p"]))
  }
  time_stats <- rbindlist(c(lapply(vary,function(v) test_time(tail(terms_index(final,v),nbase(spec[[v]])),v)),
                            list(test_time(ix,"JOINT"))))
  time_stats[variable!="JOINT",Holm_p:=p.adjust(robust_p,"holm")]
write_table(time_stats,"piecewise_robust_wald.csv")
