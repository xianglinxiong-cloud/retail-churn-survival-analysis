km <- function(t,e) {
  u <- sort(unique(t))
  d <- tabulate(match(t[e],u),nbins=length(u))
  n <- length(t)-findInterval(u-1,sort(t))
  list(t=u,S=c(1,cumprod(1-d/n)))
}
at <- function(k,t) k$S[findInterval(t,k$t)+1L]
estimate <- function(z,nm) {
  h <- z$horizon[1]*day
  event <- z$event==1L & z$follow_s<=h
  control <- !event & z$follow_s>=h
  kg <- km(z$follow_s,z$event==0L)
  g <- at(kg,h-1)
  ec <- at(kg,z$follow_s[event]-1)
  cannot <- !length(ec) || !any(control) || g<=0 || any(ec<=0)
  w1 <- w0 <- numeric(nrow(z))
  w1[event] <- 1/ec
  if(g>0)w0[control] <- 1/g
  rk <- 1-at(km(z$follow_s,z$event==1L),h)
  rbindlist(lapply(nm,function(x) {
    r <- z[[x]]
    if(cannot) A <- NA_real_ else {
      ix <- order(r); sr <- r[ix]; coord <- !duplicated(sr)
      idx <- cumsum(coord)
      b <- as.numeric(rowsum(w0[ix],idx,reorder=TRUE))
      a <- as.numeric(rowsum(w1[ix],idx,reorder=TRUE))
      A <- sum(a*(cumsum(b)-b/2))/(sum(a)*sum(b))
    }
    B <- if(!any(control)&&g<=0 || any(ec<=0)) NA_real_ else mean(w1*(1-r)^2+w0*r^2)
    data.table(model=x,AUC=A,Brier=B,mean_pred=mean(r),KM_observed=rk,G_h_before=g,
      max_IPCW=max(c(w1,w0)),mean_impossible_risk=mean(z[[paste0(x,"_impossible")]]))
  }))
}
measure <- function(t,e,r,h=90*day) {
  u <- sort(unique(t)); nc <- tabulate(match(t[e==0],u),nbins=length(u))
  atr <- length(t)-findInterval(u-1,sort(t))
  G <- c(1,cumprod(1-nc/atr))
  case <- e==1 & t<=h; ctrl <- !case & t>=h
  gh <- G[findInterval(h-1,u)+1L]; ge <- G[findInterval(t[case]-1,u)+1L]
  if(gh<=0 || any(ge<=0)|| !any(case) || !any(ctrl))return(c(AUC=NA,Brier=NA))
  a <- b <- numeric(length(t)); a[case] <- 1/ge; b[ctrl] <- 1/gh
  ix <- order(r); z <- cumsum(!duplicated(r[ix]))
  aa <- as.numeric(rowsum(a[ix],z));bb <- as.numeric(rowsum(b[ix],z))
  c(AUC=sum(aa*(cumsum(bb)-bb/2))/sum(aa)/sum(bb),Brier=mean(a*(1-r)^2+b*r^2))
}

metrics <- rbindlist(lapply(seq_len(nrow(tasks)),function(i){
  task <- tasks[i]
  z <- p[scenario==task$scenario & horizon==task$horizon & evaluation==TRUE]
  m <- estimate(z,if(task$scenario=="new_first")"M1" else c("M1","M2"))
  m[, `:=`(scenario=task$scenario,horizon=task$horizon,n=nrow(z),events=sum(z$outcome_status=="event"),
           censored_before_horizon=sum(z$outcome_status=="censored_before_horizon"))]
}))
write(metrics,"validation_metrics.csv")
# Only the existing new-first bootstrap CI reported in section 5.1.
new <- p[scenario=="new_first" & evaluation==TRUE]
with_seed <- function(seed, code){
  had <- exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
  if(had) old_seed <- get(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
  kind <- RNGkind()
  on.exit({
    do.call(RNGkind,as.list(kind))
    if(had)assign(".Random.seed",old_seed,envir=.GlobalEnv) else if(exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE))
      rm(list=".Random.seed",envir=.GlobalEnv)
  })
  set.seed(seed,kind="Mersenne-Twister",normal.kind="Inversion",sample.kind="Rejection")
  force(code)
}
point <- measure(new$follow_s,new$event,new$M1)
B <- 1000L
boots <- with_seed(5041,replicate(B,{
  j <- sample.int(nrow(new),replace=TRUE)
  measure(new$follow_s[j],new$event[j],new$M1[j])
}))
score_ci <- rbindlist(lapply(names(point),function(m){
  r <- boots[m,]; ok <- is.finite(r); ci <- quantile(r[ok],c(.025,.975))
  data.table(metric=m,estimate=point[[m]],lo=unname(ci[1]),hi=unname(ci[2]),bootstrap=B,valid=sum(ok),invalid=sum(!ok))
}))
near(unname(point),as.numeric(metrics[scenario=="new_first",.(AUC,Brier)]))
write(score_ci,"first_purchase_ipcw_intervals.csv")
