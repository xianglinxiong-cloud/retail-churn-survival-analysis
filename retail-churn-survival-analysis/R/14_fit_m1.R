run_m1 <- function(project) {
  if (is.list(project)) {
    stopifnot(identical(project$next_step(),"complete"))
    project <- project$data$root
  }
  root <- normalizePath(project,mustWork=TRUE)
  output <- file.path(root,"results","step04")
  if (file.exists(output)) stop("results/step04 already exists. Existing outputs were preserved.")
  stopifnot(requireNamespace("data.table",quietly=TRUE),
            requireNamespace("R.utils",quietly=TRUE),requireNamespace("survival",quietly=TRUE))
  m1 <- new.env(parent=environment())
  evalq({
    Surv <- survival::Surv
    dev <- data.table::fread(file.path(root,"results/step02/development_endpoints.csv.gz"),
                            colClasses=list(character="customer_id"))
    first <- data.table::fread(file.path(root,"results/step03/tables/first_purchase_features.csv"),
                              colClasses=list(character="customer_id"))
    stopifnot(!anyNA(dev$customer_id),!anyNA(first$customer_id),
              !anyDuplicated(dev$customer_id),!anyDuplicated(first$customer_id))
    ix <- match(dev$customer_id,first$customer_id)
    stopifnot(!anyNA(ix))
    d <- data.frame(customer_id=dev$customer_id,origin=dev$origin,stop=dev$stop,horizon=dev$horizon,
                    time=dev$followup_days,status=as.integer(dev$event),
                    x1=first$sku_count[ix],x2=first$units_per_sku[ix],x3=first$unit_price[ix])
    cut <- as.POSIXct("2011-01-01 00:00:00",tz="UTC")
    checks <- c(
      customer_grain=!anyDuplicated(d$customer_id),
      first_purchase_key=all(d$origin==first$origin[ix]),
      before_DEV_cutoff=all(d$origin<cut & d$horizon==cut & d$stop<=cut),
      event_and_censor=all(d$status %in% c(0L,1L)) &&
        all(d$stop[d$status==0L]==cut) && all(d$stop[d$status==1L]<cut) &&
        all(dev$threshold==90 & dev$design=="DEV_observable") &&
        all(is.na(dev$first_churn_time[d$status==0L])) &&
        all(dev$first_churn_time[d$status==1L]==d$stop[d$status==1L]),
      attained_days=all(d$time>=0 & abs(d$time-as.numeric(difftime(d$stop,d$origin,units="days")))<1e-9) &&
        all(d$time[d$status==1L]>=90),
      basket_formulas=all(d$x1==floor(d$x1)) &&
        all(abs(d$x2-first$units[ix]/d$x1)<1e-9) && all(abs(d$x3-first$basket_gbp[ix]/first$units[ix])<1e-9),
      finite_positive_features=all(is.finite(as.matrix(d[,c("x1","x2","x3")])) &
                                     as.matrix(d[,c("x1","x2","x3")])>0))
    stopifnot(all(checks))
    counts <- data.frame(customers=nrow(d),events=sum(d$status),right_censored=sum(d$status==0L),
      event_day90=sum(d$status==1L & d$time==90),risk_before_day90=sum(d$time>=90))
    input_checks <- data.frame(check=names(checks),passed=unname(checks))
    columns <- c("time","status","x1","x2","x3")
    missing <- data.frame(column=columns,missing=vapply(d[columns],function(x)sum(is.na(x)),integer(1)),
      non_finite=vapply(d[columns],function(x)sum(!is.finite(x)),integer(1)))
    d$l_x1 <- log2(d$x1); d$l_x2 <- log2(d$x2); d$l_x3 <- log2(d$x3)
    price_knots <- stats::quantile(d$l_x3,c(.1,.5,.9))
    price_ref <- stats::median(d$x3)
    rcs <- function(y,k) {
      p <- function(x) pmax(x,0)^3
      (p(y-k[1])-(k[3]-k[1])/(k[3]-k[2])*p(y-k[2])+(k[2]-k[1])/(k[3]-k[2])*p(y-k[3]))/(k[3]-k[1])^2
    }
    d$c_x3 <- rcs(d$l_x3,price_knots)
    d$P_group <- cbind(d$l_x3,d$c_x3)
    f <- survival::coxph(Surv(time,status)~l_x1+l_x2+P_group,data=d,
      ties="efron",cluster=customer_id,robust=TRUE,x=TRUE,y=TRUE,
      model=TRUE,singular.ok=FALSE,timefix=FALSE)
    b <- stats::coef(f); V <- stats::vcov(f)
    stopifnot(f$n==nrow(d),f$nevent==sum(d$status),length(b)==4L,
              qr(f$x)$rank==4L,all(is.finite(b)),all(is.finite(V)),all(is.finite(f$loglik)))
    names(b) <- c("l_x1","l_x2","l_x3","c_x3")
    dimnames(V) <- list(names(b),names(b))
    se <- sqrt(diag(V))
    coefficients <- data.frame(term=names(b),beta=unname(b),robust_SE=unname(se),
      basis_HR=exp(unname(b)),lower=exp(unname(b-1.96*se)),upper=exp(unname(b+1.96*se)),
      p=2*stats::pnorm(-abs(unname(b/se))),business_HR=seq_along(b)<=2L)
    knots <- data.frame(quantile=c(.1,.5,.9),knot_log2=as.numeric(price_knots),
      knot_GBP=2^as.numeric(price_knots),source="development only",reference_GBP=price_ref)
    fit_info <- data.frame(counts,parameters=length(b),ties=f$method,timefix=FALSE,
      loglik=tail(f$loglik,1),AIC=stats::AIC(f),rank=qr(f$x)$rank,iterations=f$iter)
    ph_km <- survival::cox.zph(f,terms=TRUE,singledf=FALSE,transform="km")
    ph_days <- survival::cox.zph(f,terms=TRUE,singledf=FALSE,transform="identity")
    ph_tests <- data.frame(term=rownames(ph_km$table),chisq=ph_km$table[,"chisq"],
      df=ph_km$table[,"df"],p=ph_km$table[,"p"],transform="km")
    ph_points <- data.frame(attained_days=ph_days$time,ph_days$y,check.names=FALSE)
    ph_smooth <- do.call(rbind,lapply(seq_len(ncol(ph_days$y)),function(i){
      a <- graphics::plot(ph_days,var=i,plot=FALSE)
      data.frame(term=colnames(ph_days$y)[i],attained_days=a$x,smooth=a$y[,1],
                 upper=a$y[,2],lower=a$y[,3])
    }))
    groups <- list(S="l_x1",D="l_x2",P=c("l_x3","c_x3"))
    overall <- lapply(names(groups),function(nm){
      cols <- groups[[nm]]; bb <- b[cols]; vv <- V[cols,cols,drop=FALSE]
      w <- drop(crossprod(bb,solve(vv,bb)))
      data.frame(variable=nm,df=length(cols),Wald_chisq=w,
        p=stats::pchisq(w,length(cols),lower.tail=FALSE),test="joint robust Wald for entire variable")
    })
    curv <- unname(b["c_x3"]^2/V["c_x3","c_x3"])
    overall[[4]] <- data.frame(variable="P nonlinearity",df=1,Wald_chisq=curv,
      p=stats::pchisq(curv,1,lower.tail=FALSE),test="added nonlinear price basis vs log2-linear")
    overall <- do.call(rbind,overall)

    corr <- stats::cor(d[,c("l_x1","l_x2","l_x3")],method="spearman")
    dimnames(corr) <- list(c("S","D","P"),c("S","D","P"))
    R <- stats::cov2cor(f$naive.var)
    gvif <- do.call(rbind,lapply(names(groups),function(nm){
      idx <- match(groups[[nm]],names(b)); other <- setdiff(seq_along(b),idx)
      x <- det(R[idx,idx,drop=FALSE])*det(R[other,other,drop=FALSE])/det(R)
      data.frame(variable=nm,df=length(idx),GVIF=x,GVIF_scaled=x^(1/(2*length(idx))),
                 covariance_source="partial-likelihood information; risk-set adjusted")
    }))
    res <- as.numeric(stats::residuals(f,type="martingale"))
    lp <- as.numeric(stats::predict(f,type="lp"))
    mart_raw <- data.frame(customer_id=d$customer_id,d[,c("status","l_x1","l_x2","l_x3")],
                           linear_predictor=lp,residual=res)
    mart <- list()
    for(axis in c("S","D","P","linear predictor")){
      x <- if(axis=="linear predictor")lp else d[[switch(axis,S="l_x1",D="l_x2",P="l_x3")]]
      bins <- pmin(10L,ceiling(rank(x,ties.method="first")*10/length(x)))
      for(k in 1:10){
        ii <- bins==k; n <- sum(ii); mean_r <- mean(res[ii]); err <- stats::sd(res[ii])/sqrt(n)
        mart[[length(mart)+1L]] <- data.frame(axis,bin=k,N=n,events=sum(d$status[ii]),
          x_median=stats::median(x[ii]),mean_martingale=mean_r,SE=err,
          lower=mean_r-1.96*err,upper=mean_r+1.96*err)
      }
    }
    mart <- do.call(rbind,mart)
    curves <- list()
    for(axis in c("S","D","P")){
      x <- d[[switch(axis,S="x1",D="x2",P="x3")]]
      grid <- seq(stats::quantile(x,.05),stats::quantile(x,.95),length.out=150)
      ref <- stats::median(x); mat <- matrix(0,length(grid),length(b),dimnames=list(NULL,names(b)))
      if(axis=="S")mat[,"l_x1"] <- log2(grid/ref)
      if(axis=="D")mat[,"l_x2"] <- log2(grid/ref)
      if(axis=="P"){
        mat[,"l_x3"] <- log2(grid/ref)
        mat[,"c_x3"] <- rcs(log2(grid),price_knots)-rcs(log2(ref),price_knots)
      }
      be <- drop(mat%*%b); err <- sqrt(rowSums((mat%*%V)*mat))
      curves[[length(curves)+1L]] <- data.frame(variable=axis,x=grid,reference=ref,
        HR=exp(be),lower=exp(be-1.96*err),upper=exp(be+1.96*err),support="P5-P95")
    }
    curves <- do.call(rbind,curves)
    Q <- as.numeric(stats::quantile(d$x3,c(.25,.5,.75)))
    contrast <- function(target,ref){
      z <- stats::setNames(rep(0,length(b)),names(b))
      z["l_x3"] <- log2(target/ref)
      z["c_x3"] <- rcs(log2(target),price_knots)-rcs(log2(ref),price_knots)
      v <- sum(z*b); err <- sqrt(drop(t(z)%*%V%*%z))
      c(HR=exp(v),lower=exp(v-1.96*err),upper=exp(v+1.96*err),p=2*stats::pnorm(-abs(v/err)))
    }
    price <- data.frame(contrast=c("P25 vs P50","P50 reference","P75 vs P50"),
      target_GBP=Q,reference_GBP=rep(Q[2],3),
      rbind(contrast(Q[1],Q[2]),c(HR=1,lower=NA,upper=NA,p=NA),contrast(Q[3],Q[2])))
    hr <- rbind(
      data.frame(variable=c("S","D"),contrast="doubling; other terms fixed",
                 coefficients[1:2,c("basis_HR","lower","upper","p")],row.names=NULL) |>
        stats::setNames(c("variable","contrast","HR","lower","upper","p")),
      data.frame(variable="P",price[,c("contrast","HR","lower","upper","p")]))
  },m1)
  work <- tempfile(".step04-",tmpdir=dirname(output))
  stopifnot(dir.create(work),dir.create(file.path(work,"tables")),dir.create(file.path(work,"figures")))
  on.exit(if(dir.exists(work))unlink(work,recursive=TRUE))
  source(file.path(root,"R","m1_plots.R"),local=m1,encoding="UTF-8")
  tables <- with(m1,list("model_input_checks"=input_checks,"model_fit_summary"=fit_info,"model_missingness"=missing,
    "m1_training_data"=d[,setdiff(names(d),"P_group")],"model_coefficients"=coefficients,"covariance"=data.frame(term=rownames(V),V),
    "price_spline_knots"=knots,"ph_tests"=ph_tests,"schoenfeld_observations"=ph_points,
    "schoenfeld_smooth_ci"=ph_smooth,"spearman"=data.frame(variable=rownames(corr),corr),
    "GVIF"=gvif,"martingale_customers"=mart_raw,"martingale_bins"=mart,"adjusted_hr_curves"=curves,
    "price_quartile_contrasts"=price,"business_contrasts"=hr,"overall_and_nonlinear_wald"=overall))
  for(name in names(tables))utils::write.csv(tables[[name]],file.path(work,"tables",paste0(name,".csv")),
                                            row.names=FALSE,na="")
  saveRDS(list(model=m1$f,price_knots=m1$price_knots,price_reference=m1$price_ref),file.path(work,"M1_DEV.rds"))
  m1$save_m1_figures(file.path(work,"figures"))
  if(file.exists(output)||!file.rename(work,output))stop("Could not publish stage outputs.")
  m1$output <- output
  print(m1$fit_info)
  print(m1$hr)
  print(m1$ph_tests)
  cat("14 PASS | stage checks passed ",output,"\n")
  invisible(m1)
}
