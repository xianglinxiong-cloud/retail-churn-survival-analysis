# Chapter 4 figures from the regenerated model and real customer records.
labels <- c(Z1="First-basket SKU count",Z2="First-basket units per SKU",X1="Purchase count",
  X2="Historical mean basket value (GBP)",X3="Historical mean SKU count",X4="Basket value trend",
  X5="SKU count trend",X6="Basket value CV",X7="SKU count CV",X8="Reference price (GBP/unit)",X9="Price premium")
col_main <- "#315B7D"
col_alt <- "#A46E55"
col_ci <- "#819DB6"
early_col <- "#426D91"
late_col <- "#AA6447"

clock_ids <- c("12977","12370","12480","18154")
event_cases <- d[customer_id %chin% clock_ids[1:2] & event==1L,.(customer_id,age_s=stop_s)]
setorder(event_cases,age_s)
stopifnot(nrow(event_cases)==2L)
event_cases <- g[event_cases,on="age_s"]
anchors <- rbindlist(lapply(event_cases$age_s,function(age){
  z <- d[customer_id %chin% clock_ids & start_s<age & stop_s>=age]
  z[,.(customer_id,age_s=age,evaluation_id,X1,state_age_s=as.numeric(difftime(time,origin,units="secs")))]
}))
# Explicitly keep absent customers at each event age.
anchors <- anchors[CJ(age_s=event_cases$age_s,customer_id=clock_ids),on=.(age_s,customer_id)]
anchors[, in_risk_set:=!is.na(X1)]
write_plot(event_cases,"figure_4_1_event_anchors.csv")
write_plot(anchors,"figure_4_1_customer_states.csv")
clock_buys <- buy[customer_id %chin% clock_ids & before_endpoint==TRUE,.(customer_id,attained_days,X1)]
clock_intervals <- d[customer_id %chin% clock_ids,.(customer_id,start_s,stop_s,event,evaluation_id,X1)]
write_plot(clock_buys,"figure_4_1_purchases.csv")
write_plot(clock_intervals,"figure_4_1_intervals.csv")

# Same price example IDs and checkout dates shown in the chapter.
price_examples <- data.table(customer_id=c("18149","16692"),
                             purchase_date=as.Date(c("2010-10-31","2010-10-27")))
price_points <- copy(buy)[,purchase_date:=as.Date(time,tz="UTC")][price_examples,
  on=.(customer_id,purchase_date),nomatch=NULL]
stopifnot(nrow(price_points)==2L,all(price_points$matched_units>0))
price_example_skus <- price$sku[evaluation_id %in% price_points$evaluation_id]
price_parts <- price_points[,.(customer_id,purchase_date,time,evaluation_id,actual=comparable_actual_mean,
  reference=X8,premium=X9,unit_coverage,matched_units)]
stopifnot(all(abs(price_parts$actual-price_parts$reference*(1+price_parts$premium))<1e-10))
write_plot(price_parts,"figure_4_3_price_components.csv")
write_plot(price_example_skus,"figure_4_3_matching_SKUs.csv")

# Real first four purchases, matching the final chapter case IDs.
cv_cases <- buy[customer_id %chin% c("13117","15885") & before_endpoint==TRUE & attained_days<=90 & X1<=4,
                .(customer_id,X1,attained_days,basket_amount,X6)]
stopifnot(nrow(cv_cases)==8L)
write_plot(cv_cases,"figure_4_6_two_CV_cases.csv")

# Documented chapter smoothing settings: 14-day Gaussian and boundary correction.
# Reconstruct the chart with explicit representative DEV states. Preserve the
# coefficient jump by smoothing within each segment; the at-cut event is early.
bh <- as.data.table(basehaz(f,centered=TRUE))
bh[, jump := hazard-shift(hazard,fill=0)]
write_plot(bh,"m2_baseline_cumulative_hazard.csv")
st0 <- min(g$age_s)/day
tau <- med_event/day
st1 <- max(d$stop_s)/day
ha <- rbindlist(lapply(c("early","late"),function(k){
  early <- k=="early"
  a <- if(early)st0 else tau
  b <- if(early)tau else st1
  grid <- seq(a,b,length.out=170)
  events <- if(early)bh[jump>0 & time<=med_event] else bh[jump>0 & time>med_event]
  z <- outer(grid,events$time/day,"-")/14
  den <- pnorm((b-grid)/14)-pnorm((a-grid)/14)
  h0 <- drop(matrix(dnorm(z),nrow=length(grid))%*%events$jump)/14/den
  rbindlist(lapply(c("X2","X6","X7"),function(v){
    rbindlist(lapply(c(.25,.5,.75),function(prob){
      profile <- lapply(vals,median)
      profile[[v]] <- q(vals[[v]],prob)
      xin <- unlist(lapply(symbols,function(s){
        bx <- basis(profile[[s]],spec[[s]])
        if(s%in%vary)c(bx,bx*(!early)) else c(bx)
      }),use.names=FALSE)
      mult <- exp(sum((xin-f$means)*coef(f)))
      data.table(variable=v,quantile=prob,value=profile[[v]],period=k,age_days=grid,
                 hazard_per_day=h0*mult,baseline_hazard_per_day=h0,relative_to_center=mult)
    }))
  }))
}))
write_plot(ha,"figure_4_5_fixed_profiles_smoothed_hazard.csv")

draw_risk_sets <- function(){
  old <- par(mar=c(5,5,5,1))
  on.exit(par(old))
  plot(c(0,180),c(.5,4.7),type="n",yaxt="n",xlab="Days since first observed purchase",ylab="")
  axis(2,at=4:1,labels=clock_ids,las=1)
  abline(v=event_cases$age_s/day,col="#B4BEC8",lty=2)
  for(j in seq_along(clock_ids)){
    id <- clock_ids[j]; y <- 5-j
    z <- clock_intervals[customer_id==id]
    segments(0,y,min(z$start_s)/day,y,lwd=2,col="#C7D0D8")
    segments(min(z$start_s)/day,y,max(z$stop_s)/day,y,lwd=4,col=col_main)
    points(clock_buys[customer_id==id,attained_days],rep(y,nrow(clock_buys[customer_id==id])),pch=16,col=col_main)
    for(k in seq_len(nrow(event_cases))){
      a <- anchors[customer_id==id & age_s==event_cases$age_s[k]]
      text(a$age_s/day,y+.22,if(a$in_risk_set)paste0("n=",a$X1) else "out",cex=.78,col=col_main)
    }
    if(any(z$event==1L)) points(z[event==1L,stop_s]/day,y,pch=4,col=col_alt,lwd=2)
    else points(max(z$stop_s)/day,y,pch=1,col=col_main)
  }
  title("Risk-set membership at two observed event ages",line=2.8)
  mtext(paste(sprintf("Day %.2f: %s at risk",event_cases$age_s/day,
                      format(event_cases$at_risk,big.mark=",")),collapse="  |  "),side=3,line=1)
  legend("bottomright",c("Purchase","First event","Right censored"),pch=c(16,4,1),
         col=c(col_main,col_alt,col_main),bty="n",cex=.78)
}

draw_windows <- function(){
  old <- par(mar=c(4,3,4,1))
  on.exit(par(old))
  # Concept diagram only. Real anchor windows are also available in the case tables.
  plot(c(0,125),c(0,3),type="n",axes=FALSE,xlab="Attained time (illustrative)",ylab="")
  arrows(0,.3,123,.3,length=.09,col=col_main)
  abline(v=c(95,115),lty=3,col="#9BAEC0")
  segments(0,2.2,95,2.2,lwd=8,col=col_main)
  segments(65,1.15,95,1.15,lwd=8,col=col_alt)
  text(43,2.58,"Expanding history (X1-X7)",col=col_main)
  text(79,1.53,"30-day price window (X8-X9)",col=col_alt)
  text(95,.65,"Latest purchase",cex=.82)
  text(116,2.6,"Event",cex=.82)
  text(76,.78,"Own at t included; market at t excluded",cex=.73)
  title("Feature windows at a risk-set comparison")
}

draw_price_parts <- function(){
  old <- par(mar=c(4.5,5,4,1))
  on.exit(par(old))
  x <- barplot(rbind(price_parts$reference,price_parts$actual-price_parts$reference),
              names.arg=paste(price_parts$customer_id,format(price_parts$purchase_date),sep="\n"),
              col=c(col_main,col_alt),border=NA,ylim=c(0,max(price_parts$actual)*1.28),
              ylab="GBP per matched unit",main="Similar prices, different reference and premium")
  text(x,price_parts$actual,labels=sprintf("GBP %.3f  |  premium %.2f%%",price_parts$actual,price_parts$premium*100),
       pos=3,cex=.85)
  legend("topright",c("Reference level","Premium above reference"),fill=c(col_main,col_alt),bty="n",cex=.8)
}

draw_hr <- function(varying=FALSE){
  old <- par(mfrow=c(2,3),mar=c(4.4,4.4,2.8,.8))
  on.exit(par(old))
  for(v in if(varying)vary else setdiff(symbols,vary)){
    z <- hr_curve[variable==v]
    # A log axis preserves the plotted interval when extreme HRs span orders of magnitude.
    ylog <- max(z$hi)/min(z$lo)>50
    plot(range(z$value),range(c(z$lo,z$hi,1)),type="n",log=if(ylog)"y" else "",
         xlab=labels[v],ylab="Adjusted HR (95% CI)",main=v)
    abline(h=1,v=z$reference[1L],col="#A7B4C0",lty=2)
    for(k in unique(z$period)){
      a <- z[period==k]; cl <- if(k=="late")late_col else early_col
      lines(a$value,a$HR,col=cl,lwd=2)
      lines(a$value,a$lo,col=cl,lty=3);lines(a$value,a$hi,col=cl,lty=3)
    }
    if(varying)legend("topright",c("Early","Late"),col=c(early_col,late_col),lwd=2,bty="n",cex=.7)
  }
}

draw_hazard <- function(){
  old <- par(mfrow=c(1,3),mar=c(4.4,4.5,2.5,1))
  on.exit(par(old))
  cols <- c("#849BAD",col_main,col_alt)
  for(v in c("X2","X6","X7")){
    z <- ha[variable==v]
    yl <- c(0,max(z$hazard_per_day)*1.04)
    plot(range(z$age_days),yl,type="n",xlab="Days since first observed purchase",
         ylab="Smoothed hazard per day",main=labels[v])
    if(st1>350)rect(350,yl[1],st1,yl[2],border=NA,col="#ECF0F3")
    for(j in seq_along(cols)){
      pr <- c(.25,.5,.75)[j]
      for(k in c("early","late")){
        a <- z[quantile==pr & period==k]
        lines(a$age_days,a$hazard_per_day,col=cols[j],lwd=2)
      }
    }
    abline(v=tau,col="#9EACB9",lty=2)
    legend("topright",sprintf("P%s: %.3g",c(25,50,75),z[period=="early",unique(value)]),
           col=cols,lwd=2,bty="n",cex=.78)
  }
}

draw_cv_cases <- function(){
  old <- par(mfrow=c(1,2),mar=c(4.5,4.5,4,1))
  on.exit(par(old))
  for(id in unique(cv_cases$customer_id)){
    a <- cv_cases[customer_id==id]
    plot(a$attained_days,a$basket_amount,type="n",xlim=c(0,90),ylim=c(0,max(cv_cases$basket_amount)*1.08),
         xlab="Days since first observed purchase",ylab="Basket value (GBP)",main=paste("Customer",id))
    segments(a$attained_days,0,a$attained_days,a$basket_amount,col=col_main,lwd=3)
    points(a$attained_days,a$basket_amount,pch=19,col=col_main)
    abline(h=mean(a$basket_amount),col=col_alt,lty=2)
    mtext(sprintf("First four purchases | Mean GBP %.2f | CV %.3f",mean(a$basket_amount),a$X6[4]),
          side=3,line=.35,cex=.82)
  }
}

draw_schoenfeld <- function(){
  old <- par(mfrow=c(3,4),mar=c(3.8,3.8,2.4,.8))
  on.exit(par(old))
  for(v in symbols){
    z <- dis1$residual[variable==v]; a <- dis1$smooth[variable==v & smooth_scope!="all"]
    plot(z$age_days,z$scaled_residual,pch=16,cex=.32,col="#9DAFBE",xlab="Days",
         ylab="Scaled residual",main=sprintf("%s | PH p=%.3g",v,ph_final$table[variable==v,p]))
    abline(h=z$reference[1L],v=tau,col="#9EACB9",lty=2)
    for(k in unique(a$smooth_scope)){
      b <- a[smooth_scope==k]; cl <- if(k=="late")late_col else early_col
      lines(b$age_days,b$estimate,col=cl,lwd=2)
      lines(b$age_days,b$lo,col=cl,lty=3);lines(b$age_days,b$hi,col=cl,lty=3)
    }
  }
}

draw_residuals <- function(){
  old <- par(mfrow=c(1,2),mar=c(4.6,4.8,3,1))
  on.exit(par(old))
  for(kind in c("martingale","deviance")){
    a <- group_res[variable=="mean_duration_weighted_LP" & residual==kind]
    plot(a$x_mean,a$mean_residual,pch=19,col=col_main,ylab="Customer mean residual (95% CI)",
         xlab="Duration-weighted linear predictor",main=tools::toTitleCase(kind),ylim=range(0,a$lo,a$hi))
    segments(a$x_mean,a$lo,a$x_mean,a$hi,col=col_ci,lwd=2)
    points(a$x_mean,a$mean_residual,pch=19,col=col_main)
    abline(h=0,lty=2,col="#9EACB9")
  }
}

draw_correlations <- function(){
  old <- par(mar=c(4,4,3,1))
  on.exit(par(old))
  a <- matrix(corr$spearman,nrow=length(symbols),byrow=TRUE)
  n <- length(symbols); ix <- seq_len(n)
  image(ix,ix,t(a[n:1,]),zlim=c(-1,1),axes=FALSE,xlab="",ylab="",main="Spearman correlation",
        col=grDevices::colorRampPalette(c("#8E685C","#FAFAFA",col_main))(101))
  axis(1,at=ix,labels=symbols,tick=FALSE);axis(2,at=ix,labels=rev(symbols),tick=FALSE,las=1)
  for(j in ix)for(k in ix)text(j,n+1-k,sprintf("%.2f",a[k,j]),cex=.69,col=if(abs(a[k,j])>.7)"white" else "black")
  box(col="#A7B4C0")
}
save_m2_figures <- function(path){
  fns <- list(
    figure_4_1_risk_sets=list(draw_risk_sets,11,5),figure_4_2_windows=list(draw_windows,10,4.5),
    figure_4_3_prices=list(draw_price_parts,8,5.5),figure_4_4_HR=list(draw_hr,14,8),
    figure_4_5_hazard=list(draw_hazard,14,5),figure_4_6_CV=list(draw_cv_cases,11,5),
    M2_time_varying_HR=list(function()draw_hr(TRUE),14,8),M2_Schoenfeld=list(draw_schoenfeld,15,10),
    M2_residuals=list(draw_residuals,11,5),M2_Spearman=list(draw_correlations,8,8))
  dev <- if(capabilities("aqua"))"quartz" else if(capabilities("cairo"))"cairo" else NA_character_
  if(is.na(dev))stop("PNG requires Quartz or Cairo.")
  for(nm in names(fns)){
    a <- fns[[nm]]
    grDevices::png(file.path(path,paste0(nm,".png")),width=a[[2]],height=a[[3]],units="in",res=200,
                   type=dev,bg="white")
    tryCatch(a[[1]](),finally=grDevices::dev.off())
    grDevices::pdf(file.path(path,paste0(nm,".pdf")),width=a[[2]],height=a[[3]],useDingbats=FALSE)
    tryCatch(a[[1]](),finally=grDevices::dev.off())
  }
}
