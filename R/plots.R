for (fun in c("abline","axis","barplot","box","layout","legend","lines","mtext","par","plot","polygon","segments","text","title"))
  assign(fun,getExportedValue("graphics",fun),envir=environment())
cols03 <- c(Lower="#8599AC",Higher="#325D85")
ink03 <- "#283D50"

save_figure03 <- function(stem,draw,width,height) {
  path <- file.path(figs03,paste0(stem,".png"))
  type <- if(capabilities("aqua"))"quartz" else if(capabilities("cairo"))"cairo" else NA_character_
  if(is.na(type))stop("PNG requires Quartz or Cairo.")
  grDevices::png(path,width=width,height=height,units="in",res=200,type=type,bg="white")
  tryCatch(draw(),finally=grDevices::dev.off())
  grDevices::pdf(file.path(figs03,paste0(stem,".pdf")),width=width,height=height,useDingbats=FALSE)
  tryCatch(draw(),finally=grDevices::dev.off())
}
draw_baskets03 <- function() {
  old <- par(no.readonly=TRUE)
  on.exit(par(old))
  par(mfrow=c(1,2),mar=c(4.4,5.5,4,1),oma=c(0,0,2.5,0),col.axis=ink03)
  for(id in c("17448","15187")){
    z <- case_sku03[customer_id==id][order(units,stock_code)]
    a <- case03[customer_id==id]
    barplot(z$units,names.arg=z$stock_code,horiz=TRUE,las=1,
      xlim=c(0,max(case_sku03$units)*1.08),col=cols03["Higher"],border=NA,cex.names=.70,
      xlab="Units purchased per SKU")
    title(main=sprintf("Customer %s  |  %s",id,format(a$origin,"%Y-%m-%d",tz="UTC")),cex.main=1)
    mtext(sprintf("GBP %.2f  |  %d SKUs  |  %d total units",a$basket_gbp,a$sku_count,a$units),
      side=3,line=.15,cex=.82,col=ink03)
  }
  mtext("Two first baskets with almost the same spend",side=3,outer=TRUE,line=.65,font=2)
}
km_band03 <- function(x,lo,hi,col) {
  staircase <- function(y) rep(y,each=2)[-length(rep(y,each=2))]
  xx <- rep(x,each=2)[-1]
  polygon(c(xx,rev(xx)),c(staircase(hi),rev(staircase(lo))),
    col=grDevices::adjustcolor(col,alpha.f=.19),border=NA)
}
draw_overall03 <- function() {
  old <- par(no.readonly=TRUE)
  on.exit({layout(1);par(old)})
  layout(matrix(1:2,2),heights=c(4.6,1.25))
  par(mar=c(2.7,5.1,4.3,2),col.lab=ink03,col.axis="#526577")
  plot(c(90,720),c(0,.55),type="n",xaxs="i",yaxs="i",axes=FALSE,xlab="",
    ylab="Probability of remaining first-inactivity-free",main="Time to First 90-Day Inactivity")
  axis(1,at=grid)
  axis(2,at=seq(0,.5,.1),las=1)
  abline(h=seq(0,.5,.1),col="#E7ECF1")
  box(bty="l",col="#A9B5C1")
  z <- km_steps03[time>=90]
  km_band03(z$time,z$lower,z$upper,cols03["Higher"])
  lines(f$time,f$surv,type="s",col=cols03["Higher"],lwd=2.4)
  legend("topright",c("Kaplan-Meier estimate","Pointwise 95% confidence interval"),
    col=c(cols03["Higher"],grDevices::adjustcolor(cols03["Higher"],alpha.f=.35)),
    lwd=c(2.4,8),bty="n",cex=.85)
  mtext(with(km90_03,sprintf("N = %s  |  Events = %s  |  Censored = %s  |  S(90) = %.4f",
    format(n,big.mark=","),format(events,big.mark=","),format(censored,big.mark=","),survival)),
    side=3,line=.4,cex=.85)
  par(mar=c(4.1,5.1,.25,2))
  plot(c(90,720),c(0,1),type="n",axes=FALSE,xaxs="i",
    xlab="Days since first observed valid purchase",ylab="")
  text(90,.8,"Number at risk (immediately before time)",adj=0,cex=.85)
  text(grid,.35,format(risk03$n_risk,big.mark=",",trim=TRUE),cex=.9,xpd=NA)
  axis(1,at=grid)
}

draw_grouped03 <- function() {
  old <- par(no.readonly=TRUE)
  on.exit({layout(1);par(old)})
  layout(matrix(1:6,2,3,byrow=TRUE),heights=c(4.7,1.35))
  labels <- c("First-basket SKU count","First-basket units per SKU","First-basket unit price")
  days <- sort(unique(risk_groups03$day))
  for(i in seq_len(nrow(spec))){
    key <- spec$panel[i]
    a <- logrank03[panel==key]
    gmeta <- groups03[panel==key]
    par(mar=c(2.5,5,4.1,1.4),col.lab=ink03,col.axis="#526577")
    plot(c(90,750),c(0,1),type="n",xaxs="i",yaxs="i",axes=FALSE,xlab="",
      ylab=if(i==1L)"Probability of remaining first-inactivity-free" else "")
    title(main=paste(key,labels[i]),adj=0,cex.main=1,line=2)
    mtext(sprintf("Log-rank  |  chi-square = %.3f  |  p = %s",a$chisq,format.pval(a$logrank_p,digits=3)),
      side=3,adj=0,line=.55,cex=.83,col=ink03)
    abline(h=seq(0,1,.2),col="#E7ECF1")
    axis(1,at=days)
    axis(2,at=seq(0,1,.2),las=1)
    box(bty="l",col="#A9B5C1")
    for(g in names(cols03)){
      z <- group_steps03[panel==key & group==g]
      band <- z[time_days>=90]
      km_band03(band$time_days,band$lower95,band$upper95,cols03[g])
      lines(z$time_days,z$KM,type="s",lwd=2.1,col=cols03[g])
    }
    legend("topright",sprintf("%s: %s (n = %s)",gmeta$group,
      paste(c("<=",">"),formatC(a$median_cut,digits=5,format="fg")),
      format(gmeta$N,big.mark=",")),lwd=2.1,col=cols03,bty="n",cex=.72)
    mtext("Shading: pointwise 95% confidence intervals",side=1,line=2,adj=0,cex=.72,col=ink03)
  }
  for(key in spec$panel){
    par(mar=c(4.15,5,.15,1.4),col.lab=ink03,col.axis="#526577")
    plot(c(90,750),c(0,1),type="n",axes=FALSE,xaxs="i",
      xlab="Days since first observed valid purchase",ylab="")
    text(90,.90,"Number at risk (immediately before time)",adj=0,cex=.82)
    for(j in seq_along(cols03)){
      g <- names(cols03)[j]
      y <- c(.58,.28)[j]
      text(65,y,g,adj=c(1,.5),xpd=NA,col=cols03[g],cex=.78)
      text(days,y,risk_groups03[panel==key & group==g,n_risk],xpd=NA,col=cols03[g],cex=.80)
    }
    axis(1,at=days)
  }
}
