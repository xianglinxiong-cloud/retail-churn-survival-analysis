source(file.path(root, "R", "report_figures.R"), local = TRUE)
palette <- c("#315B7D","#7898AE","#A26D56","#B5C6D2")
labels17 <- c(X1="Purchase count",X2="Mean basket value (GBP)",X3="Mean SKU count",
              X6="Basket value CV",X9="Price premium (percentage points)")
draw_cases <- function(){
  old <- par(mfrow=c(1,2),mar=c(4.2,4.4,3.2,1)); on.exit(par(old))
  for(id in c("16292","17730")){
    a <- case_risk[customer_id==id][order(horizon)]
    barplot(rbind(a$M1,a$M2)*100,beside=TRUE,names.arg=a$horizon,col=palette[1:2],border=NA,
      ylim=c(0,100),xlab="Days after anchor",ylab="Original predicted risk (%)",main=paste("Customer",id))
    mtext(if(a$event[1] && a$follow_s[1]<=90*day) sprintf("Observed event: day %.1f",a$follow_s[1]/day) else "No observed first inactivity through day 90",side=3,line=.35,cex=.73)
    legend("topleft",c("M1","M2"),fill=palette[1:2],bty="n")
  }
}
draw_groups <- function(){
  old <- par(mar=c(4,4.5,3,1));on.exit(par(old))
  barplot(gp$n,names.arg=gp$Group,col=palette,border=NA,ylab="Customers",main="Business groups at the anchor")
}
draw_actual <- function() plot_segment_churn(actual)
draw_contribution <- function(){
  old <- par(mar=c(4,5,3,1));on.exit(par(old))
  barplot(gp$mean_monthly_GBP,names.arg=gp$Group,col=palette,border=NA,
    ylab="GBP per customer per 30 days",main="Mean historical monthly purchasing amount")
}
draw_tiers <- function() plot_risk_tiers(tiers)
draw_lift <- function() plot_churn_capture(lifts)
draw_profile <- function(){
  old <- par(mfrow=c(2,3),mar=c(4,4,3,1));on.exit(par(old))
  for(v in vars){
    x <- copy(profile[variable==v])
    if(v=="X9")x[, `:=`(Q1=100*Q1,median=100*median,Q3=100*Q3)]
    plot(c(.6,4.4),range(x$Q1,x$Q3),type="n",xaxt="n",ylab="Median and IQR",xlab="",main=labels17[v])
    axis(1,1:4,groups)
    at <- match(x$Group,groups)+ifelse(x$tier=="High",-.13,.13)
    cl <- ifelse(x$tier=="High",palette[1],palette[3])
    segments(at,x$Q1,at,x$Q3,col=cl,lwd=2);points(at,x$median,col=cl,pch=19)
  }
  plot.new();legend("center",c("High M2 risk","Low M2 risk"),col=palette[c(1,3)],pch=19,bty="n")
}
save_figures <- function(path){
  fn <- list(figure_5_2=draw_cases,figure_5_4=draw_groups,figure_5_5=draw_actual,
    figure_5_7=draw_contribution,group_risk_tiers=draw_tiers,group_top20_lift=draw_lift,
    high_low_profiles=draw_profile)
  dev <- if(capabilities("aqua"))"quartz" else if(capabilities("cairo"))"cairo" else stop("PNG device unavailable")
  for(n in names(fn)){
    grDevices::png(file.path(path,paste0(n,".png")),width=11,height=6,units="in",res=200,type=dev,bg="white")
    tryCatch(fn[[n]](),finally=grDevices::dev.off())
    grDevices::pdf(file.path(path,paste0(n,".pdf")),width=11,height=6)
    tryCatch(fn[[n]](),finally=grDevices::dev.off())
  }
}
