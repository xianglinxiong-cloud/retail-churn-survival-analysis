# Report 5.1 has two prediction-design diagrams. Counts are calculated;
# spacing in the new-customer diagram is schematic.
ink <- "#294767"
muted <- "#829BB0"
draw_new_design <- function(){
  old <- graphics::par(mar=c(2,3,4,2))
  on.exit(graphics::par(old))
  graphics::plot(c(-8,163),c(0,3.6),type="n",axes=FALSE,xlab="",ylab="")
  titles <- c("First valid purchase", "Second valid purchase")
  for(i in 1:2){
    d <- flow[scenario==c("new_first","new_second")[i]]
    y <- c(2.6,1.0)[i]; x <- c(15,55)[i]; e <- x+85
    graphics::text(0,y+.57,titles[i],adj=0,font=2,col=ink)
    graphics::segments(15,y,x,y,lwd=4,col=muted)
    graphics::arrows(x,y,e,y,col=ink,lwd=2,length=.1)
    graphics::points(x,y,pch=19,col=ink)
    graphics::text(x,y-.25,if(i==1)"First purchase" else "Second purchase",adj=.5,col=ink,cex=.83)
    graphics::text(e,y-.25,"+90 days",adj=.5,col=ink,cex=.83)
    graphics::text((x+e)/2,y+.24,sprintf("%s  |  n = %s",if(i==1)"M1" else "M1 and M2",
      format(d$n_evaluation,big.mark=",")),col=ink,cex=.92)
  }
  graphics::title("Figure 5-1A | New customers: prediction anchors",col.main=ink)
}
draw_existing_design <- function(){
  old <- graphics::par(mar=c(3,3,4,2))
  on.exit(graphics::par(old))
  graphics::plot(c(-46,112),c(0,4.5),type="n",axes=FALSE,xlab="",ylab="")
  d <- flow[scenario=="existing"][order(horizon)]
  graphics::text(0,4.05,sprintf("M2 eligible at anchor: %s",format(d$M2_eligible[1],big.mark=",")),
                 col=ink,adj=0,font=2)
  for(i in 1:3){
    y <- c(3.05,2.0,.95)[i]
    graphics::segments(-36,y,0,y,col=muted,lwd=4)
    graphics::arrows(0,y,d$horizon[i],y,col=ink,lwd=2,length=.1)
    graphics::points(0,y,pch=19,col=ink)
    graphics::text(d$horizon[i]/2,y+.24,
      sprintf("%d days  |  common n = %d",d$horizon[i],d$n_evaluation[i]),col=ink,cex=.92)
  }
  graphics::text(-18,.61,"Observed history",col=ink,cex=.85)
  graphics::text(0,.30,"1 Jan 2011",col=ink,cex=.88)
  graphics::title("Figure 5-1B | Existing customers: fixed anchor",col.main=ink)
}
save_oot_figures <- function(path){
  figures <- list(figure_5_1A_new_customers=draw_new_design,figure_5_1B_existing_customers=draw_existing_design)
  dev <- if(capabilities("aqua"))"quartz" else if(capabilities("cairo"))"cairo" else NA_character_
  if(is.na(dev)) stop("PNG requires Quartz or Cairo.")
  for(nm in names(figures)){
    grDevices::png(file.path(path,paste0(nm,".png")),width=11,height=5,units="in",res=200,type=dev,bg="white")
    tryCatch(figures[[nm]](),finally=grDevices::dev.off())
    grDevices::pdf(file.path(path,paste0(nm,".pdf")),width=11,height=5,useDingbats=FALSE)
    tryCatch(figures[[nm]](),finally=grDevices::dev.off())
  }
}
