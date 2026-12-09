draw_schoenfeld <- function(){
  old <- graphics::par(mfrow=c(1,3),mar=c(4.5,4.9,3.3,1),col.axis="#42566b",col.lab="#294767")
  on.exit(graphics::par(old))
  labs <- c("SKU count","Units per SKU","Realized unit price (RCS term)")
  for(i in 1:3){
    graphics::plot(ph_days,var=i,xlab="Days since first purchase",ylab="Scaled Schoenfeld diagnostic",
                   col="#557a9c",lwd=2)
    graphics::abline(h=0,col="#a7b4c0",lty=2)
    graphics::title(main=labs[i],line=1.8)
    graphics::mtext(sprintf("KM-time PH test: p = %.3f",ph_tests$p[i]),side=3,line=.4,cex=.83)
  }
}

draw_martingale <- function(){
  old <- graphics::par(mfrow=c(2,2),mar=c(4.5,4.8,2.4,1),col.axis="#42566b",col.lab="#294767")
  on.exit(graphics::par(old))
  ax <- c(S="log2(SKU count)",D="log2(Units per SKU)",P="log2(Realized unit price)",
          `linear predictor`="Linear predictor")
  limits <- range(-.18,.18,mart$lower,mart$upper)
  for(nm in names(ax)){
    a <- mart[mart$axis==nm,]
    graphics::plot(a$x_median,a$mean_martingale,pch=19,col="#315b7d",ylim=limits,
                   xlab=ax[nm],ylab="Mean Martingale residual",main=ax[nm])
    graphics::segments(a$x_median,a$lower,a$x_median,a$upper,col="#819db6",lwd=2)
    graphics::lines(a$x_median,a$mean_martingale,col="#315b7d")
    graphics::abline(h=0,col="#a7b4c0",lty=2)
  }
}

draw_correlation <- function(){
  old <- graphics::par(mar=c(4,4,1,1),xaxs="i",yaxs="i")
  on.exit(graphics::par(old))
  graphics::image(1:3,1:3,t(corr[3:1,]),col=grDevices::colorRampPalette(c("#859DB3","#F6F8FA","#315B7D"))(100),
                  zlim=c(-1,1),axes=FALSE,xlab="",ylab="")
  graphics::axis(1,1:3,c("S","D","P"),tick=FALSE)
  graphics::axis(2,1:3,c("P","D","S"),tick=FALSE,las=1)
  for(i in 1:3)for(j in 1:3)graphics::text(i,4-j,sprintf("%.2f",corr[j,i]),cex=1.2)
  graphics::box(col="#A8B6C3")
}

draw_hr <- function(){
  old <- graphics::par(mfrow=c(1,3),mar=c(4.8,4.7,2.2,1),col.axis="#42566b",col.lab="#294767")
  on.exit(graphics::par(old))
  names3 <- c(S="SKU count",D="Units per SKU",P="Realized unit price (GBP/item)")
  limits <- range(.55,1.8,curves$lower,curves$upper)
  for(nm in names(names3)){
    a <- curves[curves$variable==nm,]
    x <- switch(nm,S=d$x1,D=d$x2,P=d$x3)
    ref <- a$reference[1]
    graphics::plot(a$x,a$HR,type="l",col="#315b7d",lwd=2.5,ylim=limits,
                   xlab=names3[nm],ylab="Adjusted HR (95% CI)",main=names3[nm])
    graphics::lines(a$x,a$lower,col="#819db6",lty=3)
    graphics::lines(a$x,a$upper,col="#819db6",lty=3)
    graphics::abline(h=1,col="#a7b4c0",lty=2)
    graphics::abline(v=ref,col="#a7b4c0",lty=3)
    graphics::rug(x[x>=min(a$x)&x<=max(a$x)],col=grDevices::adjustcolor("#6d8194",alpha.f=.2))
    graphics::mtext(paste0("Reference: ",sprintf("%.2f",ref)),side=3,line=-1.2,adj=1,cex=.7)
    if(nm=="P")graphics::abline(v=Q[c(1,3)],col="#b4bdc8",lty=3)
  }
}

save_m1_figures <- function(path){
  figures <- list(Schoenfeld=list(draw_schoenfeld,13,4.8),Martingale=list(draw_martingale,10,8),
                  Spearman=list(draw_correlation,5,5),Adjusted_HR=list(draw_hr,13,5))
  device <- if(capabilities("aqua"))"quartz" else if(capabilities("cairo"))"cairo" else NA_character_
  if(is.na(device))stop("PNG requires Quartz or Cairo.")
  for(name in names(figures)){
    fig <- figures[[name]]
    grDevices::png(file.path(path,paste0(name,".png")),width=fig[[2]],height=fig[[3]],
                   units="in",res=200,type=device,bg="white")
    tryCatch(fig[[1]](),finally=grDevices::dev.off())
    grDevices::pdf(file.path(path,paste0(name,".pdf")),width=fig[[2]],height=fig[[3]],useDingbats=FALSE)
    tryCatch(fig[[1]](),finally=grDevices::dev.off())
  }
}
