cut <- epoch("2011-01-01")
lines <- fread(paths[["lines"]],select=c("customer_id","stock_code","invoice_date","quantity","line_spend_gbp"),colClasses=c(customer_id="character",stock_code="character"))
lines[,time:=as.numeric(invoice_date)]
trades <- lines[,.(units=sum(as.double(quantity)),spend=sum(line_spend_gbp)),by=.(customer_id,stock_code,time)]
rm(lines)
buy <- trades[,.(sku=.N,unit=sum(units),amount=sum(spend)),by=.(customer_id,time)]
setorder(buy,customer_id,time)
buy[, `:=`(X1=seq_len(.N),origin=time[1],Z1=sku[1],Z2=unit[1]/sku[1],P=amount[1]/unit[1]),by=customer_id]
buy[,evaluation_id:=.I]
all_y <- fread(paths[["full"]],select=c("customer_id","origin","stop","event"),colClasses=c(customer_id="character"))
setnames(all_y,"stop","endpoint")

all_y[, `:=`(origin=as.numeric(origin),endpoint=as.numeric(endpoint))]
stopifnot(!anyDuplicated(all_y$customer_id),uniqueN(buy$customer_id)==nrow(all_y))
occasion <- fread(paths[["occasions"]],select=c("customer_id","purchase_time"),colClasses=list(character="customer_id"))
stopifnot(fsetequal(occasion[,.(customer_id,time=as.numeric(purchase_time))],buy[,.(customer_id,time)]))

orig <- buy[X1==1L]
near(orig$origin,all_y$origin[match(orig$customer_id,all_y$customer_id)])
# Eligibility uses only status up to landmark. Endpoint dates strictly after
# the landmark enter only the separate outcome/follow-up fields.
cohort <- copy(all_y)
cohort[,type:=ifelse(origin>=cut,"new","existing")]
second <- buy[X1==2L]
cohort[,candidate_time:=fifelse(type=="existing",cut,second$time[match(customer_id,second$customer_id)])]
cohort[, `:=`(anchor= candidate_time,
   pre_anchor_endpoint = !is.na(candidate_time)&endpoint<=candidate_time)]
cohort[,anchor_status:=fcase(is.na(anchor),"no_observed_second_purchase",
    pre_anchor_endpoint,"not_under_followup_at_anchor",default="eligible_for_M1")]
land <- cohort[anchor_status=="eligible_for_M1"]
key <- buy[,.(customer_id,time,evaluation_id)]
setkey(key,customer_id,time)
land[,eval_id:=key[land,on=.(customer_id,time=anchor),roll=Inf,x.evaluation_id]]
stopifnot(!anyNA(land$eval_id))
# Evaluate all purchasing states through each landmark, including first
# purchases for LOCF. The market includes all other valid earlier purchases.
cap <- land[,.(customer_id,anchor)]
hist <- cap[buy,on="customer_id",nomatch=NULL][time<=anchor]
setorder(hist,customer_id,time)
stopifnot(!anyDuplicated(hist$evaluation_id))
hist[,c("X2","X4","X6"):=history_stats(amount),by=customer_id]
hist[,c("X3","X5","X7"):=history_stats(as.double(sku)),by=customer_id]
pp <- calc_price(trades,hist,trace=TRUE)$totals
hist <- pp[hist,on="evaluation_id"]
setorder(hist,customer_id,time)
hist[, `:=`(X8_raw=trailing30_reference_mean,X9_raw=trailing30_premium)]
stopifnot(identical(is.na(hist$X8_raw),is.na(hist$X9_raw)))
hist[,pos:=nafill(fifelse(is.finite(X8_raw),.I,NA_integer_),type="locf"),by=customer_id]
hist[, `:=`(X8=X8_raw[pos],X9=X9_raw[pos],price_source_time=time[pos],price_source_evaluation_id=evaluation_id[pos])]
hist[,prior_unresolved:=cummax(as.integer(X1>=2L & is.na(X8)))>0L,by=customer_id]
stopifnot(all(hist$price_source_time<=hist$time,na.rm=TRUE),
          all(hist$customer_id[hist$pos[!is.na(hist$pos)]]==hist$customer_id[!is.na(hist$pos)]))
# Verify reproduced DEV pre-anchor state against the development dataset wherever shared.
chk <- hist[d[!duplicated(evaluation_id),.(customer_id,time=as.numeric(time),development_X8=X8,development_X9=X9)],
             on=.(customer_id,time),nomatch=NULL]
near(chk$X8,chk$development_X8);near(chk$X9,chk$development_X9)
land <- hist[land,on=.(evaluation_id=eval_id,customer_id)]
land[, `:=`(age_s=anchor-origin,follow_s=endpoint-anchor,LP=score(Z1,Z2,P))]
land[, `:=`(M1_eligible=is.finite(LP),
  M2_eligible=X1>=2L & !prior_unresolved & complete.cases(.SD),
  last_purchase_s=time-origin),.SDcols=dynamic]
stopifnot(all(land$time<=land$anchor),all(land$follow_s>0),
          all(land$time+90*day>land$anchor),
          all(land[event==1,endpoint>=time+90*day]))
# Verify the frozen LP conventions against the current DEV matrices.
md <- orig[match(fm1$model[["(cluster)"]],customer_id)]
ydev <- fread(paths[["dev"]],colClasses=list(character="customer_id"))
stopifnot(identical(md$customer_id,fm1$model[["(cluster)"]]),setequal(md$customer_id,ydev$customer_id),
    all(md$origin<cut),all(is.finite(md$P)),all(md$P>0))
yy <- ydev[match(md$customer_id,customer_id)]
near(as.numeric(fm1$y[,1])*day,as.numeric(yy$stop)-md$origin)
stopifnot(all(as.integer(yy$event)==fm1$y[,2]))
near(score(md$Z1,md$Z2,md$P),as.numeric(fm1$linear.predictors)+sum(fm1$means*coef(fm1)))
pd <- split_at(d,old$cut_s)
stopifnot(all(pd$interval_id==m2$design_interval_ids),identical(pd$customer_id,m2$design_customer_id),
          all(pd$start_s==m2$design_start_s),all(pd$stop_s==m2$design_stop_s),
          all(pd$event==m2$design_event))
near(lp_at(old,pd,pd$start_s>=old$cut_s,TRUE),old$fit$linear.predictors)

# Calendar-date eligibility is decided from the end-of-follow-up information known at the anchor.
stopifnot(all(land[!is.na(price_source_time),price_source_time<=time & time<=anchor]),
          all(land[type=="new",time==anchor & X1==2L & origin>=cut]),
          all(land[type=="existing",anchor==cut & origin<cut]),
          all(land$endpoint>land$anchor))
write(cohort[,.(customer_id,type,origin,anchor,anchor_status)],"validation_anchor_screening.csv")
write(land[, .N, by=.(type, M2_reason=fcase(X1<2L,"fewer_than_two_purchases",
        prior_unresolved,"unresolved_price_state_since_second_purchase",
        !M2_eligible,"other_incomplete",default="eligible"))],"m2_eligibility_reasons.csv")
write(land[,c("customer_id","type","anchor","origin","age_s","time","last_purchase_s","price_source_time",
              "X8_raw","X9_raw","prior_unresolved","M1_eligible","M2_eligible","LP",symbols),with=FALSE],
              "validation_anchor_covariates.csv")
stamp("OOT as-of states rebuilt; matching DEV states checked",nrow(land),nrow(chk))
