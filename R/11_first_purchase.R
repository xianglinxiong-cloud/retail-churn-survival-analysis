evalq({
  stopifnot(exists("cohort03",inherits=FALSE))
  fkey <- full03[,.(customer_id,invoice_date=origin)]
  first_lines03 <- line03[fkey,on=.(customer_id,invoice_date),nomatch=NULL]
  feat03 <- first_lines03[,.(sku_count=uniqueN(stock_code),units=sum(quantity),basket_gbp=sum(line_spend_gbp),
                            invoices=uniqueN(invoice)),by=.(customer_id,origin=invoice_date)]
  feat03[, `:=`(units_per_sku=units/sku_count,unit_price=basket_gbp/units)]
  stopifnot(nrow(feat03)==nrow(full03),setequal(feat03$customer_id,full03$customer_id),
            all(feat03$units>0 & feat03$sku_count>0 & feat03$basket_gbp>0))
  case03 <- feat03[customer_id%chin%c("17448","15187")]
  stopifnot(nrow(case03)==2L)
  case_lines03 <- first_lines03[customer_id%chin%case03$customer_id]
  case_sku03 <- case_lines03[,.(units=sum(quantity),amount=sum(line_spend_gbp)),by=.(customer_id,stock_code)]
  desc03 <- rbindlist(lapply(c("sku_count","units","basket_gbp","units_per_sku","unit_price"),function(v) {
    x <- feat03[[v]];q<-quantile(x,c(.25,.5,.75),names=FALSE)
    data.table(variable=v,n=length(x),p25=q[1],median=q[2],p75=q[3],scope="full_first_purchase")
  }))
  km_input03 <- as.data.frame(feat03[full03[,.(customer_id,followup=followup_days,event=as.integer(event))],on="customer_id"])
  print(case03); print(desc03)
  cat("11 PASS | stage checks passed\n")
},step03)
