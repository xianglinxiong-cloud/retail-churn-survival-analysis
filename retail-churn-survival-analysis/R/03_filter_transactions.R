rules <- list(invalid_customer=!valid_id,invalid_timestamp=flags$invalid_date,cancellation=cancel,
              invalid_purchase_invoice=!invoice_ok,
              invalid_quantity=flags$invalid_quantity|(!is.na(q)&q<=0),
              invalid_unit_price=flags$invalid_price|(!is.na(p)&p<=0),
              outside_merchandise_pattern=!sku_ok,duplicate_line=dupe)
description <- c("Missing customer ID or ID is not five digits","Missing or invalid date","Cancellation invoice with C prefix",
                 "Missing regular invoice or invoice is not six digits","Quantity is non-finite, non-integer or non-positive",
                 "Unit price is non-finite or non-positive","SKU does not match five digits and optional letter suffix",
                 "Exact duplicates on eight normalized fields, retain first occurrence")
n <- nrow(raw)
identifiable <- function(mask) uniqueN(raw$customer_id[mask&valid_id])
flow <- data.table(step=c("Read and combine","Normalize types and missing values",names(rules)),rule=c(
  "Validate and append the two worksheets","Normalize identifiers, empty strings, times and numeric values",description),
  before=rep(n,10L),deleted=0L,after=n,customers=identifiable(rep(TRUE,n)))
reason <- rep("valid_purchase",n)
for (i in seq_along(rules)) {
  live <- reason=="valid_purchase"
  hit <- live & rules[[i]]
  reason[hit] <- names(rules)[i]
  remain <- reason=="valid_purchase"
  flow[i+2L,`:=`(before=sum(live),deleted=sum(hit),after=sum(remain),customers=identifiable(remain))]
}
raw[,disposition:=reason]
key_cols <- c("customer_id","invoice","invoice_date")
purchase <- raw[disposition=="valid_purchase"]
purchase[,line_spend_gbp:=quantity*unit_price]
keep <- reason=="valid_purchase"
excluded <- cbind(raw[!keep],flags[!keep])
cancellations <- unique(raw[valid_id & cancel & !flags$invalid_date & !dupe,..key_cols])
stopifnot(nrow(purchase)+nrow(excluded)==n,sum(flow$deleted)==nrow(excluded))
cat("03 PASS | retained",nrow(purchase),"lines and",nrow(cancellations),"cancellation keys\n")
