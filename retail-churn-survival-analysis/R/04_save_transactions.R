baskets <- purchase[,.(line_count=.N,units=sum(quantity),gross_spend_gbp=sum(line_spend_gbp)),
                    by=key_cols]
setorderv(baskets,key_cols)
flow <- rbind(flow,data.table(step="Save valid transactions and orders",rule="Quantity times unit price, grouped by customer, invoice and time",
                             before=nrow(purchase),deleted=0L,after=nrow(purchase),
                             customers=uniqueN(purchase$customer_id)))
stopifnot(all(valid_id[keep]&invoice_ok[keep]&sku_ok[keep]&!cancel[keep]&!dupe[keep]),
          !anyNA(purchase[,c("invoice_date","quantity","unit_price")]),
          all(is.finite(purchase$quantity)&purchase$quantity>0&purchase$quantity%%1==0),
          all(is.finite(purchase$unit_price)&purchase$unit_price>0),
          !anyDuplicated(baskets,by=key_cols),sum(baskets$line_count)==nrow(purchase))
counts <- c(raw_lines=nrow(raw),valid_lines=nrow(purchase),valid_orders=nrow(baskets),
            invoice_codes=uniqueN(baskets$invoice),customers=uniqueN(purchase$customer_id),
            purchase_occasions=uniqueN(baskets,by=c("customer_id","invoice_date")),
            SKU_codes=uniqueN(purchase$stock_code),cancellation_orders=nrow(cancellations))
key_results <- data.table(metric=names(counts),R_value=unname(counts))
dates <- data.table(stage=c("raw","valid"),start=c(min(raw$invoice_date,na.rm=TRUE),min(purchase$invoice_date)),
                    end=c(max(raw$invoice_date,na.rm=TRUE),max(purchase$invoice_date)))
miss <- data.table(field=names(purchase),normalized_raw_missing=c(unname(colSums(missing)),0L,NA_integer_),
                   valid_missing=unname(vapply(purchase,function(v)sum(is.na(v)),integer(1))))
stopifnot(all(!file.exists(output_dir) || length(list.files(output_dir,all.files=TRUE,no..=TRUE))==0))
paths <- c("data/processed/purchase_lines.csv.gz","data/processed/purchase_baskets.csv.gz",
           "data/interim/excluded_lines.csv.gz","data/interim/cancellation_baskets.csv.gz")
tables <- setNames(list(purchase,baskets,excluded,cancellations),paths)
for (path in paths) {
  target <- file.path(output_dir,path)
  dir.create(dirname(target),recursive=TRUE,showWarnings=FALSE)
  x <- copy(tables[[path]])
  x[,invoice_date:=format(invoice_date,"%Y-%m-%d %H:%M:%S",tz="UTC")]
  fwrite(x,target,na="",quote="auto")
}
audit_dir <- file.path(output_dir,"audit")
dir.create(audit_dir)
export <- function(x,name) fwrite(x,file.path(audit_dir,name),bom=TRUE)
setnames(flow,c("processing_step","rule","records_before","records_removed","records_after","customers"))
export(flow,"cleaning_flow.csv")
export(key_results,"cleaning_totals.csv")
export(dates,"date_ranges.csv")
export(miss,"field_missingness.csv")
export(data.table(flag=names(flags),count=unlist(flags[,lapply(.SD,sum)],use.names=FALSE)),"raw_anomaly_flags.csv")
export(data.table(package=c("R","data.table","readxl","digest","R.utils"),
                  version=c(as.character(getRversion()),vapply(c("data.table","readxl","digest","R.utils"),
                    function(x)as.character(packageVersion(x)),character(1)))),"runtime_versions.csv")
cat("04 PASS |",counts[["valid_orders"]],"orders;",counts[["customers"]],"customers\n")
