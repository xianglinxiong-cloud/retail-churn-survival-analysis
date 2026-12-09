if(exists("step03",inherits=FALSE))stop("This stage is already initialized in the current analysis session.")
step03 <- new.env(parent=environment())
evalq({
  rd03 <- function(p,...) fread(p,colClasses=list(character="customer_id"),...)
  stopifnot(!file.exists(out03))
  t03 <- as.POSIXct("2011-01-01 00:00:00",tz="UTC")
  clean03 <- file.path(output_dir,"data/processed")
  line03 <- fread(file.path(clean03,"purchase_lines.csv.gz"),colClasses=list(character=c("customer_id","invoice","stock_code")))
  order03 <- fread(file.path(clean03,"purchase_baskets.csv.gz"),colClasses=list(character=c("customer_id","invoice")))
  occasion03 <- rd03(file.path(output02,"purchase_occasions_and_gaps.csv.gz"))
  full03 <- rd03(file.path(output02,"full_cohort_endpoints.csv.gz"))
  dev03 <- rd03(file.path(output02,"development_endpoints.csv.gz"))
  stopifnot(!anyNA(line03$invoice_date),!anyNA(order03$invoice_date),
            !anyDuplicated(full03$customer_id),!anyDuplicated(dev03$customer_id),
            nrow(line03)==sum(order03$line_count),
            !anyDuplicated(order03,by=c("customer_id","invoice","invoice_date")),
            !anyDuplicated(occasion03,by=c("customer_id","purchase_time")),
            all(dev03$stop<=t03),all(dev03[event==TRUE,stop<t03]), all(dev03[event==FALSE,stop==t03]))
  input_audit03 <- data.table(input=c("valid_lines","orders","occasions","full_customers","DEV_customers"),
    rows=c(nrow(line03),nrow(order03),nrow(occasion03),nrow(full03),nrow(dev03)),status="PASS")
  one <- unique(order03[,.(customer_id,purchase_time=invoice_date)])
  stopifnot(fsetequal(one,occasion03[,.(customer_id,purchase_time)]))
  origins <- occasion03[,.(first_time=min(purchase_time)),by=customer_id]
  stopifnot(all(origins[full03,on="customer_id",first_time==i.origin]),setequal(dev03$customer_id,full03[origin<t03,customer_id]))
  cohort03 <- full03[,.(customer_id,origin,entry_cohort=ifelse(origin<t03,"DEV_entry","OOT_new_entry"),
                       full_stop=stop,full_event=event)]
  dev_ids <- unique(order03[invoice_date<t03,customer_id])
  oot_ids <- unique(order03[invoice_date>=t03,customer_id])
  cohort03[, `:=`(has_DEV_trade=customer_id%chin%dev_ids,has_OOT_trade=customer_id%chin%oot_ids)]
  stopifnot(all(cohort03$has_DEV_trade==(cohort03$origin<t03)),all(cohort03[entry_cohort=="OOT_new_entry",has_OOT_trade]))
  cohort03[, existing_at_cutoff:=origin<t03 & full_stop>t03]
  trade_split03 <- rbindlist(lapply(c("DEV","OOT"),function(period){
    a <- if(period=="DEV")line03[invoice_date<t03] else line03[invoice_date>=t03]
    b <- if(period=="DEV")order03[invoice_date<t03] else order03[invoice_date>=t03]
    c <- if(period=="DEV")occasion03[purchase_time<t03] else occasion03[purchase_time>=t03]
    data.table(period=period,valid_lines=nrow(a),orders=nrow(b),purchase_occasions=nrow(c),
      transacting_customers=uniqueN(b$customer_id),first_trade=min(a$invoice_date),last_trade=max(a$invoice_date))
  }))
  cohort_summary03 <- rbindlist(list(
    dev03[,.(scope="DEV_entry_DEV_outcome",n=.N,events=sum(event),censored=sum(!event))],
    full03[origin>=t03,.(scope="OOT_new_entry_full_outcome",n=.N,events=sum(event),censored=sum(!event))],
    full03[origin<t03,.(scope="DEV_entry_full_outcome_descriptive",n=.N,events=sum(event),censored=sum(!event))]))
  overlap03 <- cohort03[,.(n=.N),by=.(entry_cohort,has_DEV_trade,has_OOT_trade,existing_at_cutoff)]
  print(trade_split03);print(cohort_summary03);print(overlap03)
  cat("10 PASS | stage checks passed\n")
},step03)
