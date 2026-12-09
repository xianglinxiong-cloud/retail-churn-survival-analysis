if (exists("step02", inherits = FALSE)) stop("This stage is already initialized in the current analysis session.")
step02 <- new.env(parent = environment())
evalq({
  step01_path <- file.path(output_dir,"data/processed/purchase_baskets.csv.gz")
  stopifnot(!file.exists(output02))
  orders02 <- fread(step01_path,colClasses=list(character=c("customer_id","invoice")))
  stopifnot(nrow(orders02)>0L, !anyDuplicated(orders02,by=c("customer_id","invoice","invoice_date")))
  t02 <- as.POSIXct(orders02$invoice_date,tz="UTC")
  stopifnot(!anyNA(t02), all(as.numeric(t02)==round(as.numeric(t02))))
  occasions02 <- unique(data.table(customer_id=orders02$customer_id,purchase_time=t02))
  setorder(occasions02,customer_id,purchase_time)
  day02 <- 86400
  occasions02[, `:=`(purchase_number=seq_len(.N),
    previous_purchase=shift(purchase_time),
    gap_seconds=as.numeric(difftime(purchase_time,shift(purchase_time),units="secs"))),by=customer_id]
  occasions02[,gap_days:=gap_seconds/day02]
  intervals02 <- occasions02[!is.na(gap_seconds)]
  stopifnot(nrow(intervals02)==nrow(occasions02)-uniqueN(occasions02$customer_id),all(intervals02$gap_seconds>0))
  print(occasions02[1:6])
  cat("06 PASS |",nrow(occasions02)," purchase occasions, ",uniqueN(occasions02$customer_id)," customers, ",nrow(intervals02)," adjacent intervals\n")
},step02)
