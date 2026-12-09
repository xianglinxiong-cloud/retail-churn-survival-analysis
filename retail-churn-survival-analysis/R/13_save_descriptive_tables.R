evalq({
  stopifnot(exists("km90_03",inherits=FALSE),nrow(cohort03)==nrow(full03),
            sum(trade_split03$valid_lines)==nrow(line03),
            sum(trade_split03$orders)==nrow(order03),
            sum(trade_split03$purchase_occasions)==nrow(occasion03))
  if(file.exists(file.path(out03,"tables"))) stop("Audit directory already exists.")
  tables <- file.path(out03,"tables")
  stopifnot(dir.create(tables))
  deliver <- list("input_checks"=input_audit03,"calendar_transaction_counts"=trade_split03,"entry_cohorts_and_outcomes"=cohort_summary03,
    "customer_calendar_overlap"=overlap03,"customer_calendar_membership"=cohort03,"first_purchase_features"=feat03,"first_purchase_summary"=desc03,
    "example_baskets"=case03,"example_basket_skus"=case_sku03,"example_basket_lines"=case_lines03,
    "km_day90"=km90_03,"group_logrank"=logrank03)
  for(name in names(deliver))fwrite(deliver[[name]],file.path(tables,paste0(name,".csv")))
  print(list.files(out03,recursive=TRUE))
  cat("13 PASS | stage checks passed ",out03,"\n",sep="")
},step03)
