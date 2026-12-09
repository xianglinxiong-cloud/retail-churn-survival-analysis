clean_id <- function(x) {
  x <- toupper(trimws(x, whitespace = "[\\h\\v]"))
  x <- sub("^([A-Z]*[0-9]+)\\.0+$","\\1",x,perl=TRUE)
  x[!is.na(x) & x==""] <- NA_character_
  x
}
for (v in c("invoice","stock_code","customer_id")) set(raw,j=v,value=clean_id(raw[[v]]))
for (v in c("description","country")) set(raw,j=v,value=replace(raw[[v]],raw[[v]]=="",NA_character_))
stopifnot(all(abs(as.numeric(raw$invoice_date)-round(as.numeric(raw$invoice_date)))<1e-4,na.rm=TRUE))
raw[, invoice_date:=as.POSIXct(round(as.numeric(invoice_date)),origin="1970-01-01",tz="UTC")]
valid_id <- grepl("^[0-9]{5}$",raw$customer_id)
cancel <- grepl("^C",raw$invoice)
invoice_ok <- grepl("^[0-9]{6}$",raw$invoice)
sku_ok <- grepl("^[0-9]{5}[A-Z]*$",raw$stock_code)
dupe <- duplicated(raw,by=fields)
within <- duplicated(raw,by=c("sheet",fields))
q <- raw$quantity
p <- raw$unit_price
missing <- vapply(raw,is.na,logical(nrow(raw)))
flags <- data.table(
  missing_customer_id=is.na(raw$customer_id),malformed_customer_id=!is.na(raw$customer_id)&!valid_id,
  missing_invoice=is.na(raw$invoice),other_invoice_code=!is.na(raw$invoice)&!invoice_ok&!cancel,
  invalid_date=is.na(raw$invoice_date),missing_stock_code=is.na(raw$stock_code),
  nonstandard_stock_code=!is.na(raw$stock_code)&!sku_ok,missing_description=is.na(raw$description),
  missing_country=is.na(raw$country),cancel_prefix=cancel,
  negative_quantity=!is.na(q)&q<0,zero_quantity=!is.na(q)&q==0,
  invalid_quantity=!is.finite(q)|q%%1!=0,negative_price=!is.na(p)&p<0,
  zero_price=!is.na(p)&p==0,invalid_price=!is.finite(p),within_sheet_duplicate_excess=within,
  cross_sheet_duplicate_excess=dupe&!within,exact_duplicate_excess=dupe,
  negative_quantity_without_cancel_prefix=!is.na(q)&q<0&!cancel,
  cancel_prefix_nonnegative_quantity=cancel&!is.na(q)&q>=0
)
stopifnot(!anyNA(flags))
cat("02 PASS | standardized and flagged ",nrow(flags)," rows\n",sep="")
