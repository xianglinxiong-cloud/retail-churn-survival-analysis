stopifnot(file.exists(workbook),!file.exists(output_dir))
book_sha <- digest(workbook,algo="sha256",file=TRUE)
stopifnot(identical(book_sha,
  "bcbe73b35f5b7babf197fb0cb983a11f5d9ff929078d4aa53d171b1f2df2e980"))
sheets <- c("Year 2009-2010","Year 2010-2011")
stopifnot(identical(excel_sheets(workbook),sheets))
fields <- c("invoice","stock_code","description","quantity","invoice_date","unit_price","customer_id","country")
headers <- c("Invoice","StockCode","Description","Quantity","InvoiceDate","Price","Customer ID","Country")
type_spec <- c("text","text","text","numeric","date","numeric","text","text")
raw <- rbindlist(lapply(sheets, function(label) {
  d <- as.data.table(read_excel(workbook, sheet=label, col_types=type_spec, trim_ws=FALSE, na=""))
  stopifnot(identical(names(d),headers), nrow(d)>0L)
  setnames(d,fields)
  d[, `:=`(sheet=label, excel_row=seq_len(.N)+1L)]
  d
}))
cat("01 PASS | read", nrow(raw), "rows | SHA-256",book_sha,"\n")
