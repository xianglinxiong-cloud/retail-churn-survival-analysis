run_m2 <- function(project_root) {
  root <- normalizePath(project_root,mustWork=TRUE)
  result <- file.path(root,"results","step05")
  if(file.exists(result))stop("results/step05 already exists. Existing outputs were preserved.")
  stopifnot(all(vapply(c("data.table","R.utils","survival","digest"),requireNamespace,logical(1),quietly=TRUE)))
  files <- c(lines="results/step01/data/processed/purchase_lines.csv.gz",
             cancel="results/step01/data/interim/cancellation_baskets.csv.gz",
             endpoints="results/step02/development_endpoints.csv.gz",
             occasions="results/step02/purchase_occasions_and_gaps.csv.gz")
  paths <- stats::setNames(file.path(root,files),names(files))
  if(!all(file.exists(paths)))stop("Missing prerequisite files: ",paste(files[!file.exists(paths)],collapse="; "))
  out <- tempfile(".step05-",tmpdir=dirname(result))
  stopifnot(dir.create(out))
  on.exit(if(dir.exists(out))unlink(out,recursive=TRUE))
  for(sub in c("tables","plot_data","figures","customer_examples"))stopifnot(dir.create(file.path(out,sub)))
  old_threads <- data.table::getDTthreads()
  data.table::setDTthreads(2L)
  on.exit(data.table::setDTthreads(old_threads),add=TRUE)
  m2 <- new.env(parent=environment())
  for(f in c("data.table","as.data.table","fread","fwrite","copy","set","setcolorder","setkey",
             "setnames","setorder","setorderv","rbindlist","uniqueN","nafill","fcase","fifelse",
             "fsetequal","CJ","shift","melt","%chin%"))
    m2[[f]] <- getExportedValue("data.table",f)
  for(f in c("Surv","coxph","coxph.control","cox.zph","basehaz"))m2[[f]] <- getExportedValue("survival",f)
  m2$code_dir <- file.path(root,"R","m2")
  modules <- c("features.R","intervals.R","model.R","diagnostics.R","figures.R")
  for(script in modules)source(file.path(m2$code_dir,script),local=m2,encoding="UTF-8")
  m2$save_m2_figures(file.path(out,"figures"))
  for(large in c("event_rows","extremes","lines","price","trades"))m2[[large]] <- NULL
  if(file.exists(result)||!file.rename(out,result))stop("Could not publish stage outputs.")
  m2$output <- result
  print(m2$sample_flow)
  print(m2$report_hr[,.(variable,period,reference,value,HR,lo,hi,p)])
  cat("15 PASS | M2: ",nrow(m2$fd)," fit rows, ",sum(m2$fd$event)," events, ",length(coef(m2$f)),
      " coefficients; saved ",result,"\n",sep="")
  invisible(m2)
}
