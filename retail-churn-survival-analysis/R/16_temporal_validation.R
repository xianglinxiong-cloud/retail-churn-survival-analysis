# A same-project entry from persisted, audited predecessor outputs.
run_oot <- function(project_root){
  root <- normalizePath(project_root,mustWork=TRUE)
  result <- file.path(root,"results","step06")
  if(file.exists(result))stop("results/step06 already exists. Existing outputs were preserved.")
  stopifnot(all(vapply(c("data.table","R.utils","survival","digest"),requireNamespace,logical(1),quietly=TRUE)))
  files <- c(lines="results/step01/data/processed/purchase_lines.csv.gz",
    occasions="results/step02/purchase_occasions_and_gaps.csv.gz",full="results/step02/full_cohort_endpoints.csv.gz",
    dev="results/step02/development_endpoints.csv.gz",m1="results/step04/M1_DEV.rds",
    intervals="results/step05/tables/m2_training_data.csv.gz",m2="results/step05/M2_DEV.rds")
  paths <- stats::setNames(file.path(root,files),names(files))
  if(!all(file.exists(paths)))stop("Missing prerequisite files: ",paste(files[!file.exists(paths)],collapse="; "))
  out <- tempfile(".step06-",tmpdir=dirname(result))
  stopifnot(dir.create(out),dir.create(file.path(out,"tables")),dir.create(file.path(out,"figures")))
  on.exit(if(dir.exists(out))unlink(out,recursive=TRUE))
  old_threads <- data.table::getDTthreads()
  data.table::setDTthreads(2L)
  on.exit(data.table::setDTthreads(old_threads),add=TRUE)
  state <- new.env(parent=environment())
  for(f in c("data.table","as.data.table","fread","fwrite","copy","set","setkey","setnames","setorder",
             "rbindlist","uniqueN","nafill","fcase","fifelse","shift","fsetequal","%chin%"))
    state[[f]] <- getExportedValue("data.table",f)
  state$basehaz <- survival::basehaz
  state$write <- function(x,name)data.table::fwrite(x,file.path(out,"tables",name),na="")
  state$near <- function(x,y,tol=1e-8)stopifnot(length(x)==length(y),
    identical(is.na(as.vector(x)),is.na(as.vector(y))),all(abs(x-y)<=tol*pmax(1,abs(y)),na.rm=TRUE))
  state$stamp <- function(...){cat(format(Sys.time(),tz="UTC"),"|",...,"\n");flush.console()}
  state$wall <- function()unname(proc.time()[3L])
  state$stage <- function(label,rows,start)state$stamp(label,rows,round(state$wall()-start,3))
  state$epoch <- function(t)as.numeric(as.POSIXct(t,tz="UTC"))
  state$utc <- function(t)as.POSIXct(t,origin="1970-01-01",tz="UTC")
  # Step05 helper definitions only; no fit is called.
  for(script in c("m2/engine.R","m2/price_index.R","oot/price_history.R"))
    source(file.path(root,"R",script),local=state,encoding="UTF-8")
  state$day30 <- 30*state$day
  evalq({
    m1 <- readRDS(paths[["m1"]]); fm1 <- m1$model; k <- m1$price_knots
    m2 <- readRDS(paths[["m2"]]); old <- m2$model
    d <- fread(paths[["intervals"]],colClasses=list(character="customer_id"))
    setorder(d,customer_id,start_s)
    stopifnot(identical(fm1$method,"efron"),identical(old$fit$method,"efron"),length(k)==3L,
      identical(m2$model_version,"m2_piecewise"),length(coef(old$fit))==28L,
      identical(d$interval_id,m2$original_interval_ids),median(d[event==1L,stop_s])==old$cut_s)
    # Use the stored knots and fitted centering constants.
    m1_design <- function(S,D,P)cbind(l_x1=log2(S),l_x2=log2(D),l_x3=log2(P),c_x3=as.numeric(rcs(log2(P),k)))
    score <- function(S,D,P,fit=fm1)drop(m1_design(S,D,P)%*%coef(fit))
    lp_at <- function(m,x,late=FALSE,center=FALSE){
      out <- rep(0,nrow(x))
      for(v in names(m$spec)){
        b <- basis(x[[v]],m$spec[[v]])
        if(v%in%m$varying)b <- cbind(b,b*late)
        out <- out+drop(b%*%coef(m$fit)[m$fit$assign[[v]]])
      }
      if(center)out-sum(m$fit$means*coef(m$fit)) else out
    }
  },state)
  for(script in c("features.R","predict.R","metrics.R","figures.R"))
    source(file.path(root,"R","oot",script),local=state,encoding="UTF-8")
  state$save_oot_figures(file.path(out,"figures"))
  for(large in c("trades","hist","pp","buy","pd","d","occasion"))state[[large]] <- NULL
  if(file.exists(result)||!file.rename(out,result))stop("Could not publish stage outputs.")
  state$output <- result
  print(state$flow)
  print(state$metrics[,.(scenario,horizon,model,AUC,Brier)])
  cat("16 PASS | frozen M1/M2 OOT and original IPCW metrics saved to ",result,"\n",sep="")
  invisible(state)
}
