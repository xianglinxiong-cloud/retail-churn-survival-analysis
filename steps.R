new_analysis_session <- function(root = ".") {
  root <- normalizePath(root, mustWork = TRUE)
  pkgs <- c("data.table", "readxl", "digest", "R.utils", "survival")
  stopifnot(all(vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)))
  session <- new.env(parent = baseenv())
  imports <- list(
    data.table=c("as.data.table","copy","data.table","fifelse","fread","fsetequal","fwrite",
                 "rbindlist","set","setnames","setorder","setorderv","shift","uniqueN","%chin%"),
    readxl=c("excel_sheets","read_excel"), digest="digest",
    survival=c("Surv","survfit","survdiff"),
    stats=c("median","quantile","pchisq","setNames"),
    utils=c("head","packageVersion","write.csv")
  )
  for (package in names(imports)) {
    for (fun in imports[[package]]) session[[fun]] <- getExportedValue(package, fun)
  }
  session$root <- root
  session$workbook <- file.path(root,"data/raw/online_retail_II.xlsx")
  session$output_dir <- file.path(root,"results/step01")
  session$output02 <- file.path(root,"results/step02")
  session$out03 <- file.path(root,"results/step03")
  scripts <- c(
    "01_read_workbook.R","02_normalize_transactions.R","03_filter_transactions.R","04_save_transactions.R",
    "06_purchase_occasions.R","07_gap_summary.R","08_survival_endpoints.R",
    "09_validate_endpoints.R","10_calendar_split.R","11_first_purchase.R",
    "12_kaplan_meier.R","13_save_descriptive_tables.R"
  )
  position <- 1L
  run <- function(number, restart = FALSE) {
    if (restart) position <<- match(as.integer(number), as.integer(substr(scripts,1,2)))
    if (position > length(scripts) || !identical(as.integer(number),as.integer(substr(scripts[position],1,2))))
      stop("Run the current stage steps in sequence. See next_step().")
    source(file.path(root,"R",scripts[position]),local=session,encoding="UTF-8")
    position <<- position + 1L
    invisible(session)
  }
  list(data=session, run_next=run, next_step=function() if(position<=length(scripts)) scripts[position] else "complete")
}

# Each stage reads its predecessors from disk and protects existing stage outputs.
run_stage <- function(stage, root = ".") {
  root <- normalizePath(root, mustWork = TRUE)
  stopifnot(length(stage) == 1L, stage %in% 1:7)
  target <- file.path(root, "results", sprintf("step%02d", stage))
  if (file.exists(target)) stop("Stage output already exists: ", target)
  if (!dir.exists(dirname(target))) dir.create(dirname(target))
  pipeline <- new_analysis_session(root)
  if (stage <= 3L) {
    scripts <- list(c(1:4), c(6:9), c(10:13))[[stage]]
    for (number in scripts) pipeline$run_next(number, restart = number == scripts[1])
    return(invisible(pipeline$data))
  }
  files <- c("14_fit_m1.R", "15_fit_m2.R", "16_temporal_validation.R", "17_customer_analysis.R")
  runners <- c("run_m1", "run_m2", "run_oot", "run_business")
  stage_env <- new.env()
  sys.source(file.path(root, "R", files[stage - 3L]), envir = stage_env)
  get(runners[stage - 3L], envir = stage_env, inherits = FALSE)(root)
}

render_report <- function(root = ".") {
  plots <- new.env()
  sys.source(file.path(root, "R", "report_figures.R"), envir = plots)
  plots$save_report_figures(root)
}

run_pipeline <- function(root = ".") {
  for (i in 1:7) run_stage(i, root)
  render_report(root)
  invisible(NULL)
}
