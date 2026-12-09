# Run from the repository root: Rscript --vanilla run_all.R [1-7|figures]
root <- normalizePath(".", mustWork = TRUE)
entry <- new.env()
source(file.path(root, "steps.R"), local = entry)
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L || any(!args %in% c(as.character(1:7), "figures")))
  stop("Usage: Rscript --vanilla run_all.R [1-7|figures]")
if (!length(args)) {
  entry$run_pipeline(root)
} else if (args == "figures") {
  entry$render_report(root)
} else {
  entry$run_stage(as.integer(args), root)
}
