evalq({
  stopifnot(exists("intervals02",inherits=FALSE))
  x <- intervals02$gap_days
  threshold02 <- data.table(metric=c("median_days","p90_days","strict_gt_60_pct","strict_gt_90_pct","strict_gt_120_pct"),
    value=c(median(x),unname(quantile(x,.9,type=7)),sapply(c(60,90,120),function(n)mean(x>n)*100)),
    denominator=length(x),
    sample="full workbook, observed adjacent distinct purchase timestamps")
  threshold_counts02 <- data.table(threshold=c(60,90,120),
    strictly_longer=sapply(c(60,90,120),function(n)sum(x>n)),
    exactly_equal=sapply(c(60,90,120),function(n)sum(x==n)),denominator=length(x))
  print(threshold02)
  cat("07 PASS | stage checks passed\n")
},step02)
