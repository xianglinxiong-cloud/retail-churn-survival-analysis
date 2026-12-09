build_indices <- function(trades) {
  # One row per SKU and timestamp. A timestamp is lost when removing the target
  # customer only if they were the sole buyer of that SKU at that timestamp.
  by_time <- trades[, .(units = sum(units), amount = sum(spend), buyers = .N),
                    by = .(stock_code, time)]
  own <- trades[by_time, on = .(stock_code, time), buyers := i.buyers]
  setkey(own, customer_id, stock_code, time)
  own[, `:=`(prefix_units = cumsum(as.double(units)), prefix_amount = cumsum(spend),
             exclusive_times = cumsum(buyers == 1L), count = seq_len(.N)),
      by = .(customer_id, stock_code)]
  new_buyers <- own[count == 1L, .(new_buyers = .N), by = .(stock_code, time)]
  by_time[, new_buyers := 0L]
  by_time[new_buyers, on = .(stock_code, time), new_buyers := i.new_buyers]
  setkey(by_time, stock_code, time)
  by_time[, `:=`(prefix_units = cumsum(units), prefix_amount = cumsum(amount),
                  cum_buyers = cumsum(new_buyers), count = seq_len(.N)), by = stock_code]
  customer_trades <- trades[, .(customer_id, time, stock_code)]
  setkey(customer_trades, customer_id, time)
  list(market = by_time, own = own, customer_trades = customer_trades)
}

# At integer-second timestamps, roll to t-1 and t-30d-1, then subtract the
# two prefix sums. This includes the exact lower boundary and excludes t.
roll_rows <- function(index, candidates, keys, time) {
  # Explicitly name range lookup columns to preserve the index's group keys.
  query <- candidates[, ..keys]
  query[, cutoff_time := time]
  matched <- index[query, on = c(keys, "time==cutoff_time"), roll = Inf, which = TRUE]
  nafill(matched, fill = 0L)
}
prefix_at <- function(rows, prefix) c(0, prefix)[rows + 1L]

