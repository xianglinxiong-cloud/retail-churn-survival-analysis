source(file.path(code_dir,"price_index.R"),local=environment(),encoding="UTF-8")
day <- 86400
day30 <- 30 * day
day90 <- 90 * day
as_epoch <- function(x) as.numeric(as.POSIXct(x, tz = "UTC"))
dev_start <- as_epoch("2009-12-01")
dev_end <- as_epoch("2011-01-01")
wall <- function() unname(proc.time()[["elapsed"]])
began <- wall()
stage <- function(label, rows, start) {
  cat(sprintf("[%s] %s | %s rows | %.3fs stage | %.3fs total\n",
              format(Sys.time(), tz = "UTC", usetz = TRUE), label, rows, wall() - start, wall() - began))
  flush.console()
}
near <- function(a, b, tol = 1e-8) {
  stopifnot(identical(is.na(a), is.na(b)))
  nz <- !is.na(a)
  stopifnot(all(abs(a[nz] - b[nz]) <= tol * pmax(1, abs(b[nz]))))
}
iso <- function(t) format(as.POSIXct(t, origin = "1970-01-01", tz = "UTC"),
                          "%Y-%m-%d %H:%M:%S", tz = "UTC")
save <- function(d, name, times = character()) {
  if (length(times)) {
    d <- copy(d)
    for (column in times) set(d, j = column, value = iso(d[[column]]))
  }
  fwrite(d, file.path(out, name), na = "")
}
cat(R.version.string, "| data.table", as.character(packageVersion("data.table")), "| UTC timestamps\n")

calc_price <- function(trades, evaluations, trace = FALSE) {
  start <- wall()
  index <- build_indices(copy(trades))
  ev <- copy(evaluations[, .(evaluation_id, customer_id, time)])
  setnames(ev, "time", "eval_time")
  ev[, lower := eval_time - day30]
  # Own window [t-30d,t] includes the just-completed checkout. Full market and
  # the customer's deduction from market are both [t-30d,t).
  owned <- index$customer_trades[ev, on = .(customer_id, time >= lower, time <= eval_time),
    .(evaluation_id = i.evaluation_id, customer_id = i.customer_id, eval_time = i.eval_time,
      lower = i.lower, purchase_time = x.time, stock_code = x.stock_code),
    allow.cartesian = TRUE, nomatch = NULL]
  stopifnot(all(owned$purchase_time >= owned$lower & owned$purchase_time <= owned$eval_time))
  s <- owned[, .(customer_sku_occasions = .N, purchased_at_t = any(purchase_time == eval_time)),
             by = .(evaluation_id, customer_id, eval_time, lower, stock_code)]
  if (trace) stage("Market support index and customer windows", nrow(s), start)
  start <- wall()
  market_high <- roll_rows(index$market, s, "stock_code", s$eval_time - 1)
  market_low <- roll_rows(index$market, s, "stock_code", s$lower - 1)
  own_keys <- c("customer_id", "stock_code")
  own_high <- roll_rows(index$own, s, own_keys, s$eval_time)
  own_high_before <- roll_rows(index$own, s, own_keys, s$eval_time - 1)
  own_low <- roll_rows(index$own, s, own_keys, s$lower - 1)
  s[, `:=`(
    customer_units = prefix_at(own_high, index$own$prefix_units) - prefix_at(own_low, index$own$prefix_units),
    customer_amount = prefix_at(own_high, index$own$prefix_amount) - prefix_at(own_low, index$own$prefix_amount),
    market_units = prefix_at(market_high, index$market$prefix_units) - prefix_at(market_low, index$market$prefix_units) -
      (prefix_at(own_high_before, index$own$prefix_units) - prefix_at(own_low, index$own$prefix_units)),
    market_amount = prefix_at(market_high, index$market$prefix_amount) - prefix_at(market_low, index$market$prefix_amount) -
      (prefix_at(own_high_before, index$own$prefix_amount) - prefix_at(own_low, index$own$prefix_amount)),
    prior_other_times = prefix_at(market_high, index$market$count) -
      prefix_at(own_high_before, index$own$exclusive_times),
    prior_other_customers = prefix_at(market_high, index$market$cum_buyers) - as.integer(own_high_before > 0L)
  )]
  stopifnot(all(s$customer_units > 0), all(s$customer_amount > 0), all(s$market_units >= 0),
            all(s$prior_other_times >= 0), all(s$prior_other_customers >= 0))
  near(s[market_units == 0, market_amount], rep(0, sum(s$market_units == 0)))
  s[market_units == 0, market_amount := 0]
  stopifnot(all(s[market_units > 0, market_amount] > 0))
  s[, `:=`(
    customer_mean = customer_amount / customer_units,
    reason = fcase(prior_other_times < 20 | prior_other_customers < 5, "cumulative_support_shortfall",
                   market_units == 0, "no_other_market_trade_in_30d", default = "matched"),
    market_last_time = fifelse(market_high > 0L, index$market$time[pmax(market_high, 1L)], NA_real_)
  )]
  stopifnot(all(s$market_last_time < s$eval_time, na.rm = TRUE))
  s[, market_reference_price := NA_real_]
  s[reason == "matched", market_reference_price := market_amount / market_units]
  s[, reference_amount := customer_units * market_reference_price]
  totals <- s[, {
    ok <- reason == "matched"
    .(window_SKUs = .N, matched_SKUs = sum(ok), window_units = sum(customer_units),
      matched_units = sum(customer_units[ok]), window_amount = sum(customer_amount),
      matched_amount = sum(customer_amount[ok]),
      reference_amount = if (any(ok)) sum(reference_amount[ok]) else NA_real_)
  }, by = evaluation_id]
  totals[, `:=`(sku_coverage = matched_SKUs / window_SKUs, unit_coverage = matched_units / window_units,
                amount_coverage = matched_amount / window_amount,
                comparable_actual_mean = fifelse(matched_units > 0, matched_amount / matched_units, NA_real_),
                trailing30_reference_mean = fifelse(matched_units > 0, reference_amount / matched_units, NA_real_),
                trailing30_premium = matched_amount / reference_amount - 1)]
  stopifnot(all(is.na(totals$trailing30_reference_mean) == (totals$matched_SKUs == 0)),
            all(is.na(totals$trailing30_premium) == (totals$matched_SKUs == 0)),
            all(totals$trailing30_reference_mean > 0, na.rm = TRUE),
            all(totals$trailing30_premium > -1, na.rm = TRUE))
  near(totals$comparable_actual_mean, totals$trailing30_reference_mean * (1 + totals$trailing30_premium))
  own_dates <- unique(owned[, .(evaluation_id, purchase_time)])
  if (trace) stage("strict market references and comparable customer prices", nrow(totals), start)
  list(sku = s, totals = totals, dates = own_dates)
}

history_stats <- function(x) {
  n <- seq_along(x)
  y <- log2(x)
  avg <- cumsum(x) / n
  denominator <- n * (as.double(n)^2 - 1) / 12
  slope <- (cumsum(n * y) - (n + 1) / 2 * cumsum(y)) / denominator
  slope[1L] <- NA_real_
  m <- 0
  m2 <- 0
  cv <- rep(NA_real_, length(n))
  for (j in n) {
    delta <- x[j] - m
    m <- m + delta / j
    m2 <- m2 + delta * (x[j] - m)
    if (j >= 2L) cv[j] <- sqrt(max(0, m2) / (j - 1L)) / avg[j]
  }
  list(avg, slope, cv)
}

dev_endpoint <- function(t, cutoff = dev_end) {
  next_time <- c(t[-1L], Inf)
  possible <- which(t + day90 < next_time & t + day90 < cutoff)
  if (length(possible)) c(end_time = t[possible[1L]] + day90, endpoint_event = 1) else
    c(end_time = cutoff, endpoint_event = 0)
}
start <- wall()
target <- dev_start + 100 * day
fixture <- rbindlist(list(
  data.table(customer_id = paste0("peer", rep(1:5, 4)), stock_code = "X",
             time = target + (-30:-11) * day, units = 1, spend = 10),
  data.table(customer_id = paste0("peer", rep(1:5, 4)), stock_code = "Y",
             time = target + (-30:-11) * day, units = 1, spend = 5),
  data.table(customer_id = paste0("peer", rep(1:5, 4)), stock_code = "OLD",
             time = target + (-50:-31) * day, units = 1, spend = 1),
  data.table(customer_id = paste0("peer", rep(1:5, length.out = 19)), stock_code = "FEW",
             time = target + (-30:-12) * day, units = 1, spend = 1),
  data.table(customer_id = "target", stock_code = c("X", "X", "Y", "OLD", "FEW", "X"),
             time = target + c(-30, 0, 0, -1, -1, 1) * day,
             units = c(2, 4, 3, 1, 1, 999), spend = c(22, 40, 12, 9, 7, 9999)),
  data.table(customer_id = "other_at_t", stock_code = c("X", "FEW"),
             time = target, units = 999, spend = 9999)
))
fixture_eval <- data.table(evaluation_id = 1L, customer_id = "target", time = target)
fp <- calc_price(fixture, fixture_eval)
stopifnot(fp$sku[stock_code == "X", customer_units] == 6, fp$sku[stock_code == "X", market_units] == 20,
          fp$sku[stock_code == "FEW", reason] == "cumulative_support_shortfall",
          fp$sku[stock_code == "OLD", reason] == "no_other_market_trade_in_30d",
          fp$sku[stock_code == "Y", customer_sku_occasions] == 1)
near(fp$totals$matched_amount, 74)
near(fp$totals$reference_amount, 75)
near(fp$totals$trailing30_reference_mean, 75 / 9)
near(fp$totals$trailing30_premium, 74 / 75 - 1)
fp_mut <- calc_price(fixture[time < target | (time == target & customer_id == "target")], fixture_eval)
stopifnot(isTRUE(all.equal(fp, fp_mut, check.attributes = FALSE)))
price_none <- calc_price(fixture[customer_id == "target"], fixture_eval)
stopifnot(is.na(price_none$totals$trailing30_reference_mean), is.na(price_none$totals$trailing30_premium))
stopifnot(dev_endpoint(c(target, target + day90), target + 200 * day)[1L] == target + 180 * day,
          dev_endpoint(target, target + day90)[2L] == 0L)
h <- history_stats(c(8, 16))
near(h[[2L]], c(NA_real_, 1))
near(h[[3L]][2L], sd(c(8, 16)) / 12)
stage("hand checks for price, trend, CV and 90-day boundaries", 1, start)

start <- wall()
lines <- fread(paths["lines"],select=c("customer_id","stock_code","invoice_date","quantity","line_spend_gbp"),
  colClasses=list(character=c("customer_id","stock_code")))
lines[, time:=as.numeric(invoice_date)]
lines <- lines[time>=dev_start & time<dev_end]
stopifnot(all(is.finite(lines$time)),all(lines$time==floor(lines$time)),
          all(lines$quantity>0 & lines$line_spend_gbp>0))
trades <- lines[,.(units=sum(as.double(quantity)),spend=sum(line_spend_gbp)),
                by=.(customer_id,stock_code,time)]
setorder(trades,customer_id,time,stock_code)
trades[, spend := units*(spend/units)]
stopifnot(!anyDuplicated(trades,by=c("customer_id","stock_code","time")))
buy <- trades[, .(basket_SKUs = .N, basket_units = sum(units), basket_amount = sum(spend)),
              by = .(customer_id, time)]
setorder(buy, customer_id, time)
buy[, evaluation_id := .I]
buy[, `:=`(origin = time[1L], purchase_count = seq_len(.N), gap_days = c(NA_real_, diff(time) / day),
          entry_sku_count = basket_SKUs[1L], entry_units_per_sku = basket_units[1L] / basket_SKUs[1L]),
    by = customer_id]
buy[, attained_days := (time - origin) / day]
endpoints <- buy[, {
  e <- dev_endpoint(time)
  .(origin = time[1L], end_time = unname(e[1L]), endpoint_event = as.integer(e[2L]),
    purchases_DEV = .N, pre_endpoint_purchases = sum(time < e[1L]))
}, by = customer_id]
buy <- endpoints[buy, on = .(customer_id, origin)]
stopifnot(!anyDuplicated(endpoints$customer_id), !anyNA(buy$end_time),
          all(buy$pre_endpoint_purchases >= 1L))
buy[, before_endpoint := time < end_time]
buy[, base_eligible_state := before_endpoint & purchase_count >= 2L]
stage("DEV checkout reconciliation and independent endpoint reconstruction", nrow(trades), start)

start <- wall()
buy[, c("history_mean_amount", "history_trend_amount", "history_cv_amount") := history_stats(basket_amount),
    by = customer_id]
buy[, c("history_mean_sku", "history_trend_sku", "history_cv_sku") := history_stats(as.double(basket_SKUs)),
    by = customer_id]
price <- calc_price(trades, buy, trace = TRUE)
buy <- price$totals[buy, on = "evaluation_id"]
stopifnot(!anyNA(buy$window_units),
          all(buy$window_units >= buy$basket_units), all(buy$amount_coverage >= 0 & buy$amount_coverage <= 1 + 1e-10))
for (column in c("history_trend_amount", "history_trend_sku", "history_cv_amount", "history_cv_sku")) {
  stopifnot(identical(is.na(buy[[column]]), buy$purchase_count == 1L))
}
all_vars <- c("entry_sku_count", "entry_units_per_sku", "purchase_count", "history_mean_amount",
              "history_mean_sku", "history_trend_amount", "history_trend_sku", "history_cv_amount",
              "history_cv_sku", "trailing30_reference_mean", "trailing30_premium")
buy[, covariates_complete := complete.cases(.SD), .SDcols = all_vars]
stopifnot(!anyDuplicated(buy, by = "evaluation_id"))
stage("purchase-time covariates", nrow(buy), start)
dev_saved <- fread(paths["endpoints"],colClasses=list(character="customer_id"))
occ_saved <- fread(paths["occasions"],select=c("customer_id","purchase_time"),
                   colClasses=list(character="customer_id"))
occ_saved[,time:=as.numeric(purchase_time)]
stopifnot(setequal(dev_saved$customer_id,endpoints$customer_id),
          fsetequal(occ_saved[time<dev_end,.(customer_id,time)],buy[,.(customer_id,time)]))
e <- dev_saved[match(endpoints$customer_id,customer_id)]
stopifnot(all(as.numeric(e$origin)==endpoints$origin),
          all(as.numeric(e$stop)==endpoints$end_time),
          all(as.integer(e$event)==endpoints$endpoint_event))
canc_raw <- fread(paths["cancel"],colClasses=list(character=c("customer_id","invoice")))
canc_raw[, time:=as.numeric(invoice_date)]
boundary <- unique(rbind(buy[,.(customer_id,start_time=time)],
                         canc_raw[time>=dev_start & time<dev_end,.(customer_id,start_time=time)]))
cache <- endpoints[boundary,on="customer_id",nomatch=NULL][start_time>=origin & start_time<end_time]
setorder(cache,customer_id,start_time)
cache[, stop_time:=shift(start_time,type="lead",fill=end_time[1L]),by=customer_id]
cache[, event:=as.integer(stop_time==end_time & endpoint_event==1L)]
checkout_index <- buy[,.(customer_id,time,occasions=purchase_count,id=evaluation_id)]
setkey(checkout_index,customer_id,time)
at <- roll_rows(checkout_index,cache,"customer_id",cache$start_time)
stopifnot(all(at>0L))
cache[, `:=`(occasions=checkout_index$occasions[at],recorded_purchase_time=checkout_index$time[at])]
stopifnot(all(cache$stop_time <= cache$end_time),
          all(cache[, .(ok = start_time[1L] == origin[1L] &
                       stop_time[.N] == end_time[1L] &
                       event[.N] == endpoint_event[1L] & sum(event) == endpoint_event[1L] &
                       all(head(stop_time, -1L) == tail(start_time, -1L))), by = customer_id]$ok),
          uniqueN(cache$customer_id) == nrow(endpoints))

risk <- cache[occasions >= 2L,
  .(customer_id, purchase_count = occasions, start_time, stop_time, event, recorded_purchase_time)]
risk[, interval_id := .I]
risk <- buy[risk, on = .(customer_id, purchase_count)]
setorderv(risk, c("customer_id", "start_time"))
stopifnot(!anyDuplicated(risk$interval_id),
          !anyNA(risk$evaluation_id), all(risk$base_eligible_state),
          all(risk$time == risk$recorded_purchase_time & risk$time <= risk$start_time),
          all(risk$time < risk$stop_time),
          all(risk[event == 1L, stop_time == end_time & endpoint_event == 1L]),
          all(risk[, .(ok = all(start_time < stop_time) & sum(event) <= 1L &
                     all(head(stop_time, -1L) == tail(start_time, -1L)) &
                     !any(head(event, -1L) == 1L) & purchase_count[1L] == 2L &
                     time[1L] == start_time[1L]), by = customer_id]$ok),
          setequal(unique(buy[base_eligible_state == TRUE, customer_id]), unique(risk$customer_id)),
          all(risk[, sum(event) == endpoint_event[1L], by = customer_id]$V1))
# Check the source state against a new chronological lookup, including
# nonpurchase interval cuts. Events are evaluated on (start, stop].
checkout_index <- buy[, .(customer_id, time, id = evaluation_id)]
setkey(checkout_index, customer_id, time)
idx <- roll_rows(checkout_index, risk, "customer_id", risk$start_time)
stopifnot(identical(checkout_index$id[idx], risk$evaluation_id))
events <- risk[event == 1L]
idx_event <- roll_rows(checkout_index, events, "customer_id", events$stop_time - 1)
stopifnot(identical(checkout_index$id[idx_event], events$evaluation_id),
          all(events$stop_time - events$time == day90))
risk[, `:=`(start = (start_time - origin) / day, stop = (stop_time - origin) / day,
             price_state_age_days_at_start = (start_time - time) / day)]
# No actual price state is rebuilt at a cancellation or carried from a future
# purchase. The explicit evaluation_id links repeated copies to one state.
stopifnot(all(risk[, .(n = uniqueN(trailing30_premium)), by = evaluation_id]$n == 1L))
entry <- risk[, .(entry_time = start_time[1L], entry_days = start[1L], n_intervals = .N,
                  ever_complete = any(covariates_complete), fully_complete = all(covariates_complete)),
              by = customer_id]
st <- sort(round(risk$start * day))
en <- sort(round(risk$stop * day))
risk_times <- risk[event == 1L, .(events = .N), by = .(attained_seconds = round(stop * day))]
setorder(risk_times, attained_seconds)
risk_times[, n_at_risk := findInterval(attained_seconds - 1, st) - findInterval(attained_seconds - 1, en)]
risk_times[, attained_days := attained_seconds / day]
stopifnot(all(risk_times$n_at_risk >= risk_times$events), sum(risk_times$events) == sum(risk$event),
          min(risk_times$attained_days) > 90)
stage("verified delayed entry, pre-event covariates and unchanged DEV endpoints", nrow(risk), start)
for(v in c("origin","time","end_time"))set(buy,j=v,value=as.POSIXct(buy[[v]],origin="1970-01-01",tz="UTC"))
for(v in c("origin","time","end_time","start_time","stop_time","recorded_purchase_time"))
  set(risk,j=v,value=as.POSIXct(risk[[v]],origin="1970-01-01",tz="UTC"))
for(v in c("origin","end_time"))set(endpoints,j=v,value=as.POSIXct(endpoints[[v]],origin="1970-01-01",tz="UTC"))
