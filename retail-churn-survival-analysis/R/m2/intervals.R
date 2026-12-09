dev_end <- as.POSIXct("2011-01-01 00:00:00", tz = "UTC")
day <- 86400
wall <- function() unname(proc.time()[["elapsed"]])
began <- wall()
step <- function(label, count, started) {
  cat(sprintf("[%s] %s | %s | %.3fs stage | %.3fs total\n", format(Sys.time(), tz = "UTC", usetz = TRUE),
              label, format(count, big.mark = ",", trim = TRUE), wall() - started, wall() - began))
  flush.console()
}
save <- function(d, file) {
  fwrite(d, file.path(out, file), na = "", dateTimeAs = "ISO")
}
near <- function(a, b, tol = 1e-9) {
  stopifnot(identical(is.na(a), is.na(b)))
  valid <- !is.na(a)
  stopifnot(all(abs(a[valid] - b[valid]) <= tol * pmax(1, abs(b[valid]))))
}
equal_or_na <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
seconds_between <- function(a, b) as.numeric(difftime(a, b, units = "secs"))
as_utc <- function(x) as.POSIXct(x, origin = "1970-01-01", tz = "UTC")
definition <- c(Z1 = "entry_sku_count", Z2 = "entry_units_per_sku", X1 = "purchase_count",
                X2 = "history_mean_amount", X3 = "history_mean_sku", X4 = "history_trend_amount",
                X5 = "history_trend_sku", X6 = "history_cv_amount", X7 = "history_cv_sku",
                X8 = "trailing30_reference_mean", X9 = "trailing30_premium")
vars <- names(definition)
fixed <- c("Z1", "Z2")
dynamic <- setdiff(vars, fixed)
prices <- c("X8", "X9")
price_raw <- c("X8_raw", "X9_raw")
nonprice <- setdiff(vars, prices)
cat(R.version.string, "| data.table", as.character(packageVersion("data.table")), "| UTC\n")

start <- wall()
base <- risk
setnames(buy, unname(definition), vars)
setnames(base, unname(definition), vars)
setnames(base, "covariates_complete", "complete_before_LOCF")
stopifnot(all(complete.cases(base[, ..nonprice])),
          all(vapply(c(vars), function(v) all(is.finite(buy[[v]][!is.na(buy[[v]])])), logical(1))),
          identical(is.na(buy$X8), is.na(buy$X9)), identical(is.na(base$X8), is.na(base$X9)))
setorder(base, customer_id, start_time)
active <- copy(buy[before_endpoint == TRUE])
setorder(active, customer_id, time)
setnames(active, prices, price_raw)
# Roll the observed-state index forward for each customer. The source lookup
# retrieves the original pair from the source checkout, never a filled pair.
active[, latest_position := nafill(fifelse(is.finite(X8_raw) & is.finite(X9_raw), .I, NA_integer_), type = "locf"),
       by = customer_id]
position <- active$latest_position
active[, `:=`(X8 = X8_raw[position], X9 = X9_raw[position],
              price_source_evaluation_id = evaluation_id[position], price_source_time = time[position],
              price_source_customer_id = customer_id[position],
              X8_locf = is.na(X8_raw) & !is.na(position), X9_locf = is.na(X9_raw) & !is.na(position))]
active[, `:=`(price_source_lag_seconds = seconds_between(time, price_source_time),
              price_status = fcase(X8_locf, "LOCF", is.na(X8), "no_prior_price", default = "observed"))]
active[, price_source_lag_days := price_source_lag_seconds / day]
stopifnot(identical(active$X8_locf, active$X9_locf), identical(is.na(active$X8), is.na(active$X9)),
          all(active[!is.na(latest_position), customer_id == price_source_customer_id & price_source_time <= time]),
          all(active[X8_locf == TRUE, price_source_lag_seconds > 0]),
          all(active[price_status == "observed", price_source_lag_seconds == 0]),
          all(is.finite(active$X8_raw[position[!is.na(position)]])),
          all(is.finite(active$X9_raw[position[!is.na(position)]])))
# Independently verify the selected raw source with a keyed time lookup.
valid_raw <- active[is.finite(X8_raw), .(customer_id, time, source_id = evaluation_id)]
setkey(valid_raw, customer_id, time)
lookup <- valid_raw[active, on = .(customer_id, time), roll = Inf, x.source_id]
stopifnot(identical(lookup, active$price_source_evaluation_id))
keys <- match(base$evaluation_id, active$evaluation_id)
stopifnot(!anyNA(keys), identical(base$customer_id, active$customer_id[keys]),
          identical(base$time, active$time[keys]))
for (v in nonprice) near(base[[v]], active[[v]][keys])
near(base$X8, active$X8_raw[keys])
near(base$X9, active$X9_raw[keys])
setnames(base, prices, price_raw)
for (v in c(prices, "price_source_evaluation_id", "price_source_time", "price_source_lag_seconds",
            "price_source_lag_days", "X8_locf", "X9_locf", "price_status")) set(base, j = v, value = active[[v]][keys])
base[, price_source_age_at_interval_start_days := seconds_between(start_time, price_source_time) / day]
base[, price_source_age_at_interval_stop_days := seconds_between(stop_time, price_source_time) / day]
base[, missing_before := is.na(X8_raw) | is.na(X9_raw)]
base[, missing_after := !complete.cases(.SD), .SDcols = vars]
base[, `:=`(start_s = round(start * day), stop_s = round(stop * day))]
elig <- base[, .(intervals = .N, event = sum(event), missing_before_intervals = sum(missing_before),
                 filled_intervals = sum(X8_locf), missing_after_intervals = sum(missing_after),
                 missing_after_events = sum(event[missing_after]),
                 first_start = start_time[1L], last_stop = stop_time[.N],
                 earliest_unresolved = if (any(missing_after)) min(time[missing_after]) else as_utc(NA_real_)),
             by = customer_id]
elig[, retained := missing_after_intervals == 0L]
elig[, exclusion_reason := fifelse(retained, NA_character_, "no_prior_valid_price_pair_for_at_least_one_base_interval")]
base <- elig[, .(customer_id, retained)][base, on = "customer_id"]
setorder(base, customer_id, start_s)
final <- base[retained == TRUE]
dropped <- elig[retained == FALSE]
# Paired LOCF can leave only a leading unresolved block; the exclusion is knowable at entry.
stopifnot(all(base[, retained[1L] == !missing_after[1L],by=customer_id]$V1))
stopifnot(all(complete.cases(final[, ..vars])),
          setequal(base[retained == FALSE, customer_id], dropped$customer_id),
          identical(final$interval_id, base[retained == TRUE, interval_id]),
          all(base[, .(decision = uniqueN(retained)), by = customer_id]$decision == 1L),
          nrow(base) == nrow(final) + sum(dropped$intervals),
          sum(base$event) == sum(final$event) + sum(dropped$event))
step("LOCF source chronology and whole-customer decisions", nrow(base), start)

start <- wall()
stage_rows <- function(label, ids, d) {
  b <- d[customer_id %chin% ids]
  data.table(stage = label, customers = length(ids), events = sum(b$event),
             censored = length(ids) - sum(b$event), risk_intervals = nrow(b))
}
sample_flow <- rbindlist(list(
  data.table(stage = "DEV_all_customers", customers = nrow(endpoints), events = sum(endpoints$endpoint_event),
             censored = sum(endpoints$endpoint_event == 0L), risk_intervals = NA_integer_),
  stage_rows("base_eligible_two_checkouts", elig$customer_id, base),
  stage_rows("base_missing_before_LOCF", elig[missing_before_intervals > 0L, customer_id], base),
  stage_rows("base_no_missing_before_LOCF", elig[missing_before_intervals == 0L, customer_id], base),
  stage_rows("all_missing_resolved_by_LOCF", elig[missing_before_intervals > 0L & retained, customer_id], base),
  stage_rows("excluded_missing_after_LOCF", dropped$customer_id, base),
  stage_rows("final_retained", elig[retained == TRUE, customer_id], final)))
miss_table <- rbindlist(lapply(list(before_LOCF = base, after_LOCF_before_exclusion = base, final_sample = final),
  function(d) data.table(symbol = vars, rows = nrow(d), missing = vapply(vars, function(v) sum(is.na(d[[v]])), integer(1)))),
  use.names = TRUE, idcol = "population")
before <- miss_table$population == "before_LOCF"
miss_table[before & symbol == "X8", missing := sum(is.na(base$X8_raw))]
miss_table[before & symbol == "X9", missing := sum(is.na(base$X9_raw))]
miss_table[, `:=`(available = rows - missing, missing_fraction = missing / rows)]
locf_rows <- base[missing_before == TRUE, .(customer_id, interval_id, evaluation_id, checkout_time = time,
  start_time, stop_time, event, X8_raw, X9_raw, X8, X9, X8_locf, X9_locf,
  price_source_evaluation_id, price_source_time, price_source_lag_seconds, price_source_lag_days,
  price_source_age_at_interval_start_days, price_source_age_at_interval_stop_days, price_status, retained)]
locf_rows[, source_predates_entry := !is.na(price_source_time) &
            price_source_time < elig$first_start[match(customer_id, elig$customer_id)]]
locf_points <- locf_rows[, .(customer_id = customer_id[1L], checkout_time = checkout_time[1L],
  X8_raw = X8_raw[1L], X9_raw = X9_raw[1L], X8 = X8[1L], X9 = X9[1L],
  price_source_evaluation_id = price_source_evaluation_id[1L], price_source_time = price_source_time[1L],
  source_lag_days = price_source_lag_days[1L], source_lag_seconds = price_source_lag_seconds[1L],
  source_predates_entry = source_predates_entry[1L], risk_intervals = .N, event_intervals = sum(event),
  filled = X8_locf[1L], retained = retained[1L], price_status = price_status[1L]), by = evaluation_id]
locf_summary <- locf_points[, .(customers = uniqueN(customer_id), update_points = .N,
                               risk_intervals = sum(risk_intervals), event_intervals = sum(event_intervals)),
                            by = .(price_status, source_predates_entry, retained)]
lag_stats <- function(x, unit) {
  p <- quantile(x, c(0, .01, .05, .25, .5, .75, .95, .99, 1), names = FALSE)
  data.table(weight = unit, n = length(x), mean = mean(x), sd = sd(x), min = p[1], p01 = p[2], p05 = p[3],
             p25 = p[4], p50 = p[5], p75 = p[6], p95 = p[7], p99 = p[8], max = p[9])
}
lags <- rbind(lag_stats(locf_points[filled == TRUE, source_lag_days], "one_per_checkout"),
              lag_stats(locf_rows[X8_locf == TRUE, price_source_lag_days], "one_per_affected_interval"))
step("sample flow, affected checkout and interval records", nrow(locf_rows), start)

start <- wall()
risk_check <- function(d, label) {
  flags <- d[, .(
    nonpositive = sum(stop_s <= start_s),
    gap = sum(tail(start_s, -1L) > head(stop_s, -1L)),
    overlap = sum(tail(start_s, -1L) < head(stop_s, -1L)),
    multiple_events = sum(event) > 1L,
    interval_after_event_or_censor = any(head(event, -1L) == 1L) || any(stop_time > end_time),
    final_endpoint_mismatch = stop_time[.N] != end_time[1L] || sum(event) != endpoint_event[1L],
    before_day90_event = sum(event == 1L & stop_s < 90 * day),
    entry_mismatch = X1[1L] != 2L || time[1L] != start_time[1L] ||
      start_time[1L] >= end_time[1L],
    age_origin_mismatch = any(start_s != seconds_between(start_time, origin) |
                              stop_s != seconds_between(stop_time, origin)),
    state_after_start = any(time > start_time),
    event_state_not_prior = any(event == 1L & time >= stop_time),
    source_after_state = any(!is.na(price_source_time) & price_source_time > time),
    filled_source_not_strictly_prior = any(X8_locf & (is.na(price_source_time) | price_source_time >= time))),
    by = customer_id]
  sums <- flags[, lapply(.SD, sum), .SDcols = setdiff(names(flags), "customer_id")]
  stopifnot(all(unlist(sums) == 0))
  data.table(population = label, check = names(sums), violations = as.integer(unlist(sums)), status = "PASS")
}
checks <- rbind(risk_check(base, "base"), risk_check(final, "final"))
# Compare adjacent rows at every inherited internal cut. Event at the cut is
# the left row's event under (start, stop]; the right row may fail later.
next_state <- base[, c(list(next_interval_id = interval_id, cut_time = start_time, next_stop = stop_time,
                             next_event = event, next_state_time = time, right_evaluation_id = evaluation_id,
                             cut_age_days = start, retained = retained), as.list(.SD)), by = customer_id,
                   .SDcols = c(vars, price_raw, "price_source_evaluation_id")]
setnames(next_state, c(vars, price_raw, "price_source_evaluation_id"),
         paste0(c(vars, price_raw, "price_source_evaluation_id"), "_right"))
prior <- base[, c(list(prev_interval_id = interval_id, cut_time = stop_time, previous_event = event,
                        left_evaluation_id = evaluation_id), as.list(.SD)), by = customer_id,
              .SDcols = c(vars, price_raw, "price_source_evaluation_id")]
setnames(prior, c(vars, price_raw, "price_source_evaluation_id"),
         paste0(c(vars, price_raw, "price_source_evaluation_id"), "_left"))
cuts <- prior[next_state, on = .(customer_id, cut_time), nomatch = NULL]
same <- function(table, columns) Reduce(`&`, lapply(columns, function(v) {
  equal_or_na(table[[paste0(v, "_left")]], table[[paste0(v, "_right")]])
}))
canc <- canc_raw
canc <- canc[invoice_date < dev_end & invoice_date >= as_utc("2009-12-01")]
cancel_map <- canc[, .(cancellation_invoices = paste(sort(unique(invoice)), collapse = "|"),
                       n_cancellation_invoices = uniqueN(invoice)), by = .(customer_id, cut_time = invoice_date)]
split <- copy(cuts[cut_time != next_state_time])
split <- cancel_map[split, on = .(customer_id, cut_time)]
split[, `:=`(cut_source = fifelse(!is.na(cancellation_invoices), "recorded_cancellation", "unclassified"),
             changed_11 = !same(split, vars), changed_raw_prices = !same(split, price_raw),
             changed_price_source = !same(split, "price_source_evaluation_id"),
             changed_purchase_state = left_evaluation_id != right_evaluation_id,
             base_risk_left = TRUE, base_risk_right = TRUE,
             final_risk_left = retained, final_risk_right = retained,
             event_at_cut = previous_event,
             event_at_later_right_end = next_event,
             risk_eligibility_changed = FALSE)]
split[, adjacent_interval_end_event_labels_differ := previous_event != next_event]
stopifnot(all(split$cut_source == "recorded_cancellation"),
          !any(split$changed_11 | split$changed_raw_prices | split$changed_price_source |
                split$changed_purchase_state | split$risk_eligibility_changed),
          all(split$event_at_cut == 0L))
split_summary <- rbindlist(lapply(list(base = split, final = split[retained == TRUE]), function(d) {
  d[, .(cuts = .N, customers = uniqueN(customer_id), cancellation_invoices = sum(n_cancellation_invoices),
         changed_11 = sum(changed_11), changed_price_source = sum(changed_price_source),
         changed_risk_eligibility = sum(risk_eligibility_changed), events_at_cut = sum(event_at_cut),
         subsequent_interval_ends_in_event = sum(event_at_later_right_end)), by = cut_source]
}), idcol = "population")
cut_case <- split[customer_id == "12480" & abs(cut_age_days - 84.9277777777778) < 1e-8]
stopifnot(nrow(cut_case) == 1L, cut_case$cancellation_invoices == "C526803", cut_case$retained)
step("interval, outcome, and cancellation-cut audit", nrow(split), start)

start <- wall()
# Tie policy for audit distributions is one customer per distinct attained
# failure age, even when multiple events are tied at that age.
event_grid <- function(d) {
  times <- d[event == 1L, .(n_events = .N), by = .(event_age_s = stop_s)]
  setorder(times, event_age_s)
  times[, `:=`(event_age_days = event_age_s / day, event_time_id = .I)]
  times[, risk_n := findInterval(event_age_s - 1, sort(d$start_s)) -
      findInterval(event_age_s - 1, sort(d$stop_s))]
  times
}
g0 <- event_grid(base)
g <- event_grid(final)
event_rows <- final[g, on = .(start_s < event_age_s, stop_s >= event_age_s), nomatch = NULL,
  allow.cartesian = TRUE,
  c(list(customer_id = x.customer_id, interval_id = x.interval_id, evaluation_id = x.evaluation_id,
         event_time_id = i.event_time_id, event_age_s = i.event_age_s, event_age_days = i.event_age_days,
         n_events_at_age = i.n_events, event_at_age = event == 1L & x.stop_s == i.event_age_s), as.list(.SD)),
  .SDcols = dynamic]
event_check <- event_rows[, .(n = .N, events = sum(event_at_age)), by = event_time_id]
stopifnot(!anyDuplicated(event_rows, by = c("event_time_id", "customer_id")),
          nrow(event_rows) == sum(g$risk_n), sum(event_rows$event_at_age) == sum(final$event),
          all(g[event_check, on = "event_time_id", risk_n == i.n & n_events == i.events]))
step("event risk-set membership at distinct failure ages", nrow(event_rows), start)

start <- wall()
static_data <- final[, .SD[1L], by = customer_id, .SDcols = fixed]
purchase_data <- unique(final[, c("customer_id", "evaluation_id", "time", dynamic, "X8_locf"), with = FALSE],
                        by = "evaluation_id")
stopifnot(all(final[, .(ok = uniqueN(Z1) == 1L & uniqueN(Z2) == 1L), by = customer_id]$ok))
describe <- function(d, columns, scope) rbindlist(lapply(columns, function(v) {
  raw <- d[[v]]
  z <- raw[is.finite(raw)]
  qt <- quantile(z, c(0, .01, .05, .25, .5, .75, .95, .99, 1), names = FALSE)
  f <- 1.5 * (qt[6L] - qt[4L])
  data.table(scope = scope, variable = v, total = length(raw), available = length(z),
             missing = sum(is.na(raw)), nonfinite = sum(!is.finite(raw) & !is.na(raw)),
             min = qt[1], p01 = qt[2], p05 = qt[3], p25 = qt[4], p50 = qt[5], p75 = qt[6],
             p95 = qt[7], p99 = qt[8], max = qt[9], mean = mean(z), sd = sd(z),
             zero_fraction = mean(z == 0), negative_fraction = mean(z < 0),
             lower_fence = qt[4L] - f, upper_fence = qt[6L] + f,
             flagged = sum(z < qt[4L] - f | z > qt[6L] + f))
}))
fixed_scope <- "one_per_customer"
update_scope <- "one_per_eligible_purchase_update"
event_scope <- "one_per_customer_per_distinct_event_age"
dist <- rbind(describe(static_data, fixed, fixed_scope), describe(purchase_data, dynamic, update_scope),
              describe(event_rows, dynamic, event_scope))
flag_rows <- function(d, columns, scope_label, keys) rbindlist(lapply(columns, function(v) {
  fence <- dist[variable == v & scope == scope_label]
  stopifnot(nrow(fence) == 1L)
  raw <- d[[v]]
  flag <- fcase(is.nan(raw), "NaN", is.infinite(raw), "infinite",
                is.finite(raw) & raw < fence$lower_fence, "below_Tukey_fence",
                is.finite(raw) & raw > fence$upper_fence, "above_Tukey_fence", default = NA_character_)
  k <- which(!is.na(flag))
  ans <- copy(d[k, ..keys])
  ans[, `:=`(scope = scope_label, variable = v, value = raw[k], flag = flag[k])]
  ans
}))
extremes <- rbindlist(list(flag_rows(static_data, fixed, fixed_scope, "customer_id"),
  flag_rows(purchase_data, dynamic, update_scope, c("customer_id", "evaluation_id", "time")),
  flag_rows(event_rows, dynamic, event_scope, c("customer_id", "evaluation_id", "interval_id", "event_time_id"))), fill = TRUE)
stopifnot(all(dist$missing == 0L & dist$nonfinite == 0L), nrow(extremes) == sum(dist$flagged))
step("scale-preserving distribution and outlier diagnostics", nrow(dist), start)
start <- wall()
ids <- c("12370", "12480", "18154")
reference_event <- final[customer_id == "12370" & event == 1L]
stopifnot(nrow(reference_event) == 1L, all(ids %chin% final$customer_id))
reference_age <- reference_event$stop_s
reference_calendar <- reference_event$stop_time
case_outcome <- endpoints[customer_id %chin% ids]
case_outcome[, final_model := customer_id %chin% final$customer_id]
case_outcome[, `:=`(endpoint_age_days = seconds_between(end_time, origin) / day,
                    first_model_start = elig$first_start[match(customer_id, elig$customer_id)])]
case_keys <- case_outcome[, .(customer_id, origin, end_time, endpoint_event, first_model_start)]
case_keys <- rbind(copy(case_keys)[, `:=`(clock = "Cox_attained_age", anchor_time_for_customer = origin + reference_age)],
                   copy(case_keys)[, `:=`(clock = "same_calendar_timestamp", anchor_time_for_customer = reference_calendar)])
case_keys[, `:=`(age_days_at_anchor = seconds_between(anchor_time_for_customer, origin) / day,
  reference_event_time_of_12370 = reference_calendar, reference_event_age_days_of_12370 = reference_age / day)]
reference_rows <- copy(final[customer_id %chin% ids])
case_status <- reference_rows[case_keys,
  on = .(customer_id, start_time < anchor_time_for_customer, stop_time >= anchor_time_for_customer),
  c(list(customer_id = i.customer_id, clock = i.clock, origin = i.origin, end_time = i.end_time,
    endpoint_event = i.endpoint_event, entry_time = i.first_model_start,
    anchor_time_for_customer = i.anchor_time_for_customer, anchor_age_days = i.age_days_at_anchor,
    reference_event_time_of_12370 = i.reference_event_time_of_12370,
    reference_event_age_days_of_12370 = i.reference_event_age_days_of_12370,
    interval_id = x.interval_id, evaluation_id = x.evaluation_id,
    state_purchase_time = x.time, interval_start_time = x.start_time, interval_stop_time = x.stop_time,
    event_at_anchor = !is.na(x.event) & x.event == 1L & x.stop_time == i.anchor_time_for_customer), as.list(.SD)),
  .SDcols = c(vars, price_raw, "X8_locf", "X9_locf", "price_source_time", "price_source_evaluation_id",
              "price_source_lag_days", "price_status")]
case_status[, in_risk_set := !is.na(interval_id)]
case_status[, risk_status := fcase(in_risk_set, "at_risk", anchor_time_for_customer < origin, "not_yet_observed",
  anchor_time_for_customer <= entry_time, "delayed_entry_not_active",
  anchor_time_for_customer > end_time, "after_endpoint", default = "other")]
stopifnot(nrow(case_status) == 6L, all(case_status[clock == "Cox_attained_age", in_risk_set]),
          identical(case_status[event_at_anchor == TRUE, customer_id], rep("12370", 2L)))
# A clean full timeline distinguishes observed items after first inactivity.
case_buy <- copy(buy[customer_id %chin% ids])
setnames(case_buy, prices, price_raw)
case_keys_buy <- match(case_buy$evaluation_id, active$evaluation_id)
for (v in c(prices, "X8_locf", "X9_locf", "price_source_time", "price_source_evaluation_id", "price_status",
            "price_source_lag_days")) set(case_buy, j = v, value = active[[v]][case_keys_buy])
case_buy[before_endpoint == FALSE, price_status := "post_event_reactivation_not_used"]
case_buy[, in_final_interval_state := evaluation_id %in% final$evaluation_id]
case_buy[, `:=`(expanding_start = origin, expanding_end = time, nominal_30d_start = time - 30 * day,
                 nominal_30d_end = time, used_price_window_start = price_source_time - 30 * day,
                 used_price_window_end = price_source_time)]
case_cut <- split[customer_id %chin% ids]
timeline <- rbindlist(list(
  case_buy[, .(customer_id, stamp = time, item = fifelse(before_endpoint, "purchase", "post_event_reactivation"),
               evaluation_id, purchase_number = X1, amount = basket_amount, units = basket_units, SKUs = basket_SKUs)],
  canc[customer_id %chin% ids, .(customer_id, stamp = invoice_date, item = "recorded_cancel", invoice)],
  case_outcome[, .(customer_id, stamp = end_time, item = fifelse(endpoint_event == 1L, "first_event", "DEV_censor"))],
  case_status[clock == "Cox_attained_age", .(customer_id, stamp = anchor_time_for_customer, item = "attained_anchor")]),
  fill = TRUE)
timeline[, days_from_first_purchase := seconds_between(stamp, case_outcome$origin[match(customer_id, case_outcome$customer_id)]) / day]
setorder(timeline, customer_id, stamp, item)
main_snap <- case_status[clock == "Cox_attained_age"]
case_history <- rbindlist(lapply(seq_len(nrow(main_snap)), function(i) {
  j <- main_snap[i]
  d <- copy(case_buy[customer_id == j$customer_id & time <= j$state_purchase_time])
  d[, .(customer_id, source_purchase_number = X1, source_purchase_at = time, source_evaluation_id = evaluation_id,
        basket_SKUs, basket_units, basket_amount, used_for_state_evaluation = j$evaluation_id,
        in_accumulation = TRUE,
        in_nominal_30d = time >= j$state_purchase_time - 30 * day,
        in_effective_price_30d = time >= j$price_source_time - 30 * day & time <= j$price_source_time)]
}))
case_buy_source <- trades[,.(customer_id,stock_code,invoice_date=as_utc(time),units,realized=spend/units)]
case_buy_source <- case_buy_source[customer_id %chin% ids]
case_buy_source <- case_buy[, .(customer_id, time, evaluation_id, before_endpoint)][case_buy_source,
  on = .(customer_id, time = invoice_date), nomatch = NULL]
case_buy_source[, amount := units * realized]
case_prices <- copy(price$sku)
case_prices <- case_prices[evaluation_id %in% c(main_snap$evaluation_id, main_snap$price_source_evaluation_id)]
case_prices <- main_snap[, .(customer_id, nominal_evaluation = evaluation_id,
                             effective_price_evaluation = price_source_evaluation_id)][case_prices,
  on = "customer_id", nomatch = NULL]
case_prices[, `:=`(used_price_state = evaluation_id == effective_price_evaluation,
                    is_nominal_state = evaluation_id == nominal_evaluation)]
case_compare <- main_snap[, .(customer_id, evaluation_id, state_purchase_time, X8_raw, X9_raw, X8, X9,
                              LOCF_changed_price = X8_locf | X9_locf, in_final_risk_set = in_risk_set)]
case_compare[, `:=`(base_had_same_state = evaluation_id %in% base$evaluation_id,
                    external_original_example_available = FALSE)]
stopifnot(all(case_compare$base_had_same_state), all(case_history[, .N, by = customer_id]$N == main_snap$X1),
          all(case_history[, .(safe = all(source_purchase_at <= main_snap$state_purchase_time[
            match(customer_id[1L], main_snap$customer_id)])), by = customer_id]$safe))
for (i in seq_len(nrow(main_snap))) {
  j <- main_snap[i]
  h <- case_history[customer_id == j$customer_id]
  near(mean(h$basket_amount), j$X2)
  near(mean(h$basket_SKUs), j$X3)
  s <- case_prices[customer_id == j$customer_id & used_price_state & reason == "matched"]
  near(sum(s$reference_amount) / sum(s$customer_units), j$X8)
  near(sum(s$customer_amount) / sum(s$reference_amount) - 1, j$X9)
  near(sum(h[in_effective_price_30d == TRUE, basket_units]), sum(case_prices[
    customer_id == j$customer_id & used_price_state, customer_units]))
}
step("three customer timelines and clock-specific example data", nrow(case_status), start)
start <- wall()
save(final, "tables/m2_training_data.csv.gz")
save(base[retained == FALSE], "excluded_customer_intervals.csv.gz")
save(sample_flow, "sample_flow.csv")
save(elig, "base_customer_interval_summary.csv")
save(dropped, "excluded_customers.csv")
save(miss_table, "locf_missingness.csv")
save(locf_rows, "locf_interval_details.csv")
save(locf_points, "locf_purchase_details.csv")
save(locf_summary, "locf_summary.csv")
save(lags, "locf_source_age_days.csv")
save(checks, "interval_checks.csv")
save(split, "non_purchase_split_details.csv.gz")
save(split_summary, "non_purchase_split_summary.csv")
save(cut_case, "customer_12480_extra_split.csv")
save(g, "final_event_risk_set_summary.csv")
save(dist, "covariate_summary.csv")
save(static_data, "distribution_fixed_covariates.csv")
save(purchase_data, "distribution_purchase_updates.csv.gz")
save(event_rows, "distribution_event_risk_sets.csv.gz")
save(extremes, "extreme_covariate_values.csv.gz")
save(case_outcome, "customer_examples/customer_outcomes_and_entry.csv")
save(case_status, "customer_examples/anchor_risk_set_covariates.csv")
save(case_buy, "customer_examples/customer_purchase_covariates.csv")
save(timeline, "customer_examples/customer_timelines.csv")
save(case_history, "customer_examples/anchor_purchase_windows.csv")
save(case_prices, "customer_examples/anchor_price_skus.csv")
save(case_buy_source, "customer_examples/customer_purchase_skus.csv")
save(case_cut, "customer_examples/non_purchase_splits.csv")
save(reference_rows, "customer_examples/customer_final_intervals.csv")
save(case_compare, "customer_examples/check_price_states.csv")
step("generated modeling rows and original anchor cases",nrow(final),start)
