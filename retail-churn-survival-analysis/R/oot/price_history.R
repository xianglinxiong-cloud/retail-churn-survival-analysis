calc_price <- function(trades, evaluations, trace = FALSE) {
    start <- wall()
    index <- build_indices(copy(trades))
    ev <- copy(evaluations[, .(evaluation_id, customer_id, time)])
    setnames(ev, "time", "eval_time")
    ev[, `:=`(lower, eval_time - day30)]
    owned <- index$customer_trades[ev, on = .(customer_id, time >= lower, time <= eval_time), .(evaluation_id = i.evaluation_id, 
        customer_id = i.customer_id, eval_time = i.eval_time, lower = i.lower, purchase_time = x.time, stock_code = x.stock_code), 
        allow.cartesian = TRUE, nomatch = NULL]
    stopifnot(all(owned$purchase_time >= owned$lower & owned$purchase_time <= owned$eval_time))
    s <- owned[, .(customer_sku_occasions = .N, purchased_at_t = any(purchase_time == eval_time)), by = .(evaluation_id, 
        customer_id, eval_time, lower, stock_code)]
    if (trace) 
        stage("Market support index and customer windows", nrow(s), start)
    start <- wall()
    market_high <- roll_rows(index$market, s, "stock_code", s$eval_time - 1)
    market_low <- roll_rows(index$market, s, "stock_code", s$lower - 1)
    own_keys <- c("customer_id", "stock_code")
    own_high <- roll_rows(index$own, s, own_keys, s$eval_time)
    own_high_before <- roll_rows(index$own, s, own_keys, s$eval_time - 1)
    own_low <- roll_rows(index$own, s, own_keys, s$lower - 1)
    s[, `:=`(customer_units = prefix_at(own_high, index$own$prefix_units) - prefix_at(own_low, index$own$prefix_units), 
        customer_amount = prefix_at(own_high, index$own$prefix_amount) - prefix_at(own_low, index$own$prefix_amount), 
        market_units = prefix_at(market_high, index$market$prefix_units) - prefix_at(market_low, index$market$prefix_units) - 
            (prefix_at(own_high_before, index$own$prefix_units) - prefix_at(own_low, index$own$prefix_units)), 
        market_amount = prefix_at(market_high, index$market$prefix_amount) - prefix_at(market_low, index$market$prefix_amount) - 
            (prefix_at(own_high_before, index$own$prefix_amount) - prefix_at(own_low, index$own$prefix_amount)), 
        prior_other_times = prefix_at(market_high, index$market$count) - prefix_at(own_high_before, index$own$exclusive_times), 
        prior_other_customers = prefix_at(market_high, index$market$cum_buyers) - as.integer(own_high_before > 
            0L))]
    stopifnot(all(s$customer_units > 0), all(s$customer_amount > 0), all(s$market_units >= 0), all(s$prior_other_times >= 
        0), all(s$prior_other_customers >= 0))
    near(s[market_units == 0, market_amount], rep(0, sum(s$market_units == 0)))
    s[market_units == 0, `:=`(market_amount, 0)]
    stopifnot(all(s[market_units > 0, market_amount] > 0))
    s[, `:=`(customer_mean = customer_amount/customer_units, reason = fcase(prior_other_times < 20 | prior_other_customers < 
        5, "cumulative_support_shortfall", market_units == 0, "no_other_market_trade_in_30d", default = "matched"), 
        market_last_time = fifelse(market_high > 0L, index$market$time[pmax(market_high, 1L)], NA_real_))]
    stopifnot(all(s$market_last_time < s$eval_time, na.rm = TRUE))
    s[, `:=`(market_reference_price, NA_real_)]
    s[reason == "matched", `:=`(market_reference_price, market_amount/market_units)]
    s[, `:=`(reference_amount, customer_units * market_reference_price)]
    totals <- s[, {
        ok <- reason == "matched"
        .(window_SKUs = .N, matched_SKUs = sum(ok), window_units = sum(customer_units), matched_units = sum(customer_units[ok]), 
            window_amount = sum(customer_amount), matched_amount = sum(customer_amount[ok]), reference_amount = if (any(ok)) 
                sum(reference_amount[ok])
            else NA_real_)
    }, by = evaluation_id]
    totals[, `:=`(sku_coverage = matched_SKUs/window_SKUs, unit_coverage = matched_units/window_units, amount_coverage = matched_amount/window_amount, 
        comparable_actual_mean = fifelse(matched_units > 0, matched_amount/matched_units, NA_real_), trailing30_reference_mean = fifelse(matched_units > 
            0, reference_amount/matched_units, NA_real_), trailing30_premium = matched_amount/reference_amount - 
            1)]
    stopifnot(all(is.na(totals$trailing30_reference_mean) == (totals$matched_SKUs == 0)), all(is.na(totals$trailing30_premium) == 
        (totals$matched_SKUs == 0)), all(totals$trailing30_reference_mean > 0, na.rm = TRUE), all(totals$trailing30_premium > 
        -1, na.rm = TRUE))
    near(totals$comparable_actual_mean, totals$trailing30_reference_mean * (1 + totals$trailing30_premium))
    own_dates <- unique(owned[, .(evaluation_id, purchase_time)])
    if (trace) 
        stage("strict market references and comparable customer prices", nrow(totals), start)
    list(sku = s, totals = totals, dates = own_dates)
}
history_stats <- function(x) {
    n <- seq_along(x)
    y <- log2(x)
    avg <- cumsum(x)/n
    denominator <- n * (as.double(n)^2 - 1)/12
    slope <- (cumsum(n * y) - (n + 1)/2 * cumsum(y))/denominator
    slope[1L] <- NA_real_
    m <- 0
    m2 <- 0
    cv <- rep(NA_real_, length(n))
    for (j in n) {
        delta <- x[j] - m
        m <- m + delta/j
        m2 <- m2 + delta * (x[j] - m)
        if (j >= 2L) 
            cv[j] <- sqrt(max(0, m2)/(j - 1L))/avg[j]
    }
    list(avg, slope, cv)
}
