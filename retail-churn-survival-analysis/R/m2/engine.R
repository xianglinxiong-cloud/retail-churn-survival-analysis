symbols <- c("Z1","Z2",paste0("X",1:9))
fixed <- c("Z1","Z2")
dynamic <- setdiff(symbols,fixed)
day <- 86400
event_risk <- function(d) {
  a <- d[event == 1L, .(events = .N), by = .(age_s = stop_s)]
  setorder(a, age_s)
  a[, at_risk := findInterval(age_s - 1, sort(d$start_s)) - findInterval(age_s - 1, sort(d$stop_s))]
  a
}
sig <- function(d) c(customers = uniqueN(d$customer_id), intervals = nrow(d), events = sum(d$event),
                    event_times = uniqueN(d$stop_s[d$event == 1L]))
rcs <- function(x, k) {
  k <- sort(k)
  p <- function(x, knot) pmax(x - knot, 0)^3
  n <- length(k)
  vapply(k[seq_len(n - 2L)], function(a) {
    (p(x, a) - (k[n] - a) / (k[n] - k[n-1L]) * p(x, k[n-1L]) +
       (k[n-1L] - a) / (k[n] - k[n-1L]) * p(x, k[n])) / (k[n] - k[1L])^2
  }, numeric(length(x)))
}
make_spec <- function(form = "raw", knots = numeric()) list(form = form, knots = knots, extra = numeric())
basis <- function(x, spec) {
  z <- if (startsWith(spec$form, "log2")) log2(x) else x
  b <- matrix(z, ncol = 1, dimnames = list(NULL,"linear"))
  if (length(spec$knots)) {
    h <- rcs(z, spec$knots)
    # vapply drops the row dimension when length(x)==1.
    h <- matrix(h, nrow = length(x))
    colnames(h) <- paste0("rcs", seq_len(ncol(h)))
    b <- cbind(b, h)
  }
  if (length(spec$extra)) b <- cbind(b, extra = as.numeric(matrix(rcs(z, spec$extra), nrow=length(z))[,1L]))
  b
}
nbase <- function(spec) 1L + max(0L,length(spec$knots)-2L) + as.integer(length(spec$extra)>0L)
fit_cox <- function(raw, spec, varying = character(), cut = NA_real_) {
  d <- as.data.frame(raw[, .(start_s, stop_s, event, customer_id)])
  for (v in symbols) {
    a <- basis(raw[[v]], spec[[v]])
    if (v %in% varying) {
      late <- a * (raw$start_s >= cut)
      colnames(late) <- paste0("late_", colnames(a))
      a <- cbind(a, late)
    }
    d[[v]] <- I(a)
  }
  fml <- reformulate(symbols, response = "Surv(start_s, stop_s, event)")
  environment(fml) <- asNamespace("survival")
  notes <- character()
  fit <- withCallingHandlers(
    coxph(fml, data = d, ties = "efron", cluster = customer_id, robust = TRUE,
          na.action = na.fail, singular.ok = FALSE, model = TRUE, x = TRUE, y = TRUE,
          control = coxph.control(timefix = FALSE, iter.max = 50, eps = 1e-10)),
    warning = function(w) { notes <<- c(notes, conditionMessage(w)); invokeRestart("muffleWarning") }
  )
  stopifnot(fit$n == nrow(raw), fit$nevent == sum(raw$event), identical(fit$method,"efron"),
            all(fit$y[,1] == raw$start_s), all(fit$y[,2] == raw$stop_s), all(fit$y[,3] == raw$event))
  list(fit = fit, spec = spec, varying = varying, cut_s = cut, warnings = notes)
}
terms_index <- function(m, v) m$fit$assign[[v]]
wald <- function(m, ix) {
  b <- coef(m$fit)[ix]
  v <- vcov(m$fit)[ix,ix,drop=FALSE]
  stat <- drop(crossprod(b,solve(v,b)))
  c(wald = stat, df = length(ix), p = pchisq(stat,length(ix),lower.tail=FALSE))
}
fit_diag <- function(m, raw) {
  f <- m$fit
  vv <- f$naive.var
  rr <- vcov(f)
  rank <- qr(scale(f$x))$rank
  cinfo <- if (all(is.finite(vv)) && all(diag(vv)>0))
    kappa(cov2cor(vv), exact=TRUE) else Inf
  usable <- !length(m$warnings) && all(is.finite(coef(f))) && all(is.finite(rr)) &&
    all(diag(rr)>0) && rank == length(coef(f)) && f$iter < 50
  cbind(as.data.table(as.list(sig(raw))), data.table(df=length(coef(f)), log_partial_likelihood=tail(f$loglik,1),
             null_log_partial_likelihood=f$loglik[1], AIC=AIC(f), iterations=f$iter,
             rank=rank, information_condition_scaled=cinfo, vcov_min_eigen=min(eigen(rr, symmetric=TRUE, only.values=TRUE)$values),
             max_abs_beta_per_SD=max(abs(coef(f))*apply(f$x,2,sd)), usable=usable,
             warnings=if(length(m$warnings)) paste(m$warnings,collapse=" | ") else ""))
}
split_at <- function(d, cut) {
  hit <- d$start_s < cut & d$stop_s > cut
  a <- copy(d)
  b <- copy(a[hit])
  a[hit, `:=`(stop_s=cut,event=0L)]
  b[, start_s := cut]
  out <- rbind(a,b)
  setorder(out, customer_id, start_s, stop_s)
  stopifnot(identical(event_risk(d),event_risk(out)))
  out
}
support_quantiles <- function(d) {
  states <- unique(d, by = "evaluation_id")
  people <- unique(d, by = "customer_id")
  setNames(lapply(symbols,function(v) if(v %in% fixed) people[[v]] else states[[v]]),symbols)
}
contrast <- function(m,v,value,reference,age_s) {
  base <- basis(value,m$spec[[v]]) - basis(rep(reference,length(value)),m$spec[[v]])
  ix <- terms_index(m,v)
  if(v %in% m$varying) base <- cbind(base, base * as.integer(age_s > m$cut_s))
  stopifnot(ncol(base)==length(ix))
  b <- coef(m$fit)[ix]
  vmat <- vcov(m$fit)[ix,ix,drop=FALSE]
  l <- drop(base%*%b)
  s <- sqrt(pmax(0,rowSums((base%*%vmat)*base)))
  data.table(value=value,reference=reference, logHR=l, robust_se=s, HR=exp(l),
             lo=exp(l-qnorm(.975)*s), hi=exp(l+qnorm(.975)*s),
             p=ifelse(s>0,2*pnorm(-abs(l/s)),NA_real_))
}
