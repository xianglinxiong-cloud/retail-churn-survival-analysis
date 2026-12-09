evalq({
  stopifnot(exists("threshold02",inherits=FALSE))
  utc02 <- function(s) as.POSIXct(s,origin="1970-01-01",tz="UTC")
  raw_dates <- fread(file.path(output_dir,"audit/date_ranges.csv"))[stage=="raw"]
  full_end02 <- as.numeric(utc02(raw_dates$end))
  full_start02 <- as.numeric(utc02(raw_dates$start))
  dev_end <- as.numeric(utc02("2011-01-01 00:00:00"))
  day90 <- 90*day02
  stopifnot(is.finite(full_start02),is.finite(full_end02),full_start02<full_end02,
    max(as.numeric(occasions02$purchase_time))<=full_end02)
  full_first02 <- function(purchases,horizon,threshold=90) {
    stopifnot(length(purchases)>0,threshold>0)
    origin <- purchases[1L]
    if(origin>horizon)return(NULL)
    lag <- threshold*86400
    last <- origin
    for(current in purchases[-1L]) {
      crossing <- last+lag
      if(crossing<current && crossing<=horizon) {
        reactivated <- current<=horizon
        return(list(origin=origin,stop=crossing,event=TRUE,
                    gap_type=if(reactivated)"between" else "terminal",reactivated_by_horizon=reactivated))
      }
      if(current>horizon)break
      last <- current
    }
    crossing <- last+lag
    if(crossing<=horizon)return(list(origin=origin,stop=crossing,event=TRUE,
      gap_type="terminal",reactivated_by_horizon=FALSE))
    list(origin=origin,stop=horizon,event=FALSE,gap_type="censored",reactivated_by_horizon=FALSE)
  }
  dev_endpoint <- function(t, cutoff = dev_end) {
    next_time <- c(t[-1L], Inf)
    possible <- which(t + day90 < next_time & t + day90 < cutoff)
    if (length(possible)) c(end_time = t[possible[1L]] + day90, endpoint_event = 1) else
      c(end_time = cutoff, endpoint_event = 0)
  }
  full02 <- occasions02[,full_first02(as.numeric(purchase_time),full_end02),by=customer_id]
  full02[, `:=`(threshold=90L,design="observable",horizon=full_end02)]
  dev_purchases02 <- occasions02[as.numeric(purchase_time)<dev_end]
  dev02 <- dev_purchases02[, {
    t <- as.numeric(purchase_time)
    e <- dev_endpoint(t)
    .(origin=t[1L],stop=unname(e["end_time"]),event=as.logical(e["endpoint_event"]),
      horizon=dev_end,threshold=90L,design="DEV_observable")
  },by=customer_id]
  for(a in list(full02,dev02)) {
    a[, `:=`(followup_days=(stop-origin)/day02,available_days=(horizon-origin)/day02,
             first_churn_time=fifelse(event,stop,NA_real_))]
    stopifnot(!anyDuplicated(a$customer_id),all(a$origin<=a$stop&a$stop<=a$horizon),
      all(a[event==TRUE,followup_days]>=90),all(a[event==FALSE,stop==horizon]))
  }
  stopifnot(all(dev02[event==TRUE,stop<dev_end]),nrow(full02)==uniqueN(occasions02$customer_id),
            nrow(dev02)==uniqueN(dev_purchases02$customer_id))
  print(rbind(full02[,.(scope="full",n=.N,events=sum(event),censored=sum(!event))],
              dev02[,.(scope="DEV",n=.N,events=sum(event),censored=sum(!event))]))
  cat("08 PASS | stage checks passed\n")
},step02)
