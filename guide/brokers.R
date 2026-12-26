# US stocks, regular trading session. Apply current schedules to the whole
# scenario, not historical fee schedules. See source links in web/oil.js.
oil_broker_path <- function(d,target,broker,fx,free) {
  stopifnot(broker %in% c("dime","webull"),is.numeric(fx),length(fx)==1,
            is.finite(fx),fx>=1,fx<=100,is.logical(free),length(free)==1)
  dime <- broker=="dime"
  symbols <- names(d)[-1]
  prices <- as.matrix(oil_prices[match(d$Date,as.Date(oil_prices$Date))-1,symbols,drop=FALSE])
  returns <- as.matrix(d[symbols])
  month <- format(d$Date,"%Y-%m")
  used <- ""
  start <- oil_capital/fx
  pos <- rep(start/length(symbols),length(symbols))
  path <- fees <- numeric(nrow(d))
  for(i in seq_len(nrow(d))) {
    balance <- sum(pos)
    # Estimate orders at pre-fee target values, deduct fees pro rata.
    delta <- balance*target[i,]-pos
    delta[abs(delta)<1e-8] <- 0
    amount <- abs(delta)
    shares <- amount/prices[i,]
    sell <- delta<0
    sec <- amount[sell]*0.0000206
    cat_fee <- sum(shares)*0.000003
    if(dime) {
      commission <- ifelse(prices[i,]<6.67,shares*.01,amount*.0015)
      commission <- ifelse(amount>0,pmax(.01,floor(commission*107+.5)/100),0)
      if(free && used!=month[i] && any(amount>0)) {
        # Sell first, then buy. Break ties in the displayed ticker order.
        first <- c(which(sell),which(delta>0))[1]
        commission[first] <- 0
        used <- month[i]
      }
    } else {
      commission <- amount*.001*1.07
      sec <- pmax(sec,.01)
    }
    cost <- sum(commission)+sum(sec)+cat_fee
    fees[i] <- cost*fx
    pos <- (balance-cost)*target[i,]*(1+returns[i,])
    path[i] <- sum(pos)*fx
  }
  list(path=path,end=tail(path,1),fees=sum(fees),firstFee=fees[1],
       stats=all_performance_measure(path/c(oil_capital,head(path,-1))-1))
}
