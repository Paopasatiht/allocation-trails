# Run with Rscript tests/guide.R from the project root.
suppressPackageStartupMessages(source("app.R", encoding="UTF-8"))
f <- industry_status(oil_symbols[-(1:3)],oil_symbols[1:3])
for (year in c("2026","all")) {
  d <- oil_returns(year)
  dates <- d$Date[seq(1,nrow(d),20)]
  w <- data.frame(Date=dates,matrix(1/12,length(dates),12,dimnames=list(NULL,oil_symbols)))
  for (rate in names(oil_methods)) {
    plan <- oil_plan(rate,"-0.1","0.5",as.character(tail(dates,1)),w)
    after <- div_weight(w,plan,f)
    stopifnot(isTRUE(all.equal(rowSums(after[-1]),rep(1,nrow(after)),check.attributes=FALSE)),
              all(abs(rowSums(after[oil_symbols[1:3]])-pmin(.25,plan$Bound))<1e-9))
    cat(year,oil_plan_text(oil_methods[[rate]],w,after,oil_symbols[1:3]),"\n")
    result <- compare_current(d,w,after,"dime",35,TRUE)
    pair <- analysis_data(rbind(transform(w,PORTNAME="Original"),transform(after,PORTNAME="After")),d)
    a <- stability_result(pair,20,20)
    stopifnot(length(a$clusters)==7,all.equal(a$daily$After$Return[1],mean(rowSums(sweep(as.matrix(d[1:20,-1]),2,as.numeric(after[1,-1]),"*"))))==TRUE)
    for (i in c(1,nrow(w)-1,nrow(w))) {
      net <- network_result(pair,as.character(w$Date[i]))
      stopifnot(identical(net$graphs$After$weights,as.numeric(after[i,-1])))
    }
    print(c(result$original$end,result$reduced$end))
  }
}
