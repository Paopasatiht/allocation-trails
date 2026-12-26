# Run from the project root: Rscript tests/analysis.R F5-DivFolio-demo.csv csv.csv
suppressPackageStartupMessages(source("app.R", encoding = "UTF-8"))
paths <- commandArgs(trailingOnly = TRUE)
stopifnot(length(paths) == 2L)
w <- read_analysis_file(list(datapath=paths[1]), "F5")
r <- read_analysis_file(list(datapath=paths[2]), "F2")
d <- analysis_data(w,r)
stopifnot(identical(d$ports,c("Original","After")), is.null(d$status), length(d$ticks)==12L)
a <- stability_result(d,20,20)
stopifnot(length(a$clusters)==7, length(a$start)==150,
          a$start[1]=="2015-01-30", tail(a$end,1)=="2026-12-24")
for (metric in a$clusters) {
  stopifnot(identical(dim(metric$groups),c(2L,150L)),
            all(metric$groups==1L), all(is.na(metric$tab[["1 กลุ่ม"]])))
}
# An undefined ratio should leave a gap on that date without shifting later values.
zeros <- agg.perf(rep(0, 10), 3, d$r$Date[1:10])
stopifnot(nrow(zeros)==8, all(is.na(zeros$Sharpe)), all(zeros$Return==0))
net <- network_result(d, "2026-12-08")
stopifnot(length(net$dates)==13, min(net$dates)=="2026-12-08", max(net$dates)=="2026-12-24")
for (port in d$ports) {
  g <- net$graphs[[port]]
  stopifnot(identical(dim(g$cov),c(12L,12L)), isSymmetric(g$cov),
            identical(d$ticks[which(g$weights==0)], if(port=="After") c("XOM","CVX","SHEL") else character()),
            all(g$cov[g$weights==0,]==0))
}
markup <- as.character(network_view(net))
stopifnot(length(gregexpr("<strong>GOOGL</strong>",markup, fixed=TRUE)[[1]])==2)
# Input order must not determine which weight or status is assigned to each ticker.
swapped <- analysis_data(w, r[rev(names(r))], data.frame(Ticker="GOOGL", Status="Divest"))
with_status <- network_result(swapped,"2026-12-08")
stopifnot(identical(net$graphs,with_status$graphs),grepl("#ffdc68",as.character(network_view(with_status))))
stopifnot(inherits(try(analysis_data(w,r[setdiff(names(r),"GOOGL")]),silent=TRUE),"try-error"))
cat("Stability and network checks passed.\n")
