#!/usr/bin/env Rscript
source('/mnt/data/blog/technical/sma-midcap/analysis.R')
# Reconcile the entire saved path independently against NAV ratios and trade costs.
inp <- readRDS(file.path(OUT,'inputs.rds'))
r <- readRDS(file.path(OUT,'daily_returns.rds'))
trade <- read.csv(file.path(OUT,'trade_cost_audit.csv'))
trade$DS <- as.Date(trade$DS)
for (k in seq_along(BROKERAGES)) {
  rows <- list()
  for (j in seq_along(IDS)) {
    raw <- inp$raw[[k]][[j]]
    x <- raw[is.finite(as.numeric(raw$MODEL_PX))]
    nav <- as.numeric(x$MODEL_PX)
    gross <- c(0,nav[-1]/head(nav,-1)-1)
    stopifnot(max(abs(gross-as.numeric(x$MODEL_RET)))<1e-12)
    keep <- if(j==1) as.Date(index(x))<=CUT else as.Date(index(x))>CUT
    x <- x[keep]
    t <- trade[trade$MODEL_ID==IDS[j]&trade$DS %in% as.Date(index(x)),]
    notionals <- t$Notional[match(as.Date(index(x)),t$DS)]
    notionals[is.na(notionals)]<-0
    expected <- as.numeric(x$MODEL_RET)-notionals*(.001+BROKERAGES[k])/as.numeric(x$MODEL_PX)
    stopifnot(max(abs(expected-as.numeric(x$MODEL_RET_BRK)))<1e-12)
    rows[[j]]<-expected
  }
  stopifnot(max(abs(unlist(rows)-as.numeric(r[,k])))<1e-12)
}
for(w in names(WINDOWS)) {
  x<-r[WINDOWS[[w]]]
  m<-read.csv(file.path(OUT,paste0('metrics_',w,'.csv')))
  chart<-plotCumDrawdown(setNames(lapply(seq_len(ncol(x)),function(j)x[,j]),colnames(x)),
    title='Verify',subtitle='',outPath='',save=FALSE)
  for(j in seq_len(ncol(x))) {
    v<-as.numeric(x[,j]); wealth<-cumprod(1+v); dd<-wealth/cummax(c(1,wealth))[-1]-1
    plotted<-chart[[2]]$data[as.character(chart[[2]]$data$System)==colnames(x)[j],]
    stopifnot(max(abs(plotted$Drawdown-dd))<1e-12,
      abs(m$MaxDD[j]+min(dd))<1e-12,
      abs(m$TotalReturn[j]-(tail(wealth,1)-1))<1e-12)
  }
}
# Resolve every embedded report image and reject database IDs in human-facing prose.
text<-readLines(file.path(OUT,'README.md'))
stopifnot(!any(grepl('[[:xdigit:]]{8}-[[:xdigit:]]{4}-[[:xdigit:]]{4}-[[:xdigit:]]{4}-[[:xdigit:]]{12}',text)))
images<-sub('.*\\]\\(([^)]+)\\).*','\\1',text[grepl('!\\[',text)])
stopifnot(length(images)>=7L,all(file.exists(file.path(OUT,images))))
# Exercise the convenient two-argument entry point against live Azure.
live<-merge_portfolio_returns(.0005,.001)
stopifnot(isTRUE(all.equal(as.numeric(live),as.numeric(r[,2]),tolerance=1e-12)))
cat('PASS: all retained NAV ratios, three scenarios of independently reconstructed trade costs, exact source splice, all chart drawdowns and window totals, report links/names, live two-argument function.\n')
