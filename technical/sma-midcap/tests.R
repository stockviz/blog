#!/usr/bin/env Rscript
source('/mnt/data/blog/technical/sma-midcap/analysis.R')
fixture <- function(dates, gross, nav, brk) {
  # Make source NAV bases deliberately different to expose level-splice mistakes.
  xts(cbind(MODEL_RET=gross,MODEL_RET_BRK=gross-brk-.001,MODEL_PX=nav),as.Date(dates))
}
expect_error <- function(expr) {
  # Assert invalid inputs fail rather than silently corrupt the report.
  stopifnot(inherits(tryCatch({force(expr);NULL},error=identity),'error'))
}
for (b in BROKERAGES) {
  a <- fixture(c('2019-02-06','2019-02-07','2019-02-08'),c(0,.02,.8),c(100,102,183.6),b)
  z <- fixture(c('2019-02-07','2019-02-08','2019-02-11'),c(0,-.03,0),c(10000,9700,9700),b)
  x <- merge_portfolio_returns(b,sources=list(a,z))
  stopifnot(identical(as.character(index(x)),c('2019-02-06','2019-02-07','2019-02-08','2019-02-11')),
    max(abs(as.numeric(x)-(c(0,.02,-.03,0)-b-.001)))<1e-12)
}
expect_error(merge_portfolio_returns(-.1,sources=list(a,z)))
expect_error(merge_portfolio_returns(0,stt=0,sources=list(a,z)))
expect_error(merge_portfolio_returns(0,sources=list(a[-2],z)))
zbad <- z; zbad[2,2]<-NA
expect_error(merge_portfolio_returns(0,sources=list(a,zbad)))
zmissing <- rbind(z,xts(matrix(NA_real_,1,3,dimnames=list(NULL,colnames(z))),as.Date('2019-02-12')))
stopifnot(nrow(merge_portfolio_returns(.001,sources=list(a,zmissing)))==4L)
y <- xts(c(-.1,.05),as.Date(c('2020-05-01','2020-05-04')))
stopifnot(abs(metrics(y,'test','test')$MaxDD-.1)<1e-12)
# Verify the actual house chart uses the same initial-wealth drawdown definition.
p <- plotCumDrawdown(list(Test=y),title='Fixture',subtitle='',outPath='',save=FALSE)
stopifnot(max(abs(p[[2]]$data$Drawdown-c(-.1,-.055)))<1e-12)
cat('PASS: 3 brokerage splices, inclusive cutoff, independent NAV bases, zero returns, invalid rates, missing NAV, invalid returns, initial-wealth metrics/chart drawdown.\n')
