#!/usr/bin/env Rscript
source('/mnt/data/blog/technical/sma-midcap/mf_analysis.R')
# Keep legacy T+2 fixtures explicit; mf_timing_tests.R verifies the corrected default.
engine_tplus2<-function(...) {
  # Exercise the optional two-session delay without changing the public default.
  mf_engine(...,delay=2L)
}
# Deterministic trades expose lag, settlement, NAV, tax and migration mistakes.
dates<-seq(as.Date('2021-01-04'),as.Date('2021-02-19'),by='day')
dates<-dates[!weekdays(dates)%in%c('Saturday','Sunday')]
fixture_nav<-function(dates) {
  # Deliberately give schemes different NAV bases, with controlled equity growth.
  bind_rows(lapply(c(114456L,147622L,148726L,119110L,145810L),function(code)
    data.frame(SCHEME_CODE=code,AS_OF=dates,NAV=if(code==114456L)10+seq_along(dates)-1 else if(code==147622L)1000 else 10000)))
}
expect_error<-function(expr) {
  # Check invalid source contracts fail closed.
  stopifnot(inherits(tryCatch({force(expr);NULL},error=identity),'error'))
}
nav<-fixture_nav(dates)
risk<-rep(114456L,length(dates));cash<-rep(119110L,length(dates))
sig<-c(TRUE,TRUE,FALSE,TRUE,TRUE,rep(TRUE,length(dates)-5))
x<-engine_tplus2(dates,sig,nav,risk,cash)
e<-x$events;l<-x$ledger
stopifnot(e$Side[1]=='BUY',e$Date[2]==as.character(dates[3]),
  e$Date[3]==as.character(dates[5]),e$Code[3]==119110L,
  e$Date[4]==as.character(dates[6]),e$Side[4]=='SELL',
  l$Pending[3],l$Pending[4],l$HeldCode[5]==119110L,
  abs(e$STT[2]-1.2*.00001)<1e-12,all(e$STT[e$Code==119110L]==0),
  !anyDuplicated(e$Date),l$Return[1]==0)
# Purchase-day reversal must wait; there are no transactions at stale NAVs.
missing<-nav[!(nav$SCHEME_CODE==119110L&nav$AS_OF==dates[5]),]
y<-engine_tplus2(dates,sig,missing,risk,cash)
stopifnot(y$events$Date[3]==as.character(dates[6]),y$events$Code[3]==119110L)
# No future data or future signal can alter the prefix.
k<-12L
prefix<-engine_tplus2(dates[1:k],sig[1:k],nav[nav$AS_OF<=dates[k],],risk[1:k],cash[1:k])
stopifnot(isTRUE(all.equal(prefix$ledger,x$ledger[1:k,],check.attributes=FALSE)))
# Changing nominal NAV scales cannot change economic wealth.
scaled<-nav;scaled$NAV<-scaled$NAV*17
z<-engine_tplus2(dates,sig,scaled,risk,cash)
stopifnot(max(abs(z$ledger$Wealth-l$Wealth))<1e-12)
# Fund migration redeems old units, waits, and buys new units without a NAV ratio.
r2<-risk;r2[4:length(r2)]<-148726L
migration<-engine_tplus2(dates,rep(TRUE,length(dates)),nav,r2,cash)
stopifnot(migration$events$Side[2]=='SELL',migration$events$Date[2]==as.character(dates[4]),
  migration$events$Date[3]==as.character(dates[6]),migration$events$Code[3]==148726L,
  abs(migration$ledger$Wealth[6]-(1.3*(1-.00001)))<1e-12)
# The assumed MO load uses calendar days and only applies through day 15 inclusive.
for(sale_row in c(2L,12L,13L)) {
  s<-rep(TRUE,length(dates));s[sale_row:length(s)]<-FALSE
  a<-engine_tplus2(dates,s,nav,rep(147622L,length(dates)),cash,mo_load=.01)
  sell<-a$events[a$events$Side=='SELL',][1,]
  expected<-if(as.numeric(dates[sale_row]-dates[1])<=15).01 else 0
  stopifnot(abs(sell$ExitLoad-expected)<1e-12)
}
expect_error(mf_validate_nav(rbind(nav,nav[1,])))
invalid<-nav;invalid$NAV[1]<-0
expect_error(mf_validate_nav(invalid))
# Source changes activate on the first observed NAV, never earlier.
small<-nav[!(nav$SCHEME_CODE==148726L&nav$AS_OF<dates[5]),]
preferred<-mf_sources(small,dates,c(114456L,148726L))
stopifnot(all(preferred[1:4]==114456L),all(preferred[5:length(dates)]==148726L))
cat('PASS: sale-only 0.001% equity STT, no defensive STT, T+2 gap, frozen destinations, no same-day reversal, exact transaction NAV, prefix invariance, NAV-scale invariance, source migration, load cutoff, input validation.\n')
