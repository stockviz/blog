#!/usr/bin/env Rscript
source('/mnt/data/blog/technical/sma-smallcap/analysis.R')
# Verify the same timing contract on the new scheme identifiers, not midcap constants.
d<-as.Date(c('2024-01-04','2024-01-05','2024-01-08','2024-01-09'))
nav<-data.frame(SCHEME_CODE=rep(c(EQUITY_CODE,OVERNIGHT_CODE),each=4),AS_OF=rep(d,2),
  NAV=c(10,9,12,11,100,101,102,103))
sig<-c(TRUE,FALSE,TRUE,FALSE);risk<-rep(EQUITY_CODE,4);cash<-rep(OVERNIGHT_CODE,4)
o<-mf_engine(d,sig,nav,risk,cash)
c<-cash_engine(d,sig,nav,risk)
stopifnot(o$events$Date[2]=='2024-01-05',o$events$NAV[2]==9,
  o$events$Date[3]=='2024-01-08',o$events$Code[3]==OVERNIGHT_CODE,
  c$events$Date[3]=='2024-01-08',c$events$Code[3]==EQUITY_CODE,
  !anyDuplicated(o$events$Date),!anyDuplicated(c$events$Date),
  abs(o$events$STT[2]-.9*.00001)<1e-12,
  all(o$events$STT[o$events$Code==OVERNIGHT_CODE]==0),
  all(c$events$STT[c$events$Side=='BUY']==0))
# Defensive cash stays flat; nominal NAV scales cannot change performance.
x<-cash_engine(d,c(TRUE,FALSE,FALSE,FALSE),nav,risk)
stopifnot(x$ledger$Return[3]==0,x$ledger$Return[4]==0)
scaled<-nav;scaled$NAV<-scaled$NAV*13
z<-cash_engine(d,sig,scaled,risk)
stopifnot(max(abs(z$ledger$Wealth-c$ledger$Wealth))<1e-12)
prefix<-cash_engine(d[1:3],sig[1:3],nav[nav$AS_OF<=d[3],],risk[1:3])
stopifnot(isTRUE(all.equal(prefix$ledger,c$ledger[1:3,],check.attributes=FALSE)))
# Only the fixed SMA50 signal is enabled; equality selects defensive.
stopifnot(identical(LOOKBACKS,50L))
px<-data.frame(TIME_STAMP=seq(as.Date('2023-01-01'),by='day',length.out=90),PX_CLOSE=c(seq_len(70),rep(70,20)))
for(n in LOOKBACKS) {
  s<-smallcap_signals(px,px$TIME_STAMP[60],tail(px$TIME_STAMP,1),n)
  k<-match(s$TIME_STAMP,px$TIME_STAMP)
  expected<-vapply(k,function(i)mean(px$PX_CLOSE[seq(i-n+1,i)]),numeric(1))
  stopifnot(max(abs(s$SMA-expected))<1e-12,identical(s$Signal,s$PX_CLOSE>s$SMA))
}
# No new fund is valued or traded using a future row; missing execution NAV defers buying.
missing<-nav[!(nav$SCHEME_CODE==EQUITY_CODE&nav$AS_OF==d[3]),]
y<-cash_engine(d,sig,missing,risk)
stopifnot(!'2024-01-08'%in%y$events$Date,y$ledger$HeldCode[3]==0)
cat('PASS: smallcap identity, Friday redemption/Monday replacement, frozen overnight vs direct cash, sale-only STT, no purchase-day sale, zero cash interest, prefix/scale invariance and the fixed SMA50 definition.\n')
