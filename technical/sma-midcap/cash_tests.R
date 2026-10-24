#!/usr/bin/env Rscript
source('/mnt/data/blog/technical/sma-midcap/mf_analysis.R')
if(file.exists(file.path(OUT,'cash_analysis.R')))source(file.path(OUT,'cash_analysis.R'))
stopifnot(is.function(get0('cash_engine')))
# Friday sale, Monday bullish reversal: enter equities Monday, not an overnight fund.
d<-as.Date(c('2024-01-04','2024-01-05','2024-01-08','2024-01-09','2024-01-10'))
nav<-data.frame(SCHEME_CODE=rep(c(114456L,148726L),each=5),AS_OF=rep(d,2),
  NAV=c(10,9,12,11,10,100,90,120,110,100))
sig<-c(TRUE,FALSE,TRUE,FALSE,TRUE)
x<-cash_engine(d,sig,nav,rep(114456L,5))
l<-x$ledger;e<-x$events
stopifnot(identical(e$Side,c('BUY','SELL','BUY','SELL','BUY')),
  e$Date[2]=='2024-01-05',e$NAV[2]==9,e$Date[3]=='2024-01-08',e$NAV[3]==12,
  !anyDuplicated(e$Date),all(e$Code==114456L),all(e$STT[e$Side=='BUY']==0),
  abs(e$STT[2]-.9*.00001)<1e-12,l$Cash[2]==0,l$Receivable[2]>0)
# Remaining defensive earns exactly zero and preserves all wealth until a real buy.
y<-cash_engine(d,c(TRUE,FALSE,FALSE,FALSE,TRUE),nav,rep(114456L,5))
stopifnot(y$ledger$Return[3]==0,y$ledger$Return[4]==0,
  y$ledger$HeldCode[3]==0,y$ledger$Cash[3]>0,y$events$Date[3]==as.character(d[5]))
# A missing subscription NAV defers the buy, without using a stale or future price.
bad<-nav[!(nav$SCHEME_CODE==114456L&nav$AS_OF==d[3]),]
z<-cash_engine(d,sig,bad,rep(114456L,5))
stopifnot(!as.character(d[3])%in%z$events$Date,z$ledger$HeldCode[3]==0)
# Prefix and price-scale invariance; scheme migration cannot create a NAV-level jump.
p<-cash_engine(d[1:3],sig[1:3],nav[nav$AS_OF<=d[3],],rep(114456L,3))
stopifnot(isTRUE(all.equal(p$ledger,x$ledger[1:3,],check.attributes=FALSE)))
scaled<-nav;scaled$NAV<-scaled$NAV*7
q<-cash_engine(d,sig,scaled,rep(114456L,5))
stopifnot(max(abs(q$ledger$Wealth-l$Wealth))<1e-12)
risk<-c(114456L,114456L,148726L,148726L,148726L)
m<-cash_engine(d,rep(TRUE,5),nav,risk)
stopifnot(m$events$Side[2]=='SELL',m$events$Date[2]==as.character(d[3]),
  m$events$Side[3]=='BUY',m$events$Date[3]==as.character(d[4]),m$events$Code[3]==148726L)
# Refreshing the MF report must preserve the separately owned cash findings.
report_root<-tempfile('cash-report-');dir.create(report_root)
stopifnot(file.copy(file.path(OUT,'README.md'),file.path(report_root,'README.md')))
saved_out<-OUT;OUT<-report_root
mf_update_readme(c('## Fixture MF section',''))
text<-readLines(file.path(report_root,'README.md'));OUT<-saved_out
stopifnot(sum(text=='<!-- CASH_COMPARISON_BEGIN -->')==1L,
  sum(text=='<!-- CASH_COMPARISON_END -->')==1L)
cat('PASS: direct cash re-entry, next-session proceeds availability, zero cash interest, exact NAVs, sale STT, no same-day round trips, migration, prefix/scale invariance, cash report preservation.\n')
