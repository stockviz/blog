#!/usr/bin/env Rscript
source('/mnt/data/blog/technical/sma-midcap/mf_analysis.R')
# The user-approved close proxy must redeem Friday NAV and subscribe Monday NAV.
d<-as.Date(c('2024-01-04','2024-01-05','2024-01-08','2024-01-09'))
nav<-data.frame(SCHEME_CODE=rep(c(114456L,119110L),each=4),
  AS_OF=rep(d,2),NAV=c(10,9,12,13,100,101,102,103))
x<-mf_engine(d,c(TRUE,FALSE,TRUE,TRUE),nav,rep(114456L,4),rep(119110L,4))
stopifnot(x$events$Date[2]=='2024-01-05',x$events$Side[2]=='SELL',
  x$events$NAV[2]==9,x$events$Date[3]=='2024-01-08',x$events$Side[3]=='BUY',
  x$events$Code[3]==119110L,x$events$NAV[3]==102,
  !anyDuplicated(x$events$Date),x$events$Date[4]=='2024-01-09')
# Full closing signal is intentionally contemporaneous, never mislabeled causal.
px<-data.frame(TIME_STAMP=seq(as.Date('2023-11-01'),by='day',length.out=70),PX_CLOSE=seq_len(70))
g<-mf_signal_grid(px,as.Date('2023-12-01'),as.Date('2024-01-01'))
stopifnot(all(g$SignalDate==g$TIME_STAMP),identical(g$Effective,g$Decision))
lagged<-mf_signal_grid(px,as.Date('2023-12-01'),as.Date('2024-01-01'),lag_sessions=1L)
stopifnot(all(lagged$SignalDate<lagged$TIME_STAMP))
cat('PASS: Friday redemption NAV, Monday overnight NAV, frozen pending destination, no buy-day sale, explicit same-close signal proxy and lagged historical control.\n')
