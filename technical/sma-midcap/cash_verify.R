#!/usr/bin/env Rscript
source('/mnt/data/blog/technical/sma-midcap/cash_analysis.R')
# Independently reconcile units, zero-interest cash, sale receivables and source NAVs.
cp<-readRDS(file.path(OUT,'cash_checkpoint.rds'))
inp<-readRDS(file.path(OUT,'mf_inputs.rds'));nav<-mf_validate_nav(inp$nav)
ref<-readRDS(file.path(OUT,'comparison_daily_returns.rds'))
z<-readRDS(file.path(OUT,'cash_comparison_returns.rds'))
stopifnot(nrow(z)==nrow(ref),all(cp$sources$SignalDate==cp$sources$Date))
for(j in seq_along(cp$paths)) {
  l<-cp$paths[[j]]$ledger;e<-cp$paths[[j]]$events;d<-as.Date(l$Date)
  stopifnot(!anyDuplicated(e$Date),all(e$Code%in%MF_CODES[1:3]),
    all(l$Cash>=0),all(l$Receivable>=0),!any(as.Date(l$MarkDate)>d,na.rm=TRUE))
  key<-paste(nav$SCHEME_CODE,nav$AS_OF);k<-match(paste(e$Code,e$Date),key)
  stopifnot(!anyNA(k),max(abs(e$NAV-nav$NAV[k]))<1e-12)
  units<-0;held<-0L;money<-1;pending<-0;due<-Inf;last_buy<-as.Date(NA)
  wealth<-numeric(nrow(l))
  for(i in seq_len(nrow(l))) {
    business<-!weekdays(d[i])%in%c('Saturday','Sunday')
    if(business && l$BusinessNumber[i]>=due) {money<-money+pending;pending<-0;due<-Inf}
    ev<-e[e$Date==as.character(d[i]),]
    if(nrow(ev)) {
      stopifnot(business)
      if(ev$Side=='SELL') {
        stopifnot(d[i]>last_buy,held==ev$Code,abs(units-ev$Units)<1e-12)
        expected_stt<-ev$Notional*.00001
        expected_load<-if(ev$Code==147622L&&ev$HoldingDays<=15)ev$Notional*cp$config$loads[j] else 0
        stopifnot(abs(ev$STT-expected_stt)<1e-12,abs(ev$ExitLoad-expected_load)<1e-12)
        pending<-units*ev$NAV-expected_stt-expected_load
        units<-0;held<-0L;money<-0;due<-l$BusinessNumber[i]+1L
      } else {
        stopifnot(l$Signal[i],money>0,pending==0,ev$STT==0,ev$ExitLoad==0,
          abs(ev$Notional-money)<1e-12,ev$Code==l$TargetCode[i])
        units<-money/ev$NAV;held<-ev$Code;money<-0;last_buy<-d[i]
      }
    }
    b<-nav[nav$SCHEME_CODE==held&nav$AS_OF<=d[i],]
    mark<-if(held!=0L)tail(b$NAV,1) else 0
    wealth[i]<-units*mark+money+pending
    stopifnot(abs(wealth[i]-l$Wealth[i])<1e-11,abs(money-l$Cash[i])<1e-11,
      abs(pending-l$Receivable[i])<1e-11,held==l$HeldCode[i])
  }
  stopifnot(max(abs(cumprod(1+l$Return)-wealth))<1e-11)
  idx<-match(as.Date(index(ref)),d);starts<-c(0L,head(idx,-1))
  agg<-vapply(seq_along(idx),function(i)prod(1+l$Return[seq(starts[i]+1L,idx[i])])-1,numeric(1))
  stopifnot(max(abs(agg-as.numeric(z[,4+j])))<1e-11)
}
for(w in names(WINDOWS)) {
  x<-z[WINDOWS[[w]]];m<-read.csv(file.path(OUT,paste0('cash_comparison_metrics_',w,'.csv')))
  stopifnot(nrow(m)==6L)
  for(j in seq_len(ncol(x))) {
    wealth<-cumprod(1+as.numeric(x[,j]));dd<-wealth/cummax(c(1,wealth))[-1]-1
    stopifnot(abs(m$TotalReturn[j]-(tail(wealth,1)-1))<1e-12,
      abs(m$MaxDD[j]+min(dd))<1e-12)
  }
}
stopifnot(isTRUE(all.equal(coredata(z[,1:4]),coredata(ref[,c('Brokerage 0.05%','NIFTY MIDCAP 150 TR',MF_LABELS)]),check.attributes=FALSE)))
text<-readLines(file.path(OUT,'README.md'))
stopifnot(sum(text=='<!-- CASH_COMPARISON_BEGIN -->')==1L,sum(text=='<!-- CASH_COMPARISON_END -->')==1L)
images<-sub('.*\\]\\(([^)]+)\\).*','\\1',text[grepl('!\\[',text)])
stopifnot(length(images)==23L,all(file.exists(file.path(OUT,images))))
for(f in c('cash_analysis.R','cash_tests.R','cash_verify.R'))parse(file.path(OUT,f))
write.csv(data.frame(Check=c('Exact dated transaction NAVs','Independent units/cash/receivable accounting',
 'Zero cash interest','No overnight holdings','Sale STT and assumed exit load','No purchase-day redemption',
 'Native-to-matched compounding','18 metric rows','Unchanged reference series','23 report images'),Passed=TRUE),
 file.path(OUT,'cash_verification.csv'),row.names=FALSE)
cat('PASS: independent cash accounting, source prices, fees, settlement, no overnight holdings, matched compounding, metrics, unchanged reference series and all 23 report images.\n')
