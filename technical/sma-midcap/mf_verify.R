#!/usr/bin/env Rscript
source('/mnt/data/blog/technical/sma-midcap/mf_analysis.R')
# Independently rebuild the ledger's economic value from source NAVs and trade events.
inp<-readRDS(file.path(OUT,'mf_inputs.rds'))
cp<-readRDS(file.path(OUT,'mf_checkpoint.rds'))
base<-readRDS(file.path(OUT,'daily_returns.rds'))
combined<-readRDS(file.path(OUT,'comparison_daily_returns.rds'))
nav<-mf_validate_nav(inp$nav)
checks<-character()
stopifnot(identical(colnames(combined),c(colnames(base),MF_LABELS)),
  isTRUE(all.equal(coredata(combined[,1:4]),coredata(base),check.attributes=FALSE)),
  nrow(read.csv(file.path(OUT,'comparison_metrics.csv')))==18L)
for(j in seq_along(cp$paths)) {
  l<-cp$paths[[j]]$ledger;e<-cp$paths[[j]]$events;d<-as.Date(l$Date)
  stopifnot(!anyDuplicated(e$Date),!any(as.Date(l$MarkDate)>d,na.rm=TRUE),
    all(l$STT>=0),all(l$Cash>=0),all(l$Receivable>=0),
    all(l$HeldCode[l$Pending]==0),all(l$Units[l$Pending]==0))
  # Source prices and monetary units reconcile every trade, without the engine helpers.
  native_key<-paste(nav$SCHEME_CODE,nav$AS_OF)
  k<-match(paste(e$Code,e$Date),native_key)
  stopifnot(!anyNA(k),max(abs(e$NAV-nav$NAV[k]))<1e-12,
    max(abs(e$Notional-e$Units*e$NAV))<1e-12)
  sold<-e$Side=='SELL';equity<-e$Code%in%MF_CODES[1:3]
  expected_stt<-ifelse(sold&equity,e$Notional*.00001,0)
  expected_load<-ifelse(sold&e$Code==147622L&e$HoldingDays<=15,e$Notional*cp$config$loads[j],0)
  stopifnot(max(abs(e$STT-expected_stt))<1e-12,
    max(abs(e$ExitLoad-expected_load))<1e-12)
  units<-0;code<-0L;cash<-1;pending_value<-0;last_buy<-as.Date(NA)
  sale_business<-NA_integer_;last_destination<-NA_character_
  wealth<-numeric(nrow(l))
  for(i in seq_len(nrow(l))) {
    event<-e[e$Date==as.character(d[i]),]
    if(nrow(event)) {
      if(event$Side=='SELL') {
        stopifnot(code==event$Code,abs(units-event$Units)<1e-12,d[i]>last_buy)
        pending_value<-units*event$NAV-event$STT-event$ExitLoad
        units<-0;code<-0L;cash<-0;sale_business<-l$BusinessNumber[i]
        last_destination<-event$Destination
      } else {
        if(!is.na(sale_business)) {
          stopifnot(l$BusinessNumber[i]-sale_business>=cp$config$delay,event$Destination==last_destination)
        }
        amount<-cash+pending_value
        stopifnot(abs(event$Notional-amount)<1e-12)
        units<-amount/event$NAV;code<-event$Code;cash<-0;pending_value<-0
        last_buy<-d[i];sale_business<-NA_integer_
      }
    }
    if(code!=0L) {
      b<-nav[nav$SCHEME_CODE==code & nav$AS_OF<=d[i],]
      mark<-b$NAV[nrow(b)]
    } else mark<-0
    wealth[i]<-units*mark+cash+pending_value
    stopifnot(code==l$HeldCode[i],abs(units-l$Units[i])<1e-12,
      abs(pending_value-l$Receivable[i])<1e-12)
  }
  stopifnot(max(abs(wealth-l$Wealth))<1e-11,
    max(abs(cumprod(1+l$Return)-wealth))<1e-11)
  # Compound native observations by exact boundaries, independently of mf_comparison.
  idx<-match(as.Date(index(base)),d);previous<-c(0L,head(idx,-1))
  aggregated<-vapply(seq_along(idx),function(i)prod(1+l$Return[seq(previous[i]+1L,idx[i])])-1,numeric(1))
  stopifnot(max(abs(aggregated-as.numeric(combined[,4+j])))<1e-11)
  cat(MF_LABELS[j],': trades=',nrow(e),'pending days=',sum(l$Pending),
    'maximum held-NAV age=',max(as.numeric(d-as.Date(l$MarkDate)),na.rm=TRUE),'days\n')
}
# Independently recompute every signal through each decision's declared same-date closing proxy.
px<-inp$index;px$TIME_STAMP<-as.Date(px$TIME_STAMP)
s<-cp$sources;k<-match(as.Date(s$SignalDate),px$TIME_STAMP)
manual<-vapply(k,function(i)px$PX_CLOSE[i]>mean(px$PX_CLOSE[seq(i-19L,i)]),logical(1))
stopifnot(identical(manual,s$EffectiveSignal),all(as.Date(s$SignalDate)==as.Date(s$Date)),
  identical(cp$config$delay,1L),identical(cp$config$signal_lag,0L))
for(w in names(WINDOWS)) {
  x<-combined[WINDOWS[[w]]];m<-read.csv(file.path(OUT,paste0('comparison_metrics_',w,'.csv')))
  p<-plotCumDrawdown(setNames(lapply(seq_len(ncol(x)),function(j)x[,j]),colnames(x)),
    title='Verify',subtitle='',outPath='',save=FALSE)
  for(j in seq_len(ncol(x))) {
    wealth<-cumprod(1+as.numeric(x[,j]));dd<-wealth/cummax(c(1,wealth))[-1]-1
    got<-p[[2]]$data[p[[2]]$data$System==colnames(x)[j],]
    stopifnot(nrow(got)==nrow(x),max(abs(dd-got$Drawdown))<1e-12,
      abs(m$MaxDD[j]+min(dd))<1e-12,abs(m$TotalReturn[j]-(tail(wealth,1)-1))<1e-12)
  }
}
text<-readLines(file.path(OUT,'README.md'))
stopifnot(sum(text=='<!-- MF_COMPARISON_BEGIN -->')==1L,
  sum(text=='<!-- MF_COMPARISON_END -->')==1L)
images<-sub('.*\\]\\(([^)]+)\\).*','\\1',text[grepl('!\\[',text)])
stopifnot(length(images)>=17L,all(file.exists(file.path(OUT,images))))
for(f in list.files(OUT,pattern='[.]R$',full.names=TRUE))parse(f)
checks<-c('Observed exact trade NAVs','Source-backed independent wealth and units',
  'Sale-only STT and calendar-day MO load','Next-business-day purchases and no same-day round trips',
  'No future NAV marks; same-close signal cutoff limitation explicit','Native-to-matched compounding',
  'Unchanged ETF series','18 window metric rows','Chart drawdowns and totals',
  '17 report image targets','All R files parse')
write.csv(data.frame(Check=checks,Passed=TRUE),file.path(OUT,'mf_verification.csv'),row.names=FALSE)
cat('PASS:',paste(checks,collapse='; '),'\n')
