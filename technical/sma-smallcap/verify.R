#!/usr/bin/env Rscript
source('/mnt/data/blog/technical/sma-smallcap/analysis.R')
inp<-readRDS(file.path(ROOT,'inputs.rds'));cp<-readRDS(file.path(ROOT,'checkpoint.rds'))
z<-readRDS(file.path(ROOT,'daily_returns.rds'));nav<-mf_validate_nav(inp$nav)
stopifnot(identical(inp$model_id,MODEL_ID),ncol(z)==6L,
  identical(colnames(z),c(ETF_LABELS,INDEX_NAME,names(cp$paths))),
  nrow(read.csv(file.path(ROOT,'metrics.csv')))==12L,
  nrow(read.csv(file.path(ROOT,'metrics_pre.csv')))==0L,
  identical(cp$config$signal_lag,0L),identical(cp$config$delay,1L))
# Recompute recorded gross returns and every finite cost haircut from the separate trade evidence.
t<-inp$trades;t$Date<-as.Date(t$TIME_STAMP)
t<-t[t$SYMBOL!='LIQUIDBEES',]
t$Notional<-abs(t$QUANTITY*t$PRICE)
turnover<-aggregate(Notional~Date,t,sum)
for(j in seq_along(BROKERAGES)) {
  raw<-inp$raw[[j]];x<-raw[is.finite(as.numeric(raw$MODEL_PX))]
  value<-as.numeric(x$MODEL_PX);gross<-c(0,value[-1]/head(value,-1)-1)
  notional<-turnover$Notional[match(as.Date(index(x)),turnover$Date)];notional[is.na(notional)]<-0
  net<-gross-notional*(.001+BROKERAGES[j])/value
  stopifnot(max(abs(gross-as.numeric(x$MODEL_RET)))<1e-12,
    max(abs(net-as.numeric(x$MODEL_RET_BRK)))<1e-12,
    max(abs(net-as.numeric(z[,j])))<1e-12)
}
# Validate native SMA state against manual trailing means rather than the producer function.
idx<-inp$index;idx$TIME_STAMP<-as.Date(idx$TIME_STAMP)
for(n in LOOKBACKS) {
  s<-cp$signals[[as.character(n)]];k<-match(s$TIME_STAMP,idx$TIME_STAMP)
  expected<-vapply(k,function(i)idx$PX_CLOSE[i]>mean(idx$PX_CLOSE[seq(i-n+1L,i)]),logical(1))
  stopifnot(identical(s$Signal,expected))
}
for(name in names(cp$paths)) {
  p<-cp$paths[[name]];l<-p$ledger;e<-p$events;d<-as.Date(l$Date)
  is_cash<-grepl(' Cash$',name);n<-50L
  stopifnot(identical(l$Signal,cp$signals[[as.character(n)]]$Signal),
    !anyDuplicated(e$Date),!any(as.Date(l$MarkDate)>d,na.rm=TRUE),
    all(e$Code%in%c(EQUITY_CODE,OVERNIGHT_CODE)),all(l$Cash>=0),all(l$Receivable>=0))
  k<-match(paste(e$Code,e$Date),paste(nav$SCHEME_CODE,nav$AS_OF))
  stopifnot(!anyNA(k),max(abs(e$NAV-nav$NAV[k]))<1e-12,
    max(abs(e$Notional-e$Units*e$NAV))<1e-12,all(e$ExitLoad==0))
  expected_stt<-ifelse(e$Side=='SELL'&e$Code==EQUITY_CODE,e$Notional*.00001,0)
  stopifnot(max(abs(e$STT-expected_stt))<1e-12)
  if(is_cash)stopifnot(all(e$Code==EQUITY_CODE))
  held<-0L;units<-0;cash<-1;receivable<-0;due<-Inf;last_buy<-as.Date(NA)
  destination<-NA_character_;wealth<-numeric(nrow(l))
  for(i in seq_len(nrow(l))) {
    business<-!weekdays(d[i])%in%c('Saturday','Sunday')
    if(is_cash&&business&&l$BusinessNumber[i]>=due) {cash<-cash+receivable;receivable<-0;due<-Inf}
    ev<-e[e$Date==as.character(d[i]),]
    if(nrow(ev)) {
      stopifnot(business)
      if(ev$Side=='SELL') {
        stopifnot(held==ev$Code,abs(units-ev$Units)<1e-12,d[i]>last_buy)
        receivable<-units*ev$NAV-ev$STT;cash<-0;held<-0L;units<-0
        due<-l$BusinessNumber[i]+1L
        if(!is_cash)destination<-ev$Destination
      } else {
        if(!is_cash&&receivable>0) {
          stopifnot(l$BusinessNumber[i]>=due,ev$Destination==destination)
          cash<-cash+receivable;receivable<-0;due<-Inf
        }
        stopifnot(cash>0,abs(cash-ev$Notional)<1e-11)
        if(is_cash)stopifnot(l$Signal[i])
        units<-cash/ev$NAV;held<-ev$Code;cash<-0;last_buy<-d[i]
      }
    }
    b<-nav[nav$SCHEME_CODE==held&nav$AS_OF<=d[i],]
    mark<-if(held!=0L)tail(b$NAV,1) else 0
    wealth[i]<-units*mark+cash+receivable
    stopifnot(abs(wealth[i]-l$Wealth[i])<1e-11,abs(cash-l$Cash[i])<1e-11,
      abs(receivable-l$Receivable[i])<1e-11,held==l$HeldCode[i])
  }
  stopifnot(max(abs(cumprod(1+l$Return)-wealth))<1e-11)
  k<-match(as.Date(index(z)),d);prev<-c(0L,head(k,-1))
  aggregated<-vapply(seq_along(k),function(i)prod(1+l$Return[seq(prev[i]+1L,k[i])])-1,numeric(1))
  stopifnot(max(abs(aggregated-as.numeric(z[,name])))<1e-11)
  cat(name,':',nrow(e),'trades;',sum(l$Pending),'pending sessions\n')
}
for(w in c('post','full')) {
  x<-z[WINDOWS[[w]]];m<-read.csv(file.path(ROOT,paste0('metrics_',w,'.csv')))
  p<-plotCumDrawdown(setNames(lapply(seq_len(ncol(x)),function(j)x[,j]),colnames(x)),
    title='Verify',subtitle='',outPath='',save=FALSE)
  for(j in seq_len(ncol(x))) {
    wealth<-cumprod(1+as.numeric(x[,j]));dd<-wealth/cummax(c(1,wealth))[-1]-1
    plotted<-p[[2]]$data[p[[2]]$data$System==colnames(x)[j],]
    stopifnot(nrow(plotted)==nrow(x),max(abs(plotted$Drawdown-dd))<1e-12,
      abs(m$MaxDD[j]+min(dd))<1e-12,abs(m$TotalReturn[j]-(tail(wealth,1)-1))<1e-12)
  }
}
text<-readLines(file.path(ROOT,'README.md'))
forbidden<-c(MODEL_ID,'advisor_model_master','Azure','/mnt/','Rscript','.csv','.rds','helper')
stopifnot(!any(vapply(forbidden,function(v)any(grepl(tolower(v),tolower(text),fixed=TRUE)),logical(1))))
images<-sub('.*\\]\\(([^)]+)\\).*','\\1',text[grepl('!\\[',text)])
stopifnot(length(images)==7L,all(file.exists(file.path(ROOT,images))))
# Exercise idempotent report regeneration without another source read or chart rebuild.
m<-read.csv(file.path(ROOT,'metrics.csv'));missing<-read.csv(file.path(ROOT,'missing_valuation_sessions.csv'))
excluded<-read.csv(file.path(ROOT,'excluded_dates.csv'));annual<-read.csv(file.path(ROOT,'annual_returns.csv'))
diag<-read.csv(file.path(ROOT,'diagnostic_metrics.csv'))
before<-tools::md5sum(file.path(ROOT,'README.md'))
report_findings(inp,m,missing,excluded,cp$paths,annual,diag)
stopifnot(identical(unname(before),unname(tools::md5sum(file.path(ROOT,'README.md')))))
for(f in list.files(ROOT,pattern='[.]R$',full.names=TRUE))parse(f)
write.csv(data.frame(Check=c('Recorded gross and all three costs reconciled','Manual SMA50 definition',
  'Two independently reconciled fund ledgers','Same-close cutoff limitation explicit','Next-session funding and no buy-day sales',
  'Sale-only equity STT; zero overnight/buy STT','No future NAV or stale transaction fills','Native-to-matched compounding',
  '12 metric rows; PRE explicitly absent','Drawdown charts and totals','Seven report images','Reader-facing prose',
  'Idempotent report regeneration','All R files parse'),Passed=TRUE),file.path(ROOT,'verification.csv'),row.names=FALSE)
cat('PASS: recorded costs, all ledgers, signal definitions, chart/metric parity, report links/prose and deterministic regeneration.\n')
