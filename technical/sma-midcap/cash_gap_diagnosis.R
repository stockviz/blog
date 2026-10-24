#!/usr/bin/env Rscript
# Ex-post cash/ETF controls explain differences; they are not deployable signals.
source('/mnt/data/blog/technical/sma-midcap/cash_analysis.R')
cash_gap_report<-function(metrics,annual,mismatches,nav_correlation) {
  # Generate the residual-gap explanation from measured controls and preserve other prose.
  f<-metrics[metrics$Window=='full',]
  keys<-c('Cash MF: original SMA20','Cash MF: no STT','Cash MF: observed ETF switch calendar',
    'Cash ETF closes: same SMA20 calendar','Cash ETF closes: observed ETF calendar',
    'Recorded ETF: before helper costs','Recorded ETF: STT, brokerage 0.05%')
  k<-match(keys,f$Series);stopifnot(!anyNA(k),!anyDuplicated(f$Series))
  f<-f[k,]
  rows<-vapply(seq_len(nrow(f)),function(i)sprintf('| %s | %.2f%% | %.2f | %.2f%% |',
    f$Series[i],100*f$CAGR[i],f$Sharpe[i],100*f$MaxDD[i]),character(1))
  y<-annual[annual$Year==2024,];yy<-y$Return[match(keys[c(1,4)],y$Series)]
  stopifnot(!anyNA(yy),is.finite(nav_correlation))
  section<-c('<!-- CASH_GAP_BEGIN -->',
    '#### Why zero-interest cash MF returns still differ from the recorded ETF','',
    sprintf('Removing the overnight fund removes a funding obstacle; it does not make the MF reconstruction identical to the recorded ETF account. On the matched %s through %s dates, cash MF CAGR is %.2f%% versus %.2f%% for the recorded ETF at 0.05%% brokerage: a %.2f percentage points gap.',
      f$Start[1],f$End[1],100*f$CAGR[1],100*f$CAGR[7],100*(f$CAGR[7]-f$CAGR[1])),'',
    '| Diagnostic implementation | CAGR | Sharpe | Max drawdown |','|---|---:|---:|---:|',rows,'',
    'These are explanatory counterfactuals, not executable alternatives or an additive causal decomposition. All use matched observation dates. The cash controls retain the same redemption-proceeds availability and no-purchase-day-redemption rules; the observed-calendar controls substitute the recorded ETF sleeve schedule after the fact.','',
    'Price paths matter. Keeping the cash reconstruction\'s signals and execution rules, but substituting ETF exchange closes for equity scheme NAVs, raises CAGR from the first row to the fourth row. The price proxy uses MOM100 for the early Midcap 100 source segment and MID150BEES for later Midcap 150 segments. It retains zero-interest cash, the small sale-only STT and the reconstruction\'s source handover dates; it is not the actual ETF account.','',
    sprintf('This should not be attributed simply to mutual-fund expenses. Nippon Midcap 150 NAV daily log returns have a %.5f correlation with MIDCAP 150 TR in 2024 on common observed dates. Yet the same-SMA tactical cash reconstruction returned %.2f%% using scheme NAVs versus %.2f%% using ETF market closes that year. The difference is sensitive to the market-price path at entry and exit, not just long-run fund tracking.',nav_correlation,100*yy[1],100*yy[2]),
    'ETF premiums/discounts, market marks, source quality and execution assumptions need scrutiny before interpreting the market-close control as attainable performance. These diagnostics do not establish which pricing mechanism caused each discrepancy.','',
    sprintf('The trading calendars also differ. The reconstructed closing-signal target and observed ETF end-of-day sleeve disagree on %d native sessions. Replaying the observed sleeve calendar with the MF NAVs produces %.2f%% CAGR, lower than the current cash reconstruction\'s %.2f%%. Switching dates alone therefore do not explain the ETF\'s higher recorded return; dates and execution prices interact.',mismatches,100*f$CAGR[3],100*f$CAGR[1]),
    'The recorded ETF account includes intraday trade prices, market-price valuations and LIQUIDBEES holdings. The cash MF uses scheme NAVs, zero-interest cash and explicit fund migrations. Replaying an end-of-day sleeve choice does not recreate the recorded intraday fills. The early source chain also differs from the live account\'s actual ETF migration dates.','',
    sprintf('Costs partly offset the recorded ETF\'s higher pre-helper-cost return: its CAGR is %.2f%% before the helper haircut and %.2f%% after its original STT plus 0.05%% brokerage assumptions. Removing cash MF STT changes its CAGR only from %.2f%% to %.2f%%. The remaining net gap is not a direct estimate of mutual-fund inefficiency.',100*f$CAGR[6],100*f$CAGR[7],100*f$CAGR[1],100*f$CAGR[2]),'',
    'The same-close MF signal retains the disclosed order-cutoff/look-ahead limitation. The observed ETF schedule is an ex-post attribution input, not an independently available signal. Source-account valuation and cost-coverage caveats also remain.','',
    'Reproduce with `Rscript /mnt/data/blog/technical/sma-midcap/cash_gap_diagnosis.R`. The script reads saved source snapshots and writes cash_gap_diagnostic_metrics.csv, cash_gap_diagnostic_annual.csv and cash_gap_diagnostic_nav_tracking.csv. Rerun after changing the source snapshots or execution contract. This section survives all three earlier report writers.','',
    '<!-- CASH_GAP_END -->','')
  path<-file.path(OUT,'README.md');text<-readLines(path)
  a<-which(text=='<!-- CASH_GAP_BEGIN -->');b<-which(text=='<!-- CASH_GAP_END -->')
  stopifnot(length(a)==length(b),length(a)<=1L)
  if(length(a)) {stopifnot(b>a);text<-text[-seq(a,b)]}
  at<-which(text=='<!-- CASH_COMPARISON_END -->');stopifnot(length(at)==1L)
  while(at>1L && text[at-1L]=='') {text<-text[-(at-1L)];at<-at-1L}
  write_reader_report(c(text[seq_len(at-1L)],'',section,text[seq(at,length(text))]),path)
}
run_cash_gap_diagnosis<-function() {
  # Change tax, switch calendar and equity price source separately on exact matched dates.
  cp<-readRDS(file.path(OUT,'cash_checkpoint.rds'))
  inp<-readRDS(file.path(OUT,'mf_inputs.rds'))
  original<-readRDS(file.path(OUT,'inputs.rds'))
  extra<-readRDS(file.path(OUT,'gap_diagnostic_inputs.rds'))
  base<-readRDS(file.path(OUT,'daily_returns.rds'))
  exposure<-read.csv(file.path(OUT,'gap_diagnostic_exposure.csv'))
  s<-cp$sources;d<-as.Date(s$Date);risk<-s$EquityCode
  stopifnot(identical(d,as.Date(exposure$Date)))
  paths<-list('Cash MF: original SMA20'=cp$paths[[1]])
  paths[['Cash MF: no STT']]<-cash_engine(d,s$EffectiveSignal,inp$nav,risk,stt=0)
  schedule<-exposure$Observed_ETF_EOD
  paths[['Cash MF: observed ETF switch calendar']]<-cash_engine(d,schedule,inp$nav,risk)
  nav<-inp$nav;prices<-extra$prices;prices$TIME_STAMP<-as.Date(prices$TIME_STAMP)
  for(code in MF_CODES[1:3]) {
    symbol<-if(code==114456L)'MOM100' else 'MID150BEES'
    p<-prices[prices$SYMBOL==symbol,]
    nav<-nav[nav$SCHEME_CODE!=code,]
    nav<-bind_rows(nav,data.frame(SCHEME_CODE=code,SCHEME_NAME=symbol,AS_OF=p$TIME_STAMP,NAV=p$PX_CLOSE))
  }
  paths[['Cash ETF closes: same SMA20 calendar']]<-cash_engine(d,s$EffectiveSignal,nav,risk)
  paths[['Cash ETF closes: observed ETF calendar']]<-cash_engine(d,schedule,nav,risk)
  results<-lapply(paths,function(p)mf_comparison(p$ledger,base))
  gross<-rbind(original$raw[[1]][[1]][paste0('/',CUT)]$MODEL_RET,
    original$raw[[1]][[2]][paste0(CUT+1,'/')]$MODEL_RET)
  gross<-gross[is.finite(as.numeric(gross))]
  stopifnot(identical(as.Date(index(gross)),as.Date(index(base))))
  results[['Recorded ETF: before helper costs']]<-gross
  results[['Recorded ETF: STT, brokerage 0.05%']]<-base[,2]
  current<-readRDS(file.path(OUT,'cash_comparison_returns.rds'))
  stopifnot(max(abs(as.numeric(results[[1]])-as.numeric(current[,CASH_LABELS[1]])))<1e-12)
  m<-bind_rows(lapply(names(WINDOWS),function(w)bind_rows(lapply(names(results),function(n)
    metrics(results[[n]][WINDOWS[[w]]],w,n)))))
  stopifnot(nrow(m)==length(WINDOWS)*length(results),all(is.finite(m$CAGR)))
  write.csv(m,file.path(OUT,'cash_gap_diagnostic_metrics.csv'),row.names=FALSE)
  annual<-bind_rows(lapply(names(results),function(n) {
    x<-results[[n]]
    bind_rows(lapply(split(seq_len(nrow(x)),format(index(x),'%Y')),function(ii)
      data.frame(Year=format(index(x)[ii[1]],'%Y'),Series=n,Return=prod(1+as.numeric(x[ii]))-1)))
  }))
  write.csv(annual,file.path(OUT,'cash_gap_diagnostic_annual.csv'),row.names=FALSE)
  # Authenticate the NAV-tracking example independently of any strategy exposures.
  n<-inp$nav[inp$nav$SCHEME_CODE==148726L,];n$AS_OF<-as.Date(n$AS_OF)
  p<-inp$index;p$TIME_STAMP<-as.Date(p$TIME_STAMP)
  tracking<-merge(n,p,by.x='AS_OF',by.y='TIME_STAMP')
  tracking$FundLogReturn<-c(NA,diff(log(tracking$NAV)))
  tracking$IndexLogReturn<-c(NA,diff(log(tracking$PX_CLOSE)))
  tracking<-tracking[format(tracking$AS_OF,'%Y')=='2024',]
  rho<-cor(tracking$FundLogReturn,tracking$IndexLogReturn,use='complete.obs')
  write.csv(tracking[,c('AS_OF','NAV','PX_CLOSE','FundLogReturn','IndexLogReturn')],
    file.path(OUT,'cash_gap_diagnostic_nav_tracking.csv'),row.names=FALSE)
  cash_gap_report(m,annual,sum(s$EffectiveSignal!=schedule),rho)
  cat('Full-period controls:\n');print(m[m$Window=='full',c('Series','CAGR','Sharpe','MaxDD')],row.names=FALSE)
  cat('Switch calendar mismatches:',sum(s$EffectiveSignal!=schedule),'of',length(d),'native sessions\n')
  r<-results[['Recorded ETF: STT, brokerage 0.05%']];c<-results[[1]]
  cat('MF vs ETF .05% net gap (pp):',100*(as.numeric(Return.annualized(r))-as.numeric(Return.annualized(c))),'\n')
}
if(sys.nframe()==0L)run_cash_gap_diagnosis()
