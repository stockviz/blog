#!/usr/bin/env Rscript
# Attribution controls are explanatory counterfactuals, not deployable strategies.
source('/mnt/data/blog/technical/sma-midcap/mf_analysis.R')
instant_nav_control<-function(dates,signal,nav,risk,cash,stt=.00001) {
  # Switch at the day's exact NAV with no funding gap; mark old holdings before trading.
  units<-0;held<-0L;money<-1;previous<-1
  result<-numeric(length(dates));events<-0L
  books<-split(nav,nav$SCHEME_CODE)
  for(i in seq_along(dates)) {
    dt<-dates[i];target<-if(signal[i])risk[i] else cash[i]
    old<-if(held)books[[as.character(held)]] else NULL
    exact_old<-if(held)dt%in%old$AS_OF else TRUE
    new<-books[[as.character(target)]];exact_new<-dt%in%new$AS_OF
    old_nav<-if(held)tail(old$NAV[old$AS_OF<=dt],1) else 0
    wealth<-money+units*old_nav
    if(held!=target && exact_old && exact_new && !weekdays(dt)%in%c('Saturday','Sunday')) {
      fee<-if(held%in%MF_CODES[1:3])wealth*stt else 0
      wealth<-wealth-fee;units<-wealth/new$NAV[match(dt,new$AS_OF)]
      money<-0;held<-target;events<-events+1L
    }
    result[i]<-wealth/previous-1;previous<-wealth
  }
  data.frame(Date=as.character(dates),Return=result,Wealth=cumprod(1+result))
}
run_gap_diagnosis<-function() {
  # Reconcile the observed gap and vary one execution assumption at a time.
  cp<-readRDS(file.path(OUT,'mf_checkpoint.rds'))
  mf<-readRDS(file.path(OUT,'mf_inputs.rds'))
  etf<-readRDS(file.path(OUT,'inputs.rds'))
  extra<-readRDS(file.path(OUT,'gap_diagnostic_inputs.rds'))
  base<-readRDS(file.path(OUT,'daily_returns.rds'))
  sources<-cp$sources;d<-as.Date(sources$Date);nav<-mf$nav
  current_signal<-sources$EffectiveSignal
  legacy_grid<-mf_signal_grid(mf$index,min(d),max(d),lag_sessions=1L)
  s<-legacy_grid$Effective;risk<-sources$EquityCode;cash<-sources$OvernightCode
  match_path<-function(ledger)mf_comparison(ledger,base)
  results<-list()
  results[['MF: same-close proxy, T+1 replacement']]<-match_path(cp$paths[[1]]$ledger)
  corrected_zero<-mf_engine(d,current_signal,nav,risk,cash,delay=1L,stt=0)
  results[['MF: same-close proxy, T+1, no STT']]<-match_path(corrected_zero$ledger)
  legacy<-mf_engine(d,s,nav,risk,cash,delay=2L)
  results[['MF: T+2, original']]<-match_path(legacy$ledger)
  zero_stt<-mf_engine(d,s,nav,risk,cash,delay=2L,stt=0)
  results[['MF: T+2, no STT']]<-match_path(zero_stt$ledger)
  one_day<-mf_engine(d,s,nav,risk,cash,delay=1L)
  results[['MF: T+1 replacement']]<-match_path(one_day$ledger)
  instant<-instant_nav_control(d,s,nav,risk,cash)
  results[['MF: no settlement gap, next-close orders']]<-match_path(instant)
  # Same-close signal fills are an idealized timing bound, not executable evidence.
  px<-mf$index;px$TIME_STAMP<-as.Date(px$TIME_STAMP)
  decision<-px$PX_CLOSE>as.numeric(TTR::SMA(px$PX_CLOSE,20))
  same_close_signal<-decision[match(d,px$TIME_STAMP)]
  ideal<-instant_nav_control(d,same_close_signal,nav,risk,cash)
  results[['MF: idealized same-close signal fill']]<-match_path(ideal)
  # Read the recorded ETF schedule ex post; this is not a new causal signal.
  trades<-extra$trades;trades$DS<-as.Date(trades$TIME_STAMP)
  trades<-trades[(trades$MODEL_ID==IDS[1]&trades$DS<=CUT)|(trades$MODEL_ID==IDS[2]&trades$DS>CUT),]
  trades<-trades[trades$DS>=min(d)&trades$DS<=max(d),]
  buys<-trades[trades$QUANTITY>0,]
  schedule<-rep(NA,length(d))
  for(i in seq_len(nrow(buys))) {
    k<-match(buys$DS[i],d)
    if(!is.na(k))schedule[k]<-buys$SYMBOL[i]!='LIQUIDBEES'
  }
  schedule<-zoo::na.locf(schedule,na.rm=FALSE)
  stopifnot(!anyNA(schedule))
  scheduled<-instant_nav_control(d,schedule,nav,risk,cash)
  results[['MF NAVs: observed ETF switch dates, no gap']]<-match_path(scheduled)
  # Reprice the same recorded schedule on exchange closes to expose NAV/price effects.
  prices<-extra$prices;prices$TIME_STAMP<-as.Date(prices$TIME_STAMP)
  synthetic_nav<-nav
  for(code in MF_CODES[1:3]) {
    symbol<-if(code==114456L)'MOM100' else 'MID150BEES'
    pp<-prices[prices$SYMBOL==symbol,]
    synthetic_nav<-synthetic_nav[synthetic_nav$SCHEME_CODE!=code,]
    synthetic_nav<-bind_rows(synthetic_nav,data.frame(SCHEME_CODE=code,SCHEME_NAME=symbol,
      AS_OF=pp$TIME_STAMP,NAV=pp$PX_CLOSE))
  }
  synthetic_nav<-mf_validate_nav(synthetic_nav)
  repriced<-instant_nav_control(d,schedule,synthetic_nav,risk,cash)
  results[['ETF closes + overnight: observed switch dates']]<-match_path(repriced)
  g<-rbind(etf$raw[[1]][[1]][paste0('/',CUT)]$MODEL_RET,
    etf$raw[[1]][[2]][paste0(CUT+1,'/')]$MODEL_RET)
  g<-g[is.finite(as.numeric(g))]
  stopifnot(identical(as.Date(index(g)),as.Date(index(base))))
  results[['Recorded ETF: before helper costs']]<-g
  results[['Recorded ETF: STT 0.10%, brokerage 0%']]<-base[,1]
  results[['Recorded ETF: STT 0.10%, brokerage 0.05%']]<-base[,2]
  # Authenticate the reference cases before interpreting any counterfactual differences.
  stopifnot(max(abs(as.numeric(results[['MF: same-close proxy, T+1 replacement']])-as.numeric(
    readRDS(file.path(OUT,'comparison_daily_returns.rds'))[,MF_LABELS[1]])))<1e-12,
    all(as.numeric(results[['MF: T+2, no STT']])>=as.numeric(results[['MF: T+2, original']])-1e-12))
  all<-bind_rows(lapply(names(WINDOWS),function(w)bind_rows(lapply(names(results),function(n)
    metrics(results[[n]][WINDOWS[[w]]],w,n)))))
  stopifnot(nrow(all)==length(results)*length(WINDOWS),
    all(is.finite(all$CAGR)),all(is.finite(all$MaxDD)))
  write.csv(all,file.path(OUT,'gap_diagnostic_metrics.csv'),row.names=FALSE)
  annual<-bind_rows(lapply(names(results),function(n) {
    x<-results[[n]]
    bind_rows(lapply(split(seq_len(nrow(x)),format(index(x),'%Y')),function(ii)
      data.frame(Series=n,Year=format(index(x)[ii[1]],'%Y'),Return=prod(1+as.numeric(x[ii]))-1)))
  }))
  write.csv(annual,file.path(OUT,'gap_diagnostic_annual.csv'),row.names=FALSE)
  # Actual account/schedule differences relative to the strict SMA decision.
  before<-c(TRUE,head(schedule,-1))
  after_risk<-cp$paths[[1]]$ledger$HeldCode %in% MF_CODES[1:3]
  exposure<-data.frame(Date=as.character(d),SMA_prior_close=s,Observed_ETF_EOD=schedule,
    MF_EOD_risk=after_risk,MF_pending=cp$paths[[1]]$ledger$Pending)
  write.csv(exposure,file.path(OUT,'gap_diagnostic_exposure.csv'),row.names=FALSE)
  update_execution_notes(OUT)
  print(all[all$Window=='full',c('Series','CAGR','Sharpe','MaxDD','TotalReturn')],row.names=FALSE)
  cat('MF pending:',sum(exposure$MF_pending),'| MF EOD equity days:',sum(after_risk),
    '| observed ETF EOD equity days:',sum(schedule),'| SMA risk days:',sum(s),
    '| observed schedule != prior-close SMA:',sum(schedule!=s),'\n')
  cat('ETF trade times:\n');print(table(substr(as.character(trades$TIME_STAMP),12,13)))
  cat('Observed ETF dates with both equity/LIQUIDBEES trades:',length(unique(trades$DS)),'\n')
  print(annual[annual$Year%in%c('2020','2021','2024'),],row.names=FALSE)
}
if(sys.nframe()==0L)run_gap_diagnosis()
