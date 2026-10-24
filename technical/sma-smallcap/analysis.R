#!/usr/bin/env Rscript
# Smallcap recorded ETF accounts and fixed-rule MF reconstructions.
suppressPackageStartupMessages({
  library(RODBC);library(quantmod);library(PerformanceAnalytics);library(tidyverse)
  library(ggthemes);library(viridis);library(ggrepel);library(patchwork);library(gt)
})
source('/mnt/hollandC/StockViz/R/config.r')
source('/mnt/data/blog/common/theme.returns.common.r')
source('/mnt/data/blog/technical/sma-smallcap/common.R')
ROOT<-'/mnt/data/blog/technical/sma-smallcap'
MODEL_ID<-'CA9C6CAC-6F26-47CE-87B3-08BB96D94583'
EQUITY_CODE<-148519L
OVERNIGHT_CODE<-145810L
BROKERAGES<-c(0,.0005,.001)
ETF_LABELS<-sprintf('ETF brk %.2f%%',100*BROKERAGES)
INDEX_NAME<-'NIFTY SMALLCAP 250 TR'
LOOKBACKS<-50L
WINDOWS<-c(pre='/2019-12-31',post='2020-05-01/',full='/')

fetch_inputs<-function() {
  # Resolve exact model identity and download only the requested account and fund histories.
  con<-connect_db();on.exit(odbcClose(con),add=TRUE)
  meta<-query(con,paste0("select MODEL_ID,USER_ID,NAME_PUBLIC,DESCRIPTION,CREATED_DATE from ADVISOR_MODEL_MASTER where MODEL_ID='",MODEL_ID,"'"))
  stopifnot(nrow(meta)==1L,!is.na(meta$NAME_PUBLIC),grepl('50-day SMA',meta$DESCRIPTION,fixed=TRUE))
  owner<-meta$USER_ID[1]
  raw<-lapply(BROKERAGES,function(b)Common.GetEquityThemeReturns(MODEL_ID,owner,stt=.001,brkg=b))
  trades<-query(con,paste0("select TIME_STAMP,TRADE_TS,SYMBOL,QUANTITY,PRICE,REASON from ADVISOR_MODEL_TRADES where MODEL_ID='",MODEL_ID,"' and USER_ID='",owner,"' order by TIME_STAMP,AUTO_ID"))
  values<-query(con,paste0("select cast(TIME_STAMP as date) DS,CASH_VALUE,EQUITY_VALUE,EQ_VAL_WO_LIQ from ADVISOR_PORTFOLIO_VALUE where MODEL_ID='",MODEL_ID,"' and USER_ID='",owner,"' order by TIME_STAMP"))
  lcon<-connect_db(FALSE);on.exit(odbcClose(lcon),add=TRUE)
  nav<-query(lcon,paste0('select SCHEME_CODE,SCHEME_NAME,AS_OF,NAV from MF_NAV_HISTORY where SCHEME_CODE in (',EQUITY_CODE,',',OVERNIGHT_CODE,") and AS_OF >= '2022-10-01' order by SCHEME_CODE,AS_OF"))
  index<-query(lcon,paste0("select TIME_STAMP,PX_CLOSE from BHAV_INDEX where INDEX_NAME='",INDEX_NAME,"' and TIME_STAMP >= '2022-10-01' order by TIME_STAMP"))
  # The observed ETF symbol is resolved from this model, never copied from the midcap study.
  symbols<-unique(trades$SYMBOL[trades$SYMBOL!='LIQUIDBEES'])
  stopifnot(length(symbols)==1L,grepl('^[A-Z0-9]+$',symbols))
  prices<-query(lcon,paste0("select SYMBOL,TIME_STAMP,PX_CLOSE from PX_HISTORY where SYMBOL='",symbols,"' and SERIES='EQ' and TIME_STAMP >= '2022-10-01' order by TIME_STAMP"))
  list(metadata=meta,raw=raw,trades=trades,values=values,nav=mf_validate_nav(nav),index=index,
    prices=prices,retrieved=as.character(Sys.time()),brokerages=BROKERAGES,
    model_id=MODEL_ID,equity_code=EQUITY_CODE,overnight_code=OVERNIGHT_CODE)
}
smallcap_signals<-function(index,start,end,n) {
  # Use the explicitly idealized same-close state with a complete observed-session SMA.
  stopifnot(n%in%LOOKBACKS)
  x<-index;x$TIME_STAMP<-as.Date(x$TIME_STAMP)
  stopifnot(!anyDuplicated(x$TIME_STAMP),!is.unsorted(x$TIME_STAMP),all(x$PX_CLOSE>0))
  x$SMA<-as.numeric(TTR::SMA(x$PX_CLOSE,n=n))
  x$Signal<-x$PX_CLOSE>x$SMA
  x<-x[x$TIME_STAMP>=start&x$TIME_STAMP<=end,]
  stopifnot(nrow(x)>1,!anyNA(x$Signal))
  x
}
align_returns<-function(ledger,dates) {
  # Compound all intervening native returns onto the genuine model valuation calendar.
  k<-match(as.Date(dates),as.Date(ledger$Date));stopifnot(!anyNA(k))
  wealth<-ledger$Wealth[k]
  xts(wealth/c(1,head(wealth,-1))-1,as.Date(dates))
}
render_table<-function(m,w,prefix) {
  # Display all numeric statistics with consistent direction-aware coloring.
  tab<-m |> select(Series,CAGR,Volatility,Sharpe,MaxDD,Calmar) |> gt() |>
    tab_header(title=paste('Smallcap SMA: recorded vs reconstructed |',toupper(w)),
      subtitle=paste(m$Start[1],'to',m$End[1],'| matched valuation dates')) |>
    fmt_percent(columns=c(CAGR,Volatility,MaxDD),decimals=2) |>
    fmt_number(columns=c(Sharpe,Calmar),decimals=2) |>
    data_color(columns=c(CAGR,Sharpe,Calmar),palette=c('#FADBD8','#D5F5E3')) |>
    data_color(columns=c(Volatility,MaxDD),palette=c('#D5F5E3','#FADBD8')) |>
    tab_style(style=cell_fill('#E3F2FD'),locations=cells_column_labels()) |>
    cols_label(Volatility='Ann. vol.',MaxDD='Max DD') |>
    tab_source_note('@StockViz | MF same-close proxy: order-cutoff/look-ahead limitation; equity-sale STT 0.001%.') |>
    tab_options(table.font.size=15,table.width=px(1080))
  gtsave(tab,file.path(ROOT,paste0(prefix,'_',w,'.html')))
  gtsave(tab,file.path(ROOT,paste0(prefix,'_',w,'.png')),vwidth=1180,vheight=800)
}
plot_series<-function(x,title,path) {
  # Reuse the house cumulative/drawdown panels and label every series at its endpoint.
  mf_plot(setNames(lapply(seq_len(ncol(x)),function(j)x[,j]),colnames(x)),title=title,
    subtitle=paste(first(index(x)),'to',last(index(x)),'| MF same-close proxy: cutoff/look-ahead limitation'),outPath=path)
}
report_findings<-function(inp,m,missing,excluded,paths,annual,diagnostics) {
  # Write concise public-facing findings from measured statistics, without internal plumbing.
  full<-m[m$Window=='full',];one<-function(name) {z<-full[full$Series==name,];stopifnot(nrow(z)==1L);z}
  o50<-one('MF SMA50 Overnight');c50<-one('MF SMA50 Cash')
  etf<-one(ETF_LABELS[2])
  tables<-unlist(lapply(c('post','full'),function(w)c(paste0('## ',toupper(w),' comparison'),'',
    paste0('Observed dates: ',full$Start[1],' through ',full$End[1],'.'),'',
    md_table(m[m$Window==w,]),'',paste0('![Cumulative return and drawdown](cumulative_',w,'.png)'),'',
    'The recorded ETF and reconstructed funds share observation dates, but not necessarily intraday execution, market prices or the exact signal history.','',
    paste0('![Performance metrics](metrics_',w,'.png)'),'',
    paste0('![SMA50 comparison detail](sma50_cumulative_',w,'.png)'),'')))
  lines<-c('# Smallcap SMA: recorded ETF portfolios and mutual-fund alternatives','',
    paste0('The recorded ETF analysis represents the live ',inp$metadata$NAME_PUBLIC,' model portfolio; it is not a backtest in the traditional sense or an independently audited investor return. The mutual-fund alternatives are separate historical simulations with an explicitly idealized same-close signal.'),'',
    '## Portfolio and fund history','',
    paste0('The comparison starts on ',full$Start[1],', the first recorded ETF valuation, and ends on ',full$End[1],'. The recorded model trades ',unique(inp$prices$SYMBOL),' and uses LIQUIDBEES defensively. The study uses a fixed 50-trading-day SMA, matching the model description; it is not optimized from these results.'),'',
    'Equity purchases use Nippon India Nifty Smallcap 250 Index Fund - Direct Plan - Growth Option (148519). The defensive fund is Nippon India Overnight Fund - Direct Plan - Growth Option (145810); the alternative holds zero-interest cash. Both schemes predate the comparison, so no predecessor fund or ETF NAV proxy is needed.','',
    '## Execution and costs','',
    'Each signal compares NIFTY SMALLCAP 250 TR with its trailing 50-session SMA. A strict close above the SMA selects equity; equality selects the defensive state. The final close is assumed to trigger redemption at that same day\'s NAV. Because the final close is unavailable before the actual mutual-fund order cutoff, this is an explicit order-cutoff/look-ahead limitation, not verified executable performance.','',
    'In the overnight version, a bearish Friday signal redeems equity at Friday NAV and subscribes to the overnight fund at Monday NAV, assuming no holiday or missing transaction NAV. Proceeds earn nothing while pending. The destination sleeve remains frozen after redemption, and a newly purchased fund cannot be sold that day. These next-business-session rules apply symmetrically when moving back to equities.','',
    'In the cash version, equity redemption proceeds become available on the next business session and remain uninvested at zero interest. Once cash is settled, a bullish signal purchases equity at that day\'s NAV without another redemption delay. It does not force an overnight purchase after a signal reversal. A newly purchased equity fund cannot be sold that day.','',
    'Both MF versions charge 0.001% STT on equity sales only. Neither overnight sales nor purchases attract modeled STT. The smallcap index fund was launched with no exit load, so the Motilal-specific load sensitivity from the midcap study is not carried over. Expenses embedded in NAV remain embedded. Stamp duty, other fees, investor taxes, minimum subscriptions and fractional-unit rounding are not separately modeled.','',
    'The recorded ETF scenarios retain STT of 0.10% and brokerage of 0%, 0.05% or 0.10%, charged on eligible buys and sells; LIQUIDBEES is excluded. These are the same flat sensitivity assumptions as the midcap comparison, not a statement of statutory ETF taxation.','',
    'Transactions require exact-date NAVs; absent transaction NAVs defer orders. Valuation uses the most recent observed NAV and never a future NAV. Business sessions are weekday index sessions, an approximation of actual fund dealing calendars. Both MF versions start with one unit of cash and make the first eligible subscription; the first simulated return is zero. The index reference is also seeded on that initial valuation date.','',
    '## What the numbers say','',
    sprintf('For SMA50, zero-interest cash has CAGR %.2f%%, Sharpe %.2f and maximum drawdown %.2f%%, versus %.2f%%, %.2f and %.2f%% with the overnight fund.',100*c50$CAGR,c50$Sharpe,100*c50$MaxDD,100*o50$CAGR,o50$Sharpe,100*o50$MaxDD),
    sprintf('The recorded ETF at 0.05%% brokerage has CAGR %.2f%%, Sharpe %.2f and maximum drawdown %.2f%%.',100*etf$CAGR,etf$Sharpe,100*etf$MaxDD),
    'Cash gives up overnight-fund interest but avoids its redemption delay and frozen defensive purchases. These trade-offs depend on the observed path. Differences from the recorded ETF also reflect intraday timing, ETF market prices versus scheme NAVs, and potentially different historical signals. They are not a clean estimate of mutual-fund implementation drag.','',
    '## Measurement and limitations','',
    if(nrow(missing)>0)sprintf('The portfolio history has gaps, including %d index sessions without valuations. Some trading costs may be excluded, so reported returns may be overstated and risk measures are approximate.',nrow(missing)) else 'The recorded portfolio valuation calendar covers every observed index session in the comparison. Transaction-cost and execution assumptions remain estimates.',
    'CAGR, volatility and Sharpe use 252 observations per year and a zero risk-free rate. Maximum drawdown is a positive loss magnitude and includes initial wealth of one. Calmar is CAGR divided by maximum drawdown. Intervening fund returns are compounded onto the recorded ETF valuation dates for comparisons; missing portfolio values are not fabricated. Native-calendar fund metrics are retained separately.','',
    'There is no PRE history through 2019-12-31 for this recorded portfolio. POST begins 2020-05-01, but the available comparison starts later; consequently POST and FULL contain the same observations. These are descriptive windows, not training and independent holdout samples.','',
    'The recorded account is a model portfolio, not a broker statement. Historical order cutoffs, funding credits, signal publication, cash flows and changes to the live rule are not independently verified. The reconstructed same-close signal may overstate attainable performance.','',tables,
    '## Annual returns','', '![Calendar-year compounded returns](annual_returns.png)','',
    'The first and last calendar years are partial. Annual bars compound observed daily returns.','',
    '## Why cash MF and recorded ETF returns need not match','',
    md_table(diagnostics), '',
    'The diagnostic replays replace the reconstruction\'s signal calendar with the recorded ETF sleeve calendar, or replace equity NAVs with ETF market closes. They retain the cash implementation\'s funding and purchase-day restrictions. The recorded calendar is known after the fact, so these controls are explanatory counterfactuals, not deployable alternatives or an additive attribution. Market-price deviations, mark quality and intraday fills need scrutiny before treating a closing-price replay as attainable.','',
    'The same-close MF signal retains its order-cutoff/look-ahead limitation in every diagnostic. Recorded ETF costs may offset part of its pre-cost advantage; removing MF STT alone does not resolve differences in trading dates and execution prices.','',
    'Sources: [Nippon Smallcap 250 launch terms](https://zfunds.in/m/nippon-india-nifty-smallcap-250-index-fund-nfo); [AMFI scheme identities](https://www.amfiindia.com/spages/NAVAll.txt).','')
  write_reader_report(lines,file.path(ROOT,'README.md'))
}
run_study<-function(cached=FALSE) {
  # Execute the read-only fixed-SMA50 study with cash and overnight alternatives.
  inp<-if(cached)readRDS(file.path(ROOT,'inputs.rds')) else fetch_inputs()
  stopifnot(identical(inp$model_id,MODEL_ID),identical(inp$equity_code,EQUITY_CODE),identical(inp$brokerages,BROKERAGES))
  saveRDS(inp,file.path(ROOT,'inputs.rds'))
  raw<-inp$raw
  for(x in raw)stopifnot(!anyDuplicated(index(x)),!is.unsorted(index(x)))
  valued<-lapply(raw,function(x)x[is.finite(as.numeric(x$MODEL_PX))])
  stopifnot(all(vapply(valued,function(x)all(is.finite(x$MODEL_RET_BRK)),logical(1))))
  dates<-as.Date(index(valued[[1]]));start<-min(dates);end<-max(dates)
  stopifnot(all(vapply(valued,function(x)identical(as.Date(index(x)),dates),logical(1))))
  etf<-xts(do.call(cbind,lapply(valued,function(x)as.numeric(x$MODEL_RET_BRK))),dates);colnames(etf)<-ETF_LABELS
  stopifnot(all(etf[,1]>=etf[,2]-1e-12),all(etf[,2]>=etf[,3]-1e-12))
  excluded<-data.frame(Date=as.character(index(raw[[1]])[!is.finite(as.numeric(raw[[1]]$MODEL_PX))]))
  px<-inp$index;px$TIME_STAMP<-as.Date(px$TIME_STAMP)
  k<-match(dates,px$TIME_STAMP);stopifnot(!anyNA(k))
  levels<-px$PX_CLOSE[k];benchmark<-xts(c(0,levels[-1]/head(levels,-1)-1),dates)
  colnames(benchmark)<-INDEX_NAME
  paths<-list();signals<-list()
  for(n in LOOKBACKS) {
    g<-smallcap_signals(px,start,end,n);signals[[as.character(n)]]<-g
    risk<-rep(EQUITY_CODE,nrow(g));cash<-rep(OVERNIGHT_CODE,nrow(g))
    paths[[paste0('MF SMA',n,' Overnight')]]<-mf_engine(g$TIME_STAMP,g$Signal,inp$nav,risk,cash,mo_load=0,delay=1L,stt=.00001)
    paths[[paste0('MF SMA',n,' Cash')]]<-cash_engine(g$TIME_STAMP,g$Signal,inp$nav,risk,mo_load=0,stt=.00001)
  }
  parts<-lapply(paths,function(p)align_returns(p$ledger,dates))
  combined<-Reduce(function(a,b)merge(a,b,join='inner'),c(list(etf,benchmark),parts))
  colnames(combined)<-c(ETF_LABELS,INDEX_NAME,names(paths));stopifnot(ncol(combined)==6L,all(is.finite(combined)))
  grid<-signals[[1]]$TIME_STAMP
  native<-xts(do.call(cbind,lapply(paths,function(p)p$ledger$Return)),grid);colnames(native)<-names(paths)
  missing<-data.frame(Date=as.character(grid[!grid%in%dates]))
  write.csv(missing,file.path(ROOT,'missing_valuation_sessions.csv'),row.names=FALSE)
  write.csv(excluded,file.path(ROOT,'excluded_dates.csv'),row.names=FALSE)
  write.csv(inp$metadata,file.path(ROOT,'portfolio_metadata.csv'),row.names=FALSE)
  write.csv(inp$nav |> group_by(SCHEME_CODE,SCHEME_NAME) |> summarise(FirstNAV=min(AS_OF),LastNAV=max(AS_OF),N=n(),.groups='drop'),file.path(ROOT,'source_coverage.csv'),row.names=FALSE)
  write.csv(data.frame(Date=as.character(dates),coredata(combined),check.names=FALSE),file.path(ROOT,'daily_returns.csv'),row.names=FALSE)
  saveRDS(combined,file.path(ROOT,'daily_returns.rds'))
  write.csv(data.frame(Date=as.character(grid),coredata(native),check.names=FALSE),file.path(ROOT,'mf_native_daily_returns.csv'),row.names=FALSE)
  for(name in names(paths)) {
    slug<-gsub(' ','_',tolower(name))
    write.csv(paths[[name]]$ledger,file.path(ROOT,paste0(slug,'_ledger.csv')),row.names=FALSE)
    write.csv(paths[[name]]$events,file.path(ROOT,paste0(slug,'_trades.csv')),row.names=FALSE)
  }
  saveRDS(list(paths=paths,signals=signals,returns=combined,native=native,
    config=list(lookbacks=LOOKBACKS,signal_lag=0L,delay=1L,equity_code=EQUITY_CODE,overnight_code=OVERNIGHT_CODE,stt=.00001,start=start,end=end)),file.path(ROOT,'checkpoint.rds'))
  all<-list()
  for(w in names(WINDOWS)) {
    x<-combined[WINDOWS[[w]]]
    if(nrow(x)==0L) {
      empty<-metrics(combined[,1],'full',colnames(combined)[1])[FALSE,]
      write.csv(empty,file.path(ROOT,paste0('metrics_',w,'.csv')),row.names=FALSE)
      next
    }
    m<-bind_rows(lapply(seq_len(ncol(x)),function(j)metrics(x[,j],w,colnames(x)[j])))
    all[[w]]<-m;write.csv(m,file.path(ROOT,paste0('metrics_',w,'.csv')),row.names=FALSE)
    render_table(m,w,'metrics');plot_series(x,paste('Smallcap SMA: overview |',toupper(w)),file.path(ROOT,paste0('cumulative_',w,'.png')))
    for(n in LOOKBACKS) {
      family<-x[,c(1:4,which(colnames(x)%in%paste0('MF SMA',n,c(' Overnight',' Cash'))))]
      plot_series(family,paste('Smallcap SMA',n,'|',toupper(w)),file.path(ROOT,paste0('sma',n,'_cumulative_',w,'.png')))
    }
    y<-native[WINDOWS[[w]]]
    nm<-bind_rows(lapply(seq_len(ncol(y)),function(j)metrics(y[,j],w,colnames(y)[j])))
    write.csv(nm,file.path(ROOT,paste0('mf_native_metrics_',w,'.csv')),row.names=FALSE)
  }
  m<-bind_rows(all);write.csv(m,file.path(ROOT,'metrics.csv'),row.names=FALSE)
  annual<-bind_rows(lapply(split(seq_len(nrow(combined)),format(index(combined),'%Y')),function(ii)
    data.frame(Year=format(index(combined)[ii[1]],'%Y'),Series=colnames(combined),N=length(ii),Return=apply(coredata(combined[ii]),2,function(v)prod(1+v)-1))))
  write.csv(annual,file.path(ROOT,'annual_returns.csv'),row.names=FALSE)
  p<-ggplot(annual,aes(Year,Return,fill=Series))+geom_col(position='dodge')+scale_fill_viridis_d(end=.9)+
    scale_y_continuous(labels=scales::percent)+theme_economist()+
    theme(legend.position='bottom',legend.title=element_blank())+guides(fill=guide_legend(nrow=3))+
    labs(title='Smallcap recorded and reconstructed portfolios: annual returns',subtitle='MF same-close proxy: cutoff/look-ahead limitation; first and last years partial',x='',y='Compounded return',caption='@StockViz')
  ggsave(file.path(ROOT,'annual_returns.png'),p,width=14,height=8,dpi=140)
  diagnostics<-run_diagnostics(inp,signals,paths,dates)
  report_findings(inp,m,missing,excluded,paths,annual,diagnostics)
  stopifnot(nrow(m)==12L)
  print(m[m$Window=='full',],row.names=FALSE)
  cat('Native sessions:',nrow(native),'| matched:',nrow(combined),'| missing valuations:',nrow(missing),'| excluded trade-only dates:',nrow(excluded),'\n')
}
run_diagnostics<-function(inp,signals,paths,dates) {
  # Compare tax, observed calendar and exchange-price effects without claiming live rule parity.
  trades<-inp$trades;trades$DS<-as.Date(trades$TIME_STAMP)
  schedule<-rep(NA,length(signals[[1]]$TIME_STAMP));grid<-signals[[1]]$TIME_STAMP
  buys<-trades[trades$QUANTITY>0,]
  for(i in seq_len(nrow(buys))) {j<-match(buys$DS[i],grid);if(!is.na(j))schedule[j]<-buys$SYMBOL[i]!='LIQUIDBEES'}
  # Before the first recorded purchase the account is seeded cash, not an inferred position.
  schedule<-zoo::na.locf(schedule,na.rm=FALSE);schedule[is.na(schedule)]<-FALSE
  risk<-rep(EQUITY_CODE,length(grid))
  out<-list();native_paths<-list()
  for(n in LOOKBACKS) {
    sig<-signals[[as.character(n)]]$Signal
    native_paths[[paste0('Cash SMA',n,' no STT')]]<-cash_engine(grid,sig,inp$nav,risk,stt=0)
    price_nav<-data.frame(SCHEME_CODE=EQUITY_CODE,SCHEME_NAME=unique(inp$prices$SYMBOL),AS_OF=as.Date(inp$prices$TIME_STAMP),NAV=inp$prices$PX_CLOSE)
    native_paths[[paste0('ETF closes SMA',n,' Cash')]]<-cash_engine(grid,sig,price_nav,risk,stt=.00001)
  }
  native_paths[['MF Cash: recorded switch calendar']]<-cash_engine(grid,schedule,inp$nav,risk,stt=.00001)
  for(name in names(native_paths))out[[name]]<-align_returns(native_paths[[name]]$ledger,dates)
  gross<-inp$raw[[1]]$MODEL_RET;gross<-gross[is.finite(as.numeric(gross))]
  stopifnot(identical(as.Date(index(gross)),dates));out[['Recorded ETF before modeled costs']]<-gross
  m<-bind_rows(lapply(names(out),function(name)metrics(out[[name]],'full',name)))
  write.csv(m,file.path(ROOT,'diagnostic_metrics.csv'),row.names=FALSE)
  saveRDS(list(paths=native_paths,schedule=schedule),file.path(ROOT,'diagnostic_checkpoint.rds'))
  m
}
if(sys.nframe()==0L)run_study('--cached'%in%commandArgs(trailingOnly=TRUE))
