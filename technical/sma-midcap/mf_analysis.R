#!/usr/bin/env Rscript
# Research reconstruction: dated fund succession with delayed mutual-fund execution.
source('/mnt/data/blog/technical/sma-midcap/analysis.R')
source('/mnt/data/blog/technical/sma-midcap/execution_notes.R')

MF_START <- as.Date('2017-03-14')
MF_CODES <- c(114456L,147622L,148726L,119110L,145810L)
MF_NAMES <- c('Motilal Oswal Nifty Midcap 100 ETF',
  'Motilal Oswal Nifty Midcap 150 Index Fund - Direct Growth',
  'Nippon India Nifty Midcap 150 Index Fund - Direct Growth',
  'HDFC Overnight Fund - Direct Growth (formerly CM Call Plan)',
  'Nippon India Overnight Fund - Direct Growth')
MF_LABELS <- c('MF SMA20 (STT only)','MF SMA20 (+MO load)')

mf_validate_nav <- function(nav) {
  # Keep native dated observations unique, sorted, finite and strictly positive.
  nav$AS_OF <- as.Date(nav$AS_OF)
  nav <- nav[order(nav$SCHEME_CODE,nav$AS_OF),]
  stopifnot(!anyDuplicated(nav[,c('SCHEME_CODE','AS_OF')]),
    all(is.finite(nav$NAV)),all(nav$NAV>0))
  nav
}
mf_fetch <- function() {
  # Read the five exact requested/predecessor schemes and index warm-up; never write SQL.
  con <- connect_db(FALSE); on.exit(odbcClose(con))
  nav <- query(con,paste0('select SCHEME_CODE,SCHEME_NAME,AS_OF,NAV from MF_NAV_HISTORY where SCHEME_CODE in (',
    paste(MF_CODES,collapse=','),") and AS_OF >= '2016-12-01' order by SCHEME_CODE,AS_OF"))
  px <- query(con,"select TIME_STAMP,PX_CLOSE from BHAV_INDEX where INDEX_NAME='NIFTY MIDCAP 150 TR' and TIME_STAMP >= '2016-12-01' order by TIME_STAMP")
  list(nav=mf_validate_nav(nav),index=px,retrieved=as.character(Sys.time()))
}
mf_sources <- function(nav,dates,codes) {
  # Activate each successor only on/after its first observed NAV, not its NFO date.
  starts <- vapply(codes,function(code)as.numeric(min(nav$AS_OF[nav$SCHEME_CODE==code])),numeric(1))
  stopifnot(!is.unsorted(starts),starts[1]<=as.numeric(min(dates)))
  codes[findInterval(as.numeric(dates),starts)]
}
mf_signal_grid <- function(px,start,end,lag_sessions=0L) {
  # Build the user-approved same-close proxy, or an explicit prior-close diagnostic.
  stopifnot(lag_sessions %in% c(0L,1L))
  px$TIME_STAMP<-as.Date(px$TIME_STAMP)
  px$SMA20<-as.numeric(TTR::SMA(px$PX_CLOSE,n=20))
  px$Decision<-px$PX_CLOSE>px$SMA20
  px$Effective<-if(lag_sessions==0L)px$Decision else c(NA,head(px$Decision,-1))
  px$SignalDate<-if(lag_sessions==0L)px$TIME_STAMP else c(as.Date(NA),head(px$TIME_STAMP,-1))
  px[px$TIME_STAMP>=start&px$TIME_STAMP<=end,]
}
mf_engine <- function(dates, effective_signal, nav, risk_codes, cash_codes,
                      mo_load=0, delay=1L, stt=0.001/100) {
  # Execute the supplied signal at same-date NAV; defer replacement by configured sessions.
  nav <- mf_validate_nav(nav)
  dates<-as.Date(dates)
  stopifnot(length(dates)==length(effective_signal),length(risk_codes)==length(dates),
    length(cash_codes)==length(dates),!anyNA(effective_signal),delay>=1,stt>=0,
    !anyDuplicated(dates),!is.unsorted(dates))
  books<-split(nav,nav$SCHEME_CODE)
  is_business<-!weekdays(dates) %in% c('Saturday','Sunday')
  business_number<-cumsum(is_business)
  held<-0L; units<-0; cash<-1; receivable<-0; pending<-FALSE
  destination<-FALSE; due<-Inf; buy_row<-0L; bought_date<-as.Date(NA)
  previous<-1; ledger<-vector('list',length(dates)); events<-list(); n_events<-0L
  for(i in seq_along(dates)) {
    dt<-dates[i]; event<-'HOLD'; fee<-0; load<-0; turnover<-0
    target<-if(effective_signal[i])risk_codes[i] else cash_codes[i]
    # Exact transaction NAVs are mandatory; stale marks never become trade prices.
    available<-function(code) {
      b<-books[[as.character(code)]]
      if(is.null(b))return(FALSE)
      dt %in% b$AS_OF
    }
    price<-function(code) {
      b<-books[[as.character(code)]]
      k<-findInterval(as.numeric(dt),as.numeric(b$AS_OF))
      if(k==0L)stop('No past NAV for held fund')
      list(value=b$NAV[k],date=b$AS_OF[k])
    }
    if(held!=0L && held!=target && i>buy_row && is_business[i] && available(held)) {
      value<-units*price(held)$value
      equity_sale<-held %in% MF_CODES[1:3]
      fee<-if(equity_sale)value*stt else 0
      age<-as.numeric(dt-bought_date)
      load<-if(held==147622L && age<=15)value*mo_load else 0
      receivable<-value-fee-load; stopifnot(receivable>0)
      n_events<-n_events+1L
      events[[n_events]]<-data.frame(Date=as.character(dt),Side='SELL',Code=held,
        Units=units,NAV=price(held)$value,Notional=value,STT=fee,ExitLoad=load,
        HoldingDays=age,Destination=if(effective_signal[i])'equity' else 'overnight',
        Reason=if((held %in% risk_codes)==isTRUE(effective_signal[i]))'fund succession' else 'SMA switch')
      turnover<-value; held<-0L; units<-0; cash<-0
      pending<-TRUE; destination<-effective_signal[i]; due<-business_number[i]+delay
      event<-'SELL'
    } else if(held==0L && is_business[i]) {
      purchase_code<-if(pending) {
        if(destination)risk_codes[i] else cash_codes[i]
      } else target
      if((!pending || business_number[i]>=due) && available(purchase_code)) {
        if(pending) {cash<-cash+receivable;receivable<-0;pending<-FALSE}
        value<-cash; units<-cash/price(purchase_code)$value
        held<-purchase_code;cash<-0;buy_row<-i;bought_date<-dt
        n_events<-n_events+1L
        events[[n_events]]<-data.frame(Date=as.character(dt),Side='BUY',Code=held,
          Units=units,NAV=price(held)$value,Notional=value,STT=0,ExitLoad=0,
          HoldingDays=0,Destination=if(held %in% MF_CODES[1:3])'equity' else 'overnight',
          Reason=if(i==1L)'initial subscription' else 'settled replacement')
        turnover<-value;event<-'BUY'
      } else event<-if(pending)'PENDING' else 'WAIT_NAV'
    }
    mark<-if(held!=0L)price(held) else list(value=0,date=as.Date(NA))
    fund_value<-units*mark$value; wealth<-fund_value+cash+receivable
    stopifnot(is.finite(wealth),wealth>0,units>=0,cash>=0,receivable>=0,
      !(held!=0L && pending))
    ledger[[i]]<-data.frame(Date=as.character(dt),Signal=effective_signal[i],
      TargetCode=target,HeldCode=held,Units=units,MarkNAV=mark$value,
      MarkDate=as.character(mark$date),FundValue=fund_value,Cash=cash,
      Receivable=receivable,Pending=pending,DueBusinessNumber=if(pending)due else NA_real_,
      BusinessNumber=business_number[i],Event=event,STT=fee,ExitLoad=load,
      TradedNotional=turnover,Wealth=wealth,Return=wealth/previous-1)
    previous<-wealth
  }
  list(ledger=bind_rows(ledger),events=bind_rows(events))
}
mf_comparison <- function(ledger,base) {
  # Compound all native MF sessions into exact ETF valuation intervals without zero fill.
  dates<-as.Date(ledger$Date); wanted<-as.Date(index(base))
  k<-match(wanted,dates);stopifnot(!anyNA(k))
  wealth<-ledger$Wealth[k]
  xts(wealth/c(1,head(wealth,-1))-1,wanted)
}
mf_plot <- function(retList,title,subtitle,outPath) {
  # Reuse the house panels with darkened viridis colors for readable end labels.
  p<-plotCumDrawdown(retList,title=title,subtitle=subtitle,outPath=outPath,save=FALSE)
  colors<-viridis::viridis(length(retList),end=.9)
  colors<-apply(grDevices::col2rgb(colors)*.68,2,function(v)grDevices::rgb(v[1],v[2],v[3],maxColorValue=255))
  colors<-setNames(colors,names(retList))
  for(k in 1:2)p[[k]]<-suppressMessages(p[[k]]+scale_color_manual(values=colors))
  ggsave(outPath,p,width=13,height=8.5,dpi=140)
  invisible(p)
}
mf_update_readme <- function(section) {
  # Replace one owned section and preserve the recorded ETF report verbatim.
  path<-file.path(OUT,'README.md'); text<-readLines(path)
  # Preserve the separately owned zero-interest-cash research when refreshing this section.
  ca<-which(text=='<!-- CASH_COMPARISON_BEGIN -->');cb<-which(text=='<!-- CASH_COMPARISON_END -->')
  stopifnot(length(ca)==length(cb),length(ca)<=1L)
  if(length(ca) && !any(section=='<!-- CASH_COMPARISON_BEGIN -->')) {
    stopifnot(cb>ca)
    section<-c(section,'',text[seq(ca,cb)],'')
  }
  begin<-'<!-- MF_COMPARISON_BEGIN -->'; end<-'<!-- MF_COMPARISON_END -->'
  a<-which(text==begin);b<-which(text==end)
  stopifnot(length(a)==length(b),length(a)<=1L)
  if(length(a)) {stopifnot(b>a);text<-text[-seq(a,b)]}
  while(length(text)&&tail(text,1)=='')text<-head(text,-1)
  write_reader_report(c(text,'',begin,section,end,''),path)
}
run_mf_analysis <- function(cached=FALSE) {
  # Build both cost assumptions on one continuous ledger, then extend comparison artifacts.
  inp<-if(cached)readRDS(file.path(OUT,'mf_inputs.rds')) else mf_fetch()
  inp$nav<-mf_validate_nav(inp$nav)
  saveRDS(inp,file.path(OUT,'mf_inputs.rds'))
  px<-inp$index;px$TIME_STAMP<-as.Date(px$TIME_STAMP)
  stopifnot(!is.unsorted(px$TIME_STAMP),!anyDuplicated(px$TIME_STAMP),all(px$PX_CLOSE>0))
  base<-readRDS(file.path(OUT,'daily_returns.rds'))
  last_dt<-as.Date(last(index(base)))
  grid<-mf_signal_grid(px,MF_START,last_dt)
  stopifnot(first(grid$TIME_STAMP)==MF_START,!anyNA(grid$Effective))
  equity<-mf_sources(inp$nav,grid$TIME_STAMP,MF_CODES[1:3])
  overnight<-mf_sources(inp$nav,grid$TIME_STAMP,MF_CODES[4:5])
  source_rows<-data.frame(Date=as.character(grid$TIME_STAMP),SignalDate=as.character(grid$SignalDate),
    IndexClose=grid$PX_CLOSE,SMA20=grid$SMA20,EffectiveSignal=grid$Effective,
    EquityCode=equity,OvernightCode=overnight)
  write.csv(source_rows,file.path(OUT,'mf_signals_sources.csv'),row.names=FALSE)
  paths<-lapply(c(0,.01),function(load)mf_engine(grid$TIME_STAMP,grid$Effective,inp$nav,
    equity,overnight,mo_load=load))
  native<-xts(do.call(cbind,lapply(paths,function(x)x$ledger$Return)),grid$TIME_STAMP)
  colnames(native)<-MF_LABELS
  saveRDS(list(paths=paths,returns=native,config=list(stt=.001/100,delay=1L,signal_lag=0L,
    signal_contract="same-close proxy; cutoff/look-ahead limitation",
    sma=20L,start=MF_START,loads=c(0,.01)),sources=source_rows),file.path(OUT,'mf_checkpoint.rds'))
  for(j in seq_along(paths)) {
    suffix<-if(j==1)'stt_only' else 'mo_load'
    write.csv(paths[[j]]$ledger,file.path(OUT,paste0('mf_ledger_',suffix,'.csv')),row.names=FALSE)
    write.csv(paths[[j]]$events,file.path(OUT,paste0('mf_trades_',suffix,'.csv')),row.names=FALSE)
  }
  write.csv(data.frame(Date=as.character(index(native)),coredata(native),check.names=FALSE),
    file.path(OUT,'mf_native_daily_returns.csv'),row.names=FALSE)
  matched<-lapply(paths,function(x)mf_comparison(x$ledger,base))
  combined<-Reduce(function(a,b)merge(a,b,join='inner'),c(list(base),matched))
  colnames(combined)<-c(colnames(base),MF_LABELS)
  stopifnot(nrow(combined)==nrow(base),all(is.finite(combined)),
    isTRUE(all.equal(coredata(combined[,1:4]),coredata(base),check.attributes=FALSE)))
  saveRDS(combined,file.path(OUT,'comparison_daily_returns.rds'))
  write.csv(data.frame(Date=as.character(index(combined)),coredata(combined),check.names=FALSE),
    file.path(OUT,'comparison_daily_returns.csv'),row.names=FALSE)
  all_metrics<-list();native_metrics<-list()
  for(w in names(WINDOWS)) {
    x<-combined[WINDOWS[[w]]]
    m<-bind_rows(lapply(seq_len(ncol(x)),function(j)metrics(x[,j],w,colnames(x)[j])))
    all_metrics[[w]]<-m
    write.csv(m,file.path(OUT,paste0('comparison_metrics_',w,'.csv')),row.names=FALSE)
    tab<-m |> select(Series,CAGR,Volatility,Sharpe,MaxDD,Calmar) |> gt() |>
      tab_header(title=paste('ETF records vs reconstructed SMA20:',toupper(w)),
        subtitle=paste(first(index(x)),'to',last(index(x)),'| identical valuation dates')) |>
      fmt_percent(columns=c(CAGR,Volatility,MaxDD),decimals=2) |>
      fmt_number(columns=c(Sharpe,Calmar),decimals=2) |>
      data_color(columns=c(CAGR,Sharpe,Calmar),palette=c('#FADBD8','#D5F5E3')) |>
      data_color(columns=c(Volatility,MaxDD),palette=c('#D5F5E3','#FADBD8')) |>
      tab_style(style=cell_fill('#E3F2FD'),locations=cells_column_labels()) |>
      cols_label(Volatility='Ann. vol.',MaxDD='Max DD') |>
      tab_source_note('@StockViz | MF same-close proxy: cutoff/look-ahead limitation. Sale STT 0.001%; +MO load is sensitivity.') |>
      tab_options(table.font.size=15,table.width=px(1080))
    gtsave(tab,file.path(OUT,paste0('comparison_metrics_',w,'.html')))
    gtsave(tab,file.path(OUT,paste0('comparison_metrics_',w,'.png')),vwidth=1180,vheight=650)
    parts<-setNames(lapply(seq_len(ncol(x)),function(j)x[,j]),colnames(x))
    mf_plot(parts,title=paste('Midcap SMA20: recorded vs reconstructed |',toupper(w)),
      subtitle=paste(first(index(x)),'to',last(index(x)),'| Same-close proxy; next-business-day buy; cutoff not verified'),
      outPath=file.path(OUT,paste0('comparison_cumulative_',w,'.png')))
    y<-native[WINDOWS[[w]]]
    native_metrics[[w]]<-bind_rows(lapply(seq_len(ncol(y)),function(j)metrics(y[,j],w,colnames(y)[j])))
    write.csv(native_metrics[[w]],file.path(OUT,paste0('mf_native_metrics_',w,'.csv')),row.names=FALSE)
    # A family-only figure keeps close endpoints legible beside the six-line overview.
    sub<-x[,c(4,5,6)];colnames(sub)<-c('NIFTY MIDCAP 150 TR',MF_LABELS)
    mf_plot(setNames(lapply(seq_len(ncol(sub)),function(j)sub[,j]),colnames(sub)),
      title=paste('Reconstructed fund SMA20 |',toupper(w)),
      subtitle=paste(first(index(x)),'to',last(index(x)),'| Same-close proxy: cutoff/look-ahead limitation'),
      outPath=file.path(OUT,paste0('mf_cumulative_',w,'.png')))
  }
  m<-bind_rows(all_metrics);write.csv(m,file.path(OUT,'comparison_metrics.csv'),row.names=FALSE)
  annual<-bind_rows(lapply(split(seq_len(nrow(combined)),format(index(combined),'%Y')),function(ii)
    data.frame(Year=format(index(combined)[ii[1]],'%Y'),Series=colnames(combined),N=length(ii),
      Return=apply(coredata(combined[ii]),2,function(v)prod(1+v)-1))))
  write.csv(annual,file.path(OUT,'comparison_annual_returns.csv'),row.names=FALSE)
  p<-ggplot(annual,aes(Year,Return,fill=Series))+geom_col(position='dodge')+
    scale_fill_viridis_d(end=.9)+scale_y_continuous(labels=scales::percent)+
    theme_economist()+theme(legend.position='bottom',legend.title=element_blank())+
    guides(fill=guide_legend(nrow=2))+
    labs(title='Recorded ETFs and reconstructed fund SMA20: annual returns',
      subtitle='Same-close MF proxy: cutoff/look-ahead limitation; first and last years partial',
      x='',y='Compounded return',caption='@StockViz')
  ggsave(file.path(OUT,'comparison_annual_returns.png'),p,width=13,height=8,dpi=140)
  coverage<-bind_rows(lapply(seq_along(MF_CODES),function(j) {
    a<-inp$nav[inp$nav$SCHEME_CODE==MF_CODES[j],]
    data.frame(Code=MF_CODES[j],Fund=MF_NAMES[j],FirstNAV=as.character(min(a$AS_OF)),
      LastNAV=as.character(max(a$AS_OF)),N=nrow(a))
  }))
  write.csv(coverage,file.path(OUT,'mf_source_coverage.csv'),row.names=FALSE)
  f<-m[m$Window=='full',];a<-f[f$Series==MF_LABELS[1],];b<-f[f$Series==MF_LABELS[2],]
  post<-m[m$Window=='post'&m$Series==MF_LABELS[1],]
  etf<-f[f$Series==LABELS[2],]
  events<-paths[[1]]$events
  section<-c('## Reconstructed mutual-fund-style SMA20 system','',
    'This added series is an explicitly idealized, same-close-signal research backtest, unlike the recorded live ETF model-account series above. It uses observed scheme NAVs but does not verify that the completed closing signal was available before the same-day order cutoff. Before September 2019 it uses an ETF NAV as an explicitly hypothetical mutual-fund-style proxy; it is not a tradable all-mutual-fund history.','',
    '### Source chain and splice ownership','',
    '| Sleeve | Scheme | Active source interval |','|---|---|---|',
    '| Equity | 114456 Motilal Oswal Nifty Midcap 100 ETF | 2017-03-14 through 2019-09-10 |',
    '| Equity | 147622 Motilal Oswal Nifty Midcap 150 Index Fund - Direct Growth | 2019-09-11 through 2021-02-22 |',
    '| Equity | 148726 Nippon India Nifty Midcap 150 Index Fund - Direct Growth | 2021-02-23 onward |',
    '| Defensive | 119110 HDFC Overnight Direct Growth, formerly HDFC CM Call Plan | 2017-03-14 through 2018-12-18 |',
    '| Defensive | 145810 Reliance/Nippon India Overnight Direct Growth | 2018-12-19 onward |','',
    'The dates above activate the preferred source, not an instantaneous holding replacement. If invested in an outgoing scheme, the engine redeems it at the first eligible exact-date NAV, waits for the configured settlement gap, then subscribes to the successor. If that sleeve is not held, the next purchase uses its then-active scheme. Every migration is in the trade ledger. It never divides NAVs belonging to different schemes. HDFC/CM Call supplies observed pre-Nippon defensive returns; no defensive ETF is used. The HDFC scheme was renamed/reclassified in 2018, so its earlier history is a predecessor proxy rather than proof that today\'s formal overnight mandate applied unchanged.','',
    '### Timing and accounting contract','',
    'The signal is NIFTY MIDCAP 150 TR close strictly above its trailing 20 observed index-session SMA; equality selects the defensive fund. Per the corrected user-approved convention, the final close is a same-day signal proxy: a Friday signal redeems the held fund at Friday NAV, then buys the destination at Monday NAV, assuming no holiday or missing NAV. The final close is not known before the same-day MF cutoff; this is an explicit cutoff/look-ahead limitation, not a verified executable strategy. An initial unit of cash subscribes at the first eligible NAV on 2017-03-14; the first simulated return is zero.','',
    'For every sleeve change or mandatory scheme migration, redeem at signal-date T NAV; proceeds are non-interest-bearing pending cash until the destination purchase at the next eligible business-session NAV (T+1). The destination sleeve remains frozen when selling: an intervening reversal does not cancel a pending switch. A purchase cannot be sold that day; the earliest reversal is the following eligible day. This one-session delay applies symmetrically to equity and overnight sales as a declared modeling convention; actual historical funding eligibility is not verified.','',
    'Business sessions are weekday NIFTY MIDCAP 150 index sessions; special weekend exchange sessions may affect the SMA and marks but do not permit MF orders. Exact-date NAVs are mandatory for every buy and sell; missing transaction NAVs defer execution. Economic holdings are marked with the most recent observed NAV, never a future NAV. Daily marks may therefore be stale across fund holidays, but stale marks cannot be execution prices. The historical table has no NAV publication or order timestamps. Same-date closing-signal execution is explicitly idealized and may overstate performance; actual historical cutoff/funding eligibility is not verified.','',
    'Equity redemptions pay STT of 0.001% (decimal 0.00001). There is no STT on buys or on either defensive scheme. The ETF-NAV proxy receives the same hypothetical equity-sale STT and MF timing, not actual ETF brokerage/spread/tax treatment. The new arm has no brokerage; do not interpret differences from the ETF cost scenarios as a controlled instrument-only experiment. Fund expenses and tracking error embedded in NAV are retained.','',
    'The requested STT-only case omits exit loads. A separate +MO load sensitivity assumes 1% on Motilal 150 redemptions held 15 calendar days or less, including migration redemptions. This applies the observed published schedule throughout its 2019-2021 segment as an explicit assumption, not a verified historical load series. No other exit loads, purchase stamp duty, GST, investor capital-gains tax, fractional-unit rounding, minimum subscriptions, spreads or market impact are modeled. The load sensitivity is more conservative but neither case is an audited executable investor return.','',
    '### Measured findings','',
    sprintf('On the exact ETF-account observation dates, the reconstructed STT-only arm has full-period CAGR %.2f%%, Sharpe %.2f and maximum drawdown %.2f%%. With the assumed Motilal exit load, these become %.2f%%, %.2f and %.2f%%.',100*a$CAGR,a$Sharpe,100*a$MaxDD,100*b$CAGR,b$Sharpe,100*b$MaxDD),
    sprintf('The recorded ETF arm at 0.05%% brokerage has full-period CAGR %.2f%%, Sharpe %.2f and maximum drawdown %.2f%%. The reconstruction is %+.2f percentage points different in CAGR; different source histories, defensive returns, execution and costs all contribute.',100*etf$CAGR,etf$Sharpe,100*etf$MaxDD,100*(a$CAGR-etf$CAGR)),
    sprintf('For POST, the STT-only reconstruction has CAGR %.2f%%, Sharpe %.2f and maximum drawdown %.2f%%. These windows describe a fixed rule, not a train-selected strategy or independent holdout.',100*post$CAGR,post$Sharpe,100*post$MaxDD),
    sprintf('The STT-only trade ledger contains %d purchases and %d redemptions. Pending-proceeds days are %.1f%% of native index sessions. At the final date the recorded simulation state is %s.',sum(events$Side=='BUY'),sum(events$Side=='SELL'),100*mean(paths[[1]]$ledger$Pending),tail(paths[[1]]$ledger$Event,1)),'',
    'The reconstruction runs on every observed index session from the original 2017-03-14 start. For combined figures, its intervening returns are compounded into the same dates as the recorded ETF accounts; the 51 missing portfolio valuations are not fabricated or filled with zero. Native complete-calendar returns and metrics are exported separately. Matched-date metrics can differ from native session metrics because missing account dates compress observations. Existing ETF-only charts and tables are unchanged.','',
    unlist(lapply(names(WINDOWS),function(w)c(paste0('### Matched ',toupper(w),' comparison'),'',
      md_table(m[m$Window==w,]),'',paste0('![Recorded and reconstructed comparison](comparison_cumulative_',w,'.png)'),'',
      'The lines share observation dates but not their execution or cost contracts. The lower panel shows window-rebased drawdown including initial wealth.','',
      paste0('![Matched performance metrics](comparison_metrics_',w,'.png)'),'',
      paste0('![Fund-family detail](mf_cumulative_',w,'.png)'),''))),
    '![Matched annual returns](comparison_annual_returns.png)','',
    '### Reproduce and verify','',
    'Run Rscript /mnt/data/blog/technical/sma-midcap/mf_tests.R, then Rscript /mnt/data/blog/technical/sma-midcap/mf_analysis.R for fresh source data. Add --cached to replay mf_inputs.rds. Run Rscript /mnt/data/blog/technical/sma-midcap/mf_verify.R for source, accounting and artifact checks.','',
    'The source tables remain read-only. mf_signals_sources.csv records signal dates, SMA and preferred scheme identity. mf_ledger_stt_only.csv and mf_ledger_mo_load.csv retain holdings, units, exact mark dates, cash, receivables, fees and wealth. mf_trades_*.csv records every execution. mf_checkpoint.rds and mf_inputs.rds preserve the run and raw observations. comparison_daily_returns.*, comparison_metrics_*.csv/HTML/PNG and comparison_cumulative_*.png extend the original comparisons; mf_native_daily_returns.csv and mf_native_metrics_*.csv retain the complete source calendar.','',
    'Sources: [Motilal scheme and exit load](https://www.motilaloswalmf.com/mutual-funds/motilal-oswal-nifty-midcap-150-index-fund); [HDFC predecessor name change](https://www.valueresearchonline.com/stories/35567/three-schemes-of-hdfc-mutual-fund-gets-renamed/); scheme identities checked against [AMFI NAV list](https://www.amfiindia.com/spages/NAVAll.txt).','')
  # Regenerate the diagnostic explanation inside its owned MF section when available.
  notes<-execution_notes(OUT)
  at<-which(section=='### Matched PRE comparison')
  if(length(notes)) {
    stopifnot(length(at)==1L)
    section<-c(section[seq_len(at-1L)],notes,section[seq(at,length(section))])
  }
  mf_update_readme(section)
  stopifnot(nrow(m)==18L)
  print(m,row.names=FALSE)
  cat('Native MF sessions:',nrow(native),'| Matched comparison sessions:',nrow(combined),'\n')
  invisible(list(paths=paths,metrics=m))
}
if(sys.nframe()==0L)run_mf_analysis('--cached' %in% commandArgs(trailingOnly=TRUE))
