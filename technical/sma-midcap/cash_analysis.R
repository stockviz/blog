#!/usr/bin/env Rscript
# Compare zero-interest settled cash with the existing overnight-fund reconstruction.
source('/mnt/data/blog/technical/sma-midcap/mf_analysis.R')

CASH_LABELS<-c('MF Cash (STT only)','MF Cash (+MO load)')
cash_engine<-function(dates,signal,nav,risk_codes,mo_load=0,stt=.001/100) {
  # Keep defensive capital as cash; buy at the signal NAV once sale proceeds are available.
  nav<-mf_validate_nav(nav);dates<-as.Date(dates)
  stopifnot(length(dates)==length(signal),length(dates)==length(risk_codes),
    !anyNA(signal),!anyDuplicated(dates),!is.unsorted(dates))
  books<-split(nav,nav$SCHEME_CODE)
  business<-!weekdays(dates)%in%c('Saturday','Sunday');bn<-cumsum(business)
  held<-0L;units<-0;cash<-1;receivable<-0;due<-Inf;buyrow<-0L
  bought<-as.Date(NA);previous<-1;ledger<-vector('list',length(dates));events<-list()
  for(i in seq_along(dates)) {
    dt<-dates[i];event<-'HOLD';fee<-0;load<-0;turnover<-0
    if(business[i] && receivable>0 && bn[i]>=due) {
      cash<-cash+receivable;receivable<-0;due<-Inf
    }
    price<-function(code) {
      # Use only the latest observed NAV for marks; exact is mandatory for an order.
      b<-books[[as.character(code)]]
      k<-findInterval(as.numeric(dt),as.numeric(b$AS_OF))
      if(k==0L)stop('No historical NAV for a selected scheme')
      list(nav=b$NAV[k],date=b$AS_OF[k],exact=b$AS_OF[k]==dt)
    }
    if(held!=0L && (!signal[i] || held!=risk_codes[i]) && i>buyrow && business[i]) {
      p<-price(held)
      if(p$exact) {
        value<-units*p$nav;fee<-value*stt
        age<-as.numeric(dt-bought)
        load<-if(held==147622L && age<=15)value*mo_load else 0
        receivable<-value-fee-load;stopifnot(receivable>0)
        events[[length(events)+1L]]<-data.frame(Date=as.character(dt),Side='SELL',Code=held,
          Units=units,NAV=p$nav,Notional=value,STT=fee,ExitLoad=load,HoldingDays=age,
          Reason=if(signal[i])'fund succession' else 'SMA to cash')
        held<-0L;units<-0;cash<-0;due<-bn[i]+1L;event<-'SELL';turnover<-value
      } else event<-'WAIT_SELL_NAV'
    } else if(held==0L && signal[i] && cash>0 && business[i]) {
      p<-price(risk_codes[i])
      if(p$exact) {
        value<-cash;units<-cash/p$nav;held<-risk_codes[i];cash<-0;buyrow<-i;bought<-dt
        events[[length(events)+1L]]<-data.frame(Date=as.character(dt),Side='BUY',Code=held,
          Units=units,NAV=p$nav,Notional=value,STT=0,ExitLoad=0,HoldingDays=0,
          Reason=if(i==1L)'initial subscription' else 'cash to equity at signal NAV')
        turnover<-value;event<-'BUY'
      } else event<-'WAIT_BUY_NAV'
    } else if(held==0L)event<-if(receivable>0)'PENDING' else 'CASH'
    p<-if(held!=0L)price(held) else list(nav=0,date=as.Date(NA))
    value<-units*p$nav;wealth<-value+cash+receivable
    stopifnot(is.finite(wealth),wealth>0,units>=0,cash>=0,receivable>=0,
      !(held!=0L && receivable>0))
    ledger[[i]]<-data.frame(Date=as.character(dt),Signal=signal[i],TargetCode=risk_codes[i],
      HeldCode=held,Units=units,MarkNAV=p$nav,MarkDate=as.character(p$date),FundValue=value,
      Cash=cash,Receivable=receivable,Pending=receivable>0,
      DueBusinessNumber=if(receivable>0)due else NA_real_,BusinessNumber=bn[i],Event=event,
      STT=fee,ExitLoad=load,TradedNotional=turnover,Wealth=wealth,Return=wealth/previous-1)
    previous<-wealth
  }
  list(ledger=bind_rows(ledger),events=bind_rows(events))
}
cash_update_report<-function(section) {
  # Own a nested cash section so both earlier report producers can preserve it.
  path<-file.path(OUT,'README.md');text<-readLines(path)
  # Retain the diagnostic-owned explanation when refreshing the cash comparison.
  ga<-which(text=='<!-- CASH_GAP_BEGIN -->');gb<-which(text=='<!-- CASH_GAP_END -->')
  stopifnot(length(ga)==length(gb),length(ga)<=1L)
  if(length(ga) && !any(section=='<!-- CASH_GAP_BEGIN -->')) {
    stopifnot(gb>ga)
    section<-c(section,'',text[seq(ga,gb)],'')
  }
  a<-which(text=='<!-- CASH_COMPARISON_BEGIN -->');b<-which(text=='<!-- CASH_COMPARISON_END -->')
  stopifnot(length(a)==length(b),length(a)<=1L)
  if(length(a)) {stopifnot(b>a);text<-text[-seq(a,b)]}
  at<-which(text=='<!-- MF_COMPARISON_END -->');stopifnot(length(at)==1L)
  while(at>1L && text[at-1L]=='') {text<-text[-(at-1L)];at<-at-1L}
  write_reader_report(c(text[seq_len(at-1L)],'', '<!-- CASH_COMPARISON_BEGIN -->',section,
    '<!-- CASH_COMPARISON_END -->','',text[seq(at,length(text))]),path)
}
run_cash_analysis<-function() {
  # Replay identical sources/signals with no defensive fund and generate matched comparisons.
  inp<-readRDS(file.path(OUT,'mf_inputs.rds'));cp<-readRDS(file.path(OUT,'mf_checkpoint.rds'))
  stopifnot(identical(cp$config$signal_lag,0L),identical(cp$config$delay,1L))
  sources<-cp$sources;d<-as.Date(sources$Date)
  paths<-lapply(c(0,.01),function(load)cash_engine(d,sources$EffectiveSignal,inp$nav,
    sources$EquityCode,mo_load=load))
  base<-readRDS(file.path(OUT,'comparison_daily_returns.rds'))
  native<-xts(do.call(cbind,lapply(paths,function(x)x$ledger$Return)),d);colnames(native)<-CASH_LABELS
  matched<-lapply(paths,function(p)mf_comparison(p$ledger,base))
  # Six lines keep cash, overnight, a representative recorded ETF and index legible.
  refcols<-c('Brokerage 0.05%','NIFTY MIDCAP 150 TR',MF_LABELS)
  combined<-Reduce(function(a,b)merge(a,b,join='inner'),c(list(base[,refcols]),matched))
  colnames(combined)<-c(refcols,CASH_LABELS)
  stopifnot(nrow(combined)==nrow(base),all(is.finite(combined)),
    isTRUE(all.equal(coredata(combined[,1:4]),coredata(base[,refcols]),check.attributes=FALSE)))
  saveRDS(list(paths=paths,returns=native,sources=sources,config=list(signal_lag=0L,
    sale_settlement=1L,cash_interest=0,stt=.001/100,loads=c(0,.01))),file.path(OUT,'cash_checkpoint.rds'))
  saveRDS(combined,file.path(OUT,'cash_comparison_returns.rds'))
  write.csv(data.frame(Date=as.character(index(combined)),coredata(combined),check.names=FALSE),
    file.path(OUT,'cash_comparison_returns.csv'),row.names=FALSE)
  write.csv(data.frame(Date=as.character(d),coredata(native),check.names=FALSE),
    file.path(OUT,'cash_native_daily_returns.csv'),row.names=FALSE)
  for(j in seq_along(paths)) {
    suffix<-if(j==1)'stt_only' else 'mo_load'
    write.csv(paths[[j]]$ledger,file.path(OUT,paste0('cash_ledger_',suffix,'.csv')),row.names=FALSE)
    write.csv(paths[[j]]$events,file.path(OUT,paste0('cash_trades_',suffix,'.csv')),row.names=FALSE)
  }
  all<-list()
  for(w in names(WINDOWS)) {
    x<-combined[WINDOWS[[w]]]
    m<-bind_rows(lapply(seq_len(ncol(x)),function(j)metrics(x[,j],w,colnames(x)[j])))
    all[[w]]<-m
    write.csv(m,file.path(OUT,paste0('cash_comparison_metrics_',w,'.csv')),row.names=FALSE)
    y<-native[WINDOWS[[w]]]
    nm<-bind_rows(lapply(seq_len(ncol(y)),function(j)metrics(y[,j],w,colnames(y)[j])))
    write.csv(nm,file.path(OUT,paste0('cash_native_metrics_',w,'.csv')),row.names=FALSE)
    tab<-m |> select(Series,CAGR,Volatility,Sharpe,MaxDD,Calmar) |> gt() |>
      tab_header(title=paste('SMA20: cash vs overnight |',toupper(w)),
        subtitle=paste(first(index(x)),'to',last(index(x)),'| matched valuation dates')) |>
      fmt_percent(columns=c(CAGR,Volatility,MaxDD),decimals=2) |>
      fmt_number(columns=c(Sharpe,Calmar),decimals=2) |>
      data_color(columns=c(CAGR,Sharpe,Calmar),palette=c('#FADBD8','#D5F5E3')) |>
      data_color(columns=c(Volatility,MaxDD),palette=c('#D5F5E3','#FADBD8')) |>
      tab_style(style=cell_fill('#E3F2FD'),locations=cells_column_labels()) |>
      cols_label(Volatility='Ann. vol.',MaxDD='Max DD') |>
      tab_source_note('@StockViz | Same-close MF proxy: cutoff/look-ahead limitation; cash interest 0%.') |>
      tab_options(table.font.size=15,table.width=px(1080))
    gtsave(tab,file.path(OUT,paste0('cash_comparison_metrics_',w,'.html')))
    gtsave(tab,file.path(OUT,paste0('cash_comparison_metrics_',w,'.png')),vwidth=1180,vheight=650)
    mf_plot(setNames(lapply(seq_len(ncol(x)),function(j)x[,j]),colnames(x)),
      title=paste('SMA20: cash vs overnight |',toupper(w)),
      subtitle=paste(first(index(x)),'to',last(index(x)),'| Same-close proxy: cutoff/look-ahead limitation'),
      outPath=file.path(OUT,paste0('cash_comparison_cumulative_',w,'.png')))
  }
  m<-bind_rows(all);write.csv(m,file.path(OUT,'cash_comparison_metrics.csv'),row.names=FALSE)
  annual<-bind_rows(lapply(split(seq_len(nrow(combined)),format(index(combined),'%Y')),function(ii)
    data.frame(Year=format(index(combined)[ii[1]],'%Y'),Series=colnames(combined),N=length(ii),
      Return=apply(coredata(combined[ii]),2,function(v)prod(1+v)-1))))
  write.csv(annual,file.path(OUT,'cash_comparison_annual_returns.csv'),row.names=FALSE)
  f<-m[m$Window=='full',];a<-f[f$Series==CASH_LABELS[1],];b<-f[f$Series==MF_LABELS[1],]
  post<-m[m$Window=='post',];pa<-post[post$Series==CASH_LABELS[1],];pb<-post[post$Series==MF_LABELS[1],]
  l<-paths[[1]]$ledger;e<-paths[[1]]$events
  section<-c('### Keeping defensive capital in cash instead of an overnight fund','',
    'This is an additional arm, not a replacement of the corrected overnight-fund baseline. It uses identical SMA20 signals, equity scheme succession and the user-approved same-close proxy. All cash earns zero interest. The pre-index-fund ETF NAV remains a hypothetical MF-style equity proxy.','',
    'A bearish Friday signal redeems equity at Friday NAV, with 0.001% STT on the equity sale. Net redemption proceeds become available on the next business session. There is no overnight subscription and no forced purchase into a frozen defensive destination. Once cash is available, a bullish Monday signal buys equity at Monday NAV; the new equity holding first earns Monday-to-Tuesday. It cannot be redeemed on its purchase date.','',
    'If the bearish state persists, settled cash remains cash until a bullish signal, at which point the purchase uses that signal date\'s NAV without another redemption or funding delay. Unsettled equity redemption proceeds cannot be spent before their assumed next-business-session availability. Source-fund migrations still require redemption and next-session availability. Missing exact transaction NAVs defer orders. The availability convention is a research assumption, not a verified history of redemption credits.','',
    'Using the final closing signal for that day\'s NAV remains an explicit order-cutoff/look-ahead limitation. Removing the overnight fund does not remove that information-timing limitation. The additional +MO load arm retains the earlier assumed 1% Motilal 150 exit load for redemptions within 15 calendar days; its historical applicability is not verified. No other purchase duties or investor taxes are modeled.','',
    sprintf('Full-period matched-date cash CAGR is %.2f%%, Sharpe %.2f and maximum drawdown %.2f%%, versus %.2f%%, %.2f and %.2f%% for the STT-only overnight baseline. The cash-minus-overnight CAGR difference is %+.2f percentage points.',100*a$CAGR,a$Sharpe,100*a$MaxDD,100*b$CAGR,b$Sharpe,100*b$MaxDD,100*(a$CAGR-b$CAGR)),
    sprintf('POST cash CAGR is %.2f%% versus overnight %.2f%%; maximum drawdown is %.2f%% versus %.2f%%. Full and POST windows are descriptive comparisons of fixed rules, not strategy-selection samples.',100*pa$CAGR,100*pb$CAGR,100*pa$MaxDD,100*pb$MaxDD),
    sprintf('The STT-only cash arm has %d purchases and %d redemptions. It ends %.1f%% of native sessions invested in equities and %.1f%% awaiting redemption proceeds. Zero cash yield is the price of immediately accessible defensive capital. The effect also includes avoiding frozen overnight purchases and their no-purchase-day-sale restriction, not just an interest-rate change.',sum(e$Side=='BUY'),sum(e$Side=='SELL'),100*mean(l$HeldCode!=0),100*mean(l$Pending)),'',
    unlist(lapply(names(WINDOWS),function(w)c(paste0('#### Cash comparison: ',toupper(w)),'',
      md_table(m[m$Window==w,]),'',paste0('![Cash and overnight comparison](cash_comparison_cumulative_',w,'.png)'),'',
      'All lines share observation dates; the MF arms share the same-close proxy limitation. Cash sacrifices defensive accrual but can enter equity directly when settled funds and an exact transaction NAV are available.','',
      paste0('![Cash comparison metrics](cash_comparison_metrics_',w,'.png)'),''))),
    'Run `Rscript /mnt/data/blog/technical/sma-midcap/cash_analysis.R` after the MF baseline. It reads the existing source snapshots and produces cash_checkpoint.rds, cash_ledger_*.csv, cash_trades_*.csv, cash_native_daily_returns.csv, cash_native_metrics_*.csv and cash_comparison_* artifacts. `cash_tests.R` tests execution edge cases; `cash_verify.R` independently reconciles the completed accounting. Rerun this arm after refreshing the base MF inputs; preservation of this report section does not refresh its data.','')
  cash_update_report(section)
  stopifnot(nrow(m)==18L)
  print(m[m$Window=='full',],row.names=FALSE)
  invisible(list(paths=paths,metrics=m))
}
if(sys.nframe()==0L)run_cash_analysis()
