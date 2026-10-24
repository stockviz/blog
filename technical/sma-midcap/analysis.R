#!/usr/bin/env Rscript
# Reproduce the recorded ETF portfolios, splice their returns, and vary costs.
suppressPackageStartupMessages({
  library(RODBC)
  library(quantmod)
  library(PerformanceAnalytics)
  library(tidyverse)
  library(ggthemes)
  library(viridis)
  library(ggrepel)
  library(patchwork)
  library(gt)
})
source('/mnt/hollandC/StockViz/R/config.r')
source('/mnt/data/blog/technical/sma-midcap/reader_report.R')
source('/mnt/data/blog/common/theme.returns.common.r')
source('/mnt/data/blog/technical/sma-midcap/charts.R')

OUT <- '/mnt/data/blog/technical/sma-midcap'
IDS <- c('6DE0D20B-2734-4CFE-A3E8-A3F2ABE15969',
         '83C44574-894C-4C24-98D4-08FCA42CBE6C')
CUT <- as.Date('2019-02-07')
BROKERAGES <- c(0, 0.0005, 0.001)
LABELS <- sprintf('Brokerage %.2f%%', 100 * BROKERAGES)
WINDOWS <- c(pre='/2019-12-31', post='2020-05-01/', full='/')

connect_db <- function(azure=TRUE) {
  # Open a read-only-use SQL connection with the existing configured credentials.
  con <- odbcDriverConnect(sprintf(
    'Driver={ODBC Driver 17 for SQL Server};Server=%s;Database=%s;Uid=%s;Pwd=%s;',
    if (azure) dbserver else ldbserver, if (azure) dbname else ldbname,
    if (azure) dbuser else ldbuser, if (azure) dbpassword else ldbpassword),
    case='nochange', believeNRows=TRUE)
  if (!inherits(con, 'RODBC')) stop('Database connection failed')
  con
}
query <- function(con, sql) {
  # Fail on SQL errors instead of allowing character error vectors downstream.
  x <- sqlQuery(con, sql, stringsAsFactors=FALSE)
  if (!is.data.frame(x)) stop(paste(x, collapse='\n'))
  x
}
validate_source <- function(x) {
  # Reject duplicate/unsorted NAVs and invalid values; retain trade-only NA rows.
  stopifnot(inherits(x, 'xts'), all(c('MODEL_RET','MODEL_RET_BRK','MODEL_PX') %in% colnames(x)),
            !anyDuplicated(index(x)), !is.unsorted(index(x)))
  valued <- is.finite(as.numeric(x$MODEL_PX))
  stopifnot(any(valued), all(x$MODEL_PX[valued] > 0),
            all(is.finite(as.numeric(x$MODEL_RET_BRK[valued]))),
            all(x$MODEL_RET_BRK[valued] > -1))
  x
}
merge_portfolio_returns <- function(brk, stt=0.001, sources=NULL, user_id=NULL) {
  # Splice independently calculated daily returns, never unrelated NAV levels.
  stopifnot(length(brk)==1L, is.finite(brk), brk>=0,
            length(stt)==1L, isTRUE(all.equal(stt, 0.001)))
  if (is.null(sources)) {
    if (is.null(user_id)) {
      con <- connect_db()
      on.exit(odbcClose(con), add=TRUE)
      owners <- query(con,paste0("select MODEL_ID,USER_ID from ADVISOR_MODEL_MASTER where MODEL_ID in ('",paste(IDS,collapse="','"),"')"))
      stopifnot(nrow(owners)==2L,length(unique(owners$USER_ID))==1L)
      user_id <- owners$USER_ID[1]
    }
    sources <- lapply(IDS, function(id) Common.GetEquityThemeReturns(
      modelId=id, userId=user_id, stt=stt, brkg=brk))
  }
  stopifnot(length(sources)==2L)
  sources <- lapply(sources, validate_source)
  selected <- list(sources[[1]][paste0('/',CUT)], sources[[2]][paste0(CUT+1,'/')])
  selected <- lapply(selected, function(x) x[is.finite(as.numeric(x$MODEL_PX))])
  stopifnot(nrow(selected[[1]])>0, nrow(selected[[2]])>0,
            as.Date(last(index(selected[[1]])))==CUT,
            first(index(selected[[2]]))>CUT)
  z <- rbind(selected[[1]]$MODEL_RET_BRK, selected[[2]]$MODEL_RET_BRK)
  stopifnot(!anyDuplicated(index(z)), all(is.finite(z)))
  colnames(z) <- sprintf('Brokerage %.2f%%',100*brk)
  z
}
metrics <- function(x, window, name) {
  # Calculate house session-based statistics, with an independent initial-wealth DD.
  r <- as.numeric(x); wealth <- cumprod(1+r)
  dd <- wealth / cummax(c(1,wealth))[-1] - 1
  cagr <- as.numeric(Return.annualized(x,scale=252))
  vol <- sd(r)*sqrt(252)
  maxdd <- -min(dd)
  data.frame(Window=window, Series=name, Start=as.character(first(index(x))),
    End=as.character(last(index(x))), N=length(r), TotalReturn=tail(wealth,1)-1,
    CAGR=cagr, CalendarCAGR=tail(wealth,1)^(365.25/as.numeric(last(index(x))-first(index(x))))-1,
    Volatility=vol, Sharpe=as.numeric(SharpeRatio.annualized(x,Rf=0,scale=252)),
    MaxDD=maxdd, Calmar=if(maxdd>0)cagr/maxdd else NA_real_)
}
metric_table <- function(m, w) {
  # Render readable, direction-aware gt tables for each descriptive window.
  m |> select(Series, CAGR, Volatility, Sharpe, MaxDD, Calmar) |>
    gt() |> tab_header(title=paste('Recorded ETF portfolio returns:',toupper(w)),
      subtitle=paste(min(m$Start),'to',max(m$End),'| STT 0.10% | risk-free 0%')) |>
    fmt_percent(columns=c(CAGR,Volatility,MaxDD),decimals=2) |>
    fmt_number(columns=c(Sharpe,Calmar),decimals=2) |>
    data_color(columns=c(CAGR,Sharpe,Calmar),palette=c('#FADBD8','#D5F5E3')) |>
    data_color(columns=c(Volatility,MaxDD),palette=c('#D5F5E3','#FADBD8')) |>
    tab_style(style=cell_fill('#E3F2FD'),locations=cells_column_labels()) |>
    cols_label(Volatility='Ann. vol.',MaxDD='Max DD') |>
    tab_source_note('@StockViz | Index is a gross TR reference, not an ETF account.') |>
    tab_options(table.font.size=15,table.width=px(1000))
}
md_table <- function(m) {
  # Format measured CSV-equivalent metrics directly into the report.
  c('| Series | CAGR | Volatility | Sharpe | Max drawdown | Calmar |',
    '|---|---:|---:|---:|---:|---:|',
    vapply(seq_len(nrow(m)),function(i) sprintf('| %s | %.2f%% | %.2f%% | %.2f | %.2f%% | %.2f |',
      m$Series[i],100*m$CAGR[i],100*m$Volatility[i],m$Sharpe[i],100*m$MaxDD[i],m$Calmar[i]),character(1)))
}
write_report <- function(meta, all_metrics, omitted, gaps, audit) {
  # Write one report from final measured results and explicit source limitations.
  f <- all_metrics[all_metrics$Window=='full',]
  lo <- f[f$Series==LABELS[1],]; hi <- f[f$Series==LABELS[3],]
  ref <- f[f$Series=='NIFTY MIDCAP 150 TR',]
  sections <- unlist(lapply(names(WINDOWS),function(w) {
    m <- all_metrics[all_metrics$Window==w,]
    a <- m[m$Series==LABELS[1],]; b <- m[m$Series==LABELS[3],]
    ref <- m[m$Series=='NIFTY MIDCAP 150 TR',]
    stopifnot(nrow(a)==1L,nrow(b)==1L,nrow(ref)==1L)
    c(paste0('## ',toupper(w),' period'),'',
      paste0(m$Start[1],' through ',m$End[1],'; ',m$N[1],' observed valuation sessions.'),'',
      md_table(m),'',paste0('![Cumulative wealth and drawdown](cumulative_',w,'.png)'),'',
      sprintf('At 0.10%% brokerage, CAGR is %.2f%% versus %.2f%% at zero brokerage; maximum drawdown is %.2f%% versus %.2f%%. Both retain the same recorded holdings and dates.',
              100*b$CAGR,100*a$CAGR,100*b$MaxDD,100*a$MaxDD),'',
      sprintf('Against the index, the 0.10%% brokerage portfolio has a CAGR difference of %+.2f percentage points and a %.2f percentage-point smaller maximum drawdown. The POST period gives up growth for a smoother path; the FULL-period return advantage should not obscure that trade-off.',100*(b$CAGR-ref$CAGR),100*(ref$MaxDD-b$MaxDD)),'',
      paste0('![Performance metrics](metrics_',w,'.png)'), '')
  }))
  lines <- c('# Midcap SMA: recorded ETF portfolios and transaction costs','',
    paste0('The recorded ETF portfolio analysis is not a backtest in the traditional sense. It is a representation of live portfolios using ETFs, based on recorded model-account valuations and trades. It is not an independently verified investor return or a reconstruction of historical signals.'),'',
    '## Portfolio history','',
    paste0('The series uses ',meta$NAME_PUBLIC[1],' from its first recorded valuation through 2019-02-07 inclusive, then ',meta$NAME_PUBLIC[2],' from 2019-02-08 onward. These are the public names in Azure advisor_model_master.'),'',
    paste0('The source descriptions specify a 20-trading-day SMA rule: invest in the relevant midcap ETF when the underlying index is above its SMA and otherwise hold cash. The first portfolio references M100; the successor references NIFTY MIDCAP 150. Recorded trades also include LIQUIDBEES, so the defensive leg is not necessarily zero-yield cash.'),'',
    'Each portfolio has its own NAV base. The script calculates its returns with common/theme.returns.common.r, then concatenates the daily returns at the cutoff. It never divides the successor NAV by the predecessor NAV. The successor inception row on 2019-02-07 is excluded; the predecessor return and its costs on that date are retained. The successor return on 2019-02-08 uses its own prior close. No extra synthetic liquidation or reinvestment charge is added at the splice. This is a stitched history, not evidence that one investor transferred between accounts at those exact prices.','',
    '## What the numbers say','',
    sprintf('Across %s through %s, CAGR falls from %.2f%% at zero brokerage to %.2f%% at 0.10%% brokerage, a %.2f percentage-point annualized reduction. STT remains 0.10%% in both cases.',lo$Start,lo$End,100*lo$CAGR,100*hi$CAGR,100*(lo$CAGR-hi$CAGR)),
    sprintf('At the highest brokerage assumption, Sharpe is %.2f and maximum drawdown is %.2f%%. The gross NIFTY MIDCAP 150 TR reference has CAGR %.2f%%, Sharpe %.2f and maximum drawdown %.2f%% over the same observed dates.',hi$Sharpe,100*hi$MaxDD,100*ref$CAGR,ref$Sharpe,100*ref$MaxDD),'',
    'These comparisons describe this recorded path. They do not establish a timing edge, future returns, or the superiority of one ETF universe. Brokerage is a sensitivity assumption, not a parameter selected for deployment.','',
    '## Costs and measurement','',
    'The public merge_portfolio_returns(brk, stt=0.001, ...) function accepts decimal rates: brokerage 0, 0.0005 and 0.001 means 0%, 0.05% and 0.10%. It rejects any STT other than 0.10%. Common.GetEquityThemeReturns receives brkg=brk and stt=stt. Its net return is MODEL_RET minus sum(abs(quantity * price)) * (stt + brk) / current portfolio value. It applies both rates to buys and sells and excludes LIQUIDBEES. STT here is the requested flat modeling assumption, not a claim about statutory ETF tax treatment.','',
    'The cost adjustment is an additive daily-return haircut, compounded afterward; it is not a cash-account rerun with resized positions. ETF expenses and tracking differences embedded in the recorded NAV remain embedded. Slippage, bid-ask spreads, market impact, GST, stamp duty, other fees and investor taxes are not separately modeled. Any charges already embedded in the source NAV cannot be independently identified here.','',
    'CAGR, volatility and Sharpe use 252 observed sessions per year; Sharpe uses a zero risk-free rate and PerformanceAnalytics arithmetic annualization (geometric=FALSE). Maximum drawdown is a positive loss magnitude and includes initial wealth of one. Calmar is CAGR divided by maximum drawdown. Calendar-time CAGR is exported separately in the CSV because the valuation history has missing sessions. Zero-return observations are retained.','',
    'PRE ends 2019-12-31. POST begins 2020-05-01. FULL includes every retained observation, including January-April 2020, which is omitted from the PRE/POST slices. These are descriptive reporting windows, not training and independent holdout samples. Window charts rebase wealth and drawdown but retain the underlying continuous daily cost-adjusted returns.','',
    'The NIFTY MIDCAP 150 TR reference is aligned to precisely the portfolio valuation dates. Its return spans any intervening missing sessions. It is a gross index, without ETF implementation costs, and is not an exact universe match for the earlier midcap-100 portfolio.','',
    '## Source limitations: results are provisional','',
    sprintf('The selected helper output has %d trade-only dates with no recorded NAV; these rows contain no calculable return and are excluded explicitly, not filled with fictitious prices. See excluded_dates.csv. There are %d index sessions missing from the selected valuation calendar; see missing_valuation_sessions.csv.',nrow(omitted),nrow(gaps)),
    sprintf('The independent trade audit finds %.0f of non-LIQUIDBEES traded notional on %d selected trade dates without a matching NAV. Those trades have no finite helper cost-adjusted return, so the reported cost scenarios omit their charges. Their nominal modeled STT plus brokerage at the highest scenario would be %.0f in source-account currency; the portfolio-value denominator is unavailable. Brokerage sensitivity therefore understates the complete trading drag.',sum(audit$Notional[!audit$HasNAV]),sum(!audit$HasNAV),sum(audit$Notional[!audit$HasNAV])*.002),
    'The shared helper also uses an inclusive midnight endpoint for its trade query. Intraday trades on the terminal valuation date can be omitted; terminal-date trades are exported separately in terminal_date_trades.csv. The script preserves the requested helper semantics rather than silently repairing the source or changing its cost model. Missing valuations mean multi-session changes enter on the next recorded date; session-based annualization and volatility can differ from a complete daily account history.','',
    'Source accounts are model portfolios, not broker statements. This analysis does not verify external cash flows, execution fills, signal-publication timing, historical changes to the rule, or the tradability of the source account notional. The current metadata describes the rule but does not prove it was unchanged throughout history. These limitations prevent treating the result as an audited live track record.','',sections,
    '## Annual returns','',
    '![Calendar-year compounded returns](annual_returns.png)','',
    'Annual bars compound the saved daily returns. The first and last calendar years are partial; the CSV records the actual observation count for every year.','',
    '## Reproduce and inspect','',
    'Run Rscript /mnt/data/blog/technical/sma-midcap/tests.R for fixture checks, then Rscript /mnt/data/blog/technical/sma-midcap/analysis.R for a fresh read-only database run. Rscript analysis.R --cached rebuilds all artifacts from inputs.rds without querying the databases. Configuration comes from /mnt/hollandC/StockViz/R/config.r; credentials are never written to the report.','',
    'Artifacts: daily_returns.csv/RDS, metrics_pre/post/full.csv and HTML/PNG, cumulative_pre/post/full.png, annual_returns.csv/PNG, inputs.rds, portfolio_metadata.csv, excluded_dates.csv, missing_valuation_sessions.csv, trade_cost_audit.csv, terminal_date_trades.csv, and verification.csv. Internal provenance files retain database identifiers; this report and chart labels use names and cost assumptions instead. inputs.rds snapshots the actual helper outputs for all six source/cost combinations.','')
  # Preserve the separately owned reconstructed-fund comparison on ETF-only reruns.
  report_path <- file.path(OUT,'README.md')
  if(file.exists(report_path)) {
    old <- readLines(report_path)
    a <- which(old=='<!-- MF_COMPARISON_BEGIN -->')
    b <- which(old=='<!-- MF_COMPARISON_END -->')
    stopifnot(length(a)==length(b),length(a)<=1L)
    if(length(a)) {
      stopifnot(b>a)
      lines <- c(lines,old[seq(a,b)],'')
    }
  }
  write_reader_report(lines,report_path)
}
run_analysis <- function(cached=FALSE) {
  # Fetch or replay exact helper outputs, then produce and reconcile every artifact.
  if (cached) {
    inp <- readRDS(file.path(OUT,'inputs.rds'))
  } else {
    con <- connect_db(); on.exit(odbcClose(con),add=TRUE)
    meta <- query(con,paste0("select MODEL_ID,USER_ID,NAME_PUBLIC,DESCRIPTION,CREATED_DATE from ADVISOR_MODEL_MASTER where MODEL_ID in ('",paste(IDS,collapse="','"),"')"))
    meta <- meta[match(IDS,meta$MODEL_ID),]
    stopifnot(nrow(meta)==2L,!anyNA(meta$NAME_PUBLIC),length(unique(meta$USER_ID))==1L)
    raw <- lapply(BROKERAGES,function(b) lapply(IDS,function(id)
      Common.GetEquityThemeReturns(id,meta$USER_ID[1],stt=.001,brkg=b)))
    # Export independent source trade evidence, including dates the helper cannot price.
    trades <- query(con,paste0("select MODEL_ID,cast(TIME_STAMP as date) DS,sum(abs(QUANTITY*PRICE)) Notional,count(*) Trades from ADVISOR_MODEL_TRADES where USER_ID='",meta$USER_ID[1],"' and MODEL_ID in ('",paste(IDS,collapse="','"),"') and SYMBOL <> 'LIQUIDBEES' group by MODEL_ID,cast(TIME_STAMP as date) order by DS"))
    lcon <- connect_db(FALSE); on.exit(odbcClose(lcon),add=TRUE)
    px <- query(lcon,"select TIME_STAMP, PX_CLOSE from BHAV_INDEX where INDEX_NAME='NIFTY MIDCAP 150 TR' and TIME_STAMP >= '2017-03-01' order by TIME_STAMP")
    inp <- list(metadata=meta,raw=raw,trades=trades,benchmark=px,retrieved=as.character(Sys.time()),stt=.001,brokerages=BROKERAGES)
    saveRDS(inp,file.path(OUT,'inputs.rds'))
  }
  stopifnot(identical(inp$brokerages,BROKERAGES),identical(inp$stt,.001))
  meta <- inp$metadata
  series <- lapply(seq_along(BROKERAGES),function(i) merge_portfolio_returns(BROKERAGES[i],sources=inp$raw[[i]]))
  ret <- Reduce(function(a,b) merge(a,b,join='inner'),series); colnames(ret)<-LABELS
  stopifnot(nrow(ret)>0,all(is.finite(ret)),!anyDuplicated(index(ret)),
            all(ret[,1]>=ret[,2]-1e-12),all(ret[,2]>=ret[,3]-1e-12))
  picked <- rbind(inp$raw[[1]][[1]][paste0('/',CUT)],inp$raw[[1]][[2]][paste0(CUT+1,'/')])
  omitted <- data.frame(Date=as.character(index(picked)[!is.finite(as.numeric(picked$MODEL_PX))]),Reason='Trade date without a portfolio valuation')
  px <- inp$benchmark; px$TIME_STAMP <- as.Date(px$TIME_STAMP)
  stopifnot(!anyDuplicated(px$TIME_STAMP),!is.unsorted(px$TIME_STAMP),all(px$PX_CLOSE>0))
  dt <- as.Date(index(ret)); ids <- match(dt,px$TIME_STAMP)
  stopifnot(!anyNA(ids))
  prior <- max(which(px$TIME_STAMP<dt[1]))
  bench_r <- px$PX_CLOSE[ids]/px$PX_CLOSE[c(prior,head(ids,-1))]-1
  benchmark <- xts(bench_r,dt); colnames(benchmark)<-'NIFTY MIDCAP 150 TR'
  ret <- merge(ret,benchmark,join='inner')
  colnames(ret) <- c(LABELS, 'NIFTY MIDCAP 150 TR')
  gaps <- data.frame(Date=as.character(px$TIME_STAMP[px$TIME_STAMP>=min(dt)&px$TIME_STAMP<=max(dt)&!px$TIME_STAMP %in% dt]))
  audit <- inp$trades; audit$DS <- as.Date(audit$DS)
  audit <- audit[(audit$MODEL_ID==IDS[1]&audit$DS<=CUT)|(audit$MODEL_ID==IDS[2]&audit$DS>CUT),]
  audit <- audit[audit$DS>=min(dt)&audit$DS<=max(dt),]
  audit$Portfolio <- meta$NAME_PUBLIC[match(audit$MODEL_ID,meta$MODEL_ID)]
  audit$HasNAV <- audit$DS %in% dt
  terminal <- audit[audit$DS==max(dt),]
  write.csv(meta,file.path(OUT,'portfolio_metadata.csv'),row.names=FALSE)
  write.csv(omitted,file.path(OUT,'excluded_dates.csv'),row.names=FALSE)
  write.csv(gaps,file.path(OUT,'missing_valuation_sessions.csv'),row.names=FALSE)
  write.csv(audit,file.path(OUT,'trade_cost_audit.csv'),row.names=FALSE)
  write.csv(terminal,file.path(OUT,'terminal_date_trades.csv'),row.names=FALSE)
  write.csv(data.frame(Date=as.character(index(ret)),coredata(ret),check.names=FALSE),file.path(OUT,'daily_returns.csv'),row.names=FALSE)
  saveRDS(ret,file.path(OUT,'daily_returns.rds'))
  all_metrics <- list()
  for (w in names(WINDOWS)) {
    x <- ret[WINDOWS[[w]]]
    m <- bind_rows(lapply(seq_len(ncol(x)),function(j) metrics(x[,j],w,colnames(x)[j])))
    stopifnot(nrow(m)==4L,all(is.finite(as.matrix(m[,c('CAGR','Sharpe','MaxDD')]))))
    all_metrics[[w]] <- m
    write.csv(m,file.path(OUT,paste0('metrics_',w,'.csv')),row.names=FALSE)
    tbl <- metric_table(m,w)
    gtsave(tbl,file.path(OUT,paste0('metrics_',w,'.html')))
    gtsave(tbl,file.path(OUT,paste0('metrics_',w,'.png')),vwidth=1100,vheight=500)
    parts <- setNames(lapply(seq_len(ncol(x)),function(j) x[,j]),colnames(x))
    plotCumDrawdown(parts,title=paste('Midcap SMA ETF portfolios:',toupper(w)),
      subtitle=paste(first(index(x)),'to',last(index(x)),'| STT 0.10% | recorded model accounts'),
      outPath=file.path(OUT,paste0('cumulative_',w,'.png')))
  }
  m <- bind_rows(all_metrics)
  annual <- bind_rows(lapply(split(seq_len(nrow(ret)),format(index(ret),'%Y')),function(ii)
    data.frame(Year=format(index(ret)[ii[1]],'%Y'),Series=colnames(ret),N=length(ii),
      Return=apply(coredata(ret[ii]),2,function(r)prod(1+r)-1))))
  write.csv(annual,file.path(OUT,'annual_returns.csv'),row.names=FALSE)
  p <- ggplot(annual,aes(Year,Return,fill=Series))+geom_col(position='dodge')+
    scale_fill_viridis_d(end=.9)+scale_y_continuous(labels=scales::percent)+
    theme_economist()+theme(legend.position='bottom',legend.title=element_blank())+
    labs(title='Recorded midcap ETF portfolios: annual returns',
      subtitle='STT 0.10%; first and last years are partial',y='Compounded return',x='',caption='@StockViz')
  ggsave(file.path(OUT,'annual_returns.png'),p,width=13,height=7,dpi=140)
  write_report(meta,m,omitted,gaps,audit)
  # Re-read numerical exports and independently reconcile the exact source splice.
  disk <- read.csv(file.path(OUT,'daily_returns.csv'),check.names=FALSE)
  stopifnot(nrow(m)==12L,nrow(disk)==nrow(ret),
    isTRUE(all.equal(as.matrix(disk[,-1]),coredata(ret),check.attributes=FALSE,tolerance=1e-12)))
  checks <- data.frame(Check=c('12 metric rows','Finite returns','No duplicate dates','Brokerage monotonicity','Daily CSV reconciliation','Inclusive cutoff'),Passed=TRUE)
  write.csv(checks,file.path(OUT,'verification.csv'),row.names=FALSE)
  print(m,row.names=FALSE)
  cat('Excluded trade-only dates:',nrow(omitted),'| missing benchmark sessions:',nrow(gaps),'\n')
}
if (sys.nframe()==0L) run_analysis('--cached' %in% commandArgs(trailingOnly=TRUE))
