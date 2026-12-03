suppressPackageStartupMessages({library(RODBC); library(quantmod)})
source('/mnt/data/blog/common/theme.returns.common.r')

# Run the real helper with SQL responses derived from its requested columns and limit.
run_fixture <- function(top=NA, with_trades=TRUE) {
  e <- new.env(parent=globalenv())
  f <- Common.GetEquityThemeReturns
  environment(f) <- e
  e$dbserver <- e$dbname <- e$dbuser <- e$dbpassword <- 'fixture'
  e$closed <- FALSE
  e$odbcDriverConnect <- function(...) 1L
  e$odbcClose <- function(...) { e$closed <- TRUE }
  e$sqlQuery <- function(con, query) {
    # Emulate valuation projection and date-bounded trades without network access.
    if (grepl('ADVISOR_PORTFOLIO_VALUE', query, fixed=TRUE)) {
      e$valuation_sql <- query
      dates <- as.Date(c('2024-01-03','2024-01-02','2024-01-01'))
      values <- c(100,100,100)
      if (grepl('COALESCE(FUTURES_VALUE,0)',query,fixed=TRUE)) values <- values+c(21,10,0)
      n <- if (grepl('select top',query,fixed=TRUE)) as.integer(sub('.*select top ([0-9]+).*','\\1',query)) else 3L
      n <- min(n,3L)
      e$selected_dates <- dates[seq_len(n)]
      z <- data.frame(CLOSE_PX=values[seq_len(n)],DS=e$selected_dates)
      if (!grepl('CAST(TIME_STAMP as DATE) DS',query,fixed=TRUE)) names(z)[2] <- ''
      return(z)
    }
    trades <- data.frame(TIME_STAMP=as.Date(c('2024-01-01','2024-01-02')),TURNOVER=c(100,20),COUNT=c(1,2))
    if (!with_trades) return(trades[FALSE,])
    trades[trades$TIME_STAMP>=min(e$selected_dates) & trades$TIME_STAMP<=max(e$selected_dates),]
  }
  result <- f('MODEL','OWNER',top=top,stt=.001,brkg=.0005)
  stopifnot(e$closed)
  result
}

# Assert numeric equality without xts attributes affecting comparisons.
expect_values <- function(actual, expected) {
  stopifnot(isTRUE(all.equal(as.numeric(actual),as.numeric(expected),tolerance=1e-12)))
}

full <- run_fixture()
expect_values(full$MODEL_PX,c(100,110,121))
expect_values(full$MODEL_RET,c(0,.1,.1))
expect_values(full$MODEL_RET_BRK,c(-.0015,.1-20*.0015/110,.1))
stopifnot(identical(colnames(full),c('MODEL_RET','MODEL_RET_BRK','MODEL_PX')))
cat('PASS: full-history schema, futures valuation, costs, and no-turnover date\n')

recent <- run_fixture(top=2)
stopifnot(nrow(recent)==2L,all(as.Date(index(recent))==as.Date(c('2024-01-02','2024-01-03'))))
expect_values(recent$MODEL_PX,c(110,121))
expect_values(recent$MODEL_RET,c(0,.1))
expect_values(recent$MODEL_RET_BRK,c(-20*.0015/110,.1))
cat('PASS: numeric top date alias, futures valuation, exactly N rows, and intended first-row zero before costs\n')

no_trades <- run_fixture(top=2,with_trades=FALSE)
expect_values(no_trades$MODEL_RET,c(0,.1))
expect_values(no_trades$MODEL_RET_BRK,c(0,.1))
expect_values(recent$MODEL_PX,tail(full$MODEL_PX,2))
expect_values(recent$MODEL_RET_BRK[-1],tail(full$MODEL_RET_BRK,1))
cat('PASS: numeric top without trades and full-history parity after the first selected row\n')

# Exercise real timestamp predicates, including next-day midnight and an intraday final trade.
boundary <- new.env(parent=globalenv())
boundary$dbserver <- boundary$dbname <- boundary$dbuser <- boundary$dbpassword <- 'fixture'
boundary$odbcDriverConnect <- function(...) 1L
boundary$odbcClose <- function(...) invisible(NULL)
boundary$sqlQuery <- function(con, query) {
  # Emulate filtering rather than returning a fixed trade result regardless of SQL.
  if (grepl('ADVISOR_PORTFOLIO_VALUE', query, fixed=TRUE)) {
    return(data.frame(CLOSE_PX=c(121,110,100), DS=as.Date(c('2024-01-03','2024-01-02','2024-01-01'))))
  }
  stamps <- as.POSIXct(c('2024-01-03 00:00:00','2024-01-03 10:30:00','2024-01-03 23:59:59','2024-01-04 00:00:00'),tz='UTC')
  end <- as.POSIXct('2024-01-03 00:00:00',tz='UTC')
  inclusive_day <- grepl("TIME_STAMP < DATEADD(day, 1, CAST('2024-01-03' AS DATE))",query,fixed=TRUE)
  take <- if (inclusive_day) stamps < end+86400 else stamps <= end
  data.frame(TIME_STAMP=as.Date('2024-01-03'),TURNOVER=sum(c(10,20,30,999)[take]),COUNT=sum(take))
}
f <- Common.GetEquityThemeReturns
environment(f) <- boundary
last_day <- f('MODEL','OWNER',stt=.001,brkg=.0005)
expect_values(tail(last_day$MODEL_RET_BRK,1),.1-60*.0015/121)
cat('PASS: final-day midnight, intraday and end-of-day trades charged; next-day midnight excluded\n')
