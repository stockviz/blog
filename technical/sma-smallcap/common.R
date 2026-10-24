# House accounting and plotting helpers, snapshotted from verified sma-midcap engines.
# Purpose: shared connect_db implementation.
connect_db <-
function (azure = TRUE) 
{
    con <- odbcDriverConnect(sprintf("Driver={ODBC Driver 17 for SQL Server};Server=%s;Database=%s;Uid=%s;Pwd=%s;", 
        if (azure) 
            dbserver
        else ldbserver, if (azure) 
            dbname
        else ldbname, if (azure) 
            dbuser
        else ldbuser, if (azure) 
            dbpassword
        else ldbpassword), case = "nochange", believeNRows = TRUE)
    if (!inherits(con, "RODBC")) 
        stop("Database connection failed")
    con
}

# Purpose: shared query implementation.
query <-
function (con, sql) 
{
    x <- sqlQuery(con, sql, stringsAsFactors = FALSE)
    if (!is.data.frame(x)) 
        stop(paste(x, collapse = "\n"))
    x
}

# Purpose: shared metrics implementation.
metrics <-
function (x, window, name) 
{
    r <- as.numeric(x)
    wealth <- cumprod(1 + r)
    dd <- wealth/cummax(c(1, wealth))[-1] - 1
    cagr <- as.numeric(Return.annualized(x, scale = 252))
    vol <- sd(r) * sqrt(252)
    maxdd <- -min(dd)
    data.frame(Window = window, Series = name, Start = as.character(first(index(x))), 
        End = as.character(last(index(x))), N = length(r), TotalReturn = tail(wealth, 
            1) - 1, CAGR = cagr, CalendarCAGR = tail(wealth, 
            1)^(365.25/as.numeric(last(index(x)) - first(index(x)))) - 
            1, Volatility = vol, Sharpe = as.numeric(SharpeRatio.annualized(x, 
            Rf = 0, scale = 252)), MaxDD = maxdd, Calmar = if (maxdd > 
            0) 
            cagr/maxdd
        else NA_real_)
}

# Purpose: shared md_table implementation.
md_table <-
function (m) 
{
    c("| Series | CAGR | Volatility | Sharpe | Max drawdown | Calmar |", 
        "|---|---:|---:|---:|---:|---:|", vapply(seq_len(nrow(m)), 
            function(i) sprintf("| %s | %.2f%% | %.2f%% | %.2f | %.2f%% | %.2f |", 
                m$Series[i], 100 * m$CAGR[i], 100 * m$Volatility[i], 
                m$Sharpe[i], 100 * m$MaxDD[i], m$Calmar[i]), 
            character(1)))
}

# Purpose: shared mf_validate_nav implementation.
mf_validate_nav <-
function (nav) 
{
    nav$AS_OF <- as.Date(nav$AS_OF)
    nav <- nav[order(nav$SCHEME_CODE, nav$AS_OF), ]
    stopifnot(!anyDuplicated(nav[, c("SCHEME_CODE", "AS_OF")]), 
        all(is.finite(nav$NAV)), all(nav$NAV > 0))
    nav
}

# Purpose: shared mf_engine implementation.
mf_engine <-
function (dates, effective_signal, nav, risk_codes, cash_codes, 
    mo_load = 0, delay = 1L, stt = 0.001/100) 
{
    nav <- mf_validate_nav(nav)
    dates <- as.Date(dates)
    stopifnot(length(dates) == length(effective_signal), length(risk_codes) == 
        length(dates), length(cash_codes) == length(dates), !anyNA(effective_signal), 
        delay >= 1, stt >= 0, !anyDuplicated(dates), !is.unsorted(dates))
    books <- split(nav, nav$SCHEME_CODE)
    is_business <- !weekdays(dates) %in% c("Saturday", "Sunday")
    business_number <- cumsum(is_business)
    held <- 0L
    units <- 0
    cash <- 1
    receivable <- 0
    pending <- FALSE
    destination <- FALSE
    due <- Inf
    buy_row <- 0L
    bought_date <- as.Date(NA)
    previous <- 1
    ledger <- vector("list", length(dates))
    events <- list()
    n_events <- 0L
    for (i in seq_along(dates)) {
        dt <- dates[i]
        event <- "HOLD"
        fee <- 0
        load <- 0
        turnover <- 0
        target <- if (effective_signal[i]) 
            risk_codes[i]
        else cash_codes[i]
        available <- function(code) {
            b <- books[[as.character(code)]]
            if (is.null(b)) 
                return(FALSE)
            dt %in% b$AS_OF
        }
        price <- function(code) {
            b <- books[[as.character(code)]]
            k <- findInterval(as.numeric(dt), as.numeric(b$AS_OF))
            if (k == 0L) 
                stop("No past NAV for held fund")
            list(value = b$NAV[k], date = b$AS_OF[k])
        }
        if (held != 0L && held != target && i > buy_row && is_business[i] && 
            available(held)) {
            value <- units * price(held)$value
            equity_sale <- held %in% unique(risk_codes)
            fee <- if (equity_sale) 
                value * stt
            else 0
            age <- as.numeric(dt - bought_date)
            load <- if (held == 147622L && age <= 15) 
                value * mo_load
            else 0
            receivable <- value - fee - load
            stopifnot(receivable > 0)
            n_events <- n_events + 1L
            events[[n_events]] <- data.frame(Date = as.character(dt), 
                Side = "SELL", Code = held, Units = units, NAV = price(held)$value, 
                Notional = value, STT = fee, ExitLoad = load, 
                HoldingDays = age, Destination = if (effective_signal[i]) 
                  "equity"
                else "overnight", Reason = if ((held %in% risk_codes) == 
                  isTRUE(effective_signal[i])) 
                  "fund succession"
                else "SMA switch")
            turnover <- value
            held <- 0L
            units <- 0
            cash <- 0
            pending <- TRUE
            destination <- effective_signal[i]
            due <- business_number[i] + delay
            event <- "SELL"
        }
        else if (held == 0L && is_business[i]) {
            purchase_code <- if (pending) {
                if (destination) 
                  risk_codes[i]
                else cash_codes[i]
            }
            else target
            if ((!pending || business_number[i] >= due) && available(purchase_code)) {
                if (pending) {
                  cash <- cash + receivable
                  receivable <- 0
                  pending <- FALSE
                }
                value <- cash
                units <- cash/price(purchase_code)$value
                held <- purchase_code
                cash <- 0
                buy_row <- i
                bought_date <- dt
                n_events <- n_events + 1L
                events[[n_events]] <- data.frame(Date = as.character(dt), 
                  Side = "BUY", Code = held, Units = units, NAV = price(held)$value, 
                  Notional = value, STT = 0, ExitLoad = 0, HoldingDays = 0, 
                  Destination = if (held %in% unique(risk_codes)) 
                    "equity"
                  else "overnight", Reason = if (i == 1L) 
                    "initial subscription"
                  else "settled replacement")
                turnover <- value
                event <- "BUY"
            }
            else event <- if (pending) 
                "PENDING"
            else "WAIT_NAV"
        }
        mark <- if (held != 0L) 
            price(held)
        else list(value = 0, date = as.Date(NA))
        fund_value <- units * mark$value
        wealth <- fund_value + cash + receivable
        stopifnot(is.finite(wealth), wealth > 0, units >= 0, 
            cash >= 0, receivable >= 0, !(held != 0L && pending))
        ledger[[i]] <- data.frame(Date = as.character(dt), Signal = effective_signal[i], 
            TargetCode = target, HeldCode = held, Units = units, 
            MarkNAV = mark$value, MarkDate = as.character(mark$date), 
            FundValue = fund_value, Cash = cash, Receivable = receivable, 
            Pending = pending, DueBusinessNumber = if (pending) 
                due
            else NA_real_, BusinessNumber = business_number[i], 
            Event = event, STT = fee, ExitLoad = load, TradedNotional = turnover, 
            Wealth = wealth, Return = wealth/previous - 1)
        previous <- wealth
    }
    list(ledger = bind_rows(ledger), events = bind_rows(events))
}

# Purpose: shared cash_engine implementation.
cash_engine <-
function (dates, signal, nav, risk_codes, mo_load = 0, stt = 0.001/100) 
{
    nav <- mf_validate_nav(nav)
    dates <- as.Date(dates)
    stopifnot(length(dates) == length(signal), length(dates) == 
        length(risk_codes), !anyNA(signal), !anyDuplicated(dates), 
        !is.unsorted(dates))
    books <- split(nav, nav$SCHEME_CODE)
    business <- !weekdays(dates) %in% c("Saturday", "Sunday")
    bn <- cumsum(business)
    held <- 0L
    units <- 0
    cash <- 1
    receivable <- 0
    due <- Inf
    buyrow <- 0L
    bought <- as.Date(NA)
    previous <- 1
    ledger <- vector("list", length(dates))
    events <- list()
    for (i in seq_along(dates)) {
        dt <- dates[i]
        event <- "HOLD"
        fee <- 0
        load <- 0
        turnover <- 0
        if (business[i] && receivable > 0 && bn[i] >= due) {
            cash <- cash + receivable
            receivable <- 0
            due <- Inf
        }
        price <- function(code) {
            b <- books[[as.character(code)]]
            k <- findInterval(as.numeric(dt), as.numeric(b$AS_OF))
            if (k == 0L) 
                stop("No historical NAV for a selected scheme")
            list(nav = b$NAV[k], date = b$AS_OF[k], exact = b$AS_OF[k] == 
                dt)
        }
        if (held != 0L && (!signal[i] || held != risk_codes[i]) && 
            i > buyrow && business[i]) {
            p <- price(held)
            if (p$exact) {
                value <- units * p$nav
                fee <- value * stt
                age <- as.numeric(dt - bought)
                load <- if (held == 147622L && age <= 15) 
                  value * mo_load
                else 0
                receivable <- value - fee - load
                stopifnot(receivable > 0)
                events[[length(events) + 1L]] <- data.frame(Date = as.character(dt), 
                  Side = "SELL", Code = held, Units = units, 
                  NAV = p$nav, Notional = value, STT = fee, ExitLoad = load, 
                  HoldingDays = age, Reason = if (signal[i]) 
                    "fund succession"
                  else "SMA to cash")
                held <- 0L
                units <- 0
                cash <- 0
                due <- bn[i] + 1L
                event <- "SELL"
                turnover <- value
            }
            else event <- "WAIT_SELL_NAV"
        }
        else if (held == 0L && signal[i] && cash > 0 && business[i]) {
            p <- price(risk_codes[i])
            if (p$exact) {
                value <- cash
                units <- cash/p$nav
                held <- risk_codes[i]
                cash <- 0
                buyrow <- i
                bought <- dt
                events[[length(events) + 1L]] <- data.frame(Date = as.character(dt), 
                  Side = "BUY", Code = held, Units = units, NAV = p$nav, 
                  Notional = value, STT = 0, ExitLoad = 0, HoldingDays = 0, 
                  Reason = if (i == 1L) 
                    "initial subscription"
                  else "cash to equity at signal NAV")
                turnover <- value
                event <- "BUY"
            }
            else event <- "WAIT_BUY_NAV"
        }
        else if (held == 0L) 
            event <- if (receivable > 0) 
                "PENDING"
            else "CASH"
        p <- if (held != 0L) 
            price(held)
        else list(nav = 0, date = as.Date(NA))
        value <- units * p$nav
        wealth <- value + cash + receivable
        stopifnot(is.finite(wealth), wealth > 0, units >= 0, 
            cash >= 0, receivable >= 0, !(held != 0L && receivable > 
                0))
        ledger[[i]] <- data.frame(Date = as.character(dt), Signal = signal[i], 
            TargetCode = risk_codes[i], HeldCode = held, Units = units, 
            MarkNAV = p$nav, MarkDate = as.character(p$date), 
            FundValue = value, Cash = cash, Receivable = receivable, 
            Pending = receivable > 0, DueBusinessNumber = if (receivable > 
                0) 
                due
            else NA_real_, BusinessNumber = bn[i], Event = event, 
            STT = fee, ExitLoad = load, TradedNotional = turnover, 
            Wealth = wealth, Return = wealth/previous - 1)
        previous <- wealth
    }
    list(ledger = bind_rows(ledger), events = bind_rows(events))
}

# Purpose: shared mergeRetList implementation.
mergeRetList <-
function (retList) 
{
    args <- unname(retList)
    if (!length(args)) 
        stop("retList must not be empty")
    merged <- Reduce(function(a, b) xts::merge.xts(a, b, all = TRUE), 
        args)
    colnames(merged) <- names(retList)
    merged
}

# Purpose: shared plotCumDrawdown implementation.
plotCumDrawdown <-
function (retList, dateRange = NULL, title, subtitle, outPath, 
    logScale = FALSE, save = TRUE, linetypeBySeries = FALSE, 
    exactEnd = FALSE) 
{
    retList <- lapply(retList, function(x) if (is.null(dateRange)) 
        x
    else x[dateRange])
    merged <- mergeRetList(retList)
    nms <- colnames(merged)
    dates <- index(merged)
    cored <- coredata(merged)
    cored[is.na(cored)] <- 0
    cumM <- apply(1 + cored, 2, cumprod)
    ddM <- cumM/apply(cumM, 2, function(v) cummax(c(1, v))[-1]) - 
        1
    ann <- sapply(nms, function(n) as.numeric(Return.annualized(merged[, 
        n])))
    sr <- sapply(nms, function(n) as.numeric(SharpeRatio.annualized(merged[, 
        n])))
    toLong <- function(m, vname) {
        d <- as.data.frame(m)
        d$Date <- dates
        mutate(pivot_longer(d, -Date, names_to = "System", values_to = vname), 
            System = factor(System, levels = nms))
    }
    cumDf <- toLong(cumM, "Value")
    ddDf <- toLong(ddM, "Drawdown")
    k <- length(nms)
    cumLast <- mutate(ungroup(slice_max(group_by(cumDf, System), 
        Date, n = 1)), lab = sprintf("%s\n%.1f%%  SR %.2f", as.character(System), 
        100 * ann[as.character(System)], sr[as.character(System)]), 
        rk = rank(Value, ties.method = "first"))
    ddLast <- mutate(ungroup(slice_max(group_by(ddDf, System), 
        Date, n = 1)), lab = sprintf("%s %.1f%%", as.character(System), 
        100 * Drawdown), rk = rank(Drawdown, ties.method = "first"))
    cumRange <- range(cumDf$Value, na.rm = TRUE)
    ddRange <- range(ddDf$Drawdown, na.rm = TRUE)
    cumPad <- max(diff(cumRange) * 0.080000000000000002, 0.050000000000000003)
    ddPad <- max(diff(ddRange) * 0.080000000000000002, 0.02)
    cumLast$labelY <- seq(cumRange[1] - cumPad, cumRange[2] + 
        cumPad, length.out = k)[cumLast$rk]
    ddLast$labelY <- seq(ddRange[1] - ddPad, ddRange[2] + ddPad, 
        length.out = k)[ddLast$rk]
    xlim <- range(dates)
    spanDays <- as.numeric(diff(xlim))
    padDays <- spanDays * 0.080000000000000002
    cumLast$xend <- if (exactEnd) 
        cumLast$Date
    else cumLast$Date + padDays
    ddLast$xend <- if (exactEnd) 
        ddLast$Date
    else ddLast$Date + padDays
    dateBrk <- if (spanDays > 7 * 365) 
        "1 year"
    else "6 months"
    dateLbl <- if (spanDays > 7 * 365) 
        "%Y"
    else "%b %Y"
    axisEnd <- max(dates) + 3 * padDays
    ticks <- (scales::breaks_width(dateBrk))(range(dates))
    ticks <- ticks[ticks >= min(dates) & ticks <= max(dates)]
    xScale <- scale_x_date(limits = c(min(dates), axisEnd), breaks = ticks, 
        date_labels = dateLbl, expand = expansion(mult = c(0.01, 
            0.050000000000000003)))
    yCum <- if (logScale) 
        scale_y_continuous(trans = "log10", labels = scales::comma)
    else scale_y_continuous(labels = scales::comma)
    pCum <- ggplot(cumDf, aes(x = Date, y = Value, color = System, 
        linetype = if (linetypeBySeries) 
            System
        else NULL)) + geom_line(linewidth = 0.69999999999999996) + 
        geom_segment(data = cumLast, aes(x = Date, y = Value, 
            xend = xend, yend = labelY), linewidth = 0.25, alpha = 0.59999999999999998) + 
        geom_text(data = cumLast, aes(x = xend, y = labelY, label = lab), 
            hjust = if (exactEnd) 
                1
            else 0, size = 3.6000000000000001, fontface = "bold") + 
        scale_color_viridis_d(end = 0.90000000000000002) + xScale + 
        yCum + labs(title = title, subtitle = subtitle, x = "", 
        y = "Cumulative Return") + theme_economist(base_size = 13) + 
        theme(legend.position = "none", axis.text.x = element_blank(), 
            axis.ticks.x = element_blank(), plot.margin = margin(5, 
                5, 0, 5))
    pDD <- ggplot(ddDf, aes(x = Date, y = Drawdown, color = System)) + 
        geom_line(linewidth = 0.5) + geom_segment(data = ddLast, 
        aes(x = Date, y = Drawdown, xend = xend, yend = labelY), 
        linewidth = 0.25, alpha = 0.59999999999999998) + geom_text(data = ddLast, 
        aes(x = xend, y = labelY, label = lab), hjust = if (exactEnd) 
            1
        else 0, size = 3.2000000000000002, fontface = "bold") + 
        scale_color_viridis_d(end = 0.90000000000000002) + xScale + 
        scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0.050000000000000003, 
            0.14999999999999999))) + labs(x = "", y = "Drawdown", 
        caption = "@StockViz") + theme_economist(base_size = 13) + 
        theme(legend.position = "none", plot.caption = element_text(hjust = 1, 
            size = 9, color = "grey50"), axis.text.x = element_text(angle = 45, 
            hjust = 1, vjust = 1, margin = margin(0, 0, 0, 0)))
    both <- pCum/pDD + plot_layout(heights = c(2.3999999999999999, 
        1))
    if (save) 
        ggsave(outPath, both, width = 13, height = 8.5, dpi = 120)
    invisible(both)
}

# Purpose: shared mf_plot implementation.
mf_plot <-
function (retList, title, subtitle, outPath) 
{
    p <- plotCumDrawdown(retList, title = title, subtitle = subtitle, 
        outPath = outPath, save = FALSE)
    colors <- viridis::viridis(length(retList), end = 0.90000000000000002)
    colors <- apply(grDevices::col2rgb(colors) * 0.68000000000000005, 
        2, function(v) grDevices::rgb(v[1], v[2], v[3], maxColorValue = 255))
    colors <- setNames(colors, names(retList))
    for (k in 1:2) p[[k]] <- suppressMessages(p[[k]] + scale_color_manual(values = colors))
    ggsave(outPath, p, width = 13, height = 8.5, dpi = 140)
    invisible(p)
}

# Purpose: shared reader_report_lines implementation.
reader_report_lines <-
function (lines) 
{
    drop <- grepl("^(## Reproduce and inspect|### Reproduce and verify)$", 
        lines) | grepl("^(Run Rscript|Run `Rscript|Regenerate with|Reproduce with|Reproduce the diagnostics|Artifacts:|The source tables remain read-only|The independent trade audit finds|The shared helper also uses|The cost calculation may omit intraday trades)", 
        lines)
    lines <- lines[!drop]
    for (i in seq_along(lines)) {
        line <- lines[i]
        if (grepl("The public merge_portfolio_returns", line, 
            fixed = TRUE)) {
            line <- "The ETF scenarios apply brokerage of 0%, 0.05% and 0.10%, with STT fixed at 0.10%. Daily net return is the recorded gross return minus eligible absolute traded notional multiplied by the combined cost rate, divided by current portfolio value. Both buys and sells are charged; LIQUIDBEES trades are excluded. STT is a flat modeling assumption, not a statement of statutory ETF tax treatment."
        }
        if (grepl("^(The selected helper output has|The recorded history contains)", 
            line)) {
            sessions <- sub(".*There are ([0-9]+) index sessions.*", 
                "\\1", line)
            stopifnot(grepl("^[0-9]+$", sessions))
            line <- paste0("The portfolio history has gaps, including ", 
                sessions, " trading sessions without valuations. Some trading costs are excluded, so reported returns may be overstated and risk measures are approximate.")
        }
        if (grepl("The shared helper also uses", line, fixed = TRUE)) {
            line <- "The cost calculation may omit intraday trades on the final valuation date. Missing valuations also mean that multi-session changes appear on the next recorded date; session-based annualization and volatility can therefore differ from a complete daily account history."
        }
        replacements <- c(` These are the public names in Azure advisor_model_master.` = "", 
            `The script calculates its returns with common/theme.returns.common.r, then concatenates the daily returns at the cutoff.` = "Daily returns are calculated independently for each portfolio and joined at the cutoff.", 
            `PerformanceAnalytics arithmetic annualization (geometric=FALSE)` = "arithmetic annualization", 
            `Calendar-time CAGR is exported separately in the CSV because the valuation history has missing sessions.` = "Calendar-time CAGR is also calculated because the valuation history has missing sessions.", 
            `Annual bars compound the saved daily returns. The first and last calendar years are partial; the CSV records the actual observation count for every year.` = "Annual bars compound daily returns. The first and last calendar years are partial.", 
            `Current metadata describes the rule` = "The available strategy description states the rule", 
            `The current metadata describes the rule` = "The available strategy description states the rule", 
            `The source descriptions specify` = "The strategy descriptions specify", 
            `Source chain and splice ownership` = "Fund history and transition dates", 
            `Per the corrected user-approved convention` = "Under the assumed execution convention", 
            `user-approved same-close proxy` = "same-close proxy", 
            `user-approved same-day proxy` = "same-day proxy", 
            ` Original artifacts are archived under superseded-prior-close-tplus2/.` = "", 
            `The historical table has no NAV publication or order timestamps.` = "Historical publication and order timestamps are unavailable.", 
            `before helper costs` = "before modeled costs", `before the helper haircut` = "before the modeled trading-cost deduction", 
            `before the helper's additional cost haircut` = "before the additional modeled trading-cost deduction", 
            `common helper's additional cost haircut` = "additional modeled trading-cost deduction", 
            `common helper's additional cost` = "additional modeled trading cost", 
            `shared helper's` = "ETF cost model's", `helper's` = "cost model's", 
            `finite helper cost-adjusted return` = "calculable cost-adjusted return", 
            `helper rules` = "cost assumptions", `helper haircut` = "modeled trading-cost deduction", 
            `pre-helper-cost` = "pre-cost", helper = "cost model", 
            `a 1.70 percentage points gap` = "a gap of 1.70 percentage points")
        for (k in seq_along(replacements)) line <- gsub(names(replacements)[k], 
            replacements[[k]], line, fixed = TRUE)
        lines[i] <- line
    }
    lines <- lines[!grepl("^#{2,4} (Reproduce|Reproduction)", 
        lines)]
    keep <- rep(TRUE, length(lines))
    if (length(lines) > 1L) 
        for (i in 2:length(lines)) if (lines[i] == "" && lines[i - 
            1L] == "") 
            keep[i] <- FALSE
    lines[keep]
}

# Purpose: shared write_reader_report implementation.
write_reader_report <-
function (lines, path) 
{
    writeLines(reader_report_lines(lines), path)
}

