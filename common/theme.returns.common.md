# Recorded model returns after trading costs

`theme.returns.common.r` defines `Common.GetEquityThemeReturns()`. It reads a recorded model/account valuation history and subtracts a flat charge on recorded non-LIQUIDBEES trade turnover. Use the returned `MODEL_RET_BRK` column for after-cost daily returns.

This helper does not simulate a model from holdings or signals. It uses the account history already stored in SQL Server. Its default charges are zero; calling it without explicit rates does not produce a nonzero cost adjustment.

## Setup and usage

You need R packages `RODBC` and `quantmod`, Microsoft ODBC Driver 17 for SQL Server, and access to the configured database. Load the existing configuration rather than copying credentials into a script. The helper expects global variables `dbserver`, `dbname`, `dbuser`, and `dbpassword`; it does not use the `ldb*` connection settings.

This example uses the model ID from the existing smallcap study and resolves its owner instead of assuming a shared user ID:

```r
library(RODBC)
library(quantmod)

source('/mnt/hollandC/StockViz/R/config.r')
source('/mnt/data/blog/common/theme.returns.common.r')

# Resolve the account owner for the exact model ID.
get_model_owner <- function(model_id) {
  stopifnot(length(model_id) == 1L, !is.na(model_id),
            grepl('^[0-9A-Fa-f]{8}-[0-9A-Fa-f]{4}-[0-9A-Fa-f]{4}-[0-9A-Fa-f]{4}-[0-9A-Fa-f]{12}$', model_id))
  con <- odbcDriverConnect(sprintf(
    'Driver={ODBC Driver 17 for SQL Server};Server=%s;Database=%s;Uid=%s;Pwd=%s;',
    dbserver, dbname, dbuser, dbpassword),
    case = 'nochange', believeNRows = TRUE)
  if (!inherits(con, 'RODBC')) stop('Database connection failed')
  on.exit(odbcClose(con), add = TRUE)
  meta <- sqlQuery(con, sprintf(
    "select MODEL_ID, USER_ID, NAME_PUBLIC from ADVISOR_MODEL_MASTER where MODEL_ID='%s'",
    model_id), stringsAsFactors = FALSE)
  if (!is.data.frame(meta)) stop(paste(meta, collapse = '\n'))
  stopifnot(nrow(meta) == 1L, !is.na(meta$USER_ID[1]),
            nzchar(meta$USER_ID[1]))
  meta$USER_ID[1]
}

model_id <- 'CA9C6CAC-6F26-47CE-87B3-08BB96D94583'
user_id <- get_model_owner(model_id)

model <- Common.GetEquityThemeReturns(
  modelId = model_id,
  userId = user_id,
  top = NA,
  stt = 0.001,    # 0.10% of eligible traded value
  brkg = 0.0005   # 0.05% of eligible traded value
)

# Validate the recorded series before selecting an analysis window.
stopifnot(inherits(model, 'xts'), nrow(model) > 1L,
          identical(colnames(model), c('MODEL_RET', 'MODEL_RET_BRK', 'MODEL_PX')),
          !anyDuplicated(index(model)), !is.unsorted(index(model)))
stopifnot(all(is.finite(as.matrix(model))), all(model$MODEL_PX > 0),
          all(model$MODEL_RET_BRK > -1))

net_returns <- model$MODEL_RET_BRK
# Fetch full history first so the first selected date retains its prior-close return.
net_window <- net_returns['2020-01-01/']
# Unit wealth from the returned net returns, not the unadjusted MODEL_PX column.
net_wealth <- cumprod(1 + net_window)
```

The strict validation deliberately stops on missing or invalid rows. Investigate them rather than silently filling returns or dropping dates that carry trades. Use `top = N` for a return stream calculated from the latest N recorded valuations. Use `tail(model, N)` after fetching full history only when you want to retain the prior-close return on the first selected date; these two choices intentionally differ on that first row.

## Arguments and defaults

```r
Common.GetEquityThemeReturns(modelId, userId, top = NA, stt = 0.0, brkg = 0.0)
```

| Argument | Default | Meaning |
| --- | --- | --- |
| `modelId` | Required | `MODEL_ID` in both account valuations and trades. |
| `userId` | Required | `USER_ID` for the recorded account. Both queries filter on this ID as well as the model ID. |
| `top` | `NA` | Fetch all valuations. A positive integer N fetches the latest N valuations and calculates returns within that subset; the first gross return is zero by design. |
| `stt` | `0.0` | Flat decimal turnover charge labeled STT. Applied to both buys and sells. |
| `brkg` | `0.0` | Flat decimal turnover charge labeled brokerage. Applied to both buys and sells. |

Rates are fractions, not percentages or basis-point counts: `0.001` means 0.10%, and `0.0005` means 0.05%. The helper does not validate rates or identifiers and interpolates identifiers directly into SQL; use trusted, validated IDs and finite, nonnegative scalar rates.

Prior studies commonly pass `stt = 0.1/100` and `brkg = 0.05/100` explicitly. The smallcap and midcap studies compare brokerage rates `c(0, 0.0005, 0.001)` with STT fixed at `0.001`. These are study assumptions, not function defaults or a statement of statutory tax treatment. In particular, `brkg = 0` with `stt = 0.001` is not a zero-cost scenario.

## Returned columns

The result is a date-indexed `xts` object with these columns:

| Column | Meaning |
| --- | --- |
| `MODEL_RET` | Arithmetic valuation return from `quantmod::dailyReturn()`, before this helper's additional charges. |
| `MODEL_RET_BRK` | `MODEL_RET` minus the combined STT and brokerage charge divided by that date's valuation. Despite its name, this includes both passed rates. |
| `MODEL_PX` | Recorded cash + equity + futures value, with SQL NULL components replaced by zero. This is account value, not a rebased or cost-adjusted price series. |

Both valuation queries order valuations descending; `xts()` orders the observations chronologically. The helper uses the available valuation dates rather than constructing a complete exchange calendar. Gaps span the change between successive recorded valuations, so audit the calendar before treating every row as one trading session.

`dailyReturn()` uses its default leading-period behavior. In the checked single-value-per-date case, the first gross return is zero because there is no earlier valuation. The helper can still subtract first-date trading costs, producing a negative first net return. Do not automatically replace that net return with zero. If an analysis excludes inception, document the exclusion and the costs it removes.

## Cost calculation

For each date `t`, both branches calculate:

```text
V[t]       = COALESCE(CASH_VALUE, 0)
           + COALESCE(EQUITY_VALUE, 0)
           + COALESCE(FUTURES_VALUE, 0)
turnover[t] = sum(abs(QUANTITY * PRICE)) for SYMBOL <> 'LIQUIDBEES'
cost[t]    = turnover[t] * (stt + brkg)
net[t]     = gross[t] - cost[t] / V[t]
```

Important details:

- Turnover includes the absolute value of each eligible trade, so purchases and sales both incur the same rate. It is not net turnover or a once-per-round-trip charge.
- The denominator is the current date's recorded valuation, not the previous close. The helper subtracts a daily return drag; it does not rerun the account ledger with fees deducted from cash.
- LIQUIDBEES trades incur no additional charge here, but the valuation uses the full `EQUITY_VALUE`, not `EQ_VAL_WO_LIQ`.
- The SQL query also counts trades, but the count does not affect cost. The returned object does not expose turnover, trade count, or the currency cost.
- On dates without eligible trades, turnover and count become zero. If the trade query returns no rows, the helper returns identical gross and net return columns regardless of the rates.
- The helper outer-merges valuation, trade, and return dates. A trade date without a valuation can therefore create a row with missing valuation/returns; it does not interpolate a NAV for that date.

These charges are not an all-in execution-cost model. The helper adds no separate slippage, spread, market impact, exchange fees, GST, stamp duty, financing, or futures multiplier logic. It applies exactly `abs(QUANTITY * PRICE)` and the two supplied rates. Check the underlying valuation/trade accounting before adding costs already embedded in the recorded values.

## Limitations and failure cases

1. `top = N` deliberately fetches N valuations, not an extra preceding valuation. Its first gross return is zero, and eligible first-date costs can make its first net return negative. It does not reproduce the first return from a full-history stream sliced to N rows. This is intended behavior, not an off-by-one defect.
2. Verify the model/account pair before calling. An empty valuation query is not handled gracefully, and the function has no structured SQL-error handling. Incorrect IDs or connectivity failures can surface later as `xts` or indexing errors.
3. Audit one positive valuation per date. The helper casts timestamps to dates but does not deduplicate multiple intraday rows, reject zero NAVs, or validate finite results.
4. The trade window includes the entire final valuation date using `TIME_STAMP < DATEADD(day, 1, CAST('END_DATE' AS DATE))`. Final-date midnight, intraday, and end-of-day trades are included; the following day's midnight is excluded. Trades are then grouped by calendar date. This fixes the former midnight-only upper bound.
5. Check cash flows. The helper takes percentage changes in account value without adjusting for deposits or withdrawals. It is not a cash-flow-adjusted time-weighted return calculation.
6. Check connection cleanup after failures. The normal path closes its own ODBC connection, but the helper has no `on.exit()` cleanup if it errors after connecting. Each call opens a new connection; it has no built-in cache or connection argument.
7. Do not infer causal execution rules from this stream. These are recorded account returns; the helper does not establish signal timing, next-day fills, or whether the model history is live or reconstructed.

For a change of model/account, calculate returns separately, then concatenate return segments at a documented cutoff. Do not divide one account's NAV by another account's NAV. The midcap study keeps the predecessor through its cutoff and uses the successor's independently calculated returns afterward. It does not add a synthetic liquidation/reinvestment charge; add one explicitly only if your study requires it.

For several models, merge `MODEL_RET_BRK` columns and choose the comparison calendar explicitly. Do not backfill later-incepting models or replace missing returns with zero. Aggregate to monthly returns by compounding daily net returns, not by summing them.

## Prior usage and verification

The usage above follows these callers, relative to `/mnt/data/blog`:

- [`technical/sma-smallcap/analysis.R`](../technical/sma-smallcap/analysis.R): resolves the owner from `ADVISOR_MODEL_MASTER` and requests the three brokerage scenarios.
- [`technical/sma-midcap/analysis.R`](../technical/sma-midcap/analysis.R): validates the returned columns and splices independently calculated account returns.
- [`momentum/factor-max/models.R`](../momentum/factor-max/models.R): selects `MODEL_RET_BRK`, merges multiple models, and compounds monthly returns. Its separately defined switching drag belongs to that strategy, not this helper.
- [`volatility/sharpe/rolling-model.R`](../volatility/sharpe/rolling-model.R): historical explicit-rate usage. Do not copy its later zero-return replacement and backward-filling logic; those operations are not part of the helper and alter the stream.

Regression checks execute the helper with controlled database responses. They cover the numeric `top` date alias, inclusion of futures value in both branches, latest-N selection, intended first-row zero gross return and nonzero cost deduction, subsequent-return parity with full history, output names, no-trade behavior, and normal connection closure. The numeric branch now includes the `DS` alias and `FUTURES_VALUE`; its N-valuation/first-row semantics are unchanged. These checks use fixtures, not a fresh live database download.

Run the regression checks with:

```sh
Rscript /mnt/data/blog/common/theme.returns.common.tests.R
```
