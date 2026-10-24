# Smallcap SMA: recorded ETF portfolios and mutual-fund alternatives

The recorded ETF analysis represents the live Tactical SMALLCAP 250 model portfolio; it is not a backtest in the traditional sense or an independently audited investor return. The mutual-fund alternatives are separate historical simulations with an explicitly idealized same-close signal.

## Portfolio and fund history

The comparison starts on 2023-04-11, the first recorded ETF valuation, and ends on 2026-10-23. The recorded model trades HDFCSML250 and uses LIQUIDBEES defensively. The study uses a fixed 50-trading-day SMA, matching the model description; it is not optimized from these results.

Equity purchases use Nippon India Nifty Smallcap 250 Index Fund - Direct Plan - Growth Option (148519). The defensive fund is Nippon India Overnight Fund - Direct Plan - Growth Option (145810); the alternative holds zero-interest cash. Both schemes predate the comparison, so no predecessor fund or ETF NAV proxy is needed.

## Execution and costs

Each signal compares NIFTY SMALLCAP 250 TR with its trailing 50-session SMA. A strict close above the SMA selects equity; equality selects the defensive state. The final close is assumed to trigger redemption at that same day's NAV. Because the final close is unavailable before the actual mutual-fund order cutoff, this is an explicit order-cutoff/look-ahead limitation, not verified executable performance.

In the overnight version, a bearish Friday signal redeems equity at Friday NAV and subscribes to the overnight fund at Monday NAV, assuming no holiday or missing transaction NAV. Proceeds earn nothing while pending. The destination sleeve remains frozen after redemption, and a newly purchased fund cannot be sold that day. These next-business-session rules apply symmetrically when moving back to equities.

In the cash version, equity redemption proceeds become available on the next business session and remain uninvested at zero interest. Once cash is settled, a bullish signal purchases equity at that day's NAV without another redemption delay. It does not force an overnight purchase after a signal reversal. A newly purchased equity fund cannot be sold that day.

Both MF versions charge 0.001% STT on equity sales only. Neither overnight sales nor purchases attract modeled STT. The smallcap index fund was launched with no exit load, so the Motilal-specific load sensitivity from the midcap study is not carried over. Expenses embedded in NAV remain embedded. Stamp duty, other fees, investor taxes, minimum subscriptions and fractional-unit rounding are not separately modeled.

The recorded ETF scenarios retain STT of 0.10% and brokerage of 0%, 0.05% or 0.10%, charged on eligible buys and sells; LIQUIDBEES is excluded. These are the same flat sensitivity assumptions as the midcap comparison, not a statement of statutory ETF taxation.

Transactions require exact-date NAVs; absent transaction NAVs defer orders. Valuation uses the most recent observed NAV and never a future NAV. Business sessions are weekday index sessions, an approximation of actual fund dealing calendars. Both MF versions start with one unit of cash and make the first eligible subscription; the first simulated return is zero. The index reference is also seeded on that initial valuation date.

## What the numbers say

For SMA50, zero-interest cash has CAGR 18.85%, Sharpe 1.42 and maximum drawdown 16.16%, versus 20.08%, 1.53 and 14.87% with the overnight fund.
The recorded ETF at 0.05% brokerage has CAGR 20.89%, Sharpe 1.62 and maximum drawdown 15.75%.
Cash gives up overnight-fund interest but avoids its redemption delay and frozen defensive purchases. These trade-offs depend on the observed path. Differences from the recorded ETF also reflect intraday timing, ETF market prices versus scheme NAVs, and potentially different historical signals. They are not a clean estimate of mutual-fund implementation drag.

## Measurement and limitations

The portfolio history has gaps, including 14 index sessions without valuations. Some trading costs may be excluded, so reported returns may be overstated and risk measures are approximate.
CAGR, volatility and Sharpe use 252 observations per year and a zero risk-free rate. Maximum drawdown is a positive loss magnitude and includes initial wealth of one. Calmar is CAGR divided by maximum drawdown. Intervening fund returns are compounded onto the recorded ETF valuation dates for comparisons; missing portfolio values are not fabricated. Native-calendar fund metrics are retained separately.

There is no PRE history through 2019-12-31 for this recorded portfolio. POST begins 2020-05-01, but the available comparison starts later; consequently POST and FULL contain the same observations. These are descriptive windows, not training and independent holdout samples.

The recorded account is a model portfolio, not a broker statement. Historical order cutoffs, funding credits, signal publication, cash flows and changes to the live rule are not independently verified. The reconstructed same-close signal may overstate attainable performance.

## POST comparison

Observed dates: 2023-04-11 through 2026-10-23.

| Series | CAGR | Volatility | Sharpe | Max drawdown | Calmar |
|---|---:|---:|---:|---:|---:|
| ETF brk 0.00% | 21.60% | 12.10% | 1.68 | 15.24% | 1.42 |
| ETF brk 0.05% | 20.89% | 12.14% | 1.62 | 15.75% | 1.33 |
| ETF brk 0.10% | 20.18% | 12.18% | 1.57 | 16.26% | 1.24 |
| NIFTY SMALLCAP 250 TR | 19.71% | 18.27% | 1.08 | 26.01% | 0.76 |
| MF SMA50 Overnight | 20.08% | 12.50% | 1.53 | 14.87% | 1.35 |
| MF SMA50 Cash | 18.85% | 12.75% | 1.42 | 16.16% | 1.17 |

![Cumulative return and drawdown](cumulative_post.png)

The recorded ETF and reconstructed funds share observation dates, but not necessarily intraday execution, market prices or the exact signal history.

![Performance metrics](metrics_post.png)

![SMA50 comparison detail](sma50_cumulative_post.png)

## FULL comparison

Observed dates: 2023-04-11 through 2026-10-23.

| Series | CAGR | Volatility | Sharpe | Max drawdown | Calmar |
|---|---:|---:|---:|---:|---:|
| ETF brk 0.00% | 21.60% | 12.10% | 1.68 | 15.24% | 1.42 |
| ETF brk 0.05% | 20.89% | 12.14% | 1.62 | 15.75% | 1.33 |
| ETF brk 0.10% | 20.18% | 12.18% | 1.57 | 16.26% | 1.24 |
| NIFTY SMALLCAP 250 TR | 19.71% | 18.27% | 1.08 | 26.01% | 0.76 |
| MF SMA50 Overnight | 20.08% | 12.50% | 1.53 | 14.87% | 1.35 |
| MF SMA50 Cash | 18.85% | 12.75% | 1.42 | 16.16% | 1.17 |

![Cumulative return and drawdown](cumulative_full.png)

The recorded ETF and reconstructed funds share observation dates, but not necessarily intraday execution, market prices or the exact signal history.

![Performance metrics](metrics_full.png)

![SMA50 comparison detail](sma50_cumulative_full.png)

## Annual returns

![Calendar-year compounded returns](annual_returns.png)

The first and last calendar years are partial. Annual bars compound observed daily returns.

## Why cash MF and recorded ETF returns need not match

| Series | CAGR | Volatility | Sharpe | Max drawdown | Calmar |
|---|---:|---:|---:|---:|---:|
| Cash SMA50 no STT | 18.86% | 12.75% | 1.42 | 16.15% | 1.17 |
| ETF closes SMA50 Cash | 22.77% | 11.96% | 1.78 | 13.98% | 1.63 |
| MF Cash: recorded switch calendar | 18.65% | 12.75% | 1.41 | 16.46% | 1.13 |
| Recorded ETF before modeled costs | 23.03% | 12.03% | 1.78 | 14.21% | 1.62 |

The diagnostic replays replace the reconstruction's signal calendar with the recorded ETF sleeve calendar, or replace equity NAVs with ETF market closes. They retain the cash implementation's funding and purchase-day restrictions. The recorded calendar is known after the fact, so these controls are explanatory counterfactuals, not deployable alternatives or an additive attribution. Market-price deviations, mark quality and intraday fills need scrutiny before treating a closing-price replay as attainable.

The same-close MF signal retains its order-cutoff/look-ahead limitation in every diagnostic. Recorded ETF costs may offset part of its pre-cost advantage; removing MF STT alone does not resolve differences in trading dates and execution prices.

Sources: [Nippon Smallcap 250 launch terms](https://zfunds.in/m/nippon-india-nifty-smallcap-250-index-fund-nfo); [AMFI scheme identities](https://www.amfiindia.com/spages/NAVAll.txt).

