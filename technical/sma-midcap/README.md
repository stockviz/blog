# Midcap SMA: recorded ETF portfolios and transaction costs

The recorded ETF portfolio analysis is not a backtest in the traditional sense. It is a representation of live portfolios using ETFs, based on recorded model-account valuations and trades. It is not an independently verified investor return or a reconstruction of historical signals.

## Portfolio history

The series uses Tactical Midcap 100 from its first recorded valuation through 2019-02-07 inclusive, then Tactical MIDCAP 150 from 2019-02-08 onward.

The strategy descriptions specify a 20-trading-day SMA rule: invest in the relevant midcap ETF when the underlying index is above its SMA and otherwise hold cash. The first portfolio references M100; the successor references NIFTY MIDCAP 150. Recorded trades also include LIQUIDBEES, so the defensive leg is not necessarily zero-yield cash.

Each portfolio has its own NAV base. Daily returns are calculated independently for each portfolio and joined at the cutoff. It never divides the successor NAV by the predecessor NAV. The successor inception row on 2019-02-07 is excluded; the predecessor return and its costs on that date are retained. The successor return on 2019-02-08 uses its own prior close. No extra synthetic liquidation or reinvestment charge is added at the splice. This is a stitched history, not evidence that one investor transferred between accounts at those exact prices.

## What the numbers say

Across 2017-03-14 through 2026-10-23, CAGR falls from 21.15% at zero brokerage to 18.22% at 0.10% brokerage, a 2.94 percentage-point annualized reduction. STT remains 0.10% in both cases.
At the highest brokerage assumption, Sharpe is 1.40 and maximum drawdown is 12.29%. The gross NIFTY MIDCAP 150 TR reference has CAGR 16.62%, Sharpe 0.95 and maximum drawdown 43.06% over the same observed dates.

These comparisons describe this recorded path. They do not establish a timing edge, future returns, or the superiority of one ETF universe. Brokerage is a sensitivity assumption, not a parameter selected for deployment.

## Costs and measurement

The ETF scenarios apply brokerage of 0%, 0.05% and 0.10%, with STT fixed at 0.10%. Daily net return is the recorded gross return minus eligible absolute traded notional multiplied by the combined cost rate, divided by current portfolio value. Both buys and sells are charged; LIQUIDBEES trades are excluded. STT is a flat modeling assumption, not a statement of statutory ETF tax treatment.

The cost adjustment is an additive daily-return haircut, compounded afterward; it is not a cash-account rerun with resized positions. ETF expenses and tracking differences embedded in the recorded NAV remain embedded. Slippage, bid-ask spreads, market impact, GST, stamp duty, other fees and investor taxes are not separately modeled. Any charges already embedded in the source NAV cannot be independently identified here.

CAGR, volatility and Sharpe use 252 observed sessions per year; Sharpe uses a zero risk-free rate and arithmetic annualization. Maximum drawdown is a positive loss magnitude and includes initial wealth of one. Calmar is CAGR divided by maximum drawdown. Calendar-time CAGR is also calculated because the valuation history has missing sessions. Zero-return observations are retained.

PRE ends 2019-12-31. POST begins 2020-05-01. FULL includes every retained observation, including January-April 2020, which is omitted from the PRE/POST slices. These are descriptive reporting windows, not training and independent holdout samples. Window charts rebase wealth and drawdown but retain the underlying continuous daily cost-adjusted returns.

The NIFTY MIDCAP 150 TR reference is aligned to precisely the portfolio valuation dates. Its return spans any intervening missing sessions. It is a gross index, without ETF implementation costs, and is not an exact universe match for the earlier midcap-100 portfolio.

## Source limitations: results are provisional

The portfolio history has gaps, including 51 trading sessions without valuations. Some trading costs are excluded, so reported returns may be overstated and risk measures are approximate.

Source accounts are model portfolios, not broker statements. This analysis does not verify external cash flows, execution fills, signal-publication timing, historical changes to the rule, or the tradability of the source account notional. The available strategy description states the rule but does not prove it was unchanged throughout history. These limitations prevent treating the result as an audited live track record.

## PRE period

2017-03-14 through 2019-12-31; 676 observed valuation sessions.

| Series | CAGR | Volatility | Sharpe | Max drawdown | Calmar |
|---|---:|---:|---:|---:|---:|
| Brokerage 0.00% | 15.91% | 13.24% | 1.18 | 11.14% | 1.43 |
| Brokerage 0.05% | 14.15% | 13.29% | 1.06 | 11.72% | 1.21 |
| Brokerage 0.10% | 12.41% | 13.34% | 0.94 | 12.29% | 1.01 |
| NIFTY MIDCAP 150 TR | 7.38% | 14.88% | 0.55 | 23.50% | 0.31 |

![Cumulative wealth and drawdown](cumulative_pre.png)

At 0.10% brokerage, CAGR is 12.41% versus 15.91% at zero brokerage; maximum drawdown is 12.29% versus 11.14%. Both retain the same recorded holdings and dates.

Against the index, the 0.10% brokerage portfolio has a CAGR difference of +5.03 percentage points and a 11.21 percentage-point smaller maximum drawdown. The POST period gives up growth for a smoother path; the FULL-period return advantage should not obscure that trade-off.

![Performance metrics](metrics_pre.png)

## POST period

2020-05-04 through 2026-10-23; 1574 observed valuation sessions.

| Series | CAGR | Volatility | Sharpe | Max drawdown | Calmar |
|---|---:|---:|---:|---:|---:|
| Brokerage 0.00% | 22.67% | 11.64% | 1.81 | 10.84% | 2.09 |
| Brokerage 0.05% | 21.31% | 11.70% | 1.71 | 11.07% | 1.93 |
| Brokerage 0.10% | 19.97% | 11.77% | 1.61 | 11.30% | 1.77 |
| NIFTY MIDCAP 150 TR | 25.78% | 17.13% | 1.43 | 21.12% | 1.22 |

![Cumulative wealth and drawdown](cumulative_post.png)

At 0.10% brokerage, CAGR is 19.97% versus 22.67% at zero brokerage; maximum drawdown is 11.30% versus 10.84%. Both retain the same recorded holdings and dates.

Against the index, the 0.10% brokerage portfolio has a CAGR difference of -5.81 percentage points and a 9.82 percentage-point smaller maximum drawdown. The POST period gives up growth for a smoother path; the FULL-period return advantage should not obscure that trade-off.

![Performance metrics](metrics_post.png)

## FULL period

2017-03-14 through 2026-10-23; 2332 observed valuation sessions.

| Series | CAGR | Volatility | Sharpe | Max drawdown | Calmar |
|---|---:|---:|---:|---:|---:|
| Brokerage 0.00% | 21.15% | 12.36% | 1.61 | 11.14% | 1.90 |
| Brokerage 0.05% | 19.68% | 12.42% | 1.51 | 11.72% | 1.68 |
| Brokerage 0.10% | 18.22% | 12.47% | 1.40 | 12.29% | 1.48 |
| NIFTY MIDCAP 150 TR | 16.62% | 17.86% | 0.95 | 43.06% | 0.39 |

![Cumulative wealth and drawdown](cumulative_full.png)

At 0.10% brokerage, CAGR is 18.22% versus 21.15% at zero brokerage; maximum drawdown is 12.29% versus 11.14%. Both retain the same recorded holdings and dates.

Against the index, the 0.10% brokerage portfolio has a CAGR difference of +1.60 percentage points and a 30.77 percentage-point smaller maximum drawdown. The POST period gives up growth for a smoother path; the FULL-period return advantage should not obscure that trade-off.

![Performance metrics](metrics_full.png)

## Annual returns

![Calendar-year compounded returns](annual_returns.png)

Annual bars compound daily returns. The first and last calendar years are partial.

<!-- MF_COMPARISON_BEGIN -->
## Reconstructed mutual-fund-style SMA20 system

This added series is an explicitly idealized, same-close-signal research backtest, unlike the recorded live ETF model-account series above. It uses observed scheme NAVs but does not verify that the completed closing signal was available before the same-day order cutoff. Before September 2019 it uses an ETF NAV as an explicitly hypothetical mutual-fund-style proxy; it is not a tradable all-mutual-fund history.

### Fund history and transition dates

| Sleeve | Scheme | Active source interval |
|---|---|---|
| Equity | 114456 Motilal Oswal Nifty Midcap 100 ETF | 2017-03-14 through 2019-09-10 |
| Equity | 147622 Motilal Oswal Nifty Midcap 150 Index Fund - Direct Growth | 2019-09-11 through 2021-02-22 |
| Equity | 148726 Nippon India Nifty Midcap 150 Index Fund - Direct Growth | 2021-02-23 onward |
| Defensive | 119110 HDFC Overnight Direct Growth, formerly HDFC CM Call Plan | 2017-03-14 through 2018-12-18 |
| Defensive | 145810 Reliance/Nippon India Overnight Direct Growth | 2018-12-19 onward |

The dates above activate the preferred source, not an instantaneous holding replacement. If invested in an outgoing scheme, the engine redeems it at the first eligible exact-date NAV, waits for the configured settlement gap, then subscribes to the successor. If that sleeve is not held, the next purchase uses its then-active scheme. Every migration is in the trade ledger. It never divides NAVs belonging to different schemes. HDFC/CM Call supplies observed pre-Nippon defensive returns; no defensive ETF is used. The HDFC scheme was renamed/reclassified in 2018, so its earlier history is a predecessor proxy rather than proof that today's formal overnight mandate applied unchanged.

### Timing and accounting contract

The signal is NIFTY MIDCAP 150 TR close strictly above its trailing 20 observed index-session SMA; equality selects the defensive fund. Under the assumed execution convention, the final close is a same-day signal proxy: a Friday signal redeems the held fund at Friday NAV, then buys the destination at Monday NAV, assuming no holiday or missing NAV. The final close is not known before the same-day MF cutoff; this is an explicit cutoff/look-ahead limitation, not a verified executable strategy. An initial unit of cash subscribes at the first eligible NAV on 2017-03-14; the first simulated return is zero.

For every sleeve change or mandatory scheme migration, redeem at signal-date T NAV; proceeds are non-interest-bearing pending cash until the destination purchase at the next eligible business-session NAV (T+1). The destination sleeve remains frozen when selling: an intervening reversal does not cancel a pending switch. A purchase cannot be sold that day; the earliest reversal is the following eligible day. This one-session delay applies symmetrically to equity and overnight sales as a declared modeling convention; actual historical funding eligibility is not verified.

Business sessions are weekday NIFTY MIDCAP 150 index sessions; special weekend exchange sessions may affect the SMA and marks but do not permit MF orders. Exact-date NAVs are mandatory for every buy and sell; missing transaction NAVs defer execution. Economic holdings are marked with the most recent observed NAV, never a future NAV. Daily marks may therefore be stale across fund holidays, but stale marks cannot be execution prices. Historical publication and order timestamps are unavailable. Same-date closing-signal execution is explicitly idealized and may overstate performance; actual historical cutoff/funding eligibility is not verified.

Equity redemptions pay STT of 0.001% (decimal 0.00001). There is no STT on buys or on either defensive scheme. The ETF-NAV proxy receives the same hypothetical equity-sale STT and MF timing, not actual ETF brokerage/spread/tax treatment. The new arm has no brokerage; do not interpret differences from the ETF cost scenarios as a controlled instrument-only experiment. Fund expenses and tracking error embedded in NAV are retained.

The requested STT-only case omits exit loads. A separate +MO load sensitivity assumes 1% on Motilal 150 redemptions held 15 calendar days or less, including migration redemptions. This applies the observed published schedule throughout its 2019-2021 segment as an explicit assumption, not a verified historical load series. No other exit loads, purchase stamp duty, GST, investor capital-gains tax, fractional-unit rounding, minimum subscriptions, spreads or market impact are modeled. The load sensitivity is more conservative but neither case is an audited executable investor return.

### Measured findings

On the exact ETF-account observation dates, the reconstructed STT-only arm has full-period CAGR 15.74%, Sharpe 1.39 and maximum drawdown 13.05%. With the assumed Motilal exit load, these become 14.61%, 1.28 and 13.05%.
The recorded ETF arm at 0.05% brokerage has full-period CAGR 19.68%, Sharpe 1.51 and maximum drawdown 11.72%. The reconstruction is -3.94 percentage points different in CAGR; different source histories, defensive returns, execution and costs all contribute.
For POST, the STT-only reconstruction has CAGR 18.47%, Sharpe 1.53 and maximum drawdown 13.05%. These windows describe a fixed rule, not a train-selected strategy or independent holdout.
The STT-only trade ledger contains 202 purchases and 201 redemptions. Pending-proceeds days are 8.6% of native index sessions. At the final date the recorded simulation state is HOLD.

The reconstruction runs on every observed index session from the original 2017-03-14 start. For combined figures, its intervening returns are compounded into the same dates as the recorded ETF accounts; the 51 missing portfolio valuations are not fabricated or filled with zero. Native complete-calendar returns and metrics are exported separately. Matched-date metrics can differ from native session metrics because missing account dates compress observations. Existing ETF-only charts and tables are unchanged.

<!-- EXECUTION_NOTES_BEGIN -->
### What the execution assumptions mean

Correction: the current baseline follows Friday signal -> Friday equity redemption NAV -> Monday overnight purchase NAV, assuming no holiday or missing exact-date NAV. The former Friday signal -> Monday redemption -> Wednesday purchase was not the requested system. Its 9.10% CAGR and associated gap explanation are superseded as baseline findings.

Friday's completed closing signal is a same-day proxy. It is not available before the same-day MF cutoff, so the resulting same-close controls have an explicit cutoff/look-ahead limitation. No future-dated NAV is used, but this does not make the closing signal available before the order deadline.

All rows use matched dates 2017-03-14 through 2026-10-23 and 252-session annualization.

| Execution assumption | CAGR | Sharpe | Max drawdown |
|---|---:|---:|---:|
| MF: same-close proxy, T+1 replacement | 15.74% | 1.39 | 13.05% |
| MF: same-close proxy, T+1, no STT | 15.75% | 1.39 | 13.04% |
| MF: T+2, original | 9.10% | 0.83 | 19.58% |
| MF: T+2, no STT | 9.11% | 0.83 | 19.58% |
| MF: T+1 replacement | 12.08% | 1.04 | 19.87% |
| MF: no settlement gap, next-close orders | 13.36% | 1.10 | 18.30% |
| MF: idealized same-close signal fill | 20.32% | 1.69 | 10.90% |
| MF NAVs: observed ETF switch dates, no gap | 19.05% | 1.60 | 13.33% |
| ETF closes + overnight: observed switch dates | 22.97% | 1.72 | 21.29% |
| Recorded ETF: before modeled costs | 24.16% | 1.83 | 10.39% |
| Recorded ETF: STT 0.10%, brokerage 0% | 21.15% | 1.61 | 11.14% |
| Recorded ETF: STT 0.10%, brokerage 0.05% | 19.68% | 1.51 | 11.72% |

#### 1. MF: same-close proxy, T+1 replacement

Current baseline: Friday final close below SMA20 triggers equity redemption at Friday NAV. The equity holding earns through Friday, not the Friday-to-Monday equity return. Net proceeds remain non-interest-bearing receivables until the overnight purchase at Monday NAV; overnight returns begin Monday-to-Tuesday. T is the redemption transaction date: Friday is T and Monday is T+1 business session. The final close is used as a same-day proxy even though it is unavailable before the actual MF cutoff: this is an explicit cutoff/look-ahead execution assumption, not verified executable performance.

#### 2. MF: same-close proxy, T+1, no STT

Current baseline without STT: keep the same Friday redemption, Monday purchase, frozen destination and no-purchase-day sale, but set equity-sale STT to zero. Only the tax changes.

#### 3. MF: T+2, original

Superseded original timing: Friday final close triggers redemption at Monday NAV, retaining equity exposure through Monday. Proceeds then wait until Wednesday NAV for the purchase. This prior-close/T+2 case is the old 9.10% result, not the corrected baseline. Its extra delays did not match the requested convention.

#### 4. MF: T+2, no STT

Superseded original timing without STT: keep the old Monday redemption and Wednesday purchase, removing only STT. This is a historical tax control of the old timing contract.

#### 5. MF: T+1 replacement

Legacy T+1 replacement: Friday final close triggers Monday redemption and Tuesday purchase. This shortens the old funding delay but still has the old signal-to-redemption lag. Despite the T+1 wording, it is not the corrected Friday-redemption/Monday-purchase baseline.

#### 6. MF: no settlement gap, next-close orders

No settlement gap, next-close orders: Friday final close triggers a Monday-NAV sale and Monday-NAV replacement purchase. The old holding earns Friday-to-Monday; the new one earns Monday-to-Tuesday. This needs immediate funding or a prefunded bridge. It removes the funding gap but not the old signal lag. The switch sells an existing holding, not the fund just purchased that day.

#### 7. MF: idealized same-close signal fill

Idealized same-close immediate switch: calculate the signal from Friday final close, redeem at Friday NAV and buy the replacement at Friday NAV. The replacement earns Friday-to-Monday. This shares the corrected baseline's cutoff/look-ahead limitation and additionally removes its one-business-session purchase delay. It is not the corrected baseline.

#### 8. MF NAVs: observed ETF switch dates, no gap

Observed ETF schedule at scheme NAVs: read the recorded ETF trades after the fact, carry their equity/defensive sleeve choice forward, and switch the reconstructed funds at the same date's NAV without a funding gap. LIQUIDBEES purchases identify defensive choices but the replay holds HDFC/Nippon overnight funds, not LIQUIDBEES. Preferred-source migrations may also trigger switches. This is ex-post attribution, not a causal reconstruction of the live rule or its intraday fills.

#### 9. ETF closes + overnight: observed switch dates

ETF closing-price replay: retain the observed switching calendar but substitute MOM100 market closes for the early equity segment and MID150BEES closes for the later segments. Retain the non-ETF overnight chain and small equity-sale STT. Source handovers follow the reconstruction, not necessarily the recorded account. This probes price/source effects; it is not the actual ETF account or a clean tracking-error estimate.

#### 10. Recorded ETF: before modeled costs

Recorded ETF before modeled costs: use the recorded account valuation returns and original portfolio splice without the additional modeled trading-cost deduction. Source-account prices, cash treatment and any embedded charges remain. This is not an MF-engine simulation and is not guaranteed completely fee-free.

#### 11. Recorded ETF: STT 0.10%, brokerage 0%

Recorded ETF with zero brokerage: apply the cost model's original 0.10% STT assumption to eligible absolute traded notional on buys and sells, excluding LIQUIDBEES. This differs from the MF's 0.001% equity-sale-only contract and is not a claim about statutory ETF taxes. Previously disclosed missing-valuation cost omissions remain.

#### 12. Recorded ETF: STT 0.10%, brokerage 0.05%

Recorded ETF with 0.05% brokerage: use the same recorded path and cost assumptions, charging 0.10% STT plus 0.05% brokerage on eligible transaction notional, excluding LIQUIDBEES. These are transaction rates, not annual expenses. This is the recorded comparator used in the gap discussion.

#### Rules retained in the corrected baseline

The destination sleeve remains frozen when selling; a Monday signal reversal does not cancel the committed Monday purchase. That purchase cannot be redeemed on Monday; the earliest sale is Tuesday. The next-business-session purchase delay applies symmetrically to equity and overnight redemptions and held-scheme migrations. Equity sales alone pay 0.001% STT; overnight sales and all purchases pay none. The primary case excludes exit loads; the separately shown +MO load sensitivity is unchanged.

Business sessions are weekday index sessions; holidays or missing exact-date transaction NAVs can defer execution. All held schemes are marked with observed same-date or prior NAVs, never future NAVs. The pre-index-fund equity ETF is a NAV proxy under the same hypothetical MF timing; no defensive ETF is used. Actual historical funding and order cutoff eligibility are not verified.

The corrected baseline has 206 pending-proceeds sessions (8.6% of native observations), 202 purchases, and 47 purchases opposite its latest closing signal because destinations remain frozen. These replace the old counts of 380 pending sessions and 44 opposite-signal purchases.

The controls are not an additive causal decomposition. Funding, frozen destinations, signal time, execution time and source prices interact. Same-close results are idealized; observed trade schedules are known only ex post. Higher returns do not establish historical executability.

<!-- EXECUTION_NOTES_END -->

### Matched PRE comparison

| Series | CAGR | Volatility | Sharpe | Max drawdown | Calmar |
|---|---:|---:|---:|---:|---:|
| Brokerage 0.00% | 15.91% | 13.24% | 1.18 | 11.14% | 1.43 |
| Brokerage 0.05% | 14.15% | 13.29% | 1.06 | 11.72% | 1.21 |
| Brokerage 0.10% | 12.41% | 13.34% | 0.94 | 12.29% | 1.01 |
| NIFTY MIDCAP 150 TR | 7.38% | 14.88% | 0.55 | 23.50% | 0.31 |
| MF SMA20 (STT only) | 7.86% | 9.29% | 0.86 | 10.53% | 0.75 |
| MF SMA20 (+MO load) | 6.66% | 9.48% | 0.73 | 12.31% | 0.54 |

![Recorded and reconstructed comparison](comparison_cumulative_pre.png)

The lines share observation dates but not their execution or cost contracts. The lower panel shows window-rebased drawdown including initial wealth.

![Matched performance metrics](comparison_metrics_pre.png)

![Fund-family detail](mf_cumulative_pre.png)

### Matched POST comparison

| Series | CAGR | Volatility | Sharpe | Max drawdown | Calmar |
|---|---:|---:|---:|---:|---:|
| Brokerage 0.00% | 22.67% | 11.64% | 1.81 | 10.84% | 2.09 |
| Brokerage 0.05% | 21.31% | 11.70% | 1.71 | 11.07% | 1.93 |
| Brokerage 0.10% | 19.97% | 11.77% | 1.61 | 11.30% | 1.77 |
| NIFTY MIDCAP 150 TR | 25.78% | 17.13% | 1.43 | 21.12% | 1.22 |
| MF SMA20 (STT only) | 18.47% | 11.53% | 1.53 | 13.05% | 1.42 |
| MF SMA20 (+MO load) | 17.71% | 11.63% | 1.46 | 13.05% | 1.36 |

![Recorded and reconstructed comparison](comparison_cumulative_post.png)

The lines share observation dates but not their execution or cost contracts. The lower panel shows window-rebased drawdown including initial wealth.

![Matched performance metrics](comparison_metrics_post.png)

![Fund-family detail](mf_cumulative_post.png)

### Matched FULL comparison

| Series | CAGR | Volatility | Sharpe | Max drawdown | Calmar |
|---|---:|---:|---:|---:|---:|
| Brokerage 0.00% | 21.15% | 12.36% | 1.61 | 11.14% | 1.90 |
| Brokerage 0.05% | 19.68% | 12.42% | 1.51 | 11.72% | 1.68 |
| Brokerage 0.10% | 18.22% | 12.47% | 1.40 | 12.29% | 1.48 |
| NIFTY MIDCAP 150 TR | 16.62% | 17.86% | 0.95 | 43.06% | 0.39 |
| MF SMA20 (STT only) | 15.74% | 10.97% | 1.39 | 13.05% | 1.21 |
| MF SMA20 (+MO load) | 14.61% | 11.12% | 1.28 | 13.05% | 1.12 |

![Recorded and reconstructed comparison](comparison_cumulative_full.png)

The lines share observation dates but not their execution or cost contracts. The lower panel shows window-rebased drawdown including initial wealth.

![Matched performance metrics](comparison_metrics_full.png)

![Fund-family detail](mf_cumulative_full.png)

![Matched annual returns](comparison_annual_returns.png)

Sources: [Motilal scheme and exit load](https://www.motilaloswalmf.com/mutual-funds/motilal-oswal-nifty-midcap-150-index-fund); [HDFC predecessor name change](https://www.valueresearchonline.com/stories/35567/three-schemes-of-hdfc-mutual-fund-gets-renamed/); scheme identities checked against [AMFI NAV list](https://www.amfiindia.com/spages/NAVAll.txt).

<!-- CASH_COMPARISON_BEGIN -->
### Keeping defensive capital in cash instead of an overnight fund

This is an additional arm, not a replacement of the corrected overnight-fund baseline. It uses identical SMA20 signals, equity scheme succession and the same-close proxy. All cash earns zero interest. The pre-index-fund ETF NAV remains a hypothetical MF-style equity proxy.

A bearish Friday signal redeems equity at Friday NAV, with 0.001% STT on the equity sale. Net redemption proceeds become available on the next business session. There is no overnight subscription and no forced purchase into a frozen defensive destination. Once cash is available, a bullish Monday signal buys equity at Monday NAV; the new equity holding first earns Monday-to-Tuesday. It cannot be redeemed on its purchase date.

If the bearish state persists, settled cash remains cash until a bullish signal, at which point the purchase uses that signal date's NAV without another redemption or funding delay. Unsettled equity redemption proceeds cannot be spent before their assumed next-business-session availability. Source-fund migrations still require redemption and next-session availability. Missing exact transaction NAVs defer orders. The availability convention is a research assumption, not a verified history of redemption credits.

Using the final closing signal for that day's NAV remains an explicit order-cutoff/look-ahead limitation. Removing the overnight fund does not remove that information-timing limitation. The additional +MO load arm retains the earlier assumed 1% Motilal 150 exit load for redemptions within 15 calendar days; its historical applicability is not verified. No other purchase duties or investor taxes are modeled.

Full-period matched-date cash CAGR is 17.97%, Sharpe 1.52 and maximum drawdown 11.71%, versus 15.74%, 1.39 and 13.05% for the STT-only overnight baseline. The cash-minus-overnight CAGR difference is +2.24 percentage points.
POST cash CAGR is 21.01% versus overnight 18.47%; maximum drawdown is 11.71% versus 13.05%. Full and POST windows are descriptive comparisons of fixed rules, not strategy-selection samples.
The STT-only cash arm has 117 purchases and 117 redemptions. It ends 64.4% of native sessions invested in equities and 4.9% awaiting redemption proceeds. Zero cash yield is the price of immediately accessible defensive capital. The effect also includes avoiding frozen overnight purchases and their no-purchase-day-sale restriction, not just an interest-rate change.

#### Cash comparison: PRE

| Series | CAGR | Volatility | Sharpe | Max drawdown | Calmar |
|---|---:|---:|---:|---:|---:|
| Brokerage 0.05% | 14.15% | 13.29% | 1.06 | 11.72% | 1.21 |
| NIFTY MIDCAP 150 TR | 7.38% | 14.88% | 0.55 | 23.50% | 0.31 |
| MF SMA20 (STT only) | 7.86% | 9.29% | 0.86 | 10.53% | 0.75 |
| MF SMA20 (+MO load) | 6.66% | 9.48% | 0.73 | 12.31% | 0.54 |
| MF Cash (STT only) | 9.38% | 9.87% | 0.96 | 11.18% | 0.84 |
| MF Cash (+MO load) | 7.75% | 10.08% | 0.79 | 12.95% | 0.60 |

![Cash and overnight comparison](cash_comparison_cumulative_pre.png)

All lines share observation dates; the MF arms share the same-close proxy limitation. Cash sacrifices defensive accrual but can enter equity directly when settled funds and an exact transaction NAV are available.

![Cash comparison metrics](cash_comparison_metrics_pre.png)

#### Cash comparison: POST

| Series | CAGR | Volatility | Sharpe | Max drawdown | Calmar |
|---|---:|---:|---:|---:|---:|
| Brokerage 0.05% | 21.31% | 11.70% | 1.71 | 11.07% | 1.93 |
| NIFTY MIDCAP 150 TR | 25.78% | 17.13% | 1.43 | 21.12% | 1.22 |
| MF SMA20 (STT only) | 18.47% | 11.53% | 1.53 | 13.05% | 1.42 |
| MF SMA20 (+MO load) | 17.71% | 11.63% | 1.46 | 13.05% | 1.36 |
| MF Cash (STT only) | 21.01% | 11.83% | 1.67 | 11.71% | 1.79 |
| MF Cash (+MO load) | 19.85% | 11.96% | 1.57 | 11.71% | 1.69 |

![Cash and overnight comparison](cash_comparison_cumulative_post.png)

All lines share observation dates; the MF arms share the same-close proxy limitation. Cash sacrifices defensive accrual but can enter equity directly when settled funds and an exact transaction NAV are available.

![Cash comparison metrics](cash_comparison_metrics_post.png)

#### Cash comparison: FULL

| Series | CAGR | Volatility | Sharpe | Max drawdown | Calmar |
|---|---:|---:|---:|---:|---:|
| Brokerage 0.05% | 19.68% | 12.42% | 1.51 | 11.72% | 1.68 |
| NIFTY MIDCAP 150 TR | 16.62% | 17.86% | 0.95 | 43.06% | 0.39 |
| MF SMA20 (STT only) | 15.74% | 10.97% | 1.39 | 13.05% | 1.21 |
| MF SMA20 (+MO load) | 14.61% | 11.12% | 1.28 | 13.05% | 1.12 |
| MF Cash (STT only) | 17.97% | 11.34% | 1.52 | 11.71% | 1.54 |
| MF Cash (+MO load) | 16.45% | 11.52% | 1.38 | 12.95% | 1.27 |

![Cash and overnight comparison](cash_comparison_cumulative_full.png)

All lines share observation dates; the MF arms share the same-close proxy limitation. Cash sacrifices defensive accrual but can enter equity directly when settled funds and an exact transaction NAV are available.

![Cash comparison metrics](cash_comparison_metrics_full.png)

<!-- CASH_GAP_BEGIN -->
#### Why zero-interest cash MF returns still differ from the recorded ETF

Removing the overnight fund removes a funding obstacle; it does not make the MF reconstruction identical to the recorded ETF account. On the matched 2017-03-14 through 2026-10-23 dates, cash MF CAGR is 17.97% versus 19.68% for the recorded ETF at 0.05% brokerage: a gap of 1.70 percentage points.

| Diagnostic implementation | CAGR | Sharpe | Max drawdown |
|---|---:|---:|---:|
| Cash MF: original SMA20 | 17.97% | 1.52 | 11.71% |
| Cash MF: no STT | 17.99% | 1.52 | 11.70% |
| Cash MF: observed ETF switch calendar | 16.92% | 1.44 | 13.14% |
| Cash ETF closes: same SMA20 calendar | 22.68% | 1.67 | 11.77% |
| Cash ETF closes: observed ETF calendar | 20.66% | 1.57 | 20.58% |
| Recorded ETF: before modeled costs | 24.16% | 1.83 | 10.39% |
| Recorded ETF: STT, brokerage 0.05% | 19.68% | 1.51 | 11.72% |

These are explanatory counterfactuals, not executable alternatives or an additive causal decomposition. All use matched observation dates. The cash controls retain the same redemption-proceeds availability and no-purchase-day-redemption rules; the observed-calendar controls substitute the recorded ETF sleeve schedule after the fact.

Price paths matter. Keeping the cash reconstruction's signals and execution rules, but substituting ETF exchange closes for equity scheme NAVs, raises CAGR from the first row to the fourth row. The price proxy uses MOM100 for the early Midcap 100 source segment and MID150BEES for later Midcap 150 segments. It retains zero-interest cash, the small sale-only STT and the reconstruction's source handover dates; it is not the actual ETF account.

This should not be attributed simply to mutual-fund expenses. Nippon Midcap 150 NAV daily log returns have a 0.99998 correlation with MIDCAP 150 TR in 2024 on common observed dates. Yet the same-SMA tactical cash reconstruction returned 7.31% using scheme NAVs versus 22.57% using ETF market closes that year. The difference is sensitive to the market-price path at entry and exit, not just long-run fund tracking.
ETF premiums/discounts, market marks, source quality and execution assumptions need scrutiny before interpreting the market-close control as attainable performance. These diagnostics do not establish which pricing mechanism caused each discrepancy.

The trading calendars also differ. The reconstructed closing-signal target and observed ETF end-of-day sleeve disagree on 147 native sessions. Replaying the observed sleeve calendar with the MF NAVs produces 16.92% CAGR, lower than the current cash reconstruction's 17.97%. Switching dates alone therefore do not explain the ETF's higher recorded return; dates and execution prices interact.
The recorded ETF account includes intraday trade prices, market-price valuations and LIQUIDBEES holdings. The cash MF uses scheme NAVs, zero-interest cash and explicit fund migrations. Replaying an end-of-day sleeve choice does not recreate the recorded intraday fills. The early source chain also differs from the live account's actual ETF migration dates.

Costs partly offset the recorded ETF's higher pre-cost return: its CAGR is 24.16% before the modeled trading-cost deduction and 19.68% after its original STT plus 0.05% brokerage assumptions. Removing cash MF STT changes its CAGR only from 17.97% to 17.99%. The remaining net gap is not a direct estimate of mutual-fund inefficiency.

The same-close MF signal retains the disclosed order-cutoff/look-ahead limitation. The observed ETF schedule is an ex-post attribution input, not an independently available signal. Source-account valuation and cost-coverage caveats also remain.

<!-- CASH_GAP_END -->

<!-- CASH_COMPARISON_END -->

<!-- MF_COMPARISON_END -->

