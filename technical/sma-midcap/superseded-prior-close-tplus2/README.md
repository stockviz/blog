# Midcap SMA: recorded ETF portfolios and transaction costs

The recorded ETF portfolio analysis is not a backtest in the traditional sense. It is a representation of live portfolios using ETFs, based on recorded model-account valuations and trades. It is not an independently verified investor return or a reconstruction of historical signals.

## Portfolio history

The series uses Tactical Midcap 100 from its first recorded valuation through 2019-02-07 inclusive, then Tactical MIDCAP 150 from 2019-02-08 onward. These are the public names in Azure advisor_model_master.

The source descriptions specify a 20-trading-day SMA rule: invest in the relevant midcap ETF when the underlying index is above its SMA and otherwise hold cash. The first portfolio references M100; the successor references NIFTY MIDCAP 150. Recorded trades also include LIQUIDBEES, so the defensive leg is not necessarily zero-yield cash.

Each portfolio has its own NAV base. The script calculates its returns with common/theme.returns.common.r, then concatenates the daily returns at the cutoff. It never divides the successor NAV by the predecessor NAV. The successor inception row on 2019-02-07 is excluded; the predecessor return and its costs on that date are retained. The successor return on 2019-02-08 uses its own prior close. No extra synthetic liquidation or reinvestment charge is added at the splice. This is a stitched history, not evidence that one investor transferred between accounts at those exact prices.

## What the numbers say

Across 2017-03-14 through 2026-10-23, CAGR falls from 21.15% at zero brokerage to 18.22% at 0.10% brokerage, a 2.94 percentage-point annualized reduction. STT remains 0.10% in both cases.
At the highest brokerage assumption, Sharpe is 1.40 and maximum drawdown is 12.29%. The gross NIFTY MIDCAP 150 TR reference has CAGR 16.62%, Sharpe 0.95 and maximum drawdown 43.06% over the same observed dates.

These comparisons describe this recorded path. They do not establish a timing edge, future returns, or the superiority of one ETF universe. Brokerage is a sensitivity assumption, not a parameter selected for deployment.

## Costs and measurement

The public merge_portfolio_returns(brk, stt=0.001, ...) function accepts decimal rates: brokerage 0, 0.0005 and 0.001 means 0%, 0.05% and 0.10%. It rejects any STT other than 0.10%. Common.GetEquityThemeReturns receives brkg=brk and stt=stt. Its net return is MODEL_RET minus sum(abs(quantity * price)) * (stt + brk) / current portfolio value. It applies both rates to buys and sells and excludes LIQUIDBEES. STT here is the requested flat modeling assumption, not a claim about statutory ETF tax treatment.

The cost adjustment is an additive daily-return haircut, compounded afterward; it is not a cash-account rerun with resized positions. ETF expenses and tracking differences embedded in the recorded NAV remain embedded. Slippage, bid-ask spreads, market impact, GST, stamp duty, other fees and investor taxes are not separately modeled. Any charges already embedded in the source NAV cannot be independently identified here.

CAGR, volatility and Sharpe use 252 observed sessions per year; Sharpe uses a zero risk-free rate and PerformanceAnalytics arithmetic annualization (geometric=FALSE). Maximum drawdown is a positive loss magnitude and includes initial wealth of one. Calmar is CAGR divided by maximum drawdown. Calendar-time CAGR is exported separately in the CSV because the valuation history has missing sessions. Zero-return observations are retained.

PRE ends 2019-12-31. POST begins 2020-05-01. FULL includes every retained observation, including January-April 2020, which is omitted from the PRE/POST slices. These are descriptive reporting windows, not training and independent holdout samples. Window charts rebase wealth and drawdown but retain the underlying continuous daily cost-adjusted returns.

The NIFTY MIDCAP 150 TR reference is aligned to precisely the portfolio valuation dates. Its return spans any intervening missing sessions. It is a gross index, without ETF implementation costs, and is not an exact universe match for the earlier midcap-100 portfolio.

## Source limitations: results are provisional

The selected helper output has 8 trade-only dates with no recorded NAV; these rows contain no calculable return and are excluded explicitly, not filled with fictitious prices. See excluded_dates.csv. There are 51 index sessions missing from the selected valuation calendar; see missing_valuation_sessions.csv.
The independent trade audit finds 143530180190 of non-LIQUIDBEES traded notional on 8 selected trade dates without a matching NAV. Those trades have no finite helper cost-adjusted return, so the reported cost scenarios omit their charges. Their nominal modeled STT plus brokerage at the highest scenario would be 287060360 in source-account currency; the portfolio-value denominator is unavailable. Brokerage sensitivity therefore understates the complete trading drag.
The shared helper also uses an inclusive midnight endpoint for its trade query. Intraday trades on the terminal valuation date can be omitted; terminal-date trades are exported separately in terminal_date_trades.csv. The script preserves the requested helper semantics rather than silently repairing the source or changing its cost model. Missing valuations mean multi-session changes enter on the next recorded date; session-based annualization and volatility can differ from a complete daily account history.

Source accounts are model portfolios, not broker statements. This analysis does not verify external cash flows, execution fills, signal-publication timing, historical changes to the rule, or the tradability of the source account notional. The current metadata describes the rule but does not prove it was unchanged throughout history. These limitations prevent treating the result as an audited live track record.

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

Annual bars compound the saved daily returns. The first and last calendar years are partial; the CSV records the actual observation count for every year.

## Reproduce and inspect

Run Rscript /mnt/data/blog/technical/sma-midcap/tests.R for fixture checks, then Rscript /mnt/data/blog/technical/sma-midcap/analysis.R for a fresh read-only database run. Rscript analysis.R --cached rebuilds all artifacts from inputs.rds without querying the databases. Configuration comes from /mnt/hollandC/StockViz/R/config.r; credentials are never written to the report.

Artifacts: daily_returns.csv/RDS, metrics_pre/post/full.csv and HTML/PNG, cumulative_pre/post/full.png, annual_returns.csv/PNG, inputs.rds, portfolio_metadata.csv, excluded_dates.csv, missing_valuation_sessions.csv, trade_cost_audit.csv, terminal_date_trades.csv, and verification.csv. Internal provenance files retain database identifiers; this report and chart labels use names and cost assumptions instead. inputs.rds snapshots the actual helper outputs for all six source/cost combinations.

<!-- MF_COMPARISON_BEGIN -->
## Reconstructed mutual-fund-style SMA20 system

This added series is a historical research backtest, unlike the recorded live ETF model-account series above. It uses observed scheme NAVs with a new execution simulation. Before September 2019 it uses an ETF NAV as an explicitly hypothetical mutual-fund-style proxy; it is not a tradable all-mutual-fund history.

### Source chain and splice ownership

| Sleeve | Scheme | Active source interval |
|---|---|---|
| Equity | 114456 Motilal Oswal Nifty Midcap 100 ETF | 2017-03-14 through 2019-09-10 |
| Equity | 147622 Motilal Oswal Nifty Midcap 150 Index Fund - Direct Growth | 2019-09-11 through 2021-02-22 |
| Equity | 148726 Nippon India Nifty Midcap 150 Index Fund - Direct Growth | 2021-02-23 onward |
| Defensive | 119110 HDFC Overnight Direct Growth, formerly HDFC CM Call Plan | 2017-03-14 through 2018-12-18 |
| Defensive | 145810 Reliance/Nippon India Overnight Direct Growth | 2018-12-19 onward |

The dates above activate the preferred source, not an instantaneous holding replacement. If invested in an outgoing scheme, the engine redeems it at the first eligible exact-date NAV, waits for the configured settlement gap, then subscribes to the successor. If that sleeve is not held, the next purchase uses its then-active scheme. Every migration is in the trade ledger. It never divides NAVs belonging to different schemes. HDFC/CM Call supplies observed pre-Nippon defensive returns; no defensive ETF is used. The HDFC scheme was renamed/reclassified in 2018, so its earlier history is a predecessor proxy rather than proof that today's formal overnight mandate applied unchanged.

### Timing and accounting contract

The signal is NIFTY MIDCAP 150 TR close strictly above its trailing 20 observed index-session SMA; equality selects the defensive fund. At close t this decision becomes eligible for an order at the next eligible business-day close/NAV. Signals use only prior closes, including during missing ETF-account valuations. An initial unit of cash subscribes at the first eligible NAV on 2017-03-14; the first simulated return is zero because there is no invented opening holding.

For every sleeve change or mandatory scheme migration, redeem at T NAV; proceeds are non-interest-bearing pending cash, and the destination purchase is eligible at T+2 business sessions (one intervening business session). The destination sleeve is frozen when selling: an intervening signal reversal does not cancel a pending switch. A purchase cannot be sold that day; the earliest reversal is the following eligible day. The engine applies these constraints symmetrically to equity and overnight sales. This deliberately conservative common T+2 assumption is not a claim that every historical fund actually settled at that speed.

Business sessions are weekday NIFTY MIDCAP 150 index sessions; special weekend exchange sessions may affect the SMA and marks but do not permit MF orders. Exact-date NAVs are mandatory for every buy and sell; missing transaction NAVs defer execution. Economic holdings are marked with the most recent observed NAV, never a future NAV. Daily marks may therefore be stale across fund holidays, but stale marks cannot be execution prices. NAV publication delays are represented by the lagged decision and settlement lock; the historical table has no publication timestamps, so actual historical cutoff/funding eligibility is not verified.

Equity redemptions pay STT of 0.001% (decimal 0.00001). There is no STT on buys or on either defensive scheme. The ETF-NAV proxy receives the same hypothetical equity-sale STT and MF timing, not actual ETF brokerage/spread/tax treatment. The new arm has no brokerage; do not interpret differences from the ETF cost scenarios as a controlled instrument-only experiment. Fund expenses and tracking error embedded in NAV are retained.

The requested STT-only case omits exit loads. A separate +MO load sensitivity assumes 1% on Motilal 150 redemptions held 15 calendar days or less, including migration redemptions. This applies the observed published schedule throughout its 2019-2021 segment as an explicit assumption, not a verified historical load series. No other exit loads, purchase stamp duty, GST, investor capital-gains tax, fractional-unit rounding, minimum subscriptions, spreads or market impact are modeled. The load sensitivity is more conservative but neither case is an audited executable investor return.

### Measured findings

On the exact ETF-account observation dates, the reconstructed STT-only arm has full-period CAGR 9.10%, Sharpe 0.83 and maximum drawdown 19.58%. With the assumed Motilal exit load, these become 8.04%, 0.74 and 19.58%.
The recorded ETF arm at 0.05% brokerage has full-period CAGR 19.68%, Sharpe 1.51 and maximum drawdown 11.72%. The reconstruction is -10.57 percentage points different in CAGR; different source histories, defensive returns, execution and costs all contribute.
For POST, the STT-only reconstruction has CAGR 9.66%, Sharpe 0.84 and maximum drawdown 19.58%. These windows describe a fixed rule, not a train-selected strategy or independent holdout.
The STT-only trade ledger contains 189 purchases and 188 redemptions. Pending-proceeds days are 15.9% of native index sessions. At the final date the recorded simulation state is HOLD.

The reconstruction runs on every observed index session from the original 2017-03-14 start. For combined figures, its intervening returns are compounded into the same dates as the recorded ETF accounts; the 51 missing portfolio valuations are not fabricated or filled with zero. Native complete-calendar returns and metrics are exported separately. Matched-date metrics can differ from native session metrics because missing account dates compress observations. Existing ETF-only charts and tables are unchanged.

<!-- EXECUTION_NOTES_BEGIN -->
### What the execution assumptions mean

The following controls use the same matched observation dates, 2017-03-14 through 2026-10-23. They diagnose the recorded ETF versus reconstructed MF gap; they are not ten competing strategies selected for deployment. CAGR uses 252 observed sessions per year, as in the main comparison.

| Execution assumption | CAGR | Sharpe | Max drawdown |
|---|---:|---:|---:|
| MF: T+2, original | 9.10% | 0.83 | 19.58% |
| MF: T+2, no STT | 9.11% | 0.83 | 19.58% |
| MF: T+1 replacement | 12.08% | 1.04 | 19.87% |
| MF: no settlement gap, next-close orders | 13.36% | 1.10 | 18.30% |
| MF: idealized same-close signal fill | 20.32% | 1.69 | 10.90% |
| MF NAVs: observed ETF switch dates, no gap | 19.05% | 1.60 | 13.33% |
| ETF closes + overnight: observed switch dates | 22.97% | 1.72 | 21.29% |
| Recorded ETF: before helper costs | 24.16% | 1.83 | 10.39% |
| Recorded ETF: STT 0.10%, brokerage 0% | 21.15% | 1.61 | 11.14% |
| Recorded ETF: STT 0.10%, brokerage 0.05% | 19.68% | 1.51 | 11.72% |

#### Two different clocks: signal date and redemption date

A completed index close supplies the SMA20 signal. The next eligible business day supplies the transaction NAV. In the settlement labels below, T is the redemption transaction date, not the earlier signal date. Business sessions mean weekday index sessions; holidays and missing exact-date fund NAVs can push execution later.

Example, assuming an ordinary week with all required NAVs: Friday closes below SMA20 while the portfolio owns the equity fund. The earliest modeled redemption is Monday NAV. The portfolio still earns the old equity holding's Friday-to-Monday return. What happens after that Monday redemption distinguishes the execution assumptions.

#### 1. MF: T+2, original

Use Friday's completed signal to redeem at Monday NAV. Keep the net proceeds as non-interest-bearing receivables on Monday and Tuesday. Subscribe to the destination fund at Wednesday NAV, two business sessions after Monday. The new fund's first close-to-close return is Wednesday to Thursday. This is a wait for funding, not an extra charge subtracted every day.

The destination sleeve is frozen at redemption: a sale triggered by a move to overnight still buys overnight on Wednesday even if the signal turned bullish on Monday or Tuesday. The active scheme within that sleeve is chosen from the source chain available on the purchase date. The Wednesday purchase cannot be redeemed on Wednesday; the earliest eligible reversal is Thursday. These rules apply to equity-to-overnight, overnight-to-equity and held-scheme migrations. A common T+2 delay and a frozen destination are declared modeling assumptions, not universal requirements for all historical mutual funds.

Equity sales pay 0.001% STT; overnight sales and all purchases pay none. This case has no modeled exit load or brokerage. Before the Motilal index fund exists, its ETF predecessor is priced at NAV but receives these same hypothetical MF constraints.

#### 2. MF: T+2, no STT

Run exactly the same signal, sale, waiting, frozen destination and purchase rules as case 1, but set equity-sale STT to zero. This is a tax-only control, not a faster execution model. The practically unchanged CAGR shows that STT does not explain the large return gap.

#### 3. MF: T+1 replacement

Redeem at Monday NAV and subscribe at Tuesday NAV instead of Wednesday NAV. Proceeds earn nothing between those two NAVs. The first destination-fund return is Tuesday to Wednesday. Keep the same prior-close signal, frozen destination, sale-only STT and prohibition on selling a fund on its purchase date. This assumes funds are available early enough for a next-business-day purchase; actual historical availability has not been verified.

#### 4. MF: no settlement gap, next-close orders

Friday's completed signal still executes at Monday NAV. Redeem the old fund and subscribe to the new fund at that same Monday NAV, using the proceeds immediately. The old fund earns Friday-to-Monday; the new fund earns Monday-to-Tuesday. There is no period in uninvested receivables and no multi-day destination commitment.

This control relaxes the funding constraint, not the signal lag. It requires same-day funding or a prefunded bridge and is not the funded-only baseline. The outgoing fund is one already held, not the fund just bought that day; the control does not execute a same-day round trip in the newly purchased fund. It retains exact-date NAV requirements, weekday execution and 0.001% equity-sale STT.

#### 5. MF: idealized same-close signal fill

Use Friday's final index close to calculate Friday's SMA20 decision, then pretend the switch can also execute at Friday NAV with immediate funding. The new holding therefore earns Friday-to-Monday rather than waiting for Monday execution.

This uses a completed close that would not be available before the fund's same-day order/funding cutoff. It is a look-ahead execution assumption for ordinary closing-NAV trading. It is included only to measure sensitivity to the execution clock; its attractive return is not evidence of an executable MF strategy.

#### 6. MF NAVs: observed ETF switch dates, no gap

Read the historical ETF model trades after the fact. An equity purchase selects the equity sleeve; a LIQUIDBEES purchase selects the defensive sleeve. Carry that observed choice forward until its next change. On those dates, switch the reconstruction at that day's scheme NAV without waiting for proceeds.

This substitutes the recorded ETF switching calendar for the reconstructed SMA20 calendar, while keeping the NAV-based equity source chain, HDFC/Nippon overnight funds and the small equity-sale STT. It does not actually hold LIQUIDBEES. Preferred-source migrations can also trigger a switch when the observed sleeve stays the same. It is an ex-post schedule replay, not a rule that could have known future ETF trades or a reproduction of their intraday fills.

#### 7. ETF closes + overnight: observed switch dates

Keep case 6's recorded sleeve schedule and instantaneous switches, but replace equity NAV observations with exchange closes: MOM100 for the early Midcap 100 segment and MID150BEES for the later Midcap 150 segments. Keep the non-ETF overnight defensive chain and 0.001% equity-sale STT.

This explores market-price versus NAV/source effects. It is not the actual ETF account: its source handovers follow the reconstruction's dates, it still uses overnight funds instead of LIQUIDBEES, and it uses closing prices rather than the recorded intraday execution prices. It should not be read as a clean measurement of mutual-fund tracking error.

#### 8. Recorded ETF: before helper costs

Use daily returns from the actual recorded model-account valuations, splicing Tactical Midcap 100 and Tactical MIDCAP 150 at the original cutoff. Do not apply the common helper's additional STT/brokerage haircut. These returns retain whatever prices, trades, cash treatment and charges are already embedded in the recorded accounts; "before helper costs" is not a guarantee that the source is entirely fee-free. This case is not produced by the MF execution engine.

#### 9. Recorded ETF: STT 0.10%, brokerage 0%

Use case 8's recorded account path and apply the shared helper's requested 0.10% STT assumption to absolute non-LIQUIDBEES traded notional, on both buys and sells, with no brokerage. This is the original ETF sensitivity contract, not the MF sale-only 0.001% contract and not a claim about statutory ETF tax rates. The previously disclosed missing-valuation cost omissions remain.

#### 10. Recorded ETF: STT 0.10%, brokerage 0.05%

Use the same recorded account path as cases 8 and 9, but charge the helper's 0.10% STT plus 0.05% brokerage on eligible absolute traded notional. These are additive per-transaction notional rates, not annual expense ratios. LIQUIDBEES is excluded by the helper. The result is the recorded ETF comparator used in the return-gap explanation.

#### Why the assumptions matter here

The baseline has 380 pending-proceeds sessions (15.9% of the native calendar). Of its 189 purchases, 44 complete into a sleeve opposite the latest available signal because the destination was frozen when selling. It ends 55.9% of sessions in equities, versus 62.3% under the observed ETF schedule.
Removing the settlement/frozen-switch workflow raises CAGR from 9.10% to 13.36%. Replaying the observed ETF switch dates at scheme NAVs gives 19.05%. Removing only STT changes CAGR by 0.011 percentage points. The large gap is therefore not explained by STT alone.
The controls are not an additive causal decomposition. Funding delay, frozen destinations, execution clock, source funds and market prices interact. A higher CAGR in a relaxed control does not establish that the assumed funding or information was historically available. The previously reported 250-session mismatch compares the observed ETF end-of-day sleeve against the prior-close SMA target; it does not prove the live ETF rule used future information.

Reproduce the diagnostics with `Rscript /mnt/data/blog/technical/sma-midcap/gap_diagnosis.R` after the base and MF runs. The script reads saved source snapshots and writes `gap_diagnostic_metrics.csv`, `gap_diagnostic_annual.csv` and `gap_diagnostic_exposure.csv`. Regenerate it after changing signals, settlement rules or source snapshots; it does not download fresh inputs. The two main report writers retain this explanation on reruns.

<!-- EXECUTION_NOTES_END -->

### Matched PRE comparison

| Series | CAGR | Volatility | Sharpe | Max drawdown | Calmar |
|---|---:|---:|---:|---:|---:|
| Brokerage 0.00% | 15.91% | 13.24% | 1.18 | 11.14% | 1.43 |
| Brokerage 0.05% | 14.15% | 13.29% | 1.06 | 11.72% | 1.21 |
| Brokerage 0.10% | 12.41% | 13.34% | 0.94 | 12.29% | 1.01 |
| NIFTY MIDCAP 150 TR | 7.38% | 14.88% | 0.55 | 23.50% | 0.31 |
| MF SMA20 (STT only) | 6.43% | 9.98% | 0.67 | 10.96% | 0.59 |
| MF SMA20 (+MO load) | 5.24% | 9.83% | 0.57 | 10.96% | 0.48 |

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
| MF SMA20 (STT only) | 9.66% | 11.82% | 0.84 | 19.58% | 0.49 |
| MF SMA20 (+MO load) | 8.95% | 11.87% | 0.78 | 19.58% | 0.46 |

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
| MF SMA20 (STT only) | 9.10% | 11.31% | 0.83 | 19.58% | 0.46 |
| MF SMA20 (+MO load) | 8.04% | 11.33% | 0.74 | 19.58% | 0.41 |

![Recorded and reconstructed comparison](comparison_cumulative_full.png)

The lines share observation dates but not their execution or cost contracts. The lower panel shows window-rebased drawdown including initial wealth.

![Matched performance metrics](comparison_metrics_full.png)

![Fund-family detail](mf_cumulative_full.png)

![Matched annual returns](comparison_annual_returns.png)

### Reproduce and verify

Run Rscript /mnt/data/blog/technical/sma-midcap/mf_tests.R, then Rscript /mnt/data/blog/technical/sma-midcap/mf_analysis.R for fresh source data. Add --cached to replay mf_inputs.rds. Run Rscript /mnt/data/blog/technical/sma-midcap/mf_verify.R for source, accounting and artifact checks.

The source tables remain read-only. mf_signals_sources.csv records signal dates, SMA and preferred scheme identity. mf_ledger_stt_only.csv and mf_ledger_mo_load.csv retain holdings, units, exact mark dates, cash, receivables, fees and wealth. mf_trades_*.csv records every execution. mf_checkpoint.rds and mf_inputs.rds preserve the run and raw observations. comparison_daily_returns.*, comparison_metrics_*.csv/HTML/PNG and comparison_cumulative_*.png extend the original comparisons; mf_native_daily_returns.csv and mf_native_metrics_*.csv retain the complete source calendar.

Sources: [Motilal scheme and exit load](https://www.motilaloswalmf.com/mutual-funds/motilal-oswal-nifty-midcap-150-index-fund); [HDFC predecessor name change](https://www.valueresearchonline.com/stories/35567/three-schemes-of-hdfc-mutual-fund-gets-renamed/); scheme identities checked against [AMFI NAV list](https://www.amfiindia.com/spages/NAVAll.txt).

<!-- MF_COMPARISON_END -->

