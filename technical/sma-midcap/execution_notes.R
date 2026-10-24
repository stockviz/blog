# Generated documentation for the corrected proxy and superseded timing controls.
execution_notes <- function(root) {
  # Explain every current diagnostic and bind reported values to the final CSV.
  path<-file.path(root,'gap_diagnostic_metrics.csv')
  if(!file.exists(path))return(character())
  m<-read.csv(path,stringsAsFactors=FALSE);f<-m[m$Window=='full',]
  current<-'MF: same-close proxy, T+1 replacement'
  if(!current%in%f$Series)return(c('<!-- EXECUTION_NOTES_BEGIN -->',
    '### What the execution assumptions mean','',
    'The corrected baseline redeems at the same closing-signal date NAV, then buys at next-business-day NAV. Rerun gap_diagnosis.R to refresh the superseded prior-close/T+2 diagnosis. Same-close execution has an explicit cutoff/look-ahead limitation.','',
    '<!-- EXECUTION_NOTES_END -->',''))
  stopifnot(nrow(f)==12L,!anyDuplicated(f$Series))
  rows<-vapply(seq_len(nrow(f)),function(i)sprintf('| %s | %.2f%% | %.2f | %.2f%% |',
    f$Series[i],100*f$CAGR[i],f$Sharpe[i],100*f$MaxDD[i]),character(1))
  definitions<-c(
    'Current baseline: Friday final close below SMA20 triggers equity redemption at Friday NAV. The equity holding earns through Friday, not the Friday-to-Monday equity return. Net proceeds remain non-interest-bearing receivables until the overnight purchase at Monday NAV; overnight returns begin Monday-to-Tuesday. T is the redemption transaction date: Friday is T and Monday is T+1 business session. The final close is used as a same-day proxy even though it is unavailable before the actual MF cutoff: this is an explicit cutoff/look-ahead execution assumption, not verified executable performance.',
    'Current baseline without STT: keep the same Friday redemption, Monday purchase, frozen destination and no-purchase-day sale, but set equity-sale STT to zero. Only the tax changes.',
    'Superseded original timing: Friday final close triggers redemption at Monday NAV, retaining equity exposure through Monday. Proceeds then wait until Wednesday NAV for the purchase. This prior-close/T+2 case is the old 9.10% result, not the corrected baseline. Its extra delays did not match the requested convention.',
    'Superseded original timing without STT: keep the old Monday redemption and Wednesday purchase, removing only STT. This is a historical tax control of the old timing contract.',
    'Legacy T+1 replacement: Friday final close triggers Monday redemption and Tuesday purchase. This shortens the old funding delay but still has the old signal-to-redemption lag. Despite the T+1 wording, it is not the corrected Friday-redemption/Monday-purchase baseline.',
    'No settlement gap, next-close orders: Friday final close triggers a Monday-NAV sale and Monday-NAV replacement purchase. The old holding earns Friday-to-Monday; the new one earns Monday-to-Tuesday. This needs immediate funding or a prefunded bridge. It removes the funding gap but not the old signal lag. The switch sells an existing holding, not the fund just purchased that day.',
    'Idealized same-close immediate switch: calculate the signal from Friday final close, redeem at Friday NAV and buy the replacement at Friday NAV. The replacement earns Friday-to-Monday. This shares the corrected baseline\'s cutoff/look-ahead limitation and additionally removes its one-business-session purchase delay. It is not the corrected baseline.',
    'Observed ETF schedule at scheme NAVs: read the recorded ETF trades after the fact, carry their equity/defensive sleeve choice forward, and switch the reconstructed funds at the same date\'s NAV without a funding gap. LIQUIDBEES purchases identify defensive choices but the replay holds HDFC/Nippon overnight funds, not LIQUIDBEES. Preferred-source migrations may also trigger switches. This is ex-post attribution, not a causal reconstruction of the live rule or its intraday fills.',
    'ETF closing-price replay: retain the observed switching calendar but substitute MOM100 market closes for the early equity segment and MID150BEES closes for the later segments. Retain the non-ETF overnight chain and small equity-sale STT. Source handovers follow the reconstruction, not necessarily the recorded account. This probes price/source effects; it is not the actual ETF account or a clean tracking-error estimate.',
    'Recorded ETF before helper costs: use the recorded account valuation returns and original portfolio splice without the common helper\'s additional cost haircut. Source-account prices, cash treatment and any embedded charges remain. This is not an MF-engine simulation and is not guaranteed completely fee-free.',
    'Recorded ETF with zero brokerage: apply the helper\'s original 0.10% STT assumption to eligible absolute traded notional on buys and sells, excluding LIQUIDBEES. This differs from the MF\'s 0.001% equity-sale-only contract and is not a claim about statutory ETF taxes. Previously disclosed missing-valuation cost omissions remain.',
    'Recorded ETF with 0.05% brokerage: use the same recorded path and helper rules, charging 0.10% STT plus 0.05% brokerage on eligible transaction notional, excluding LIQUIDBEES. These are transaction rates, not annual expenses. This is the recorded comparator used in the gap discussion.')
  stopifnot(length(definitions)==nrow(f),f$Series[1]==current)
  cp<-readRDS(file.path(root,'mf_checkpoint.rds'));l<-cp$paths[[1]]$ledger;e<-cp$paths[[1]]$events
  buys<-e[e$Side=='BUY',];j<-match(buys$Date,l$Date)
  wrong<-sum((buys$Code%in%c(114456L,147622L,148726L))!=l$Signal[j])
  c('<!-- EXECUTION_NOTES_BEGIN -->','### What the execution assumptions mean','',
    'Correction: the current baseline follows Friday signal -> Friday equity redemption NAV -> Monday overnight purchase NAV, assuming no holiday or missing exact-date NAV. The former Friday signal -> Monday redemption -> Wednesday purchase was not the requested system. Its 9.10% CAGR and associated gap explanation are superseded as baseline findings. Original artifacts are archived under superseded-prior-close-tplus2/.','',
    'Friday\'s completed closing signal is a user-approved same-day proxy. It is not available before the same-day MF cutoff, so the resulting same-close controls have an explicit cutoff/look-ahead limitation. No future-dated NAV is used, but this does not make the closing signal available before the order deadline.','',
    sprintf('All rows use matched dates %s through %s and 252-session annualization.',f$Start[1],f$End[1]),'',
    '| Execution assumption | CAGR | Sharpe | Max drawdown |','|---|---:|---:|---:|',rows,'',
    unlist(lapply(seq_len(nrow(f)),function(i)c(sprintf('#### %d. %s',i,f$Series[i]),'',definitions[i],''))),
    '#### Rules retained in the corrected baseline','',
    'The destination sleeve remains frozen when selling; a Monday signal reversal does not cancel the committed Monday purchase. That purchase cannot be redeemed on Monday; the earliest sale is Tuesday. The next-business-session purchase delay applies symmetrically to equity and overnight redemptions and held-scheme migrations. Equity sales alone pay 0.001% STT; overnight sales and all purchases pay none. The primary case excludes exit loads; the separately shown +MO load sensitivity is unchanged.','',
    'Business sessions are weekday index sessions; holidays or missing exact-date transaction NAVs can defer execution. All held schemes are marked with observed same-date or prior NAVs, never future NAVs. The pre-index-fund equity ETF is a NAV proxy under the same hypothetical MF timing; no defensive ETF is used. Actual historical funding and order cutoff eligibility are not verified.','',
    sprintf('The corrected baseline has %d pending-proceeds sessions (%.1f%% of native observations), %d purchases, and %d purchases opposite its latest closing signal because destinations remain frozen. These replace the old counts of 380 pending sessions and 44 opposite-signal purchases.',sum(l$Pending),100*mean(l$Pending),nrow(buys),wrong),'',
    'The controls are not an additive causal decomposition. Funding, frozen destinations, signal time, execution time and source prices interact. Same-close results are idealized; observed trade schedules are known only ex post. Higher returns do not establish historical executability.','',
    'Regenerate with `Rscript /mnt/data/blog/technical/sma-midcap/gap_diagnosis.R` after the base and MF runs. It reads saved source snapshots and writes gap_diagnostic_metrics.csv, gap_diagnostic_annual.csv and gap_diagnostic_exposure.csv. Both main report writers preserve this owned explanation.','',
    '<!-- EXECUTION_NOTES_END -->','')
}
update_execution_notes <- function(root) {
  # Replace one diagnostic-owned block inside the MF report without duplicates.
  path<-file.path(root,'README.md');text<-readLines(path)
  a<-which(text=='<!-- EXECUTION_NOTES_BEGIN -->');b<-which(text=='<!-- EXECUTION_NOTES_END -->')
  stopifnot(length(a)==length(b),length(a)<=1L)
  if(length(a)) {stopifnot(b>a);text<-text[-seq(a,b)]}
  at<-which(text=='### Matched PRE comparison');stopifnot(length(at)==1L)
  section<-execution_notes(root);stopifnot(length(section)>0L)
  while(at>1L && text[at-1L]=='') {text<-text[-(at-1L)];at<-at-1L}
  write_reader_report(c(text[seq_len(at-1L)],'',section,text[seq(at,length(text))]),path)
}
