# Presentation-only cleanup for the public research report; calculations are untouched.
reader_report_lines<-function(lines) {
  # Remove operational plumbing while retaining methodology, measured results and caveats.
  drop<-grepl('^(## Reproduce and inspect|### Reproduce and verify)$',lines) |
    grepl('^(Run Rscript|Run `Rscript|Regenerate with|Reproduce with|Reproduce the diagnostics|Artifacts:|The source tables remain read-only|The independent trade audit finds|The shared helper also uses|The cost calculation may omit intraday trades)',lines)
  lines<-lines[!drop]
  for(i in seq_along(lines)) {
    line<-lines[i]
    if(grepl('The public merge_portfolio_returns',line,fixed=TRUE)) {
      line<-'The ETF scenarios apply brokerage of 0%, 0.05% and 0.10%, with STT fixed at 0.10%. Daily net return is the recorded gross return minus eligible absolute traded notional multiplied by the combined cost rate, divided by current portfolio value. Both buys and sells are charged; LIQUIDBEES trades are excluded. STT is a flat modeling assumption, not a statement of statutory ETF tax treatment.'
    }
    if(grepl('^(The selected helper output has|The recorded history contains)',line)) {
      sessions<-sub('.*There are ([0-9]+) index sessions.*','\\1',line)
      stopifnot(grepl('^[0-9]+$',sessions))
      line<-paste0('The portfolio history has gaps, including ',sessions,
        ' trading sessions without valuations. Some trading costs are excluded, so reported returns may be overstated and risk measures are approximate.')
    }
    if(grepl('The shared helper also uses',line,fixed=TRUE)) {
      line<-'The cost calculation may omit intraday trades on the final valuation date. Missing valuations also mean that multi-session changes appear on the next recorded date; session-based annualization and volatility can therefore differ from a complete daily account history.'
    }
    replacements<-c(
      ' These are the public names in Azure advisor_model_master.'='',
      'The script calculates its returns with common/theme.returns.common.r, then concatenates the daily returns at the cutoff.'='Daily returns are calculated independently for each portfolio and joined at the cutoff.',
      'PerformanceAnalytics arithmetic annualization (geometric=FALSE)'='arithmetic annualization',
      'Calendar-time CAGR is exported separately in the CSV because the valuation history has missing sessions.'='Calendar-time CAGR is also calculated because the valuation history has missing sessions.',
      'Annual bars compound the saved daily returns. The first and last calendar years are partial; the CSV records the actual observation count for every year.'='Annual bars compound daily returns. The first and last calendar years are partial.',
      'Current metadata describes the rule'='The available strategy description states the rule',
      'The current metadata describes the rule'='The available strategy description states the rule',
      'The source descriptions specify'='The strategy descriptions specify',
      'Source chain and splice ownership'='Fund history and transition dates',
      'Per the corrected user-approved convention'='Under the assumed execution convention',
      'user-approved same-close proxy'='same-close proxy',
      'user-approved same-day proxy'='same-day proxy',
      ' Original artifacts are archived under superseded-prior-close-tplus2/.'='',
      'The historical table has no NAV publication or order timestamps.'='Historical publication and order timestamps are unavailable.',
      'before helper costs'='before modeled costs',
      'before the helper haircut'='before the modeled trading-cost deduction',
      'before the helper\'s additional cost haircut'='before the additional modeled trading-cost deduction',
      'common helper\'s additional cost haircut'='additional modeled trading-cost deduction',
      'common helper\'s additional cost'='additional modeled trading cost',
      'shared helper\'s'='ETF cost model\'s',
      'helper\'s'='cost model\'s',
      'finite helper cost-adjusted return'='calculable cost-adjusted return',
      'helper rules'='cost assumptions',
      'helper haircut'='modeled trading-cost deduction',
      'pre-helper-cost'='pre-cost',
      'helper'='cost model',
      'a 1.70 percentage points gap'='a gap of 1.70 percentage points')
    for(k in seq_along(replacements))line<-gsub(names(replacements)[k],replacements[[k]],line,fixed=TRUE)
    lines[i]<-line
  }
  # Avoid empty operational headings and preserve invisible regeneration markers.
  lines<-lines[!grepl('^#{2,4} (Reproduce|Reproduction)',lines)]
  keep<-rep(TRUE,length(lines))
  if(length(lines)>1L)for(i in 2:length(lines))if(lines[i]==''&&lines[i-1L]=='')keep[i]<-FALSE
  lines[keep]
}
write_reader_report<-function(lines,path) {
  # Apply the reader-facing policy on every README regeneration path.
  writeLines(reader_report_lines(lines),path)
}
