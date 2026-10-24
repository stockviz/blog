#!/usr/bin/env Rscript
# Reader-facing reports must not expose storage, code or operational details.
p<-'/mnt/data/blog/technical/sma-midcap/README.md'
x<-readLines(p)
forbidden<-c('Azure','advisor_model_master','Common.GetEquityThemeReturns',
  'merge_portfolio_returns','MODEL_RET','/mnt/','Rscript','configuration','helper','provenance',
  'report writers','owned explanation','snapshot','.csv','.rds')
stopifnot(!any(vapply(forbidden,function(s)any(grepl(tolower(s),tolower(x),fixed=TRUE)),logical(1))))
stopifnot(any(grepl('order-cutoff/look-ahead',x,fixed=TRUE)),
  any(grepl('Tactical Midcap 100',x,fixed=TRUE)),
  any(grepl('17.97%',x,fixed=TRUE)))
cat('PASS: reader-facing prose excludes internal details and retains strategy identities, results and caveats.\n')
