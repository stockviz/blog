#!/usr/bin/env Rscript
source('/mnt/data/blog/technical/sma-midcap/cash_gap_diagnosis.R')
stopifnot(is.function(get0('cash_gap_report')))
# Exercise generated prose and nested preservation on a scratch copy of the report.
root<-tempfile('cash-gap-notes-');dir.create(root)
stopifnot(file.copy(file.path(OUT,'README.md'),file.path(root,'README.md')))
saved<-OUT;OUT<-root
m<-read.csv(file.path(saved,'cash_gap_diagnostic_metrics.csv'))
a<-read.csv(file.path(saved,'cash_gap_diagnostic_annual.csv'))
cp<-readRDS(file.path(saved,'cash_checkpoint.rds'))
ex<-read.csv(file.path(saved,'gap_diagnostic_exposure.csv'))
cash_gap_report(m,a,sum(cp$sources$EffectiveSignal!=ex$Observed_ETF_EOD),.9999823)
before<-tools::md5sum(file.path(root,'README.md'))
cash_gap_report(m,a,sum(cp$sources$EffectiveSignal!=ex$Observed_ETF_EOD),.9999823)
stopifnot(identical(unname(before),unname(tools::md5sum(file.path(root,'README.md')))))
cash_update_report(c('### Cash fixture',''))
text<-readLines(file.path(root,'README.md'));OUT<-saved
stopifnot(sum(text=='<!-- CASH_GAP_BEGIN -->')==1L,sum(text=='<!-- CASH_GAP_END -->')==1L,
  any(grepl('1.70 percentage points',text,fixed=TRUE)),any(grepl('22.68%',text,fixed=TRUE)),
  any(grepl('0.99998',text,fixed=TRUE)),any(grepl('look-ahead',text,fixed=TRUE)))
cat('PASS: CSV-bound cash gap findings, cutoff disclosure, idempotent update and cash-writer preservation.\n')
