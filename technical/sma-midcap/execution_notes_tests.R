#!/usr/bin/env Rscript
source('/mnt/data/blog/technical/sma-midcap/mf_analysis.R')
# Exercise documentation updates on a copied report, never on a production source table.
root<-tempfile('execution-notes-');dir.create(root)
files<-c('README.md','gap_diagnostic_metrics.csv','mf_checkpoint.rds','gap_diagnostic_exposure.csv')
stopifnot(all(file.copy(file.path(OUT,files),file.path(root,files))))
notes<-execution_notes(root)
stopifnot(length(notes)>0,
  sum(grepl('^#### [0-9]+[.]',notes))==12L,
  any(grepl('T is the redemption transaction date',notes,fixed=TRUE)),
  any(grepl('look-ahead execution assumption',notes,fixed=TRUE)),
  any(grepl('9.10%',notes,fixed=TRUE)),any(grepl('19.68%',notes,fixed=TRUE)))
update_execution_notes(root)
before<-tools::md5sum(file.path(root,'README.md'))
update_execution_notes(root)
stopifnot(identical(unname(before),unname(tools::md5sum(file.path(root,'README.md')))))
text<-readLines(file.path(root,'README.md'))
stopifnot(sum(text=='<!-- EXECUTION_NOTES_BEGIN -->')==1L,
  sum(text=='<!-- EXECUTION_NOTES_END -->')==1L,
  sum(text=='<!-- MF_COMPARISON_BEGIN -->')==1L,
  sum(text=='<!-- MF_COMPARISON_END -->')==1L)
# Every tabulated result must come from the final matched FULL metrics, not copied prose.
m<-read.csv(file.path(root,'gap_diagnostic_metrics.csv'));m<-m[m$Window=='full',]
for(i in seq_len(nrow(m))) {
  expected<-sprintf('| %s | %.2f%% | %.2f | %.2f%% |',m$Series[i],100*m$CAGR[i],m$Sharpe[i],100*m$MaxDD[i])
  stopifnot(reader_report_lines(expected)%in%text)
}
for(f in c('execution_notes.R','mf_analysis.R','gap_diagnosis.R'))parse(file.path(OUT,f))
cat('PASS: all twelve assumptions, CSV-bound table, timing/look-ahead disclosures, unique nested markers, repeat-update idempotence, producer parsing.\n')
