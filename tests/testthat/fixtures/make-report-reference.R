# Builds tests/testthat/fixtures/report-reference.rds: what a reader gets from
# each report_screening() call specified in helper-reference.R, as a named list
# with one entry per call (the paragraph, the notes, the reference keys, the
# table of counts where one was asked for, and for a few entries the printed
# report and the row of numbers). See test-report-reference.R for what the
# fixture is for and when an entry may change.
#
# Run from the repository root with the package loaded by devtools, sourcing
# this file. Two runs on the same code write the same entries, and a run after
# a change of wording moves only the entries that hold the changed sentence.

source(file.path("tests", "testthat", "helper-reference.R"))

calls <- .report_calls()
entries <- lapply(
  stats::setNames(names(calls), names(calls)),
  function(name) .report_parts(name, calls[[name]])
)

saveRDS(
  entries,
  file.path("tests", "testthat", "fixtures", "report-reference.rds"),
  compress = "xz"
)
