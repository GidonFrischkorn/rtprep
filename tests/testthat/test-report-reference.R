# Whole paragraphs of report_screening(), frozen in
# fixtures/report-reference.rds. The matrix of calls on rt_example covers the
# report of a screen (a single rule, counts of one, trials that were never
# screened, the keep policy, combined rules, a residual stage, rules from
# outside the roster, the four columns in a data frame, participants beside
# a trial screen), of a participants table, and of a plan. The other report
# tests match fragments, so a changed word outside a fragment, a reordered
# clause or a changed joining word passes them; here it fails the entries
# that hold the sentence. An entry changes only with a declared change of
# what it must say, and the fixture is then rebuilt
# by fixtures/make-report-reference.R.
#
# No entry holds: an error message; a note that says why 'counts' or 'table'
# is NULL or why 'id' is not used; the wording for more than twelve stages (no
# entry has more than three); a reference without an author, without a family
# name or without a year, or two generated keys that collide; a share printed
# as "<0.1%", ">99.9%" or "not defined"; a bound of a participants rule that
# rounds to 0.00 s, or such a rule with neither bound; or what as.character(),
# toBibtex() and the method for the report package return; at a count of one,
# the phrases "a slow trial", "a trial flagged as a contaminant", "a trial the
# model was not fitted to" and "a trial without a residual or a value", a
# custom reason or "outliers", "This removed 1 of the 1 trial it screened",
# "The 1 trial had no usable response time and grouping key", and "A further
# 1 of 1 trial". A change there passes this file; the count-of-one
# phrases are pinned in test-report.R.
#
# Every part of an entry is compared exactly on every platform. The texts and
# the reference keys are strings, the counts are integers, and the shares in a
# table or a row of numbers are one count divided by another. No entry in the
# past tense uses the rule fitted by a numerical optimiser, whose counts
# differ between platforms. One uses the lognormal mixture, fitted by closed
# steps to a tolerance of 1e-6: its counts turn on each trial's probability
# against 0.5 and against a seeded draw, and no trial is nearer than 5e-4 to
# either.

reference <- readRDS(test_path("fixtures", "report-reference.rds"))
calls <- .report_calls()

test_that("the fixture holds one entry for each specified call", {
  expect_identical(names(reference), names(calls))
})

test_that("report_screening() writes the frozen paragraphs", {
  for (name in names(calls)) {
    expect_identical(
      .report_parts(name, calls[[name]]), reference[[name]],
      label = paste0("the report '", name, "'"),
      expected.label = "its frozen entry"
    )
  }
})
