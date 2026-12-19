# Whole paragraphs of report_screening(), frozen in
# fixtures/report-reference.rds as the released code wrote them: a matrix of
# calls on rt_example that reaches every sentence of the report of a screen,
# of a participants table and of a plan. The other report tests match
# fragments, so a changed word outside a fragment, a reordered clause or a
# changed joining word passes them; here it fails the entries that hold the
# sentence. An entry changes only with a declared change of what it must say,
# and the fixture is then rebuilt by fixtures/make-report-reference.R.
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
