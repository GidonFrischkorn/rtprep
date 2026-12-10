d <- methods_data()

test_that("report::report() of a screen is the Methods paragraph, as a report object", {
  skip_if_not_installed("report")
  scr <- methods_screen(d)
  out <- report::report(scr)

  expect_s3_class(out, "report")
  expect_identical(as.character(out), report_screening(scr)$text)
  expect_match(as.character(out), "excluded")
})

test_that("report::report() of a screen carries the one-line summary and the counts table", {
  skip_if_not_installed("report")
  scr <- methods_screen(d)
  out <- report::report(scr)
  n_excl <- sum(!scr$.keep) - 2L
  n_seen <- sum(!is.na(d$rt))
  summary_text <- attr(out, "summary")
  expect_match(summary_text, sprintf("%d of %d trials excluded", n_excl, n_seen), fixed = TRUE)
  expect_match(summary_text, sprintf("(%.1f%%)", 100 * n_excl / n_seen), fixed = TRUE)
  tab <- attr(out, "table")
  expect_identical(tab$n_dropped, as.integer(report_screening(scr)$counts$n_dropped))
})

test_that("report::report() of a report and of a participants table gives the same paragraph", {
  skip_if_not_installed("report")
  scr <- methods_screen(d)
  rep <- report_screening(scr)
  expect_identical(as.character(report::report(rep)), rep$text)

  tab <- suppressMessages(screen_cases(participant_cases()))
  out <- report::report(tab)
  expect_s3_class(out, "report")
  expect_identical(as.character(out), report_screening(tab)$text)
  expect_match(
    attr(out, "summary"),
    sprintf("%d of %d participants excluded", sum(!tab$.keep), nrow(tab)),
    fixed = TRUE
  )
})

test_that("report::report() passes max_words through and refuses a filtered screen", {
  skip_if_not_installed("report")
  skip_if_not_installed("dplyr")
  scr <- methods_screen(d)
  short <- report::report(scr, max_words = 20L)
  expect_lt(length(strsplit(as.character(short), " ")[[1]]), length(strsplit(as.character(report::report(scr)), " ")[[1]]))
  expect_error(report::report(dplyr::filter(scr, .keep)), "row subsetting")
})

test_that("report::report() of a plain data frame is report's own method, not ours", {
  skip_if_not_installed("report")
  plain <- as.data.frame(methods_screen(d))
  expect_false(inherits(plain, "rtprep_screen"))
  out <- report::report(plain)
  expect_false(identical(as.character(out), report_screening(plain, rule_mad(2.5))$text))
})
