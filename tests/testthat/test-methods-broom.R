d <- methods_data()
by <- d[c("id", "condition")]

# hand tally of dropped trials per id x condition cell, in sorted key order
dropped_by_cell <- function(scr) {
  seen <- is.na(scr$.reason) | scr$.reason != "missing"
  tab <- tapply(
    (!scr$.keep & seen), list(d$id, d$condition), sum
  )
  as.vector(t(tab))
}

test_that("tidy() of a screen has one row per cell, keyed, with the cells' own counts", {
  skip_if_not_installed("generics")
  scr <- methods_screen(d)
  out <- generics::tidy(scr)

  expect_identical(class(out), "data.frame")
  expect_identical(nrow(out), 8L)
  expect_identical(names(out)[1:2], c("id", "condition"))
  expect_false(".group" %in% names(out))
  expect_true(all(c("n_trials", "n_dropped", "prop_dropped", "center", "scale", "lower", "upper") %in% names(out)))
  expect_identical(out$id, rep(c("p1", "p2", "p3", "p4"), each = 2L), ignore_attr = TRUE)
  # condition is a factor with levels hard, easy: cells follow level order
  expect_identical(as.character(out$condition), rep(c("hard", "easy"), 4L))
  # the order of the cells is the order of tapply()'s sorted keys
  expect_identical(out$n_dropped, as.integer(dropped_by_cell(scr)))
  expect_equal(out$prop_dropped, out$n_dropped / out$n_trials)
  expect_identical(sum(out$n_trials), sum(!is.na(d$rt)))
})

test_that("tidy() keeps the type of the keys, factor levels included", {
  skip_if_not_installed("generics")
  f <- d
  f$condition <- factor(f$condition, levels = c("hard", "easy", "unused"))
  scr <- rt_screen(f$rt, rule_mad(2.5), .by = f[c("id", "condition")])
  out <- generics::tidy(scr)
  expect_s3_class(out$condition, "factor")
  expect_identical(levels(out$condition), c("hard", "easy", "unused"))
  expect_identical(as.character(out$condition), rep(c("hard", "easy"), 4L))
})

test_that("tidy() of a screen without .by is one row and no key column", {
  skip_if_not_installed("generics")
  scr <- rt_screen(d$rt, rule_mad(2.5))
  out <- generics::tidy(scr)
  expect_identical(nrow(out), 1L)
  expect_false(".group" %in% names(out))
  expect_identical(out$n_dropped, sum(!scr$.keep) - 2L)
})

test_that("tidy() of a screen made without a cell index returns the fits table with .group", {
  skip_if_not_installed("generics")
  scr <- methods_screen(d)
  attr(scr, "group_id") <- NULL
  attr(scr, "group_keys") <- NULL
  out <- generics::tidy(scr)
  expect_identical(out$.group, attr(scr, "fits")$.group)
  expect_identical(nrow(out), 8L)
})

test_that("tidy() takes extra fits columns and infinite bounds as they come", {
  skip_if_not_installed("generics")
  scr <- methods_screen(d)
  fits <- attr(scr, "fits")
  fits$transform <- "inverse"
  fits$center_t <- 1.5
  fits$upper[2] <- Inf
  attr(scr, "fits") <- fits
  out <- generics::tidy(scr)
  expect_true(all(c("transform", "center_t") %in% names(out)))
  expect_identical(out$upper[2], Inf)
  expect_identical(nrow(out), 8L)
})

test_that("tidy(), glance(), summary() and plot() refuse a screen filtered after screening", {
  skip_if_not_installed("dplyr")
  skip_if_not_installed("generics")
  scr <- methods_screen(d)
  filtered <- dplyr::filter(scr, .keep)
  expect_error(generics::tidy(filtered), "row subsetting")
  expect_error(generics::glance(filtered), "row subsetting")
  expect_error(summary(filtered), "row subsetting")
  expect_error(plot(filtered, d$rt[scr$.keep]), "row subsetting")
  expect_error(summary(scr[scr$.keep, ]), "row subsetting")
})

test_that("a screen whose fits no longer match its trials is refused", {
  skip_if_not_installed("generics")
  scr <- methods_screen(d)
  fits <- attr(scr, "fits")
  fits$n_dropped[1] <- fits$n_dropped[1] + 1L
  attr(scr, "fits") <- fits
  expect_error(generics::tidy(scr), "no longer here")
})

test_that("tidy() with a key named like a fits column is refused with a message", {
  skip_if_not_installed("generics")
  clash <- data.frame(lower = d$id)
  scr <- rt_screen(d$rt, rule_mad(2.5), .by = clash)
  expect_error(generics::tidy(scr), "lower")
})

test_that("generics::tidy() and broom::tidy() reach the method without a warning", {
  skip_if_not_installed("broom")
  scr <- methods_screen(d)
  expect_no_warning(a <- generics::tidy(scr))
  expect_no_warning(b <- broom::tidy(scr))
  expect_identical(a, b)
  expect_identical(nrow(b), 8L)
})

test_that("glance() of a screen is one row of whole-screen counts plus rule and cells", {
  skip_if_not_installed("generics")
  scr <- methods_screen(d, methods_lapse_rule())
  out <- generics::glance(scr)
  n_lapse <- sum(d$rt > 1.5, na.rm = TRUE)

  expect_identical(class(out), "data.frame")
  expect_identical(nrow(out), 1L)
  expect_identical(names(out)[1], "rule")
  expect_identical(out$rule, "lapse")
  expect_identical(out$n_trials, sum(!is.na(d$rt)))
  expect_identical(out$n_dropped, n_lapse)
  expect_identical(out$n_lapse, n_lapse)
  expect_identical(out$n_missing, 2L)
  expect_identical(out$n_cells, nrow(generics::tidy(scr)))
  expect_identical(out$n_cells, 8L)
  expect_equal(out$prop_dropped, n_lapse / sum(!is.na(d$rt)))
  expect_identical(names(out)[ncol(out)], "n_cells")
})

test_that("glance() without .by has one cell", {
  skip_if_not_installed("generics")
  expect_identical(generics::glance(rt_screen(d$rt, rule_mad(2.5)))$n_cells, 1L)
})

test_that("tidy(comparison) gives one row per rule, counts from the decisions", {
  skip_if_not_installed("generics")
  rules <- list(
    cutoff = rule_cutoff(0.18, 3), mad = rule_mad(2.5),
    lapse = methods_lapse_rule()
  )
  cmp <- screen_compare(d$rt, rules, .by = by)
  out <- generics::tidy(cmp)

  expect_identical(class(out), "data.frame")
  expect_identical(out$.rule, c("cutoff", "mad", "lapse"))
  seen <- !is.na(d$rt)
  expect_identical(out$n_trials, rep(sum(seen), 3L))
  expect_identical(
    out$n_dropped, as.integer(colSums(!cmp$keep[seen, ]))
  )
  expect_equal(out$prop_dropped, out$n_dropped / out$n_trials)
  expect_identical(out$n_missing, rep(2L, 3L))
  # reasons are the union over rules: 0 where a rule never gives one
  expect_true("n_lapse" %in% names(out))
  expect_identical(out$n_lapse, c(0L, 0L, sum(d$rt > 1.5, na.rm = TRUE)))
  expect_identical(out$n_too_fast[out$.rule == "lapse"], 0L)
})

test_that("tidy(comparison, what =) returns the stored tables unchanged", {
  skip_if_not_installed("generics")
  cmp <- screen_compare(
    d$rt, list(mad = rule_mad(2.5), sd = rule_sd(3)),
    .by = by
  )
  expect_identical(generics::tidy(cmp, what = "cells"), cmp$drops)
  expect_identical(generics::tidy(cmp, what = "agreement"), cmp$agreement)
  expect_error(generics::tidy(cmp, what = "other"), "should be one of")
})

test_that("tidy() and glance() of a participants table read the columns", {
  skip_if_not_installed("generics")
  tab <- suppressMessages(screen_cases(participant_cases()))
  t <- generics::tidy(tab)
  expect_identical(class(t), "data.frame")
  expect_identical(nrow(t), nrow(tab))
  expect_identical(t$id, tab$id)

  g <- generics::glance(tab)
  expect_identical(nrow(g), 1L)
  expect_identical(g$n_participants, nrow(tab))
  expect_identical(g$n_excluded, sum(!tab$.keep))
  expect_identical(g$n_kept, sum(tab$.keep))
  expect_equal(g$prop_excluded, mean(!tab$.keep))
  keep_cols <- grep("^\\.keep_", names(tab), value = TRUE)
  for (col in keep_cols) {
    expect_identical(g[[sub("^\\.keep_", "n_failed_", col)]], sum(!tab[[col]]))
  }
  expect_gt(length(keep_cols), 1L)
})

test_that("glance() of a subset participants table counts the rows present", {
  skip_if_not_installed("generics")
  tab <- suppressMessages(screen_cases(participant_cases()))
  sub <- tab[1:3, ]
  expect_identical(generics::glance(sub)$n_participants, 3L)
})

test_that("on a grouped tibble the class is gone and no rtprep method answers", {
  skip_if_not_installed("dplyr")
  g <- dplyr::group_by(dplyr::as_tibble(methods_screen(d)), .keep)
  expect_false(inherits(g, "rtprep_screen"))
  expect_null(attr(g, "fits"))
  expect_false(inherits(summary(g), "summary.rtprep_screen"))
  expect_false(is.function(utils::getS3method(
    "tidy", class(g)[1],
    optional = TRUE, envir = asNamespace("rtprep")
  )))
})
