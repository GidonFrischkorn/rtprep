# Per-cell exclusion counts. The vectors are written out and every expected
# number is a hand tally of them, not a count taken from another rtprep
# function.

# twelve trials in cells (1, a), (1, b), (2, a)
id12 <- c(1, 1, 1, 1, 1, 1, 1, 1, 2, 2, 2, 2)
cond12 <- c("a", "a", "a", "a", "b", "b", "b", "b", "a", "a", "a", "a")
keep12 <- c(
  TRUE, FALSE, FALSE, TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, TRUE
)
reason12 <- c(
  NA, "too_fast", "too_slow", NA, NA, NA, "missing", "too_slow",
  NA, NA, "too_fast", NA
)
by12 <- data.frame(id = id12, cond = cond12)

test_that("screen_counts() equals a hand tally of every cell", {
  out <- screen_counts(keep12, reason12, .by = by12)

  expect_identical(class(out), "data.frame")
  expect_named(out, c(
    "id", "cond", "n_trials", "n_dropped", "prop_dropped", "n_missing",
    "n_too_fast", "n_too_slow", "n_contaminant"
  ))
  expect_identical(out$id, c(1, 1, 2))
  expect_identical(out$cond, c("a", "b", "a"))
  # cell (1, a): 4 seen, 2 dropped (one too fast, one too slow)
  # cell (1, b): 3 seen, 1 dropped (too slow), 1 missing
  # cell (2, a): 4 seen, 1 dropped (too fast)
  expect_identical(out$n_trials, c(4L, 3L, 4L))
  expect_identical(out$n_dropped, c(2L, 1L, 1L))
  expect_equal(out$prop_dropped, c(0.5, 1 / 3, 0.25))
  expect_identical(out$n_missing, c(0L, 1L, 0L))
  expect_identical(out$n_too_fast, c(1L, 0L, 1L))
  expect_identical(out$n_too_slow, c(1L, 1L, 0L))
  expect_identical(out$n_contaminant, c(0L, 0L, 0L))
})

test_that("the counts work from bare columns, as after mutate()", {
  skip_if_not_installed("dplyr")
  cols <- dplyr::tibble(
    id = id12, cond = cond12, .keep = keep12, .reason = reason12
  )
  via_reframe <- dplyr::reframe(
    cols, screen_counts(.keep, .reason), .by = c(id, cond)
  )
  expect_false(any(c(".group", ".group1") %in% names(via_reframe)))
  direct <- screen_counts(keep12, reason12, .by = by12)
  expect_equal(as.data.frame(via_reframe)[, -(1:2)], direct[, -(1:2)])
})

test_that("a cell with no too_fast trial has the column, as 0", {
  out <- screen_counts(c(TRUE, FALSE), c(NA, "too_slow"), .by = c("a", "a"))
  expect_identical(out$n_too_fast, 0L)
  expect_identical(out$n_contaminant, 0L)
  expect_identical(names(out)[1], ".group")
})

test_that("trials with a missing key are one last row, all keys NA", {
  id <- c(1, 1, 2, NA, 2, 1)
  cond <- c("a", "a", "a", "a", NA, "b")
  keep <- c(TRUE, FALSE, TRUE, FALSE, FALSE, TRUE)
  reason <- c(NA, "too_fast", NA, "missing", "missing", NA)
  out <- screen_counts(keep, reason, .by = list(id = id, cond = cond))

  expect_identical(nrow(out), 4L)
  expect_true(is.na(out$id[4]) && is.na(out$cond[4]))
  expect_identical(out$n_missing, c(0L, 0L, 0L, 2L))
  expect_identical(sum(out$n_trials) + sum(out$n_missing), length(keep))
})

test_that("an addNA() factor makes the missing level a cell of its own", {
  key <- addNA(factor(c("x", "x", NA, "y")))
  out <- screen_counts(c(TRUE, TRUE, TRUE, FALSE), c(NA, NA, NA, "too_fast"),
    .by = key
  )
  expect_identical(nrow(out), 3L)
  expect_identical(out$n_trials, c(2L, 1L, 1L))
})

test_that("a policy drop without a reason exceeds the reason counts", {
  out <- screen_counts(c(TRUE, FALSE, FALSE), c(NA, "too_fast", NA))
  expect_identical(out$n_dropped, 2L)
  expect_identical(out$n_too_fast, 1L)
})

test_that("a custom reason gets its own column after the built-in ones", {
  out <- screen_counts(c(TRUE, FALSE, FALSE), c(NA, "lapse", "lapse"))
  expect_identical(names(out)[8], "n_lapse")
  expect_identical(out$n_lapse, 2L)
})

test_that("a factor reason is read as text", {
  out <- screen_counts(c(TRUE, FALSE), factor(c(NA, "too_slow")))
  expect_identical(out$n_too_slow, 1L)
})

test_that("input of length 0 is one row of zeros, or no rows with a .by", {
  out <- screen_counts(logical(0), character(0))
  expect_identical(nrow(out), 1L)
  expect_identical(out$n_trials, 0L)
  expect_true(is.na(out$prop_dropped))
  expect_false(".group" %in% names(out))

  none <- screen_counts(logical(0), character(0), .by = character(0))
  expect_identical(nrow(none), 0L)
  expect_true(all(c(".group", "n_trials", "n_contaminant") %in% names(none)))
})

test_that("a cell whose trials are all missing has no rate", {
  out <- screen_counts(c(FALSE, FALSE, TRUE), c("missing", "missing", NA),
    .by = c("a", "a", "b")
  )
  expect_identical(out$n_trials, c(0L, 1L))
  expect_true(is.na(out$prop_dropped[1]))
  expect_identical(out$n_missing, c(2L, 0L))
})

test_that("keys are named, typed and ordered as documented", {
  a <- c(10, 2, 2, 10)
  b <- factor(c("u", "v", "v", "u"), levels = c("v", "u", "unused"))
  out <- screen_counts(rep(TRUE, 4), rep(NA_character_, 4), .by = list(a, b))
  expect_named(out[1:2], c(".group1", ".group2"))
  expect_identical(out$.group1, c(2, 10))
  expect_identical(out$.group2, factor(c("v", "u"), levels = levels(b)))
  expect_identical(nrow(out), 2L)
})

test_that("the counts agree with screen_fits() on the shared columns", {
  rt <- c(0.5, NA, 0.6, 0.01, 0.7, 0.5, 0.4, 2, 0.9)
  g <- c("a", "a", "a", "b", "b", "b", "b", "c", "c")
  scr <- rt_screen(rt, rule_cutoff(0.2, 1), .by = g)
  fits <- screen_fits(rt, rule_cutoff(0.2, 1), .by = g)
  out <- screen_counts(scr$.keep, scr$.reason, .by = g)
  expect_identical(out$n_trials, fits$n_trials)
  expect_identical(out$n_dropped, fits$n_dropped)
  expect_identical(out$prop_dropped, fits$prop_dropped)
  expect_identical(out$.group, fits$.group)
})

test_that("screen_counts() refuses input that is not from one screen", {
  expect_error(
    screen_counts(1:3, c(NA, NA, NA)),
    "'keep' must be a logical vector.",
    fixed = TRUE
  )
  expect_error(
    screen_counts(c(TRUE, NA), c(NA, NA)),
    "'keep' must not contain missing values",
    fixed = TRUE
  )
  expect_error(
    screen_counts(c(TRUE, FALSE), c(1, 2)),
    "'reason' must be a character vector",
    fixed = TRUE
  )
  expect_error(
    screen_counts(c(TRUE, FALSE), "too_fast"),
    "'reason' must have the same length as 'keep'.",
    fixed = TRUE
  )
  expect_error(
    screen_counts(c(TRUE, FALSE), c("too_fast", NA)),
    "Some kept trials carry a reason",
    fixed = TRUE
  )
  expect_error(
    screen_counts(c(TRUE, FALSE), c(NA, "trials")),
    "'trials'",
    fixed = TRUE
  )
  expect_error(
    screen_counts(c(TRUE, FALSE), c(NA, "too_fast"), .by = c(1, 1, 2, 2)),
    "same length as 'keep', but has 4 values for 2 trials: 2 times",
    fixed = FALSE
  )
})

test_that("two keys with one name, or a key named like a count, are errors", {
  expect_error(
    screen_counts(c(TRUE, FALSE), c(NA, "too_fast"),
      .by = data.frame(n_trials = c(1, 2))
    ),
    "n_trials"
  )
  expect_error(
    screen_counts(c(TRUE, FALSE), c(NA, "too_fast"),
      .by = list(a = 1:2, a = 1:2)
    ),
    "'a'"
  )
})

# cells where the residual rule flags something in one and nothing in the other
d_cells <- local({
  withr::local_seed(5)
  out <- data.frame(g = rep(c("a", "b"), each = 40), x = rnorm(80))
  out$y <- 1 + out$x + rnorm(80, sd = 0.1)
  out$y[7] <- out$y[7] + 5
  out$rt <- exp(out$y)
  out
})
fit_cells <- stats::lm(log(rt) ~ x, data = d_cells)

test_that("a cell without a reason gets 0 in a column that another cell has", {
  scr <- rt_screen(d_cells$rt, rule_residual(fit_cells), .by = d_cells$g)
  by_route <- screen_counts(scr$.keep, scr$.reason, .by = d_cells$g)
  per_cell <- do.call(rbind, lapply(
    split(seq_len(nrow(d_cells)), d_cells$g),
    function(i) {
      screen_counts(
        scr$.keep[i], scr$.reason[i], reasons = c("not_fitted", "outliers")
      )
    }
  ))
  expect_false(anyNA(per_cell$n_outliers))
  expect_identical(per_cell$n_outliers, by_route$n_outliers)
  expect_identical(per_cell$n_outliers, c(1L, 0L))
  expect_identical(per_cell$n_not_fitted, c(0L, 0L))
})

test_that("'reasons' adds a column of zeros for a reason that is not there", {
  out <- screen_counts(c(TRUE, FALSE), c(NA, "too_fast"), reasons = "outliers")
  expect_identical(out$n_outliers, 0L)
  expect_identical(
    names(out),
    c("n_trials", "n_dropped", "prop_dropped", "n_missing", "n_too_fast",
      "n_too_slow", "n_contaminant", "n_outliers")
  )
  expect_error(screen_counts(TRUE, NA_character_, reasons = "trials"), "count")
  expect_error(
    screen_counts(TRUE, NA_character_, reasons = NA_character_), "reasons"
  )
})

test_that("a missing reason is named, not reported as an argument with no default", {
  expect_error(
    screen_counts(c(TRUE, FALSE), .by = 1:2),
    paste0(
      "'reason' is required: pass the '.reason' column of rt_screen(), so ",
      "that a trial without a response time can be told from a flagged one."
    ),
    fixed = TRUE
  )
  expect_s3_class(
    screen_counts(c(TRUE, FALSE), c(NA, "too_slow")), "data.frame"
  )
})
