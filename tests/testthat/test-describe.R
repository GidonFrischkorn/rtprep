# Per-cell descriptive summaries. Every expected value below is arithmetic on
# the nine trials written out here, or a literal worked by hand; none comes
# from mean(), sd() or quantile() applied to the same numbers, so a wrong
# definition cannot agree with itself.

cell <- c("A", "A", "A", "A", "A", "A", "B", "B", "B")
half <- c(1, 1, 2, 2, 1, 2, 1, 2, 2)
rt9 <- c(0.40, 0.50, 0.60, 1.30, 0.30, 0.50, 0.45, 0.55, 0.80)
correct <- c(1, 1, 1, 1, 0, 0, 1, 1, 1)

row_of <- function(out, key) out[out$.group == key, , drop = FALSE]

# --- shape and every column -------------------------------------------------

test_that("rt_describe() returns the documented columns and types", {
  out <- rt_describe(rt9, correct, .by = cell)

  expect_identical(class(out), "data.frame")
  expect_equal(nrow(out), 2L)
  expect_equal(rownames(out), c("1", "2"))
  expect_equal(names(out), c(
    ".group", "n_trials", "n_correct", "n_error", "accuracy",
    "mean_rt_correct", "median_rt_correct", "sd_rt_correct",
    "mean_rt_error", "median_rt_error", "sd_rt_error"
  ))
  expect_type(out$n_trials, "integer")
  expect_type(out$n_correct, "integer")
  expect_type(out$n_error, "integer")
  for (col in names(out)[5:11]) expect_type(out[[col]], "double")
})

test_that("rt_describe() gives every statistic for a cell with errors", {
  a <- row_of(rt_describe(rt9, correct, .by = cell), "A")

  expect_equal(a$n_trials, 6L)
  expect_equal(a$n_correct, 4L)
  expect_equal(a$n_error, 2L)
  expect_equal(a$accuracy, 4 / 6)
  expect_equal(a$mean_rt_correct, 0.7)
  expect_equal(a$median_rt_correct, 0.55)
  expect_equal(a$sd_rt_correct, sqrt(1 / 6))
  expect_equal(a$mean_rt_error, 0.4)
  expect_equal(a$median_rt_error, 0.4)
  expect_equal(a$sd_rt_error, sqrt(0.02))
})

test_that("a cell without errors has an NA error block, not NaN", {
  b <- row_of(rt_describe(rt9, correct, .by = cell), "B")

  expect_equal(b$n_trials, 3L)
  expect_equal(b$n_correct, 3L)
  expect_equal(b$n_error, 0L)
  expect_equal(b$accuracy, 1)
  expect_equal(b$mean_rt_correct, 0.6)
  expect_equal(b$median_rt_correct, 0.55)
  expect_equal(b$sd_rt_correct, sqrt(0.0325))
  for (col in c("mean_rt_error", "median_rt_error", "sd_rt_error")) {
    expect_identical(b[[col]], NA_real_)
  }
})

test_that("without .by there is one row and no key column", {
  out <- rt_describe(rt9[1:6], correct[1:6])
  a <- row_of(rt_describe(rt9, correct, .by = cell), "A")

  expect_equal(nrow(out), 1L)
  expect_equal(out, a[names(a) != ".group"], ignore_attr = "row.names")
})

test_that("without a response all trials are summarised, unsuffixed", {
  out <- rt_describe(rt9[1:6])

  expect_equal(names(out), c("n_trials", "mean_rt", "median_rt", "sd_rt"))
  expect_equal(out$n_trials, 6L)
  expect_equal(out$mean_rt, 0.6)
  expect_equal(out$median_rt, 0.5)
  expect_equal(out$sd_rt, sqrt(0.128))
})

test_that("without a response .by and quantiles keep the shape", {
  out <- rt_describe(rt9, .by = cell, stats = NULL, probs = 0.5)

  expect_equal(names(out), c(".group", "n_trials", "q50_rt"))
  expect_equal(out$q50_rt, c(0.5, 0.55))
})

# --- quantiles ----------------------------------------------------------------

test_that("quantiles are type 7, named from probs, in the order given", {
  out <- rt_describe(rt9, correct, .by = cell, probs = c(0.1, 0.5, 0.9))

  expect_equal(names(out), c(
    ".group", "n_trials", "n_correct", "n_error", "accuracy",
    "mean_rt_correct", "median_rt_correct", "sd_rt_correct",
    "q10_rt_correct", "q50_rt_correct", "q90_rt_correct",
    "mean_rt_error", "median_rt_error", "sd_rt_error",
    "q10_rt_error", "q50_rt_error", "q90_rt_error"
  ))
  a <- row_of(out, "A")
  b <- row_of(out, "B")
  q <- function(row, which) {
    cols <- paste0(c("q10_rt_", "q50_rt_", "q90_rt_"), which)
    unlist(row[cols], use.names = FALSE)
  }
  expect_equal(q(a, "correct"), c(0.43, 0.55, 1.09))
  expect_equal(q(a, "error"), c(0.32, 0.40, 0.48))
  expect_equal(q(b, "correct"), c(0.47, 0.55, 0.75))
  expect_true(all(is.na(c(b$q10_rt_error, b$q50_rt_error, b$q90_rt_error))))
  expect_equal(out$q50_rt_correct, out$median_rt_correct)
})

test_that("quantile names show 100 * probs without rounding noise", {
  probs <- c(0.9, 0.025, 0.07, 0.29, 0, 1)
  out <- rt_describe(rt9, correct, stats = NULL, probs = probs)
  expect_equal(
    grep("^q.*_correct$", names(out), value = TRUE),
    c(
      "q90_rt_correct", "q2.5_rt_correct", "q7_rt_correct", "q29_rt_correct",
      "q0_rt_correct", "q100_rt_correct"
    )
  )
  expect_equal(out$q0_rt_correct, 0.4)
  expect_equal(out$q100_rt_correct, 1.3)
})

test_that("stats = NULL leaves counts and accuracy only", {
  expect_equal(
    names(rt_describe(rt9, correct, stats = NULL)),
    c("n_trials", "n_correct", "n_error", "accuracy")
  )
  expect_equal(names(rt_describe(rt9, stats = character(0))), "n_trials")
})

test_that("stats selects statistics but not their order", {
  out <- rt_describe(rt9, correct, stats = c("sd", "mean"))
  expect_equal(
    names(out)[5:8],
    c("mean_rt_correct", "sd_rt_correct", "mean_rt_error", "sd_rt_error")
  )
})

# --- missing values and small cells -------------------------------------------

test_that("one trial gives a mean, a median and no SD", {
  out <- rt_describe(0.5, 1)

  expect_equal(out$n_trials, 1L)
  expect_equal(out$n_correct, 1L)
  expect_equal(out$n_error, 0L)
  expect_equal(out$accuracy, 1)
  expect_equal(out$mean_rt_correct, 0.5)
  expect_equal(out$median_rt_correct, 0.5)
  expect_identical(out$sd_rt_correct, NA_real_)
  expect_identical(out$mean_rt_error, NA_real_)
})

test_that("NA response times leave every column, NA responses both blocks", {
  out <- rt_describe(
    c(0.40, 0.50, NA, 1.30, 0.30, 0.50),
    c(1, 1, 1, NA, 0, 0),
    stats = "mean"
  )

  expect_equal(out$n_trials, 5L)
  expect_equal(out$n_correct, 2L)
  expect_equal(out$n_error, 2L)
  expect_equal(out$accuracy, 0.5)
  expect_equal(out$mean_rt_correct, 0.45)
  expect_equal(out$mean_rt_error, 0.4)
})

test_that("a cell without observed times has zero counts, NA statistics", {
  out <- rt_describe(c(NA_real_, NA_real_), c(1, 0))

  expect_equal(nrow(out), 1L)
  expect_equal(out$n_trials, 0L)
  expect_equal(out$n_correct, 0L)
  expect_equal(out$n_error, 0L)
  vals <- unlist(out[-(1:3)])
  expect_true(all(is.na(vals)) && !any(is.nan(vals)))
  expect_type(out$accuracy, "double")
})

test_that("response codings other than 0/1 give the numeric result", {
  base <- rt_describe(rt9, correct, .by = cell)
  words <- c("error", "correct")[correct + 1L]
  expect_equal(rt_describe(rt9, words, .by = cell), base)
  expect_equal(rt_describe(rt9, correct == 1, .by = cell), base)
})

# --- weights ------------------------------------------------------------------

test_that("weights of 0 and 1 equal subsetting, except for the counts", {
  w <- c(1, 1, 1, 0, 0, 1)
  ms <- c("mean", "sd")
  weighted <- rt_describe(rt9[1:6], correct[1:6], weights = w, stats = ms)
  subset <- rt_describe(
    rt9[1:6][w == 1], correct[1:6][w == 1],
    stats = ms
  )

  expect_equal(weighted$accuracy, 0.75)
  expect_equal(weighted$mean_rt_correct, 0.5)
  expect_equal(weighted$sd_rt_correct, 0.1)
  expect_equal(weighted$mean_rt_error, 0.5)
  expect_identical(weighted$sd_rt_error, NA_real_)
  stat_cols <- setdiff(names(weighted), c("n_trials", "n_correct", "n_error"))
  expect_equal(weighted[stat_cols], subset[stat_cols])
  counts <- c("n_trials", "n_correct", "n_error")
  expect_equal(unlist(weighted[counts], use.names = FALSE), c(6L, 4L, 2L))
  expect_equal(unlist(subset[counts], use.names = FALSE), c(4L, 3L, 1L))
})

test_that("fractional weights use the reliability-weight denominator", {
  out <- rt_describe(
    rt9[1:6], correct[1:6],
    weights = c(1, 1, 1, 0.5, 1, 1), stats = c("mean", "sd")
  )
  m <- 2.15 / 3.5
  ss <- (0.4 - m)^2 + (0.5 - m)^2 + (0.6 - m)^2 + 0.5 * (1.3 - m)^2

  expect_equal(out$mean_rt_correct, m)
  expect_equal(out$sd_rt_correct, sqrt(ss / (3.5 - 3.25 / 3.5)))
  expect_equal(out$accuracy, 3.5 / 5.5)
  expect_equal(out$mean_rt_error, 0.4)
  expect_equal(out$sd_rt_error, sqrt(0.02))
})

test_that("weights are scale-free", {
  expect_equal(
    rt_describe(
      rt9[1:6], correct[1:6],
      weights = rep(2, 6), stats = c("mean", "sd")
    ),
    rt_describe(rt9[1:6], correct[1:6], stats = c("mean", "sd"))
  )
})

test_that("a single trial with a weight below one has no SD", {
  # 0.43 leaves a positive rounding residue in the reliability denominator, so
  # without the guard the SD of one trial comes out as 0; 0.1 rounds the
  # denominator negative and would be NA either way.
  out <- rt_describe(
    c(0.5, 0.6), c(1, 0),
    weights = c(0.43, 0.43), stats = "sd"
  )
  expect_identical(out$sd_rt_correct, NA_real_)
  expect_identical(out$sd_rt_error, NA_real_)
})

test_that("weights with the median or quantiles is an error", {
  expect_error(
    rt_describe(rt9, correct, weights = rep(1, 9)),
    "stats.*probs|defined for the mean"
  )
  expect_error(
    rt_describe(rt9, correct, weights = rep(1, 9), stats = "mean", probs = 0.5),
    "defined for the mean, the SD and accuracy only"
  )
})

test_that("a cell with all weights 0 gives NA and spares the other", {
  w <- c(rep(1, 6), 0, 0, 0)
  out <- rt_describe(
    rt9, correct,
    .by = cell, weights = w, stats = c("mean", "sd")
  )
  b <- row_of(out, "B")
  a <- row_of(out, "A")

  expect_equal(b$n_trials, 3L)
  expect_identical(b$mean_rt_correct, NA_real_)
  expect_identical(b$sd_rt_correct, NA_real_)
  expect_identical(b$accuracy, NA_real_)
  expect_equal(a$mean_rt_correct, 0.7)
  expect_equal(a$accuracy, 4 / 6)
})

test_that("a missing weight is read as 0", {
  expect_equal(
    rt_describe(
      rt9[1:6], correct[1:6],
      weights = c(1, 1, 1, NA, 1, 1), stats = "mean"
    ),
    rt_describe(
      rt9[1:6], correct[1:6],
      weights = c(1, 1, 1, 0, 1, 1), stats = "mean"
    )
  )
})

# --- keys ---------------------------------------------------------------------

test_that(".by as a list or data frame gives sorted key columns", {
  from_list <- rt_describe(rt9, correct, .by = list(cell, half), stats = "mean")
  from_frame <- rt_describe(
    rt9, correct,
    .by = data.frame(cell, half), stats = "mean"
  )

  expect_equal(names(from_list)[1:2], c(".group1", ".group2"))
  expect_equal(names(from_frame)[1:2], c("cell", "half"))
  expect_equal(from_list$.group1, c("A", "A", "B", "B"))
  expect_equal(from_list$.group2, c(1, 2, 1, 2))
  expect_equal(from_list$n_trials, c(3L, 3L, 1L, 2L))
  expect_equal(
    unname(as.list(from_list[-(1:2)])),
    unname(as.list(from_frame[-(1:2)]))
  )
  named <- rt_describe(
    rt9, correct,
    .by = list(a = cell, b = half), stats = "mean"
  )
  expect_equal(names(named)[1:2], c("a", "b"))
  partly <- rt_describe(
    rt9, correct,
    .by = list(a = cell, half), stats = "mean"
  )
  expect_equal(names(partly)[1:2], c(".group1", ".group2"))
})

test_that("one unnamed list component is .group1, a bare vector .group", {
  listed <- rt_describe(rt9, .by = list(cell), stats = NULL)
  bare <- rt_describe(rt9, .by = cell, stats = NULL)
  expect_equal(names(listed)[1], ".group1")
  expect_equal(names(bare)[1], ".group")
})

test_that("a factor key keeps its levels; an empty level has no row", {
  key <- factor(cell, levels = c("B", "A", "C"))
  out <- rt_describe(rt9, correct, .by = key, stats = "mean")

  expect_equal(as.character(out$.group), c("B", "A"))
  expect_s3_class(out$.group, "factor")
  expect_equal(levels(out$.group), c("B", "A", "C"))
  expect_equal(out$n_trials, c(3L, 6L))
})

test_that("a numeric key keeps its type and sorts as numbers", {
  by <- c(10, 10, 10, 10, 10, 10, 2, 2, 2)
  out <- rt_describe(rt9, correct, .by = by, stats = "mean")

  expect_equal(out$.group, c(2, 10))
  expect_type(out$.group, "double")
  expect_equal(out$n_trials, c(3L, 6L))
})

test_that("trials with a missing key form a last row with NA keys", {
  key <- cell
  key[c(1, 7)] <- NA
  expect_no_warning(out <- rt_describe(rt9, correct, .by = key, stats = "mean"))

  expect_equal(out$.group, c("A", "B", NA))
  expect_equal(out$n_trials, c(5L, 2L, 2L))
  expect_equal(out$n_correct, c(3L, 2L, 2L))
  expect_equal(out$n_error, c(2L, 0L, 0L))
  expect_equal(out$accuracy[3], 1)
  expect_equal(out$mean_rt_correct, c(2.4 / 3, 1.35 / 2, 0.85 / 2))
  expect_equal(sum(out$n_trials), 9L)
})

test_that("a missing value in one of two keys pools into the last row", {
  by <- data.frame(cell = factor(cell), half = half)
  by$cell[1] <- NA
  by$half[8] <- NA
  out <- rt_describe(rt9, correct, .by = by, stats = "mean")

  expect_equal(nrow(out), 5L)
  expect_equal(out$n_trials, c(2L, 3L, 1L, 1L, 2L))
  last <- out[5, ]
  expect_true(is.na(last$cell) && is.na(last$half))
  expect_s3_class(out$cell, "factor")
  expect_type(out$half, "double")
  expect_equal(last$mean_rt_correct, 0.95 / 2)
})

test_that("an NA level made with addNA() is a cell in level order", {
  key <- cell
  key[c(1, 7)] <- NA
  out <- rt_describe(rt9, correct, .by = addNA(factor(key)), stats = "mean")

  expect_equal(nrow(out), 3L)
  expect_equal(levels(out$.group), c("A", "B", NA))
  expect_equal(out$n_trials, c(5L, 2L, 2L))
})

test_that("a .by with every key missing gives the one NA row", {
  out <- rt_describe(rt9, correct, .by = rep(NA_character_, 9))

  expect_equal(nrow(out), 1L)
  expect_true(is.na(out$.group))
  expect_equal(out$n_trials, 9L)
  expect_equal(out$n_correct, 7L)
  expect_equal(out$n_error, 2L)
})

test_that("repeated or clashing key names are an error naming the column", {
  expect_error(
    rt_describe(rt9, correct, .by = data.frame(n_trials = cell)),
    "n_trials"
  )
  expect_error(rt_describe(rt9, correct, .by = list(a = cell, a = half)), "'a'")
  expect_error(rt_describe(rt9, .by = list(mean_rt = cell)), "mean_rt")
})

# --- errors, in the documented order ------------------------------------------

test_that("each argument error is raised, in the documented order", {
  expect_error(rt_describe(rt9, correct, stats = "mode"), "stats")
  distinct <- "'probs' must be distinct"
  expect_error(rt_describe(rt9, correct, probs = c(0.1, 0.1)), distinct)
  # two probabilities that print to one column name
  expect_error(
    rt_describe(rt9, correct, probs = c(0.1, 0.1 + 1e-12)),
    "'probs' must be distinct"
  )
  expect_error(rt_describe(rt9, correct, probs = 1.2), distinct)
  expect_error(rt_describe(rt9, correct, probs = NA_real_), distinct)
  expect_error(rt_describe(rt9, correct, probs = numeric(0)), distinct)
  expect_error(rt_describe(rt9, correct, probs = "a"), distinct)
  expect_error(
    rt_describe(rt9, correct[1:2]),
    "'response' must have the same length"
  )
  expect_error(rt_describe(rt9, rep("maybe", 9)), "Unrecognized response")
  expect_error(
    rt_describe(rt9, correct, weights = rep(-1, 9), stats = "mean"),
    "non-negative"
  )
  expect_error(
    rt_describe(rt9, correct, weights = rep(1, 3), stats = "mean"),
    "'weights' must have the same length"
  )
  expect_error(
    rt_describe(rt9, correct, weights = c(Inf, rep(1, 8)), stats = "mean"),
    "finite"
  )
  expect_error(rt_describe(c(0, rt9[-1])), "Non-positive")
  expect_error(rt_describe(numeric(0)), "length 0")
  expect_error(
    rt_describe(rt9, .by = list()),
    "at least one grouping component"
  )
  expect_error(rt_describe(rt9, .by = cell[1:3]), "same length")

  # two faults: the earlier argument in the documented order is named
  expect_error(
    rt_describe(c(0, rt9[-1]), correct[1:2], stats = "mode"),
    "stats"
  )
  expect_error(rt_describe(c(0, rt9[-1]), correct[1:2]), "Non-positive")
  expect_error(
    rt_describe(rt9, correct[1:2], probs = 2),
    "'response' must have"
  )
})

test_that("response times that look like milliseconds give the usual warning", {
  expect_warning(rt_describe(rt9 * 1000), "milliseconds")
})

# --- pipelines ----------------------------------------------------------------

test_that("reframe() on rt_example gives the .by table, up to row order", {
  skip_if_not_installed("dplyr")
  piped <- dplyr::reframe(
    rt_example,
    rt_describe(rt, response),
    .by = c(id, condition)
  )
  piped <- as.data.frame(dplyr::arrange(piped, id, condition))
  direct <- rt_describe(rt_example$rt, rt_example$response,
    .by = rt_example[c("id", "condition")]
  )

  expect_equal(piped, direct, ignore_attr = "row.names")
})

test_that("a pick() inside reframe() supplies the key columns", {
  skip_if_not_installed("dplyr")
  out <- dplyr::reframe(
    rt_example,
    rt_describe(rt, response, .by = dplyr::pick(id, condition), stats = "mean")
  )

  expect_equal(names(out)[1:2], c("id", "condition"))
  expect_equal(nrow(out), 8L)
})

test_that("the rows for rt_example agree with a by-hand table of one cell", {
  d <- rt_example[rt_example$id == "p1" & rt_example$condition == "hard", ]
  out <- rt_describe(rt_example$rt, rt_example$response,
    .by = rt_example[c("id", "condition")]
  )
  one <- out[out$id == "p1" & out$condition == "hard", ]

  expect_equal(one$n_trials, nrow(d))
  expect_equal(one$n_correct, sum(d$response == 1))
  is_hit <- d$response == 1
  expect_equal(one$mean_rt_correct, sum(d$rt[is_hit]) / sum(is_hit))
})
