# Accuracy by response time bin. Every expected value is worked by hand from
# the trials written out here, not computed by quantile() or cut() on them.

# nine trials at 0.1 to 0.9 s, three bins; the edges are the type-7 quantiles
# at positions 1 + 8p of the sorted times: 0.1, 0.3667, 0.6333, 0.9
rt_nine <- c(0.5, 0.9, 0.2, 0.7, 0.1, 0.6, 0.4, 0.8, 0.3)
resp_nine <- c(1, 1, 0, 1, 0, 1, 0, 1, 1)
# by sorted time: bin 1 holds 0.1 (error), 0.2 (error), 0.3 (correct);
# bin 2 holds 0.4 (error), 0.5, 0.6; bin 3 holds 0.7, 0.8, 0.9, all correct

# nine trials, four bins; the edges fall on the 3rd, 5th and 7th time
rt_edge <- c(0.55, 0.30, 0.70, 0.40, 0.65, 0.50, 0.35, 0.60, 0.45)
resp_edge <- c(1, 0, 1, 1, 0, 1, 1, 0, 1)

# twelve trials with tied times, six bins asked for. The edges are 0.3, 0.3,
# 0.3667, 0.5, 0.5667, 0.7333, 0.9, so the first two merge into one bin
rt_ties <- c(0.3, 0.9, 0.5, 0.3, 0.7, 0.4, 0.5, 0.9, 0.3, 0.5, 0.7, 0.3)
resp_ties <- c(1, 1, 0, 0, 1, 1, 1, 0, 1, 1, 0, 1)

# --- the table against a hand tally -----------------------------------------

test_that("accuracy_by_rt() counts and scores bins as a hand tally does", {
  out <- accuracy_by_rt(rt_nine, resp_nine, bins = 3)

  expect_equal(out$bin, 1:3)
  expect_equal(out$lower, c(0.1, 1.1 / 3, 1.9 / 3), tolerance = 1e-9)
  expect_equal(out$upper, c(1.1 / 3, 1.9 / 3, 0.9), tolerance = 1e-9)
  expect_equal(out$n_trials, c(3L, 3L, 3L))
  expect_equal(out$n_correct, c(1L, 2L, 3L))
  expect_equal(out$n_error, c(2L, 1L, 0L))
  expect_equal(out$accuracy, c(1 / 3, 2 / 3, 1))
  expect_equal(out$median_rt, c(0.2, 0.5, 0.8))
})

test_that("a time on an inner edge falls into the bin that starts there", {
  out <- accuracy_by_rt(rt_edge, resp_edge, bins = 4)

  expect_equal(out$lower, c(0.30, 0.40, 0.50, 0.60))
  expect_equal(out$upper, c(0.40, 0.50, 0.60, 0.70))
  expect_equal(out$n_trials, c(2L, 2L, 2L, 3L))
})

test_that("the fastest and the slowest trial of every cell are in a bin", {
  by <- rt_example[c("id", "condition")]
  out <- accuracy_by_rt(rt_example$rt, rt_example$response, bins = 5, .by = by)
  ref <- rt_describe(rt_example$rt, rt_example$response, .by = by, stats = NULL)

  per_cell <- aggregate(n_trials ~ id + condition, data = out, FUN = sum)
  per_cell <- per_cell[order(per_cell$id, per_cell$condition), ]
  expect_equal(per_cell$n_trials, ref$n_trials)
  expect_equal(sum(out$n_trials), sum(!is.na(rt_example$rt)))

  one <- accuracy_by_rt(rt_nine, resp_nine, bins = 3)
  expect_equal(one$lower[1L], min(rt_nine))
  expect_equal(one$upper[3L], max(rt_nine))
  expect_equal(sum(one$n_trials), 9L)
})

test_that("bin edges are cut within each cell", {
  rt <- c(
    seq(0.1, 1, by = 0.1),
    c(0.5, 0.6, 0.7, 0.8, 0.9, 1.0, 1.1, 1.2, 3, 4)
  )
  resp <- rep(c(1, 0), 10)
  cell_id <- rep(c("a", "b"), each = 10)
  out <- accuracy_by_rt(rt, resp, bins = 2, .by = cell_id)

  expect_equal(out$.group, c("a", "a", "b", "b"))
  expect_equal(out$lower, c(0.1, 0.55, 0.5, 0.95))
  expect_equal(out$upper, c(0.55, 1.0, 0.95, 4))
  # a pooled median of 0.75 would put seven trials of cell a in its first bin
  expect_equal(out$n_trials, c(5L, 5L, 5L, 5L))
})

test_that("tied times stay together and give the same table in any order", {
  out <- accuracy_by_rt(rt_ties, resp_ties, bins = 6)

  expect_equal(nrow(out), 5L)
  expect_equal(out$bin, 1:5)
  expect_equal(out$lower, c(0.3, 1.1 / 3, 0.5, 0.5 + 0.2 / 3, 0.7 + 0.2 / 6),
    tolerance = 1e-9
  )
  expect_equal(out$n_trials, c(4L, 1L, 3L, 2L, 2L))
  expect_equal(sum(out$n_trials), 12L)

  withr::local_seed(1)
  for (i in 1:5) {
    o <- sample(length(rt_ties))
    expect_identical(accuracy_by_rt(rt_ties[o], resp_ties[o], bins = 6), out)
  }
})

test_that("a cell with fewer trials than bins has empty bins as rows", {
  out <- accuracy_by_rt(c(0.4, 0.5, 0.9), c(1, 0, 1), bins = 10)

  expect_equal(nrow(out), 10L)
  expect_equal(sum(out$n_trials), 3L)
  expect_equal(sum(out$n_trials > 0L), 3L)
  empty <- out$n_trials == 0L
  expect_true(all(out$n_correct[empty] == 0L, out$n_error[empty] == 0L))
  expect_true(all(is.na(out$accuracy[empty]), is.na(out$median_rt[empty])))
  expect_false(anyNA(out$lower))
  expect_false(anyNA(out$upper))
})

test_that("one trial, identical times and an all-missing cell have one row", {
  one <- accuracy_by_rt(0.5, 1, bins = 4)
  expect_equal(nrow(one), 1L)
  expect_equal(c(one$lower, one$upper), c(0.5, 0.5))
  expect_equal(one$n_trials, 1L)
  expect_equal(one$accuracy, 1)

  same <- accuracy_by_rt(rep(0.5, 6), c(1, 1, 0, 0, 1, 1), bins = 3)
  expect_equal(nrow(same), 1L)
  expect_equal(same$lower, same$upper)
  expect_equal(same$n_trials, 6L)
  expect_equal(same$accuracy, 4 / 6)

  none <- accuracy_by_rt(c(NA_real_, NA_real_), c(1, 0), bins = 3)
  expect_equal(nrow(none), 1L)
  expect_true(is.na(none$bin))
  expect_equal(none$n_trials, 0L)
  expect_true(all(is.na(
    c(none$lower, none$upper, none$accuracy, none$median_rt)
  )))

  mixed <- accuracy_by_rt(
    c(0.4, 0.6, NA, NA), c(1, 0, 1, 1), bins = 2,
    .by = c("a", "a", "b", "b")
  )
  expect_equal(mixed$.group, c("a", "a", "b"))
  expect_equal(mixed$n_trials, c(1L, 1L, 0L))
})

test_that("a missing time is in no bin, a missing response in n_trials only", {
  rt <- c(0.1, 0.2, 0.3, 0.4, NA, 0.5)
  resp <- c(1, 0, NA, 1, 0, 1)
  out <- accuracy_by_rt(rt, resp, bins = 2)

  # edges from the five observed times 0.1, 0.2, 0.3, 0.4, 0.5: 0.1, 0.3, 0.5
  expect_equal(out$lower, c(0.1, 0.3))
  expect_equal(out$upper, c(0.3, 0.5))
  expect_equal(out$n_trials, c(2L, 3L))
  expect_equal(out$n_correct, c(1L, 2L))
  expect_equal(out$n_error, c(1L, 0L))
  expect_equal(out$accuracy, c(0.5, 1))
  expect_equal(out$median_rt, c(0.15, 0.4))
})

# --- cells -------------------------------------------------------------------

test_that("accuracy_by_rt() with .by equals the per-cell calls stacked", {
  by <- rt_example[c("id", "condition")]
  out <- accuracy_by_rt(rt_example$rt, rt_example$response, bins = 4, .by = by)

  stacked <- do.call(rbind, lapply(
    split(rt_example, rt_example[c("id", "condition")], drop = TRUE),
    function(d) {
      cbind(
        d[rep(1L, 4L), c("id", "condition")],
        accuracy_by_rt(d$rt, d$response, bins = 4)
      )
    }
  ))
  stacked <- stacked[order(stacked$id, stacked$condition, stacked$bin), ]
  rownames(stacked) <- NULL
  expect_equal(out[names(out)], stacked[names(out)], ignore_attr = TRUE)
  expect_equal(names(out)[1:2], c("id", "condition"))
})

test_that("keys follow rt_describe(), with a last block for missing keys", {
  rt <- c(0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1.0)
  resp <- c(1, 0, 1, 1, 0, 1, 1, 1)
  key <- c("b", "b", "a", "a", NA, NA, "a", "b")

  out <- accuracy_by_rt(rt, resp, bins = 2, .by = key)
  ref <- rt_describe(rt, resp, .by = key, stats = NULL)
  expect_equal(names(out)[1L], ".group")
  expect_equal(unique(out$.group), c("a", "b", NA))
  expect_equal(is.na(out$.group), c(rep(FALSE, 4L), TRUE, TRUE))
  expect_equal(
    tapply(out$n_trials, out$.group, sum, default = 0L)[c("a", "b")],
    tapply(ref$n_trials, ref$.group, sum)[c("a", "b")]
  )
  expect_equal(sum(out$n_trials[is.na(out$.group)]), 2L)
  # the two unkeyed trials form one cell: 0.7 and 0.8
  expect_equal(out$lower[is.na(out$.group)], c(0.7, 0.75))

  f <- factor(c("x", "x", "z", "z"), levels = c("x", "y", "z"))
  lev <- accuracy_by_rt(c(0.3, 0.4, 0.5, 0.6), c(1, 1, 0, 1), bins = 2, .by = f)
  expect_equal(as.character(unique(lev$.group)), c("x", "z"))

  expect_equal(
    names(accuracy_by_rt(rt, resp, bins = 2, .by = list(rt > 0.5, key)))[1:2],
    c(".group1", ".group2")
  )
})

test_that("accuracy_by_rt() in reframe() binds cells of unequal bins", {
  skip_if_not_installed("dplyr")
  d <- data.frame(
    g = rep(c("tied", "distinct"), each = 12),
    rt = c(rt_ties, seq(0.31, 0.64, by = 0.03)),
    response = rep(resp_ties, 2)
  )
  out <- dplyr::reframe(d,
    accuracy_by_rt(rt, response, bins = 6),
    .by = g
  )
  expect_equal(nrow(out), 5L + 6L)
  expect_equal(
    names(out),
    c("g", "bin", "lower", "upper", "n_trials", "n_correct", "n_error",
      "accuracy", "median_rt")
  )

  # reframe() keeps the order of first appearance, .by sorts the keys
  direct <- accuracy_by_rt(d$rt, d$response, bins = 6, .by = d["g"])
  out <- out[order(out$g, out$bin), ]
  expect_equal(out, direct, ignore_attr = TRUE)
  expect_identical(vapply(out, typeof, ""), vapply(direct, typeof, ""))
})

test_that("column names and types come from the arguments, not the data", {
  calls <- list(
    accuracy_by_rt(rt_nine, resp_nine, bins = 3),
    accuracy_by_rt(rt_nine, rep(1, 9), bins = 3),
    accuracy_by_rt(rt_ties, resp_ties, bins = 6),
    accuracy_by_rt(rep(0.5, 4), c(1, 0, 1, 1), bins = 6),
    accuracy_by_rt(c(NA_real_, NA_real_), c(1, 0), bins = 3)
  )
  for (out in calls[-1L]) {
    expect_identical(names(out), names(calls[[1L]]))
    expect_identical(vapply(out, typeof, ""), vapply(calls[[1L]], typeof, ""))
  }
  expect_identical(
    vapply(calls[[1L]], typeof, ""),
    c(
      bin = "integer", lower = "double", upper = "double",
      n_trials = "integer", n_correct = "integer", n_error = "integer",
      accuracy = "double", median_rt = "double"
    )
  )
  expect_identical(class(calls[[1L]]), "data.frame")
})

test_that("counts agree with rt_describe() over the reported edges", {
  d <- rt_example[rt_example$id == "p1" & rt_example$condition == "hard", ]
  out <- accuracy_by_rt(d$rt, d$response, bins = 5)
  edges <- c(out$lower, out$upper[nrow(out)])
  ref <- rt_describe(d$rt, d$response,
    .by = list(bin = cut(d$rt, edges, right = FALSE, include.lowest = TRUE)),
    stats = NULL
  )

  expect_equal(nrow(ref), 5L)
  expect_equal(ref$n_trials, out$n_trials)
  expect_equal(ref$n_correct, out$n_correct)
  expect_equal(ref$n_error, out$n_error)
  expect_equal(ref$accuracy, out$accuracy)
})

# --- arguments ---------------------------------------------------------------

test_that("accuracy_by_rt() refuses a bins outside 2 to 100 or not whole", {
  msg <- "'bins' must be a whole number from 2 to 100."
  for (bad in list(1, 2.5, "5", NA, c(2, 3), 101, 0, -3, NULL, NA_integer_)) {
    expect_error(
      accuracy_by_rt(rt_nine, resp_nine, bins = bad), msg,
      fixed = TRUE
    )
  }
  expect_error(accuracy_by_rt(rt_nine, resp_nine), "'bins'")
  expect_equal(nrow(accuracy_by_rt(rt_nine, resp_nine, bins = 3L)), 3L)
  expect_equal(
    accuracy_by_rt(rt_nine, resp_nine, bins = 3),
    accuracy_by_rt(rt_nine, resp_nine, bins = 3L)
  )
  expect_equal(nrow(accuracy_by_rt(rt_nine, resp_nine, bins = 100)), 100L)
})

test_that("accuracy_by_rt() requires a response, read as rt_describe() does", {
  expect_error(accuracy_by_rt(rt_nine, bins = 3), "'response'")
  expect_error(accuracy_by_rt(rt_nine, NULL, bins = 3), "'response'")
  expect_error(
    accuracy_by_rt(rt_nine, resp_nine[-1], bins = 3),
    "'response' must have the same length as 'rt'.",
    fixed = TRUE
  )
  expect_error(
    accuracy_by_rt(rt_nine, rep(2, 9), bins = 3), "must be coded 0/1"
  )
  coded <- c(
    "correct", "correct", "error", "correct", "error", "correct", "error",
    "correct", "correct"
  )
  expect_equal(
    accuracy_by_rt(rt_nine, coded, bins = 3),
    accuracy_by_rt(rt_nine, resp_nine, bins = 3)
  )
})

test_that("accuracy_by_rt() checks rt, response, bins, then .by", {
  expect_error(accuracy_by_rt("a", NULL, bins = 1), "'rt' must be a numeric")
  expect_error(accuracy_by_rt(numeric(0), 1, bins = 1), "'rt' has length 0")
  expect_error(accuracy_by_rt(rt_nine, NULL, bins = 1), "'response'")
  expect_error(
    accuracy_by_rt(rt_nine, resp_nine, bins = 1, .by = "a"),
    "'bins' must be"
  )
  expect_error(
    accuracy_by_rt(rt_nine, resp_nine, bins = 3, .by = c("a", "b")),
    "'\\.by'"
  )
})

test_that("a key named like a result column is refused", {
  expect_error(
    accuracy_by_rt(rt_nine, resp_nine, bins = 3, .by = list(bin = rep(1, 9))),
    "bin"
  )
})
