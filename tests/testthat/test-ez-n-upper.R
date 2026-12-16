# ez_ddm() with a count of upper-boundary responses instead of accuracy.

test_that("n_upper reproduces the published worked example", {
  out <- ez_ddm(0.723, 0.112, n_trials = 1000, n_upper = 802, s = 0.1)
  expect_equal(out$drift, 0.1, tolerance = 0.001)
  expect_equal(out$bound, 0.14, tolerance = 0.001)
  expect_equal(out$ndt, 0.3, tolerance = 0.001)
})

test_that("n_upper at the edges is corrected like accuracy 1, 0 and 0.5", {
  by_count <- ez_ddm(
    c(0.5, 0.6, 0.55), c(0.05, 0.06, 0.04),
    n_trials = 100, n_upper = c(100, 0, 50)
  )
  # accuracy written out: 1 - 1/200, 1/200, 0.5 + 1/200 are the shifted values
  by_accuracy <- ez_ddm(
    c(0.5, 0.6, 0.55), c(0.05, 0.06, 0.04),
    accuracy = c(1, 0, 0.5), n_trials = 100
  )
  expect_true(all(by_count$edge_corrected))
  expect_equal(by_count, by_accuracy)
})

test_that("exactly one of accuracy and n_upper is required", {
  expect_error(
    ez_ddm(0.7, 0.1, accuracy = 0.8, n_trials = 100, n_upper = 80),
    "Give either 'accuracy' or 'n_upper', not both.",
    fixed = TRUE
  )
  expect_error(
    ez_ddm(0.7, 0.1, n_trials = 100),
    "One of 'accuracy' and 'n_upper' is required.",
    fixed = TRUE
  )
  expect_error(
    ez_ddm(0.7, 0.1, NULL, 100),
    "One of 'accuracy' and 'n_upper' is required.",
    fixed = TRUE
  )
})

test_that("n_upper must be whole, non-negative and at most n_trials", {
  expect_error(
    ez_ddm(0.7, 0.1, n_trials = 100, n_upper = 2.5),
    "'n_upper' must be whole numbers of at least 0.",
    fixed = TRUE
  )
  expect_error(
    ez_ddm(0.7, 0.1, n_trials = 100, n_upper = -1),
    "'n_upper' must be whole numbers of at least 0.",
    fixed = TRUE
  )
  expect_error(
    ez_ddm(0.7, 0.1, n_trials = 100, n_upper = 101),
    "'n_upper' cannot exceed 'n_trials'.",
    fixed = TRUE
  )
})

test_that("a missing count gives a missing row, and a scalar count recycles", {
  out <- ez_ddm(c(0.7, 0.7), c(0.1, 0.1), n_trials = 100,
                n_upper = c(NA, 80))
  expect_true(all(is.na(out[1, c("drift", "bound", "ndt")])))
  expect_false(out$edge_corrected[1])
  expect_false(anyNA(out[2, c("drift", "bound", "ndt")]))

  out <- ez_ddm(c(0.7, 0.8), c(0.1, 0.1), n_trials = 100, n_upper = 80)
  expect_false(anyNA(out$drift))
})

test_that("positional calls bind as in 0.1.0", {
  expect_equal(
    ez_ddm(0.723, 0.112, 0.802, 100, 0.1),
    ez_ddm(0.723, 0.112, accuracy = 0.802, n_trials = 100, s = 0.1)
  )
})
