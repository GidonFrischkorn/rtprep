# Aggregation. Screening decides which trials survive; aggregation decides what
# the survivors are summarised as. The paper's argument depends on those failing
# differently, so they are tested apart.

summary_data <- function(n_core = 300, n_contam = 30, seed = 51) {
  d <- exg_contaminated(n_core, n_contam, seed = seed)
  d$correct <- c(rbinom(n_core, 1, 0.85), rbinom(n_contam, 1, 0.5))
  d[c("rt", "correct", "contaminant")]
}

# --- shape ------------------------------------------------------------------

test_that("rt_summary() returns one row with the documented 3par columns", {
  d <- summary_data()
  out <- rt_summary(d$rt, d$correct)

  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 1L)
  expect_equal(
    names(out),
    c("mean_rt", "var_rt", "n_upper", "n_trials", "contaminant_prop")
  )
  expect_type(out$mean_rt, "double")
  expect_type(out$n_upper, "integer")
  expect_type(out$n_trials, "integer")
  expect_equal(out$n_trials, nrow(d))
  expect_equal(out$n_upper, sum(d$correct))
})

test_that("rt_summary() returns the documented 4par columns", {
  d <- summary_data()
  out <- rt_summary(d$rt, d$correct, version = "4par")

  expect_equal(nrow(out), 1L)
  expect_equal(names(out), c(
    "mean_rt_upper", "mean_rt_lower", "var_rt_upper", "var_rt_lower",
    "n_upper", "n_trials", "contaminant_prop_upper", "contaminant_prop_lower"
  ))
  expect_equal(out$mean_rt_upper, mean(d$rt[d$correct == 1]))
  expect_equal(out$mean_rt_lower, mean(d$rt[d$correct == 0]))
})

test_that("rt_summary() works without a response, except for 4par", {
  d <- summary_data()
  out <- rt_summary(d$rt)

  expect_true(is.na(out$n_upper))
  expect_equal(out$mean_rt, mean(d$rt))
  expect_error(rt_summary(d$rt, version = "4par"), "requires 'response'")
})

# --- methods ----------------------------------------------------------------

test_that("method = 'simple' is the sample mean and variance", {
  d <- summary_data()
  out <- rt_summary(d$rt, d$correct, method = "simple")

  expect_equal(out$mean_rt, mean(d$rt))
  expect_equal(out$var_rt, var(d$rt))
  expect_true(is.na(out$contaminant_prop))
})

test_that("method = 'robust' is the median and a scaled spread", {
  d <- summary_data()

  iqr <- rt_summary(d$rt, d$correct, method = "robust")
  expect_equal(iqr$mean_rt, median(d$rt))
  expect_equal(iqr$var_rt, (IQR(d$rt) / 1.349)^2)

  m <- rt_summary(d$rt, d$correct, method = "robust", robust_scale = "mad")
  expect_equal(m$mean_rt, median(d$rt))
  expect_equal(m$var_rt, mad(d$rt)^2)
  expect_true(is.na(m$contaminant_prop))
})

test_that("method = 'mixture' reports the fitted core, not the sample", {
  d <- summary_data()
  out <- rt_summary(
    d$rt, d$correct,
    method = "mixture", distribution = "lognormal"
  )

  expect_false(is.na(out$contaminant_prop))
  expect_gt(out$contaminant_prop, 0)
  # the contaminants drag the sample mean down; the core should not follow
  expect_gt(out$mean_rt, mean(d$rt))
  expect_lt(abs(out$mean_rt - mean(d$rt[!d$contaminant])), 0.1)
})

test_that("the mixture moments are far less contamination-sensitive", {
  # Conditional on the fitted parameters, a trial the uniform component owns
  # contributes nothing to the reported moments. It does not follow that the
  # moments are invariant: adding contaminants changes the responsibilities, so
  # the fit itself moves. What has to hold is that it moves much less than the
  # sample mean does -- the residual shift is the identifiability limit this
  # package exists to measure, not a bug.
  withr::local_seed(53)
  core <- .rexgauss(400, 0.45, 0.05, 0.15)
  contaminated <- function(n, seed) {
    set.seed(seed)
    c(core, runif(n, 0.05, 0.10)) # well clear of the core
  }
  mixture_mean <- function(x) {
    suppressWarnings(rt_summary(x,
      method = "mixture", distribution = "lognormal", maxit = 500
    ))$mean_rt
  }

  few <- contaminated(10, 53)
  many <- contaminated(60, 54)

  mixture_shift <- abs(mixture_mean(few) - mixture_mean(many))
  sample_shift <- abs(mean(few) - mean(many))
  expect_gt(sample_shift / mixture_shift, 2)

  props <- vapply(list(few, many), function(x) {
    suppressWarnings(rt_summary(x,
      method = "mixture", distribution = "lognormal", maxit = 500
    ))$contaminant_prop
  }, numeric(1))
  expect_gt(props[2], props[1])
})

# --- weights ----------------------------------------------------------------

test_that("equal weights reproduce the unweighted moments", {
  d <- summary_data()
  out <- rt_summary(d$rt, d$correct, weights = rep(1, nrow(d)))

  expect_equal(out$mean_rt, mean(d$rt))
  expect_equal(out$var_rt, var(d$rt))
  # and the scale of the weights must not matter
  half <- rt_summary(d$rt, d$correct, weights = rep(0.5, nrow(d)))
  expect_equal(half$mean_rt, out$mean_rt)
  expect_equal(half$var_rt, out$var_rt)
})

test_that("zero weights drop trials exactly", {
  d <- summary_data()
  w <- as.numeric(!d$contaminant)
  weighted <- rt_summary(d$rt, d$correct, weights = w)
  clean <- rt_summary(d$rt[!d$contaminant], d$correct[!d$contaminant])

  expect_equal(weighted$mean_rt, clean$mean_rt)
  expect_equal(weighted$var_rt, clean$var_rt)
})

test_that("a probabilistic screen can feed aggregation directly", {
  d <- summary_data()
  scr <- rt_screen(d$rt, rule = rule_mixture("lognormal"))
  out <- rt_summary(d$rt, d$correct, weights = scr$.prob)

  # down-weighting the contaminants must move the mean towards the core
  expect_gt(out$mean_rt, mean(d$rt))
  expect_true(is.na(out$contaminant_prop))
})

test_that("weights only make sense alongside the simple moments", {
  withr::local_seed(166)
  d <- summary_data()
  w <- runif(nrow(d))

  only_simple <- "method = \"simple\""
  expect_error(
    rt_summary(d$rt, weights = w, method = "robust"), only_simple
  )
  expect_error(
    rt_summary(d$rt, weights = w, method = "mixture"), only_simple
  )
})

test_that("rt_summary() rejects malformed weights", {
  d <- summary_data()
  expect_error(rt_summary(d$rt, weights = c(1, 2)), "same length as")
  expect_error(rt_summary(d$rt, weights = rep(-1, nrow(d))), "non-negative")
  expect_error(rt_summary(d$rt, weights = rep(0, nrow(d))), "at least one")
  expect_error(
    rt_summary(d$rt, weights = c(Inf, rep(1, nrow(d) - 1))), "must be finite"
  )
})

test_that("a misspelled argument is an error, not a silent no-op", {
  withr::local_seed(189)
  # the dangerous case: `...` reaches the mixture fit only on the mixture
  # branch, so without a check a typo produces an unweighted summary quietly
  d <- summary_data()
  w <- runif(nrow(d))

  expect_error(rt_summary(d$rt, weigths = w), "Unknown argument")
  expect_error(rt_summary(d$rt, maxIT = 3), "Unknown argument")
  expect_error(
    rt_summary(d$rt, method = "mixture", maxIT = 3), "Unknown argument"
  )
})

test_that("the mixture controls get rule_mixture()'s validation", {
  d <- summary_data()
  bad_scalar <- "must be a single"
  expect_error(rt_summary(d$rt, method = "mixture", init = 1.5), bad_scalar)
  expect_error(rt_summary(d$rt, method = "mixture", maxit = -1), "whole number")
  expect_error(rt_summary(d$rt, method = "mixture", bound = 3), "length 2")
  expect_error(rt_summary(d$rt, method = "mixture", tol = 0), bad_scalar)
})

# --- min_trials and missingness ---------------------------------------------

test_that("too few trials gives NA moments but still counts them", {
  rt <- c(0.3, 0.4, 0.5)
  out <- rt_summary(rt, min_trials = 10)

  expect_true(is.na(out$mean_rt))
  expect_true(is.na(out$var_rt))
  expect_equal(out$n_trials, 3L)

  enough <- rt_summary(rt, min_trials = 3)
  expect_equal(enough$mean_rt, mean(rt))
})

test_that("4par lets one sparse boundary be NA without taking the other down", {
  withr::local_seed(57)
  rt <- .rexgauss(40, 0.45, 0.05, 0.15)
  correct <- c(rep(1, 37), rep(0, 3))
  out <- rt_summary(rt, correct, version = "4par", min_trials = 10)

  expect_false(is.na(out$mean_rt_upper))
  expect_true(is.na(out$mean_rt_lower))
  expect_equal(out$n_trials, 40L)
  expect_equal(out$n_upper, 37L)
})

test_that("a missing response belongs to neither boundary", {
  # indexing with a logical NA puts an NA into BOTH subsets, so one missing
  # response would otherwise take down the whole 4par summary
  withr::local_seed(59)
  rt <- .rexgauss(60, 0.45, 0.05, 0.15)
  correct <- rbinom(60, 1, 0.75)
  correct[c(5, 20)] <- NA

  out <- rt_summary(rt, correct, version = "4par")
  expect_false(is.na(out$mean_rt_upper))
  expect_false(is.na(out$mean_rt_lower))
  expect_equal(out$mean_rt_upper, mean(rt[which(correct == 1)]))
  expect_equal(out$mean_rt_lower, mean(rt[which(correct == 0)]))

  # and the same holds once weights are in play
  weighted <- rt_summary(rt, correct, version = "4par", weights = rep(1, 60))
  expect_equal(weighted$mean_rt_upper, out$mean_rt_upper)
  expect_equal(weighted$var_rt_upper, out$var_rt_upper)
})

test_that("min_trials counts information, not rows", {
  # two trials at weight 1 among 98 at weight 0 is two trials' worth of
  # information; reporting a variance from it is the failure min_trials exists
  # to prevent
  withr::local_seed(60)
  rt <- .rexgauss(100, 0.45, 0.05, 0.15)
  w <- c(1, 1, rep(0, 98))

  out <- rt_summary(rt, weights = w, min_trials = 10)
  expect_true(is.na(out$mean_rt))
  expect_true(is.na(out$var_rt))
  expect_equal(out$n_trials, 100L)

  # Kish's effective n, so a broad shallow down-weighting still counts
  expect_false(is.na(rt_summary(rt, weights = rep(0.2, 100))$mean_rt))
  # equal weights of 0.5 on 40 trials are an effective n of exactly 40
  x40 <- seq(0.4, 0.8, length.out = 40)
  expect_false(is.na(
    rt_summary(x40, weights = rep(0.5, 40), min_trials = 40)$mean_rt
  ))
  expect_true(is.na(
    rt_summary(x40, weights = rep(0.5, 40), min_trials = 41)$mean_rt
  ))
})

test_that("weighted moments match a hand computation under unequal weights", {
  x <- c(0.30, 0.40, 0.50, 0.60, 0.70)
  w <- c(0.1, 0.2, 0.4, 0.8, 1.0)
  out <- rt_summary(x, weights = w, min_trials = 2)

  mu <- sum(w * x) / sum(w)
  denom <- sum(w) - sum(w^2) / sum(w)
  expect_equal(out$mean_rt, mu)
  expect_equal(out$var_rt, sum(w * (x - mu)^2) / denom)
})

test_that("missing response times are dropped before anything else", {
  d <- summary_data()
  rt <- c(d$rt, NA, NA)
  correct <- c(d$correct, 1, 0)
  out <- rt_summary(rt, correct)

  expect_equal(out$n_trials, nrow(d))
  expect_equal(out$mean_rt, mean(d$rt))
})

test_that("rt_summary() rejects what no summary could be made of", {
  expect_error(rt_summary("a"), "must be a numeric vector")
  expect_error(rt_summary(numeric(0)), "has length 0")
  expect_error(rt_summary(c(0.3, 0)), "Non-positive")
  expect_error(rt_summary(c(0.3, 0.4), response = 1), "same length as")
  expect_error(rt_summary(c(0.3, 0.4), min_trials = 0), "must be a single")
})

test_that("rt_summary() warns when the mixture's bounds leave trials outside", {
  withr::local_seed(2)
  x <- stats::rlnorm(200, -0.6, 0.4)
  expect_warning(
    rt_summary(x, method = "mixture", distribution = "lognormal",
               bound = c(0.1, 0.6)),
    "Contaminant bounds exclude observed trials in 1 group\\(s\\)"
  )
  # bounds that cover every trial leave nothing to say
  expect_no_warning(
    rt_summary(x, method = "mixture", distribution = "lognormal",
               bound = c(0.01, 20))
  )
  # no mixture, no bounds
  expect_no_warning(rt_summary(x, method = "simple", bound = c(0.1, 0.6)))
})

test_that("rt_summary() reports the bounds once per call, whatever the cells", {
  withr::local_seed(3)
  id <- rep(1:4, each = 60)
  x <- stats::rlnorm(240, -0.6, 0.4)
  hits <- function(...) {
    msgs <- character(0)
    withCallingHandlers(
      rt_summary(x, method = "mixture", distribution = "lognormal",
                 bound = c(0.1, 0.6), ...),
      warning = function(w) {
        msgs <<- c(msgs, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    grep("exclude observed trials", msgs, value = TRUE)
  }
  expect_length(hits(.by = id), 1L)
  expect_match(hits(.by = id), "in 4 group\\(s\\)")
  # the two halves of a 4par summary share one pooled bound
  resp <- stats::rbinom(240, 1, 0.8)
  msgs <- character(0)
  withCallingHandlers(
    rt_summary(x, resp, version = "4par", method = "mixture",
               distribution = "lognormal", bound = c(0.1, 0.6)),
    warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(grep("exclude observed trials", msgs), 1L)
})

test_that("a failed mixture fit falls back to robust moments and says so", {
  rt <- c(0.30, 0.32, 0.34, 0.36, 0.38, 0.40, 0.42, 0.44, 0.46, 0.48)
  expect_warning(
    out <- rt_summary(rt, method = "mixture", maxit = 1),
    "did not converge"
  )
  robust <- rt_summary(rt, method = "robust")
  expect_equal(out$mean_rt, robust$mean_rt)
  expect_equal(out$var_rt, robust$var_rt)
  expect_true(is.na(out$contaminant_prop))
})

# --- adjust_accuracy --------------------------------------------------------

test_that("adjust_accuracy() returns coherent integer counts", {
  withr::local_seed(61)
  for (i in 1:50) {
    out <- adjust_accuracy(n_upper = 80, n_trials = 100, contaminant_prop = 0.1)
    expect_equal(names(out), c("n_upper_adj", "n_trials_adj"))
    expect_type(out$n_upper_adj, "integer")
    expect_type(out$n_trials_adj, "integer")
    expect_gte(out$n_upper_adj, 0L)
    expect_lte(out$n_upper_adj, out$n_trials_adj)
    expect_lte(out$n_trials_adj, 100L)
  }
})

test_that("adjust_accuracy() removes the right counts on average", {
  withr::local_seed(62)
  draws <- vapply(1:4000, function(i) {
    unlist(adjust_accuracy(80, 100, 0.1))
  }, numeric(2))

  # expected trials remaining: 100 minus a tenth of them
  expect_equal(mean(draws["n_trials_adj", ]), 90, tolerance = 0.004)
  # expected correct remaining: 80, less the contaminants that guessed right
  expect_equal(mean(draws["n_upper_adj", ]), 75, tolerance = 0.004)

  # and guess_rate has to move that second number
  withr::local_seed(63)
  high <- mean(vapply(1:4000, function(i) {
    adjust_accuracy(80, 100, 0.1, guess_rate = 1)$n_upper_adj
  }, integer(1)))
  expect_equal(high, 70, tolerance = 0.006)
})

test_that("adjust_accuracy() leaves the counts alone when there is nothing", {
  expect_equal(adjust_accuracy(80, 100, NA)$n_trials_adj, 100L)
  expect_equal(adjust_accuracy(80, 100, NA)$n_upper_adj, 80L)
  expect_equal(adjust_accuracy(80, 100, 0)$n_trials_adj, 100L)
  expect_equal(adjust_accuracy(80, 100, -0.1)$n_trials_adj, 100L)
})

test_that("adjust_accuracy() validates its inputs", {
  expect_errors_table(c(
    'adjust_accuracy("a", 100, 0.1)' = "whole number",
    "adjust_accuracy(80, 100, 0.1, guess_rate = 1.5)" = "must be a single",
    "adjust_accuracy(80, 100, 0.1, guess_rate = -1)" = "must be a single",
    "adjust_accuracy(120, 100, 0.1)" = "cannot exceed",
    "adjust_accuracy(80.5, 100.7, 0.1)" = "whole number",
    "adjust_accuracy(80, 100, 1.5)" = "cannot exceed 1",
    'adjust_accuracy(80, 100, "0.1")' = "must be numeric",
    "adjust_accuracy(c(80, 120), 100, 0.1)" = "cannot exceed"
  ))
  # counts must be whole numbers, and a proportion must be in [0, 1]
  # one bad row is enough
})

test_that("adjust_accuracy() vectorises over rows, one draw per row", {
  # the idiom bmm's vignette teaches: a summary table with one row per cell
  tbl <- data.frame(
    n_upper = c(80L, 45L, 95L), n_trials = c(100L, 50L, 100L),
    contaminant_prop = c(0.1, 0.2, 0.05)
  )
  withr::local_seed(64)
  out <- adjust_accuracy(tbl$n_upper, tbl$n_trials, tbl$contaminant_prop)

  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 3L)
  expect_equal(names(out), c("n_upper_adj", "n_trials_adj"))
  expect_type(out$n_upper_adj, "integer")
  expect_type(out$n_trials_adj, "integer")
  expect_true(all(out$n_trials_adj <= tbl$n_trials))
  expect_true(all(out$n_upper_adj >= 0L & out$n_upper_adj <= out$n_trials_adj))

  # the same rows are adjusted independently: over many draws each row's mean
  # removal matches its own proportion
  withr::local_seed(65)
  draws <- vapply(1:3000, function(i) {
    adj <- adjust_accuracy(tbl$n_upper, tbl$n_trials, tbl$contaminant_prop)
    adj$n_trials_adj
  }, integer(3))
  expect_equal(rowMeans(draws), c(90, 40, 95), tolerance = 0.005)
})

test_that("adjust_accuracy() recycles scalars against vectors", {
  withr::local_seed(66)
  out <- adjust_accuracy(c(80, 40), 100, 0.1)
  expect_equal(nrow(out), 2L)
  expect_true(all(out$n_trials_adj <= 100L))

  # a fractional recycle is a mistake worth saying out loud, as in ez_ddm()
  expect_warning(
    adjust_accuracy(c(80, 40, 60), c(100, 100), 0.1), "not a multiple"
  )
})

test_that("adjust_accuracy() leaves rows with nothing to adjust alone", {
  withr::local_seed(67)
  out <- adjust_accuracy(
    n_upper = c(80L, 80L, 80L, 80L), n_trials = 100L,
    contaminant_prop = c(0.3, NA, 0, -0.1)
  )
  expect_equal(out$n_trials_adj[2:4], rep(100L, 3))
  expect_equal(out$n_upper_adj[2:4], rep(80L, 3))
  expect_lt(out$n_trials_adj[1], 100L)

  # a missing count gives a missing answer rather than an error, so the
  # function survives a summary table with an empty cell
  na_row <- adjust_accuracy(c(80L, NA), c(100L, 100L), 0.1)
  expect_equal(na_row$n_upper_adj[2], NA_integer_)
  expect_equal(na_row$n_trials_adj[2], NA_integer_)
  expect_false(is.na(na_row$n_trials_adj[1]))
})

test_that("the length-1 path draws exactly as bmm does", {
  # the equivalence test needs bmm installed; this pins the same contract
  # without it. bmm draws rbinom(1, n_trials, prop) then rbinom(1, n_contam,
  # guess_rate), in that order, and nothing when there is nothing to adjust.
  withr::local_seed(68)
  out <- adjust_accuracy(80, 100, 0.15, guess_rate = 0.5)
  withr::local_seed(68)
  n_contam <- rbinom(1, 100, 0.15)
  n_contam_upper <- rbinom(1, n_contam, 0.5)
  expect_equal(out$n_trials_adj, 100L - n_contam)
  expect_equal(out$n_upper_adj, 80L - n_contam_upper)

  # rows that need no adjustment must not consume the stream either
  withr::local_seed(69)
  adjust_accuracy(80, 100, NA)
  after_na <- runif(1)
  withr::local_seed(69)
  expect_equal(after_na, runif(1))
})

# --- ez_ddm -----------------------------------------------------------------

test_that("ez_ddm() reproduces the Wagenmakers et al. (2007) example", {
  # their Pc = .802, VRT = .112, MRT = .723 with s = 0.1 was generated from
  # drift = .1, bound = .14, ndt = .3
  out <- ez_ddm(
    mean_rt = 0.723, var_rt = 0.112, accuracy = 0.802,
    n_trials = 100, s = 0.1
  )

  expect_equal(names(out), c("drift", "bound", "ndt", "edge_corrected"))
  expect_equal(out$drift, 0.1, tolerance = 0.001)
  expect_equal(out$bound, 0.14, tolerance = 0.001)
  expect_equal(out$ndt, 0.3, tolerance = 0.001)
})

# forward EZ moments, so the inversion can be checked against something other
# than itself
ez_forward <- function(drift, bound, ndt, s = 1) {
  y <- -bound * drift / s^2
  e <- exp(y)
  list(
    accuracy = 1 / (1 + e),
    mean_rt = ndt + (bound / (2 * drift)) * ((1 - e) / (1 + e)),
    var_rt = ((bound * s^2) / (2 * drift^3)) *
      (2 * y * e - exp(2 * y) + 1) / ((e + 1)^2)
  )
}

test_that("ez_ddm() inverts the forward equations exactly", {
  for (s in c(1, 0.1)) {
    for (par in list(c(1.2, 1.5, 0.30), c(0.6, 2.0, 0.25), c(2.5, 1.0, 0.40))) {
      p <- par * c(s, s, 1) # drift and bound scale with s, ndt does not
      m <- ez_forward(p[1], p[2], p[3], s = s)
      out <- ez_ddm(m$mean_rt, m$var_rt, m$accuracy, n_trials = 1000, s = s)

      expect_equal(out$drift, p[1], tolerance = 1e-6)
      expect_equal(out$bound, p[2], tolerance = 1e-6)
      expect_equal(out$ndt, p[3], tolerance = 1e-6)
    }
  }
})

test_that("s is a units convention: drift and bound scale, ndt does not", {
  m <- ez_forward(1.2, 1.5, 0.3, s = 1)
  at_1 <- ez_ddm(m$mean_rt, m$var_rt, m$accuracy, 1000, s = 1)
  at_01 <- ez_ddm(m$mean_rt, m$var_rt, m$accuracy, 1000, s = 0.1)

  expect_equal(at_01$drift, at_1$drift * 0.1)
  expect_equal(at_01$bound, at_1$bound * 0.1)
  expect_equal(at_01$ndt, at_1$ndt)
})

test_that("ez_ddm() vectorises and recycles", {
  out <- ez_ddm(
    mean_rt = c(0.7, 0.8, 0.9), var_rt = 0.1,
    accuracy = c(0.8, 0.75, 0.7), n_trials = 100
  )
  expect_equal(nrow(out), 3L)
  expect_true(all(out$drift > 0))
  # slower and less accurate should not give a higher drift
  expect_false(is.unsorted(rev(out$drift)))
})

test_that("accuracy below chance gives a negative drift", {
  out <- ez_ddm(0.7, 0.1, 0.3, n_trials = 100)
  expect_lt(out$drift, 0)
  expect_gt(out$bound, 0)
})

test_that("ez_ddm() applies the published edge correction", {
  n <- 50
  out <- ez_ddm(
    mean_rt = rep(0.7, 4), var_rt = rep(0.1, 4),
    accuracy = c(1, 0, 0.5, 0.8), n_trials = n
  )

  expect_true(all(is.finite(out$drift)))
  expect_equal(out$edge_corrected, c(TRUE, TRUE, TRUE, FALSE))
  expect_type(out$edge_corrected, "logical")
  # a column survives what an attribute does not: subsetting and binding
  expect_null(attr(out, "edge_corrected"))
  expect_equal(rbind(out, out)$edge_corrected, rep(out$edge_corrected, 2))
  expect_equal(out[2:3, ]$edge_corrected, c(TRUE, TRUE))

  # each corrected value must equal the uncorrected fit at the shifted accuracy
  expect_equal(out$drift[1], ez_ddm(0.7, 0.1, 1 - 1 / (2 * n), n)$drift)
  expect_equal(out$drift[2], ez_ddm(0.7, 0.1, 1 / (2 * n), n)$drift)
  expect_equal(out$drift[3], ez_ddm(0.7, 0.1, 0.5 + 1 / (2 * n), n)$drift)
})

test_that("ez_ddm() returns NA where the inputs carry no information", {
  out <- ez_ddm(
    mean_rt = c(0.7, 0.7, NA, 0.7, 0.7), var_rt = c(0, -1, 0.1, 0.1, 0.1),
    accuracy = c(0.8, 0.8, 0.8, NA, 0.8), n_trials = c(100, 100, 100, 100, NA)
  )
  expect_true(all(is.na(out$drift)))
  expect_true(all(is.na(out$bound)))
  expect_true(all(is.na(out$ndt)))
})

test_that("ez_ddm() handles degenerate lengths without inventing rows", {
  empty <- ez_ddm(numeric(0), 0.1, 0.8, 100)
  expect_equal(nrow(empty), 0L)
  expect_equal(names(empty), c("drift", "bound", "ndt", "edge_corrected"))
  expect_type(empty$edge_corrected, "logical")

  # a fractional recycle is a mistake worth saying out loud
  expect_warning(
    ez_ddm(c(0.7, 0.8), 0.1, c(0.8, 0.75, 0.7), 100), "not a multiple"
  )
})

test_that("ez_ddm() cannot correct an edge with a single trial", {
  # 0 and 1 both land on 0.5 at n = 1, where the equations break down anyway
  out <- ez_ddm(0.7, 0.1, c(1, 0, 0.5), n_trials = 1)
  expect_true(all(is.na(out$drift)))
  expect_equal(out$edge_corrected, c(TRUE, TRUE, TRUE))

  expect_false(is.na(ez_ddm(0.7, 0.1, 1, n_trials = 2)$drift))

  # NA exactly, not NaN from the equations breaking down at accuracy 0.5.
  # This pins the documented result.
  for (acc in c(1, 0, 0.5)) {
    out <- ez_ddm(0.7, 0.1, acc, n_trials = 1)
    expect_identical(out$drift, NA_real_)
    expect_identical(out$bound, NA_real_)
    expect_identical(out$ndt, NA_real_)
  }
})

test_that("ez_ddm() takes a missing input of any type as missing", {
  expect_equal(nrow(ez_ddm(NA, 0.1, 0.8, 100)), 1L)
  for (na in list(NA, NA_integer_, NA_character_, NA_real_)) {
    for (position in 1:4) {
      args <- list(0.7, 0.1, 0.8, 100)
      args[[position]] <- na
      out <- do.call(ez_ddm, args)
      expect_identical(out$drift, NA_real_)
      expect_identical(out$bound, NA_real_)
      expect_identical(out$ndt, NA_real_)
    }
  }
  # beside rows that can be computed, the missing one stays a row
  out <- ez_ddm(c(0.7, NA), 0.1, 0.8, 100)
  expect_equal(nrow(out), 2L)
  expect_false(is.na(out$drift[1]))
  expect_true(is.na(out$drift[2]))
  # text that is not missing is still not a number
  expect_error(ez_ddm(0.7, 0.1, 0.8, "100"), "must be numeric")
  expect_error(ez_ddm(TRUE, 0.1, 0.8, 100), "must be numeric")
})

test_that("ez_ddm() returns NA for a variance that is not finite", {
  out <- ez_ddm(0.7, c(Inf, NaN, 0.1), 0.8, 100)
  expect_identical(out$drift[1:2], rep(NA_real_, 2))
  expect_identical(out$bound[1:2], rep(NA_real_, 2))
  expect_identical(out$ndt[1:2], rep(NA_real_, 2))
  expect_false(is.na(out$drift[3]))
})

test_that("ez_ddm() validates its inputs", {
  expect_errors_table(c(
    "ez_ddm(0.7, 0.1, 1.5, 100)" = "between 0 and 1",
    "ez_ddm(0.7, 0.1, -0.1, 100)" = "between 0 and 1",
    "ez_ddm(0.7, 0.1, 0.8, 0)" = "at least 1",
    "ez_ddm(0.7, 0.1, 0.8, 100, s = 0)" = "must be a single",
    'ez_ddm(0.7, 0.1, 0.8, "100")' = "must be numeric",
    'ez_ddm("a", 0.1, 0.8, 100)' = "must be numeric"
  ))
})

test_that("rt_summary() output feeds ez_ddm() directly", {
  d <- summary_data()
  s <- rt_summary(d$rt, d$correct)
  out <- ez_ddm(s$mean_rt, s$var_rt, s$n_upper / s$n_trials, s$n_trials)

  expect_equal(nrow(out), 1L)
  expect_true(all(is.finite(unlist(out))))
})

# --- trimmed and Winsorized aggregation -------------------------------------

test_that("the trimmed mean is base R's, to the order statistic", {
  withr::local_seed(401)
  x <- stats::rlnorm(300, log(0.5), 0.4)
  for (trim in c(0, 0.05, 0.1, 0.2)) {
    expect_equal(
      rt_summary(x, method = "trimmed", trim = trim)$mean_rt,
      mean(x, trim = trim)
    )
  }
})

test_that("the Winsorized mean pulls the extremes in rather than dropping them", {
  x <- c(0.1, rep(0.5, 8), 5)
  w <- rt_summary(x, method = "winsorized", trim = 0.1, min_trials = 5)
  # floor(10 * 0.1) = 1 from each end, replaced by the nearest survivor
  expect_equal(w$mean_rt, mean(c(0.5, rep(0.5, 8), 0.5)))
  expect_equal(w$var_rt, 0)
})

test_that("the trimmed variance estimates the distribution's, not the mean's", {
  # the divisor is the thing being tested: (1 - 2 * trim)^2 would come back
  # about 6% high at trim = 0.1 and 14% high at trim = 0.2
  withr::local_seed(402)
  sigma <- 0.15
  # centred well away from zero: .check_rt() rejects a non-positive draw, and
  # truncating the sample would bias the very quantity under test
  for (trim in c(0.1, 0.2)) {
    v <- vapply(1:400, function(i) {
      rt_summary(
        stats::rnorm(300, 1.5, sigma),
        method = "trimmed", trim = trim
      )$var_rt
    }, numeric(1))
    expect_equal(mean(v), sigma^2, tolerance = 0.03)
  }
})

test_that("trimming and Winsorizing share a variance and differ in location", {
  withr::local_seed(403)
  x <- stats::rlnorm(200, log(0.5), 0.5)
  tr <- rt_summary(x, method = "trimmed", trim = 0.1)
  wi <- rt_summary(x, method = "winsorized", trim = 0.1)
  expect_equal(tr$var_rt, wi$var_rt)
  expect_false(isTRUE(all.equal(tr$mean_rt, wi$mean_rt)))
})

test_that("trim = 0 is the untrimmed answer", {
  withr::local_seed(404)
  x <- stats::rlnorm(200, log(0.5), 0.4)
  expect_equal(
    rt_summary(x, method = "trimmed", trim = 0)[c("mean_rt", "var_rt")],
    rt_summary(x, method = "simple")[c("mean_rt", "var_rt")]
  )
})

test_that("the trimmed methods report no contaminant proportion", {
  withr::local_seed(405)
  x <- stats::rlnorm(200, log(0.5), 0.4)
  expect_true(is.na(rt_summary(x, method = "trimmed")$contaminant_prop))
  expect_true(is.na(rt_summary(x, method = "winsorized")$contaminant_prop))
})

test_that("weights are refused for the trimmed methods too", {
  withr::local_seed(406)
  x <- stats::rlnorm(50, log(0.5), 0.4)
  expect_error(
    rt_summary(x, method = "trimmed", weights = rep(1, 50)),
    "simple"
  )
  expect_error(rt_summary(x, method = "winsorized", weights = rep(1, 50)), "simple")
  expect_error(rt_summary(x, method = "trimmed", trim = 0.5), "must be a single number")
})

test_that("4par trims within each response boundary", {
  withr::local_seed(407)
  x <- stats::rlnorm(300, log(0.5), 0.4)
  resp <- stats::rbinom(300, 1, 0.8)
  out <- rt_summary(x, resp, method = "trimmed", version = "4par")
  expect_equal(out$mean_rt_upper, mean(x[resp == 1], trim = 0.1))
  expect_equal(out$mean_rt_lower, mean(x[resp == 0], trim = 0.1))
})

# --- .by --------------------------------------------------------------------
# One row per cell of `.by`, each the call on that cell's trials. Expected
# values are arithmetic on the literals below, not rt_summary() of the same
# trials.

by_cell <- c("A", "A", "A", "A", "A", "A", "B", "B", "B")
by_half <- c(1, 1, 2, 2, 1, 2, 1, 2, 2)
by_rt <- c(0.40, 0.50, 0.60, 1.30, 0.30, 0.50, 0.45, 0.55, 0.80)
by_correct <- c(1, 1, 1, 1, 0, 0, 1, 1, 1)

test_that("rt_summary(.by = ) returns keys and the documented 3par columns", {
  out <- rt_summary(by_rt, by_correct, .by = by_cell, min_trials = 2)

  expect_identical(class(out), "data.frame")
  expect_equal(nrow(out), 2L)
  expect_equal(
    names(out),
    c(".group", "mean_rt", "var_rt", "n_upper", "n_trials", "contaminant_prop")
  )
  expect_type(out$mean_rt, "double")
  expect_type(out$var_rt, "double")
  expect_type(out$contaminant_prop, "double")
  expect_type(out$n_upper, "integer")
  expect_type(out$n_trials, "integer")
  expect_equal(out$.group, c("A", "B"))
  expect_equal(out$mean_rt, c(3.6 / 6, 1.8 / 3))
  expect_equal(out$var_rt, c(0.64 / 5, 0.065 / 2))
  expect_equal(out$n_upper, c(4L, 3L))
  expect_equal(out$n_trials, c(6L, 3L))
  expect_equal(out$contaminant_prop, c(NA_real_, NA_real_))
})

test_that("rt_summary(.by = ) returns the documented 4par columns", {
  out <- rt_summary(by_rt, by_correct,
    version = "4par", .by = by_cell, min_trials = 2
  )

  expect_equal(
    names(out),
    c(
      ".group", "mean_rt_upper", "mean_rt_lower", "var_rt_upper",
      "var_rt_lower", "n_upper", "n_trials", "contaminant_prop_upper",
      "contaminant_prop_lower"
    )
  )
  expect_equal(out$mean_rt_upper, c(0.7, 0.6))
  expect_equal(out$mean_rt_lower, c(0.4, NA_real_))
  expect_equal(out$var_rt_upper, c(0.5 / 3, 0.065 / 2))
  expect_equal(out$var_rt_lower, c(0.02, NA_real_))
  expect_equal(out$n_upper, c(4L, 3L))
  expect_equal(out$n_trials, c(6L, 3L))
  expect_type(out$n_upper, "integer")
})

test_that("rt_summary(.by = ) computes a non-default method per cell", {
  out <- rt_summary(by_rt, by_correct,
    method = "robust", .by = by_cell, min_trials = 2
  )
  expect_equal(out$mean_rt, c(0.5, 0.55))
  expect_equal(out$var_rt, c((0.15 / 1.349)^2, (0.175 / 1.349)^2))

  mad_out <- rt_summary(by_rt, by_correct,
    method = "robust", robust_scale = "mad", .by = by_cell, min_trials = 2
  )
  expect_equal(mad_out$var_rt[1], (1.4826 * 0.1)^2)
})

test_that("rt_summary(.by = ) without response leaves n_upper NA", {
  out <- rt_summary(by_rt, .by = by_cell, min_trials = 2)
  expect_identical(out$n_upper, c(NA_integer_, NA_integer_))
  expect_equal(out$mean_rt, c(3.6 / 6, 1.8 / 3))
  expect_equal(out$n_trials, c(6L, 3L))
})

test_that("rt_summary(.by = ) applies min_trials within each cell", {
  out <- rt_summary(by_rt, by_correct, .by = by_cell, min_trials = 4)
  expect_equal(out$mean_rt, c(3.6 / 6, NA_real_))
  expect_equal(out$var_rt, c(0.64 / 5, NA_real_))
  expect_equal(out$n_trials, c(6L, 3L))
  expect_equal(out$n_upper, c(4L, 3L))
})

test_that("rt_summary(.by = ) takes weights per cell and counts every trial", {
  out <- rt_summary(by_rt, by_correct,
    weights = c(1, 1, 1, 0, 0, 1, 1, 1, 1), .by = by_cell, min_trials = 2
  )
  expect_equal(out$mean_rt, c(0.5, 1.8 / 3))
  expect_equal(out$var_rt, c(0.02 / 3, 0.065 / 2))
  expect_equal(out$n_upper, c(4L, 3L))
  expect_equal(out$n_trials, c(6L, 3L))
})

test_that("a cell whose weights are all zero gives NA moments, not an error", {
  out <- rt_summary(by_rt, by_correct,
    weights = c(1, 1, 1, 1, 1, 1, 0, 0, 0), .by = by_cell, min_trials = 2
  )
  expect_equal(out$mean_rt, c(3.6 / 6, NA_real_))
  expect_equal(out$var_rt, c(0.64 / 5, NA_real_))
  expect_equal(out$n_upper, c(4L, 3L))
  expect_equal(out$n_trials, c(6L, 3L))

  msg <- "'weights' must include at least one positive value."
  expect_error(
    rt_summary(
      by_rt[7:9], by_correct[7:9],
      weights = c(0, 0, 0), min_trials = 2
    ),
    msg,
    fixed = TRUE
  )
  expect_error(
    rt_summary(by_rt, by_correct, weights = rep(0, 9), .by = by_cell),
    msg,
    fixed = TRUE
  )
})

test_that("trials with a missing key form one last row, without a warning", {
  key <- by_cell
  key[c(1, 7)] <- NA
  expect_no_warning(
    out <- rt_summary(by_rt, by_correct, .by = key, min_trials = 2)
  )
  expect_equal(nrow(out), 3L)
  expect_equal(out$.group, c("A", "B", NA))
  expect_equal(out$mean_rt, c(0.64, 0.675, 0.425))
  expect_equal(out$var_rt, c(0.148, 0.03125, 0.00125))
  expect_equal(out$n_upper, c(3L, 2L, 2L))
  expect_equal(out$n_trials, c(5L, 2L, 2L))
  expect_equal(sum(out$n_trials), 9L)
})

test_that("rt_summary(.by = ) takes a list and a data frame of keys", {
  as_list <- rt_summary(by_rt, by_correct,
    .by = list(by_cell, by_half), min_trials = 1
  )
  expect_equal(names(as_list)[1:2], c(".group1", ".group2"))
  expect_equal(nrow(as_list), 4L)
  expect_equal(as_list$.group1, c("A", "A", "B", "B"))
  expect_equal(as_list$.group2, c(1, 2, 1, 2))
  expect_equal(as_list$mean_rt, c(0.4, 0.8, 0.45, 0.675))
  expect_equal(as_list$var_rt, c(0.01, 0.19, NA, 0.03125))
  expect_equal(as_list$n_trials, c(3L, 3L, 1L, 2L))
  expect_equal(as_list$n_upper, c(2L, 2L, 1L, 2L))

  cell <- by_cell
  half <- by_half
  as_frame <- rt_summary(by_rt, by_correct,
    .by = data.frame(cell, half), min_trials = 1
  )
  expect_equal(names(as_frame)[1:2], c("cell", "half"))
  expect_equal(as_frame$mean_rt, as_list$mean_rt)
})

test_that("rt_summary(.by = ) names unnamed keys .group and .group1", {
  expect_equal(
    names(rt_summary(by_rt, .by = by_cell, min_trials = 2))[1],
    ".group"
  )
  expect_equal(
    names(rt_summary(by_rt, .by = list(by_cell), min_trials = 2))[1],
    ".group1"
  )
})

test_that("rows follow factor levels, and a level without trials has no row", {
  key <- factor(by_cell, levels = c("B", "A", "C"))
  out <- rt_summary(by_rt, by_correct, .by = key, min_trials = 2)
  expect_equal(nrow(out), 2L)
  expect_equal(as.character(out$.group), c("B", "A"))
  expect_equal(levels(out$.group), c("B", "A", "C"))
  expect_equal(out$n_trials, c(3L, 6L))
})

test_that("a numeric key keeps its type and sorts numerically", {
  key <- c(10, 10, 10, 10, 10, 10, 2, 2, 2)
  out <- rt_summary(by_rt, by_correct, .by = key, min_trials = 2)
  expect_type(out$.group, "double")
  expect_equal(out$.group, c(2, 10))
  expect_equal(out$n_trials, c(3L, 6L))
})

test_that("a cell without a response time has a row with NA moments", {
  rt <- by_rt
  rt[7:9] <- NA
  out <- rt_summary(rt, by_correct, .by = by_cell, min_trials = 2)
  expect_equal(nrow(out), 2L)
  expect_identical(out$n_trials, c(6L, 0L))
  expect_identical(out$n_upper, c(4L, 0L))
  expect_identical(out$mean_rt[2], NA_real_)
  expect_identical(out$var_rt[2], NA_real_)
  expect_equal(out$mean_rt[1], 3.6 / 6)
})

test_that("rt_summary(.by = ) refuses key names that clash", {
  cell <- by_cell
  expect_error(
    rt_summary(by_rt, by_correct, .by = data.frame(n_trials = cell)),
    "n_trials"
  )
  expect_error(
    rt_summary(by_rt, by_correct, .by = list(a = cell, a = cell)),
    "'a'"
  )
  expect_error(
    rt_summary(by_rt, by_correct,
      version = "4par", .by = data.frame(mean_rt_upper = cell)
    ),
    "mean_rt_upper"
  )
  expect_no_error(
    rt_summary(by_rt, by_correct,
      version = "4par", .by = data.frame(mean_rt = cell), min_trials = 2
    )
  )
})

test_that("rt_summary(.by = ) errors on a .by of the wrong shape", {
  expect_error(
    rt_summary(by_rt, by_correct, .by = list()),
    "at least one grouping component"
  )
  expect_error(
    rt_summary(by_rt, by_correct, .by = by_cell[1:8]),
    "same length as 'rt'"
  )
})

test_that("without .by the call and its signature are as before", {
  expect_identical(
    rt_summary(by_rt, by_correct, min_trials = 2),
    rt_summary(by_rt, by_correct, .by = NULL, min_trials = 2)
  )
  expect_equal(
    utils::tail(names(formals(rt_summary)), 4),
    c("weights", "min_trials", ".by", "...")
  )
  expect_false(".group" %in% names(rt_summary(by_rt, min_trials = 2)))
})

by_mix <- list(
  a = c(
    0.21, 0.301, 0.342, 0.367, 0.319, 0.321, 0.49, 0.395, 0.422, 0.703,
    0.445, 0.802, 0.719, 0.441, 0.653, 0.457, 0.325, 0.377, 0.406, 0.521,
    0.502, 0.485, 0.564, 0.287, 0.559, 0.426, 0.491, 0.471, 0.318, 0.379
  ),
  b = c(
    0.546, 0.953, 0.77, 0.721, 0.639, 0.609, 1.05, 0.503, 0.705, 0.827,
    1.135, 0.58, 0.67, 0.468, 0.646, 0.644, 1.188, 0.911, 0.767, 1.026,
    0.676, 0.739, 0.842, 1.346, 0.954, 0.877, 0.428, 0.828, 0.785, 3.9
  ),
  c = c(
    0.562, 0.576, 0.646, 0.678, 0.604, 0.766, 0.691, 0.776, 0.801, 0.677,
    0.625, 0.416, 0.456, 0.423, 0.336, 0.369, 0.42, 0.464, 0.539, 1.135,
    0.608, 0.55, 0.554, 0.488, 0.433, 0.5, 0.495, 0.501, 0.321, 0.655
  )
)

test_that("the mixture's contaminant bounds are resolved per cell", {
  rt <- unlist(by_mix, use.names = FALSE)
  g <- rep(c("a", "b", "c"), each = 30)
  out <- rt_summary(rt, method = "mixture", .by = g, min_trials = 10)

  for (k in seq_along(by_mix)) {
    alone <- rt_summary(by_mix[[k]], method = "mixture", min_trials = 10)
    expect_equal(out$mean_rt[k], alone$mean_rt)
    expect_equal(out$var_rt[k], alone$var_rt)
    expect_equal(out$contaminant_prop[k], alone$contaminant_prop)
  }

  pooled <- rt_summary(by_mix$b,
    method = "mixture", bound = c(min(rt), max(rt)), min_trials = 10
  )
  # an ex-Gaussian fit: the gap is 7.2e-3, and it stayed between 7.19e-3 and
  # 7.21e-3 in 300 refits with the data perturbed by a relative 1e-12 to 1e-8
  expect_gt(abs(out$contaminant_prop[2] - pooled$contaminant_prop), 1e-3)
})

count_warnings <- function(expr) {
  seen <- character()
  value <- withCallingHandlers(expr, warning = function(w) {
    seen <<- c(seen, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = seen)
}

test_that("the mixture's fallback is one warning per call with .by", {
  rt <- c(by_mix$a, by_mix$b, by_mix$c[1:5])
  g <- rep(c("a", "b", "c"), c(30, 30, 5))
  res <- count_warnings(
    rt_summary(rt, method = "mixture", maxit = 1, .by = g, min_trials = 10)
  )
  expect_length(res$warnings, 1L)
  expect_match(res$warnings, "in 2 of 3 cells", fixed = TRUE)

  alone <- rt_summary(by_mix$a, method = "robust", min_trials = 10)
  expect_equal(res$value$mean_rt[1], alone$mean_rt)
  expect_equal(res$value$var_rt[1], alone$var_rt)
  expect_identical(res$value$mean_rt[3], NA_real_)
})

test_that("without .by the fallback warns as before, once per boundary", {
  rt <- c(by_mix$a, by_mix$b)
  response <- rep(c(1, 0), 30)
  res <- count_warnings(
    rt_summary(rt, response,
      method = "mixture", version = "4par", maxit = 1, min_trials = 10
    )
  )
  expect_length(res$warnings, 2L)
  expect_true(all(res$warnings == paste(
    "The mixture fit did not converge;", "using robust moments instead."
  )))
})

test_that("the units warning is given once per call with .by", {
  withr::local_options(rtprep.unit_warning_interval = 0)
  rt <- by_rt * 1000
  res <- count_warnings(
    rt_summary(rt, by_correct, .by = by_cell, min_trials = 2)
  )
  expect_length(res$warnings, 1L)
})

test_that("rt_summary(.by = ) agrees with reframe() over the same cells", {
  skip_if_not_installed("dplyr")
  keys <- rt_example[c("id", "condition")]
  methods <- c("simple", "robust", "trimmed", "winsorized", "mixture")
  for (m in methods) {
    for (v in c("3par", "4par")) {
      via_by <- rt_summary(rt_example$rt, rt_example$response,
        method = m, version = v, min_trials = 5, .by = keys
      )
      via_reframe <- dplyr::reframe(
        rt_example,
        rt_summary(rt, response, method = m, version = v, min_trials = 5),
        .by = c(id, condition)
      )
      via_reframe <- dplyr::arrange(via_reframe, id, condition)
      expect_equal(
        as.data.frame(via_by), as.data.frame(via_reframe),
        ignore_attr = TRUE, info = paste(m, v)
      )
    }
  }
})

test_that("a dplyr::pick() of the keys works inside reframe()", {
  skip_if_not_installed("dplyr")
  out <- dplyr::reframe(
    rt_example,
    rt_summary(rt, response, .by = dplyr::pick(id, condition), min_trials = 5)
  )
  expect_equal(names(out)[1:2], c("id", "condition"))
})

test_that("a 4par .by call warns once, counting cells", {
  rt <- c(by_mix$a, by_mix$b)
  response <- rep(c(1, 0), 30)
  g <- rep(c("a", "b"), each = 30)
  res <- count_warnings(
    rt_summary(rt, response,
      method = "mixture", version = "4par", maxit = 1, .by = g,
      min_trials = 10
    )
  )
  expect_length(res$warnings, 1L)
  expect_match(res$warnings, "in 2 of 2 cells", fixed = TRUE)
  expect_type(res$value$n_trials, "integer")
  expect_type(res$value$n_upper, "integer")
})

test_that("weights positive only on trials without a time still error", {
  msg <- "'weights' must include at least one positive value."
  expect_error(
    rt_summary(c(NA, 0.5, 0.6), weights = c(1, 0, 0), min_trials = 1),
    msg,
    fixed = TRUE
  )
  expect_error(
    rt_summary(c(NA, 0.5, 0.6),
      weights = c(1, 0, 0), .by = c("a", "a", "b"), min_trials = 1
    ),
    msg,
    fixed = TRUE
  )
})

test_that("trim is applied within each cell with .by", {
  rt <- c(0.1, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1.0, 2.0, 0.5, 0.6, 0.7, 0.8)
  g <- rep(c("a", "b"), c(10, 4))
  out <- rt_summary(rt,
    method = "trimmed", trim = 0.1, .by = g, min_trials = 4
  )
  # cell a drops one trial from each end (0.1 and 2.0); cell b, with four
  # trials, drops none
  expect_equal(out$mean_rt, c(5.2 / 8, 0.65))
  expect_gt(abs(out$mean_rt[1] - 7.3 / 10), 0.05)
})
