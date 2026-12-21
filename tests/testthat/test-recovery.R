# Parameter recovery as a unit test, not as a simulation study: one replication
# per cell, and the question is only "does the EM find roughly what generated
# the data" rather than "how well does it do so". The mixing-weight bands are
# set from the spread over 20 seeds (see expect_weight_band()); the parameter
# tolerances are looser.
#
# This is the test that would catch an M-step that is wrong but self-consistent
# -- the failure mode the bmm equivalence test cannot see, because a shared
# mistake would agree with itself.

# The lognormal and inverse Gaussian fits below have closed-form M-steps, so
# platforms differ only by rounding (relative 1e-8 at most). Against that the
# parameter tolerances have room: at the fixed seeds the relative errors are
# mu 0.011 / 0.018 / 0.004 against 0.1 / 0.2 / 0.05, sigma 0.044 / 0.007
# against 0.2 / 0.1, lambda 0.077 against 0.5; the ordering block's largest
# error is 0.029 against 0.1 (gaps between neighbouring estimates at least
# 0.07), and sensitivity and specificity are 1.00 and 0.97 against 0.7 and 0.9.
fit_known <- function(rt, distribution, bound = c("min", "max")) {
  .fit_rt_mixture(
    rt, distribution, .resolve_bounds(bound, rt)$bound,
    init = 0.05, max_prop = 0.5, maxit = 500, tol = 1e-8
  )
}

# The mixing weight is asserted as a signed band on (fitted - true), not with
# expect_equal(tolerance =): waldo applies `tolerance` as a relative difference
# only when the expected value exceeds the tolerance, so a tolerance of 0.4 on a
# true weight of 0.10 was an absolute bound of 0.4 and accepted any fit.
# The fit carries a stable negative bias (contaminants that fall inside the
# core are absorbed by it). 20 seeds at n = 2e4, bias +- sd of fitted - true:
# ex-Gaussian -0.026 +- 0.002, lognormal -0.020 +- 0.002, inverse Gaussian
# -0.030 +- 0.002. Each band holds that range with room and excludes a +0.06
# shift of the mixing-weight update.
expect_weight_band <- function(fitted, true, lower, upper = 0.01) {
  expect_gt(fitted - true, lower)
  expect_lt(fitted - true, upper)
}

test_that("the EM recovers ex-Gaussian parameters and the mixing weight", {
  # the ex-Gaussian M-step is an optimiser run, and where it ends differs
  # between platforms
  skip_on_cran()
  withr::local_seed(101)
  n <- 20000
  pi_c <- 0.10
  par <- c(mu = 0.45, sigma = 0.05, tau = 0.15)

  is_contam <- runif(n) < pi_c
  rt <- ifelse(
    is_contam,
    runif(n, 0.10, 2.50),
    .rexgauss(n, par["mu"], par["sigma"], par["tau"])
  )

  fit <- fit_known(rt, "exgaussian")
  expect_true(fit$converged)
  expect_weight_band(fit$contaminant_prop, pi_c, -0.035)
  expect_equal(as.numeric(fit$par["mu"]), 0.45, tolerance = 0.15)
  # tolerance = 0.4 on a tau of 0.15 was an absolute bound (-0.25 to 0.55).
  # 20 seeds at n = 2e4: fitted - true tau is +0.012 +- 0.0024 (range 0.008 to
  # 0.016). The window is signed: (0, 0.03) holds that with room, fails a tau
  # that is too large by 20% (+0.03) and one that is not biased upward at all.
  tau_err <- as.numeric(fit$par["tau"]) - par[["tau"]]
  lab <- sprintf("tau error %.4f", tau_err)
  expect_gt(tau_err, 0, label = lab)
  expect_lt(tau_err, 0.03, label = lab)
})

test_that("the EM recovers lognormal parameters and the mixing weight", {
  withr::local_seed(102)
  n <- 20000
  pi_c <- 0.15
  par <- c(mu = -0.9, sigma = 0.3)

  is_contam <- runif(n) < pi_c
  rt <- ifelse(
    is_contam,
    runif(n, 0.05, 3.00),
    rlnorm(n, par["mu"], par["sigma"])
  )

  fit <- fit_known(rt, "lognormal")
  expect_true(fit$converged)
  expect_weight_band(fit$contaminant_prop, pi_c, -0.03)
  expect_equal(as.numeric(fit$par["mu"]), -0.9, tolerance = 0.1)
  expect_equal(as.numeric(fit$par["sigma"]), 0.3, tolerance = 0.2)
})

test_that("the EM recovers inverse Gaussian parameters and the mixing weight", {
  withr::local_seed(103)
  n <- 20000
  pi_c <- 0.12
  par <- c(mu = 0.5, lambda = 3)

  is_contam <- runif(n) < pi_c
  rt <- ifelse(
    is_contam,
    runif(n, 0.05, 3.00),
    .rinvgauss(n, par["mu"], par["lambda"])
  )

  fit <- fit_known(rt, "invgaussian")
  expect_true(fit$converged)
  expect_weight_band(fit$contaminant_prop, pi_c, -0.04)
  expect_equal(as.numeric(fit$par["mu"]), 0.5, tolerance = 0.2)
  expect_equal(as.numeric(fit$par["lambda"]), 3, tolerance = 0.5)
})

test_that("the recovered mixing weight is ordered like the true one", {
  # a single point estimate can be lucky; the ordering across rates cannot
  withr::local_seed(104)
  n <- 3000
  rates <- c(0.02, 0.10, 0.25)

  estimated <- vapply(rates, function(pi_c) {
    is_contam <- runif(n) < pi_c
    rt <- ifelse(
      is_contam,
      runif(n, 0.05, 3.00),
      rlnorm(n, -0.9, 0.3)
    )
    fit_known(rt, "lognormal")$contaminant_prop
  }, numeric(1))

  expect_false(is.unsorted(estimated))
  expect_true(all(abs(estimated - rates) < 0.1))
})

test_that("clean data yields a mixing weight near zero", {
  withr::local_seed(105)
  rt <- rlnorm(3000, -0.9, 0.3)
  fit <- fit_known(rt, "lognormal")

  expect_true(fit$converged)
  expect_lt(fit$contaminant_prop, 0.05)
  expect_equal(as.numeric(fit$par["mu"]), -0.9, tolerance = 0.05)
  expect_equal(as.numeric(fit$par["sigma"]), 0.3, tolerance = 0.1)
})

test_that("per-trial responsibilities separate the two components", {
  withr::local_seed(106)
  n_core <- 2000
  n_contam <- 300
  rt <- c(
    rlnorm(n_core, -0.9, 0.2),
    runif(n_contam, 0.05, 0.12) # well below the core
  )
  truth <- rep(c(FALSE, TRUE), c(n_core, n_contam))

  out <- rt_screen(rt, rule = rule_mixture("lognormal"))
  flagged <- !out$.keep

  sensitivity <- sum(flagged & truth) / sum(truth)
  specificity <- sum(!flagged & !truth) / sum(!truth)
  expect_gt(sensitivity, 0.7)
  expect_gt(specificity, 0.9)
})
