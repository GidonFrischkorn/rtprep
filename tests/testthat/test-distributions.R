# Densities and samplers are implemented from first principles so that the
# package carries no runtime dependency. These tests are what stands between
# that independence and a quietly wrong likelihood.

# --- densities integrate to one ---------------------------------------------

test_that("the ex-Gaussian density integrates to one and is non-negative", {
  total <- integrate(
    function(x) .dexgauss(x, mu = 0.4, sigma = 0.05, tau = 0.15),
    lower = -1, upper = 10
  )
  expect_equal(total$value, 1, tolerance = 1e-5)
})

test_that("the inverse Gaussian density integrates to one, non-negative", {
  total <- integrate(
    function(x) .dinvgauss(x, mu = 0.5, lambda = 3),
    lower = 0, upper = 50
  )
  expect_equal(total$value, 1, tolerance = 1e-5)
})

test_that("the ex-Gaussian density matches a numerical convolution", {
  # the ex-Gaussian is a normal plus an independent exponential, so the density
  # is the convolution integral; computing it the slow way is an independent
  # check on the closed form
  mu <- 0.4
  sigma <- 0.05
  tau <- 0.15
  slow <- function(x) {
    integrate(
      function(e) dnorm(x - e, mu, sigma) * dexp(e, rate = 1 / tau),
      lower = 0, upper = Inf
    )$value
  }
  grid <- c(0.30, 0.35, 0.40, 0.50, 0.70, 1.00)
  expect_equal(
    .dexgauss(grid, mu, sigma, tau),
    vapply(grid, slow, numeric(1)),
    tolerance = 1e-6
  )
})

test_that("the log scale agrees with the natural scale", {
  grid <- c(0.2, 0.4, 0.8, 1.6)
  expect_equal(
    .dexgauss(grid, 0.4, 0.05, 0.15, log = TRUE),
    log(.dexgauss(grid, 0.4, 0.05, 0.15))
  )
  expect_equal(
    .dinvgauss(grid, 0.5, 3, log = TRUE),
    log(.dinvgauss(grid, 0.5, 3))
  )
})

test_that("the log scale stays finite far into the tail", {
  # the whole reason for computing through pnorm(log.p = TRUE)
  far <- 1e-8
  log_dens <- .dexgauss(far, 0.4, 0.01, 0.15, log = TRUE)

  expect_true(is.finite(log_dens))
  expect_equal(.dexgauss(far, 0.4, 0.01, 0.15), 0) # natural scale gone
  # log f(x) = -log(tau) + sigma^2/(2 tau^2) - (x - mu)/tau + log Phi(z)
  z <- (far - 0.4) / 0.01 - 0.01 / 0.15
  expect_equal(
    log_dens,
    -log(0.15) + 0.01^2 / (2 * 0.15^2) - (far - 0.4) / 0.15 +
      pnorm(z, log.p = TRUE)
  )
})

test_that("densities refuse non-positive parameters", {
  grid <- c(0.3, 0.5)
  expect_equal(.dexgauss(grid, 0.4, 0, 0.15), c(0, 0))
  expect_equal(.dexgauss(grid, 0.4, 0.05, -1), c(0, 0))
  expect_equal(
    .dexgauss(grid, 0.4, 0, 0.15, log = TRUE), c(-Inf, -Inf)
  )
  expect_equal(.dinvgauss(grid, 0, 3), c(0, 0))
  expect_equal(.dinvgauss(grid, 0.5, 0), c(0, 0))
})

test_that("the inverse Gaussian density has no mass at or below zero", {
  expect_equal(.dinvgauss(c(-1, 0), 0.5, 3), c(0, 0))
  expect_equal(.dinvgauss(0, 0.5, 3, log = TRUE), -Inf)
})

# --- samplers ---------------------------------------------------------------

test_that("ex-Gaussian draws follow the distribution they claim", {
  withr::local_seed(1)
  mu <- 0.4
  sigma <- 0.05
  tau <- 0.15
  x <- .rexgauss(2e4, mu, sigma, tau)

  expect_length(x, 2e4)
  expect_equal(mean(x), mu + tau, tolerance = 0.02)
  # tolerance = 0.05 on a variance of 0.025 was absolute; 20 seeds at n = 2e4:
  # relative error +0.3% +- 2.2% (range -4.2% to +5.8%)
  rel_var <- var(x) / (sigma^2 + tau^2) - 1
  lab <- sprintf("relative variance error %.3f", rel_var)
  expect_lt(abs(rel_var), 0.12, label = lab)

  cdf <- function(q) {
    vapply(q, function(u) {
      integrate(
        .dexgauss, -1, u,
        mu = mu, sigma = sigma, tau = tau
      )$value
    }, numeric(1))
  }
  expect_gt(suppressWarnings(ks.test(x, cdf)$p.value), 0.01)
})

test_that("inverse Gaussian draws follow the distribution they claim", {
  withr::local_seed(2)
  mu <- 0.5
  lambda <- 3
  x <- .rinvgauss(2e4, mu, lambda)

  expect_length(x, 2e4)
  expect_true(all(x > 0))
  expect_equal(mean(x), mu, tolerance = 0.02)
  # tolerance = 0.1 on a variance of 0.042 was absolute; 20 seeds at n = 2e4:
  # relative error +0.6% +- 1.1% (range -0.9% to +2.6%)
  rel_var <- var(x) / (mu^3 / lambda) - 1
  lab <- sprintf("relative variance error %.3f", rel_var)
  expect_lt(abs(rel_var), 0.06, label = lab)

  cdf <- function(q) {
    vapply(q, function(u) {
      integrate(.dinvgauss, 0, u, mu = mu, lambda = lambda)$value
    }, numeric(1))
  }
  expect_gt(suppressWarnings(ks.test(x, cdf)$p.value), 0.01)
})

# --- moments and starting values --------------------------------------------

test_that("the distribution moments match the sample moments of large draws", {
  withr::local_seed(3)
  exg <- c(mu = 0.4, sigma = 0.05, tau = 0.15)
  m <- .dist_moments(exg, "exgaussian")
  x <- .rexgauss(5e4, exg["mu"], exg["sigma"], exg["tau"])
  expect_equal(as.numeric(m$mean), mean(x), tolerance = 0.02)
  expect_equal(as.numeric(m$var), var(x), tolerance = 0.05)

  ig <- c(mu = 0.5, lambda = 3)
  m <- .dist_moments(ig, "invgaussian")
  x <- .rinvgauss(5e4, ig["mu"], ig["lambda"])
  expect_equal(as.numeric(m$mean), mean(x), tolerance = 0.02)
  expect_equal(as.numeric(m$var), var(x), tolerance = 0.08)

  ln <- c(mu = -1, sigma = 0.3)
  m <- .dist_moments(ln, "lognormal")
  x <- rlnorm(5e4, ln["mu"], ln["sigma"])
  expect_equal(as.numeric(m$mean), mean(x), tolerance = 0.02)
  expect_equal(as.numeric(m$var), var(x), tolerance = 0.08)
})

test_that("the starting values for each distribution are usable", {
  withr::local_seed(4)
  x <- .rexgauss(500, 0.4, 0.05, 0.15)

  for (d in c("exgaussian", "lognormal", "invgaussian")) {
    par <- .init_dist_params(x, d)
    expect_true(all(is.finite(par)), info = d)
    dens <- .rt_density(x, par, d)
    expect_true(all(is.finite(dens)), info = d)
    expect_true(all(dens >= 0), info = d)
  }
})

# --- against bmm ------------------------------------------------------------

test_that("the densities agree with bmm's", {
  # reaches into bmm internals: a bmm release must surface in CI, not on CRAN
  skip_on_cran()
  skip_if_bmm_lacks("dexgauss", "dinvgauss")
  grid <- c(0.15, 0.3, 0.45, 0.7, 1.2, 3.0)

  expect_equal(
    .dexgauss(grid, 0.4, 0.05, 0.15),
    bmm:::dexgauss(grid, 0.4, 0.05, 0.15) # cran-policy: allow triple-colon compares with bmm internals; skipped on CRAN
  )
  expect_equal(
    .dinvgauss(grid, 0.5, 3),
    bmm:::dinvgauss(grid, 0.5, 3) # cran-policy: allow triple-colon compares with bmm internals; skipped on CRAN
  )
  expect_equal(
    .dexgauss(grid, 0.4, 0.05, 0.15, log = TRUE),
    bmm:::dexgauss(grid, 0.4, 0.05, 0.15, log = TRUE) # cran-policy: allow triple-colon compares with bmm internals; skipped on CRAN
  )
})

test_that("the starting values and moments agree with bmm's", {
  # reaches into bmm internals: a bmm release must surface in CI, not on CRAN
  skip_on_cran()
  skip_if_bmm_lacks(".init_dist_params", ".dist_moments")
  withr::local_seed(5)
  x <- .rexgauss(300, 0.4, 0.05, 0.15)

  for (d in c("exgaussian", "lognormal", "invgaussian")) {
    expect_equal(
      .init_dist_params(x, d),
      bmm:::.init_dist_params(x, d), # cran-policy: allow triple-colon compares with bmm internals; skipped on CRAN
      info = d
    )
    par <- .init_dist_params(x, d)
    expect_equal(
      .dist_moments(par, d),
      bmm:::.dist_moments(par, d), # cran-policy: allow triple-colon compares with bmm internals; skipped on CRAN
      info = d
    )
  }
})
