# The generator layer: first-principles samplers, observable-space matching,
# and the contaminant processes. Tolerances are Monte Carlo tolerances --
# these tests draw data -- so each stochastic test fixes its seed (test code
# is not package code; the no-set.seed rule binds R/, not tests/).
#
# The anchor cell used throughout is a moderate cell both generators can
# reach: MRT 1.0 s, Pc .80, sd(RT) 35% of MRT.

anchor <- list(mean_rt = 1.0, var_rt = 0.35^2, accuracy = 0.80)

obs_of <- function(d) {
  ok <- d$response == 1L
  c(
    mean_rt = mean(d$rt[ok]), var_rt = stats::var(d$rt[ok]),
    accuracy = mean(d$response == 1L)
  )
}

# ---- closed forms -----------------------------------------------------------

test_that("the EZ forward equations invert ez_ddm() exactly", {
  fwd <- .ez_forward(drift = 1.5, bound = 1.2, ndt = 0.30)
  back <- ez_ddm(
    fwd[["mean_rt"]], fwd[["var_rt"]], fwd[["accuracy"]],
    n_trials = 1e6
  )
  expect_equal(back$drift, 1.5, tolerance = 1e-6)
  expect_equal(back$bound, 1.2, tolerance = 1e-6)
  expect_equal(back$ndt, 0.30, tolerance = 1e-6)
})

test_that("the race decision-time moments integrate to what .r_rdm draws", {
  withr::local_seed(101)
  mom <- .race_dt_moments(v_correct = 2, v_error = 1, bound = 1.5)
  d <- .r_rdm(
    4e4,
    drift = c(2, 1), bound = 1.5, ndt = 0
  )
  ok <- d$response == 1L
  expect_equal(mean(ok), mom[["accuracy"]], tolerance = 0.01)
  expect_equal(mean(d$rt[ok]), mom[["mean_dt"]], tolerance = 0.01)
  expect_equal(stats::sd(d$rt[ok]), mom[["sd_dt"]], tolerance = 0.02)
})

# ---- samplers ---------------------------------------------------------------

test_that("the diffusion sampler reproduces the closed-form EZ observables", {
  withr::local_seed(102)
  d <- .r_ddm(
    5e4,
    drift = 1.5, bound = 1.2, ndt = 0.30, dt = 5e-4
  )
  fwd <- .ez_forward(drift = 1.5, bound = 1.2, ndt = 0.30)
  got <- obs_of(d)
  # Only the accuracy assertion is sharp. Euler steps at dt = 5e-4 overshoot
  # the bounds, which leaves a relative bias of about +0.6% in accuracy
  # (20 seeds at n = 1e5: sd 0.0016, largest 0.0090); a 5% error in the
  # diffusion scale moves accuracy by -2.1%, so 0.012 sits between the two.
  # The mean RT (bias about +2%) and the variance (bias about +7%) are
  # dominated by the step bias; their tolerances are plausibility bounds. The
  # variance is asserted on its relative error: tolerance = 0.15 against a
  # value of 0.049 was an absolute bound. 20 seeds at n = 5e4: relative error
  # +6.7% +- 1.1% (range +5.0% to +9.0%); 0.13 holds that and fails a 15%
  # error in the diffusion scale (about +32% in the variance). The bias is
  # one-sided, so the window is signed: a sampler without the step bias fails.
  expect_equal(got[["accuracy"]], fwd[["accuracy"]], tolerance = 0.012)
  expect_equal(got[["mean_rt"]], fwd[["mean_rt"]], tolerance = 0.03)
  rel_var <- got[["var_rt"]] / fwd[["var_rt"]] - 1
  lab <- sprintf("relative variance error %.3f", rel_var)
  expect_gt(rel_var, 0, label = lab)
  expect_lt(rel_var, 0.13, label = lab)
})

test_that("the diffusion sampler agrees with rtdists", {
  # tolerance-based distributional comparison, slow-ish; CI runs it
  skip_on_cran()
  skip_if_not_installed("rtdists")
  withr::local_seed(103)
  d <- .r_ddm(
    2e4,
    drift = 1.5, bound = 1.2, ndt = 0.30, dt = 5e-4
  )
  r <- rtdists::rdiffusion(2e4, a = 1.2, v = 1.5, t0 = 0.30, z = 0.6)
  ours <- d$rt[d$response == 1L]
  theirs <- r$rt[r$response == "upper"]
  expect_equal(mean(d$response), mean(r$response == "upper"), tolerance = 0.02)
  expect_equal(
    stats::quantile(ours, c(.1, .5, .9)),
    stats::quantile(theirs, c(.1, .5, .9)),
    tolerance = 0.03, ignore_attr = TRUE
  )
})

test_that("st0 smears the leading edge without moving the mean", {
  withr::local_seed(104)
  smooth <- .r_ddm(2e4, drift = 1.5, bound = 1.2, ndt = 0.30)
  smeared <- .r_ddm(
    2e4,
    drift = 1.5, bound = 1.2, ndt = 0.30, st0 = 0.20
  )
  # the smear is centred on ndt, so the mean stays put and the spread grows
  expect_equal(mean(smeared$rt), mean(smooth$rt), tolerance = 0.02)
  expect_gt(stats::var(smeared$rt), stats::var(smooth$rt))
  # support: decision time is positive, so no RT below ndt - st0/2
  expect_gte(min(smeared$rt), 0.30 - 0.10)
  expect_lt(min(smeared$rt), min(smooth$rt))
})

test_that("r_contaminated() refuses an st0 wider than twice the ndt", {
  # the per-trial ndt is uniform on ndt +/- st0 / 2: a wider range draws
  # negative non-decision times, and with them negative response times
  expect_error(
    r_contaminated(10, par = list(ndt = 0.1), st0 = 1),
    "'st0' \\(1\\).*'par\\$ndt' \\(0\\.1\\)"
  )
  expect_error(
    r_contaminated(10, generator = "rdm", par = list(ndt = 0.1), st0 = 0.25),
    "'st0' \\(0\\.25\\).*'par\\$ndt' \\(0\\.1\\)"
  )
  # against the default ndt of 0.30 as well
  expect_error(r_contaminated(10, st0 = 0.7), "'par\\$ndt' \\(0\\.3\\)")
})

test_that("r_contaminated() accepts an st0 of exactly twice the ndt", {
  withr::local_seed(105)
  for (generator in c("ddm", "rdm")) {
    d <- r_contaminated(
      2000,
      generator = generator, par = list(ndt = 0.1), st0 = 0.2, rate = 0
    )
    expect_gt(min(d$rt), 0)
  }
})

# ---- observable-space matching ---------------------------------------------

test_that("matching hits the target observables for the ddm", {
  m <- .match_observables(
    anchor$mean_rt, anchor$var_rt, anchor$accuracy,
    generator = "ddm"
  )
  fwd <- .ez_forward(
    m$par$drift, m$par$bound, m$par$ndt
  )
  expect_equal(fwd[["mean_rt"]], anchor$mean_rt, tolerance = 1e-6)
  expect_equal(fwd[["var_rt"]], anchor$var_rt, tolerance = 1e-6)
  expect_equal(fwd[["accuracy"]], anchor$accuracy, tolerance = 1e-6)
  # the plausibility constraint held
  expect_gte(m$par$ndt, 0.206)
  expect_lte(m$par$ndt, 0.942)

  withr::local_seed(105)
  d <- .r_ddm(
    2e4, m$par$drift, m$par$bound, m$par$ndt,
    dt = 5e-4
  )
  got <- obs_of(d)
  expect_equal(got[["mean_rt"]], anchor$mean_rt, tolerance = 0.02)
  expect_equal(got[["accuracy"]], anchor$accuracy, tolerance = 0.02)
  # variance as a relative error (tolerance = 0.15 on 0.1225 was absolute);
  # 20 seeds at n = 2e4: +5.3% +- 1.5% (range +3.0% to +8.4%), the Euler step
  # bias again
  rel_var <- got[["var_rt"]] / anchor$var_rt - 1
  lab <- sprintf("relative variance error %.3f", rel_var)
  expect_gt(rel_var, 0, label = lab)
  expect_lt(rel_var, 0.13, label = lab)
})

test_that("matching hits the target observables for the rdm", {
  m <- .match_observables(
    anchor$mean_rt, anchor$var_rt, anchor$accuracy,
    generator = "rdm"
  )
  expect_gte(m$par$ndt, 0.206)
  expect_lte(m$par$ndt, 0.942)
  expect_equal(m$observables[["accuracy"]], anchor$accuracy, tolerance = 0.005)
  expect_equal(m$observables[["mean_rt"]], anchor$mean_rt, tolerance = 1e-6)
  expect_equal(m$observables[["var_rt"]], anchor$var_rt, tolerance = 1e-6)

  withr::local_seed(106)
  d <- .r_rdm(3e4, m$par$drift, m$par$bound, m$par$ndt)
  got <- obs_of(d)
  expect_equal(got[["mean_rt"]], anchor$mean_rt, tolerance = 0.02)
  expect_equal(got[["accuracy"]], anchor$accuracy, tolerance = 0.02)
  # variance as a relative error (tolerance = 0.10 on 0.1225 was absolute);
  # 20 seeds at n = 3e4: +0.2% +- 1.9% (range -3.0% to +3.7%)
  rel_var <- got[["var_rt"]] / anchor$var_rt - 1
  lab <- sprintf("relative variance error %.3f", rel_var)
  expect_lt(abs(rel_var), 0.08, label = lab)
})

test_that("an unattainable target is refused, not silently approximated", {
  # sd(RT) at 50% of a 1 s MRT with Pc .95: the race cannot reach this
  # with a plausible non-decision time
  expect_error(
    .match_observables(1.0, 0.5^2, 0.95, generator = "rdm"),
    "attainable"
  )
  # MRT 3 s at sd_frac .15: the DDM would need ndt far beyond the published
  # range
  expect_error(
    .match_observables(3.0, 0.45^2, 0.80, generator = "ddm"),
    "non-decision"
  )
})

test_that("matched generators agree on the EZ statistics, differ at the edge", {
  md <- .match_observables(
    anchor$mean_rt, anchor$var_rt, anchor$accuracy,
    generator = "ddm"
  )
  mr <- .match_observables(
    anchor$mean_rt, anchor$var_rt, anchor$accuracy,
    generator = "rdm"
  )
  withr::local_seed(107)
  dd <- .r_ddm(
    3e4, md$par$drift, md$par$bound, md$par$ndt,
    dt = 5e-4
  )
  dr <- .r_rdm(3e4, mr$par$drift, mr$par$bound, mr$par$ndt)
  od <- obs_of(dd)
  or <- obs_of(dr)
  # agreement on what EZ sees
  expect_equal(od[["mean_rt"]], or[["mean_rt"]], tolerance = 0.03)
  expect_equal(od[["accuracy"]], or[["accuracy"]], tolerance = 0.02)
  # variance as a signed relative difference (tolerance = 0.15 on about 0.12
  # was absolute); 20 seeds at n = 3e4: ddm over rdm - 1 is +6.1% +- 3.3%
  # (range +1.1% to +12.5%), the Euler step bias again
  rel_var <- od[["var_rt"]] / or[["var_rt"]] - 1
  lab <- sprintf("relative variance error %.3f", rel_var)
  expect_gt(rel_var, -0.03, label = lab)
  expect_lt(rel_var, 0.19, label = lab)
  # the generators differ where the shape lives, the leading edge: the 5% and
  # 10% quantiles of correct responses
  q_d <- stats::quantile(dd$rt[dd$response == 1L], c(.05, .10))
  q_r <- stats::quantile(dr$rt[dr$response == 1L], c(.05, .10))
  expect_gt(max(abs(q_d - q_r)), 0.025)
})

# ---- the evidence-quality lapse parameterization ----------------------------

test_that("prop = 0 gives chance accuracy with RTs inside the core's range", {
  withr::local_seed(108)
  # for the ddm the lapse sends the drift to zero
  lp <- .lapse_pars(
    list(drift = 1.5, bound = 1.2, ndt = 0.30, zr = 0.5),
    generator = "ddm", prop = 0
  )
  d <- .r_ddm(5e3, lp$drift, lp$bound, lp$ndt, dt = 5e-4)
  expect_equal(mean(d$response), 0.5, tolerance = 0.03)

  clean <- .r_ddm(5e3, 1.5, 1.2, 0.30, dt = 5e-4)
  # degraded evidence, intact speed: same order of magnitude, not a runaway
  expect_lt(mean(d$rt), 3 * mean(clean$rt))
  expect_gt(min(d$rt), 0.30)

  # race: drifts pulled to their common mean, total processing rate held
  lr <- .lapse_pars(
    list(drift = c(3, 1.5), bound = 1.5, ndt = 0.30),
    generator = "rdm", prop = 0
  )
  expect_equal(lr$drift[1], lr$drift[2])
  expect_equal(mean(lr$drift), mean(c(3, 1.5)))
  r <- .r_rdm(5e3, lr$drift, lr$bound, lr$ndt)
  expect_equal(mean(r$response), 0.5, tolerance = 0.03)
  rc <- .r_rdm(5e3, c(3, 1.5), 1.5, 0.30)
  expect_lt(mean(r$rt), 3 * mean(rc$rt))
})

test_that("prop = 1 reproduces the clean process", {
  lp <- .lapse_pars(
    list(drift = 1.5, bound = 1.2, ndt = 0.30, zr = 0.5),
    generator = "ddm", prop = 1
  )
  expect_identical(lp$drift, 1.5)
  lr <- .lapse_pars(
    list(drift = c(3, 1.5), bound = 1.5, ndt = 0.30),
    generator = "rdm", prop = 1
  )
  expect_identical(lr$drift, c(3, 1.5))
})

test_that("intermediate prop is ordered in accuracy", {
  withr::local_seed(109)
  pcs <- vapply(c(0, 0.5, 1), function(p) {
    lp <- .lapse_pars(
      list(drift = c(3, 1.5), bound = 1.5, ndt = 0.30),
      generator = "rdm", prop = p
    )
    mean(.r_rdm(1e4, lp$drift, lp$bound, lp$ndt)$response)
  }, numeric(1))
  expect_true(all(diff(pcs) > 0))
})

# ---- r_contaminated() -------------------------------------------------------

test_that("r_contaminated() returns the documented shape and ground truth", {
  withr::local_seed(110)
  d <- r_contaminated(
    500,
    generator = "ddm", process = "delay", rate = 0.10,
    par = list(drift = 1.5, bound = 1.2, ndt = 0.30)
  )
  expect_s3_class(d, "data.frame")
  expect_named(d, c("rt", "response", "contaminant", "process"))
  expect_equal(nrow(d), 500)
  expect_type(d$contaminant, "logical")
  expect_true(all(d$response %in% c(0L, 1L)))
  expect_true(all(d$process[!d$contaminant] == "clean"))
  expect_true(all(d$process[d$contaminant] == "delay"))
  expect_true(all(d$rt > 0))
})

test_that("rate 0 yields no contaminants; rate is validated", {
  withr::local_seed(111)
  d <- r_contaminated(
    200,
    generator = "ddm", process = "delay", rate = 0,
    par = list(drift = 1.5, bound = 1.2, ndt = 0.30)
  )
  expect_false(any(d$contaminant))
  expect_error(
    r_contaminated(10, rate = 1.5, par = list(drift = 1, bound = 1, ndt = .3)),
    "rate"
  )
})

test_that("delayed start-ups shift genuine trials by the stated window", {
  withr::local_seed(112)
  d <- r_contaminated(
    2000,
    generator = "rdm", process = "delay", rate = 0.15,
    par = list(drift = c(3, 1.5), bound = 1.5, ndt = 0.30),
    delay_min = 1, delay_max = 3
  )
  # a delayed trial is a genuine trial plus at least delay_min
  expect_gte(min(d$rt[d$contaminant]), 0.30 + 1)
  # accuracy is intact: delays keep the core's response
  expect_gt(mean(d$response[d$contaminant]), 0.6)
})

test_that("leading-edge anticipations anchor to the observed clean minimum", {
  withr::local_seed(113)
  d <- r_contaminated(
    2e4,
    generator = "ddm", process = "leading_edge", rate = 0.15,
    par = list(drift = 1.5, bound = 1.2, ndt = 0.30),
    anticipation_depth = 0.5
  )
  clean_min <- min(d$rt[!d$contaminant])
  ant <- d$rt[d$contaminant]
  # the band straddles the anchor: (1 - depth) to (1 + depth) times the
  # observed clean minimum
  expect_gte(min(ant), 0.5 * clean_min - 1e-9)
  expect_lte(max(ant), 1.5 * clean_min + 1e-9)
  # chance accuracy: each anticipation is a fair coin. 200 seeds at n = 2e4
  # (about 3000 anticipations): share - 0.5 is +0.0005 +- 0.0092 (range -0.026
  # to +0.036). The band is symmetric and holds that range with room; it
  # fails a share of 0.6.
  share_err <- mean(d$response[d$contaminant]) - 0.5
  lab <- sprintf("share of correct anticipations - 0.5 = %.4f", share_err)
  expect_lt(abs(share_err), 0.05, label = lab)
})

test_that("informationless responses are at chance but not runaway slow", {
  withr::local_seed(114)
  d <- r_contaminated(
    3e4,
    generator = "rdm", process = "informationless", rate = 0.3,
    par = list(drift = c(3, 1.5), bound = 1.5, ndt = 0.30),
    lapse_prop = 0
  )
  # 200 seeds at n = 3e4 (about 9000 informationless trials): share - 0.5 is
  # +0.0001 +- 0.0051 (range -0.015 to +0.017). The band is symmetric and holds
  # that range with room; it fails a share of 0.6.
  share_err <- mean(d$response[d$contaminant]) - 0.5
  lab <- sprintf("share of correct lapses - 0.5 = %.4f", share_err)
  expect_lt(abs(share_err), 0.025, label = lab)
  expect_lt(
    mean(d$rt[d$contaminant]),
    3 * mean(d$rt[!d$contaminant])
  )
})

test_that("the mixed process draws all three with the stated weights", {
  withr::local_seed(115)
  d <- r_contaminated(
    4000,
    generator = "ddm", process = "mixed", rate = 0.3,
    par = list(drift = 1.5, bound = 1.2, ndt = 0.30)
  )
  got <- table(d$process[d$contaminant])
  expect_setequal(
    names(got),
    c("leading_edge", "delay", "informationless")
  )
  expect_equal(
    unname(prop.table(got)),
    rep(1 / 3, 3),
    tolerance = 0.10, ignore_attr = TRUE
  )
})

test_that("a named mix gives the weights to the processes it names", {
  withr::local_seed(116)
  d <- r_contaminated(
    300,
    process = "mixed", rate = 0.5,
    mix = c(delay = 1, leading_edge = 0, informationless = 0)
  )
  expect_gt(sum(d$contaminant), 0L)
  expect_true(all(d$process[d$contaminant] == "delay"))

  # three different weights, so a wrong order shows in the draw
  for (named in list(
    c(informationless = 1, leading_edge = 5, delay = 2),
    c(delay = 2, informationless = 1, leading_edge = 5)
  )) {
    withr::local_seed(117)
    by_name <- r_contaminated(
      400,
      process = "mixed", rate = 0.4, mix = named
    )
    withr::local_seed(117)
    by_position <- r_contaminated(
      400,
      process = "mixed", rate = 0.4, mix = c(5, 2, 1)
    )
    expect_identical(by_name, by_position)
  }
})

test_that("an unnamed mix is read in the documented order", {
  withr::local_seed(118)
  d <- r_contaminated(300, process = "mixed", rate = 0.5, mix = c(0, 0, 1))
  expect_true(all(d$process[d$contaminant] == "informationless"))

  # unequal weights, so the order of the set shows in the labels
  withr::local_seed(119)
  by_position <- r_contaminated(
    400,
    process = "mixed", rate = 0.4, mix = c(5, 2, 1)
  )
  withr::local_seed(119)
  documented <- r_contaminated(
    400,
    process = "mixed", rate = 0.4,
    mix = c(leading_edge = 5, delay = 2, informationless = 1)
  )
  expect_identical(documented, by_position)
  counts <- table(by_position$process[by_position$contaminant])
  expect_gt(counts[["leading_edge"]], counts[["delay"]])
  expect_gt(counts[["delay"]], counts[["informationless"]])
})

test_that("the process choices are the default mix, fast guesses and mixed", {
  choices <- eval(formals(r_contaminated)$process)
  default_mix <- eval(formals(r_contaminated)$mix)
  expect_identical(choices, c(names(default_mix), "fast_guess", "mixed"))
  withr::local_seed(120)
  for (p in setdiff(choices, "mixed")) {
    d <- r_contaminated(
      100,
      process = p, rate = 0.3, guess_mean = 0.262, guess_sd = 0.051
    )
    expect_true(all(d$process[d$contaminant] == p))
  }
  d <- r_contaminated(600, process = "mixed", rate = 0.5)
  expect_setequal(unique(d$process[d$contaminant]), names(default_mix))
})

test_that("a mix whose names are not the three processes is refused", {
  expect_error(
    r_contaminated(10, mix = c(leading_edge = 1, delay = 1, lapse = 1)),
    "^'mix' must have names that are"
  )
  # a name twice leaves another name missing, which is the same refusal
  expect_error(
    r_contaminated(10, mix = c(leading_edge = 1, delay = 1, delay = 1)),
    "^'mix' must have names that are"
  )
  expect_error(
    r_contaminated(10, mix = c(a = 1, b = 1, c = 1)),
    "each once, or no names at all"
  )
  # the refusal does not depend on the process or the rate
  expect_error(
    r_contaminated(
      10,
      process = "delay", rate = 0, mix = c(a = 1, b = 1, c = 1)
    ),
    "^'mix' must have names that are"
  )
  expect_error(
    r_contaminated(10, mix = c(leading_edge = 1, delay = 1, 1)),
    "^'mix' must have names that are"
  )
  expect_error(
    r_contaminated(10, mix = c(delay = 1, informationless = 1, mixed = 1)),
    "leading_edge, delay and informationless"
  )
})

# ---- fast guesses -----------------------------------------------------------

# The published values of one reanalysis, used as arguments only.
guess_args <- list(guess_mean = 0.262, guess_sd = 0.051)

fast_guesses <- function(d) d[d$process == "fast_guess", ]

# A bound of five standard errors, two-sided about 6e-7 under normality, for a
# mean, an SD and a share, from the number of guesses k.
se_mean <- function(sd, k) sd / sqrt(k)
se_sd <- function(sd, k) sd / sqrt(2 * k)
se_share <- function(p, k) sqrt(p * (1 - p) / k)

test_that("fast-guess times follow the arguments whatever the core is", {
  cores <- list(
    ddm_default = list("ddm", list()),
    ddm_slow = list("ddm", list(drift = 0.5, bound = 2, ndt = 0.6)),
    rdm_default = list("rdm", list()),
    rdm_slow = list("rdm", list(drift = c(1.5, 0.8), bound = 2.5, ndt = 0.8))
  )
  withr::local_seed(121)
  for (core in cores) {
    d <- do.call(r_contaminated, c(
      list(2500,
        generator = core[[1]], par = core[[2]],
        process = "fast_guess", rate = 0.5, st0 = 0.1
      ),
      guess_args
    ))
    g <- fast_guesses(d)
    k <- nrow(g)
    expect_gt(k, 1000L)
    expect_lt(abs(mean(g$rt) - 0.262), 5 * se_mean(0.051, k))
    expect_lt(abs(stats::sd(g$rt) - 0.051), 5 * se_sd(0.051, k))
  }
})

test_that("the share of fast guesses answering 1 is the accuracy argument", {
  withr::local_seed(122)
  for (acc in c(0.5, 0.85)) {
    d <- do.call(r_contaminated, c(
      list(4000, process = "fast_guess", rate = 0.5, guess_accuracy = acc),
      guess_args
    ))
    g <- fast_guesses(d)
    expect_lt(abs(mean(g$response) - acc), 5 * se_share(acc, nrow(g)))
  }
  d <- do.call(r_contaminated, c(
    list(400, process = "fast_guess", rate = 0.5, guess_accuracy = 1),
    guess_args
  ))
  expect_true(all(fast_guesses(d)$response == 1L))
  d <- do.call(r_contaminated, c(
    list(400, process = "fast_guess", rate = 0.5, guess_accuracy = 0),
    guess_args
  ))
  expect_true(all(fast_guesses(d)$response == 0L))
  # chance is the default
  withr::local_seed(123)
  d <- do.call(r_contaminated, c(
    list(4000, process = "fast_guess", rate = 0.5),
    guess_args
  ))
  g <- fast_guesses(d)
  expect_lt(abs(mean(g$response) - 0.5), 5 * se_share(0.5, nrow(g)))
})

test_that("fast-guess times are truncated at zero, which moves their mean", {
  withr::local_seed(124)
  mu <- 0.2
  sigma <- 0.15
  d <- r_contaminated(
    3000,
    process = "fast_guess", rate = 0.8, guess_mean = mu, guess_sd = sigma
  )
  g <- fast_guesses(d)
  k <- nrow(g)
  expect_gt(k, 2000L)
  expect_true(all(g$rt > 0))
  # mean of a normal truncated below at 0, from the density and the tail mass
  a <- -mu / sigma
  trunc_mean <- mu +
    sigma * stats::dnorm(a) / stats::pnorm(a, lower.tail = FALSE)
  expect_gt(trunc_mean - mu, 0.02)
  expect_lt(abs(mean(g$rt) - trunc_mean), 5 * se_mean(stats::sd(g$rt), k))
})

test_that("a fast guess replaces a trial and leaves the others as drawn", {
  for (generator in c("ddm", "rdm")) {
    withr::local_seed(125)
    d <- do.call(r_contaminated, c(
      list(300, generator = generator, process = "fast_guess", rate = 0.3),
      guess_args
    ))
    withr::local_seed(125)
    none <- r_contaminated(300, generator = generator, rate = 0)
    expect_gt(sum(d$contaminant), 0L)
    expect_identical(d$process == "fast_guess", d$contaminant)
    expect_identical(d$rt[!d$contaminant], none$rt[!d$contaminant])
    expect_identical(d$response[!d$contaminant], none$response[!d$contaminant])
  }
})

test_that("a call in which every trial is a fast guess returns", {
  withr::local_seed(126)
  d <- do.call(r_contaminated, c(
    list(6, process = "fast_guess", rate = 0.999999),
    guess_args
  ))
  expect_equal(nrow(d), 6L)
  expect_true(all(d$process == "fast_guess"))
  # the leading-edge process still has no clean trial to anchor on
  expect_error(
    r_contaminated(6, process = "leading_edge", rate = 0.999999),
    "Every trial came out a contaminant"
  )
})

test_that("a mix draws fast guesses only when it names them, in proportion", {
  withr::local_seed(127)
  d <- do.call(r_contaminated, c(
    list(4000,
      process = "mixed", rate = 0.5,
      mix = c(
        fast_guess = 3, delay = 1, informationless = 0, leading_edge = 0
      )
    ),
    guess_args
  ))
  contaminants <- d$process[d$contaminant]
  expect_setequal(unique(contaminants), c("delay", "fast_guess"))
  expect_lt(
    abs(mean(contaminants == "fast_guess") - 0.75),
    5 * se_share(0.75, length(contaminants))
  )

  # the order of the names does not change the data
  w <- c(leading_edge = 2, delay = 1, informationless = 1, fast_guess = 3)
  withr::local_seed(128)
  a <- do.call(r_contaminated, c(
    list(300, process = "mixed", rate = 0.4, mix = w),
    guess_args
  ))
  withr::local_seed(128)
  b <- do.call(r_contaminated, c(
    list(300, process = "mixed", rate = 0.4, mix = rev(w)),
    guess_args
  ))
  expect_identical(a, b)

  # without the name, never: default, positional and named three
  for (mix in list(
    c(1, 1, 1),
    c(leading_edge = 1, delay = 1, informationless = 1)
  )) {
    d <- r_contaminated(2000, process = "mixed", rate = 0.5, mix = mix)
    expect_false("fast_guess" %in% d$process)
  }
  d <- r_contaminated(2000, process = "mixed", rate = 0.5)
  expect_false("fast_guess" %in% d$process)
})

test_that("a mix that gives fast guesses no weight needs no guess times", {
  withr::local_seed(129)
  d <- r_contaminated(
    300,
    process = "mixed", rate = 0.5,
    mix = c(leading_edge = 1, delay = 1, informationless = 1, fast_guess = 0)
  )
  expect_false("fast_guess" %in% d$process)
  expect_gt(sum(d$contaminant), 0L)
})

test_that("the guess times are asked for when guesses can be drawn", {
  needed <- paste0(
    "'guess_mean' and 'guess_sd' must be given when the process is ",
    "fast_guess, or when 'mix' gives fast_guess a weight above 0."
  )
  expect_error(r_contaminated(10, process = "fast_guess"), needed, fixed = TRUE)
  expect_error(
    r_contaminated(10, process = "fast_guess", guess_mean = 0.26),
    needed,
    fixed = TRUE
  )
  expect_error(
    r_contaminated(10, process = "fast_guess", guess_sd = 0.05),
    needed,
    fixed = TRUE
  )
  expect_error(
    r_contaminated(
      10,
      process = "mixed",
      mix = c(leading_edge = 0, delay = 0, informationless = 0, fast_guess = 1)
    ),
    needed,
    fixed = TRUE
  )
  # another process, or a zero weight, needs neither, and ignores them
  withr::local_seed(130)
  plain <- r_contaminated(100, process = "delay", rate = 0.3)
  withr::local_seed(130)
  given <- do.call(r_contaminated, c(
    list(100, process = "delay", rate = 0.3, guess_accuracy = 0.9),
    guess_args
  ))
  expect_identical(given, plain)
})

test_that("the guess arguments are checked, whichever process is drawn", {
  expect_error(
    r_contaminated(10, process = "delay", guess_mean = 0),
    "'guess_mean' must be a single number in (0, Inf).",
    fixed = TRUE
  )
  expect_error(
    r_contaminated(10, guess_mean = c(0.2, 0.3)),
    "'guess_mean' must be a single number in (0, Inf).",
    fixed = TRUE
  )
  expect_error(
    r_contaminated(10, guess_mean = Inf),
    "'guess_mean' must be a single number in (0, Inf).",
    fixed = TRUE
  )
  expect_error(
    r_contaminated(
      10,
      process = "fast_guess", guess_mean = 0.26, guess_sd = -1
    ),
    "'guess_sd' must be a single number in (0, Inf).",
    fixed = TRUE
  )
  expect_error(
    r_contaminated(10, guess_accuracy = 1.1),
    "'guess_accuracy' must be a single number in [0, 1].",
    fixed = TRUE
  )
  expect_error(
    r_contaminated(10, guess_accuracy = NA_real_),
    "'guess_accuracy' must be a single number in [0, 1].",
    fixed = TRUE
  )
  expect_no_error(r_contaminated(10, guess_accuracy = 0))
  expect_no_error(r_contaminated(10, guess_accuracy = 1))
})

test_that("a mix of four weights must name all four processes", {
  expect_error(
    r_contaminated(10, process = "mixed", mix = c(1, 1, 1, 1)),
    paste0(
      "A 'mix' of four weights must name them: leading_edge, delay, ",
      "informationless and fast_guess."
    ),
    fixed = TRUE
  )
  each_once <- paste0(
    "A 'mix' of four weights must name leading_edge, delay, ",
    "informationless and fast_guess, each once."
  )
  expect_error(
    r_contaminated(10, mix = c(a = 1, b = 1, c = 1, d = 1)),
    each_once,
    fixed = TRUE
  )
  expect_error(
    r_contaminated(
      10,
      mix = c(leading_edge = 1, delay = 1, delay = 1, fast_guess = 1)
    ),
    each_once,
    fixed = TRUE
  )
  # a vector with only some of its entries named
  expect_error(
    r_contaminated(
      10,
      mix = c(leading_edge = 1, delay = 1, informationless = 1, 1)
    ),
    each_once,
    fixed = TRUE
  )
  expect_error(
    r_contaminated(
      10,
      mix = c(delay = 1, informationless = 1, fast_guess = 1)
    ),
    paste0(
      "A 'mix' that names fast_guess must name all four processes: ",
      "leading_edge, delay, informationless and fast_guess."
    ),
    fixed = TRUE
  )
  # a length other than three or four is refused with the length message
  expect_error(
    r_contaminated(10, mix = c(1, 1, 1, 1, 1)),
    "'mix' must be three non-negative weights",
    fixed = TRUE
  )
})

test_that("the messages about invalid values and about mix read as stated", {
  expect_error(
    r_contaminated(10, process = "x"),
    paste0(
      "'process' must be one of \"leading_edge\", \"delay\", ",
      "\"informationless\", \"fast_guess\", \"mixed\"."
    ),
    fixed = TRUE
  )
  expect_error(
    r_contaminated(10, mix = c(1, 1)),
    paste0(
      "'mix' must be three non-negative weights for leading_edge, delay, ",
      "and informationless, in that order, or four named weights that also ",
      "include fast_guess."
    ),
    fixed = TRUE
  )
  expect_error(
    r_contaminated(10, mix = c(1, 1, -1)),
    "or four named weights that also include fast_guess.",
    fixed = TRUE
  )
})

test_that("a mix naming fast guesses at weight 0 changes the stream", {
  w3 <- c(leading_edge = 1, delay = 1, informationless = 1)
  w4 <- c(w3, fast_guess = 0)
  withr::local_seed(131)
  three <- r_contaminated(300, process = "mixed", rate = 0.5, mix = w3)
  withr::local_seed(131)
  four <- r_contaminated(
    300,
    process = "mixed", rate = 0.5, mix = w4,
    guess_mean = 0.262, guess_sd = 0.051
  )
  expect_false(isTRUE(all.equal(three, four)))
  expect_false("fast_guess" %in% four$process)
})

test_that("the new arguments come last, so positional calls are unchanged", {
  expect_identical(
    names(formals(r_contaminated))[13:16],
    c("dt", "guess_mean", "guess_sd", "guess_accuracy")
  )
  args <- list(
    100, "ddm", "delay", 0.3, list(), 0, "min", 0.3, 0, 2, 0,
    c(1, 1, 1) / 3, 0.001
  )
  withr::local_seed(132)
  positional <- do.call(r_contaminated, args)
  withr::local_seed(132)
  named <- r_contaminated(
    100,
    generator = "ddm", process = "delay", rate = 0.3, dt = 0.001
  )
  expect_identical(positional, named)
  withr::local_seed(133)
  fifth <- do.call(r_contaminated, c(args, list(0.262, 0.051, 1)))
  expect_false(any(fifth$process == "fast_guess"))
})

test_that("the guess arguments are asked for and checked at a rate of 0", {
  expect_error(
    r_contaminated(10, process = "fast_guess", rate = 0),
    "'guess_mean' and 'guess_sd' must be given",
    fixed = TRUE
  )
  expect_error(
    r_contaminated(
      10,
      process = "fast_guess", rate = 0,
      guess_mean = 0.26, guess_sd = c(0.05, 0.1)
    ),
    "'guess_sd' must be a single number in (0, Inf).",
    fixed = TRUE
  )
  expect_no_error(
    r_contaminated(
      10,
      process = "fast_guess", rate = 0, guess_mean = 0.26, guess_sd = 0.05
    )
  )
})

test_that("guess_accuracy is the probability that response is 1 at any drift", {
  withr::local_seed(134)
  d <- r_contaminated(
    3000,
    par = list(drift = -1.5), process = "fast_guess", rate = 0.5,
    guess_mean = 0.262, guess_sd = 0.051, guess_accuracy = 0.9
  )
  g <- fast_guesses(d)
  expect_lt(abs(mean(g$response) - 0.9), 5 * se_share(0.9, nrow(g)))
  # the clean trials of that core mostly end at the lower boundary
  expect_lt(mean(d$response[!d$contaminant]), 0.3)
})

test_that("the diffusion sampler closes out stragglers, dropping none", {
  withr::local_seed(109)
  # zero drift and a wide boundary: nothing crosses in three steps
  d <- .r_ddm(
    25,
    drift = 0, bound = 4, ndt = 0.3, dt = 0.01, max_steps = 3
  )
  expect_equal(nrow(d), 25L)
  expect_equal(d$rt, rep(0.3 + 3 * 0.01, 25))
  expect_true(all(d$response %in% c(0L, 1L)))
})

test_that("r_contaminated() rejects arguments it cannot use", {
  expect_error(r_contaminated(0), "'n' must be")
  expect_error(r_contaminated(10, generator = "lba"), "should be one of")
  # the message names the range, so a check on the wrong range fails here
  expect_error(
    r_contaminated(10, st0 = -1),
    "'st0' must be a single number in \\[0,"
  )
  expect_no_error(r_contaminated(10, st0 = 0))
  expect_error(
    r_contaminated(10, anticipation_depth = 0),
    "'anticipation_depth'"
  )
  expect_error(r_contaminated(10, delay_min = 2, delay_max = 1), "must exceed")
  expect_error(r_contaminated(10, lapse_prop = 2), "'lapse_prop'")
  expect_error(
    r_contaminated(10, dt = 0),
    "'dt' must be a single number in \\(0,"
  )
  expect_no_error(r_contaminated(10, dt = 0.01))
  expect_error(r_contaminated(10, mix = c(1, 1)), "'mix' must be three")
  expect_error(r_contaminated(10, mix = c(0, 0, 0)), "'mix' must be three")
  expect_error(r_contaminated(10, mix = c(-1, 1, 1)), "'mix' must be three")
  expect_error(r_contaminated(10, par = 1), "'par' must be a list")
  expect_error(r_contaminated(10, par = list(speed = 1)), "Unknown 'par'")
  expect_error(r_contaminated(10, par = list(zr = 1)), "'par\\$zr'")
  expect_error(
    r_contaminated(10, generator = "rdm", par = list(drift = 1)),
    "two positive drifts"
  )
})

# ---- across-trial variability in drift and start point ----------------------

# Probability of the upper boundary for one drift and one start point at a
# diffusion coefficient of 1: one minus the probability of the lower boundary
# in Equation B2 of Ratcliff and Tuerlinckx (2002, Appendix B). The two
# functions below average it over a normal drift (their Equation B3) and over
# a uniform start point; neither uses the sampler.
p_upper <- function(drift, bound, start) {
  (1 - exp(-2 * drift * start)) / (1 - exp(-2 * drift * bound))
}

# At a start point midway between the bounds, p_upper() is the accuracy of
# the EZ forward equations, 1 / (1 + exp(-drift * bound)), which has no 0 / 0
# at a drift of 0.
accuracy_with_sv <- function(drift, bound, sv) {
  stats::integrate(
    function(x) stats::plogis(x * bound) * stats::dnorm(x, drift, sv),
    -Inf, Inf,
    rel.tol = 1e-10
  )$value
}

accuracy_with_szr <- function(drift, bound, zr, szr) {
  lowest <- bound * (zr - szr / 2)
  highest <- bound * (zr + szr / 2)
  stats::integrate(
    function(start) p_upper(drift, bound, start), lowest, highest,
    rel.tol = 1e-10
  )$value / (highest - lowest)
}

# Both together: accuracy_with_szr() averaged over the normal drift. The
# limits are 8 standard deviations from the mean drift, beyond which the
# normal density carries less than 2e-15.
accuracy_with_both <- function(drift, bound, zr, sv, szr) {
  stats::integrate(
    function(x) {
      at_each_drift <- vapply(
        x, accuracy_with_szr, numeric(1),
        bound = bound, zr = zr, szr = szr
      )
      at_each_drift * stats::dnorm(x, drift, sv)
    },
    drift - 8 * sv, drift + 8 * sv,
    rel.tol = 1e-10
  )$value
}

slow_core <- list(drift = 1, bound = 1.5)

test_that("sv and szr at 0 return what the call without them returns", {
  expect_identical(names(formals(r_contaminated))[17:18], c("sv", "szr"))
  calls <- list(
    list(generator = "ddm", process = "mixed", st0 = 0.1),
    list(generator = "rdm", process = "mixed", st0 = 0.1),
    list(generator = "ddm", process = "informationless", lapse_prop = 0.5)
  )
  for (args in calls) {
    args <- c(list(300, rate = 0.3), args)
    withr::local_seed(135)
    without <- do.call(r_contaminated, args)
    next_without <- stats::runif(1)
    withr::local_seed(135)
    at_zero <- do.call(r_contaminated, c(args, list(sv = 0, szr = 0)))
    next_at_zero <- stats::runif(1)
    expect_identical(at_zero, without)
    expect_identical(next_at_zero, next_without)
  }
})

test_that("a diffusion without variability draws only the steps of its walk", {
  # zero drift and a wide boundary: nothing crosses in three steps, so the
  # walk draws three normal numbers per trial and the sampler nothing else
  walk_only <- function(...) {
    withr::local_seed(136)
    .r_ddm(25, drift = 0, bound = 4, ndt = 0.3, dt = 0.01, max_steps = 3, ...)
    stats::runif(1)
  }
  withr::local_seed(136)
  stats::rnorm(75)
  after_the_walk <- stats::runif(1)
  expect_identical(walk_only(), after_the_walk)
  expect_identical(walk_only(sv = 0, szr = 0), after_the_walk)
  expect_false(identical(walk_only(sv = 0.5), after_the_walk))
  expect_false(identical(walk_only(szr = 0.5), after_the_walk))
})

test_that("sv is the standard deviation of the per-trial drift", {
  withr::local_seed(137)
  d <- r_contaminated(4e4, rate = 0, par = slow_core, sv = 1.5, dt = 5e-4)
  # Expected accuracy .7013, against .8176 without variability and .7246 if
  # 1.5 were a variance. The sampler minus the expected value over 20 seeds:
  # mean +0.0012 (the step bias), range -0.0023 to +0.0048; the binomial SD
  # at this size is 0.0023. The bound is 4.7 SD above that mean, and the
  # variance reading 5 SD beyond the bound.
  expect_lt(abs(mean(d$response) - accuracy_with_sv(1, 1.5, 1.5)), 0.012)
})

test_that("szr is the full width of the start-point range around zr", {
  withr::local_seed(138)
  d <- r_contaminated(4e4, rate = 0, par = slow_core, szr = 0.9, dt = 5e-4)
  # Expected accuracy .7395. A range of half the width would give .7993, and
  # an absolute range of 0.9 at this bound of 1.5 would give .7846. The sampler
  # minus the expected value over 20 seeds: mean +0.0060, SD 0.0023, range
  # +0.0011 to +0.0095; the bound is 6 SD above that mean and the nearer
  # wrong reading 13 SD beyond it.
  expect_lt(abs(mean(d$response) - accuracy_with_szr(1, 1.5, 0.5, 0.9)), 0.020)

  # Off centre: expected .5833, against .6245 with every trial at zr and
  # .8308 for a range that starts at zr. Over 20 seeds the difference had
  # mean +0.0111; the binomial SD at the 2e4 drawn here is 0.0035, which puts
  # the bound 4.8 SD above that mean and the nearer wrong reading 6 SD
  # beyond the bound.
  d <- r_contaminated(
    2e4,
    rate = 0, par = c(slow_core, list(zr = 0.3)), szr = 0.5, dt = 5e-4
  )
  expect_lt(abs(mean(d$response) - accuracy_with_szr(1, 1.5, 0.3, 0.5)), 0.028)
})

test_that("sv and szr together give the accuracy of both spreads", {
  withr::local_seed(145)
  d <- r_contaminated(
    4e4,
    rate = 0, par = slow_core, sv = 1.5, szr = 0.9, dt = 5e-4
  )
  # Expected accuracy .6648, against .7013 if the range were dropped, .7395
  # if the spread of the drift were, and .6117 if the range widened that
  # spread by its own size. The sampler minus the expected value over 20
  # seeds: mean +0.0028, SD 0.0025; the bound is 4.9 SD above that mean and
  # the nearest of the three readings 9 SD beyond the bound.
  expect_lt(
    abs(mean(d$response) - accuracy_with_both(1, 1.5, 0.5, 1.5, 0.9)), 0.015
  )
})

test_that("sv and szr agree with rtdists", {
  # rtdists::rdiffusion() has a diffusion constant `s` of 1 by default, the
  # scale of this sampler. Its `sv` is the standard deviation of a normal
  # drift. Its `sz` is the range of a uniform start point with mean `z`, and
  # both are absolute (its help: "now absolute and not relative"), so szr
  # corresponds to sz = szr * a and zr to z = zr * a.
  skip_on_cran()
  skip_if_not_installed("rtdists")
  compared <- function(rt, upper) {
    c(
      accuracy = mean(upper),
      correct = stats::quantile(rt[upper], c(.1, .5, .9)),
      error = stats::quantile(rt[!upper], c(.1, .5, .9))
    )
  }
  difference <- function(sv, szr) {
    d <- r_contaminated(
      1e5,
      rate = 0, par = slow_core, sv = sv, szr = szr, dt = 5e-4
    )
    r <- rtdists::rdiffusion(
      1e5,
      a = 1.5, v = 1, t0 = 0.30, z = 0.75, sv = sv, sz = szr * 1.5
    )
    compared(d$rt, d$response == 1L) - compared(r$rt, r$response == "upper")
  }
  expect_within <- function(diff, bound) {
    for (i in seq_along(diff)) {
      expect_lt(
        abs(diff[[i]]), bound[[i]],
        label = sprintf("%s differs by %.4f, which", names(diff)[i], diff[[i]])
      )
    }
  }
  # Each bound is at least 4.5 SD above the mean difference of 10 seeded
  # comparisons at this size; the sampler is late by its step bias. With
  # sv = 1.5 the accuracy differed by +0.0005 (SD 0.0019) and the median
  # correct time by +0.0069 s (SD 0.0014); a variance reading moves them by
  # +0.023 and +0.018 s. With szr = 0.9 they differed by +0.0057 (SD 0.0024)
  # and +0.0127 s (SD 0.0017); a range of half the width moves them by +0.060
  # and +0.070 s, an absolute one by +0.045 and +0.054 s. With both they
  # differed by +0.0034 (SD 0.0021) and +0.0090 s (SD 0.0012); rdiffusion()
  # without the range is off by +0.037 and +0.067 s, without the spread of
  # the drift by +0.075 and +0.056 s.
  withr::local_seed(139)
  expect_within(
    difference(sv = 1.5, szr = 0),
    c(0.010, 0.008, 0.014, 0.060, 0.011, 0.025, 0.080)
  )
  expect_within(
    difference(sv = 0, szr = 0.9),
    c(0.018, 0.008, 0.022, 0.060, 0.006, 0.020, 0.070)
  )
  expect_within(
    difference(sv = 1.5, szr = 0.9),
    c(0.014, 0.008, 0.016, 0.050, 0.007, 0.028, 0.080)
  )
})

test_that("errors are slower than correct responses with sv, faster with szr", {
  error_minus_correct <- function(...) {
    d <- r_contaminated(3e4, rate = 0, ...)
    mean(d$rt[d$response == 0L]) - mean(d$rt[d$response == 1L])
  }
  withr::local_seed(140)
  # mean error time minus mean correct time over 20 seeds, in seconds: +0.056
  # (SD 0.0035) with sv = 1, -0.041 (SD 0.0040) with szr = 0.6, and +0.0003
  # (SD 0.0038) with neither, so each threshold is more than 5 SD from both
  expect_gt(error_minus_correct(sv = 1), 0.03)
  expect_lt(error_minus_correct(szr = 0.6), -0.02)
})

test_that("a start-point range that reaches a bound is refused", {
  expect_error(
    r_contaminated(10, par = list(zr = 0.3), szr = 0.9),
    paste0(
      "'szr' (0.9) must leave the start point between the bounds: with ",
      "'par$zr' (0.3) the range must be below 0.6, twice the distance from ",
      "'par$zr' to the nearer bound, because the per-trial start point is ",
      "uniform on zr +/- szr / 2 of the bound and would reach a bound on ",
      "some trials."
    ),
    fixed = TRUE
  )
  # a range that ends exactly on a bound, at either end
  expect_error(
    r_contaminated(10, par = list(zr = 0.3), szr = 0.6),
    "'szr' (0.6) must leave the start point between the bounds",
    fixed = TRUE
  )
  expect_error(
    r_contaminated(10, par = list(zr = 0.7), szr = 0.6),
    "with 'par$zr' (0.7) the range must be below 0.6,",
    fixed = TRUE
  )
  expect_error(
    r_contaminated(10, par = list(zr = 0.9), szr = 0.2),
    "with 'par$zr' (0.9) the range must be below 0.2,",
    fixed = TRUE
  )
  withr::local_seed(141)
  for (zr in c(0.3, 0.7)) {
    d <- r_contaminated(
      2000,
      rate = 0, par = list(zr = zr), szr = 0.6 - 1e-9, dt = 0.01
    )
    expect_identical(nrow(d), 2000L)
    expect_gt(min(d$rt), 0.30)
  }
  # against the default zr of 0.5, any range below 1 is inside
  expect_no_error(r_contaminated(10, szr = 0.999))
})

test_that("sv and szr must each be one number in their range", {
  sv_text <- "'sv' must be a single number in [0, Inf)."
  szr_text <- "'szr' must be a single number in [0, 1)."
  for (bad in list(-1, NA, NA_real_, Inf, c(1, 2), "1", NULL)) {
    expect_error(r_contaminated(10, sv = bad), sv_text, fixed = TRUE)
  }
  for (bad in list(-0.1, 1, 1.5, NA, NA_real_, c(0.1, 0.2), "0.1", NULL)) {
    expect_error(r_contaminated(10, szr = bad), szr_text, fixed = TRUE)
  }
  # whichever process is drawn, and at a rate of 0
  expect_error(
    r_contaminated(10, process = "delay", rate = 0, sv = -1),
    sv_text,
    fixed = TRUE
  )
})

test_that("the racing generator refuses variability above 0 and accepts 0", {
  refusal <- paste0(
    "Across-trial variability in drift and start point is available for the ",
    "ddm generator only; for the rdm generator 'sv' and 'szr' must be 0."
  )
  withr::local_seed(142)
  before <- .Random.seed
  expect_error(
    r_contaminated(10, generator = "rdm", sv = 1), refusal,
    fixed = TRUE
  )
  expect_error(
    r_contaminated(10, generator = "rdm", szr = 0.2), refusal,
    fixed = TRUE
  )
  expect_identical(.Random.seed, before)
  withr::local_seed(143)
  without <- r_contaminated(200, generator = "rdm", rate = 0.2)
  withr::local_seed(143)
  at_zero <- r_contaminated(200, generator = "rdm", rate = 0.2, sv = 0, szr = 0)
  expect_identical(at_zero, without)
})

test_that("a lapse scales the spread of the drift with the drift", {
  lapses <- function(n, lapse_prop, sv = 1.5, szr = 0, par = slow_core) {
    d <- r_contaminated(
      n,
      process = "informationless", rate = 0.9, lapse_prop = lapse_prop,
      par = par, sv = sv, szr = szr, dt = 5e-4
    )
    d[d$contaminant, ]
  }
  withr::local_seed(144)
  # A quarter of the evidence, of a drift of 3 spread by 3 at a bound of 2, is
  # a drift of 0.75 with a standard deviation of 0.75: expected accuracy
  # .7457, against .6670 if the spread were scaled by the root of lapse_prop,
  # .5947 if it stayed at 3, .8176 if the redraw had none and .8309 if
  # nothing were scaled. Over 20 seeds the sampler was above it by 0.0015 (SD
  # 0.0024); the binomial SD of the 27000 lapses is 0.0027, so the bound is 5
  # SD above that mean and the nearest other reading 23 SD beyond it.
  quarter <- lapses(3e4, 0.25, sv = 3, par = list(drift = 3, bound = 2))
  expect_lt(
    abs(mean(quarter$response) - accuracy_with_sv(0.75, 2, 0.75)), 0.015
  )

  # full evidence is the clean process, variability included: .7013, against
  # .8176 for a redraw without it (20 seeds at 4e4: +0.0020, SD 0.0020)
  clean <- lapses(1e4, 1)
  expect_lt(abs(mean(clean$response) - accuracy_with_sv(1, 1.5, 1.5)), 0.025)

  # no evidence is a drift of exactly 0: chance, and a mean decision time of
  # bound^2 / 4, here 0.5625 s on top of the ndt of 0.30 s. With drifts still
  # spread by 1.5 the mean time would be 0.747 s. 20 seeds at 4e4 gave 0.8819
  # s (SD 0.0019), late by the step bias.
  none <- lapses(1e4, 0)
  expect_lt(abs(mean(none$response) - 0.5), 0.03)
  expect_lt(abs(mean(none$rt) - (0.30 + 1.5^2 / 4)), 0.05)

  # nor does a lapse without evidence lose the range. At a drift of 0 the
  # accuracy is zr whatever the range, and the mean decision time is
  # bound^2 * (zr * (1 - zr) - szr^2 / 12), here 0.4106 s against the 0.5625
  # s of a fixed start point. 20 seeds at 1e4 gave a mean time above it by
  # 0.0208 s (SD 0.0043), the step bias again.
  none_ranged <- lapses(1e4, 0, szr = 0.9)
  expect_lt(abs(mean(none_ranged$response) - 0.5), 0.03)
  expect_lt(
    abs(mean(none_ranged$rt) - (0.30 + 1.5^2 * (0.25 - 0.9^2 / 12))), 0.05
  )

  # the start point is not evidence: a lapse keeps its range. Expected .7395
  # at full evidence, against .8176 for a redraw from a fixed start point;
  # the sampler is above it by 0.0060 and the binomial SD of the 9000 lapses
  # is 0.0046, so the bound is 5 SD above that mean.
  ranged <- lapses(1e4, 1, sv = 0, szr = 0.9)
  expect_lt(
    abs(mean(ranged$response) - accuracy_with_szr(1, 1.5, 0.5, 0.9)), 0.030
  )
})
