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

test_that("the process choices and the default mix name the same processes", {
  choices <- eval(formals(r_contaminated)$process)
  default_mix <- eval(formals(r_contaminated)$mix)
  expect_identical(choices, c(names(default_mix), "mixed"))
  withr::local_seed(120)
  for (p in setdiff(choices, "mixed")) {
    d <- r_contaminated(100, process = p, rate = 0.3)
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
