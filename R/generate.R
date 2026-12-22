# Generation with ground truth. Only r_contaminated() is exported; the
# samplers, the observable-space matching solver, and the contaminant machinery
# are internal.
#
# Two generators produce data -- a diffusion decision model and a two-
# accumulator Wald race -- and both are matched on the observables (mean RT,
# RT variance, accuracy) rather than on parameters, because observables are
# what a researcher can see. (mean_rt, var_rt, accuracy) are exactly the EZ
# sufficient statistics, so on clean data without across-trial variability in
# drift and start point the two matched generators yield identical EZ
# parameters by construction, and any downstream difference is attributable to
# preprocessing interacting with distributional shape.

# The processes a mixed draw chooses between, in the order an unnamed `mix`
# weights them. The default draw samples exactly this set, in this order; a
# `mix` of four named weights adds "fast_guess" after it, and only then.
.contaminant_processes <- c("leading_edge", "delay", "informationless")

# First-principles diffusion sampler: Euler-Maruyama with a small step.
# Distributional equivalence against rtdists is pinned in the test suite.
# `ndt` is the MEAN non-decision time; `st0 > 0` draws per-trial values from
# U(ndt - st0/2, ndt + st0/2), the centred (Ratcliff) parameterization, so the
# mean RT is invariant in st0 and only the leading edge smears.
.r_ddm <- function(n, drift, bound, ndt, zr = 0.5, st0 = 0,
                   dt = 0.001, max_steps = ceiling(20 / dt),
                   sv = 0, szr = 0) {
  # A per-trial drift is normal around `drift` with standard deviation `sv`; a
  # per-trial start point is uniform around `zr` with full width `szr`, `zr`
  # and `szr` being proportions of the bound. A spread of 0 takes the branch
  # that draws nothing, so that a call without them consumes the random
  # numbers it always did.
  per_trial_drift <- sv > 0
  if (per_trial_drift) drift <- stats::rnorm(n, drift, sv)
  x <- if (szr > 0) {
    bound * (zr + szr * (stats::runif(n) - 0.5))
  } else {
    rep(zr * bound, n)
  }
  dec <- numeric(n)
  upper <- logical(n)
  alive <- seq_len(n)
  # the diffusion scale is 1, the convention of the EZ equations the
  # generators are matched with
  sd_step <- sqrt(dt)
  step <- 0L
  while (length(alive) > 0L && step < max_steps) {
    step <- step + 1L
    x[alive] <- x[alive] +
      (if (per_trial_drift) drift[alive] else drift) * dt +
      stats::rnorm(length(alive), 0, sd_step)
    hit_up <- x[alive] >= bound
    done <- hit_up | x[alive] <= 0
    if (any(done)) {
      idx <- alive[done]
      dec[idx] <- step * dt
      upper[idx] <- hit_up[done]
      alive <- alive[!done]
    }
  }
  # Stragglers past max_steps (20 s of decision time by default) are
  # vanishingly rare for any parameter set this package generates from; they
  # are closed out at the nearer boundary rather than dropped, so nrow stays n.
  if (length(alive) > 0L) {
    dec[alive] <- max_steps * dt
    upper[alive] <- x[alive] >= bound / 2
  }
  ndt_i <- if (st0 > 0) {
    stats::runif(n, ndt - st0 / 2, ndt + st0 / 2)
  } else {
    ndt
  }
  data.frame(rt = dec + ndt_i, response = as.integer(upper))
}

# Racing diffusion: two independent single-boundary Wald accumulators, shared
# bound, winner takes the trial. Exact inverse-Gaussian draws (no time grid):
# the first-passage time of a drift-v diffusion through bound b is
# IG(mu = b/v, lambda = b^2). `drift` is c(correct, error).
.r_rdm <- function(n, drift, bound, ndt, st0 = 0) {
  t_correct <- .rinvgauss(n, bound / drift[1], bound^2)
  t_error <- .rinvgauss(n, bound / drift[2], bound^2)
  upper <- t_correct < t_error
  ndt_i <- if (st0 > 0) {
    stats::runif(n, ndt - st0 / 2, ndt + st0 / 2)
  } else {
    ndt
  }
  data.frame(
    rt = pmin(t_correct, t_error) + ndt_i,
    response = as.integer(upper)
  )
}

# One entry point for both generators, so the contaminant machinery does not
# carry a switch() at every call site.
.r_core <- function(n, generator, par, st0, dt, sv = 0, szr = 0) {
  switch(generator,
    ddm = .r_ddm(
      n, par$drift, par$bound, par$ndt,
      zr = par$zr, st0 = st0, dt = dt, sv = sv, szr = szr
    ),
    rdm = .r_rdm(n, par$drift, par$bound, par$ndt, st0 = st0)
  )
}

# The closed-form EZ observables of an unbiased diffusion (Wagenmakers et al.,
# 2007, with s = 1): the exact inverse of ez_ddm(), which the test suite pins.
.ez_forward <- function(drift, bound, ndt) {
  y <- exp(-drift * bound)
  pc <- 1 / (1 + y)
  mdt <- (bound / (2 * drift)) * (1 - y) / (1 + y)
  vdt <- (bound / (2 * drift^3)) *
    (1 - 2 * (bound * drift) * y - y^2) / (1 + y)^2
  c(mean_rt = ndt + mdt, var_rt = vdt, accuracy = pc)
}

# Correct-trial decision-time moments of the Wald race, by numerical
# integration of the winner's defective density -- deterministic, so the
# matching solver optimizes a smooth surface with no common-random-numbers
# machinery needed.
.race_dt_moments <- function(v_correct, v_error, bound) {
  mu_c <- bound / v_correct
  mu_e <- bound / v_error
  lambda <- bound^2
  upper <- max(mu_c + 8 * sqrt(mu_c^3 / lambda), mu_e) * 4 + 5
  win_density <- function(t) {
    .dinvgauss(t, mu_c, lambda) * (1 - .pinvgauss(t, mu_e, lambda))
  }
  moment <- function(fun) {
    stats::integrate(function(t) fun(t) * win_density(t),
      lower = 0, upper = upper, rel.tol = 1e-8,
      stop.on.error = FALSE
    )$value
  }
  pc <- moment(function(t) rep(1, length(t)))
  if (!is.finite(pc) || pc <= 0) {
    return(c(accuracy = NA_real_, mean_dt = NA_real_, sd_dt = NA_real_))
  }
  m1 <- moment(identity) / pc
  m2 <- moment(function(t) t^2) / pc
  c(
    accuracy = pc, mean_dt = m1,
    sd_dt = sqrt(max(m2 - m1^2, 0))
  )
}

# Return generator parameters that hit a target (mean_rt, var_rt, accuracy),
# subject to the plausibility constraint that the non-decision time falls in
# `ndt_range` (default: the published Ter range of Matzke & Wagenmakers, 2009).
# The constraint is the point: matching the race to a DDM *without* it drives
# t0 to ~0.02 s -- an exact match on observables that no fitted racing model
# would produce. Cells that cannot be hit under the constraint are refused
# with an error rather than silently approximated.
#
# ddm: closed-form EZ inversion -- (var_rt, accuracy) fix drift and bound
#   uniquely, mean_rt then fixes ndt. Deterministic and exact.
# rdm: the race family is closed under time scaling, so its shape space is
#   two-dimensional -- the drift ratio and the drift-bound product -- and the
#   shape fixes accuracy and the decision-time coefficient of variation. The
#   solver optimizes the shape to hit the target accuracy, matches sd(RT)
#   exactly by scale, and lets the implied ndt fall where the mean demands;
#   a penalty keeps that ndt inside `ndt_range`. Deterministic (integrated
#   moments, fixed starts), no simulation in the loop.
.match_observables <- function(mean_rt, var_rt, accuracy,
                               generator = c("ddm", "rdm"),
                               ndt_range = c(0.206, 0.942)) {
  generator <- match.arg(generator)
  .check_scalar(mean_rt, "mean_rt", lower = 0, incl_lower = FALSE)
  .check_scalar(var_rt, "var_rt", lower = 0, incl_lower = FALSE)
  .check_scalar(accuracy, "accuracy",
    lower = 0.5, upper = 1,
    incl_lower = FALSE, incl_upper = FALSE
  )

  if (generator == "ddm") {
    inv <- ez_ddm(mean_rt, var_rt, accuracy, n_trials = 1e6)
    if (inv$ndt < ndt_range[1] || inv$ndt > ndt_range[2]) {
      stop(
        "The ddm generator can only hit this target with an implied ",
        "non-decision time of ", round(inv$ndt, 3), " s, outside the ",
        "plausible range [", ndt_range[1], ", ", ndt_range[2], "]. ",
        "Pick a target cell inside the jointly attainable region.",
        call. = FALSE
      )
    }
    return(list(
      generator = "ddm",
      par = list(
        drift = inv$drift, bound = inv$bound, ndt = inv$ndt, zr = 0.5
      ),
      observables = .ez_forward(inv$drift, inv$bound, inv$ndt)
    ))
  }

  sd_t <- sqrt(var_rt)
  shape_loss <- function(p) {
    r <- stats::plogis(p[1])
    w <- exp(p[2])
    o <- .race_dt_moments(1, r, w)
    if (!all(is.finite(o))) {
      return(1e6)
    }
    k <- sd_t / o[["sd_dt"]] # time scale that matches sd(RT) exactly
    t0 <- mean_rt - k * o[["mean_dt"]] # ndt then follows from the mean
    outside <- max(0, ndt_range[1] - t0) + max(0, t0 - ndt_range[2])
    ((o[["accuracy"]] - accuracy) / 0.002)^2 + (outside / 0.005)^2
  }
  starts <- expand.grid(
    r = stats::qlogis(c(0.25, 0.55, 0.85)),
    w = log(c(0.5, 2, 8))
  )
  best <- NULL
  for (i in seq_len(nrow(starts))) {
    fit <- stats::optim(
      c(starts$r[i], starts$w[i]), shape_loss,
      method = "Nelder-Mead",
      control = list(maxit = 400, reltol = 1e-10)
    )
    if (is.null(best) || fit$value < best$value) best <- fit
  }
  r <- stats::plogis(best$par[1])
  w <- exp(best$par[2])
  o <- .race_dt_moments(1, r, w)
  k <- sd_t / o[["sd_dt"]]
  t0 <- mean_rt - k * o[["mean_dt"]]
  attained <- abs(o[["accuracy"]] - accuracy) <= 0.005 &&
    t0 >= ndt_range[1] - 1e-8 && t0 <= ndt_range[2] + 1e-8
  if (!attained) {
    stop(
      "The target (mean_rt = ", mean_rt, ", var_rt = ", var_rt,
      ", accuracy = ", accuracy, ") is not attainable for the rdm ",
      "generator with a non-decision time in [", ndt_range[1], ", ",
      ndt_range[2], "]. Pick a target cell inside the jointly ",
      "attainable region.",
      call. = FALSE
    )
  }
  # undo the base parameterization (v_correct = 1, v_error = r, bound = w):
  # scaling time by k multiplies the bound by sqrt(k), divides drifts by it
  par <- list(
    drift = c(1, r) / sqrt(k),
    bound = sqrt(k) * w,
    ndt = min(max(t0, ndt_range[1]), ndt_range[2])
  )
  list(
    generator = "rdm",
    par = par,
    observables = c(
      mean_rt = t0 + k * o[["mean_dt"]],
      var_rt = (k * o[["sd_dt"]])^2,
      accuracy = o[["accuracy"]]
    )
  )
}

# Degrade the quality of the evidence while holding the speed of processing
# fixed; prop = 1 is the clean process, prop = 0 a complete lapse at chance
# accuracy with finishing times still inside the core's range.
#
# ddm: drift IS the signed evidence difference, so drift -> prop * drift.
#
# rdm: zero drift is NOT the racing analogue of a complete lapse. A Wald
# accumulator's mean finishing time is bound/drift, which diverges as the
# drift goes to 0 -- a zero-drift race never terminates. What chance accuracy
# means in a race is that the two accumulators are equally fast, not that
# nothing accumulates. So scale the evidence DIFFERENCE delta = v1 - v2 while
# holding the total processing rate vbar = (v1 + v2)/2 fixed:
# (v1, v2) -> (vbar + prop * delta/2, vbar - prop * delta/2).
.lapse_pars <- function(par, generator, prop) {
  if (generator == "ddm") {
    par$drift <- prop * par$drift
  } else {
    delta <- par$drift[1] - par$drift[2]
    vbar <- (par$drift[1] + par$drift[2]) / 2
    par$drift <- c(vbar + prop * delta / 2, vbar - prop * delta / 2)
  }
  par
}

.check_generator_par <- function(par, generator) {
  .stopif(
    !is.list(par),
    "'par' must be a list of generator parameters."
  )
  defaults <- switch(generator,
    ddm = list(drift = 1.5, bound = 1.2, ndt = 0.30, zr = 0.5),
    rdm = list(drift = c(3, 1.5), bound = 1.5, ndt = 0.30)
  )
  unknown <- setdiff(names(par), names(defaults))
  .stopif(length(unknown) > 0L, paste0(
    "Unknown 'par' component(s) for the ", generator, " generator: ",
    paste(unknown, collapse = ", "), ". Expected: ",
    paste(names(defaults), collapse = ", "), "."
  ))
  par <- utils::modifyList(defaults, par)
  if (generator == "ddm") {
    .check_scalar(par$drift, "par$drift")
    .check_scalar(par$zr, "par$zr",
      lower = 0, upper = 1,
      incl_lower = FALSE, incl_upper = FALSE
    )
  } else {
    .stopif(
      !is.numeric(par$drift) || length(par$drift) != 2L ||
        any(!is.finite(par$drift)) || any(par$drift <= 0),
      paste0(
        "For the rdm generator 'par$drift' must be two positive drifts, ",
        "c(correct, error)."
      )
    )
  }
  .check_scalar(par$bound, "par$bound", lower = 0, incl_lower = FALSE)
  .check_scalar(par$ndt, "par$ndt", lower = 0, incl_lower = FALSE)
  par
}

# The per-trial non-decision time is uniform on ndt +/- st0 / 2, so a wider
# range can draw negative non-decision times and with them negative RTs.
.check_st0 <- function(st0, ndt) {
  .stopif(st0 > 2 * ndt, paste0(
    "'st0' (", st0, ") must not exceed twice the non-decision time ",
    "'par$ndt' (", ndt, "): the per-trial non-decision time is uniform ",
    "on ndt +/- st0 / 2 and would be negative on some trials."
  ))
}

# Across-trial variability in drift and in start point exists for the
# diffusion core only: the racing core has no counterpart, so a value above 0
# is refused there rather than ignored.
.check_variability <- function(sv, szr, generator) {
  .check_scalar(sv, "sv", lower = 0)
  .check_scalar(szr, "szr", lower = 0, upper = 1, incl_upper = FALSE)
  .stopif(generator == "rdm" && (sv > 0 || szr > 0), paste0(
    "Across-trial variability in drift and start point is available for the ",
    "ddm generator only; for the rdm generator 'sv' and 'szr' must be 0."
  ))
}

# The per-trial start point is uniform on zr +/- szr / 2 of the bound, so a
# wider range starts some trials on or outside a bound. Both ends are tested:
# szr >= 2 * min(zr, 1 - zr) misses an end that is exactly 1 in floating point.
.check_szr <- function(szr, zr) {
  .stopif(szr > 0 && (zr - szr / 2 <= 0 || zr + szr / 2 >= 1), paste0(
    "'szr' (", szr, ") must leave the start point between the bounds: with ",
    "'par$zr' (", zr, ") the range must be below ", 2 * min(zr, 1 - zr),
    ", twice the distance from 'par$zr' to the nearer bound, because the ",
    "per-trial start point is uniform on zr +/- szr / 2 of the bound and ",
    "would reach a bound on some trials."
  ))
}

#' Generate response time data with contaminants of known type
#'
#' @description
#' Draws trials from an evidence accumulation core and replaces a known subset
#' with contaminants generated by one of four psychologically motivated
#' processes. Which trials were replaced, and by which process, comes back with
#' the data. That is what a real data set cannot give you, and what scoring a
#' screen requires: sensitivity and specificity need labels.
#'
#' @param n Number of trials.
#' @param generator The clean core. `"ddm"` is a first-principles diffusion
#'   (Euler–Maruyama); `"rdm"` is a racing diffusion, two independent
#'   single-boundary Wald accumulators with a shared bound, drawn exactly from
#'   the inverse Gaussian.
#' @param process Which contaminant process replaces the selected trials:
#'
#'   * `"leading_edge"` generates anticipations. Uniform in a band around the
#'     observed minimum of the *clean* trials in this call (see
#'     `anticipation_anchor`), responding at chance. Anchoring to an observed
#'     quantity rather than to the generating non-decision time keeps the
#'     construct comparable across generators, whose fitted non-decision
#'     times can differ substantially at identical observables.
#'   * `"delay"` generates delayed start-ups. A genuine trial plus a uniform
#'     shift of `delay_min` to `delay_max` seconds; the response, and so the
#'     intact accuracy, is kept.
#'   * `"informationless"` generates lapses of evidence quality. The trial is
#'     redrawn from the core with its evidence scaled by `lapse_prop` while the
#'     speed of processing is held fixed: `lapse_prop = 0` is a complete lapse
#'     (chance accuracy, response times still in the core's range),
#'     `lapse_prop = 1` the clean process, and values between are partial
#'     lapses on the same continuum.
#'   * `"fast_guess"` generates fast guesses: responses made without
#'     processing the stimulus. The response time is drawn from a normal
#'     distribution with mean `guess_mean` and standard deviation
#'     `guess_sd`, truncated below at zero, and depends on nothing else: not
#'     on the generator, on `par`, on `st0`, nor on the other trials of the
#'     call. The response is 1 with probability `guess_accuracy`, which is
#'     chance by default.
#'   * `"mixed"` draws each contaminant trial's process from `mix`.
#' @param rate Probability that a trial is a contaminant, in `[0, 1)`.
#' @param par Generator parameters as a list. For `"ddm"`: `drift`, `bound`,
#'   `ndt`, `zr` (defaults `1.5, 1.2, 0.30, 0.5`). For `"rdm"`: `drift` as
#'   `c(correct, error)`, `bound`, `ndt` (defaults `c(3, 1.5), 1.5, 0.30`).
#'   The defaults are illustrative, not calibrated.
#' @param st0 Range of across-trial variability in non-decision time, in
#'   seconds. The per-trial non-decision time is uniform on `ndt ± st0 / 2`,
#'   the centred parameterization, so the mean response time is invariant and
#'   only the leading edge smears. At most `2 * ndt`: a wider range would
#'   make the non-decision time negative on some trials.
#' @param anticipation_anchor Observable the anticipation band is centred on:
#'   the minimum (`"min"`) or the 10th percentile (`"q10"`) of the clean
#'   trials generated in this call.
#' @param anticipation_depth Half-width of the anticipation band as a
#'   proportion of the anchor: response times are uniform on
#'   `anchor * (1 ± anticipation_depth)`.
#' @param delay_min,delay_max Bounds of the uniform shift, in seconds, for
#'   `process = "delay"`.
#' @param lapse_prop Evidence-quality proportion for
#'   `process = "informationless"`; see above.
#' @param mix Relative weights of the processes for `process = "mixed"`.
#'   Normalized internally. Three weights without names, or with only empty
#'   names, are read as `leading_edge`, `delay` and `informationless`, in that
#'   order. A vector with names gives each weight to the process it names,
#'   whatever the order, and names either those three processes or all four,
#'   each once; a vector that names `fast_guess` has to name all four, and a
#'   vector of four weights has to have names. A name that is not a process,
#'   a name used twice, or a vector with only some of its entries named is an
#'   error, for every `process` and also when `rate` is 0. Fast guesses are
#'   drawn only when `mix` names them. Naming `fast_guess` with a weight of 0
#'   draws no fast guess but changes the random stream compared with the
#'   three-name vector.
#' @param dt Euler–Maruyama step size for the `"ddm"` generator, in seconds.
#'   Smaller steps are slower and more faithful: a discretised first-passage
#'   sampler misses boundary crossings that happen inside a step, which
#'   shifts the response times slightly late. The default of one millisecond
#'   was checked against `rtdists::rdiffusion()` for one parameter set, where
#'   the two agree in accuracy and in the response time quantiles.
#' @param guess_mean,guess_sd Mean and standard deviation, in seconds, of the
#'   normal distribution of guessing times for `process = "fast_guess"`,
#'   before it is truncated at zero. Both are required when the process is
#'   drawn; when it is not, they are checked if given and otherwise ignored.
#'   The mean and standard deviation of the times that come back differ from
#'   them when the normal has mass below zero.
#' @param guess_accuracy Probability that `response` is 1 for a fast guess.
#'   The default is chance, `0.5`. `response` is 1 for a correct response under
#'   the generator's reading (see Value); with a negative `"ddm"` drift, 1 is
#'   not the correct response.
#' @param sv Standard deviation of the drift across trials, for the `"ddm"`
#'   generator, on the scale of `par$drift`. The drift of every trial is drawn
#'   from a normal distribution with mean `par$drift` and this standard
#'   deviation, so a trial can have a drift of the other sign when `sv` is
#'   large. `0`, the default, draws nothing and gives a diffusion in which
#'   every trial has the drift `par$drift`. It must be `0` for `"rdm"`. For
#'   `process = "informationless"` the redrawn trials have the standard
#'   deviation `lapse_prop * sv`, scaled like the drift; `szr` is not scaled.
#' @param szr Range of the start point across trials, for the `"ddm"`
#'   generator, as a proportion of the bound. The start point of every trial
#'   is uniform on `par$zr - szr / 2` to `par$zr + szr / 2`, in proportions of
#'   the bound, so `szr` is the full width and `par$zr` the centre. It must
#'   leave the start point between the bounds, that is `par$zr - szr / 2`
#'   above 0 and `par$zr + szr / 2` below 1. `0`, the default, draws nothing.
#'   It must be `0` for `"rdm"`.
#'
#' @return A `data.frame` with `n` rows:
#'
#'   * `rt` is the response time in seconds,
#'   * `response` is `1` when the diffusion process reached the upper boundary
#'     (`"ddm"`) or the correct accumulator won (`"rdm"`), and `0` otherwise.
#'     With a positive `drift` the upper boundary is the correct response, so
#'     this is accuracy as [rt_screen()] reads `response`; with a negative
#'     `"ddm"` drift most trials end at the lower boundary and the mean of
#'     `response` is low, although it is still read as accuracy,
#'   * `contaminant` is the logical ground truth,
#'   * `process` is `"clean"` or the generating contaminant process per trial.
#'
#' @details
#' # Reproducibility
#'
#' The function draws random numbers; see "Randomness" in [rtprep-package].
#'
#' # The four processes are clusters, not point definitions
#'
#' Each named process is one implementation of a psychological cluster, whether
#' premature responding, late starts, disengagement or guessing, and the
#' arguments (`anticipation_anchor`, `anticipation_depth`,
#' `delay_min`/`delay_max`, `lapse_prop`,
#' `guess_mean`/`guess_sd`/`guess_accuracy`) sweep within the cluster. Which
#' implementations to use, and how many per cluster, is a
#' design decision to record and defend, not a package default.
#'
#' # Where the fast-guess values come from
#'
#' That people guess fast when speed is stressed has been shown by
#' manipulating deadlines and payoffs (Yellott, 1971). One reanalysis of one
#' experiment fitted a normal distribution of guess times, with mean .262 s
#' and SD .051 s, constrained to be the same in all conditions (Ratcliff &
#' Kang, 2021). The values .262 s and .051 s are what one reanalysis fitted to
#' one data set. They are not offered as typical values; use values that fit
#' your own design.
#'
#' Exact anticipations, responses at one fixed, very short time, are not
#' modelled: in the data of that reanalysis the fastest responses of all
#' participants but one were exactly 31 ms in the condition with the most
#' speed stress, which a normal distribution cannot hold (Ratcliff & Kang,
#' 2021).
#'
#' # Across-trial variability in drift and start point
#'
#' Published values are estimates from fitted models, some of them from fits
#' with constraints, pooled over studies; they are not observations of the true
#' variability. Matzke and Wagenmakers (2009, Table 3) report, from a survey of
#' 23 applications of the diffusion model at a diffusion coefficient of 0.1,
#' drift variability from 0 to 0.329, a start-point range from 0 to 0.169 and,
#' in a row of its own, a start-point range of up to 0.90 of the boundary
#' separation. Tran et al. (2021, Table 1) report, rescaled to a diffusion
#' coefficient of 1, estimates of drift variability from 0 to 3.45 and of the
#' start-point range from 0.01 to 0.85 of the boundary separation. `sv` is on
#' the scale of a diffusion coefficient of 1, so a value printed at 0.1 is
#' multiplied by 10; `szr` is a proportion of the boundary separation: an
#' absolute range, such as the survey's 0 to 0.169, is divided by the boundary
#' separation of the same fit, which the survey's table does not give, and a
#' proportion, such as its 0 to 0.90, needs no conversion.
#'
#' Both parameters are poorly estimated from data: a recovery study finds them
#' considerably less accurately estimated than the other parameters of the
#' model (Ratcliff & Tuerlinckx, 2002), and an expert comparison calls them
#' notoriously difficult to estimate (Boehm et al., 2018). Variability in drift
#' across trials leads to errors slower than correct responses, whereas
#' variability in the start point leads to faster errors (Ratcliff, 2008).
#'
#' The matching of the two generators on observables, and the parameters
#' [ez_ddm()] returns from three observables, assume no variability in drift
#' and start point: data drawn with `sv` or `szr` above 0 in general do not
#' have the observables those parameters were obtained from. Ratcliff (2008)
#' found biased and imprecise EZ estimates in data simulated with across-trial
#' variability.
#'
#' @references
#' Ratcliff, R. (1993). Methods for dealing with reaction time outliers.
#' *Psychological Bulletin*, *114*(3), 510–532.
#' \doi{10.1037/0033-2909.114.3.510}
#'
#' Ratcliff, R., & Tuerlinckx, F. (2002). Estimating parameters of the
#' diffusion model: Approaches to dealing with contaminant reaction times and
#' parameter variability. *Psychonomic Bulletin & Review*, *9*(3), 438–481.
#' \doi{10.3758/bf03196302}
#'
#' Yellott, J. I., Jr. (1971). Correction for fast guessing and the
#' speed-accuracy tradeoff in choice reaction time. *Journal of Mathematical
#' Psychology*, *8*(2), 159–199.
#' \doi{10.1016/0022-2496(71)90011-3}
#'
#' Ratcliff, R., & Kang, I. (2021). Qualitative speed-accuracy tradeoff
#' effects can be explained by a diffusion/fast-guess mixture model.
#' *Scientific Reports*, *11*(1), 15169.
#' \doi{10.1038/s41598-021-94451-7}
#'
#' Matzke, D., & Wagenmakers, E.-J. (2009). Psychological interpretation of
#' the ex-Gaussian and shifted Wald parameters: A diffusion model analysis.
#' *Psychonomic Bulletin & Review*, *16*(5), 798–817.
#' \doi{10.3758/pbr.16.5.798}
#'
#' Tran, N.-H., van Maanen, L., Heathcote, A., & Matzke, D. (2021). Systematic
#' parameter reviews in cognitive modeling: Towards a robust and cumulative
#' characterization of psychological processes in the diffusion decision
#' model. *Frontiers in Psychology*, *11*, Article 608287.
#' \doi{10.3389/fpsyg.2020.608287}
#'
#' Boehm, U., Annis, J., Frank, M. J., Hawkins, G. E., Heathcote, A., Kellen,
#' D., Krypotos, A.-M., Lerche, V., Logan, G. D., Palmeri, T. J., van
#' Ravenzwaaij, D., Servant, M., Singmann, H., Starns, J. J., Voss, A.,
#' Wiecki, T. V., Matzke, D., & Wagenmakers, E.-J. (2018). Estimating
#' across-trial variability parameters of the diffusion decision model: Expert
#' advice and recommendations. *Journal of Mathematical Psychology*, *87*,
#' 46–75. \doi{10.1016/j.jmp.2018.09.004}
#'
#' Ratcliff, R. (2008). The EZ diffusion method: Too EZ? *Psychonomic Bulletin &
#' Review*, *15*(6), 1218–1228. \doi{10.3758/pbr.15.6.1218}
#'
#' @section Units:
#' Every time is in seconds. See "Units" in [rt_screen()] for what is checked
#' and how often it warns.
#'
#' @seealso [r_contaminated_simulation()] for a whole study of participants
#'   and conditions, [rt_screen()] for what the flags make of these trials,
#'   [rt_summary()] and [ez_ddm()] for what the contamination does to the
#'   parameters.
#'
#' @examples
#' set.seed(1)
#' d <- r_contaminated(
#'   200,
#'   generator = "ddm", process = "leading_edge", rate = 0.1,
#'   par = list(drift = 1.5, bound = 1.2, ndt = 0.30)
#' )
#' table(d$process)
#' # detection scored against ground truth
#' scr <- rt_screen(d$rt, rule = rule_sd(2.5))
#' table(flagged = !scr$.keep, truth = d$contaminant)
#'
#' # fast guesses, with the values one reanalysis fitted to one data set
#' set.seed(1)
#' d <- r_contaminated(
#'   300,
#'   generator = "ddm", process = "fast_guess", rate = 0.15,
#'   guess_mean = 0.262, guess_sd = 0.051
#' )
#' table(d$process)
#' tapply(d$rt, d$process, quantile, probs = c(0, .5, 1))
#' tapply(d$response, d$process, mean)
#'
#' # a drift and a start point that vary from trial to trial; the values are
#' # illustrative, not typical
#' set.seed(1)
#' d <- r_contaminated(
#'   300,
#'   generator = "ddm", process = "delay", rate = 0.1,
#'   sv = 1, szr = 0.3
#' )
#' head(d)
#'
#' @export
r_contaminated <- function(n, generator = c("ddm", "rdm"),
                           process = c(
                             "leading_edge", "delay",
                             "informationless", "fast_guess", "mixed"
                           ),
                           rate = 0.05, par = list(), st0 = 0,
                           anticipation_anchor = c("min", "q10"),
                           anticipation_depth = 0.3,
                           delay_min = 0, delay_max = 2,
                           lapse_prop = 0,
                           mix = c(
                             leading_edge = 1, delay = 1,
                             informationless = 1
                           ) / 3,
                           dt = 0.001,
                           guess_mean = NULL, guess_sd = NULL,
                           guess_accuracy = 0.5,
                           sv = 0, szr = 0) {
  generator <- match.arg(generator)
  process <- .match_choice(process)
  anticipation_anchor <- match.arg(anticipation_anchor)
  .check_count(n, "n")
  .check_scalar(rate, "rate", lower = 0, upper = 1, incl_upper = FALSE)
  .check_scalar(st0, "st0", lower = 0)
  .check_scalar(anticipation_depth, "anticipation_depth",
    lower = 0, upper = 1, incl_lower = FALSE, incl_upper = FALSE
  )
  .check_scalar(delay_min, "delay_min", lower = 0)
  .check_scalar(delay_max, "delay_max", lower = 0)
  .stopif(delay_max <= delay_min, "'delay_max' must exceed 'delay_min'.")
  .check_scalar(lapse_prop, "lapse_prop", lower = 0, upper = 1)
  .check_scalar(dt, "dt", lower = 0, incl_lower = FALSE)
  all_processes <- c(.contaminant_processes, "fast_guess")
  .stopif(
    !is.numeric(mix) || !length(mix) %in% c(3L, 4L) ||
      any(mix < 0) || sum(mix) <= 0,
    paste0(
      "'mix' must be three non-negative weights for leading_edge, delay, ",
      "and informationless, in that order, or four named weights that also ",
      "include fast_guess."
    )
  )
  mix_names <- names(mix)
  named <- !is.null(mix_names) && any(nzchar(mix_names))
  four_names <- "leading_edge, delay, informationless and fast_guess"
  if (length(mix) == 4L) {
    .stopif(!named, paste0(
      "A 'mix' of four weights must name them: ", four_names, "."
    ))
    .stopif(!setequal(mix_names, all_processes), paste0(
      "A 'mix' of four weights must name ", four_names, ", each once."
    ))
    mix <- mix[all_processes]
  } else if (named) {
    .stopif("fast_guess" %in% mix_names, paste0(
      "A 'mix' that names fast_guess must name all four processes: ",
      four_names, "."
    ))
    .stopif(
      !setequal(mix_names, .contaminant_processes),
      paste0(
        "'mix' must have names that are ",
        paste(utils::head(.contaminant_processes, -1L), collapse = ", "),
        " and ", utils::tail(.contaminant_processes, 1L),
        ", each once, or no names at all."
      )
    )
    mix <- mix[.contaminant_processes]
  }
  if (!is.null(guess_mean)) {
    .check_scalar(guess_mean, "guess_mean", lower = 0, incl_lower = FALSE)
  }
  if (!is.null(guess_sd)) {
    .check_scalar(guess_sd, "guess_sd", lower = 0, incl_lower = FALSE)
  }
  .check_scalar(guess_accuracy, "guess_accuracy", lower = 0, upper = 1)
  draws_guesses <- process == "fast_guess" ||
    (process == "mixed" && length(mix) == 4L && mix[["fast_guess"]] > 0)
  .stopif(
    draws_guesses && (is.null(guess_mean) || is.null(guess_sd)),
    paste0(
      "'guess_mean' and 'guess_sd' must be given when the process is ",
      "fast_guess, or when 'mix' gives fast_guess a weight above 0."
    )
  )
  .check_variability(sv, szr, generator)
  par <- .check_generator_par(par, generator)
  .check_st0(st0, par$ndt)
  .check_szr(szr, par$zr)

  core <- .r_core(n, generator, par, st0, dt, sv = sv, szr = szr)
  rt <- core$rt
  response <- core$response

  contaminant <- stats::runif(n) < rate
  proc <- rep("clean", n)
  if (any(contaminant)) {
    proc[contaminant] <- if (process == "mixed") {
      sample(
        if (length(mix) == 4L) all_processes else .contaminant_processes,
        sum(contaminant),
        replace = TRUE, prob = mix / sum(mix)
      )
    } else {
      process
    }
    .stopif(
      any(proc == "leading_edge") && all(contaminant),
      paste0(
        "Every trial came out a contaminant, so there is no clean trial ",
        "to anchor the anticipation band on. Lower 'rate' or raise 'n'."
      )
    )

    is_ant <- proc == "leading_edge"
    if (any(is_ant)) {
      clean_rt <- rt[!contaminant]
      anchor <- switch(anticipation_anchor,
        min = min(clean_rt),
        q10 = unname(stats::quantile(clean_rt, 0.10))
      )
      k <- sum(is_ant)
      rt[is_ant] <- stats::runif(
        k,
        (1 - anticipation_depth) * anchor,
        (1 + anticipation_depth) * anchor
      )
      response[is_ant] <- stats::rbinom(k, 1, 0.5)
    }

    is_delay <- proc == "delay"
    if (any(is_delay)) {
      k <- sum(is_delay)
      # a genuine trial started late: the core draw and its response survive
      rt[is_delay] <- rt[is_delay] + stats::runif(k, delay_min, delay_max)
    }

    is_lapse <- proc == "informationless"
    if (any(is_lapse)) {
      k <- sum(is_lapse)
      # the spread of the drift is evidence too and is scaled with it, so
      # that 0 is still a drift of exactly 0 and 1 still the clean process;
      # the start point is not evidence and keeps its range
      redraw <- .r_core(
        k, generator, .lapse_pars(par, generator, lapse_prop), st0, dt,
        sv = lapse_prop * sv, szr = szr
      )
      rt[is_lapse] <- redraw$rt
      response[is_lapse] <- redraw$response
    }

    is_guess <- proc == "fast_guess"
    if (any(is_guess)) {
      k <- sum(is_guess)
      # one uniform per guess through the inverse distribution function, so
      # the number of draws does not depend on the values drawn
      rt[is_guess] <- stats::qnorm(
        stats::runif(k, stats::pnorm(0, guess_mean, guess_sd), 1),
        guess_mean, guess_sd
      )
      response[is_guess] <- stats::rbinom(k, 1, guess_accuracy)
    }
  }

  data.frame(
    rt = rt, response = response,
    contaminant = contaminant, process = proc
  )
}
