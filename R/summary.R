#' Aggregate response times into EZ-diffusion summary statistics
#'
#' @description
#' Screening decides which trials survive; aggregation decides what the
#' survivors are summarised *as*. They fail differently, so `rtprep` keeps them
#' apart and makes both comparable: the same trials summarised three ways can
#' give three different parameter estimates, and that is a preprocessing choice
#' as consequential as the exclusion rule.
#'
#' This function returns the inputs of the EZ-diffusion equations. For
#' per-cell means, medians, standard deviations, accuracy and quantiles of the
#' correct response times, as a classical analysis needs them, use
#' [rt_describe()].
#'
#' @inheritParams rt_screen
#' @param response Optional response coding of the same length as `rt`, in any
#'   form [rt_screen()] accepts. Required for `version = "4par"`; without it
#'   `n_upper` is `NA`. A trial whose response is missing belongs to neither
#'   boundary and is left out of both, but still counts towards `n_trials`, as
#'   in `bmm`, so `n_upper / n_trials` understates accuracy when responses are
#'   missing. Drop those trials first if that matters.
#' @param method How the moments are computed. Whichever it is, `n_upper` and
#'   `n_trials` count the trials passed in, trimmed, Winsorized or contaminant
#'   trials included, and `mean_rt` is a mean over all of them rather than over
#'   correct trials only. With `"robust"` it holds the median.
#'
#'   * `"simple"` gives the sample mean and variance. The baseline, and what
#'     almost everyone does.
#'   * `"robust"` gives the median, with the variance from the interquartile
#'     range (divided by 1.349) or the median absolute deviation.
#'     Statistic-level robustness, after Chávez De la Peña et al. (2026).
#'   * `"trimmed"` gives the mean of the middle `1 - 2 * trim` of the trials,
#'     with the variance from the Winsorized sample. The robust-statistics
#'     answer.
#'   * `"winsorized"` gives the same variance, with the mean of the Winsorized
#'     sample rather than the trimmed one.
#'   * `"mixture"` gives the analytic moments of the response time component
#'     of a fitted contaminant mixture, and its estimated contaminant
#'     proportion.
#' @param version `"3par"` pools correct and error responses; `"4par"`
#'   summarises each separately, the `_upper` columns for the correct responses
#'   and the `_lower` columns for the errors. `response` is read as accuracy,
#'   as in [rt_screen()].
#' @param distribution Core distribution for `method = "mixture"`; see
#'   [rule_mixture()].
#' @param robust_scale Spread statistic for `method = "robust"`.
#' @param weights Optional per-trial weights, typically the `.prob` column of
#'   [rt_screen()]. Defined for `method = "simple"` only. Weights enter the
#'   moments and not the counts: a trial with weight 0 still counts in
#'   `n_upper` and `n_trials`. To count only the trials a screen kept, subset
#'   them first (see the examples).
#' @param trim Proportion of trials cut from *each* tail by
#'   `method = "trimmed"` and `method = "winsorized"`, as in
#'   [base::mean()]. `floor(n * trim)` trials go from each end.
#' @param min_trials Below this many trials the moments are `NA` rather than
#'   noise; `n_trials` is still reported. With `weights`, the comparison uses
#'   Kish's effective sample size `sum(w)^2 / sum(w^2)`, so two unit weights
#'   among ninety-eight zeros count as two trials rather than a hundred.
#' @param .by Optional grouping, as in [rt_describe()]: a vector, a factor, a
#'   list of vectors or a data frame, each as long as `rt`. The result then has
#'   one row per cell, with the grouping columns first, and each row is the call
#'   on that cell's trials: `min_trials`, `trim`, the split of
#'   `version = "4par"` and the mixture's contaminant bounds are all per cell.
#'   See [rt_describe()] for how the key columns are named and ordered. A cell
#'   whose weights are all zero gives `NA` moments rather than an error, and
#'   the mixture's fallback and bound warnings are given once for all cells.
#' @param ... Passed to the mixture fit: `bound`, `init`, `max_prop`, `maxit`,
#'   `tol`, as documented in [rule_mixture()] and with the same defaults.
#'
#' @return A one-row `data.frame` holding the inputs [ez_ddm()] needs; with
#'   `.by`, one row per cell with the grouping columns first.
#'
#'   `version = "3par"`: `mean_rt`, `var_rt`, `n_upper`, `n_trials`,
#'   `contaminant_prop`.
#'
#'   `version = "4par"`: `mean_rt_upper`, `mean_rt_lower`, `var_rt_upper`,
#'   `var_rt_lower`, `n_upper`, `n_trials`, `contaminant_prop_upper`,
#'   `contaminant_prop_lower`.
#'
#'   `contaminant_prop` is `NA` for every method but `"mixture"`, which is the
#'   only one that estimates it.
#'
#'   `n_trials` counts the trials passed in that have a response time and
#'   `n_upper` those of them with a correct response, whatever `method`
#'   and `weights`; neither is reduced by trimming, by weights of zero or by the
#'   mixture's contaminant trials. `mean_rt` is over all of these trials, not
#'   over correct trials only, and under `method = "robust"` it holds the
#'   median.
#'
#' @details
#' # Two ways of not letting contaminants count
#'
#' `method = "mixture"` reads its moments from the *parametric component*, not
#' from the data, so a trial the uniform component owns contributes nothing at
#' all. `weights` instead computes weighted sample moments, so such a trial
#' contributes a little. They are two models of the same doubt, which is why
#' both are here and why combining them is an error rather than a convenience.
#'
#' Weighted variances use the reliability-weight denominator
#' `sum(w) - sum(w^2) / sum(w)`, which reduces to `n - 1` when the weights are
#' equal. Frequency weights would use `sum(w) - 1` and are the wrong model:
#' `.prob` is a probability, not a count.
#'
#' # Trimming and Winsorizing
#'
#' Both cut the same `floor(n * trim)` trials from each tail. Trimming drops
#' them; Winsorizing replaces each with the nearest surviving value, so the
#' count stays the same and the extremes stop pulling. The variance comes from
#' the Winsorized sample either way, rescaled so that it estimates the variance
#' of the response time distribution rather than the variance of the trimmed
#' mean. It is the same kind of correction as the 1.349 that
#' `robust_scale = "iqr"` applies, and it is necessary because [ez_ddm()] reads
#' `var_rt` as a moment of the distribution.
#'
#' The divisor is not the familiar `(1 - 2 * trim)^2` of Tukey and McLaughlin
#' (1963). That one estimates `n` times the variance of the trimmed *mean*, and
#' using it here would report a variance 6% high at `trim = 0.1` and 14% high at
#' `trim = 0.2`, which [ez_ddm()] would read as a slower drift.
#'
#' `contaminant_prop` stays `NA`. `trim` is the proportion removed, not an
#' estimate of the proportion contaminated, and [adjust_accuracy()] would apply
#' a second correction to counts that have already been trimmed.
#'
#' Under `version = "4par"` the trim applies within each boundary, so the
#' surviving count per boundary is about `(1 - 2 * trim)` of what arrived; set
#' `min_trials` with that in mind.
#'
#' # Differences from `bmm`
#'
#' `bmm::ezdm_summary_stats()` defaults to `method = "mixture"`; this function
#' defaults to `"simple"`. A package about preprocessing choices should not
#' make one of the choices silently.
#'
#' With `method = "mixture"` the counts differ. From `bmm` 1.4 on,
#' `bmm::ezdm_summary_stats()` returns `n_upper` and `n_trials` with the
#' estimated contaminants already taken out: the expected number of
#' contaminants, `n_trials * contaminant_prop`, comes off `n_trials`, and with
#' `version = "3par"` the share of them that would have been correct, at its
#' `guess_rate`, comes off `n_upper`, both rounded. This function returns the
#' counts of the trials passed in, whatever `method`, and leaves the correction
#' to [adjust_accuracy()]. The mixture moments and `contaminant_prop` agree
#' with `bmm`'s to the optimiser's tolerance, so the same data give a larger
#' `n_trials` here than there; the counts of the other methods are identical.
#' Apply the correction once: to this function's counts, not to `bmm`'s.
#'
#' For `version = "4par"` with `method = "mixture"`, the contaminant bounds are
#' resolved once on the pooled response times before the split. Resolving them
#' per boundary would make the uniform component's density depend on which side
#' happened to have the wider range, so the two halves would be fitted against
#' different models.
#'
#' When the mixture fit fails the moments fall back to `"robust"` with a
#' warning, as in `bmm`. [rt_screen()] resolves the analogous failure the other
#' way and keeps every trial (see [extending]). The two layers differ because a
#' screen can decline to act, and a summary still has to return a number.
#'
#' A summary has no per-cell fits table. With the ex-Gaussian core, a cell whose
#' fitted `sigma` sits at the floor of the starting values still returns its
#' moments; [screen_fits()] with the same [rule_mixture()] on the cell shows
#' this as `sigma_collapsed`.
#'
#' @references
#' Wagenmakers, E.-J., van der Maas, H. L. J., Dolan, C. V., & Grasman, R. P. P.
#' P. (2008). EZ does it! Extensions of the EZ-diffusion model. *Psychonomic
#' Bulletin & Review*, *15*(6), 1229–1235. \doi{10.3758/pbr.15.6.1229}
#'
#' Chávez De la Peña, A. F., Shin, E., & Vandekerckhove, J. (2026). Robust
#' Bayesian hypothesis testing with the hierarchical EZ-DDM. *Behavior Research
#' Methods*, *58*(7), 177. \doi{10.3758/s13428-026-03066-1}
#'
#' @section Units:
#' Every time is in seconds. See "Units" in [rt_screen()] for what is checked
#' and how often it warns.
#'
#' @seealso [rt_describe()] for descriptive statistics per cell,
#'   [ez_ddm()] to invert these statistics into parameters,
#'   [adjust_accuracy()] to correct the counts for contamination,
#'   [rt_screen()] to decide which trials get here.
#'
#' @examples
#' rt <- c(0.32, 0.35, 0.38, 0.41, 0.44, 0.47, 0.50, 0.55, 0.62, 0.71, 1.90)
#' correct <- c(1, 1, 0, 1, 1, 1, 0, 1, 1, 1, 0)
#'
#' rt_summary(rt, correct, min_trials = 5)
#' rt_summary(rt, correct, method = "robust", min_trials = 5)
#'
#' # a probabilistic screen can feed aggregation without a threshold
#' scr <- rt_screen(rt, rule = rule_sd(2))
#' rt_summary(rt, correct, weights = scr$.prob, min_trials = 5)
#'
#' # weights leave the counts alone; subsetting to the kept trials changes them
#' kept <- scr$.keep
#' rt_summary(rt, correct, weights = as.numeric(kept), min_trials = 5)
#' rt_summary(rt[kept], correct[kept], min_trials = 5)
#'
#' # one row per participant and condition, ready for ez_ddm()
#' cells <- rt_summary(
#'   rt_example$rt, rt_example$response,
#'   .by = rt_example[c("id", "condition")], min_trials = 5
#' )
#' head(ez_ddm(
#'   cells$mean_rt, cells$var_rt,
#'   n_trials = cells$n_trials, n_upper = cells$n_upper
#' ))
#'
#' @export
rt_summary <- function(rt, response = NULL,
                       method = c(
                         "simple", "robust", "trimmed", "winsorized", "mixture"
                       ),
                       version = c("3par", "4par"),
                       distribution = c(
                         "exgaussian", "lognormal", "invgaussian"
                       ),
                       robust_scale = c("iqr", "mad"),
                       trim = 0.1, weights = NULL, min_trials = 10,
                       .by = NULL, ...) {
  method <- match.arg(method)
  version <- match.arg(version)
  distribution <- match.arg(distribution)
  robust_scale <- match.arg(robust_scale)

  .check_rt(rt)
  .check_scalar(min_trials, "min_trials", lower = 1)
  .check_scalar(trim, "trim", lower = 0, upper = 0.5, incl_upper = FALSE)
  if (!is.null(response)) {
    .stopif(
      length(response) != length(rt),
      "'response' must have the same length as 'rt'."
    )
  }
  .stopif(
    version == "4par" && is.null(response),
    "version = \"4par\" requires 'response'."
  )
  if (!is.null(weights)) {
    .stopif(
      method != "simple",
      paste0(
        "'weights' is defined for method = \"simple\" only. Every other ",
        "method already carries its own answer to contamination, and ",
        "combining two of them is an error rather than a convenience."
      )
    )
    .stopif(
      length(weights) != length(rt),
      "'weights' must have the same length as 'rt'."
    )
    .stopif(
      !is.numeric(weights) || any(weights < 0, na.rm = TRUE),
      "'weights' must be non-negative."
    )
    .stopif(
      any(is.infinite(weights)),
      "'weights' must be finite."
    )
  }
  mixture_args <- .check_mixture_args(list(...))

  cell <- function(rt, is_upper, weights, fallback = NULL) {
    .summary_cell(
      rt, is_upper, weights, method, version, distribution, robust_scale,
      trim, min_trials, mixture_args, fallback
    )
  }

  complete <- !is.na(rt)
  if (!is.null(weights)) {
    weights[is.na(weights)] <- 0
    .stopif(
      sum(weights[complete]) <= 0,
      "'weights' must include at least one positive value."
    )
  }

  if (is.null(.by)) {
    is_upper <- if (is.null(response)) {
      NULL
    } else {
      .as_upper(response[complete])
    }
    return(cell(rt[complete], is_upper, weights[complete]))
  }

  # One row per cell, each the call on that cell's trials. The mixture's
  # fallback and its bound problems are counted rather than warned about, so a
  # call gives one warning of each.
  columns <- .summary_columns(version)
  index <- .cell_index(.by, length(rt), columns)
  is_upper_all <- NULL
  if (!is.null(response)) {
    is_upper_all <- rep(NA, length(rt))
    is_upper_all[complete] <- .as_upper(response[complete])
  }
  fallback <- new.env(parent = emptyenv())
  fallback$cells <- 0L
  n_inverted <- 0L
  n_narrow <- 0L
  rows <- lapply(unname(index$cells), function(i) {
    i <- i[complete[i]]
    fallback$hit <- FALSE
    fallback$inverted <- 0L
    fallback$narrow <- 0L
    out <- cell(rt[i], is_upper_all[i], weights[i], fallback)
    fallback$cells <- fallback$cells + as.integer(fallback$hit)
    n_inverted <<- n_inverted + fallback$inverted
    n_narrow <<- n_narrow + fallback$narrow
    out
  })
  .warn_bounds(n_inverted, n_narrow)
  if (fallback$cells > 0L) {
    warning(
      "The mixture fit did not converge in ", fallback$cells, " of ",
      length(rows), " cells; using robust moments there.",
      call. = FALSE
    )
  }
  values <- do.call(rbind, rows)
  structure(
    c(index$keys, as.list(values)),
    class = "data.frame", row.names = seq_len(nrow(values))
  )
}

# The result's own columns, which a key may not be named like.
.summary_columns <- function(version) {
  if (version == "3par") {
    c("mean_rt", "var_rt", "n_upper", "n_trials", "contaminant_prop")
  } else {
    c(
      "mean_rt_upper", "mean_rt_lower", "var_rt_upper", "var_rt_lower",
      "n_upper", "n_trials", "contaminant_prop_upper",
      "contaminant_prop_lower"
    )
  }
}

# One row of rt_summary(): the call on one set of trials, which have a response
# time. Called once without `.by` and once per cell with it; `fallback` is the
# environment that counts the cell's mixture fallback and bound problems
# instead of warning.
.summary_cell <- function(rt, is_upper, weights, method, version, distribution,
                          robust_scale, trim, min_trials, mixture_args,
                          fallback = NULL) {
  n_upper <- if (is.null(is_upper)) {
    NA_integer_
  } else {
    as.integer(sum(is_upper, na.rm = TRUE))
  }
  n_trials <- length(rt)

  # The contaminant bounds are resolved once, on the pooled response times,
  # before any split. Resolving them per boundary would make the uniform
  # component's density depend on which side had the wider range, so the two
  # halves would be fitted against different models. bmm does the same. With
  # `.by` the pool is the cell.
  bound <- NULL
  if (method == "mixture" && n_trials > 0L) {
    resolved <- .resolve_bounds(mixture_args$bound, rt)
    bound <- resolved$bound
    # a cell below `min_trials` is never fitted, so its bounds are not reported
    if (n_trials >= min_trials) {
      n_inverted <- as.integer(resolved$inverted)
      n_narrow <- as.integer(resolved$excludes_fast || resolved$excludes_slow)
      if (is.null(fallback)) {
        .warn_bounds(n_inverted, n_narrow)
      } else {
        fallback$inverted <- n_inverted
        fallback$narrow <- n_narrow
      }
    }
  }

  moments <- function(x, w) {
    .rt_moments(
      x, w, method, distribution, robust_scale, trim, min_trials, bound,
      mixture_args, fallback
    )
  }

  if (version == "3par") {
    m <- moments(rt, weights)
    return(data.frame(
      mean_rt = m$mean, var_rt = m$var,
      n_upper = n_upper, n_trials = as.integer(n_trials),
      contaminant_prop = m$contaminant_prop
    ))
  }

  # a missing response belongs to neither boundary; indexing with a logical NA
  # would put an NA into both subsets and take down the whole summary
  keep_upper <- !is.na(is_upper) & is_upper
  keep_lower <- !is.na(is_upper) & !is_upper
  upper <- moments(rt[keep_upper], weights[keep_upper])
  lower <- moments(rt[keep_lower], weights[keep_lower])
  data.frame(
    mean_rt_upper = upper$mean, mean_rt_lower = lower$mean,
    var_rt_upper = upper$var, var_rt_lower = lower$var,
    n_upper = n_upper, n_trials = as.integer(n_trials),
    contaminant_prop_upper = upper$contaminant_prop,
    contaminant_prop_lower = lower$contaminant_prop
  )
}

# Mean, variance, and (mixture only) contaminant proportion for one set of
# trials. Below min_trials everything is NA: a summary computed from three
# trials is noise wearing a number's clothes.
.rt_moments <- function(x, w, method, distribution, robust_scale, trim,
                        min_trials, bound, mixture_args, fallback = NULL) {
  # Weights are counted by Kish's effective sample size, sum(w)^2 / sum(w^2),
  # not by how many rows arrived. Two trials at weight 1 among 98 at weight 0
  # is two trials' worth of information, and min_trials exists precisely to
  # stop that being reported as a number.
  effective_n <- if (is.null(w)) {
    length(x)
  } else if (sum(w) <= 0) {
    0
  } else {
    sum(w)^2 / sum(w^2)
  }
  if (length(x) < min_trials || effective_n < min_trials) {
    return(list(mean = NA_real_, var = NA_real_, contaminant_prop = NA_real_))
  }

  if (method == "mixture") {
    # analytic moments of the fitted response time component
    fit <- .fit_rt_mixture(
      x, distribution, bound,
      mixture_args$init, mixture_args$max_prop, mixture_args$maxit,
      mixture_args$tol
    )
    if (fit$converged) {
      m <- .dist_moments(fit$par, distribution)
      return(list(
        mean = unname(m$mean), var = unname(m$var),
        contaminant_prop = fit$contaminant_prop
      ))
    }
    if (is.null(fallback)) {
      warning(
        "The mixture fit did not converge; using robust moments instead.",
        call. = FALSE
      )
    } else {
      fallback$hit <- TRUE
    }
    method <- "robust"
  }

  switch(method,
    simple = if (is.null(w)) {
      list(mean = mean(x), var = stats::var(x), contaminant_prop = NA_real_)
    } else {
      .weighted_moments(x, w)
    },
    robust = list(
      mean = stats::median(x),
      var = switch(robust_scale,
        iqr = (stats::IQR(x) / 1.349)^2,
        mad = stats::mad(x)^2
      ),
      contaminant_prop = NA_real_
    ),
    trimmed = {
      m <- .winsorized_moments(x, trim)
      list(mean = m$mean_trimmed, var = m$var, contaminant_prop = NA_real_)
    },
    winsorized = {
      m <- .winsorized_moments(x, trim)
      list(mean = m$mean_winsorized, var = m$var, contaminant_prop = NA_real_)
    }
  )
}

# Weighted sample moments. The variance denominator treats the weights as
# reliability weights -- .prob is a probability, not a count -- and reduces to
# n - 1 when they are equal.
.weighted_moments <- function(x, w) {
  total <- sum(w)
  mu <- sum(w * x) / total
  denom <- total - sum(w^2) / total
  variance <- if (denom > 0) sum(w * (x - mu)^2) / denom else NA_real_
  list(mean = mu, var = variance, contaminant_prop = NA_real_)
}

# Trimmed and Winsorized location, and a variance on the scale the EZ equations
# want.
#
# Both means cut the same `k = floor(n * trim)` order statistics from each end,
# because that is what base::mean(trim = ) does; taking the location from order
# statistics and the spread from quantiles would describe two different
# operations and the difference is invisible at most sample sizes.
#
# The variance needs care. `var_rt` enters ez_ddm() as a moment of the response
# time distribution, which is why the robust route corrects IQR by 1.349 and
# uses mad()'s 1.4826 rather than reporting the raw statistics. The Winsorized
# variance is the same kind of quantity and needs the same kind of constant.
# Under normality, Winsorizing at `trim` from each tail leaves a variance of
#
#   c(trim) = (1 - 2 * trim) - 2 z phi(z) + 2 trim z^2,   z = qnorm(1 - trim)
#
# times sigma^2, so dividing by c(trim) recovers sigma^2. The familiar Tukey and
# McLaughlin (1963) divisor (1 - 2 * trim)^2 estimates a different thing -- the
# variance of the trimmed *mean*, scaled by n -- and using it here would report
# a variance 6% high at trim = 0.1 and 14% high at trim = 0.2, which ez_ddm()
# would read as a slower drift.
.winsorized_moments <- function(x, trim) {
  n <- length(x)
  k <- floor(n * trim)
  if (k == 0L) {
    return(list(
      mean_trimmed = mean(x), mean_winsorized = mean(x), var = stats::var(x)
    ))
  }
  z <- stats::qnorm(1 - trim)
  scale <- (1 - 2 * trim) - 2 * z * stats::dnorm(z) + 2 * trim * z^2
  sorted <- sort(x)
  pulled <- sorted
  pulled[seq_len(k)] <- sorted[k + 1L]
  pulled[seq.int(n - k + 1L, n)] <- sorted[n - k]
  list(
    mean_trimmed = mean(sorted[seq.int(k + 1L, n - k)]),
    mean_winsorized = mean(pulled),
    var = stats::var(pulled) / scale
  )
}

# Arguments forwarded to the mixture fit. Validated here rather than swallowed:
# `...` reaches the fit only on the mixture branch, so without this a typo like
# `weigths =` would silently produce an unweighted summary and say nothing.
.check_mixture_args <- function(dots) {
  known <- c("bound", "init", "max_prop", "maxit", "tol")
  unknown <- setdiff(names(dots), known)
  unnamed <- length(dots) > 0L && is.null(names(dots))
  .stopif(length(unknown) > 0L || unnamed, paste0(
    "Unknown argument(s): ", paste(unknown, collapse = ", "),
    ". '...' takes only the mixture fit's controls: ",
    paste(known, collapse = ", "), "."
  ))

  # the defaults and the checks are rule_mixture()'s own, so the two entry
  # points agree
  args <- utils::modifyList(lapply(formals(rule_mixture)[known], eval), dots)
  args$bound <- .check_bound(args$bound)
  .check_mixture_controls(args$init, args$max_prop, args$maxit, args$tol)
  args
}

# Whole numbers of trials or responses, NA allowed, for the functions that
# vectorise over the rows of a summary table. Unlike .check_count() this allows
# zero, because an empty cell is a legitimate thing to summarise; a missing
# count is a missing answer downstream, not an error here.
.check_wholes <- function(x, name) {
  observed <- x[!is.na(x)]
  ok <- (is.numeric(x) || all(is.na(x))) &&
    !any(observed < 0) &&
    !any(abs(observed - round(observed)) > .Machine$double.eps^0.5)
  .stopif(!ok, paste0("'", name, "' must be whole numbers of at least 0."))
  invisible(NULL)
}

#' Correct accuracy counts for contamination
#'
#' @description
#' Removes the estimated contaminant trials from the accuracy counts, on the
#' assumption that contaminants respond correctly at `guess_rate`. It
#' corresponds to `bmm::adjust_ezdm_accuracy()`, which `bmm` 1.4 deprecates:
#' `bmm::ezdm_summary_stats()` now returns counts with the estimated
#' contaminants already removed, as expected numbers, where this function draws
#' them at random and starts from the raw counts that [rt_summary()] returns.
#'
#' @param n_upper Count of correct responses. Vectorised: the
#'   three count and proportion arguments recycle to a common length, one row
#'   per element, so the function takes the columns of a summary table
#'   directly.
#' @param n_trials Total number of trials.
#' @param contaminant_prop Estimated contaminant proportion, typically the
#'   `contaminant_prop` column of [rt_summary()]. `NA` or `<= 0` returns that
#'   row's counts unchanged.
#' @param guess_rate Accuracy assumed for a contaminant response, known from the
#'   design. `0.5` for a two-alternative task. One value for every row.
#'
#' @return A `data.frame` with integer `n_upper_adj` and `n_trials_adj`, one
#'   row per input element. A row whose `n_upper` or `n_trials` is `NA` comes
#'   back `NA`.
#'
#' @details
#' **Stochastic by design.** How many trials were contaminants, and how many of
#' those happened to be correct, are both binomial draws, so repeated calls
#' differ. That is faithful to the uncertainty in a mixture estimate, which a
#' point estimate would understate, and it is how `bmm::adjust_ezdm_accuracy()`
#' worked. See "Randomness" in [rtprep-package].
#'
#' Each row draws independently. For a single row the two draws are made in
#' the same order as `bmm::adjust_ezdm_accuracy()`, so the two functions give
#' the same answer from the same random seed for as long as `bmm` keeps its
#' deprecated function.
#'
#' @seealso [rt_summary()] for the counts and the proportion, [ez_ddm()] for
#'   what to do with them.
#'
#' @examples
#' set.seed(42)
#' adjust_accuracy(n_upper = 80, n_trials = 100, contaminant_prop = 0.1)
#'
#' # one row per cell of a summary table
#' cells <- data.frame(
#'   n_upper = c(80, 45), n_trials = c(100, 50), contaminant_prop = c(0.1, 0.2)
#' )
#' adjust_accuracy(cells$n_upper, cells$n_trials, cells$contaminant_prop)
#'
#' @export
adjust_accuracy <- function(n_upper, n_trials, contaminant_prop,
                            guess_rate = 0.5) {
  .check_wholes(n_upper, "n_upper")
  .check_wholes(n_trials, "n_trials")
  .check_scalar(guess_rate, "guess_rate", lower = 0, upper = 1)
  .stopif(
    !(is.numeric(contaminant_prop) || all(is.na(contaminant_prop))),
    "'contaminant_prop' must be numeric, or NA."
  )
  .stopif(
    any(contaminant_prop > 1, na.rm = TRUE),
    "'contaminant_prop' cannot exceed 1."
  )

  sizes <- lengths(list(n_upper, n_trials, contaminant_prop))
  if (any(sizes == 0L)) {
    return(data.frame(n_upper_adj = integer(0), n_trials_adj = integer(0)))
  }
  n <- max(sizes)
  .warnif(
    any(n %% sizes != 0L),
    "Longer argument is not a multiple of the shorter ones; recycling anyway."
  )
  n_upper <- rep_len(n_upper, n)
  n_trials <- rep_len(n_trials, n)
  contaminant_prop <- rep_len(as.numeric(contaminant_prop), n)
  .stopif(
    any(n_upper > n_trials, na.rm = TRUE),
    "'n_upper' cannot exceed 'n_trials'."
  )

  n_upper_adj <- as.integer(n_upper)
  n_trials_adj <- as.integer(n_trials)
  # a row with a missing count has no answer, whichever count is missing
  no_count <- is.na(n_upper) | is.na(n_trials)
  n_upper_adj[no_count] <- NA_integer_
  n_trials_adj[no_count] <- NA_integer_

  # Only rows with something to adjust touch the random stream. For one such
  # row this is rbinom(1, n_trials, prop) then rbinom(1, n_contam, guess_rate),
  # which is bmm's sequence, so the equivalence holds draw for draw.
  active <- !is.na(contaminant_prop) & contaminant_prop > 0 & !no_count
  if (any(active)) {
    k <- sum(active)
    n_contam <- stats::rbinom(
      k,
      size = n_trials[active], prob = contaminant_prop[active]
    )
    # of those, the ones that came out correct by chance
    n_contam_upper <- stats::rbinom(k, size = n_contam, prob = guess_rate)

    remaining <- n_trials[active] - n_contam
    n_trials_adj[active] <- as.integer(remaining)
    n_upper_adj[active] <- as.integer(
      pmax(0, pmin(n_upper[active] - n_contam_upper, remaining))
    )
  }

  data.frame(n_upper_adj = n_upper_adj, n_trials_adj = n_trials_adj)
}

#' Invert summary statistics into diffusion parameters
#'
#' @description
#' The closed-form EZ-diffusion equations of Wagenmakers, van der Maas and
#' Grasman (2007): mean response time, response time variance, and accuracy in;
#' drift rate, boundary separation, and non-decision time out.
#'
#' Exported so that the whole pipeline-to-parameters check runs with only
#' `rtprep` installed: a reader can screen, aggregate, and estimate without
#' reaching for a model-fitting package.
#'
#' @param mean_rt,var_rt Mean and variance of the response times, in seconds.
#'   Wagenmakers et al. define these on *correct* responses; `version = "3par"`
#'   of [rt_summary()] pools both boundaries, which is equivalent under an
#'   unbiased diffusion and not otherwise. Use `version = "4par"` if the
#'   starting point may be off centre.
#' @param accuracy Proportion of correct responses, in `[0, 1]`.
#' @param n_trials Number of trials the statistics came from. Required: it sets
#'   the size of the edge correction.
#' @param n_upper Alternative to `accuracy`: the number of correct responses,
#'   whole numbers of at least 0 and at most `n_trials`,
#'   `NA` allowed. It is the `n_upper` column of [rt_summary()], so that its
#'   output goes in without a division; the function computes
#'   `n_upper / n_trials` and proceeds as for `accuracy`, edge correction
#'   included. Give exactly one of `accuracy` and `n_upper`.
#' @param s Scaling constant. `1` here; Wagenmakers et al. use `0.1`. This is a
#'   units convention, not a modelling one: `drift` and `bound` scale linearly
#'   with `s` and `ndt` does not, so a drift of 0.1 at `s = 0.1` and a drift of
#'   1.0 at `s = 1` describe the same process.
#'
#' @return A `data.frame` with `drift`, `bound`, `ndt`, and a logical
#'   `edge_corrected`, one row per input element (inputs recycle to a common
#'   length). `edge_corrected` flags the rows that needed the correction below.
#'   A row comes back with `NA` in `drift`, `bound` and `ndt`, and no warning,
#'   when any of its inputs is missing, when `var_rt` is not a positive finite
#'   number, or when `accuracy` is 0, 0.5 or 1 from fewer than two trials, which
#'   leaves no room for the correction. An input that is missing throughout may
#'   be of any type.
#'
#' @details
#' The equations divide by `logit(accuracy)` and break down at accuracies of 0,
#' 0.5, and 1. Wagenmakers et al. correct the case of 1 only, replacing it with
#' a value worth half an error, `1 - 1/(2 * n_trials)`. The corrections at 0 and
#' 0.5 are this package's own: 0 becomes `1/(2 * n_trials)`, by symmetry with 1,
#' and 0.5 becomes `0.5 + 1/(2 * n_trials)`. A cell at an accuracy of exactly
#' 0.5 therefore comes back with a small positive drift whose sign is set by
#' the correction, not by the data. The correction is applied silently, because
#' a warning per cell would bury a simulation run. Which cells were corrected
#' comes back in the `edge_corrected` column, so a script can count them. It is
#' a column rather than an attribute so that it survives `[`, `rbind()`, and
#' the dplyr verbs.
#'
#' EZ is fragile under contamination: a handful of fast guesses moves the drift
#' estimate a long way (Ratcliff, 2008). That fragility is the point of the
#' comparison this package exists to support, not a reason to avoid the
#' estimator.
#'
#' @references
#' Wagenmakers, E.-J., van der Maas, H. L. J., & Grasman, R. P. P. P. (2007). An
#' EZ-diffusion model for response time and accuracy. *Psychonomic Bulletin &
#' Review*, *14*(1), 3–22. \doi{10.3758/bf03194023}
#'
#' Ratcliff, R. (2008). The EZ diffusion method: Too EZ? *Psychonomic Bulletin &
#' Review*, *15*(6), 1218–1228. \doi{10.3758/pbr.15.6.1218}
#'
#' @section Units:
#' Every time is in seconds. See "Units" in [rt_screen()] for what is checked
#' and how often it warns.
#'
#' @seealso [rt_summary()], which produces exactly the inputs this takes.
#'
#' @examples
#' # the worked example from Wagenmakers et al. (2007)
#' ez_ddm(
#'   mean_rt = 0.723, var_rt = 0.112, accuracy = 0.802,
#'   n_trials = 100, s = 0.1
#' )
#'
#' # the same, from the count of correct responses that rt_summary() returns
#' ez_ddm(
#'   mean_rt = 0.723, var_rt = 0.112, n_trials = 1000, n_upper = 802,
#'   s = 0.1
#' )
#'
#' @export
ez_ddm <- function(mean_rt, var_rt, accuracy = NULL, n_trials, s = 1,
                   n_upper = NULL) {
  .check_scalar(s, "s", lower = 0, incl_lower = FALSE)
  .stopif(
    !is.null(accuracy) && !is.null(n_upper),
    "Give either 'accuracy' or 'n_upper', not both."
  )
  .stopif(
    is.null(accuracy) && is.null(n_upper),
    "One of 'accuracy' and 'n_upper' is required."
  )
  # a bare NA is logical, and a column that is missing everywhere may be of any
  # type; neither is a reason to refuse the call
  as_number <- function(x, name) {
    if (is.atomic(x) && length(x) > 0L && all(is.na(x))) {
      return(as.numeric(x))
    }
    .stopif(
      !is.numeric(x),
      paste0("'", name, "' must be numeric, not ", class(x)[1], ".")
    )
    x
  }
  mean_rt <- as_number(mean_rt, "mean_rt")
  var_rt <- as_number(var_rt, "var_rt")
  n_trials <- as_number(n_trials, "n_trials")
  observed_mean <- mean_rt[!is.na(mean_rt)]
  if (any(observed_mean > 10)) {
    .warn_units(c(ez_ddm = paste0(
      "'mean_rt' looks like milliseconds (largest value ",
      .fmt(max(observed_mean)), "). rtprep works in seconds: divide ",
      "'mean_rt' by 1000 and 'var_rt' by 1e6."
    )))
  }
  if (is.null(n_upper)) {
    accuracy <- as_number(accuracy, "accuracy")
    .stopif(
      any(accuracy < 0 | accuracy > 1, na.rm = TRUE),
      "'accuracy' must be between 0 and 1."
    )
  } else {
    n_upper <- as_number(n_upper, "n_upper")
    .check_wholes(n_upper, "n_upper")
  }
  .stopif(
    any(n_trials < 1, na.rm = TRUE),
    "'n_trials' must be at least 1."
  )

  sizes <- lengths(list(mean_rt, var_rt, accuracy %||% n_upper, n_trials))
  if (any(sizes == 0L)) {
    return(data.frame(
      drift = numeric(0), bound = numeric(0), ndt = numeric(0),
      edge_corrected = logical(0)
    ))
  }
  n <- max(sizes)
  .warnif(
    any(n %% sizes != 0L),
    "Longer argument is not a multiple of the shorter ones; recycling anyway."
  )
  mean_rt <- rep_len(mean_rt, n)
  var_rt <- rep_len(var_rt, n)
  n_trials <- rep_len(n_trials, n)
  if (is.null(n_upper)) {
    accuracy <- rep_len(accuracy, n)
  } else {
    n_upper <- rep_len(n_upper, n)
    .stopif(
      any(n_upper > n_trials, na.rm = TRUE),
      "'n_upper' cannot exceed 'n_trials'."
    )
    accuracy <- n_upper / n_trials
  }

  # the equations divide by logit(Pc), so 0, 0.5 and 1 all have to be nudged
  # by half a trial; only the shift at 1 is Wagenmakers et al.'s
  # every shift is read off the accuracy that came in: a corrected value must
  # not be corrected again by the next line
  shift <- 1 / (2 * n_trials)
  pc <- accuracy
  corrected <- !is.na(accuracy) & accuracy %in% c(0, 0.5, 1)
  at_one <- !is.na(accuracy) & accuracy == 1
  at_zero <- !is.na(accuracy) & accuracy == 0
  at_half <- !is.na(accuracy) & accuracy == 0.5
  pc[at_one] <- 1 - shift[at_one]
  pc[at_zero] <- shift[at_zero]
  pc[at_half] <- 0.5 + shift[at_half]

  s2 <- s^2
  # a single trial leaves no room for the correction: 0 and 1 both land on 0.5,
  # where the equations break down for a different reason
  usable <- !is.na(pc) & !is.na(var_rt) & !is.na(mean_rt) & !is.na(n_trials) &
    is.finite(var_rt) & var_rt > 0 & !(corrected & n_trials < 2)

  drift <- bound <- ndt <- rep(NA_real_, n)
  if (any(usable)) {
    i <- usable
    logit <- stats::qlogis(pc[i])
    x <- logit * (logit * pc[i]^2 - logit * pc[i] + pc[i] - 0.5) / var_rt[i]
    v <- sign(pc[i] - 0.5) * s * x^(1 / 4)
    a <- s2 * logit / v
    y <- -v * a / s2
    mdt <- (a / (2 * v)) * (1 - exp(y)) / (1 + exp(y))

    drift[i] <- v
    bound[i] <- a
    ndt[i] <- mean_rt[i] - mdt
  }

  data.frame(
    drift = drift, bound = bound, ndt = ndt, edge_corrected = corrected
  )
}
