#' Screening rules
#'
#' @description
#' Rule constructors are parameter objects: they validate their arguments and
#' describe themselves, but perform no computation on data. Pass one to
#' [rt_screen()], which applies it and returns the same four per-trial columns
#' whichever rule was used.
#'
#' Rules from incompatible families therefore become directly comparable:
#'
#' * `rule_cutoff()` applies fixed absolute bounds.
#' * `rule_sd()` applies a location/spread criterion, covering both the SD
#'   criterion and the median absolute deviation criterion.
#' * `rule_mad()` is a thin alias of
#'   `rule_sd(center = "median", scale = "mad")`.
#' * `rule_iqr()` applies Tukey's quartile fences, asymmetric by construction.
#' * `rule_recursive()` applies the sample-size-dependent criteria of van Selst
#'   and Jolicoeur (1994).
#' * `rule_ewma()` applies the accuracy control chart of Vandekerckhove and
#'   Tuerlinckx (2007).
#' * `rule_mixture()` fits a uniform-contaminant mixture by EM.
#' * `rule_none()` is a pass-through baseline.
#' * `rule_oracle()` is perfect exclusion, for generated data with known truth.
#'
#' A rule carries the wording that [print()] and [report_screening()] use, built
#' from its settings when it is built. To change a setting, build the rule
#' again with the new value; editing an element (`rule$min <- 0.5`) changes what
#' the rule screens with and leaves its label, description and wording as they
#' were.
#'
#' @param min,max Absolute bounds in seconds. Bounds are **inclusive**: a trial
#'   is flagged only when it falls strictly outside. `max = Inf` leaves the
#'   upper tail untouched. A bound in
#'   milliseconds is caught when it removes every trial; see "Units" in
#'   [rt_screen()].
#' @param n_sd,n_mad Multiplier applied to the spread statistic.
#' @param transform The scale a location and spread criterion is computed on:
#'   `"none"` (seconds, the default), `"log"` (`log(rt)`, the natural
#'   logarithm) or `"inverse"` (`1 / rt`, speed in responses per second).
#'   Response times are passed in seconds whatever the scale, and the bounds in
#'   [screen_fits()] are in seconds; see "Criteria on a transformed scale".
#' @param center Location statistic, `"mean"` or `"median"`.
#' @param scale Spread statistic, `"sd"` or `"mad"`. `"mad"` uses [stats::mad()]
#'   and so carries the usual consistency constant of 1.4826.
#' @param k Multiplier applied to the interquartile range when placing Tukey's
#'   fences. 1.5 marks an outlier, 3 a far-out point.
#' @param contaminant Logical vector, one value per trial, marking which trials
#'   are contaminants. `NA` means unknown, and an unknown trial is kept.
#' @param type Which recursive criterion to use; see Details.
#' @param include_max Whether the largest response time enters the mean and
#'   standard deviation from which the criterion is built. Applies to
#'   `type = "moving"` only.
#' @param lambda Smoothing weight of the exponentially weighted moving average,
#'   in `(0, 1]`. Smaller values average over more trials.
#' @param L Control-limit multiplier; the chart signals when the average
#'   departs from chance by more than `L` standard errors.
#' @param chance Accuracy expected from a contaminant response, known from the
#'   design (0.5 for a two-alternative task).
#' @param distribution Parametric distribution for the valid response time
#'   component of the mixture.
#' @param bound Length-2 bounds of the uniform contaminant component. Each
#'   element may be a number, or `"min"`/`"max"` for a data-driven bound.
#' @param use_accuracy Whether accuracy enters the mixture likelihood.
#'   **Experimental**; see Details.
#' @param init Starting value for the contaminant proportion.
#' @param max_prop Upper bound on the estimated contaminant proportion.
#' @param maxit Maximum number of EM iterations. A fit that reaches `maxit` is
#'   reported as unconverged and keeps every trial in its group. The default
#'   is the one `bmm::flag_contaminant_rts()` has (500, as of `bmm` 1.4.2).
#' @param tol Convergence tolerance on the log-likelihood.
#'
#' @return An object of class `c("rtprep_rule_<name>", "rtprep_rule")`: a list
#'   of validated parameters plus a `label` element used for the `.rule` column
#'   of [rt_screen()]. The attributes `description`, `phrase`, `references` and
#'   `estimates` hold what [print()] and [report_screening()] say about it; see
#'   "Describing a rule for the report" in [extending].
#'
#' @seealso [rt_screen()] to apply a rule; [screen_compare()] to apply several;
#'   [rule_all()] to combine them; [rule_hierarchical()] for a criterion pooled
#'   across groups; [rule_residual()] for a criterion on the residuals of a
#'   model you have fitted. Two further, experimental rules are unexported and
#'   documented in `?rules_experimental`.
#'
#' @name rules
NULL

#' @rdname rules
#'
#' @details
#' # Absolute cutoffs
#'
#' The oldest and still the most common screen: discard anything faster than a
#' plausible minimum or slower than a plausible maximum. Ratcliff (1993) is the
#' standard treatment; Ulrich and Miller (1994) is the counterweight, showing
#' that truncation biases the surviving distribution even when it removes real
#' contaminants.
#'
#' Bounds are inclusive, so `rule_cutoff(min = 0.18)` keeps a response time of
#' exactly 180 ms, since 180 ms is not *below* 180 ms. Note that `trimr` uses
#' strict comparisons, so the two implementations can disagree on a trial
#' sitting exactly on a bound.
#'
#' @references
#' Ratcliff, R. (1993). Methods for dealing with reaction time outliers.
#' *Psychological Bulletin*, *114*(3), 510–532.
#' \doi{10.1037/0033-2909.114.3.510}
#'
#' Ulrich, R., & Miller, J. (1994). Effects of truncation on reaction time
#' analysis. *Journal of Experimental Psychology: General*, *123*(1), 34–80.
#' \doi{10.1037/0096-3445.123.1.34}
#'
#' @examples
#' rule_cutoff(0.18, 3)
#'
#' @export
rule_cutoff <- function(min = 0, max = Inf) {
  .check_scalar(min, "min", lower = 0)
  .check_scalar(max, "max", lower = 0, incl_lower = FALSE, allow_inf = TRUE)
  .stopif(min >= max, "'min' must be less than 'max'.")

  has_min <- min > 0
  has_max <- is.finite(max)
  phrase <- if (has_min && has_max) {
    paste0("absolute cutoffs at ", .fmt(min), " and ", .fmt(max), " seconds")
  } else if (has_min) {
    paste0("an absolute lower cutoff at ", .fmt(min), " seconds")
  } else if (has_max) {
    paste0("an absolute upper cutoff at ", .fmt(max), " seconds")
  } else {
    "absolute cutoffs that excluded nothing, having no finite bound"
  }

  new_rule(
    "cutoff",
    label = paste0("cutoff(", .fmt(min), ", ", .fmt(max), ")"),
    min = min, max = max,
    description = paste0(
      "Exclude trials outside [", .fmt(min), ", ", .fmt(max),
      "] seconds (bounds inclusive)."
    ),
    phrase = phrase,
    references = c("ratcliff1993", "ulrich1994"),
    estimates = FALSE
  )
}

#' @rdname rules
#'
#' @details
#' # Location and spread criteria
#'
#' `rule_sd()` flags trials further than `n_sd` spread units from a centre,
#' recomputed within each group of [rt_screen()]. `center = "mean", scale =
#' "sd"` is the standard deviation criterion, modal practice in the field;
#' `center = "median", scale = "mad"` is the median absolute deviation
#' criterion recommended by Leys et al. (2013), also available as
#' `rule_mad()`.
#'
#' One constructor covers both because they are one family: the same algorithm
#' with a different location/spread pair. Miller (1991) is the standard warning
#' about the standard deviation criterion: the proportion of a skewed
#' distribution that survives a fixed multiplier depends on sample size, so the
#' criterion silently changes what it removes as trial counts vary. That
#' dependence is what `rule_recursive()` was designed to remove.
#'
#' When the spread statistic cannot be used, because a group holds fewer than
#' two observed trials or because the spread is zero, nothing is flagged; see
#' [extending] for the contract this follows from.
#'
#' @section Criteria on a transformed scale:
#' `rule_sd()`, `rule_mad()`, `rule_iqr()` and [rule_hierarchical()] take
#' `transform = "log"` or `"inverse"`, which places the criterion on
#' `log(rt)` or on `1 / rt` instead of on seconds. Miller (2023) evaluates a Z
#' criterion on log-transformed response times, and Cousineau and Chartier
#' (2010) describe transforming the data before locating outliers. The
#' response times are still passed in seconds, so the units check and every
#' other rule are unaffected, and a trial is judged in seconds against the
#' bounds that [screen_fits()] reports: `lower` and `upper` are response times
#' whatever the scale, so they compare across rules and transforms. The
#' location and spread (`center`, `scale`, `q1`, `q3`, `iqr`) stay on the scale
#' of the criterion, and a `transform` column says which. `.reason` always
#' describes the response time: a trial with a large speed is `"too_fast"`.
#'
#' A criterion that is symmetric on the transformed scale is not symmetric in
#' seconds: on the log scale the upper bound lies further from the centre than
#' the lower one, and on the inverse scale a lower speed bound at or below zero
#' means that no response time is slow enough to be flagged, in which case
#' `upper` is `Inf`.
#'
#' A group that cannot be evaluated on the transformed scale (too few trials,
#' or no spread) keeps every trial, as on the raw scale.
#'
#' @references
#' Cousineau, D., & Chartier, S. (2010). Outliers detection and treatment: A
#' review. *International Journal of Psychological Research*, *3*(1), 58–67.
#' \doi{10.21500/20112084.844}
#'
#' Leys, C., Ley, C., Klein, O., Bernard, P., & Licata, L. (2013). Detecting
#' outliers: Do not use standard deviation around the mean, use absolute
#' deviation around the median. *Journal of Experimental Social Psychology*,
#' *49*(4), 764–766. \doi{10.1016/j.jesp.2013.03.013}
#'
#' Miller, J. (1991). Reaction time analysis with outlier exclusion: Bias varies
#' with sample size. *The Quarterly Journal of Experimental Psychology Section
#' A*, *43*(4), 907–912. \doi{10.1080/14640749108400962}
#'
#' Miller, J. (2023). Outlier exclusion procedures for reaction time analysis:
#' The cures are generally worse than the disease. *Journal of Experimental
#' Psychology: General*, *152*(11), 3189–3217. \doi{10.1037/xge0001450}
#'
#' @examples
#' rule_sd(2.5)
#' rule_mad(3)
#'
#' # the same criterion on seconds, on log response times and on speed
#' screen_compare(
#'   rt_example$rt,
#'   list(
#'     seconds = rule_sd(2.5),
#'     log = rule_sd(2.5, transform = "log"),
#'     inverse = rule_sd(2.5, transform = "inverse")
#'   ),
#'   .by = rt_example$id
#' )
#'
#' @export
rule_sd <- function(n_sd = 2.5, center = c("mean", "median"),
                    scale = c("sd", "mad"),
                    transform = c("none", "log", "inverse")) {
  .check_scalar(n_sd, "n_sd", lower = 0, incl_lower = FALSE)
  center <- match.arg(center)
  scale <- match.arg(scale)
  transform <- .match_choice(transform)

  new_rule(
    "sd",
    label = paste0(
      "sd(", .fmt(n_sd), ", ", center, ", ", scale, .label_transform(transform),
      ")"
    ),
    n_sd = n_sd, center = center, scale = scale, transform = transform,
    description = paste0(
      "Exclude trials more than ", .fmt(n_sd), " x ", scale, " from the ",
      center, .of_scale(transform), ", computed per group."
    ),
    phrase = .spread_phrase(n_sd, center, scale, transform),
    # Leys et al. (2013) is the reference *for* the MAD criterion: its argument
    # is that the mean and standard deviation are the wrong choice. Citing it
    # beside a mean/SD screen would hand the reader a paper arguing against
    # what was done. Miller (1991) is the sample-size bias, which applies to
    # both.
    references = c(
      if (center == "median" && scale == "mad") "leys2013", "miller1991",
      .transform_references(transform, center == "mean" && scale == "sd")
    )
  )
}

# What the three rules that take `transform` say about the scale. "none" adds
# nothing anywhere, so a rule at the default reads as it did before the
# argument existed.
.label_transform <- function(transform) {
  if (transform == "none") "" else paste0(", ", transform)
}

.of_scale <- function(transform) {
  switch(transform, none = "", log = " of log(rt)", inverse = " of 1/rt")
}

.in_scale <- function(transform) {
  switch(transform,
    none = "", log = " on log(rt)", inverse = " on 1/rt"
  )
}

.scale_words <- function(transform) {
  switch(transform,
    none = "",
    log = " of the log-transformed response times",
    inverse = " of the inverse-transformed response times (1/RT)"
  )
}

# The source for the approach and, for the mean and standard deviation on log
# response times, the one that evaluates exactly that procedure. Nothing read
# describes a criterion on 1/RT, so it adds nothing.
.transform_references <- function(transform, mean_sd) {
  if (transform != "log") {
    return(NULL)
  }
  c("cousineau2010", if (mean_sd) "miller2023")
}

# Shared with the hierarchical rule, which takes the same settings.
.spread_phrase <- function(n_sd, center, scale, transform = "none") {
  units <- switch(scale,
    sd = "standard deviations",
    mad = "median absolute deviations"
  )
  paste0(
    "a criterion of ", .fmt(n_sd), " ", units, " around the ", center,
    .scale_words(transform)
  )
}

#' @rdname rules
#' @export
rule_mad <- function(n_mad = 2.5, transform = c("none", "log", "inverse")) {
  rule_sd(
    n_mad,
    center = "median", scale = "mad", transform = .match_choice(transform)
  )
}

#' @rdname rules
#'
#' @details
#' # Quartile fences
#'
#' `rule_iqr()` flags trials outside Tukey's fences, `Q1 - k * IQR` and
#' `Q3 + k * IQR`, with quartiles at R's default type 7. `k = 1.5` is Tukey's
#' (1977) value and `k = 3` his marker for a far-out point. It is the criterion
#' a boxplot draws, and so the one behind "I removed the points outside the
#' whiskers".
#'
#' Not quite, though: [grDevices::boxplot.stats()] places the fences at
#' `fivenum()` hinges rather than at type-7 quartiles, and the two differ at
#' some sample sizes -- for `n = 10` and `n = 50` in a quick check, not for
#' `n = 9`, `11` or `51`. `rule_iqr()` uses the quartiles, which is what
#' [stats::quantile()] and `ggplot2::geom_boxplot()` use.
#'
#' It belongs to neither family above. `rule_cutoff()` fixes its bounds in
#' advance; `rule_sd()` places them symmetrically around a centre. Tukey's
#' fences are estimated from the data like the second and asymmetric like
#' neither, so on a right-skewed response time distribution the upper fence sits
#' further from the median than the lower one. That asymmetry is the reason to
#' have it: a symmetric criterion on skewed data spends its budget in the tail
#' the distribution is thin in.
#'
#' Fewer than four observed trials in a group, or an interquartile range of
#' zero, flags nothing.
#'
#' @references
#' Tukey, J. W. (1977). *Exploratory data analysis*. Addison-Wesley.
#'
#' @examples
#' rule_iqr()
#' rule_iqr(3)
#' rule_iqr(1.5, transform = "log")
#'
#' @export
rule_iqr <- function(k = 1.5, transform = c("none", "log", "inverse")) {
  .check_scalar(k, "k", lower = 0, incl_lower = FALSE)
  transform <- .match_choice(transform)

  new_rule(
    "iqr",
    label = paste0("iqr(", .fmt(k), .label_transform(transform), ")"),
    k = k, transform = transform,
    description = paste0(
      "Exclude trials outside Tukey's fences", .in_scale(transform), ", Q1 - ",
      .fmt(k), " x IQR and Q3 + ", .fmt(k), " x IQR, computed per group."
    ),
    phrase = paste0(
      "Tukey's fences at ", .fmt(k), " times the interquartile range",
      .scale_words(transform)
    ),
    references = c("tukey1977", .transform_references(transform, FALSE))
  )
}

#' @rdname rules
#'
#' @details
#' # Recursive and moving criteria
#'
#' Van Selst and Jolicoeur (1994) answered Miller's (1991) sample-size problem
#' by making the multiplier itself depend on the number of trials. `rtprep`
#' ships their published criteria (their Table 4, tabulated at 4 to 15, 20,
#' 25, 30, 35, 50, and 100 trials), linearly interpolated between the tabulated
#' sample sizes as the table's note instructs and as `trimr` does. Below 4 no
#' criterion exists and nothing is flagged; above 100 the value for 100 is
#' used. At one size the values follow `trimr` and not the article: for the
#' moving criterion at 10 trials `trimr` has 2.17 where Table 4 prints 2.173.
#'
#' * `type = "moving"` is their non-recursive moving criterion: one pass, with
#'   the multiplier read off the table for the group's trial count.
#' * `type = "modified"` is the modified recursive procedure: the largest
#'   remaining response time is *temporarily set aside* while the mean and
#'   standard deviation are computed, the most extreme trial at each end is
#'   removed if it falls outside the resulting bounds, and the procedure repeats
#'   until nothing is removed or fewer than five trials remain. That stop
#'   follows `trimr`, which also stops below five; the article stops when the
#'   sample falls below four. The temporary
#'   exclusion is what makes the rule bite, so it applies whatever `include_max`
#'   says; `include_max` governs `type = "moving"` only.
#' * `type = "hybrid"` averages the two. Per trial, `.prob` is the mean of the
#'   two rules' decisions and so takes the value 0, 0.5, or 1; under the default
#'   keep policy a trial survives only if both rules keep it.
#'
#' Note that van Selst and Jolicoeur's published hybrid statistic is the mean of
#' the two *condition means*, which no single per-trial keep vector can
#' reproduce, because the two means have different denominators. To recover the
#' published statistic, summarise the two rules separately and average:
#'
#' ```r
#' keep_moving <- rt_screen(rt, rule = rule_recursive("moving"))$.keep
#' moving <- rt_summary(rt[keep_moving])
#' keep_modif <- rt_screen(rt, rule = rule_recursive("modified"))$.keep
#' modif <- rt_summary(rt[keep_modif])
#' (moving$mean_rt + modif$mean_rt) / 2
#' ```
#'
#' @references
#' Van Selst, M., & Jolicoeur, P. (1994). A solution to the effect of sample
#' size on outlier elimination. *The Quarterly Journal of Experimental
#' Psychology Section A*, *47*(3), 631–650. \doi{10.1080/14640749408401131}
#'
#' Cousineau, D., & Chartier, S. (2010). Outliers detection and treatment: A
#' review. *International Journal of Psychological Research*, *3*(1), 58–67.
#' \doi{10.21500/20112084.844}
#'
#' @examples
#' rule_recursive("modified")
#'
#' @export
rule_recursive <- function(type = c("moving", "modified", "hybrid"),
                           include_max = TRUE) {
  type <- match.arg(type)
  .check_flag(include_max, "include_max")

  new_rule(
    "recursive",
    label = paste0("recursive(", type, ")"),
    type = type, include_max = include_max,
    description = paste0(
      "Van Selst & Jolicoeur (1994) ",
      switch(type,
        moving = "moving criterion, one pass",
        modified = "modified recursive criterion, iterated",
        hybrid = "moving and modified recursive criteria, combined per trial"
      ),
      "."
    ),
    # no year here: the citation clause carries it, and naming the year twice
    # in one paragraph reads as a mistake
    phrase = switch(type,
      moving = "the moving criterion of Van Selst and Jolicoeur",
      modified = "the modified recursive criterion of Van Selst and Jolicoeur",
      hybrid = paste(
        "a per-trial combination of the moving and modified recursive",
        "criteria of Van Selst and Jolicoeur"
      )
    ),
    references = c("vanselst1994", "cousineau2010")
  )
}

#' @rdname rules
#'
#' @details
#' # Accuracy control chart
#'
#' `rule_ewma()` is the exponentially weighted moving average cutoff introduced
#' with DMAT (Vandekerckhove & Tuerlinckx, 2007), and the only *published*
#' screen that uses accuracy rather than response time alone. Trials are ordered
#' from fastest to slowest and an exponentially weighted average of accuracy is
#' accumulated, starting from `chance`. The control limit at trial \eqn{i} is
#'
#' \deqn{\mathrm{UCL}_i = \gamma + L\,\sigma
#'   \sqrt{\frac{\lambda}{2-\lambda}\left(1-(1-\lambda)^{2i}\right)},}
#'
#' with \eqn{\gamma} the chance rate and \eqn{\sigma = \sqrt{\gamma(1-\gamma)}}
#' the standard deviation of a guess. The cutoff is the response time at which
#' the average first rises above the limit: below it, accuracy is
#' indistinguishable from guessing, so those trials are flagged. If the average
#' never crosses, nothing is flagged.
#'
#' The chart lags, and the lag is a cost rather than an implementation detail:
#' the average needs several trials above chance before it clears the limit, so
#' the cutoff lands past the point where accuracy actually rose and valid trials
#' just above it are flagged along with the guesses. Smaller `lambda` averages
#' over more trials and overshoots further. Ratcliff and Kang (2021) note that
#' this rule has not found much use; `rtprep` ships it as the published
#' accuracy-based comparator, not as a recommendation.
#'
#' This rule requires `response`, read as accuracy: 1 for a correct response and
#' 0 for an error. `"upper"` and `"lower"` are accepted as synonyms of
#' `"correct"` and `"error"`, never as the boundary reached.
#'
#' The chart's premise is that a guess is correct with probability `chance`.
#' It fails when guesses are correct more or less often than that, for instance
#' when guesses favour one response and the stimulus classes are unequal, or
#' when each stimulus class is screened on its own. Vandekerckhove and
#' Tuerlinckx (2007, p. 1021) switched the chart off for an analysis whose
#' responses were not classified as correct or incorrect, because guesses were
#' then not equally split between the two responses.
#'
#' @references
#' Vandekerckhove, J., & Tuerlinckx, F. (2007). Fitting the Ratcliff diffusion
#' model to experimental data. *Psychonomic Bulletin & Review*, *14*(6),
#' 1011–1026. \doi{10.3758/bf03193087}
#'
#' Ratcliff, R., & Kang, I. (2021). Qualitative speed-accuracy tradeoff effects
#' can be explained by a diffusion/fast-guess mixture model. *Scientific
#' Reports*, *11*, 15169. \doi{10.1038/s41598-021-94451-7}
#'
#' @examples
#' rule_ewma(lambda = 0.05)
#'
#' @export
# `lambda` and `L` keep the notation of the control-chart literature that the
# rule comes from, so the code reads against the paper.
rule_ewma <- function(lambda = 0.01, L = 1.5, chance = 0.5) {
  .check_scalar(lambda, "lambda", lower = 0, upper = 1, incl_lower = FALSE)
  .check_scalar(L, "L", lower = 0, incl_lower = FALSE)
  .check_scalar(chance, "chance",
    lower = 0, upper = 1,
    incl_lower = FALSE, incl_upper = FALSE
  )

  setting <- paste0(
    "departs from ", .fmt(chance), " (lambda = ", .fmt(lambda),
    ", L = ", .fmt(L), ")"
  )
  new_rule(
    "ewma",
    label = paste0("ewma(", .fmt(lambda), ", ", .fmt(L), ")"),
    lambda = lambda, L = L, chance = chance,
    description = paste0(
      "Exclude trials faster than the response time at which accuracy first ",
      setting, "."
    ),
    phrase = paste0(
      "an exponentially weighted moving average control chart on accuracy, ",
      "which excludes trials faster than the point at which accuracy first ",
      setting
    ),
    references = c("vandekerckhove2007", "ratcliffkang2021"),
    needs_response = TRUE
  )
}

#' Experimental screening rules (not exported)
#'
#' @description
#' Two rules kept out of the exported roster. A function on the package index
#' reads as a recommendation, and neither is one. The code, its tests, and
#' this page stay so that the rules' behaviour and failure modes can be
#' inspected. Neither is part of the supported interface, so either can
#' change without notice. Both return a rule object that [rt_screen()]
#' applies like any other.
#'
#' @param q_cut Lower quantile of the tentative cut, in (0, 0.5). The
#'   validation reference quantile is `2 * q_cut`.
#' @param s_accept Minimum proportional shift of the surviving minimum toward
#'   the reference quantile for the tentative cut to be accepted.
#' @param c_ndt Multiplier on the fitted non-decision time that sets the
#'   support bound, in (0, 1]: no valid response time can undercut
#'   non-decision time, so nothing above 1 has a grounding.
#' @param refit Whether to refit the EZ model once on the survivors and
#'   re-flag against the updated non-decision time. Exactly one refit; the
#'   rule never iterates to convergence.
#'
#' @return An object of class `c("rtprep_rule_<name>", "rtprep_rule")`, as
#'   for the exported constructors in [rules].
#'
#' @details
#' # Adaptive leading-edge trim
#'
#' `rule_adaptive_trim()` cuts at a lower quantile and keeps the cut only if
#' it looks like removed contaminants rather than removed edge. It turns an
#' unconditional lower trim into a validated one: cut at
#' the empirical `q_cut` quantile, then measure how far the surviving minimum
#' shifted toward the reference quantile at `2 * q_cut`,
#'
#' \deqn{S = \frac{\min(kept) - \min(all)}{q_{2 q_{cut}}(all) - \min(all)},}
#'
#' and keep the cut only when `S >= s_accept`. Displaced fast contaminants sit
#' in a low block with a gap to the core, so removing them jumps the minimum
#' most of the way to the reference (`S` near 1); a genuinely steep leading
#' edge bunches its fastest trials, so cutting them barely moves the minimum
#' (`S` near 0). When the cut is rejected the rule removes nothing, and the
#' computed `S` and the decision are reported in `attr(x, "fits")` either way.
#'
#' What the statistic actually detects is a *gap* below the leading edge.
#' Across-trial variability in non-decision time smears a clean edge into
#' exactly such a shallow front, which is the rule's documented false-alarm
#' mode. Groups with fewer than 20 trials, and groups whose reference quantile
#' ties the minimum, are left untouched.
#'
#' @keywords internal
#' @aliases rules_experimental
#' @rdname rules_experimental
rule_adaptive_trim <- function(q_cut = 0.05, s_accept = 0.5) {
  .check_scalar(q_cut, "q_cut",
    lower = 0, upper = 0.5,
    incl_lower = FALSE, incl_upper = FALSE
  )
  .check_scalar(s_accept, "s_accept", lower = 0, incl_lower = FALSE)

  shift <- paste0(
    "applied only where the surviving minimum shifts at least ",
    .fmt(s_accept), " of the way to the q", .fmt(200 * q_cut), " quantile"
  )
  new_rule(
    "adaptive_trim",
    label = paste0(
      "adaptive_trim(", .fmt(q_cut), ", ", .fmt(s_accept), ")"
    ),
    q_cut = q_cut, s_accept = s_accept,
    description = paste0(
      "Cut the fastest ", .fmt(100 * q_cut), "% only when the surviving ",
      "minimum shifts at least ", .fmt(s_accept), " of the way to the ",
      "q", .fmt(200 * q_cut), " quantile (experimental)."
    ),
    phrase = paste0(
      "an adaptive trim of the fastest ", .fmt(100 * q_cut),
      "% of trials, ", shift, " (experimental)"
    )
  )
}

#' @rdname rules_experimental
#'
#' @details
#' # EZ support screen
#'
#' `rule_ez_support()` flags trials the fitted model says are impossible. Its
#' two failure modes follow from that premise: late delayed start-ups drag the
#' fitted non-decision time below zero and the rule reverts to keeping
#' everything, while across-trial variability in non-decision time pushes
#' genuine trials under the bound and the rule removes them. Every
#' evidence accumulation model writes a response time as
#' non-decision time plus a strictly positive decision time, so no valid trial
#' can undercut non-decision time. The rule fits the closed-form EZ model to a
#' group's trials, flags everything below `c_ndt` times the fitted
#' non-decision time, refits once on the survivors (`refit = TRUE`), re-flags
#' against the updated estimate, and stops there. It never iterates further,
#' because lower-tail removal shrinks the variance and pushes the estimate
#' upward, a one-way ratchet that unlimited iteration would run away with.
#'
#' The catch is the point: fast contaminants drag the fitted non-decision time
#' down, so the rule's premise is poisoned by exactly the trials it hunts.
#' Whether one refit recovers the threshold is an empirical question, not a
#' guarantee. Groups with fewer than ten trials, unusable fits (including a
#' negative fitted non-decision time, which contaminated moments can produce),
#' and fits that would flag more than half the group all remove nothing, with
#' `usable = FALSE` in `attr(x, "fits")`. That last guard is defensive: at
#' `c_ndt <= 1` a first-pass EZ threshold cannot exceed the sample median,
#' because the mean never sits more than one standard deviation above the
#' median while the implied decision-time mean always exceeds it.
#'
#' This rule requires `response`, read as accuracy: 1 for a correct response and
#' 0 for an error. `"upper"` and `"lower"` are accepted as synonyms of
#' `"correct"` and `"error"`, never as the boundary reached.
#'
#' @keywords internal
rule_ez_support <- function(c_ndt = 1, refit = TRUE) {
  .check_scalar(c_ndt, "c_ndt", lower = 0, upper = 1, incl_lower = FALSE)
  .check_flag(refit, "refit")

  new_rule(
    "ez_support",
    label = paste0(
      "ez_support(", .fmt(c_ndt), if (refit) ", refit", ")"
    ),
    c_ndt = c_ndt, refit = refit,
    description = paste0(
      "Exclude trials below ", .fmt(c_ndt), " x the closed-form EZ ",
      "non-decision time", if (refit) ", refitted once on the survivors",
      " (experimental)."
    ),
    phrase = paste0(
      "exclusion of trials below ",
      if (isTRUE(all.equal(c_ndt, 1))) {
        "the closed-form EZ non-decision time"
      } else {
        paste0(.fmt(c_ndt), " times the closed-form EZ non-decision time")
      },
      if (refit) ", refitted once on the survivors", " (experimental)"
    ),
    needs_response = TRUE
  )
}

#' @rdname rules
#'
#' @details
#' # Mixture flagging
#'
#' `rule_mixture()` fits, per group, a two-component mixture of a uniform
#' contaminant distribution over `bound` and a parametric response time
#' distribution, by expectation maximisation. Ratcliff and Tuerlinckx (2002)
#' put a uniform contaminant component, with a mixing probability, inside the
#' fit of the diffusion model. The mixture of a uniform and an ex-Gaussian
#' distribution, the default core here, is the one Wagenmakers et al. (2008,
#' p. 1230) describe, following Ratcliff and Tuerlinckx. The lognormal and
#' inverse Gaussian cores replace the ex-Gaussian in the same mixture. `.prob`
#' is then the posterior probability that a trial came from the response time
#' component. This is the one rule in the package that returns something other
#' than 0 and 1, and the reason [rt_screen()] separates the probability from the
#' keep decision at all.
#'
#' The bounds of the uniform component are buffered outward from the observed
#' range by half its width. Without that buffer the uniform's edges sit exactly
#' on data points and the mixture is barely identifiable.
#'
#' Which core distribution you choose matters more than it looks. On a tight
#' block of fast guesses the ex-Gaussian can absorb the block by widening its
#' Gaussian part and driving `tau` to zero, reporting no contamination at all,
#' where the lognormal and inverse Gaussian cores find it. The same thing
#' happens in `bmm`'s implementation, so it is a property of the model rather
#' than of either package. The example at the end of this page draws one such
#' sample, 400 valid trials and a block of 40 fast guesses: there the
#' ex-Gaussian core flags none of the 40 and the lognormal core flags all of
#' them. It shows what happens in that sample, not how often it happens. It is
#' still a reason to check `attr(x, "fits")$contaminant_prop` against what you
#' expected rather than trusting the default.
#'
#' The ex-Gaussian core also has no closed-form update: its parameters are
#' found by numerical optimisation inside every EM step, where the lognormal
#' and inverse Gaussian cores are updated exactly. For some groups that
#' optimisation stops early. The fit is then still reported as converged, but
#' the `par_*` values and `loglik` in `attr(x, "fits")` are not the
#' maximum-likelihood values, and they can differ between platforms, as can
#' whether a group converges at all. The keep decisions usually change little,
#' but a group whose fit ends elsewhere can keep other trials. Read a single
#' group's ex-Gaussian parameters with that in mind.
#'
#' With the ex-Gaussian core, `attr(x, "fits")` also has `sigma_collapsed`. It
#' is `TRUE` when the fitted `sigma` is at or below 0.01 seconds, the floor of
#' the starting values, `FALSE` above it, and `NA` for a group whose fit did
#' not converge. It reports a property of the fit; it does not say the fit is
#' wrong, and it does not change any decision, probability or default. Inside
#' a composite rule the column carries the component's prefix, as in
#' `r2_sigma_collapsed`.
#'
#' When the EM does not converge, or a group has fewer than five trials inside
#' the bounds, **nothing is flagged** and `attr(x, "fits")$converged` is
#' `FALSE`. `rt_screen()` warns once for the whole call, naming how many groups
#' failed, rather than once per group. Note that `bmm` returns `NA`
#' probabilities in this situation; `rtprep` keeps the data, because an `NA`
#' would propagate into `.keep`.
#'
#' # Accuracy inside the likelihood
#'
#' `use_accuracy = TRUE` is **experimental**. It puts accuracy inside the
#' mixture likelihood rather than using it only afterwards, on the reasoning
#' that a fast trial that is *correct* is less likely to be a guess than a fast
#' trial that is an error, which an RT-only mixture cannot see. With `y`
#' the accuracy indicator, \eqn{\gamma} the chance rate known from the design,
#' and \eqn{p_c} the estimated accuracy of the decision process:
#'
#' \deqn{f(rt, y) = (1 - \pi) f_{RT}(rt \mid \theta)\, p_c^{y}(1-p_c)^{1-y}
#'   + \pi\, U(rt \mid a, b)\, \gamma^{y}(1-\gamma)^{1-y}.}
#'
#' \eqn{\gamma} is fixed, not estimated. The M-step for \eqn{p_c} is the
#' responsibility-weighted mean of `y`, so the extension costs the EM almost
#' nothing; the fitted value comes back as `p_correct` in `attr(x, "fits")`.
#'
#' The accuracy term is this package's own. Liu et al. (2020), listed under
#' References, are related work: they classify test-takers as effortful or not
#' with a latent class model of each person's accuracy and response times
#' across items. The unit they classify is the person, not a single response.
#'
#' ## What is known so far, and it is not all good
#'
#' The staging is deliberate, and the reasons are concrete. Three things hold
#' in the cases tried:
#'
#' * **It can order overlapping guesses better than response time alone.** Where
#'   contaminants fall inside the valid distribution's range, which is the case
#'   RT-only detection fails at, the joint posterior ranks them more accurately.
#' * **But the fit tends to collapse.** A contaminant proportion of zero is a
#'   fixed point of this EM, and the accuracy factor widens its basin because it
#'   favours the valid component on every correct trial. On exactly the
#'   overlapping case above, the fit converges cleanly with
#'   \eqn{\pi \approx 10^{-7}} and the rule removes nothing at all: the better
#'   ordering is one the keep policy never gets to act on. Check `collapsed` and
#'   `contaminant_prop` in `attr(x, "fits")` against what you expected.
#' * **It actively hurts when contaminants are as accurate as valid trials.**
#'   A delayed start-up still runs the decision process, so it is usually
#'   correct, and every correct contaminant has its contaminant evidence
#'   attenuated by \eqn{\gamma / p_c}. This is not neutrality: in the case tried
#'   the joint model loses a large part of the sensitivity the RT-only model
#'   had.
#'
#' The same deflation applies whenever observed accuracy is well above chance,
#' which in most response time paradigms is always. Treat a contaminant
#' proportion below the RT-only estimate as expected rather than as evidence of
#' a cleaner data set.
#'
#' Two things the method cannot enforce for you:
#'
#' * It assumes contaminants respond at `chance`. Get `chance` wrong, by
#'   screening a four-alternative task at 0.5, and detection degrades sharply.
#' * `response` is read as accuracy, 1 for correct and 0 for error.
#'   `"upper"` and `"lower"` are accepted as synonyms of `"correct"` and
#'   `"error"`, never as the boundary reached, so a column that codes the
#'   boundary is right only when the upper boundary is the correct response.
#'
#' Nothing forces the valid component to be the accurate one either. When a fit
#' comes back with \eqn{p_c} below `chance` the labels have swapped, which
#' usually means the two components are not separable at that contamination
#' rate. `rtprep` reports rather than constrains: `accuracy_inverted` in
#' `attr(x, "fits")`, plus one warning per call.
#'
#' @references
#' Liu, Y., Cheng, Y., & Liu, H. (2020). Identifying effortful individuals with
#' mixture modeling response accuracy and response time simultaneously to
#' improve item parameter estimation. *Educational and Psychological
#' Measurement*, *80*(4), 775–807. \doi{10.1177/0013164419895068}
#'
#' @references
#' Ratcliff, R., & Tuerlinckx, F. (2002). Estimating parameters of the diffusion
#' model: Approaches to dealing with contaminant reaction times and parameter
#' variability. *Psychonomic Bulletin & Review*, *9*(3), 438–481.
#' \doi{10.3758/bf03196302}
#'
#' Wagenmakers, E.-J., van der Maas, H. L. J., Dolan, C. V., & Grasman, R. P. P.
#' P. (2008). EZ does it! Extensions of the EZ-diffusion model. *Psychonomic
#' Bulletin & Review*, *15*(6), 1229–1235. \doi{10.3758/pbr.15.6.1229}
#'
#' @examples
#' rule_mixture("lognormal")
#'
#' # one generated sample: 400 valid trials and a block of 40 fast guesses
#' set.seed(7)
#' rt <- c(rnorm(400, 0.45, 0.05) + rexp(400, 1 / 0.15), runif(40, 0.10, 0.20))
#' guess <- rep(c(FALSE, TRUE), c(400, 40))
#'
#' # the share of the 40 guesses that each core distribution flags
#' vapply(c("exgaussian", "lognormal"), function(core) {
#'   mean(!rt_screen(rt, rule_mixture(core))$.keep[guess])
#' }, numeric(1))
#'
#' # a sample of identical response times has no spread to fit: its fitted sigma
#' # stays at the floor of the starting values
#' screen_fits(rep(0.5, 30), rule_mixture("exgaussian"))$sigma_collapsed
#'
#' # a sample with spread, here rt_example pooled, ends above it
#' screen_fits(rt_example$rt, rule_mixture("exgaussian"))$sigma_collapsed
#'
#' @export
rule_mixture <- function(
  distribution = c("exgaussian", "lognormal", "invgaussian"),
  bound = c("min", "max"), use_accuracy = FALSE,
  chance = 0.5, init = 0.05, max_prop = 0.5,
  maxit = 500, tol = 1e-6
) {
  distribution <- match.arg(distribution)
  bound <- .check_bound(bound)
  .check_flag(use_accuracy, "use_accuracy")
  .check_scalar(chance, "chance",
    lower = 0, upper = 1,
    incl_lower = FALSE, incl_upper = FALSE
  )
  .check_mixture_controls(init, max_prop, maxit, tol)

  label <- paste0(
    "mixture(", distribution, if (use_accuracy) ", accuracy", ")"
  )
  shape <- switch(distribution,
    exgaussian = "ex-Gaussian",
    invgaussian = "inverse Gaussian",
    distribution
  )
  new_rule(
    "mixture",
    label = label,
    distribution = distribution, bound = bound, use_accuracy = use_accuracy,
    chance = chance, init = init, max_prop = max_prop, maxit = maxit, tol = tol,
    description = paste0(
      "Flag trials by their posterior probability under a uniform-contaminant ",
      "/ ", distribution, " mixture",
      if (use_accuracy) ", using accuracy (experimental)", "."
    ),
    phrase = paste0(
      "a two-component mixture of a uniform contaminant distribution and ",
      if (grepl("^[aeiou]", shape)) "an" else "a", " ", shape,
      " response time distribution, fitted by expectation maximisation",
      # the bound is a setting that changes the answer, so two screens
      # differing only in it must not produce the same description
      if (is.numeric(bound)) {
        paste0(
          ", the contaminant distribution bounded at ", .fmt(bound[1]),
          " and ", .fmt(bound[2]), " seconds"
        )
      },
      if (use_accuracy) ", with accuracy in the likelihood (experimental)"
    ),
    references = if (distribution == "exgaussian") {
      "wagenmakers2008"
    } else {
      "ratcliff2002"
    },
    needs_response = use_accuracy
  )
}

# The mixture fit's controls, checked for rule_mixture() and for the `...` of
# rt_summary(method = "mixture") alike.
.check_mixture_controls <- function(init, max_prop, maxit, tol) {
  .check_scalar(init, "init",
    lower = 0, upper = 1,
    incl_lower = FALSE, incl_upper = FALSE
  )
  .check_scalar(max_prop, "max_prop", lower = 0, upper = 1, incl_lower = FALSE)
  .stopif(init >= max_prop, "'init' must be less than 'max_prop'.")
  .check_count(maxit, "maxit")
  .check_scalar(tol, "tol", lower = 0, incl_lower = FALSE)
  invisible(NULL)
}

# Contaminant bounds are either numbers or the strings "min"/"max", which
# rt_screen() resolves against each group's observed range.
.check_bound <- function(bound) {
  if (is.list(bound)) bound <- unlist(bound)
  .stopif(length(bound) != 2L, "'bound' must have length 2.")

  # c(0.1, "max") is a documented form, and c() has already turned the number
  # into the string "0.1", so a numeric-looking string has to count as numeric
  is_keyword <- vapply(bound, function(b) {
    !is.numeric(b) && tolower(as.character(b)) %in% c("min", "max")
  }, logical(1))
  value <- vapply(bound, function(b) {
    if (is.numeric(b)) {
      return(as.numeric(b))
    }
    suppressWarnings(as.numeric(as.character(b)))
  }, numeric(1))

  ok <- is_keyword | (is.finite(value) & value > 0)
  .stopif(
    !all(ok),
    "'bound' entries must be numeric or one of \"min\", \"max\"."
  )

  reversed <- all(is_keyword) &&
    identical(unname(tolower(as.character(bound))), c("max", "min"))
  .stopif(
    reversed || (all(!is_keyword) && value[1] >= value[2]),
    "'bound' lower bound must be below its upper bound."
  )
  bound
}

#' @rdname rules
#'
#' @details
#' # No screening
#'
#' `rule_none()` keeps every trial. It exists so that "no preprocessing" is an
#' entry in the roster rather than a missing row, and so that pipelines can be
#' compared against it without a special case.
#'
#' @examples
#' rule_none()
#'
#' @export
rule_none <- function() {
  new_rule(
    "none",
    label = "none",
    description = "Keep every trial.",
    phrase = "no screening",
    estimates = FALSE
  )
}

#' @rdname rules
#'
#' @details
#' # Perfect exclusion
#'
#' `rule_oracle()` removes exactly the trials you tell it are contaminants and
#' nothing else. It is not a method: on real data nobody has the vector it
#' needs. It is the ceiling the others are read against.
#'
#' The reason to have it is that a drop rate and a hit rate do not say what a
#' pipeline costs. Running the oracle through the same aggregation and the same
#' estimation as a real rule gives the error that remains when screening is
#' perfect, and the difference between the two is what the screening decision
#' actually bought. [r_contaminated()] returns the `contaminant` column this
#' takes, so the comparison is two calls.
#'
#' `contaminant` holds one value per trial and is subset alongside `rt`, so the
#' rule works under `.by` grouping like any other.
#'
#' @examples
#' truth <- rt_example$contaminant
#' oracle <- rule_oracle(truth)
#' oracle
#'
#' # what a real rule leaves behind, against what perfect exclusion leaves
#' screen_compare(
#'   rt_example$rt,
#'   list(mad = rule_mad(2.5), oracle = oracle),
#'   .by = rt_example$id
#' )
#'
#' @export
rule_oracle <- function(contaminant) {
  binary <- is.numeric(contaminant) && all(contaminant %in% c(0, 1, NA))
  .stopif(
    !is.logical(contaminant) && !binary,
    "'contaminant' must be a logical vector, one value per trial."
  )
  n_contaminant <- sum(contaminant, na.rm = TRUE)
  new_rule(
    "oracle",
    label = "oracle",
    contaminant = as.logical(contaminant),
    per_trial = "contaminant",
    description = paste0(
      "Exclude exactly the ", n_contaminant, " trials marked as ",
      "contaminants. Requires ground truth, so simulated data only."
    ),
    phrase = paste0(
      "perfect exclusion of the ", n_contaminant, " trials labelled as ",
      "contaminants, which requires ground truth and so is available for ",
      "simulated data only"
    ),
    estimates = FALSE
  )
}

#' @rdname rules
#' @param x A rule object.
#' @param ... Ignored.
#' @export
print.rtprep_rule <- function(x, ...) {
  cat("<rtprep rule>", x$label, "\n")
  rule <- .refresh_rule(x)
  desc <- if (is.null(.components(rule))) {
    attr(rule, "description") %||% "No description available."
  } else {
    .describe_composite(rule)
  }
  cat(" ", desc, "\n", sep = "")
  # a rule that carries its own function names what that function takes, which
  # is the one thing about it that is not visible from the outside
  if (inherits(x, "rtprep_rule_fun")) {
    cat(
      "  screened by a function of (",
      paste(.fun_formals(attr(x, "fun")), collapse = ", "), ")\n",
      sep = ""
    )
  }
  invisible(x)
}
