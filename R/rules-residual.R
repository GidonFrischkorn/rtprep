# A criterion on the residuals of a model fitted outside the screen. The values
# are standardised once, when the rule is built, and travel on the rule one per
# trial, so the engine can cut them to a group or to a stage without moving the
# criterion.

#' Screen on the residuals of a fitted model
#'
#' @description
#' Flags the trials whose standardised residual from a model you have fitted
#' lies more than `n_sd` from zero, in either direction. The model is fitted
#' before the screen and outside it. The rule takes the fitted model, or a
#' vector of values, standardises the residuals once over all trials and
#' carries them to [rt_screen()] one per trial, so it composes with
#' [rule_then()] and [rule_all()] like any rule. [report_screening()] names
#' the model's family, class and formula, the number of trials it was fitted
#' to and the criterion.
#'
#' @details
#' The criterion comes from a model you have fitted, and rtprep does not refit
#' it. A refit on the trials that remain computes its standard errors and p
#' values as if those trials had not been chosen by looking at the model, and
#' rtprep does not correct for that. Choose the criterion before you look at
#' the estimates your analysis is about. [screen_compare()] shows how far
#' other rules would have changed which trials were excluded; if you report
#' the analysis under several rules, report every one and say which was chosen
#' in advance. Trying several exclusion procedures and reporting one of them
#' inflates the Type 1 error rate (Miller, 2023).
#'
#' A flagged trial has `.reason` `"outliers"`, and a trial excluded for having
#' no residual has `"not_fitted"`. [screen_fits()] reports, per cell,
#' `n_residual` (trials with a residual) and `n_no_residual` (trials without
#' one). There are no bounds on the response time: the criterion is on the
#' residual, and the response time it corresponds to differs from trial to
#' trial with the model's prediction.
#'
#' @section The procedure:
#' Baayen and Milin (2010, pp. 17-18) describe the procedure. After a mild
#' first screen they fit the model, inspect its residuals in a
#' quantile-quantile plot and, finding the model stressed, remove the trials
#' beyond 2.5 standard deviations of the standardised residuals and refit.
#' They add that without evidence of stress in the fit the removal "is not
#' necessary and should not be carried out". Their model was fitted to
#' inverse-transformed response times, and they name Cook's distance among
#' the diagnostics that may remove fewer trials.
#'
#' The rule is the removal step only. Looking at the residuals first, with
#' `qqnorm(residuals(fit))` for example, and refitting afterwards are yours.
#'
#' @section What standardised means here:
#' The residuals are centred on their mean and divided by their standard
#' deviation, `(r - mean(r)) / sd(r)`, with one mean and one standard
#' deviation over all of them. That is what `scale(resid(fit))` computes, the
#' code of Baayen and Milin (2010).
#'
#' Leverage is not applied, so the values are not those of
#' [stats::rstandard()], and with few trials per parameter the two can decide
#' differently. To screen on leverage-adjusted residuals, pass them as values
#' that are already standardised:
#'
#' ```
#' rule_residual(
#'   rstandard(fit), 2.5,
#'   source = "leverage-adjusted standardised residuals",
#'   standardised = TRUE
#' )
#' ```
#'
#' For a model fitted with lme4, `residuals(fit, scaled = TRUE)` divides by
#' the model's residual standard deviation and does not centre; the two scales
#' are close and can differ for a trial near the criterion.
#'
#' @section Gaussian models only:
#' A model is accepted when `family(x)` says it is Gaussian, whatever its
#' class and link: `lm()`, a Gaussian `glm()`, `lme4::lmer()`. For these the
#' residual that `residuals(x)` returns by default is the observed value minus
#' the fitted one, with one exception: for a `glm()` fitted with `weights` it
#' is that difference multiplied by the square root of the trial's weight.
#' The rule screens what `residuals(x)` returns. When that is a matrix with a
#' column `Estimate`, as it is for a brms model, that column is used.
#'
#' A model of another family is refused, and so is one whose class has no
#' `family()` method (`nlme::lme()` models have none): what a standardised
#' residual is there is a decision the rule does not take for you. Compute the
#' values you want screened and pass them as a vector with a `source`.
#'
#' Values passed with `standardised = TRUE` are compared with `n_sd` as they
#' are. Values that are not in standard deviation units would then flag no
#' trial, or nearly every trial, with nothing to show for it, so the
#' declaration is checked: the standard deviation or the median absolute
#' deviation ([stats::mad()]) of the values has to lie between 2/3 and 3/2.
#' The check guards against a wrong scale and does not prove a right one.
#' Values that are not standardised pass it when their standard deviation
#' happens to lie near 1, as response times in seconds with many slow trials
#' can, and externally studentised residuals ([stats::rstudent()]) from a
#' model fitted to about ten trials can be refused.
#'
#' @section One standard deviation for all trials:
#' The criterion is fixed when the rule is built, from one mean and one
#' standard deviation over all residuals. `.by` in [rt_screen()] therefore
#' changes the per-cell counts and not the decisions, and the report does not
#' say that the criterion was computed within groups.
#'
#' For a criterion within participants, standardise within participant and
#' pass the vector:
#'
#' ```
#' z <- ave(residuals(fit), d$id, FUN = function(r) (r - mean(r)) / sd(r))
#' rule_residual(
#'   z, 2.5,
#'   source = "residuals standardised within participant",
#'   standardised = TRUE
#' )
#' ```
#'
#' Do not fit the model or build the rule inside `dplyr::group_by()` or a
#' grouped `mutate()`. A rule built from all trials stops there on the length
#' check, and one model per group gives one rule per group, all with the same
#' label and with no screen that [report_screening()] could describe.
#'
#' @section Trials without a residual:
#' A trial has no residual when it lies outside `keep`, or when the model
#' returned `NA` for it, as it does for a missing predictor under
#' `na.action = na.exclude`. The two are treated alike. By default the trial
#' is excluded with the reason `"not_fitted"`, so that `.keep` marks the
#' trials a refit of the same model uses, and `print()` of the screen shows
#' how many there were. `unfitted = "keep"` keeps such trials, unscreened, for
#' a model that was fitted to a subset on purpose: correct responses only,
#' say, with the error trials needed afterwards.
#'
#' Residuals are matched to trials by position. Without `keep` there has to be
#' one value per trial of the `rt` passed to [rt_screen()], in the same
#' order. With `keep`, the values are placed in order on the trials where
#' `keep` is `TRUE`, and `sum(keep)` has to equal the number of values;
#' the errors name the two numbers that met. Under the default `na.omit` a
#' model drops the rows with a missing outcome or predictor and returns fewer
#' residuals than the rows it was given: build `keep` from the rows it used,
#' or fit with `na.action = na.exclude`. The names of the residuals are not
#' used, because they are row names, which a tibble or a reordered data frame
#' does not preserve.
#'
#' Inside [rule_then()] the trials `keep` marks are also compared with the
#' trials the stage sees. When the model was fitted to trials that an earlier
#' stage removed, the screen stops: the criterion was fixed before the screen
#' ran, so the staged form would only add the claim that the model came after
#' those stages. Fit the model to the trials the earlier stages left, or
#' combine the rules with [rule_all()]. Without `keep`, the trials the model
#' was fitted to are those with a residual, so a model fitted with
#' `na.action = na.exclude` to the trials the earlier stages left is accepted.
#' A trial the stage sees and the model did not follows `unfitted`.
#'
#' @section What the rule cannot know:
#' * Whether each residual belongs to its trial. Between `keep` and the model
#'   only a count is compared, and inside [rule_then()] the set of trials
#'   `keep` marks. Neither checks how the model was estimated.
#' * Whether you refitted the model after the screen. The report does not say
#'   that you did.
#' * Whether the residuals were inspected before screening, which is the
#'   condition Baayen and Milin (2010) set for screening at all.
#' * Whether the rule was built from a model fitted to one group of several.
#'
#' @param x A fitted Gaussian model with `residuals()` and `family()` methods,
#'   or a numeric vector of values to screen. The model itself is not stored.
#' @param n_sd A single positive number. A trial is flagged when its absolute
#'   standardised value exceeds `n_sd`; a value equal to it is kept.
#' @param keep Which trials of the data passed to [rt_screen()] the model was
#'   fitted to: a logical vector without `NA`, in data order. `NULL` (the
#'   default) means there is one value per trial.
#' @param unfitted What happens to a trial without a residual: `"drop"` (the
#'   default) excludes it with the reason `"not_fitted"`, `"keep"` keeps it
#'   without screening it. See "Trials without a residual".
#' @param source For a vector, a few words naming the values as they read
#'   after "on" in the report, such as
#'   `"leverage-adjusted standardised residuals"`. Required for a vector and
#'   an error with a model, which is named by its family and class.
#' @param standardised For a vector only. `FALSE` (the default) centres the
#'   values and divides them by their standard deviation. `TRUE` says they are
#'   already in standard deviation units: they are compared with `n_sd` as
#'   given, and the declaration is checked; see "Gaussian models only".
#'
#' @return An object of class `c("rtprep_rule_residual", "rtprep_rule")`. Its
#'   elements are the standardised values `z` and the logical `in_keep`, one
#'   per trial; `n_sd`, `unfitted`, `standardised` and `source` as given;
#'   `model_class`, `model_family` and `model_formula` (text, `NULL` where
#'   there is none) describing the model; `n_model`, the number of trials with
#'   a residual; and the `label`, `residual(2.5)` or, for values screened as
#'   given, `residual(2.5, as given)`.
#'
#' @references
#' Baayen, R. H., & Milin, P. (2010). Analyzing reaction times. *International
#' Journal of Psychological Research*, *3*(2), 12–28.
#' \doi{10.21500/20112084.807}
#'
#' Miller, J. (2023). Outlier exclusion procedures for reaction time analysis:
#' The cures are generally worse than the disease. *Journal of Experimental
#' Psychology: General*, *152*(11), 3189–3217. \doi{10.1037/xge0001450}
#'
#' @examples
#' d <- rt_example
#' d$log_rt <- log(d$rt)
#'
#' # a mild first screen, and a model on what it left
#' stage1 <- rule_cutoff(0.3, 3)
#' keep1 <- rt_keep(d$rt, stage1, quiet = TRUE)
#' fit1 <- lm(log_rt ~ condition + id, data = d[keep1, ])
#'
#' # screen on the residuals only where they show strain
#' qqnorm(residuals(fit1))
#'
#' staged <- rule_then(stage1, rule_residual(fit1, 2.5, keep = keep1))
#' scr <- rt_screen(d$rt, staged)
#' screen_fits(d$rt, staged)
#'
#' # the refit is yours; the report does not claim it
#' fit2 <- update(fit1, data = d[scr$.keep, ])
#' report_screening(scr)
#'
#' @seealso [rules] for the criteria computed from the response times
#'   themselves; [rule_then()] and [rule_all()] to combine this rule with
#'   them; [screen_compare()] for what other rules would have excluded;
#'   [report_screening()] for the paragraph; [plan_residual()] to describe the
#'   stage in a plan before the model exists.
#' @export
rule_residual <- function(x, n_sd = 2.5, keep = NULL,
                          unfitted = c("drop", "keep"), source = NULL,
                          standardised = FALSE) {
  .stopif(
    !is.numeric(n_sd) || length(n_sd) != 1L || !is.finite(n_sd) || n_sd <= 0,
    "'n_sd' must be a single positive number."
  )
  unfitted <- match.arg(unfitted)
  .check_flag(standardised, "standardised")
  .stopif(
    is.numeric(x) && !is.null(dim(x)),
    paste0(
      "'x' has dimensions (", paste(dim(x), collapse = " x "), "). Pass a ",
      "plain numeric vector, for example as.numeric(x) for a matrix of one ",
      "column."
    )
  )

  is_model <- !is.numeric(x)
  if (is_model) {
    .stopif(
      !is.null(source) || standardised,
      paste0(
        "'source' and 'standardised' describe a vector of values. A model is ",
        "named by its family and class, and its residuals are standardised ",
        "by rule_residual()."
      )
    )
    from <- .model_residuals(x)
  } else {
    .stopif(
      !is.character(source) || length(source) != 1L || is.na(source) ||
        !nzchar(source),
      paste0(
        "'source' is required for a vector: a few words naming the values, ",
        "as they read after \"on\", for example \"leverage-adjusted ",
        "standardised residuals\"."
      )
    )
    from <- list(values = x, class = "numeric")
  }
  noun <- if (is_model) "residuals" else "values"
  z <- .standardise_residuals(as.numeric(from$values), standardised, noun)
  placed <- .place_residuals(z, keep, is_model, noun)
  n_model <- sum(!is.na(placed$z))
  words <- .residual_wording(
    n_sd, n_model, unfitted, standardised, source,
    model = if (is_model) from
  )

  out <- new_rule(
    "residual",
    label = paste0(
      "residual(", .fmt(n_sd), if (standardised) ", as given", ")"
    ),
    z = placed$z, in_keep = placed$in_keep, n_sd = n_sd, unfitted = unfitted,
    standardised = standardised, source = source,
    model_class = from$class, model_family = from$family,
    model_formula = from$formula, n_model = n_model,
    per_trial = c("z", "in_keep"),
    description = words$description, phrase = words$phrase,
    estimates = FALSE
  )
  # read by the wording of a staged screen, which must not say that a stage
  # holding this rule was estimated on what the earlier stages left
  attr(out, "fitted_outside") <- TRUE
  out
}

# The residuals of a fitted model and what the wording says of the model. A
# model is read through family(), residuals() and formula() only.
.model_residuals <- function(x) {
  cls <- class(x)[1L]
  as_vector <- " as a vector, with 'source'."
  fam <- tryCatch(stats::family(x)$family, error = function(e) NULL)
  .stopif(
    !is.character(fam) || length(fam) != 1L || is.na(fam),
    paste0(
      "rule_residual() cannot tell the family of a model of class ", cls,
      ". Pass residuals(x)", as_vector
    )
  )
  # for a Gaussian family the default residual is the observed value minus
  # the fitted one (times the square root of the prior weight in a weighted
  # glm); for any other family it is on a scale of that family's own
  .stopif(
    fam != "gaussian",
    paste0(
      "rule_residual() standardises the residuals of Gaussian models only, ",
      "and this model's family is ", fam,
      ". Pass the values you want screened", as_vector
    )
  )
  values <- tryCatch(stats::residuals(x), error = function(e) NULL)
  .stopif(
    !is.numeric(values),
    paste0(
      "residuals() gave no numeric residuals for a model of class ", cls,
      ". Pass the values you want screened", as_vector
    )
  )
  if (length(dim(values)) > 1L) {
    # posterior summaries per trial, as brms returns them; any other shape
    # would have to be guessed at
    .stopif(
      length(dim(values)) > 2L,
      paste0(
        "residuals() of a model of class ", cls, " returned an array of ",
        length(dim(values)), " dimensions. Pass the values you want ",
        "screened", as_vector
      )
    )
    .stopif(
      !"Estimate" %in% colnames(values),
      paste0(
        "residuals() of a model of class ", cls, " returned a matrix ",
        "without an 'Estimate' column. Pass the values you want screened",
        as_vector
      )
    )
    values <- values[, "Estimate"]
  }
  model_formula <- tryCatch(
    {
      form <- stats::formula(x)
      if (inherits(form, "formula")) {
        paste(trimws(deparse(form, width.cutoff = 500L)), collapse = " ")
      }
    },
    error = function(e) NULL
  )
  list(values = values, class = cls, family = fam, formula = model_formula)
}

# One mean and one standard deviation over all the values; or the values as
# they are, when they were declared standardised and their spread agrees.
.standardise_residuals <- function(values, standardised, noun) {
  have <- !is.na(values)
  n_infinite <- sum(is.infinite(values))
  .stopif(
    n_infinite > 0L,
    paste0(
      n_infinite, " of the ", noun, " ",
      if (n_infinite == 1L) "is" else "are",
      " infinite. A criterion in standard deviations needs finite ", noun,
      "; a trial without one has NA."
    )
  )
  .stopif(
    sum(have) < 3L,
    paste0(
      "rule_residual() needs at least 3 ", noun, " that are not missing; ",
      "got ", sum(have), "."
    )
  )
  spread <- stats::sd(values[have])
  if (standardised) {
    # declared, so checked: residuals on another scale would flag nothing or
    # nearly everything with no sign of it. A robust z of skewed values has a
    # standard deviation far from 1 and a median absolute deviation of 1,
    # which is why either may vouch for the scale.
    robust <- stats::mad(values[have])
    in_band <- function(s) is.finite(s) && s >= 2 / 3 && s <= 3 / 2
    .stopif(
      !in_band(spread) && !in_band(robust),
      paste0(
        "'standardised = TRUE' says the values are already in standard ",
        "deviation units, but their standard deviation is ",
        format(signif(spread, 2)), " and their median absolute deviation ",
        format(signif(robust, 2)),
        ". Leave 'standardised' at FALSE to have them standardised."
      )
    )
    z <- values
  } else {
    .stopif(
      !is.finite(spread) || spread == 0,
      paste0(
        "The ", noun, " cannot be standardised: their standard deviation is ",
        if (is.finite(spread)) "zero" else "not finite", "."
      )
    )
    z <- (values - mean(values[have])) / spread
  }
  z
}

# The values at the positions of the trials they belong to, NA elsewhere
.place_residuals <- function(z, keep, is_model, noun) {
  if (is.null(keep)) {
    # without 'keep' the trials the model used are those with a value, which
    # is what na.exclude leaves for the rows a model dropped
    return(list(z = z, in_keep = !is.na(z)))
  }
  .stopif(
    !is.logical(keep) || anyNA(keep),
    paste0(
      "'keep' must be a logical vector without NA, one value per trial of ",
      "the data passed to rt_screen(): TRUE for the trials the ", noun,
      " belong to."
    )
  )
  .stopif(
    sum(keep) != length(z),
    paste0(
      if (is_model) "The model has " else "'x' has ", length(z), " ", noun,
      " but 'keep' marks ", sum(keep), " of ", length(keep),
      " trials. They must be the same number."
    )
  )
  in_keep <- as.logical(keep)
  placed <- rep(NA_real_, length(in_keep))
  placed[in_keep] <- z
  list(z = placed, in_keep = in_keep)
}

# What print() and report_screening() say of the rule: of a model ('model'
# holds its class and formula), of values used as given, or of values the
# rule standardised. Without `n_model` (a plan, written before there is a
# model) the count of trials, and the class of a model that does not exist
# yet, are left out and the rest is the same.
.residual_wording <- function(n_sd, n_model, unfitted, standardised, source,
                              model = NULL) {
  ending <- if (unfitted == "drop") {
    "are excluded."
  } else {
    "are kept and not screened."
  }
  planned <- is.null(n_model)
  if (!is.null(model)) {
    named <- paste0(
      "a Gaussian model", if (!planned) paste0(" of class ", model$class)
    )
    description <- paste0(
      "Exclude trials whose residual from ", named, " is more than ",
      .fmt(n_sd), " standard deviations from the mean residual",
      if (!planned) paste0(" of the ", n_model, " trials it was fitted to"),
      ". Trials without a residual ", ending
    )
    phrase <- paste0(
      "a criterion of ", .fmt(n_sd), " standard deviations on the residuals ",
      "of ", named,
      if (!is.null(model$formula)) paste0(" (", model$formula, ")"),
      if (!planned) paste0(" fitted to ", n_model, " trials"),
      ", standardised with one mean and one ",
      "standard deviation over all its residuals, not within groups"
    )
  } else if (standardised) {
    description <- paste0(
      "Exclude trials whose value is more than ", .fmt(n_sd),
      " from zero, on ", source,
      if (planned) {
        ", used as given"
      } else {
        paste0(" supplied for ", n_model, " trials and used as given")
      },
      ". Trials without a value ", ending
    )
    phrase <- paste0(
      "a criterion of ", .fmt(n_sd), " on ", source,
      if (planned) {
        ", used as given"
      } else {
        paste0(", supplied for ", n_model, " trials and used as given")
      }
    )
  } else {
    description <- paste0(
      "Exclude trials whose value is more than ", .fmt(n_sd),
      " standard deviations from the mean of the ",
      if (!planned) paste0(n_model, " "),
      "values supplied (", source, "). Trials without a value ", ending
    )
    phrase <- paste0(
      "a criterion of ", .fmt(n_sd), " standard deviations on ", source,
      if (planned) "," else paste0(", supplied for ", n_model, " trials and"),
      " standardised with one mean and one standard deviation over all of ",
      "them, not within groups"
    )
  }
  list(description = description, phrase = phrase)
}

# rule$z has already been cut to the trials of this group, and of this stage
# inside rule_then(), by the engine.
#' @exportS3Method
apply_rule.rtprep_rule_residual <- function(rule, rt, response = NULL) {
  no_residual <- is.na(rule$z)
  beyond <- !no_residual & abs(rule$z) > rule$n_sd
  unfitted <- no_residual & rule$unfitted == "drop"
  list(
    prob = as.numeric(!(beyond | unfitted)),
    reason = ifelse(
      beyond, "outliers", ifelse(unfitted, "not_fitted", NA_character_)
    ),
    fit = data.frame(
      n_residual = sum(!no_residual), n_no_residual = sum(no_residual)
    )
  )
}

# The residual rules among the leaves of a rule, itself included. They carry
# `z` and `in_keep` per trial, which the engine and the report compare with
# the trials of the screen.
.residual_leaves <- function(rule) {
  Filter(function(r) inherits(r, "rtprep_rule_residual"), .leaf_rules(rule))
}

# Whether any leaf took its criterion from outside the screen.
.fitted_outside <- function(rule) {
  any(vapply(
    .leaf_rules(rule), function(r) isTRUE(attr(r, "fitted_outside")), NA
  ))
}
