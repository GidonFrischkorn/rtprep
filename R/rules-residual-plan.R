# A residual stage written down before the model exists, for a plan made with
# report_screening(). It carries the wording of rule_residual() less what only
# a fitted model knows, and it cannot screen.

#' Describe a residual stage before the model exists
#'
#' @description
#' Stands for [rule_residual()] in a plan: a [report_screening()] of a rule,
#' written before there are data. The plan can say that trials will be
#' screened on the residuals of a Gaussian model, with the criterion, the
#' formula you give and what happens to a trial without a residual. It cannot
#' say which class of model was fitted, to how many trials, or what the
#' residuals showed, because none of that exists yet.
#'
#' The object describes and cannot screen: [rt_screen()], [rt_keep()],
#' [screen_fits()], [screen_compare()], [participant_rt()] and the report of a
#' screen stop with an error. When the model is fitted, build the rule with
#' [rule_residual()].
#'
#' @details
#' Nothing here is checked against a model, because there is none. That the
#' later call uses the same `n_sd` and `unfitted`, and that the model is
#' Gaussian and has the formula given, is yours to keep. The model route of
#' [rule_residual()] takes Gaussian models only; for a model of another
#' family, plan the stage with `source` and later pass the values you want
#' screened as a vector.
#'
#' The plan says nothing about whether the criterion depends on what the
#' residuals show, and names no source for the procedure. What licenses the
#' rule, and the sentences to add by hand for it, are in [rule_residual()].
#'
#' @param formula The formula of the model that will be fitted, as a formula
#'   or a single string, written in parentheses after "a Gaussian model" in
#'   the plan. Left out, the plan says "a Gaussian model" and no more. Not
#'   given together with `source`.
#' @param n_sd A single positive number: the criterion, in standard
#'   deviations.
#' @param unfitted What will happen to a trial without a residual: `"drop"`
#'   (the default) says it will be excluded, `"keep"` that it will be kept
#'   without being screened by this criterion. Use the value the later
#'   [rule_residual()] call will have.
#' @param source For a vector of values rather than a model: a few words
#'   naming the values, as they read after "on", such as
#'   `"leverage-adjusted standardised residuals"`. Given, it selects the vector
#'   route and `formula` must be left out.
#' @param standardised For a vector only. `TRUE` says the values will be
#'   compared with `n_sd` as given; the default says they will be standardised
#'   with one mean and one standard deviation.
#'
#' @return An object of class `c("rtprep_rule_residual_plan", "rtprep_rule")`
#'   with the elements `n_sd`, `unfitted`, `standardised`, `formula` (the text
#'   of the formula, or `NULL`) and `source`, and the `label`
#'   `residual(2.5), planned`, or `residual(2.5, as given), planned` with
#'   `standardised = TRUE`. It has no values per trial and no references, and
#'   it composes with [rule_then()], [rule_all()] and [rule_any()].
#'
#' @seealso [rule_residual()] for the rule that screens, and
#'   [report_screening()] for the plan.
#'
#' @examples
#' plan <- rule_then(
#'   rule_cutoff(0.3, 3),
#'   plan_residual("log_rt ~ condition + (1 | id)")
#' )
#' report_screening(plan, groups = "participant")
#' @export
plan_residual <- function(formula = NULL, n_sd = 2.5,
                          unfitted = c("drop", "keep"), source = NULL,
                          standardised = FALSE) {
  .stopif(
    !is.numeric(n_sd) || length(n_sd) != 1L || !is.finite(n_sd) || n_sd <= 0,
    "'n_sd' must be a single positive number."
  )
  unfitted <- match.arg(unfitted)
  .check_flag(standardised, "standardised")
  .stopif(
    !is.null(formula) && !is.null(source),
    paste0(
      "'formula' names the model of the model route and 'source' the values ",
      "of the vector route. Give one of them."
    )
  )
  .stopif(
    standardised && is.null(source),
    paste0(
      "'standardised' describes a vector of values, so it needs 'source'. ",
      "A model's residuals are standardised by rule_residual()."
    )
  )
  text <- NULL
  if (!is.null(formula)) {
    if (inherits(formula, "formula")) {
      text <- paste(
        trimws(deparse(formula, width.cutoff = 500L)),
        collapse = " "
      )
    } else {
      .stopif(
        !is.character(formula) || length(formula) != 1L || is.na(formula) ||
          !nzchar(trimws(formula)),
        "'formula' must be a formula or a single non-empty string."
      )
      text <- trimws(formula)
    }
  }
  if (!is.null(source)) {
    .stopif(
      !is.character(source) || length(source) != 1L || is.na(source) ||
        !nzchar(source),
      paste0(
        "'source' must be a single non-empty string: a few words naming the ",
        "values, as they read after \"on\"."
      )
    )
  }
  words <- .residual_wording(
    n_sd, NULL, unfitted, standardised, source,
    model = if (is.null(source)) list(class = NULL, formula = text)
  )
  out <- new_rule(
    "residual_plan",
    label = paste0(
      "residual(", .fmt(n_sd), if (standardised) ", as given", "), planned"
    ),
    n_sd = n_sd, unfitted = unfitted, standardised = standardised,
    formula = text, source = source,
    description = words$description, phrase = words$phrase,
    estimates = FALSE
  )
  attr(out, "fitted_outside") <- TRUE
  out
}

#' @exportS3Method
apply_rule.rtprep_rule_residual_plan <- function(rule, rt, response = NULL) {
  .stop_planned()
}

.stop_planned <- function() {
  stop(
    "A planned residual stage describes a model that does not exist yet and ",
    "cannot screen. Fit the model and build the rule with rule_residual().",
    call. = FALSE
  )
}

.stop_if_planned <- function(rule) {
  planned <- vapply(
    .leaf_rules(rule), inherits, logical(1), "rtprep_rule_residual_plan"
  )
  if (any(planned)) .stop_planned()
  invisible(NULL)
}
