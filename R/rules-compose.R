# Composite rules. Two shapes, because the literature uses both and they are
# not the same operation: rules that each see the raw data (parallel), and rules
# staged so that each is estimated on what the last one left (sequential).

#' Combine screening rules
#'
#' A composite is a rule, so it goes wherever a rule goes: [rt_screen()],
#' [rt_keep()], [screen_fits()], [screen_compare()].
#'
#' `rule_all()` keeps a trial only when every component keeps it, so the trials
#' it removes are the *union* of what the components remove. `rule_any()` keeps
#' a trial that any component keeps, so it removes only the *intersection*.
#' `rule_then()` runs the components in order, each stage seeing the trials the
#' previous ones left.
#'
#' @section Which one you want:
#' Screening rules disagree because they look in different places. The location
#' and spread criteria and the recursive criteria read the slow tail; on
#' anticipations at the leading edge of a right-skewed distribution they remove
#' nothing, because those trials sit well inside a criterion built around the
#' mean. `rule_ewma()` reads accuracy and finds the leading edge, and is blind
#' to the slow tail. Combining one of each with `rule_all()` removes a trial
#' when either flags it: the one reads response time, the other accuracy among
#' the fastest trials.
#'
#' `rule_then()` is the other idiom, and it is what a two-stage description like
#' "trials below 200 ms were discarded, then trials more than 2.5 SD from each
#' participant's mean" actually means: the standard deviation is computed after
#' the floor, on the survivors. `trimr::sdTrim(minRT = , sd = )` does exactly
#' this, and `rule_then(rule_cutoff(0.2), rule_sd(2.5))` reproduces it. Writing
#' the two stages in parallel instead gives a different answer, because the
#' fast trials are still inflating the standard deviation when it is estimated.
#'
#' @section What `.prob` becomes:
#' `rtprep` keeps the probability that a trial is valid separate from the
#' decision to drop it, and a composite has to preserve that. `rule_all()`
#' takes the smallest of the component probabilities and `rule_any()` the
#' largest, so the composite's `.prob` is still a probability of validity and
#' still drives `policy = "probabilistic"` and `rt_summary(weights = )`. For
#' components that return 0 and 1 this reduces to the logical operation, and a
#' mixture combined with a deterministic rule keeps its posterior wherever the
#' deterministic rule does not veto.
#'
#' `rule_then()` reports the probability from the stage that flagged the trial,
#' or from the last stage to see it if none did. `.reason` comes from the first
#' component to flag, in the order given.
#'
#' @section A stage whose criterion was fixed beforehand:
#' [rule_residual()] takes its criterion from a model fitted before the screen,
#' so as a stage of `rule_then()` it is applied to the trials the earlier
#' stages left and not estimated on them, and neither `print()` nor
#' [report_screening()] says that it was. The stage checks that the model was
#' not fitted to a trial an earlier stage removed; see "Trials without a
#' residual" in [rule_residual()].
#'
#' @section What `screen_fits()` reports:
#' One row per group, as always, with each component's diagnostics prefixed by
#' its position: `r1_lower`, `r2_criterion`, and so on. `rule_then()` adds
#' `r1_n_flagged`, `r2_n_flagged`, ... so it is visible how much work each stage
#' did, which is the number a staged pipeline usually wants and rarely reports.
#'
#' @param ... Two or more rule objects. A rule that works across every group at
#'   once, such as [rule_hierarchical()], cannot be a component: building the
#'   combination stops with an error. Screen it separately and combine the
#'   `.keep` columns.
#' @param threshold Probability above which a trial survives a stage and is
#'   passed to the next. Only `rule_then()` takes this: which trials the later
#'   stages see is part of the rule, not part of the exclusion policy applied
#'   afterwards by [rt_screen()]. A trial a stage withholds from the later
#'   stages is kept unless the `threshold` of [rt_screen()] excludes it as well;
#'   give the two the same value to exclude it. [rt_screen()] warns when a
#'   `rule_then()` at the top level of a call returns a probability at or below
#'   the rule's threshold for trials that the lower `threshold` of
#'   [rt_screen()] keeps; one nested in another composite is not checked,
#'   because its probability is combined with the other components'. `.reason`
#'   is the rule's, set at the rule's own threshold, so a trial excluded that
#'   way can have none.
#'
#' @return An object of class `c("rtprep_rule_<name>", "rtprep_rule")` holding
#'   the components in `rules`.
#'
#' @examples
#' # a response time criterion and the accuracy chart: a trial goes when either
#' # flags it
#' rule_all(rule_mad(2.5), rule_ewma())
#'
#' # a floor, then a criterion estimated on what the floor left
#' staged <- rule_then(rule_cutoff(0.2), rule_sd(2.5))
#' staged
#'
#' screen_fits(rt_example$rt, staged, .by = rt_example$id)
#'
#' # trials a stage withholds from the later stages stay in the screen unless
#' # its own threshold excludes them too: the same value in both does
#' careful <- rule_then(
#'   rule_mixture("lognormal"), rule_sd(2.5),
#'   threshold = 0.95
#' )
#' scr <- rt_screen(
#'   rt_example$rt, careful,
#'   .by = rt_example$id, threshold = 0.95
#' )
#' table(scr$.keep)
#'
#' @seealso [rules] for the components.
#' @name rules_compose
NULL

.compose_rule <- function(subclass, rules, ...) {
  .stopif(
    length(rules) < 2L,
    paste0(
      "'", subclass, "' needs at least two rules; got ", length(rules), "."
    )
  )
  bad <- !vapply(rules, inherits, logical(1), "rtprep_rule")
  .stopif(
    any(bad),
    paste0(
      "Every argument to '", subclass, "' must be a rule object, e.g. from ",
      "rule_sd(). Got ", paste(unique(vapply(rules[bad], function(r) {
        class(r)[1]
      }, character(1))), collapse = ", "), "."
    )
  )
  rules <- lapply(rules, .refresh_rule)
  labels <- vapply(rules, function(r) r$label, character(1))
  # a rule that pools across groups is run once with every group, which a
  # combination, built to run each component group by group, cannot do
  across <- vapply(rules, function(r) isTRUE(attr(r, "grouped")), NA)
  .stopif(
    any(across),
    paste0(
      "rule_", subclass, "() cannot combine '", labels[across][1],
      "': it works across every group at once, which a combination of rules ",
      "does not. ",
      "Screen it with its own rt_screen() call and combine the .keep ",
      "columns of the two screens."
    )
  )
  new_rule(
    subclass,
    label = paste0(subclass, "(", paste(labels, collapse = ", "), ")"),
    rules = unname(rules),
    ...,
    needs_response = any(vapply(
      rules, function(r) isTRUE(attr(r, "needs_response")), NA
    ))
  )
}

# The components of a composite, NULL for any other rule. Decided by class,
# because a custom rule may legitimately store a parameter called `rules`.
.components <- function(rule) {
  composites <- c("rtprep_rule_all", "rtprep_rule_any", "rtprep_rule_then")
  if (inherits(rule, composites)) {
    rule$rules
  }
}

#' @rdname rules_compose
#' @export
rule_all <- function(...) {
  .compose_rule("all", list(...))
}

#' @rdname rules_compose
#' @export
rule_any <- function(...) {
  .compose_rule("any", list(...))
}

#' @rdname rules_compose
#' @export
rule_then <- function(..., threshold = 0.5) {
  .check_scalar(threshold, "threshold", lower = 0, upper = 1)
  .compose_rule("then", list(...), threshold = threshold)
}

.describe_composite <- function(x) {
  header <- switch(sub("^rtprep_rule_", "", class(x)[1L]),
    all = "Exclude a trial that any of these rules excludes:",
    any = "Exclude a trial that all of these rules exclude:",
    then = paste0(
      "Apply in order, each stage seeing the trials the last one left ",
      "(stage threshold ", .fmt(x$threshold), "):"
    )
  )
  parts <- vapply(
    seq_along(x$rules),
    function(i) paste0("\n    ", i, ". ", x$rules[[i]]$label),
    character(1)
  )
  paste0(header, paste(parts, collapse = ""))
}
