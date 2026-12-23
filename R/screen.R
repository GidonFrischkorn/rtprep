#' Screen response times with any rule
#'
#' @description
#' Applies a screening rule and returns one row per input trial: the keep
#' decision, the probability behind it, the rule's label, and the reason for a
#' flag. The four columns are the same whichever rule went in, so changing the
#' rule changes one word and nothing around it.
#'
#' @param rt Numeric vector of response times **in seconds**. `NA` is allowed;
#'   non-positive and infinite values are an error, and a median above 10 warns
#'   that the times may be in milliseconds; see "Units".
#' @param rule A rule object; see [rules].
#' @param response Optional accuracy of each trial, of the same length as `rt`:
#'   `1`, `TRUE` or a label such as `"correct"` for a correct response, and `0`,
#'   `FALSE` or `"error"` for an error. A numeric value other than 0 or 1 is
#'   an error. The labels `"upper"` and `"lower"` are accepted as synonyms of
#'   `"correct"` and `"error"`: `response` is always read as accuracy, never
#'   as the boundary reached, so a column that codes the boundary is right only
#'   when the upper boundary is the correct response. A missing value marks a
#'   trial without a response. Required by [rule_ewma()] and by
#'   [rule_mixture()] with `use_accuracy = TRUE`. A rule that does not read it
#'   ignores it, but a value that cannot be read as accuracy is still reported,
#'   with a warning, and the screen is unchanged.
#' @param .by Optional grouping of the same length as `rt`: a vector, factor,
#'   list of vectors, or data frame. Rules are fitted separately within each
#'   group. `NULL` treats all trials as one group. Several columns go in as a
#'   list or a data frame, which is what `dplyr::pick(id, condition)` returns
#'   inside a dplyr verb; `c(id, condition)` joins them into one vector twice
#'   as long and is an error. The `.group` label of a group in the fits table
#'   joins its values with a dot. Two groups whose values join into the same
#'   label, `"a.b"` with `"c"` and `"a"` with `"b.c"`, are told apart: the
#'   first keeps the label and the later ones get a number, `"a.b.c #1"`. To
#'   join on a group, use the key columns, not the label.
#' @param policy Exclusion policy. `"threshold"` keeps a trial when its
#'   probability of validity exceeds `threshold`. `"probabilistic"` keeps it
#'   with that probability, drawing once per trial.
#' @param threshold Cut for `policy = "threshold"`, in `[0, 1]`. Ignored under
#'   the probabilistic policy.
#'
#' @return A `data.frame` with one row per element of `rt`, in input order:
#'
#'   \describe{
#'     \item{`.keep`}{logical; keep this trial under the stated policy.}
#'     \item{`.prob`}{numeric; the probability that the trial came from the
#'       decision process, that is **P(valid)**. Deterministic rules return 0 or
#'       1. Note that `bmm::flag_contaminant_rts()` returns the complement.}
#'     \item{`.rule`}{character; the rule's label.}
#'     \item{`.reason`}{character; why the **rule** flagged the trial:
#'       `"too_fast"`, `"too_slow"`, `"contaminant"`, or `"missing"`
#'       ([rule_residual()] gives `"outliers"` and `"not_fitted"`). `NA`
#'       whenever the rule did not flag it, which includes trials the keep
#'       policy dropped anyway (at `threshold = 1`, or on a probabilistic draw
#'       against a fractional `.prob`). A kept trial never carries a reason.}
#'   }
#'
#'   Per-group fit diagnostics are attached as `attr(x, "fits")`: one row per
#'   group with `.group`, `n_trials`, `n_dropped`, and `prop_dropped`, plus
#'   whatever the rule reports (bounds, iterations, EM convergence).
#'   [screen_fits()] returns that table on its own.
#'
#' @details
#' Separating the probability from the decision is deliberate. A mixture rule
#' produces a genuine posterior probability; a cutoff produces a degenerate one.
#' Keeping both in the same object means a probabilistic screen can feed
#' `rt_summary()` as a weight vector without being forced through a threshold
#' first, and that the same comparison machinery covers both families.
#'
#' Trials with a missing response time, or a missing value in any `.by`
#' component, are excluded from every rule's computation and returned with
#' `.keep = FALSE`, `.prob = NA`, and `.reason = "missing"`.
#'
#' A missing grouping key is treated differently on the two routes, because
#' dplyr forms a group of the missing key before rtprep is called. Through
#' `.by`, trials with a missing key come back as `.reason = "missing"`. Inside
#' `dplyr::mutate(.by = )` they are a group of their own and are screened. To
#' make the vector call do the second, wrap the key in `addNA(factor())`; to
#' do the first in a grouped verb, `filter(!is.na(id))` beforehand.
#'
#' Under `policy = "probabilistic"` the decision is stochastic by design; see
#' "Randomness" in [rtprep-package].
#'
#' # Inside a data-frame pipeline
#'
#' The function takes vectors and returns a data frame, so it drops into
#' `dplyr::mutate()` unchanged: `mutate(rt_screen(rt, rule_sd(2.5)), .by = id)`
#' splices the four columns in, and `filter(.keep)` then drops the flagged
#' trials. Two things to know. `attr(x, "fits")` does not survive `mutate()`;
#' use [screen_fits()] when the per-group table is what you want. And dplyr
#' reads `.keep =` as its own argument, so assign the column by splicing
#' rather than by name. When only the filter is needed, [rt_keep()] returns
#' the logical vector directly.
#'
#' # Units
#'
#' Every time in rtprep is in seconds: `rt`, the bounds of [rule_cutoff()], a
#' numeric `bound` of [rule_mixture()], an absolute `rt_threshold` of
#' [check_guessing()], `mean_rt` and (in squared seconds) `var_rt` of
#' [ez_ddm()], and the `ndt` it returns. There is no `unit` argument.
#'
#' Two mistakes are caught, each as a warning, never an error, because some
#' tasks do have response times above 10 s. The first is data that look like
#' milliseconds: the median of the observed response times is above 10 (in
#' [ez_ddm()], any `mean_rt` above 10). The second is a [rule_cutoff()], alone
#' or inside a combination, that removes every observed trial of the call while
#' its bound is at least 100 times the median (or the median at least 100 times
#' the bound): a cutoff of 200 on data in seconds. A call raises at most one
#' warning, of class `rtprep_unit_warning`. A cutoff in milliseconds on data
#' whose median is above `min / 100` seconds is not caught.
#'
#' Inside a grouped pipeline the function is called once per cell, so the
#' warning is shown once for calls less than
#' `getOption("rtprep.unit_warning_interval")` seconds apart (5 by default).
#' A call that is quiet for that reason is not evidence that the units are
#' right, and a warning you suppressed also restarts the period. [ez_ddm()]
#' keeps a period of its own, so a unit warning of one function does not
#' silence the other.
#' `options(rtprep.unit_warning_interval = 0)` shows every one and `Inf` shows
#' one per session. To silence it for one
#' call, `suppressWarnings(rt_screen(...), classes = "rtprep_unit_warning")`;
#' inside a dplyr verb the wrapper goes around the rtprep call, not the verb.
#'
#' @seealso [rules] for the rules themselves; [rt_keep()] for the keep vector
#'   alone; [screen_fits()] for the per-group table alone; [screen_compare()]
#'   to apply several rules at once; [rt_summary()] to aggregate what survives.
#'
#' @examples
#' rt <- c(0.12, 0.31, 0.35, 0.38, 0.42, 0.47, 0.55, 2.90)
#' rt_screen(rt, rule_cutoff(0.18, 2.5))
#'
#' # rules are group-aware without the package depending on dplyr
#' id <- rep(c("a", "b"), each = 4)
#' scr <- rt_screen(rt, rule_sd(2), .by = id)
#' attr(scr, "fits")
#'
#' # a missing key: left unscreened, or screened as a group of its own
#' id <- c(1, 1, NA, 1, 2, 2, NA, 2)
#' rt <- c(0.40, 0.45, 0.50, 0.42, 0.48, 0.46, 0.44, 0.52)
#' rt_screen(rt, rule_sd(2), .by = id)$.reason
#' rt_screen(rt, rule_sd(2), .by = addNA(factor(id)))$.reason
#'
#' # a rule that reads accuracy takes it by name
#' correct <- c(0, 1, 1, 1, 0, 1, 1, 1)
#' rt_screen(rt, rule_ewma(lambda = 0.1), response = correct)
#'
#' @export
rt_screen <- function(rt, rule, response = NULL, .by = NULL,
                      policy = c("threshold", "probabilistic"),
                      threshold = 0.5) {
  policy <- match.arg(policy)
  .stopif(
    missing(rule),
    "'rule' is required: pass a rule object, e.g. from rule_sd()."
  )
  .check_rt(rt, rule)
  .stopif(
    !inherits(rule, "rtprep_rule"),
    paste0(
      "'rule' must be a rule object, e.g. from rule_sd(). Got ",
      class(rule)[1], "."
    )
  )
  rule <- .refresh_rule(rule)
  .stop_if_planned(rule)
  .stopif(
    !is.numeric(threshold) || length(threshold) != 1L || is.na(threshold) ||
      threshold < 0 || threshold > 1,
    "'threshold' must be a single number between 0 and 1."
  )
  # dispatch is checked up front, not left to apply_rule.default(): an
  # unimplemented rule must fail loudly even when every group is empty. The
  # whole class vector is searched rather than its head, because a rule built
  # with new_rule(fun = ) inherits "rtprep_rule_fun" behind its own subclass and
  # is served by that class's method.
  grouped <- isTRUE(attr(rule, "grouped"))
  generic <- if (grouped) "apply_rule_grouped" else "apply_rule"
  has_method <- any(vapply(
    class(rule),
    function(cl) !is.null(utils::getS3method(generic, cl, optional = TRUE)),
    logical(1)
  ))
  .stopif(
    !has_method,
    paste0(
      generic, "() is not yet implemented for rule class '",
      class(rule)[1], "'."
    )
  )

  # a rule carrying per-trial values must carry exactly as many as there are
  # trials; recycling one silently is the failure mode this check exists for
  carried <- .per_trial_lengths(rule)
  wrong <- carried[carried != length(rt)]
  residual_rules <- .residual_leaves(rule)
  from_subset <- any(vapply(
    residual_rules, function(r) length(r$z) != length(rt), NA
  ))
  .stopif(
    length(wrong) > 0L,
    paste0(
      "Rule '", rule$label, "' carries '", names(wrong)[1], "' with ",
      wrong[1], " values, but 'rt' has ", length(rt),
      ". They must be the same length.",
      if (from_subset) " Pass 'keep' when the model was fitted to a subset."
    )
  )

  needs_response <- isTRUE(attr(rule, "needs_response"))
  if (!is.null(response)) {
    .stopif(
      length(response) != length(rt),
      "'response' must have the same length as 'rt'."
    )
  } else {
    .stopif(
      needs_response,
      paste0("Rule '", rule$label, "' requires 'response'.")
    )
  }

  n <- length(rt)
  key <- .group_key(.by, n)
  observed <- !is.na(rt) & !is.na(key$id)
  # no model can have been fitted to a trial that has no response time or
  # grouping key in these data, so a residual there says the values are not in
  # the order of 'rt'
  for (r in residual_rules) {
    n_unseen <- sum(!is.na(r$z) & !observed)
    .stopif(
      n_unseen > 0L,
      paste0(
        "Rule '", r$label, "' has ",
        if (is.null(r$source)) "residuals" else "values", " for ", n_unseen,
        " trial", if (n_unseen != 1L) "s", " whose response time or grouping ",
        "key is missing. They cannot belong to those trials; check that they ",
        "are in the order of 'rt'."
      )
    )
  }
  # a rule that reads accuracy cannot use a trial whose accuracy is missing; the
  # alternative is a single NA propagating through the EWMA recursion and
  # silently switching the rule off for the whole group
  if (needs_response) {
    # converted once here rather than inside the group loop, so validation
    # stays at the public boundary and the inner loop stays cheap
    response <- as.numeric(.as_upper(response))
    observed <- observed & !is.na(response)
  } else if (!is.null(response)) {
    # the screen does not depend on the vector, so a bad one is reported and
    # the call goes on; stopping would break pipelines that pass it to every
    # rule
    tryCatch(
      .as_upper(response),
      error = function(e) {
        warning(
          conditionMessage(e), " The rule '", rule$label,
          "' does not read 'response', so the screen is not affected.",
          call. = FALSE
        )
      }
    )
  }

  prob <- rep(NA_real_, n)
  reason <- rep(NA_character_, n)
  reason[!observed] <- "missing"

  groups <- key$labels
  fits <- vector("list", length(groups))

  # Split once rather than rescanning the whole trial vector per group, which
  # is quadratic in participants at fixed trials each. `within` numbers the
  # observed trials; `idx_by_group` gives the same trials their input positions.
  obs <- which(observed)
  within <- .split_by_id(seq_along(obs), key$id[obs], length(groups))
  idx_by_group <- lapply(within, function(w) obs[w])

  if (grouped) {
    # A rule that pools across groups sees them all at once. It gets only the
    # observed trials, renumbered, so it never has to reason about missingness.
    nonempty <- lengths(within) > 0L
    res <- apply_rule_grouped(
      .subset_rule(rule, obs), rt[obs], response[obs], within[nonempty]
    )
    .check_rule_result(res, length(obs), rule, grouped = TRUE)
    .check_rule_fit(res$fit, rule, grouped = TRUE, n_groups = sum(nonempty))
    prob[obs] <- res$prob
    reason[obs] <- res$reason
    fits[which(nonempty)] <- if (is.null(res$fit)) list(NULL) else res$fit
  } else {
    for (g in seq_along(groups)) {
      idx <- idx_by_group[[g]]
      if (length(idx) == 0L) next
      res <- tryCatch(
        apply_rule(.subset_rule(rule, idx), rt[idx], response[idx]),
        # raised inside rule_then(), which is handed one group's trials and
        # not the group's name
        rtprep_removed_trials = function(e) {
          stop(
            e$found, if (!is.null(.by)) paste0(" in group '", groups[g], "'"),
            e$advice,
            call. = FALSE
          )
        }
      )
      .check_rule_result(res, length(idx), rule)
      .check_rule_fit(res$fit, rule)
      prob[idx] <- res$prob
      reason[idx] <- res$reason
      # single-bracket assignment: a rule with no diagnostics returns NULL, and
      # fits[[g]] <- NULL would delete the slot rather than leave it empty
      fits[g] <- list(res$fit)
    }
  }

  .keep <- if (policy == "threshold") {
    prob > threshold
  } else {
    stats::runif(n) < prob
  }
  .keep[!observed] <- FALSE
  if (policy == "threshold" && inherits(rule, "rtprep_rule_then") &&
        threshold < rule$threshold) {
    n_withheld <- sum(.keep & prob <= rule$threshold, na.rm = TRUE)
    .warnif(n_withheld > 0L, paste0(
      "rule_then() returned a probability of validity at or below its ",
      "threshold of ", .fmt(rule$threshold), " for ", n_withheld,
      " trial(s), and the screen kept them because it keeps trials above ",
      .fmt(threshold), ". Pass threshold = ", .fmt(rule$threshold),
      " to rt_screen() to exclude them."
    ))
  }
  # .reason says why the rule flagged a trial, so a kept trial cannot carry one.
  # A trial the rule did not flag but the policy dropped anyway -- at
  # threshold = 1, or on a probabilistic draw against a fractional .prob --
  # keeps .reason = NA.
  reason[.keep] <- NA_character_

  out <- data.frame(
    .keep = .keep,
    .prob = prob,
    .rule = rule$label,
    .reason = reason,
    stringsAsFactors = FALSE
  )
  fits_table <- .assemble_fits(groups, idx_by_group, .keep, fits)
  .warn_fits(fits_table)
  attr(out, "fits") <- fits_table
  attr(out, "policy") <- policy
  attr(out, "threshold") <- threshold
  # Neither the rule nor the grouping is recoverable from the four columns:
  # .rule carries a label, not the object, and the fits table carries cell
  # labels with the values pasted together, not the variable names. Both are
  # what report_screening() needs to describe the screen rather than count it.
  attr(out, "rule") <- rule
  attr(out, "group_names") <- key$names
  # which cell each trial is in, so that report_screening() can count per cell
  # without the grouping columns; row subsetting drops both, as it does `fits`
  attr(out, "group_id") <- key$id
  if (!is.null(.by)) {
    first <- match(seq_along(key$labels), key$id)
    keys <- lapply(.by_components(.by), function(component) component[first])
    names(keys) <- .key_names(.by, key)
    attr(out, "group_keys") <- structure(
      keys,
      class = "data.frame", row.names = seq_along(first)
    )
  }
  # a subclass of data.frame: every data-frame idiom still works, and the class
  # buys a print() that reports the screen instead of listing every trial
  class(out) <- c("rtprep_screen", "data.frame")
  out
}

#' Keep vector from a screening rule
#'
#' @description
#' The `.keep` column of [rt_screen()] on its own, for the case where a filter
#' is all that is wanted. It reports how many trials it dropped, once per call,
#' so that the exclusion count is logged next to the exclusion rather than
#' reconstructed afterwards.
#'
#' @inheritParams rt_screen
#' @param quiet If `FALSE` (the default), one message states the rule, the
#'   number of trials dropped, and the proportion. `TRUE` suppresses it.
#'
#' @return A logical vector the length of `rt`: `TRUE` for a trial to keep.
#'   Trials with a missing response time or grouping key are `FALSE`, as in
#'   [rt_screen()].
#'
#' @details
#' Inside a grouped `filter()` the message fires once per group, because the
#' function is called once per group. Pass `.by` to `rt_keep()` instead of to
#' `filter()`: the keep vector is identical either way, and the count then
#' covers the whole data set in one line. Or set `quiet = TRUE`.
#'
#' @section Units:
#' Every time is in seconds. See "Units" in [rt_screen()] for what is checked
#' and how often it warns.
#'
#' @seealso [rt_screen()] for the probability and the reason alongside the
#'   decision; [screen_fits()] for the per-group diagnostics.
#'
#' @examples
#' rt <- c(0.12, 0.31, 0.35, 0.38, 0.42, 0.47, 0.55, 2.90)
#' keep <- rt_keep(rt, rule_cutoff(0.18, 2.5))
#' rt[keep]
#'
#' # with dplyr: dat |> filter(rt_keep(rt, rule_sd(2.5), .by = id))
#'
#' @export
rt_keep <- function(rt, rule, response = NULL, .by = NULL,
                    policy = c("threshold", "probabilistic"),
                    threshold = 0.5, quiet = FALSE) {
  .check_flag(quiet, "quiet")
  scr <- rt_screen(
    rt, rule, response,
    .by = .by, policy = policy, threshold = threshold
  )
  keep <- scr$.keep
  if (!quiet) {
    n_dropped <- sum(!keep)
    n_missing <- sum(!is.na(scr$.reason) & scr$.reason == "missing")
    message(sprintf(
      "%s: dropped %d of %d trials (%.1f%%)%s",
      rule$label, n_dropped, length(rt), 100 * n_dropped / length(rt),
      if (n_missing > 0L) sprintf(", %d of them missing", n_missing) else ""
    ))
  }
  keep
}

#' Per-group fit diagnostics from a screening rule
#'
#' @description
#' The `fits` table of [rt_screen()] on its own: one row per group with the
#' bookkeeping columns and whatever the rule reports. It exists because an
#' attribute does not survive `dplyr::mutate()`, so the table is otherwise out
#' of reach inside a pipeline.
#'
#' @inheritParams rt_screen
#' @param rt Numeric vector of response times **in seconds**, as in
#'   [rt_screen()]: `NA` is allowed, non-positive and infinite values are an
#'   error, and a median above 10 warns that the times may be in milliseconds.
#'   Alone, the result of [rt_trim()] is accepted here instead, and its
#'   per-cell table comes back as the screen made it.
#'
#' @return A `data.frame` with one row per group, in group order: `.group`,
#'   `n_trials`, `n_dropped`, `prop_dropped`, then the rule's own columns
#'   (bounds, criterion, iterations, EM convergence, and so on; see [rules]).
#'   `n_dropped` and `prop_dropped` count under the stated `policy` and
#'   `threshold`, exactly as `attr(rt_screen(...), "fits")` would.
#'
#' @section Units:
#' Every time is in seconds. See "Units" in [rt_screen()] for what is checked
#' and how often it warns.
#'
#' @seealso [rt_screen()], whose per-trial result carries this table as an
#'   attribute; [screen_compare()] for the same table stacked over several
#'   rules.
#'
#' @examples
#' rt <- c(0.12, 0.31, 0.35, 0.38, 0.42, 0.47, 0.55, 2.90)
#' id <- rep(c("a", "b"), each = 4)
#' screen_fits(rt, rule_sd(2), .by = id)
#'
#' # with dplyr: dat |> reframe(screen_fits(rt, rule_sd(2.5)), .by = id)
#'
#' @export
screen_fits <- function(rt, rule, response = NULL, .by = NULL,
                        policy = c("threshold", "probabilistic"),
                        threshold = 0.5) {
  if (inherits(rt, "rtprep_trim")) {
    .stopif(
      nargs() > 1L,
      paste0(
        "screen_fits() takes the result of rt_trim() alone: its fits are ",
        "stored with it. Drop the other arguments."
      )
    )
    fits <- attr(attr(rt, "screen"), "fits")
    .stopif(
      is.null(fits),
      paste0(
        "This result no longer carries its screen. Call screen_fits() on the ",
        "result of rt_trim() before changing it."
      )
    )
    return(fits)
  }
  scr <- rt_screen(
    rt, rule, response,
    .by = .by, policy = policy, threshold = threshold
  )
  attr(scr, "fits")
}

# A composite prefixes each component's diagnostics with its position, so these
# match by suffix: `converged` and `r1_converged` are the same column reported
# by a rule that is on its own and by one inside a combination. Matching the
# bare name only would let a mixture inside a composite fail to converge with
# nothing said.
.fit_cols <- function(fits, name) {
  if (is.null(fits)) {
    return(list())
  }
  hit <- grepl(paste0("(^|_)", name, "$"), names(fits))
  unname(as.list(fits[hit]))
}

# The two bound problems of the mixture, said once per call by rt_screen() and
# by rt_summary() alike.
.warn_bounds <- function(n_inverted, n_narrow) {
  .warnif(n_inverted > 0L, paste0(
    "Contaminant bounds resolved to lower >= upper for ", n_inverted,
    " group(s); the buffered data range was used instead."
  ))
  .warnif(n_narrow > 0L, paste0(
    "Contaminant bounds exclude observed trials in ", n_narrow,
    " group(s); those trials cannot be classified as contaminants."
  ))
}

# Failed fits are reported once for the whole call rather than once per group,
# where a warning inside the group loop would emit one per subject. The
# per-group detail stays in attr(x, "fits"). Bounds are resolved once per group,
# so a rule that reports them flags the two conditions worth mentioning and the
# engine says them once. An accuracy-informed fit whose valid component came out
# less accurate than a guess has swapped its labels: reported rather than
# constrained, because it usually means the two components are not separable at
# this contamination rate, which is a finding rather than a nuisance.
.warn_fits <- function(fits) {
  total <- function(cols) sum(vapply(cols, sum, numeric(1), na.rm = TRUE))

  n_narrow <- 0
  if (length(.fit_cols(fits, "bound_inverted")) > 0L) {
    fast <- .fit_cols(fits, "bound_excludes_fast")
    slow <- .fit_cols(fits, "bound_excludes_slow")
    n_narrow <- sum(vapply(seq_along(fast), function(i) {
      sum(fast[[i]] | slow[[i]], na.rm = TRUE)
    }, numeric(1)))
  }
  .warn_bounds(total(.fit_cols(fits, "bound_inverted")), n_narrow)

  n_swapped <- total(.fit_cols(fits, "accuracy_inverted"))
  .warnif(n_swapped > 0L, paste0(
    "In ", n_swapped, " group(s) the fitted decision process came out less ",
    "accurate than chance, which means the mixture labelled its components ",
    "the wrong way round. Treat those fits as uninformative."
  ))

  # groups that were never fitted have NA here and belong in neither count
  # a group counts once, however many components of a composite fitted it
  converged <- .fit_cols(fits, "converged")
  by_group <- function(test) {
    if (length(converged) == 0L) {
      return(0L)
    }
    sum(Reduce(`|`, lapply(converged, test)))
  }
  fitted <- by_group(function(c) !is.na(c))
  n_failed <- by_group(function(c) c %in% FALSE)
  .warnif(n_failed > 0L, paste0(
    "The model fit did not converge for ", n_failed, " of ", fitted,
    " fitted group(s); those trials were all kept. ",
    "See attr(x, \"fits\") for which."
  ))
  invisible(NULL)
}

# One row per group, in group-key order, with the shared bookkeeping columns
# first and whatever the rule reported appended.
#
# `idx_by_group` is the index list rt_screen() already built, so the counts come
# from lengths() and one pass per group over that group's own rows -- never over
# the full trial vector.
.assemble_fits <- function(groups, idx_by_group, .keep, fits) {
  n_trials <- unname(lengths(idx_by_group))
  n_dropped <- unname(vapply(
    idx_by_group, function(idx) sum(!.keep[idx]), integer(1)
  ))
  prop_dropped <- n_dropped / n_trials
  # a group with nothing observed has no drop rate, not a rate of zero
  prop_dropped[n_trials == 0L] <- NA_real_

  base <- data.frame(
    .group = groups,
    n_trials = as.integer(n_trials),
    n_dropped = as.integer(n_dropped),
    prop_dropped = prop_dropped,
    stringsAsFactors = FALSE
  )
  # every group key was missing: still a data frame, just an empty one
  if (length(groups) == 0L) {
    return(base)
  }

  # Stack the rules' one-row fit data frames in group order, column by column.
  # Groups the rule never fitted, and columns it did not report for every
  # group, are filled with NA -- the same answer as rbind()ing padded rows,
  # without building and binding one data frame per group.
  present <- !vapply(fits, is.null, logical(1))
  if (!any(present)) {
    return(base)
  }
  all_names <- unique(unlist(lapply(fits[present], names)))
  cols <- lapply(all_names, function(nm) {
    unlist(
      lapply(fits, function(f) if (is.null(f[[nm]])) NA else f[[nm]]),
      use.names = FALSE
    )
  })
  names(cols) <- all_names
  cbind(base, do.call(
    data.frame,
    c(cols, list(check.names = FALSE, stringsAsFactors = FALSE))
  ))
}

# The apply_rule() generic and its contract live in R/extend.R, because both are
# public: an outside package adds a family with one new_rule() call and one
# method.

# The first classes of the rules 0.1.0 shipped. An object built then holds its
# parameters but not the fields the constructors now set, so it is built again
# from them where it enters the package, and everything it printed, screened or
# reported stays what it was. The list is closed: no object from 0.1.0 can have
# another class. A rule that carries its own function is left as it is.
.rules_0_1_0 <- c(
  "none", "cutoff", "sd", "iqr", "recursive", "ewma", "mixture", "oracle",
  "hierarchical", "adaptive_trim", "ez_support"
)

.refresh_rule <- function(rule) {
  if (!is.null(.components(rule))) {
    rule$rules <- lapply(rule$rules, .refresh_rule)
    return(rule)
  }
  kind <- sub("^rtprep_rule_", "", class(rule)[1L])
  from_0_1_0 <- is.null(attr(rule, "estimates")) && kind %in% .rules_0_1_0 &&
    !inherits(rule, "rtprep_rule_fun")
  if (!from_0_1_0) {
    return(rule)
  }
  ctor <- get(paste0("rule_", kind), mode = "function")
  do.call(ctor, unclass(rule)[intersect(names(formals(ctor)), names(rule))])
}

# Parameters named in the "per_trial" attribute hold one value per trial and
# must be cut down to the group before dispatch. Recycling them instead is a
# wrong answer under a warning.
.subset_rule <- function(rule, idx) {
  for (nm in attr(rule, "per_trial")) rule[[nm]] <- rule[[nm]][idx]
  # a composite holds its components in `rules`, and one of them may carry
  # per-trial values of its own
  if (!is.null(.components(rule))) {
    rule$rules <- lapply(rule$rules, .subset_rule, idx)
  }
  rule
}

# Every per-trial field the rule carries, its components included, so the
# length check at the public boundary reaches inside a composite.
.per_trial_lengths <- function(rule) {
  own <- lapply(attr(rule, "per_trial"), function(nm) {
    stats::setNames(length(rule[[nm]]), nm)
  })
  nested <- if (is.null(.components(rule))) {
    list()
  } else {
    unlist(lapply(rule$rules, .per_trial_lengths))
  }
  c(unlist(own), nested)
}
