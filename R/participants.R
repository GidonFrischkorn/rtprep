# Participant-level exclusion: criteria are parameter objects that compute
# nothing, screen_participants() is their engine.
#
# The engine works on vectors with one value per trial and returns one row per
# participant. A criterion that cannot be evaluated for a participant (no
# response, no usable response time) leaves the participant in, the rule the
# trial engine follows, and the call says so once.

# --- criteria ----------------------------------------------------------------

.new_participant_criterion <- function(type, key, label, description, ...) {
  structure(
    c(
      list(type = type, key = key, label = label, description = description),
      list(...)
    ),
    class = c(
      paste0("rtprep_participant_criterion_", key),
      "rtprep_participant_criterion"
    )
  )
}

.check_open_unit <- function(x, name) {
  .check_scalar(
    x, name,
    lower = 0, upper = 1, incl_lower = FALSE, incl_upper = FALSE
  )
}

.check_trials_arg <- function(trials) {
  valid <- is.character(trials) && length(trials) == 1L && !is.na(trials) &&
    trials %in% c("all", "kept")
  ok <- is.null(trials) || valid
  .stopif(!ok, "'trials' must be \"all\" or \"kept\".")
}

.trials_label <- function(trials) {
  if (is.null(trials)) "" else paste0(", trials = ", trials)
}

.trials_words <- function(trials) {
  switch(trials %||% "all",
    kept = "the trials the trial-level screen kept",
    "every trial passed"
  )
}

#' Criteria for excluding participants
#'
#' @description
#' The six criteria [screen_participants()] and [keep_participants()] apply.
#' Each constructor only records its settings: it validates them, describes
#' itself and computes nothing, as the `rule_*()` constructors do for trials.
#' None has a default threshold, because a default would become a convention,
#' and a call to [screen_participants()] with no criterion is an error.
#'
#' @details
#' **Accuracy.** Three criteria read the proportion of correct responses, and
#' they answer different questions. For 58 correct out of 100 against a chance
#' rate of 0.5, the one-sided exact binomial test gives p = .067 and the Bayes
#' factor for chance 2.25; for 30 correct out of 100 the test gives p close to
#' 1 and the Bayes factor 0.002, which is evidence for a rate other than 0.5
#' and not a reason to keep the participant. Put them side by side in one call
#' to see where they disagree.
#'
#' * `participant_accuracy()` excludes a participant whose accuracy is below
#'   `min`. A participant at exactly `min` is kept.
#' * `participant_chance()` excludes a participant whose accuracy is not
#'   significantly above `chance` in a one-sided exact binomial test: the
#'   participant fails when `p >= alpha`. A participant reliably below chance
#'   has not shown above-chance performance and fails too. With few trials the
#'   test has no power and excludes for that reason alone: 6 correct out of 8
#'   gives p = .145.
#' * `participant_guessing()` excludes a participant for whom the Bayes factor
#'   for the chance rate, with a Beta prior on the proportion correct, is above
#'   `bf`. It is the quantity [check_guessing()] returns for the same counts
#'   and prior, and it is two-sided: a participant far below chance is not
#'   flagged; use `participant_chance()` or `participant_accuracy()` for that
#'   case. With little data the Bayes factor stays near 1 and the participant
#'   is kept, the mirror image of `participant_chance()`.
#'
#' Accuracy is counted over the trials with a response, whether or not they
#' have a response time: `n_correct` out of `n_responses`. `response` is read as
#' accuracy, as in [rt_screen()]: 1 for a correct response, 0 for an error.
#'
#' Ratcliff and Tuerlinckx (2002, p. 442) describe excluding a participant who
#' has a sizeable share of fast responses (they give over 5% or 10%) at chance
#' accuracy. `participant_chance()` and `participant_guessing()` ask a related
#' question of the accuracy over the trials they read, not of the fast trials
#' only. No evaluation of these criteria on response time data was found.
#'
#' **Trials lost.** `participant_lost()` excludes a participant for whom more
#' than `max` of their trials were not kept by the trial-level screen; exactly
#' `max` is kept. The share is a ratio of counts, so the bound is exact. Every
#' trial with `keep = FALSE` counts, including those the screen returned as
#' `"missing"`. Pass every trial to get the share of trials lost for any reason;
#' passing only the trials the rule saw gives the rule's share alone. It needs
#' `keep`.
#'
#' **Trials left.** `participant_trials()` excludes a participant with fewer
#' than `min` trials left: the trials kept when `keep` is passed, all of them
#' otherwise. With `per = "cell"` the smallest cell decides, and `condition`
#' is needed. Cells are the combinations of `condition` that occur anywhere in
#' the call. A cell a participant has no trial in counts as zero for them, and
#' a trial with a missing value in `condition` belongs to no cell.
#'
#' **Response times in the sample.** `participant_rt()` computes the mean or
#' median response time of each participant, in seconds, and screens that
#' vector with a trial rule such as [rule_mad()]: a participant fails when the
#' rule does not keep their value. The rule's own fit (for [rule_mad()] the
#' centre, scale and bounds) is stored in `attr(x, "fits")` of the result, so
#' the bounds actually applied are in the object and in the report. A rule that
#' needs `response`, carries per-trial values or pools across groups is
#' refused, because a vector of participant statistics has none of those. A
#' composite rule is accepted and is named by its label in the report. The call
#' needs at least two participants, and an error says so inside `group_by()`.
#'
#' **Which trials a criterion reads.** The function never chooses between
#' screening participants before or after screening trials. Without `keep`
#' every trial passed is read. With `keep` (the trial screen's decision), each
#' criterion that reads a trial set says which: `trials = "all"` reads
#' every trial, including those the trial screen dropped, and `trials = "kept"`
#' reads only the kept ones. The statistic's column name carries the choice
#' (`accuracy` against `accuracy_kept`).
#'
#' * Participants first, on all trials: pass no `keep`, and screen trials
#'   afterwards among the kept participants.
#' * Trials first, participant statistics on what survived: pass all trials
#'   with `keep = .keep` and `trials = "kept"`.
#' * Trials first, but accuracy on everything: the same call with
#'   `participant_accuracy(..., trials = "all")`.
#' * Already filtered data: pass no `keep`. The function sees only what is
#'   left, and a participant who lost every trial is no longer in the data.
#'
#' @param min For `participant_accuracy()`, the lowest accuracy that is kept,
#'   in `[0, 1]`. For `participant_trials()`, the smallest number of trials
#'   left that is kept, a whole number of at least 1.
#' @param chance The proportion correct of a guess, known from the design, in
#'   `(0, 1)`.
#' @param alpha The significance level, in `(0, 1)`. A participant whose
#'   one-sided p value is at least `alpha` fails.
#' @param bf The Bayes factor in favour of the chance rate above which a
#'   participant fails, greater than 0.
#' @param prior_alpha,prior_beta The Beta prior on the proportion correct, each
#'   greater than 0. The default `1, 1` is the uniform prior, as in
#'   [check_guessing()].
#' @param max The largest share of a participant's trials the trial screen may
#'   have removed, in `[0, 1]`.
#' @param per `"participant"` (the default) counts all of a participant's
#'   trials left, `"cell"` the trials left in their smallest cell.
#' @param rule A rule object, such as [rule_mad()], applied to one value per
#'   participant.
#' @param stat `"mean"` or `"median"`: the statistic of each participant's
#'   response times that `rule` screens. Required.
#' @param correct_only If `TRUE`, the statistic is computed over correct trials
#'   only, which needs `response`.
#' @param trials `NULL` (the default), `"all"` or `"kept"`: which trials the
#'   criterion reads, see the details. Without `keep` `NULL` reads every trial
#'   passed; with `keep` it has to be set.
#'
#' @return An object of class `rtprep_participant_criterion` that
#'   [screen_participants()] and [keep_participants()] read: a list holding the
#'   validated settings, a `key` (the name the criterion gets in the result
#'   unless the list is named), a `label` and a one-line `description`.
#'   `print()` shows the label and the description.
#'
#' @references
#' Ratcliff, R., & Tuerlinckx, F. (2002). Estimating parameters of the diffusion
#' model: Approaches to dealing with contaminant reaction times and parameter
#' variability. *Psychonomic Bulletin & Review*, *9*(3), 438–481.
#' \doi{10.3758/bf03196302}
#'
#' @seealso [screen_participants()] for the engine and the table it returns,
#'   [keep_participants()] for the filter, [check_guessing()] for the Bayes
#'   factor, [rules] for the trial rules `participant_rt()` accepts.
#'
#' @examples
#' participant_accuracy(0.6)
#' participant_chance(0.5, alpha = 0.05)
#' participant_guessing(0.5, bf = 3)
#' participant_lost(0.25)
#' participant_trials(20, per = "cell")
#' participant_rt(rule_mad(3), stat = "mean")
#'
#' # the criteria are applied by screen_participants()
#' screen_participants(
#'   rt_example$id,
#'   list(participant_accuracy(0.6), participant_trials(100)),
#'   response = rt_example$response
#' )
#'
#' @name participant_criteria
NULL

#' @rdname participant_criteria
#' @export
participant_accuracy <- function(min, trials = NULL) {
  .stopif(
    missing(min),
    "participant_accuracy() has no default threshold: set 'min'."
  )
  .check_scalar(min, "min", lower = 0, upper = 1)
  .check_trials_arg(trials)
  .new_participant_criterion(
    "accuracy", "accuracy",
    paste0("accuracy(min = ", .fmt(min), .trials_label(trials), ")"),
    paste0(
      "Excludes a participant whose accuracy is below ", .fmt(min),
      ", over ", .trials_words(trials), "."
    ),
    min = min, trials = trials
  )
}

#' @rdname participant_criteria
#' @export
participant_chance <- function(chance, alpha, trials = NULL) {
  .stopif(
    missing(chance),
    "participant_chance() has no default threshold: set 'chance'."
  )
  .stopif(
    missing(alpha),
    "participant_chance() has no default threshold: set 'alpha'."
  )
  .check_open_unit(chance, "chance")
  .check_open_unit(alpha, "alpha")
  .check_trials_arg(trials)
  .new_participant_criterion(
    "chance", "chance",
    paste0(
      "chance(", .fmt(chance), ", alpha = ", .fmt(alpha),
      .trials_label(trials), ")"
    ),
    paste0(
      "Excludes a participant whose accuracy is not above the chance rate of ",
      .fmt(chance), " in a one-sided exact binomial test at alpha = ",
      .fmt(alpha), ", over ", .trials_words(trials), "."
    ),
    chance = chance, alpha = alpha, trials = trials
  )
}

#' @rdname participant_criteria
#' @export
participant_guessing <- function(chance, bf, prior_alpha = 1, prior_beta = 1,
                                 trials = NULL) {
  .stopif(
    missing(chance),
    "participant_guessing() has no default threshold: set 'chance'."
  )
  .stopif(
    missing(bf),
    "participant_guessing() has no default threshold: set 'bf'."
  )
  .check_open_unit(chance, "chance")
  .check_scalar(bf, "bf", lower = 0, incl_lower = FALSE)
  .check_scalar(prior_alpha, "prior_alpha", lower = 0, incl_lower = FALSE)
  .check_scalar(prior_beta, "prior_beta", lower = 0, incl_lower = FALSE)
  .check_trials_arg(trials)
  prior <- if (prior_alpha == 1 && prior_beta == 1) {
    ""
  } else {
    paste0(", prior = Beta(", .fmt(prior_alpha), ", ", .fmt(prior_beta), ")")
  }
  .new_participant_criterion(
    "guessing", "guessing",
    paste0(
      "guessing(", .fmt(chance), ", bf = ", .fmt(bf), prior,
      .trials_label(trials), ")"
    ),
    paste0(
      "Excludes a participant for whom the Bayes factor for the chance rate ",
      "of ", .fmt(chance), " is above ", .fmt(bf), ", over ",
      .trials_words(trials),
      "."
    ),
    chance = chance, bf = bf, prior_alpha = prior_alpha,
    prior_beta = prior_beta, trials = trials
  )
}

#' @rdname participant_criteria
#' @export
participant_lost <- function(max) {
  .stopif(
    missing(max),
    "participant_lost() has no default threshold: set 'max'."
  )
  .check_scalar(max, "max", lower = 0, upper = 1)
  .new_participant_criterion(
    "lost", "lost", paste0("lost(max = ", .fmt(max), ")"),
    paste0(
      "Excludes a participant when more than ", .fmt(100 * max),
      "% of their trials were not kept by the trial-level screen."
    ),
    max = max
  )
}

#' @rdname participant_criteria
#' @export
participant_trials <- function(min, per = c("participant", "cell")) {
  .stopif(
    missing(min),
    "participant_trials() has no default threshold: set 'min'."
  )
  .check_count(min, "min")
  per <- match.arg(per)
  key <- if (per == "cell") "cell_trials" else "trials"
  .new_participant_criterion(
    "trials", key, paste0(key, "(min = ", .fmt(min), ")"),
    paste0(
      "Excludes a participant with fewer than ", .fmt(min), " trials left",
      if (per == "cell") " in their smallest cell", "."
    ),
    min = min, per = per
  )
}

# The one place that reads what a rule is. A leaf rule carries its wording,
# references and flags as attributes; a combination is named by its label
# because its own wording speaks of trials.
.participant_rule_traits <- function(rule) {
  rule <- .refresh_rule(rule)
  composite <- !is.null(.components(rule))
  list(
    needs_response = isTRUE(attr(rule, "needs_response")),
    per_trial = length(.per_trial_lengths(rule)) > 0L,
    grouped = isTRUE(attr(rule, "grouped")),
    composite = composite,
    named_by_label = composite || is.null(attr(rule, "phrase")),
    phrase = if (composite) {
      paste0("the rule \"", rule$label, "\"")
    } else {
      .rule_phrase(rule)
    },
    references = names(.rule_entries(rule))
  )
}

#' @rdname participant_criteria
#' @export
participant_rt <- function(rule, stat, trials = NULL, correct_only = FALSE) {
  .stopif(
    missing(rule) || !inherits(rule, "rtprep_rule"),
    "'rule' must be a rule object, e.g. from rule_mad()."
  )
  .stopif(
    missing(stat),
    paste0(
      "participant_rt() has no default statistic: set 'stat' to \"mean\" ",
      "or \"median\"."
    )
  )
  .stopif(
    !is.character(stat) || length(stat) != 1L || !stat %in% c("mean", "median"),
    "'stat' must be \"mean\" or \"median\"."
  )
  .check_trials_arg(trials)
  .check_flag(correct_only, "correct_only")
  .stop_if_planned(rule)
  traits <- .participant_rule_traits(rule)
  prefix <- paste0(
    "participant_rt() applies a rule to one value per participant, and '",
    rule$label, "' "
  )
  .stopif(traits$needs_response, paste0(prefix, "needs 'response'."))
  .stopif(traits$per_trial, paste0(prefix, "carries one value per trial."))
  .stopif(traits$grouped, paste0(prefix, "pools across groups."))
  .new_participant_criterion(
    "rt", "rt",
    paste0(
      "rt(", stat, ", ", rule$label,
      if (correct_only) ", correct only", .trials_label(trials), ")"
    ),
    paste0(
      "Excludes a participant whose ", stat, " response time",
      if (correct_only) " on correct trials", " is not kept by ", rule$label,
      " applied across participants, over ", .trials_words(trials), "."
    ),
    rule = rule, stat = stat, correct_only = correct_only, trials = trials
  )
}

#' @export
print.rtprep_participant_criterion <- function(x, ...) {
  cat("<rtprep participant criterion> ", x$label, "\n", sep = "")
  cat(strwrap(x$description, indent = 2L, exdent = 2L), sep = "\n")
  invisible(x)
}

# --- the engine --------------------------------------------------------------

.participant_input_text <- c(
  response = "the accuracy of each trial (1 correct, 0 error)",
  rt = "the response times in seconds",
  keep = "the trial screen's decision",
  condition = "the design cells"
)

.participant_needs <- function(crit) {
  switch(crit$type,
    accuracy = ,
    chance = ,
    guessing = "response",
    lost = "keep",
    trials = if (crit$per == "cell") "condition" else character(),
    rt = c("rt", if (crit$correct_only) "response")
  )
}

.check_criteria <- function(criteria) {
  empty <- is.list(criteria) &&
    !inherits(criteria, "rtprep_participant_criterion") &&
    length(criteria) == 0L
  if (is.null(criteria) || empty) {
    stop(
      "No criterion was given, and none is on by default. Set at least one ",
      "of participant_accuracy(), participant_chance(), ",
      "participant_guessing(), participant_lost(), participant_trials(), ",
      "participant_rt().",
      call. = FALSE
    )
  }
  single <- inherits(criteria, "rtprep_participant_criterion") ||
    inherits(criteria, "rtprep_rule") || !is.list(criteria)
  if (single) {
    criteria <- list(criteria)
  }
  bad <- !vapply(criteria, inherits, logical(1), "rtprep_participant_criterion")
  if (any(bad)) {
    rules <- any(vapply(criteria[bad], inherits, logical(1), "rtprep_rule"))
    stop(
      "Every element of 'criteria' must be a participant criterion. ",
      "Element(s) ", paste(which(bad), collapse = ", "), " are not.",
      if (rules) " A trial rule goes inside participant_rt().",
      call. = FALSE
    )
  }
  keys <- vapply(criteria, function(cr) cr$key, character(1))
  given <- names(criteria)
  nm <- keys
  if (!is.null(given)) {
    named <- !is.na(given) & nzchar(given)
    nm[named] <- given[named]
  }
  invalid <- unique(nm[!grepl("^[A-Za-z][A-Za-z0-9_]*$", nm)])
  .stopif(
    length(invalid) > 0L,
    paste0(
      "Criterion names must start with a letter and contain only letters, ",
      "digits and underscores. Invalid: ", paste(invalid, collapse = ", "), "."
    )
  )
  dup <- unique(nm[duplicated(nm)])
  .stopif(
    length(dup) > 0L,
    paste0(
      "Criterion names must be unique. Duplicated: ",
      paste(dup, collapse = ", "), ". Name the list elements."
    )
  )
  names(criteria) <- nm
  criteria
}

# The vector of per-trial `condition` values as a list of components, in the
# forms .by takes.
.condition_components <- function(condition) {
  if (is.data.frame(condition)) {
    as.list(condition)
  } else if (is.list(condition)) {
    condition
  } else {
    list(condition)
  }
}

.participant_prepare <- function(id, criteria, rt, response, keep, condition) {
  .stopif(
    is.list(id) || is.matrix(id) || is.data.frame(id),
    paste0(
      "'id' must be a vector or factor with one value per trial, not a ",
      class(id)[1], ". Paste several columns into one first."
    )
  )
  .stopif(
    length(id) == 0L || all(is.na(id)),
    "'id' has no non-missing value, so there is no participant to screen."
  )
  criteria <- .check_criteria(criteria)
  n <- length(id)

  same_length <- function(x, name) {
    len <- if (name == "condition") {
      comps <- .condition_components(x)
      unique(vapply(comps, length, integer(1)))
    } else {
      length(x)
    }
    .stopif(
      length(len) != 1L || len != n || (name == "condition" && length(x) == 0L),
      paste0("'", name, "' must have the same length as 'id'.")
    )
  }
  if (!is.null(rt)) same_length(rt, "rt")
  if (!is.null(response)) same_length(response, "response")
  if (!is.null(keep)) same_length(keep, "keep")
  if (!is.null(condition)) same_length(condition, "condition")

  if (!is.null(rt)) .check_rt(rt)
  resp <- if (is.null(response)) NULL else .as_upper(response)
  if (!is.null(keep)) {
    .stopif(
      !is.logical(keep) || anyNA(keep),
      paste0(
        "'keep' must be a logical vector without missing values, e.g. the ",
        ".keep column of rt_screen()."
      )
    )
  }
  passed <- c(
    rt = !is.null(rt), response = !is.null(response), keep = !is.null(keep),
    condition = !is.null(condition)
  )

  # every criterion's inputs, then which trials it reads
  for (nm in names(criteria)) {
    for (what in .participant_needs(criteria[[nm]])) {
      .stopif(
        !passed[[what]],
        paste0(
          "The criterion '", nm, "' needs '", what, "', ",
          .participant_input_text[[what]], ", and none was passed."
        )
      )
    }
  }
  for (nm in names(criteria)) {
    cr <- criteria[[nm]]
    .stopif(
      identical(cr$trials, "kept") && !passed[["keep"]],
      paste0(
        "The criterion '", nm,
        "' reads the kept trials, which needs 'keep', and none was passed."
      )
    )
  }
  for (nm in names(criteria)) {
    cr <- criteria[[nm]]
    .stopif(
      passed[["keep"]] && !is.null(cr$type) && is.null(cr$trials) &&
        cr$type %in% c("accuracy", "chance", "guessing", "rt"),
      paste0(
        "'keep' was passed, so the criterion '", nm, "' has to say which ",
        "trials it reads: trials = \"all\" or trials = \"kept\"."
      )
    )
  }
  list(
    criteria = criteria, n = n, rt = rt, resp = resp, keep = keep,
    condition = condition, passed = passed
  )
}

.participant_trial_set <- function(ctx, cr) {
  kept <- identical(cr$trials, "kept")
  list(
    mask = (if (kept) ctx$keep else rep(TRUE, ctx$n)) & !is.na(ctx$pos),
    suffix = if (kept) "_kept" else ""
  )
}

.participant_accuracy_counts <- function(ctx, mask) {
  np <- ctx$np
  has_response <- !is.na(ctx$resp)
  list(
    n_responses = tabulate(ctx$pos[mask & has_response], np),
    n_correct = tabulate(ctx$pos[mask & ctx$resp %in% TRUE], np)
  )
}

# One criterion over the participants: the columns it adds, who fails (NA where
# it cannot be evaluated) and, for participant_rt(), the rule's fit.
.participant_evaluate <- function(cr, ctx) {
  np <- ctx$np
  if (cr$type %in% c("accuracy", "chance", "guessing")) {
    set <- .participant_trial_set(ctx, cr)
    cnt <- .participant_accuracy_counts(ctx, set$mask)
    ok <- cnt$n_responses > 0L
    accuracy <- ifelse(ok, cnt$n_correct / pmax(cnt$n_responses, 1L), NA_real_)
    cols <- list(cnt$n_responses, cnt$n_correct, accuracy)
    names(cols) <- paste0(c("n_responses", "n_correct", "accuracy"), set$suffix)
    fail <- switch(cr$type,
      accuracy = accuracy < cr$min,
      chance = {
        p <- stats::pbinom(
          cnt$n_correct - 1L, cnt$n_responses, cr$chance,
          lower.tail = FALSE
        )
        p[!ok] <- NA_real_
        cols[[paste0("p_chance", set$suffix)]] <- p
        p >= cr$alpha
      },
      guessing = {
        k <- cnt$n_correct
        m <- cnt$n_responses
        bf01 <- stats::dbeta(
          cr$chance, cr$prior_alpha + k, cr$prior_beta + m - k
        ) / stats::dbeta(cr$chance, cr$prior_alpha, cr$prior_beta)
        bf01[!ok] <- NA_real_
        cols[[paste0("bf_01", set$suffix)]] <- bf01
        bf01 > cr$bf
      }
    )
    return(list(cols = cols, fail = fail, fit = NULL))
  }

  if (cr$type == "lost") {
    return(list(cols = list(), fail = ctx$prop_lost > cr$max, fit = NULL))
  }

  if (cr$type == "trials") {
    if (cr$per == "participant") {
      left <- if (ctx$passed[["keep"]]) ctx$n_kept else ctx$n_trials
      return(list(cols = list(), fail = left < cr$min, fit = NULL))
    }
    mask <- (if (ctx$passed[["keep"]]) ctx$keep else rep(TRUE, ctx$n)) &
      !is.na(ctx$pos) & !is.na(ctx$cell)
    nc <- ctx$n_cells
    smallest <- rep(NA_real_, np)
    if (nc > 0L) {
      counts <- matrix(
        tabulate(ctx$pos[mask] + (ctx$cell[mask] - 1L) * np, np * nc),
        nrow = np
      )
      smallest <- as.numeric(apply(counts, 1L, min))
    }
    return(list(
      cols = list(min_cell_trials = smallest), fail = smallest < cr$min,
      fit = NULL
    ))
  }

  # the participant_rt() branch
  set <- .participant_trial_set(ctx, cr)
  use <- set$mask & !is.na(ctx$rt)
  if (cr$correct_only) use <- use & ctx$resp %in% TRUE
  by_person <- split(ctx$rt[use], factor(ctx$pos[use], levels = seq_len(np)))
  fun <- if (cr$stat == "mean") mean else stats::median
  stat <- vapply(by_person, function(v) {
    if (length(v) == 0L) NA_real_ else fun(v)
  }, numeric(1), USE.NAMES = FALSE)
  n_rt <- lengths(by_person, use.names = FALSE)
  suffix <- paste0(if (cr$correct_only) "_correct", set$suffix)
  cols <- list(stat, n_rt)
  names(cols) <- paste0(c(paste0(cr$stat, "_rt"), "n_rt"), suffix)
  ok <- n_rt > 0L
  fail <- rep(NA, np)
  fit <- NULL
  if (any(ok)) {
    scr <- rt_screen(stat[ok], cr$rule)
    fail[ok] <- !scr$.keep
    fit <- attr(scr, "fits")
    bookkeeping <- c(".group", "n_trials", "n_dropped", "prop_dropped")
    fit <- fit[, setdiff(names(fit), bookkeeping), drop = FALSE]
  }
  list(cols = cols, fail = fail, fit = fit)
}

.plural <- function(n, one, many = paste0(one, "s")) if (n == 1L) one else many

#' Decide which participants to exclude
#'
#' @description
#' Applies participant-level criteria to trial-level vectors and returns one
#' row per participant: the decision, every criterion that applied and the
#' statistics behind them. It is the counterpart of [rt_screen()] one level up.
#' Which participants to exclude is a decision that belongs in a table you can
#' read and report, not in a `summarise()` line with a threshold buried in it.
#'
#' `keep_participants()` runs the same screen and returns a logical vector as
#' long as `id`, for `dplyr::filter()`.
#'
#' @details
#' No criterion is on by default. `criteria` takes one criterion or a list; the
#' names of the list become the names of the criteria, and an unnamed element
#' takes
#' the criterion's own (`accuracy`, `chance`, `guessing`, `lost`, `trials`,
#' `cell_trials`, `rt`). Names are unique and begin with a letter, because they
#' become column names and the tokens of `.reason`. See [participant_criteria]
#' for what each criterion does and which inputs it needs.
#'
#' Which trials a criterion reads, before or after the trial screen, is for you
#' to say, per criterion; see "Which trials a criterion reads" in
#' [participant_criteria]. A criterion that cannot be evaluated for a
#' participant (no trial with a response, no usable response time) leaves the
#' participant in and its statistic is `NA`; one warning per call says for
#' which criteria and how many participants. A participant with a missing
#' `id` does not exist: those trials get no row, and one message names how many
#' there are, and the unused levels of a factor `id`, which also get no row.
#'
#' Call it on the whole data set. Inside `dplyr::group_by()` or
#' `mutate(.by = )` every call sees one participant, `participant_rt()` has
#' nothing to compare them with and stops. `keep_participants()` inside a
#' grouped `filter()` also reports once per group; call it ungrouped.
#' The message of `keep_participants()` counts all trials of the participants
#' it dropped, not only those the trial screen had kept.
#'
#' @section The table:
#' A `data.frame` of class `rtprep_participants`, one row per participant,
#' ordered by the ids (level order for a factor, numeric order for numbers):
#'
#' * `id`, with the type and, for a factor, the levels of the input, so the
#'   table joins back to the trials.
#' * `.keep`, `TRUE` when no criterion failed, and `.reason`, `NA` when kept
#'   and otherwise the names of all criteria that failed in the order of
#'   `criteria`, joined by `"+"` (`"lost+cell_trials"`).
#' * `.keep_<name>`, one per criterion, `FALSE` when that criterion failed.
#' * `n_trials`, every row with this id, whatever its response time or `keep`.
#'   Counts of "trials" elsewhere in the package may exclude trials with a
#'   missing response time or key; this one does not.
#' * `n_kept` and `prop_lost` when `keep` was passed.
#' * The statistics of the criteria, in order. A suffix says which trials a
#'   statistic was computed over: `_kept` for the kept trials, `_correct` for
#'   correct trials only (`mean_rt_correct_kept`).
#'
#' The attributes are `criteria`, the criteria as applied; `fits`, one row per
#' criterion with the number evaluated and failed and, for `participant_rt()`,
#' what the rule reported (`center`, `scale`, `lower`, `upper`, in seconds); and
#' `input`, the counts and which inputs were passed.
#'
#' The table has no row-subsetting method: [report_screening()] compares its
#' row count with the number of participants screened and stops after subsetting
#' or filtering, so report first and subset afterwards.
#'
#' @section Joining back to trials:
#' The table keeps the package's `.keep` and `.reason` names, so a plain join
#' to trials collides with the trial screen's columns. Use `suffix`:
#' `left_join(dat, tab, by = "id", suffix = c("", "_participant"))`. To filter
#' trials, `filter(keep_participants(id, criteria, ...))` is the shorter route.
#'
#' @param id A vector or factor with one participant identifier per trial. A
#'   missing value belongs to no participant.
#' @param criteria One criterion from [participant_criteria] or a list of
#'   them.
#' @param rt Response times in seconds, as in [rt_screen()]. Needed by
#'   [participant_rt()].
#' @param response Accuracy of each trial (1 correct, 0 error), in any coding
#'   [rt_screen()] accepts. Needed by the accuracy criteria.
#' @param keep The trial screen's decision, a logical vector without missing
#'   values, such as the `.keep` column of [rt_screen()]. Needed by
#'   [participant_lost()], and by any criterion with `trials = "kept"`.
#' @param condition The design cells, in the forms `.by` takes in
#'   [rt_screen()]. Needed by `participant_trials(per = "cell")`.
#' @param quiet If `FALSE` (the default), `keep_participants()` states how many
#'   participants and trials it removed, once.
#' @param x A table from `screen_participants()`, for `tidy()` and `glance()`.
#' @param ... Ignored.
#'
#' @return `screen_participants()` returns the table described above.
#'   `keep_participants()` returns a logical vector the length of `id`: `TRUE`
#'   for the trials of kept participants, `FALSE` for those of excluded
#'   participants and for trials with a missing `id`.
#'
#' @section Methods:
#' `tidy()` and `glance()` are registered on the `generics` package, which
#' `broom` re-exports. `tidy()` returns the table as a plain data frame.
#' `glance()` returns one row: `n_participants`, `n_kept`, `n_excluded`,
#' `prop_excluded`, then `n_failed_<name>` for each criterion, counted from the
#' `.keep_<name>` columns. Counts come from the columns, so they are true of
#' whatever rows the table holds. Without these methods `broom::tidy()` would
#' treat the table as any data frame and return the statistics of its columns.
#' These methods work on the table [screen_participants()] returns; inside
#' `mutate()` the class is gone.
#'
#' @seealso [participant_criteria] for the criteria, [report_screening()] for
#'   the sentences with their counts, [rt_screen()] and [rt_keep()] for the
#'   trial level.
#'
#' @examples
#' # trial screen first, then participants on what survived
#' scr <- rt_screen(rt_example$rt, rule_mad(3), .by = rt_example$id)
#' criteria <- list(
#'   participant_accuracy(0.88, trials = "kept"),
#'   participant_lost(0.10),
#'   participant_trials(180)
#' )
#' tab <- screen_participants(
#'   rt_example$id, criteria,
#'   response = rt_example$response, keep = scr$.keep
#' )
#' tab
#'
#' # the trial-level filter and the sentence for a Methods section
#' kept <- keep_participants(
#'   rt_example$id, criteria,
#'   response = rt_example$response, keep = scr$.keep
#' )
#' table(kept)
#' report_screening(tab)
#'
#' # the order matters: the same threshold on the kept trials and on all
#' # trials excludes different participants
#' on_kept <- screen_participants(
#'   rt_example$id, participant_accuracy(0.88, trials = "kept"),
#'   response = rt_example$response, keep = scr$.keep
#' )
#' on_all <- screen_participants(
#'   rt_example$id, participant_accuracy(0.88, trials = "all"),
#'   response = rt_example$response, keep = scr$.keep
#' )
#' as.data.frame(on_kept)[c("id", ".keep", "accuracy_kept")]
#' as.data.frame(on_all)[c("id", ".keep", "accuracy")]
#'
#' # participants first, on every trial: no `keep`
#' screen_participants(
#'   rt_example$id, participant_accuracy(0.88),
#'   response = rt_example$response
#' )
#'
#' # where a participant's response times lie in the sample
#' screen_participants(
#'   rt_example$id, participant_rt(rule_mad(3), stat = "mean"),
#'   rt = rt_example$rt
#' )
#'
#' @export
screen_participants <- function(id, criteria, rt = NULL, response = NULL,
                                keep = NULL, condition = NULL) {
  if (missing(criteria)) criteria <- NULL
  prep <- .participant_prepare(id, criteria, rt, response, keep, condition)
  criteria <- prep$criteria
  n <- prep$n
  has_keep <- prep$passed[["keep"]]

  ids <- sort(unique(id[!is.na(id)]))
  np <- length(ids)
  pos <- match(id, ids)
  n_missing_id <- sum(is.na(pos))
  unused <- if (is.factor(id)) {
    setdiff(levels(id), as.character(ids))
  } else {
    character()
  }

  has_id <- !is.na(pos)
  cell <- rep(NA_integer_, n)
  n_cells <- 0L
  if (prep$passed[["condition"]]) {
    comps <- lapply(.condition_components(condition), function(v) v[has_id])
    key <- .group_key(comps, sum(has_id))
    cell[has_id] <- key$id
    n_cells <- length(key$labels)
  }

  keep_vec <- if (has_keep) keep else rep(TRUE, n)
  n_trials <- tabulate(pos, np)
  n_kept <- tabulate(pos[keep_vec], np)
  ctx <- list(
    n = n, np = np, pos = pos, rt = prep$rt, resp = prep$resp,
    keep = keep_vec, cell = cell, n_cells = n_cells, passed = prep$passed,
    n_trials = n_trials, n_kept = n_kept,
    prop_lost = (n_trials - n_kept) / n_trials
  )

  one_participant <- any(vapply(criteria, function(cr) cr$type == "rt", NA)) &&
    np == 1L
  .stopif(
    one_participant,
    paste0(
      "The criterion '",
      names(criteria)[vapply(criteria, function(cr) cr$type == "rt", NA)][1],
      "' compares each participant with the sample, and this call has one ",
      "participant. Inside group_by() or mutate(.by = ) every call sees one: ",
      "call it on the ungrouped data."
    )
  )

  res <- lapply(criteria, .participant_evaluate, ctx = ctx)

  stats_cols <- list()
  writer <- character()
  for (nm in names(res)) {
    for (col in names(res[[nm]]$cols)) {
      value <- res[[nm]]$cols[[col]]
      if (col %in% names(stats_cols)) {
        .stopif(
          !identical(stats_cols[[col]], value),
          paste0(
            "The criteria '", writer[[col]], "' and '", nm,
            "' would both write '", col, "' with different settings. ",
            "Run them in separate calls."
          )
        )
      } else {
        stats_cols[[col]] <- value
        writer[[col]] <- nm
      }
    }
  }

  fail <- lapply(res, function(r) r$fail %in% TRUE)
  any_fail <- Reduce(`|`, fail)
  names_vec <- names(criteria)
  reason <- vapply(seq_len(np), function(i) {
    hit <- vapply(fail, function(f) f[i], NA)
    if (any(hit)) paste(names_vec[hit], collapse = "+") else NA_character_
  }, character(1))

  cols <- list(id = ids, .keep = !any_fail, .reason = reason)
  for (nm in names_vec) cols[[paste0(".keep_", nm)]] <- !fail[[nm]]
  cols$n_trials <- n_trials
  if (has_keep) {
    cols$n_kept <- n_kept
    cols$prop_lost <- ctx$prop_lost
  }
  cols <- c(cols, stats_cols)
  tab <- do.call(
    data.frame, c(cols, list(check.names = FALSE, stringsAsFactors = FALSE))
  )

  n_evaluated <- vapply(res, function(r) sum(!is.na(r$fail)), integer(1))
  n_failed <- vapply(fail, sum, integer(1))
  fits <- data.frame(
    criterion = names_vec,
    label = vapply(criteria, function(cr) cr$label, character(1)),
    n_evaluated = unname(n_evaluated), n_failed = unname(n_failed),
    stringsAsFactors = FALSE
  )
  for (col in unique(unlist(lapply(res, function(r) names(r$fit))))) {
    fits[[col]] <- unlist(lapply(res, function(r) {
      if (col %in% names(r$fit)) r$fit[[col]][1L] else NA
    }), use.names = FALSE)
  }
  rownames(fits) <- NULL

  not_evaluated <- np - n_evaluated
  .warnif(
    any(not_evaluated > 0L),
    paste0(
      "Some criteria could not be evaluated and kept the participant: ",
      paste0(
        names_vec[not_evaluated > 0L], " for ",
        not_evaluated[not_evaluated > 0L], " ",
        .plural(not_evaluated[not_evaluated > 0L], "participant"),
        collapse = ", "
      ),
      ". Their statistics are NA."
    )
  )
  notes <- c(
    if (n_missing_id > 0L) {
      paste0(
        n_missing_id, " ", .plural(n_missing_id, "trial has", "trials have"),
        " no id and ", .plural(n_missing_id, "belongs", "belong"),
        " to no participant"
      )
    },
    if (length(unused) > 0L) {
      paste0(
        length(unused), " factor ",
        .plural(length(unused), "level has", "levels have"), " no trials and ",
        .plural(length(unused), "is", "are"), " not counted (",
        paste(unused, collapse = ", "), ")"
      )
    }
  )
  if (length(notes) > 0L) {
    message("'id': ", paste(notes, collapse = "; "), ".")
  }

  attr(tab, "criteria") <- criteria
  attr(tab, "fits") <- fits
  attr(tab, "input") <- c(
    list(
      n_participants = np, n_trials = n, n_missing_id = n_missing_id,
      unused_levels = unused
    ),
    as.list(prep$passed)
  )
  class(tab) <- c("rtprep_participants", "data.frame")
  tab
}

#' @rdname screen_participants
#' @export
keep_participants <- function(id, criteria, rt = NULL, response = NULL,
                              keep = NULL, condition = NULL, quiet = FALSE) {
  .check_flag(quiet, "quiet")
  if (missing(criteria)) criteria <- NULL
  tab <- screen_participants(id, criteria, rt, response, keep, condition)
  out <- id %in% tab$id[tab$.keep]
  if (!quiet) {
    dropped <- !tab$.keep
    failed <- .participant_failed(tab)
    failed <- failed[failed > 0L]
    message(sprintf(
      "participants: dropped %d of %d (%.1f%%) with %d of %d trials%s",
      sum(dropped), nrow(tab), 100 * sum(dropped) / nrow(tab),
      sum(tab$n_trials[dropped]), sum(tab$n_trials),
      if (length(failed) > 0L) {
        paste0("; ", paste(names(failed), failed, collapse = ", "))
      } else {
        ""
      }
    ))
  }
  out
}

# How many participants failed each criterion, read from the columns.
.participant_failed <- function(x) {
  cols <- grep("^\\.keep_", names(x), value = TRUE)
  out <- vapply(cols, function(col) sum(!x[[col]]), integer(1))
  stats::setNames(out, sub("^\\.keep_", "", cols))
}

# --- methods on the table ----------------------------------------------------

# Whether the table is still as screen_participants() made it, so that its
# attributes and the criterion columns describe the rows it holds. A table
# without an `id` column cannot be checked for repeats and is taken as it is.
.participants_intact <- function(x) {
  input <- attr(x, "input")
  criteria <- attr(x, "criteria")
  keep_cols <- c(".keep", paste0(".keep_", names(criteria)))
  broken <- is.null(input) || is.null(criteria) || is.null(attr(x, "fits")) ||
    nrow(x) != input$n_participants || !all(keep_cols %in% names(x))
  !broken && anyDuplicated(x$id) == 0L
}

#' @export
format.rtprep_participants <- function(x, ...) {
  n <- nrow(x)
  intact <- .participants_intact(x)
  failed <- if (intact) .participant_failed(x)
  labels <- vapply(names(failed), function(nm) {
    attr(x, "criteria")[[nm]]$label %||% nm
  }, character(1))
  has_keep <- ".keep" %in% names(x)
  kept <- sum(x$.keep)
  out <- c(
    if (intact) {
      paste0(
        "<rtprep participants> ", n, " ", .plural(n, "participant"), ", ",
        length(failed), " ", .plural(length(failed), "criterion", "criteria")
      )
    } else {
      paste0(
        "<rtprep participants> ", n, " ", .plural(n, "row"),
        " (changed after screen_participants(); counts describe the rows held)"
      )
    },
    if (has_keep) {
      sprintf(
        "  kept %d (%.1f%%), excluded %d (%.1f%%)",
        kept, 100 * kept / max(n, 1L), n - kept, 100 * (n - kept) / max(n, 1L)
      )
    },
    if (length(failed) > 0L) paste0("  ", labels, ": ", unname(failed))
  )
  if (has_keep && "n_trials" %in% names(x)) {
    out <- c(out, sprintf(
      "  trials: %d of %d belong to kept participants",
      sum(x$n_trials[x$.keep]), sum(x$n_trials)
    ))
  }
  out
}

#' @export
print.rtprep_participants <- function(x, n = 10L, ...) {
  cat(format(x), sep = "\n")
  if (nrow(x) == 0L) {
    return(invisible(x))
  }
  cat("\n")
  rows <- as.data.frame(x)
  print(rows[seq_len(min(n, nrow(rows))), , drop = FALSE])
  if (nrow(rows) > n) {
    cat("# ... with ", nrow(rows) - n, " more ",
      .plural(nrow(rows) - n, "participant"), "\n",
      sep = ""
    )
  }
  invisible(x)
}

#' @export
as.data.frame.rtprep_participants <- function(x, row.names = NULL,
                                              optional = FALSE, ...) {
  out <- unclass(x)
  keep_attrs <- list(names = names(out), row.names = attr(x, "row.names"))
  attributes(out) <- keep_attrs
  class(out) <- "data.frame"
  out
}
