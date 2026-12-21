#' Compare what several screening rules would remove
#'
#' @description
#' Applies every rule once and reports where they disagree. This is the question
#' the package exists to make askable: *what would a different preprocessing
#' choice have removed?* That is normally unanswerable, because each rule's
#' implementation returns a different shape.
#'
#' @param rt,response,.by,policy,threshold As in [rt_screen()], and forwarded
#'   unchanged.
#' @param rules A `list()` of rule objects; see [rules]. Names become the labels
#'   in the output; unnamed entries take the rule's own label.
#'
#' @return An object of class `rtprep_comparison`: a list with
#'
#'   \describe{
#'     \item{`keep`, `prob`, `reason`}{matrices, `length(rt)` rows by one column
#'       per rule, so downstream analysis needs nothing else.}
#'     \item{`drops`}{one row per rule and group: `n_trials`, `n_dropped`,
#'       `prop_dropped`, and a count column per reason, named by the reason. A
#'       reason that shares a name with one of the other columns gets a suffix,
#'       such as `n_trials_1`.}
#'     \item{`agreement`}{one row per rule pair: `agree`, `jaccard`, and the
#'       counts behind them, computed on the trials both rules could use (see
#'       Details).}
#'     \item{`fits`}{the per-group fit diagnostics, stacked, with a `.rule`
#'       column.}
#'   }
#'
#'   `summary()` returns an `rtprep_comparison_summary`: the `drops` and
#'   `agreement` tables, printed by their own method. It is a value, not a side
#'   effect, so `s <- summary(cmp)` is quiet and `s$drops` is the table.
#'   `print()` and `plot()` return their input invisibly. `plot()` draws the
#'   drop rate of each rule with [graphics::barplot()], whether or not ggplot2
#'   is installed; `autoplot()` returns the same bars as a ggplot, with one row
#'   per rule (`rule`, `drop_rate`) in its data.
#'
#'   `as.data.frame()` returns one row per trial and rule, all trials of the
#'   first rule and then the next, a plain `data.frame`: `.trial` (the trial's
#'   position in the input vectors, integer), `.rule` (the label in
#'   `colnames(x$keep)`), and that rule's `.keep`, `.prob` and `.reason`. The
#'   grouping is not stored in a comparison, so it is not in the table;
#'   `.trial` joins it back to the data. `tidy()` is described in the
#'   Methods section below.
#'
#' @details
#' `agree` and `jaccard` answer different questions and diverge exactly where it
#' matters. Two rules that each drop 2% of trials and never the same one agree
#' on 96% of decisions, and have a Jaccard index of zero. Agreement alone would
#' call them interchangeable. Jaccard is `NA`, not 1, when neither rule dropped
#' anything: no overlap can be computed from two empty sets.
#'
#' Each pair is compared on the trials both rules could use: those for which
#' neither rule gives the reason `"missing"` (a missing response time, a
#' missing `.by` key, or a missing `response` for a rule that reads it). A trial
#' that is missing for either rule of a pair is left out of that pair, so a
#' trial missing for one rule only still counts in that rule's pairs with rules
#' that could use it. In `agreement`, `agree` is the share of the compared
#' trials that the two rules keep or drop alike; `n_only_x` and `n_only_y`
#' count the compared trials that only the first or only the second rule drops,
#' and `n_both` those that both drop; `jaccard` is `n_both` over the compared
#' trials that at least one rule drops. When no trial can be compared, `agree`
#' is `NA`. `keep`, `prob`, `reason` and `drops` cover every trial, missing
#' ones included.
#'
#' @section Units:
#' Every time is in seconds. See "Units" in [rt_screen()] for what is checked
#' and how often it warns.
#'
#' @section Methods:
#' These methods work on the object `screen_compare()` returns; the trials of
#' a comparison are in `x$keep`, `x$prob` and `x$reason`, or in the long table
#' `as.data.frame()` makes of them.
#'
#' `tidy()` is registered on the `generics` package, which `broom` re-exports.
#' With `what = "rules"`, the default, it returns one row per rule: `.rule`,
#' `n_trials` (the trials the rule saw), `n_dropped`, `prop_dropped`,
#' `n_missing`, and one `n_<reason>` column per reason found in any rule, 0
#' where a rule never gives it. `what = "cells"` returns `x$drops` and
#' `what = "agreement"` returns `x$agreement`, both unchanged. There is no
#' `glance()` of a comparison.
#'
#' @seealso [rt_screen()] for a single rule, [r_contaminated()] to score the
#'   comparison against known ground truth, [screen_score()] to score one
#'   screen against it.
#'
#' @examples
#' set.seed(2)
#' d <- r_contaminated(300, process = "mixed", rate = 0.1)
#' cmp <- screen_compare(
#'   d$rt,
#'   list(
#'     cutoff = rule_cutoff(0.18, 3),
#'     sd = rule_sd(2.5),
#'     recursive = rule_recursive("modified")
#'   )
#' )
#' cmp
#' cmp$agreement
#'
#' # one row per trial and rule
#' head(as.data.frame(cmp))
#'
#' plot(cmp)
#' if (requireNamespace("generics", quietly = TRUE)) {
#'   generics::tidy(cmp)
#' }
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   ggplot2::autoplot(cmp)
#' }
#'
#' @export
screen_compare <- function(rt, rules, response = NULL, .by = NULL,
                           policy = c("threshold", "probabilistic"),
                           threshold = 0.5) {
  policy <- match.arg(policy)
  # a rule object is itself a list, so this has to be checked before the
  # is.list() test or a single rule iterates over its own parameters
  .stopif(
    inherits(rules, "rtprep_rule"),
    "'rules' must be a list of rules. Did you mean list(<rule>)?"
  )
  .stopif(
    !is.list(rules) || length(rules) == 0L,
    "'rules' must be a non-empty list of rule objects."
  )
  bad <- !vapply(rules, inherits, logical(1), "rtprep_rule")
  .stopif(any(bad), paste0(
    "Every element of 'rules' must be a rule object. Element(s) ",
    paste(which(bad), collapse = ", "), " are not."
  ))

  labels <- names(rules)
  if (is.null(labels)) labels <- rep("", length(rules))
  auto <- labels == "" | is.na(labels)
  labels[auto] <- vapply(rules[auto], function(r) r$label, character(1))
  .stopif(anyDuplicated(labels) > 0L, paste0(
    "Rule labels must be unique. Duplicated: ",
    paste(unique(labels[duplicated(labels)]), collapse = ", "), "."
  ))

  n <- length(rt)
  # one unit warning for the call, not one per rule
  if (is.numeric(rt)) {
    observed <- rt[!is.na(rt) & is.finite(rt) & rt > 0]
    .warn_units(c(
      .finding_data(observed),
      unlist(lapply(rules, function(rule) .finding_cutoff(observed, rule)))[1L]
    ))
  }
  screens <- withCallingHandlers(
    lapply(seq_along(rules), function(i) {
      # the screens are run in turn, so a warning is told apart by its rule
      withCallingHandlers(
        rt_screen(
          rt, rules[[i]], response,
          .by = .by, policy = policy, threshold = threshold
        ),
        warning = function(w) {
          if (inherits(w, "rtprep_unit_warning")) {
            return()
          }
          warning(
            "Rule '", labels[i], "': ", conditionMessage(w), call. = FALSE
          )
          invokeRestart("muffleWarning")
        }
      )
    }),
    rtprep_unit_warning = function(w) invokeRestart("muffleWarning")
  )
  names(screens) <- labels

  as_matrix <- function(column) {
    m <- vapply(screens, function(s) s[[column]], screens[[1]][[column]])
    m <- matrix(m, nrow = n, dimnames = list(NULL, labels))
    m
  }

  structure(
    list(
      keep = as_matrix(".keep"),
      prob = as_matrix(".prob"),
      reason = as_matrix(".reason"),
      drops = .drop_table(screens, labels, .by, n),
      agreement = .agreement_table(
        as_matrix(".keep"), as_matrix(".reason"), labels
      ),
      fits = .stack_fits(screens, labels),
      n_trials = n,
      rules = stats::setNames(rules, labels),
      call = match.call()
    ),
    class = "rtprep_comparison"
  )
}

# Drop rates per rule and group, with the reasons broken out.
#
# The group key is recomputed here rather than read back off the screens:
# rt_screen() does not expose it. The reason columns are the union across
# rules, so a rule that never flags anything "too_fast" gets a zero rather than
# a gap.
.drop_table <- function(screens, labels, .by, n) {
  key <- .group_key(.by, n)
  reasons <- sort(unique(unlist(lapply(screens, function(s) {
    s$.reason[!is.na(s$.reason)]
  }))))

  # Same index list as the screening engine builds, so each group is split out
  # once rather than rescanned per rule. Missing trials are keyed here, unlike
  # in rt_screen(), because "missing" is one of the reasons being counted.
  keyed <- which(!is.na(key$id))
  idx_by_group <- .split_by_id(keyed, key$id[keyed], length(key$labels))

  # a reason named like one of the columns beside it gets a suffix instead of
  # overwriting that column
  fixed <- c(".rule", ".group", "n_trials", "n_dropped", "prop_dropped")
  reason_cols <- make.unique(c(fixed, reasons), sep = "_")[-seq_along(fixed)]

  rows <- lapply(seq_along(screens), function(i) {
    s <- screens[[i]]
    fits <- attr(s, "fits")
    if (nrow(fits) == 0L) {
      return(NULL)
    }

    row <- data.frame(
      .rule = labels[i],
      .group = fits$.group,
      n_trials = fits$n_trials,
      n_dropped = fits$n_dropped,
      prop_dropped = fits$prop_dropped,
      stringsAsFactors = FALSE
    )
    for (k in seq_along(reasons)) {
      r <- reasons[k]
      flagged <- !is.na(s$.reason) & s$.reason == r
      row[[reason_cols[k]]] <- vapply(
        idx_by_group, function(idx) sum(flagged[idx]), integer(1),
        USE.NAMES = FALSE
      )
    }
    row
  })

  out <- .rbind_fill(rows)
  row.names(out) <- NULL
  out
}

# Pairwise agreement and Jaccard overlap of the excluded sets.
.agreement_table <- function(keep, reason, labels) {
  unusable <- !is.na(reason) & reason == "missing"
  n_rules <- ncol(keep)
  if (n_rules < 2L) {
    return(data.frame(
      rule_x = character(0), rule_y = character(0),
      agree = numeric(0), jaccard = numeric(0),
      n_only_x = integer(0), n_only_y = integer(0), n_both = integer(0),
      stringsAsFactors = FALSE
    ))
  }

  pairs <- utils::combn(n_rules, 2)
  rows <- lapply(seq_len(ncol(pairs)), function(p) {
    i <- pairs[1, p]
    j <- pairs[2, p]
    # a trial a rule could not use is neither kept nor dropped by it, so the
    # pair is compared on the trials both rules saw
    seen <- !(unusable[, i] | unusable[, j])
    drop_x <- !keep[, i] & seen
    drop_y <- !keep[, j] & seen
    both <- sum(drop_x & drop_y)
    union <- sum(drop_x | drop_y)

    data.frame(
      rule_x = labels[i], rule_y = labels[j],
      agree = if (any(seen)) {
        mean(keep[seen, i] == keep[seen, j])
      } else {
        NA_real_
      },
      # two rules that drop nothing have no overlap to report; calling that a
      # perfect match would make an empty comparison look like agreement
      jaccard = if (union == 0L) NA_real_ else both / union,
      n_only_x = as.integer(sum(drop_x & !drop_y)),
      n_only_y = as.integer(sum(drop_y & !drop_x)),
      n_both = as.integer(both),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  row.names(out) <- NULL
  out
}

# rbind() that tolerates rows with different columns, filling the gaps with NA.
# Groups can differ when a rule reports nothing for an empty group.
.rbind_fill <- function(rows) {
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0L) {
    # every group key was missing: still a data frame, just an empty one
    return(data.frame(
      .group = character(0), n_trials = integer(0),
      n_dropped = integer(0), prop_dropped = numeric(0),
      stringsAsFactors = FALSE
    ))
  }

  all_names <- unique(unlist(lapply(rows, names)))
  padded <- lapply(rows, function(r) {
    missing_cols <- setdiff(all_names, names(r))
    for (nm in missing_cols) r[[nm]] <- NA
    r[all_names]
  })
  out <- do.call(rbind, padded)
  row.names(out) <- NULL
  out
}

.stack_fits <- function(screens, labels) {
  rows <- lapply(seq_along(screens), function(i) {
    fits <- attr(screens[[i]], "fits")
    if (is.null(fits) || nrow(fits) == 0L) {
      return(NULL)
    }
    cbind(data.frame(.rule = labels[i], stringsAsFactors = FALSE), fits)
  })
  .rbind_fill(rows)
}

#' @param x An `rtprep_comparison`, or for
#'   `print.rtprep_comparison_summary()` an `rtprep_comparison_summary`.
#' @param object An `rtprep_comparison`.
#' @param row.names,optional Ignored.
#' @param ... Ignored.
#' @rdname screen_compare
#' @export
print.rtprep_comparison <- function(x, ...) {
  cat(
    "<rtprep comparison>", x$n_trials, "trials,",
    length(x$rules), "rules\n\n"
  )

  overall <- vapply(seq_along(x$rules), function(i) {
    mean(!x$keep[, i])
  }, numeric(1))
  for (i in seq_along(x$rules)) {
    cat(sprintf(
      "  %-28s dropped %5.1f%%\n", colnames(x$keep)[i], 100 * overall[i]
    ))
  }

  if (nrow(x$agreement) > 0L) {
    worst <- x$agreement[which.min(x$agreement$agree), ]
    cat(sprintf(
      "\n  least agreement: %s vs %s, %.1f%% of decisions",
      worst$rule_x, worst$rule_y, 100 * worst$agree
    ))
    if (!is.na(worst$jaccard)) {
      cat(sprintf(" (Jaccard %.2f)", worst$jaccard))
    }
    cat("\n")
  }
  invisible(x)
}

#' @rdname screen_compare
#' @export
summary.rtprep_comparison <- function(object, ...) {
  structure(
    list(drops = object$drops, agreement = object$agreement),
    class = "rtprep_comparison_summary"
  )
}

#' @rdname screen_compare
#' @export
print.rtprep_comparison_summary <- function(x, ...) {
  cat("Drop rates\n\n")
  print(x$drops, row.names = FALSE)
  if (nrow(x$agreement) > 0L) {
    cat("\nPairwise agreement\n\n")
    print(x$agreement, row.names = FALSE)
  }
  invisible(x)
}

#' @rdname screen_compare
#' @export
plot.rtprep_comparison <- function(x, ...) {
  drop_rate <- colMeans(!x$keep)
  old <- graphics::par(mar = c(4, 12, 2, 2))
  on.exit(graphics::par(old), add = TRUE)
  graphics::barplot(
    rev(drop_rate),
    names.arg = rev(colnames(x$keep)), horiz = TRUE, las = 1,
    xlab = "proportion of trials dropped"
  )
  invisible(x)
}
