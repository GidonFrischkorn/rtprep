# Methods for the rt_screen() return.
#
# The object is a data.frame with one row per trial, which would print every
# trial and say nothing about the screen. These report the screen first and then
# the rows, and keep the `fits` attribute honest when subset.

#' Methods for a screening result
#'
#' [rt_screen()] returns one row per trial with the per-group diagnostics
#' attached as an attribute. `print()` reports what was removed and why before
#' the rows, because the count is usually the answer wanted and the rows are
#' usually too many to read.
#'
#' @details
#' The `fits` attribute describes the screen, so it survives column subsetting
#' and is dropped by row subsetting: after `scr[scr$.keep, ]` its `n_dropped`
#' and `prop_dropped` count rows that are no longer there, and carrying it along
#' would attach a table that quietly disagrees with the object. The class
#' survives for as long as the four columns do. The dplyr verbs that choose
#' rows (`filter()`, `slice()`) do the same, and [report_screening()] then asks
#' for the screen to be reported before it is filtered; `arrange()` keeps the
#' table, because every row is still there.
#'
#' The `rule` and `group_names` attributes, which [report_screening()] reads,
#' name the screen rather than count it, so they survive row subsetting too.
#'
#' `as.data.frame()` strips the class and the attributes, for when a plain frame
#' is wanted.
#'
#' @section Tables, plots and other packages' generics:
#' These methods work on the object [rt_screen()] returns when it is called on
#' vectors; inside `mutate()` the class is gone, so count with
#' [screen_counts()] there. Each refuses a screen whose per-group diagnostics
#' no longer match its rows, as after `dplyr::filter()`, and says to call it
#' before filtering.
#'
#' `summary()` returns a `summary.rtprep_screen`, a list of `overall` (the row
#' `glance()` gives) and `reasons` (`reason`, `n`, `prop`, one row per reason
#' present, largest first, `prop` being the share of the trials the rule saw
#' and `NA` for `"missing"`). Its `print()` method writes the rule, the counts,
#' the reasons and the range of the proportion dropped per cell.
#'
#' `tidy()` and `glance()` are registered on the `generics` package, which
#' `broom` re-exports, so `broom::tidy(scr)` reaches them. `tidy()` returns one
#' row per cell the rule was fitted on, in the order of [screen_fits()]: the
#' key columns first, typed as the input and named as in [screen_counts()],
#' then every column of the fits table except `.group`, whatever the rule
#' reports. Without `.by` it is one row and no key column. A screen made
#' before the cell index existed, or one whose rows were reordered, gives the
#' fits table with `.group` instead. A `.by` column named like a column of that
#' table (`center`, `lower`, `n_trials`, ...) makes `tidy()` stop, with a
#' message naming it; rename the column in `.by`. `glance()` returns one row:
#' `rule`, then
#' the columns of `screen_counts()` for the whole screen, then `n_cells`. Both
#' follow the meaning of `screen_counts()`: `n_trials` is the trials the rule
#' saw, not those missing.
#'
#' `plot()` draws, per cell, a histogram of the response times in which the
#' excluded trials are stacked on the kept ones, so that the height of a bar is
#' the number of trials, with the rule's bounds as dashed lines and the number
#' kept and excluded in the legend. It uses base graphics only. The response
#' times are the second argument, `plot(scr, rt)`, in seconds. The panel title
#' is the cell's keys. A screen with more than `max_cells` cells is drawn as
#' one pooled panel without bounds, with a message; `cells` chooses which to
#' draw instead. The bounds are the finite `lower` and `upper` columns of the
#' fits table, and in a composite rule the `r<k>_lower` and `r<k>_upper`
#' columns, each stage's bound computed on the trials the stage before kept. A
#' bound that is infinite or missing is not drawn, and a rule without bounds
#' draws none. Trials with a missing response time or a missing grouping key
#' are in no panel, so the counts in the legend equal `n_dropped` in `tidy()`.
#' `autoplot()` draws the same panels with ggplot2 and returns the plot, whose
#' data hold one row per drawn trial (`rt`, `status`, `cell`).
#'
#' `performance::check_outliers()` on a screen reaches the method for data
#' frames of the `performance` package, which tests the numeric `.prob` column
#' for extreme values, by default with a Mahalanobis distance. When a rule
#' gives `.prob` only the values 0 (removed) and 1 (kept), the distance of a
#' removed trial is (1 - p) / p for the share p removed, so the method flags exactly the
#' removed trials when p is small and none when p is large; the switch lies
#' where that distance equals the 0.999 quantile of a chi-squared distribution
#' with one degree of freedom, at p = 1 / (1 + 10.83), about 8.5%. When `.prob`
#' is fractional, as for a mixture rule, it flags the trials whose `.prob` is
#' extreme in the column, which need not be the removed ones, and may flag
#' trials of a screen that removed none. Its answer follows the distribution of
#' `.prob` and does not describe what the rule did. When `.prob` is constant,
#' as for `rule_none()` or a cutoff that removed nothing, the method stops
#' with an error about a singular matrix. Read the screen with `summary()`, or
#' call `check_outliers()` on the response times themselves.
#'
#' `rbind()` of screens returns a plain data frame, because a screen describes
#' one rule and the stacked rows come from several. It says so, once, when the
#' screens were made with different rules. `dplyr::bind_rows()` has no such
#' method here: it keeps the class and attributes of the first screen, so the
#' result carries that screen's rule and per-cell table for all its rows.
#' [report_screening()], `summary()`, `tidy()`, `glance()` and `plot()` refuse
#' it. Use `rbind()` or `as.data.frame()` first, or screen the combined data in
#' one call.
#'
#' @param x,object A screening result from [rt_screen()], or for
#'   `print()` of a summary a `summary.rtprep_screen`.
#' @param n Number of trials to show. `print()` shows the screen summary in
#'   full whatever this is.
#' @param row.names,optional Passed to [base::as.data.frame()].
#' @param ... Ignored.
#'
#' @return `print()` returns `x` invisibly. `format()` returns the summary as a
#'   character vector. `as.data.frame()`, `rbind()`, `tidy()` and `glance()`
#'   return a plain `data.frame`. `summary()` returns a
#'   `summary.rtprep_screen`. `plot()` returns `x` invisibly and `autoplot()`
#'   returns a ggplot.
#'
#' @examples
#' scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = rt_example$id)
#' scr
#'
#' # the per-group diagnostics the summary points at
#' head(attr(scr, "fits"))
#'
#' summary(scr)
#'
#' # the response times go in as the second argument
#' plot(scr, rt_example$rt, cells = 1:4)
#'
#' if (requireNamespace("generics", quietly = TRUE)) {
#'   by_cell <- rt_screen(
#'     rt_example$rt, rule_mad(2.5), .by = rt_example[c("id", "condition")]
#'   )
#'   generics::tidy(by_cell)
#'   generics::glance(by_cell)
#' }
#'
#' @name rtprep_screen
NULL

#' @rdname rtprep_screen
#' @export
format.rtprep_screen <- function(x, ...) {
  fits <- attr(x, "fits")
  n <- nrow(x)
  dropped <- sum(!x$.keep)
  rule <- if (n > 0L) x$.rule[1] else "?"
  groups <- if (is.null(fits)) NA_integer_ else nrow(fits)

  head_line <- paste0(
    "<rtprep screen> ", n, " trials, ", rule,
    if (!is.na(groups)) paste0(", ", groups, " group", if (groups != 1) "s")
  )
  kept_line <- sprintf(
    "  kept %d (%.1f%%), dropped %d (%.1f%%)",
    n - dropped, 100 * (n - dropped) / max(n, 1L),
    dropped, 100 * dropped / max(n, 1L)
  )

  out <- c(head_line, kept_line)

  reasons <- x$.reason[!is.na(x$.reason)]
  if (length(reasons) > 0L) {
    tab <- sort(table(reasons), decreasing = TRUE)
    out <- c(out, paste0(
      "  reasons: ",
      paste(names(tab), unname(tab), sep = " ", collapse = ", ")
    ))
  }

  policy <- attr(x, "policy")
  threshold <- attr(x, "threshold")
  if (!is.null(policy)) {
    out <- c(out, if (identical(policy, "threshold")) {
      paste0("  policy: keep where .prob > ", .fmt(threshold))
    } else {
      "  policy: probabilistic, one draw per trial against .prob"
    })
  }

  out <- c(out, if (is.null(fits)) {
    "  per-group diagnostics: dropped by subsetting; screen_fits() to refit"
  } else {
    paste0(
      "  per-group diagnostics: screen_fits(), or attr(x, \"fits\") -- ",
      nrow(fits), " row", if (nrow(fits) != 1) "s"
    )
  })
  out
}

#' @rdname rtprep_screen
#' @export
print.rtprep_screen <- function(x, n = 6L, ...) {
  cat(format(x), sep = "\n")
  if (nrow(x) == 0L) {
    return(invisible(x))
  }
  cat("\n")
  shown <- min(n, nrow(x))
  # stripped before printing: head() keeps the class, so print()ing it would
  # come straight back here
  rows <- as.data.frame(x[seq_len(shown), , drop = FALSE])
  print(rows)
  if (nrow(x) > shown) {
    cat(
      "# ", nrow(x) - shown, " more trials; as.data.frame(x) for all of them\n",
      sep = ""
    )
  }
  invisible(x)
}

#' @rdname rtprep_screen
#' @export
as.data.frame.rtprep_screen <- function(x, row.names = NULL, optional = FALSE,
                                        ...) {
  attr(x, "fits") <- NULL
  attr(x, "policy") <- NULL
  attr(x, "threshold") <- NULL
  attr(x, "rule") <- NULL
  attr(x, "group_names") <- NULL
  attr(x, "group_id") <- NULL
  attr(x, "group_keys") <- NULL
  class(x) <- "data.frame"
  x
}

#' @rdname rtprep_screen
#' @param i,j Row and column indices.
#' @param drop Whether to drop to a vector when one column is selected.
#' @export
`[.rtprep_screen` <- function(x, i, j, drop = TRUE) {
  kept <- attributes(x)[c(
    "fits", "policy", "threshold", "rule", "group_names", "group_id",
    "group_keys"
  )]
  out <- NextMethod()
  if (!is.data.frame(out)) {
    return(out)
  }
  # NextMethod() carries these through, so dropping one takes an explicit NULL
  attr(out, "fits") <- NULL
  attr(out, "policy") <- NULL
  attr(out, "threshold") <- NULL
  attr(out, "rule") <- NULL
  attr(out, "group_names") <- NULL
  attr(out, "group_id") <- NULL
  attr(out, "group_keys") <- NULL

  if (all(c(".keep", ".prob", ".rule", ".reason") %in% names(out))) {
    attr(out, "policy") <- kept$policy
    attr(out, "threshold") <- kept$threshold
    # the rule and the grouping name the screen rather than count it, so unlike
    # the fits table they stay true of any subset of the rows
    attr(out, "rule") <- kept$rule
    attr(out, "group_names") <- kept$group_names
    # the fits table describes the screen, and a row subset is no longer the
    # screen it was computed for
    if (missing(i)) {
      attr(out, "fits") <- kept$fits
      attr(out, "group_id") <- kept$group_id
      attr(out, "group_keys") <- kept$group_keys
    }
    class(out) <- c("rtprep_screen", "data.frame")
  } else {
    class(out) <- "data.frame"
  }
  out
}

#' @rdname rtprep_screen
#' @param deparse.level,make.row.names,stringsAsFactors,factor.exclude As in
#'   [base::rbind()] for data frames.
#' @export
rbind.rtprep_screen <- function(..., deparse.level = 1, make.row.names = TRUE,
                                stringsAsFactors = FALSE,
                                factor.exclude = TRUE) {
  parts <- list(...)
  labels <- unique(unlist(lapply(parts, function(p) {
    if (inherits(p, "rtprep_screen")) attr(p, "rule")$label
  })))
  if (length(labels) > 1L) {
    message(
      "rbind() of screens made with different rules (",
      paste(labels, collapse = ", "), ") returns a plain data frame: the rule ",
      "and the per-group diagnostics of a screen describe that screen alone."
    )
  }
  do.call(
    rbind,
    c(
      lapply(parts, as.data.frame),
      list(
        deparse.level = deparse.level, make.row.names = make.row.names,
        stringsAsFactors = stringsAsFactors, factor.exclude = factor.exclude
      )
    )
  )
}

# dplyr's row verbs rebuild the frame from a template, attributes included, so
# without this a filtered screen would carry the table of the unfiltered one.
# Rows that are only reordered still have their counts, so those keep it; the
# cell index says which trial is in which cell, so any row verb drops it.
#' @exportS3Method dplyr::dplyr_row_slice
#' @noRd
dplyr_row_slice.rtprep_screen <- function(data, i, ...) {
  out <- NextMethod()
  attr(out, "group_id") <- NULL
  attr(out, "group_keys") <- NULL
  if (length(i) != nrow(data) || anyDuplicated(i) > 0L) {
    attr(out, "fits") <- NULL
  }
  out
}
