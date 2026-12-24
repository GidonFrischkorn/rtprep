#' Trim a data frame and summarise what is left, in one call
#'
#' @description
#' `rt_trim()` takes a data frame with one row per trial, screens the response
#' times with any rule within the cells you name, removes the trials the rule
#' flags, and returns one row per cell: the statistics of the trials that
#' remain, the inputs and parameters of the EZ-diffusion model, or the data
#' itself with the screen's columns added. It is the one-call form of what
#' [rt_screen()], [rt_describe()] and [rt_summary()] do in steps, and it calls
#' them; no estimate is computed that they do not compute.
#'
#' The result carries the screen it was made from, so that
#' [report_screening()] and [screen_fits()] work on it directly, and the
#' methods paragraph states the error trials that were removed beforehand.
#' `plot()` does not work on a result of `rt_trim()`: use
#' `plot(rt_screen(...), rt)` to draw a screen.
#'
#' @param data A data frame with one row per trial: any subclass, such as a
#'   tibble or a `data.table`. It is read, never changed. Groups of a grouped
#'   tibble and keys of a `data.table` are ignored: only `.by` defines cells.
#' @param rule A screening rule, including a combination such as
#'   `rule_then(rule_cutoff(0.15), rule_sd(2.5))` for "a minimum response time,
#'   then a standard deviation criterion". See [rules].
#' @param .by Character vector of column names in `data`: the cells to screen
#'   and to summarise within. It has no default, because the choice of cells
#'   decides what the rule sees; `character(0)` names one cell holding every
#'   trial. Names are given as strings, so that the function works inside other
#'   functions and without the tidyverse.
#' @param rt Name of the column with the response times, **in seconds**.
#' @param accuracy Name of the column with accuracy, in any coding that the
#'   `response` argument of [rt_screen()] accepts, or `NULL` for none. Without
#'   it `errors` has no effect.
#' @param errors What happens to error trials when `accuracy` is given.
#'   `"exclude"` (the default) removes them before screening, so that the rule
#'   sees correct trials only; they are marked in `output = "data"` and counted
#'   in the report, and no accuracy is computed, because none is left to
#'   count. `"screen"` screens them with the correct trials, and accuracy is
#'   computed after trimming, over the trials that remain. A trial without
#'   accuracy counts as neither and is not screened, under both settings.
#' @param output What comes back: `"summary"` (the default) the statistics of
#'   the remaining trials per cell; `"ez"` the inputs of [ez_ddm()] per cell and
#'   the parameters it returns, which needs `accuracy` and `errors = "screen"`;
#'   `"data"` the rows of `data` with the screen's columns. There is no wide
#'   form: a table in the shape of other packages' output is one `reshape()`
#'   away (see the examples).
#' @param stats Statistics of the response times for `output = "summary"`, any
#'   of `"mean"`, `"median"` and `"sd"`, as in [rt_describe()].
#' @param policy,threshold As in [rt_screen()].
#' @param ... For `output = "ez"` only. `s`, the scaling parameter, goes to
#'   [ez_ddm()]; every other argument goes to [rt_summary()] (`method`,
#'   `version`, `min_trials`, `trim`, `robust_scale`, `distribution` and the
#'   controls of the mixture fit). With any other `output` an argument here is
#'   an error, so that a misspelt argument is never ignored.
#'
#' @return One of three objects, each of class `rtprep_trim` before the class
#'   of the table it holds, and each with two attributes. `attr(x, "screen")` is
#'   the [rt_screen()] result for every row of `data`, with its per-cell fits;
#'   its `.reason` is `"error"` for the error trials removed before screening.
#'   `attr(x, "trim")` is a list of `rule`, `.by`, `rt`, `accuracy`, `errors`,
#'   `output`, `n_errors_excluded`, `policy` and `threshold`.
#'
#'   * `output = "summary"`: a `data.frame` with one row for each cell present
#'     in `data`, including cells in which every trial was removed. Columns:
#'     one for each entry of `.by`, `n_screened` (trials the rule saw), then
#'     `n_removed`, then what [rt_describe()] returns for the trials that
#'     remain: `n_trials`, `mean_rt`, `median_rt` and `sd_rt` (seconds), or,
#'     with `errors = "screen"`, its columns for correct and error trials and
#'     the accuracy. A cell without remaining trials has `n_trials = 0` and
#'     `NA` statistics.
#'   * `output = "ez"`: a `data.frame` with the key columns, `n_screened`,
#'     `n_removed`, the columns of [rt_summary()] and, after them, `drift`,
#'     `bound`, `ndt` (seconds) and `edge_corrected` of [ez_ddm()].
#'   * `output = "data"`: `data`, of its own class, with the columns `.keep`,
#'     `.prob`, `.rule` and `.reason` added, one row per input row in the order
#'     of the input. An error trial removed beforehand has `.keep = FALSE`,
#'     `.prob = NA` and `.reason = "error"`.
#'
#' @details
#' Trials without a response time, without a value in a `.by` column or
#' without accuracy are not screened and have `.reason = "missing"`; they are
#' not part of `n_screened`. Response times that look like milliseconds raise
#' the unit warning of [rt_screen()]. A rule that reads accuracy, such as
#' [rule_ewma()], needs `accuracy` and `errors = "screen"`.
#'
#' The statistics of a cell are those that [rt_describe()] and [rt_summary()]
#' return for the trials the screen keeps. `trimr` removes trials beyond a
#' bound and the cutoffs of this package keep trials on it, so a translation of
#' `sdTrim()`, `absoluteRT()` or `nonRecursive()` gives the same means only
#' for bounds that no response time equals; this was checked on the example
#' data of `trimr`.
#'
#' @seealso [rt_screen()] for the screen, [rt_describe()] and [rt_summary()]
#'   for the statistics, [ez_ddm()] for the parameters, [report_screening()]
#'   for the methods paragraph.
#'
#' @examples
#' # minimum response time, then 2.5 SDs, within each person and condition;
#' # error trials are left out before screening
#' trimmed <- rt_trim(
#'   rt_example,
#'   rule_then(rule_cutoff(0.15), rule_sd(2.5)),
#'   .by = c("id", "condition"), accuracy = "response"
#' )
#' trimmed
#'
#' # the methods paragraph, from the result alone
#' report_screening(trimmed)
#'
#' # a translation of trimr::sdTrim(data, minRT = 150, sd = 2.5), with the
#' # response times in seconds
#' rt_trim(
#'   rt_example,
#'   rule_then(rule_cutoff(0.15), rule_sd(2.5)),
#'   .by = c("id", "condition"), accuracy = "response", stats = "mean"
#' )[1:3, ]
#'
#' # error trials screened with the correct ones, accuracy after trimming
#' rt_trim(
#'   rt_example, rule_mad(2.5),
#'   .by = c("id", "condition"), accuracy = "response", errors = "screen"
#' )[1:3, c("id", "condition", "n_screened", "n_removed", "accuracy")]
#'
#' # a table with one column for each condition
#' long <- rt_trim(
#'   rt_example, rule_mad(2.5),
#'   .by = c("id", "condition"), stats = "mean"
#' )
#' reshape(
#'   long[c("id", "condition", "mean_rt")],
#'   idvar = "id", timevar = "condition", direction = "wide"
#' )[1:3, ]
#'
#' # the EZ-diffusion inputs and parameters of each person and condition
#' rt_trim(
#'   rt_example, rule_mad(2.5),
#'   .by = c("id", "condition"), accuracy = "response", errors = "screen",
#'   output = "ez"
#' )[1:3, ]
#'
#' # the data with the screen's columns, for your own pipeline
#' flagged <- rt_trim(
#'   rt_example, rule_mad(2.5),
#'   .by = c("id", "condition"), accuracy = "response", output = "data"
#' )
#' table(flagged$.reason, useNA = "ifany")
#' @export
rt_trim <- function(data, rule, .by, rt = "rt", accuracy = NULL,
                    errors = c("exclude", "screen"),
                    output = c("summary", "ez", "data"), ...,
                    stats = c("mean", "median", "sd"),
                    policy = c("threshold", "probabilistic"),
                    threshold = 0.5) {
  errors <- .match_choice(errors)
  output <- .match_choice(output)
  policy <- .match_choice(policy)
  .stopif(!is.data.frame(data), "'data' must be a data frame.")
  .stopif(
    missing(rule) || !inherits(rule, "rtprep_rule"),
    "'rule' must be a rule object, e.g. from rule_sd()."
  )
  .stopif(
    missing(.by),
    paste0(
      "'.by' is required: name the columns that define the cells, or give ",
      "character(0) for one cell of all trials."
    )
  )
  .stopif(
    !is.character(.by) || anyNA(.by) || anyDuplicated(.by) > 0L,
    "'.by' must be a character vector of distinct column names."
  )
  .stopif(
    !is.character(rt) || length(rt) != 1L || is.na(rt),
    "'rt' must be the name of one column."
  )
  .stopif(
    !is.null(accuracy) &&
      (!is.character(accuracy) || length(accuracy) != 1L || is.na(accuracy)),
    "'accuracy' must be the name of one column, or NULL."
  )
  .stopif(nrow(data) == 0L, "'data' has no rows.")
  named <- c(.by, rt, accuracy)
  absent <- setdiff(named, names(data))
  .stopif(
    length(absent) > 0L,
    paste0(
      "The data has no column named ",
      paste0("'", absent, "'", collapse = ", "), "."
    )
  )
  .stopif(
    any(c(rt, accuracy) %in% .by),
    "'.by' cannot contain the 'rt' or the 'accuracy' column."
  )
  taken <- intersect(c(".keep", ".prob", ".rule", ".reason"), names(data))
  .stopif(
    output == "data" && length(taken) > 0L,
    paste0(
      "'data' already has a column named '", taken[1L],
      "', which output = \"data\" would overwrite. Rename it first."
    )
  )
  # EZ-diffusion needs the error trials, whatever the rule does with them
  .stopif(
    output == "ez" && is.null(accuracy),
    paste0(
      "output = \"ez\" needs 'accuracy': the EZ-diffusion model estimates ",
      "from the error trials as well as the correct ones."
    )
  )
  .stopif(
    output == "ez" && errors != "screen",
    paste0(
      "output = \"ez\" needs the error trials, so set errors = \"screen\". ",
      "With errors = \"exclude\" none would reach the model."
    )
  )
  rule <- .refresh_rule(rule)
  .stopif(
    isTRUE(attr(rule, "needs_response")) &&
      (is.null(accuracy) || errors != "screen"),
    paste0(
      "The rule '", rule$label, "' reads accuracy, so 'accuracy' must be ",
      "given and errors = \"screen\"; with errors = \"exclude\" it would see ",
      "correct trials only."
    )
  )
  dots <- list(...)
  .stopif(
    output != "ez" && length(dots) > 0L,
    paste0(
      "'...' is used only with output = \"ez\", but ",
      paste0("'", names(dots) %||% "an unnamed argument", "'",
        collapse = ", "
      ),
      " was given."
    )
  )
  given <- names(dots) %||% rep("", length(dots))
  known <- c(
    setdiff(
      names(formals(rt_summary)), c("rt", "response", "weights", ".by", "...")
    ),
    "s", "bound", "init", "max_prop", "maxit", "tol"
  )
  unknown <- given[!given %in% known]
  .stopif(
    length(unknown) > 0L,
    paste0(
      "'...' holds an argument that rt_trim() does not know: ",
      paste0("'", ifelse(nzchar(unknown), unknown, "unnamed"), "'",
        collapse = ", "
      ),
      ". Give the full name of an argument of rt_summary(), or 's'."
    )
  )

  cells <- if (length(.by) > 0L) {
    stats::setNames(lapply(.by, function(b) data[[b]]), .by)
  }
  rt_all <- data[[rt]]
  upper <- if (!is.null(accuracy)) .as_upper(data[[accuracy]])
  is_error <- if (is.null(upper)) {
    rep(FALSE, nrow(data))
  } else {
    !is.na(upper) & !upper
  }
  # a trial without accuracy has no response to score; it is left unscreened
  # like one without a response time, which is what a masked time does
  unscored <- if (is.null(upper)) is_error else is.na(upper)
  hidden <- unscored | (errors == "exclude" & is_error)
  rt_seen <- rt_all
  rt_seen[hidden] <- NA
  for (r in .residual_leaves(rule)) {
    n_hidden <- sum(!is.na(r$z) & hidden & !is.na(rt_all))
    .stopif(
      n_hidden > 0L,
      paste0(
        "The rule '", r$label, "' carries values for ", n_hidden,
        " trials that rt_trim() does not screen: error trials under ",
        "errors = \"exclude\", or trials without accuracy. Fit the model ",
        "to the other trials, or set errors = \"screen\"."
      )
    )
  }

  scr <- rt_screen(
    rt_seen, rule,
    response = if (errors == "screen") upper,
    .by = cells, policy = policy, threshold = threshold
  )
  excluded <- errors == "exclude" & is_error & !is.na(rt_all) &
    !is.na(attr(scr, "group_id"))
  scr$.reason[excluded] <- "error"

  info <- list(
    rule = rule, .by = .by, rt = rt, accuracy = accuracy, errors = errors,
    output = output, n_errors_excluded = sum(excluded), policy = policy,
    threshold = threshold
  )
  finish <- function(table) {
    attr(table, "screen") <- scr
    info$n_rows <- nrow(table)
    attr(table, "trim") <- info
    class(table) <- c("rtprep_trim", class(table))
    table
  }

  if (output == "data") {
    out <- data
    for (column in c(".keep", ".prob", ".rule", ".reason")) {
      out[[column]] <- scr[[column]]
    }
    return(finish(out))
  }

  # The screen has said once that the times look like milliseconds; the steps
  # after it would say it again.
  withCallingHandlers(
    {
      # What the screen saw, what it kept and the cells all come from
      # rt_describe() on the same cells, so that the rows cannot drift apart.
      saw <- is.na(scr$.reason) | !scr$.reason %in% c("missing", "error")
      screened <- rt_describe(
        ifelse(saw, rt_seen, NA_real_), .by = cells, stats = NULL
      )
      rt_kept <- rt_seen
      rt_kept[!scr$.keep] <- NA
      first <- seq_len(match("n_trials", names(screened)) - 1L)

      if (output == "ez") {
        s <- dots[["s"]] %||% 1
        dots[["s"]] <- NULL
        table <- do.call(
          rt_summary,
          c(list(rt_kept, response = upper, .by = cells), dots)
        )
        moments <- if (identical(dots[["version"]] %||% "3par", "4par")) {
          c("mean_rt_upper", "var_rt_upper")
        } else {
          c("mean_rt", "var_rt")
        }
        # a cell without trials has none to estimate from, and ez_ddm() asks
        # for at least one
        at_least_one <- table$n_trials >= 1L
        params <- ez_ddm(
          table[[moments[1L]]], table[[moments[2L]]],
          n_trials = ifelse(at_least_one, table$n_trials, NA_integer_),
          n_upper = ifelse(at_least_one, table$n_upper, NA_integer_), s = s
        )
        finish(cbind(
          table[first],
          n_screened = screened$n_trials,
          n_removed = screened$n_trials - table$n_trials,
          table[setdiff(seq_along(table), first)], params
        ))
      } else {
        kept <- rt_describe(
          rt_kept, response = if (errors == "screen") upper, .by = cells,
          stats = stats
        )
        finish(cbind(
          kept[first],
          n_screened = screened$n_trials,
          n_removed = screened$n_trials - kept$n_trials,
          kept[setdiff(seq_along(kept), first)]
        ))
      }
    },
    rtprep_unit_warning = function(w) invokeRestart("muffleWarning")
  )
}

#' @rdname rt_trim
#' @param x A result of `rt_trim()`.
#' @param y Not used.
#' @export
plot.rtprep_trim <- function(x, y, ...) {
  stop(
    "plot() does not draw the result of rt_trim(). Draw a screen with ",
    "plot(rt_screen(...), rt).",
    call. = FALSE
  )
}

#' @rdname rt_trim
#' @export
print.rtprep_trim <- function(x, ...) {
  info <- attr(x, "trim")
  scr <- attr(x, "screen")
  # subsetting or filtering keeps the class and the attributes of a data
  # frame, so the rows are compared with what the screen was made for
  if (!is.null(info) && !is.null(scr) && nrow(x) == info$n_rows) {
    saw <- is.na(scr$.reason) | !scr$.reason %in% c("missing", "error")
    cat(
      "rt_trim: ", scr$.rule[1L], "; ", sum(saw & !scr$.keep), " of ",
      sum(saw), " trials removed",
      if (info$n_errors_excluded > 0L) {
        paste0(", ", info$n_errors_excluded, " error ", .plural(
          info$n_errors_excluded, "trial"
        ), " excluded first")
      },
      "\n",
      sep = ""
    )
  }
  y <- x
  class(y) <- setdiff(class(y), "rtprep_trim")
  attr(y, "screen") <- NULL
  attr(y, "trim") <- NULL
  print(y, ...)
  invisible(x)
}

#' @rdname report_screening
#' @export
report_screening.rtprep_trim <- function(x, ...) {
  scr <- attr(x, "screen")
  info <- attr(x, "trim")
  .stopif(
    is.null(scr) || is.null(info) || nrow(x) != info$n_rows,
    paste0(
      "This result no longer matches the screen it carries: it was subset ",
      "or filtered after rt_trim(). Report the result of rt_trim() before ",
      "subsetting it."
    )
  )
  # The paragraph describes the trials the rule saw, so the error trials taken
  # out beforehand are left out of the screen it reads and stated on their own.
  error <- !is.na(scr$.reason) & scr$.reason == "error"
  view <- scr[!error, c(".keep", ".prob", ".rule", ".reason")]
  attr(view, "fits") <- attr(scr, "fits")
  attr(view, "policy") <- attr(scr, "policy")
  attr(view, "threshold") <- attr(scr, "threshold")
  attr(view, "rule") <- attr(scr, "rule")
  attr(view, "group_names") <- attr(scr, "group_names")
  attr(view, "group_id") <- attr(scr, "group_id")[!error]
  keys <- attr(scr, "group_keys")
  attr(view, "group_keys") <- keys
  if (info$errors == "exclude" && !is.null(info$accuracy)) {
    attr(view, "errors_excluded") <- sum(error)
    attr(view, "rule_rows") <- nrow(scr)
  }
  class(view) <- c("rtprep_screen", "data.frame")
  report_screening(view, ...)
}
