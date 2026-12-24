#' Descriptive summaries of response times, one row per cell
#'
#' @description
#' The table a classical analysis starts from: trial counts, accuracy, and the
#' mean, median and standard deviation of the correct and of the error response
#' times, with quantiles on request. It is what a repeated-measures ANOVA, a
#' *t*-test or a plot of condition means needs, written by the package instead
#' of by hand.
#'
#' [rt_summary()] answers a different question. It returns the inputs of the
#' EZ-diffusion equations, which are moments over *all* trials, so its
#' `mean_rt` is not the mean of the correct response times (and under
#' `method = "robust"` it holds a median). Use `rt_describe()` to describe the
#' data and [rt_summary()] to fit a model.
#'
#' @inheritParams rt_screen
#' @param response Optional response coding of the same length as `rt`, in any
#'   form [rt_screen()] accepts, read as accuracy: 1 is a correct response and
#'   0 an error. A
#'   missing response marks a trial that is neither. Without it every trial is
#'   summarised together and the accuracy columns are absent.
#' @param .by Optional grouping: a vector, a factor, a list of vectors or a
#'   data frame, each component the length of `rt`. Without it all trials form
#'   one cell and the result has one row, which is the form
#'   `dplyr::reframe(.by = )` and `data.table`'s `by =` need.
#' @param weights Optional per-trial weights, typically the `.prob` column of
#'   [rt_screen()]. A missing weight is read as 0. Weights enter the mean, the
#'   standard deviation and the accuracy, and not the counts; see the section
#'   on weights. They cannot be combined with `"median"` in `stats` or with
#'   `probs`.
#' @param stats Which of `"mean"`, `"median"` and `"sd"` to return. `NULL`
#'   returns none, leaving the counts, the accuracy and any quantiles.
#' @param probs Quantile probabilities to add, distinct numbers in \[0, 1\],
#'   returned in the order given. `NULL` adds none; there is no default set,
#'   because a default would become a convention.
#'
#' @return A plain `data.frame`. With `.by`, one row per cell that has trials,
#'   preceded by one key column per component of `.by`; without it, exactly one
#'   row. Which columns appear depends on the arguments and never on the data,
#'   so that `reframe()` binds like with like.
#'
#'   **Key columns.** They hold the component's own values and keep its type (a
#'   factor keeps all its levels, including those without trials, which have no
#'   row). They are named as in `.by` when it is a data frame or a fully named
#'   list, `.group` for one unnamed vector, and `.group1` to `.groupk` for an
#'   unnamed or partly named list. Rows are in sorted key order, factors in
#'   level order. Trials with a missing value in any key form a last row, with
#'   `NA` in every key column; there is no warning, because the row is the
#'   notice. Two keys with one name, or a key named like a column of the
#'   result, is an error.
#'
#'   **With `response`:**
#'
#'   * `n_trials`: trials with an observed response time (integer).
#'   * `n_correct`, `n_error`: of those, the trials with a correct and with an
#'     error response (integer).
#'   * `accuracy`: `n_correct / (n_correct + n_error)`, so over the trials that
#'     have a response.
#'   * `mean_rt_correct`, `median_rt_correct`, `sd_rt_correct`: statistics of
#'     the correct trials' response times.
#'   * `q<p>_rt_correct`: one column per element of `probs`.
#'   * `mean_rt_error`, `median_rt_error`, `sd_rt_error`, `q<p>_rt_error`: the
#'     same for the error trials.
#'
#'   The error block is present whenever `response` is, and is `NA` in a cell
#'   without errors. `n_trials - n_correct - n_error` is the number of trials
#'   whose response is missing.
#'
#'   **Without `response`:** `n_trials`, `mean_rt`, `median_rt`, `sd_rt` and
#'   `q<p>_rt`, over all trials. The names carry no `_correct` because the
#'   trials are not known to be correct.
#'
#'   `<p>` is `100 * probs` to seven significant digits, so `probs = c(0.1,
#'   0.025)` gives `q10_rt_correct` and `q2.5_rt_correct`. Only the counts are
#'   integer; every other column is double in every row.
#'
#' @details
#' # Missing values and small cells
#'
#' A trial without a response time is left out of every column, the counts
#' included, whatever its response and its key. An omission coded as an `NA`
#' response time and an error is therefore not an error here.
#'
#' A statistic over no trials is `NA`, never `NaN`; the counts are 0. The
#' standard deviation of one trial is `NA`. There is no minimum cell size
#' (unlike `min_trials` in [rt_summary()]): the counts are in every row, and a
#' filter on `n_correct` in your own script says what you required.
#'
#' A factor level without trials, or a combination of keys that does not occur,
#' has no row.
#'
#' # Weights
#'
#' With `weights`, the mean is `sum(w * x) / sum(w)` and the standard deviation
#' uses the reliability-weight variance, `sum(w * (x - m)^2) / (sum(w) -
#' sum(w^2) / sum(w))`, as [rt_summary()] does; it reduces to `sd()` for equal
#' weights and is `NA` with fewer than two trials of positive weight. Accuracy
#' is `sum(w[correct]) / (sum(w[correct]) + sum(w[error]))`. A cell whose
#' weights are all 0 has `NA` for these, not an error (where [rt_summary()]
#' stops).
#'
#' The counts do not use the weights: `n_trials`, `n_correct` and `n_error`
#' count the trials passed in, a trial with weight 0 included, as `n_trials`
#' and `n_upper` do in [rt_summary()]. Weights of 0 and 1 therefore give the
#' statistics of the subset and the counts of the full cell (see the examples).
#' To count only the trials a screen kept, subset them first.
#'
#' The median and the quantiles have no weighted form that is agreed on, and
#' choosing one would be a preprocessing decision made for you, so `weights`
#' with `"median"` or with `probs` is an error.
#'
#' # Quantiles
#'
#' Quantiles are [stats::quantile()] with `type = 7`, R's default, and there is
#' no `type` argument. With it the 50% quantile equals the median in every
#' cell, so the table cannot disagree with itself.
#'
#' # Input from a screen
#'
#' The function summarises what it is given. After [rt_screen()] either drop
#' the trials the screen flagged first, or pass `weights = .prob`; the examples
#' show both. Per-cell results join back to the data through the key columns
#' and go into [stats::aov()] or [stats::t.test()] as they are.
#'
#' @seealso [rt_summary()] for the EZ-diffusion inputs, [rt_screen()] and
#'   [rt_keep()] to decide which trials get here, [screen_compare()] for how
#'   rules differ in what they drop, [accuracy_by_rt()] for accuracy across
#'   the response time distribution.
#'
#' @examples
#' # one row per participant and condition
#' cells <- rt_example[c("id", "condition")]
#' tab <- rt_describe(rt_example$rt, rt_example$response, .by = cells)
#' tab[1:3, c("id", "condition", "n_trials", "accuracy", "mean_rt_correct")]
#'
#' # a condition table, from the participant means
#' aggregate(
#'   cbind(accuracy, mean_rt_correct) ~ condition,
#'   data = tab, FUN = mean
#' )
#'
#' # quantiles for a quantile-probability plot
#' rt_describe(
#'   rt_example$rt, rt_example$response,
#'   .by = rt_example$condition,
#'   stats = NULL, probs = c(0.1, 0.3, 0.5, 0.7, 0.9)
#' )
#'
#' # after a screen: drop the flagged trials first ...
#' keep <- rt_keep(rt_example$rt, rule_mad(2.5), .by = cells)
#' kept <- rt_example[keep, ]
#' rt_describe(kept$rt, kept$response, .by = kept$condition)
#'
#' # ... or let each trial count by the probability that it is genuine
#' scr <- rt_screen(rt_example$rt, rule_mixture("lognormal"), .by = cells)
#' rt_describe(
#'   rt_example$rt, rt_example$response,
#'   .by = rt_example$condition, weights = scr$.prob, stats = c("mean", "sd")
#' )
#'
#' # weights of 0 and 1 equal subsetting for the statistics, not the counts
#' rt <- c(0.40, 0.50, 0.60, 1.30, 0.30, 0.50)
#' correct <- c(1, 1, 1, 1, 0, 0)
#' w <- c(1, 1, 1, 0, 0, 1)
#' rt_describe(rt, correct, weights = w, stats = c("mean", "sd"))
#' rt_describe(rt[w == 1], correct[w == 1], stats = c("mean", "sd"))
#' @export
rt_describe <- function(rt, response = NULL, .by = NULL, weights = NULL,
                        stats = c("mean", "median", "sd"), probs = NULL) {
  known <- c("mean", "median", "sd")
  .stopif(
    length(stats) > 0L &&
      (!is.character(stats) || !all(stats %in% known)),
    paste0(
      "'stats' must be any of \"mean\", \"median\" and \"sd\", ",
      "or NULL for none."
    )
  )
  stats <- known[known %in% stats]

  .check_rt(rt)
  n <- length(rt)
  if (!is.null(response)) {
    .stopif(
      length(response) != n,
      "'response' must have the same length as 'rt'."
    )
    is_correct <- .as_upper(response)
  } else {
    is_correct <- NULL
  }

  if (!is.null(probs)) {
    .stopif(
      !is.numeric(probs) || length(probs) == 0L || anyNA(probs) ||
        any(probs < 0 | probs > 1) || anyDuplicated(probs) > 0L ||
        anyDuplicated(.fmt(100 * probs)) > 0L,
      "'probs' must be distinct numbers in [0, 1], or NULL for no quantiles."
    )
  }

  if (!is.null(weights)) {
    .stopif(
      length(weights) != n,
      "'weights' must have the same length as 'rt'."
    )
    .stopif(
      !is.numeric(weights) || any(weights < 0, na.rm = TRUE),
      "'weights' must be non-negative."
    )
    .stopif(any(is.infinite(weights)), "'weights' must be finite.")
    .stopif(
      "median" %in% stats || !is.null(probs),
      paste0(
        "'weights' is defined for the mean, the SD and accuracy only. ",
        "Set stats = c(\"mean\", \"sd\") and probs = NULL, or drop the ",
        "trials first."
      )
    )
    weights[is.na(weights)] <- 0
  }

  # Column names come from the arguments alone, so the shape never depends on
  # which cells happen to have errors.
  block_names <- function(suffix) {
    c(
      if (length(stats) > 0L) paste0(stats, "_rt", suffix),
      if (!is.null(probs)) paste0("q", .fmt(100 * probs), "_rt", suffix)
    )
  }
  counts <- if (is.null(is_correct)) {
    "n_trials"
  } else {
    c("n_trials", "n_correct", "n_error")
  }
  col_names <- if (is.null(is_correct)) {
    c(counts, block_names(""))
  } else {
    c(counts, "accuracy", block_names("_correct"), block_names("_error"))
  }

  # Statistics of one block of trials, in the order of block_names().
  block <- function(x, w) {
    k <- length(x)
    out <- numeric(0)
    if (!is.null(w) && any(c("mean", "sd") %in% stats)) {
      mom <- if (k > 0L && sum(w) > 0) {
        .weighted_moments(x, w)
      } else {
        list(mean = NA_real_, var = NA_real_)
      }
    }
    for (s in stats) {
      out <- c(out, switch(s,
        mean = if (!is.null(w)) {
          mom$mean
        } else if (k > 0L) {
          mean(x)
        } else {
          NA_real_
        },
        median = if (k > 0L) stats::median(x) else NA_real_,
        sd = if (!is.null(w)) {
          # a weight below one leaves the denominator rounding to a tiny
          # positive number for a single trial
          if (sum(w > 0) < 2L) NA_real_ else sqrt(mom$var)
        } else if (k > 1L) {
          stats::sd(x)
        } else {
          NA_real_
        }
      ))
    }
    if (!is.null(probs)) {
      out <- c(out, if (k > 0L) {
        stats::quantile(x, probs, type = 7, names = FALSE)
      } else {
        rep(NA_real_, length(probs))
      })
    }
    out
  }

  cell_row <- function(idx) {
    idx <- idx[!is.na(rt[idx])]
    x <- rt[idx]
    w <- if (is.null(weights)) NULL else weights[idx]
    if (is.null(is_correct)) {
      return(c(length(x), block(x, w)))
    }
    resp <- is_correct[idx]
    hit <- !is.na(resp) & resp
    miss <- !is.na(resp) & !resp
    accuracy <- if (is.null(w)) {
      known_n <- sum(hit) + sum(miss)
      if (known_n > 0L) sum(hit) / known_n else NA_real_
    } else {
      known_w <- sum(w[hit]) + sum(w[miss])
      if (known_w > 0) sum(w[hit]) / known_w else NA_real_
    }
    c(
      length(x), sum(hit), sum(miss), accuracy,
      block(x[hit], w[hit]), block(x[miss], w[miss])
    )
  }

  index <- .cell_index(.by, n, col_names)
  cells <- index$cells
  keys <- index$keys

  rows <- do.call(rbind, lapply(unname(cells), cell_row))
  columns <- lapply(seq_along(col_names), function(j) {
    if (col_names[j] %in% counts) as.integer(rows[, j]) else rows[, j]
  })
  names(columns) <- col_names
  columns <- c(keys, columns)
  structure(columns, class = "data.frame", row.names = seq_len(nrow(rows)))
}

#' Accuracy by response time bin
#'
#' @description
#' Cuts the response times of each cell into `bins` quantile bins and returns,
#' for each bin, the numbers of correct and error responses and the accuracy.
#' It shows in one call how accuracy changes from the fastest to the slowest
#' responses of a cell. The table describes; it decides nothing, and the
#' package makes no statement about which bin, if any, to use as a cutoff.
#'
#' @inheritParams rt_describe
#' @param response Response coding of the same length as `rt`, in any form
#'   [rt_screen()] accepts, read as accuracy as in [rt_describe()]: 1 is a
#'   correct response and 0 an error. A missing response marks a trial that is
#'   neither. There is no default, because accuracy is what the table is
#'   about.
#' @param bins The number of quantile bins to cut within each cell: a single
#'   whole number from 2 to 100. There is no default, because a default would
#'   become a convention.
#' @param .by Optional grouping: a vector, a factor, a list of vectors or a
#'   data frame, each component the length of `rt`. Without it all trials form
#'   one cell. Each cell is cut on its own response times, so the edges differ
#'   between cells; the call also works inside `dplyr::reframe(.by = )`.
#'
#' @return A plain `data.frame` with one row per cell and bin. With `.by` the
#'   rows are preceded by the key columns, named, typed and ordered as in
#'   [rt_describe()], with the trials that have a missing key in a last block
#'   with `NA` in every key column; a key named like a column below is an
#'   error. Within a cell the bins are in ascending order. The columns never
#'   depend on the data.
#'
#'   * `bin`: the number of the bin within its cell, from 1 (integer); `NA` for
#'     a cell without any response time.
#'   * `lower`, `upper`: the edges of the bin in seconds (double).
#'   * `n_trials`: trials of the bin that have a response time (integer).
#'   * `n_correct`, `n_error`: of those, the trials with a correct and with an
#'     error response (integer). `n_trials - n_correct - n_error` is the number
#'     of trials whose response is missing.
#'   * `accuracy`: `n_correct / (n_correct + n_error)`, `NA` for a bin without
#'     a response.
#'   * `median_rt`: the median response time of the bin's trials, whatever
#'     their response; `NA` for an empty bin.
#'
#'   For each cell the `n_trials` of its bins add up to the `n_trials` that
#'   [rt_describe()] gives for it.
#'
#' @details
#' # How the bins are cut
#'
#' The edges are the quantiles of the cell's own response times,
#' `stats::quantile(rt, (0:bins) / bins, type = 7)`, the type [rt_describe()]
#' uses. A trial belongs to the bin with `lower <= rt < upper`, and the
#' slowest trial of a cell to its last bin, so every trial with a response time
#' is in exactly one bin, the fastest and the slowest included.
#'
#' Response times that are tied stay together. Where tied times make quantile
#' edges repeat, the repeated edges are merged: a cell with ties has fewer bins
#' than `bins`, of unequal size, and the same table whatever the order of its
#' trials. A cell whose response times are all equal, or that has a single
#' trial, has one bin with `lower` equal to `upper`.
#'
#' # Small cells
#'
#' A bin without a trial is a row with counts of 0 and `NA` for `accuracy` and
#' `median_rt`; its edges are real. A cell with fewer trials than `bins` has
#' such rows. There is no minimum number of trials and nothing is dropped or
#' signalled: the counts are in every row, and the number of rows of a cell
#' says how many bins it has. A cell without any response time has one row
#' with `NA` in `bin`, `lower` and `upper`.
#'
#' # Missing values, weights and edges you choose
#'
#' A trial without a response time is in no bin and in no count. A trial with a
#' missing response is counted in `n_trials` only.
#'
#' There are no weights: the quantiles have no agreed weighted form, as for
#' [rt_describe()]. After a screen, subset the trials it kept first.
#'
#' For edges you choose, cut the response times and pass the result to `.by`
#' of [rt_describe()], as in the last example. Use `right = FALSE` to close
#' each bin on the left as here; trials outside the breaks form the missing-key
#' row of that table.
#'
#' @seealso [rt_describe()] for one row per cell, [check_guessing()] for a test
#'   of one threshold, [rule_ewma()] for a rule that screens on accuracy.
#'
#' @examples
#' # accuracy in four response time bins, per condition, for one participant
#' p1 <- rt_example[rt_example$id == "p1", ]
#' accuracy_by_rt(p1$rt, p1$response, bins = 4, .by = p1["condition"])
#'
#' # bins at edges you choose: cut(), then rt_describe()
#' edges <- c(0, 0.4, 0.5, 0.7, Inf)
#' rt_describe(p1$rt, p1$response,
#'   .by = list(bin = cut(p1$rt, edges, right = FALSE)), stats = NULL
#' )
#' @export
accuracy_by_rt <- function(rt, response, bins, .by = NULL) {
  .check_rt(rt)
  n <- length(rt)
  .stopif(
    missing(response) || is.null(response),
    "'response' is required, with the same length as 'rt'."
  )
  .stopif(
    length(response) != n,
    "'response' must have the same length as 'rt'."
  )
  is_correct <- .as_upper(response)
  .stopif(
    missing(bins) || !is.numeric(bins) || length(bins) != 1L || is.na(bins) ||
      bins != round(bins) || bins < 2 || bins > 100,
    "'bins' must be a whole number from 2 to 100."
  )

  columns <- c(
    "bin", "lower", "upper", "n_trials", "n_correct", "n_error", "accuracy",
    "median_rt"
  )
  index <- .cell_index(.by, n, columns)

  # Edges are cut within the cell. findInterval() closes each bin on the left
  # and, with rightmost.closed, the last one on the right; quantile() returns
  # an observed time exactly where tied times meet, so repeats merge cleanly.
  cell_rows <- function(idx) {
    idx <- idx[!is.na(rt[idx])]
    x <- rt[idx]
    if (length(x) == 0L) {
      return(c(NA, NA, NA, 0, 0, 0, NA, NA))
    }
    edges <- unique(
      stats::quantile(x, (0:bins) / bins, type = 7, names = FALSE)
    )
    if (length(edges) == 1L) {
      edges <- rep(edges, 2L)
      which_bin <- rep(1L, length(x))
    } else {
      which_bin <- findInterval(x, edges, rightmost.closed = TRUE)
    }
    k <- length(edges) - 1L
    resp <- is_correct[idx]
    n_correct <- tabulate(which_bin[!is.na(resp) & resp], k)
    n_error <- tabulate(which_bin[!is.na(resp) & !resp], k)
    median_rt <- vapply(seq_len(k), function(b) {
      if (any(which_bin == b)) stats::median(x[which_bin == b]) else NA_real_
    }, numeric(1))
    cbind(
      seq_len(k), edges[-(k + 1L)], edges[-1L],
      tabulate(which_bin, k), n_correct, n_error,
      ifelse(n_correct + n_error > 0L, n_correct / (n_correct + n_error), NA),
      median_rt
    )
  }

  blocks <- lapply(unname(index$cells), function(idx) {
    matrix(cell_rows(idx), ncol = length(columns))
  })
  rows <- do.call(rbind, blocks)
  out <- lapply(seq_along(columns), function(j) {
    if (columns[j] %in% c("bin", "n_trials", "n_correct", "n_error")) {
      as.integer(rows[, j])
    } else {
      as.double(rows[, j])
    }
  })
  names(out) <- columns
  n_rows <- vapply(blocks, nrow, integer(1))
  cell_of_row <- rep(seq_along(blocks), times = n_rows)
  keys <- lapply(index$keys, function(key) key[cell_of_row])
  structure(
    c(keys, out),
    class = "data.frame", row.names = seq_len(nrow(rows))
  )
}
