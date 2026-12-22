# Base R methods for the objects rtprep returns: plain data frames for the
# comparison and the report, a classed summary for the screen. None needs a
# package beyond base. Documented on the pages of the classes they serve.

#' @rdname screen_compare
#' @export
as.data.frame.rtprep_comparison <- function(x, row.names = NULL,
                                            optional = FALSE, ...) {
  labels <- colnames(x$keep)
  n <- nrow(x$keep)
  out <- data.frame(
    .trial = rep(seq_len(n), length(labels)),
    .rule = rep(labels, each = n),
    .keep = as.vector(x$keep),
    .prob = as.vector(x$prob),
    .reason = as.vector(x$reason),
    stringsAsFactors = FALSE
  )
  out
}

#' @rdname rtprep_report
#' @export
as.data.frame.rtprep_report <- function(x, row.names = NULL, optional = FALSE,
                                        ...) {
  if (!is.null(x$n_participants)) {
    scalars <- c(
      "n_participants", "n_participants_excluded",
      "prop_participants_excluded", "n_participants_kept", "n_overlap",
      "n_trials", "n_trials_excluded", "n_missing_id"
    )
    scalars <- scalars[scalars %in% names(x)]
    return(as.data.frame(x[scalars], stringsAsFactors = FALSE))
  }
  .stopif(
    is.null(x$n_trials) || is.null(x$n_excluded),
    "This report has no elements to tabulate."
  )
  reasons <- x$reasons
  if (length(reasons) > 0L) {
    reasons <- reasons[order(names(reasons))]
  }
  out <- data.frame(
    rule = x$rule_label %||% NA_character_,
    n_trials = as.integer(x$n_trials),
    n_missing = as.integer(x$n_missing),
    n_screened = as.integer(x$n_screened),
    n_excluded = as.integer(x$n_excluded),
    prop_excluded = x$prop_excluded,
    stringsAsFactors = FALSE
  )
  for (reason in names(reasons)) {
    out[[paste0("n_", reason)]] <- as.integer(reasons[[reason]])
  }
  out$n_cells <- as.integer(x$cells$n)
  out$prop_dropped_min <- x$cells$min
  out$prop_dropped_max <- x$cells$max
  # the participant numbers the paragraph quotes, when it quotes them; the final
  # trial count is NA when the paragraph could not count trials
  if (!is.null(x$participants)) {
    out$n_participants <- as.integer(x$participants$n %||% NA)
    if (!is.null(x$participants$n_excluded)) {
      out$n_participants_excluded <- as.integer(x$participants$n_excluded)
    }
  }
  if (!is.null(x$final)) {
    out$n_participants_kept <- as.integer(x$final$n_participants %||% NA)
    out$n_trials_final <- as.integer(x$final$n_trials %||% NA)
  }
  out
}

#' @rdname rtprep_screen
#' @export
summary.rtprep_screen <- function(object, ...) {
  .check_current_screen(object, "summary")
  overall <- .screen_glance(object)
  reason <- object$.reason[!is.na(object$.reason)]
  found <- sort(unique(reason))
  n <- vapply(found, function(r) sum(reason == r), integer(1))
  found <- found[order(-n, found)]
  n <- unname(n[found])
  reasons <- data.frame(
    reason = found,
    n = n,
    prop = ifelse(found == "missing", NA_real_, n / overall$n_trials),
    stringsAsFactors = FALSE
  )
  fits <- attr(object, "fits")
  structure(
    list(overall = overall, reasons = reasons),
    cell_range = if (!is.null(attr(object, "group_id")) && nrow(fits) > 1L) {
      range(fits$prop_dropped, na.rm = TRUE)
    },
    class = "summary.rtprep_screen"
  )
}

#' @rdname rtprep_screen
#' @export
print.summary.rtprep_screen <- function(x, ...) {
  o <- x$overall
  cat("<rtprep screen summary> ", o$rule, "\n", sep = "")
  cat(sprintf(
    "  %d trials seen by the rule, %d excluded (%.1f%%), %d missing\n",
    o$n_trials, o$n_dropped, 100 * o$prop_dropped, o$n_missing
  ))
  if (nrow(x$reasons) > 0L) {
    cat("\nReasons\n")
    print(x$reasons, row.names = FALSE)
  }
  spread <- attr(x, "cell_range")
  if (!is.null(spread)) {
    cat(sprintf(
      "\nProportion dropped per cell (%d cells): %.1f%% to %.1f%%\n",
      o$n_cells, 100 * spread[1], 100 * spread[2]
    ))
  }
  invisible(x)
}

# The four columns every screen carries. Shared by the data-frame method of
# report_screening() and the check of a screen that kept its class after a verb
# such as rename() took one away.
.check_screen_columns <- function(x) {
  missing_cols <- setdiff(c(".keep", ".prob", ".rule", ".reason"), names(x))
  .stopif(
    length(missing_cols) > 0L,
    paste0(
      "'x' is missing the screening column", if (length(missing_cols) > 1L) "s",
      " ", paste0("'", missing_cols, "'", collapse = ", "),
      ". It should be a result of rt_screen(), or a data frame those columns ",
      "were added to."
    )
  )
  invisible(x)
}

# A screen's per-cell table, cell index or counts must still describe its
# rows; dplyr's row verbs and `[` keep the class and can leave them behind.
# Compared against the columns themselves, so it does not rely on which
# attributes a verb drops.
.check_current_screen <- function(x, method) {
  .check_screen_columns(x)
  fits <- attr(x, "fits")
  id <- attr(x, "group_id")
  keys <- attr(x, "group_keys")
  seen <- is.na(x$.reason) | x$.reason != "missing"
  stale <- is.null(fits) ||
    !all(c("n_trials", "n_dropped") %in% names(fits)) ||
    sum(fits$n_trials) != sum(seen) ||
    sum(fits$n_dropped) != sum(!x$.keep & seen) ||
    (!is.null(id) && length(id) != nrow(x)) ||
    (!is.null(keys) && nrow(keys) != nrow(fits))
  .stopif(
    stale,
    paste0(
      "This screen lost its per-group diagnostics to row subsetting or to a ",
      "column added with mutate(), or its rows changed after screening (as when ",
      "screens are joined with bind_rows()), so the counts would describe rows ",
      "that are no longer here. Use ", method, "() on the screen before ",
      "filtering it or adding columns, and on each screen before combining ",
      "them."
    )
  )
  invisible(x)
}

# One row for a whole screen. Shared by glance() and summary(), so the two
# cannot disagree.
.screen_glance <- function(x) {
  counts <- screen_counts(x$.keep, x$.reason)
  rule <- if (nrow(x) > 0L) x$.rule[1L] else NA_character_
  cbind(
    data.frame(rule = rule, stringsAsFactors = FALSE),
    counts,
    n_cells = nrow(attr(x, "fits"))
  )
}
