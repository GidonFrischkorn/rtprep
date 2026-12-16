# tidy() and glance() for the objects rtprep returns, registered on the
# generics package (broom re-exports both). A screen is a data frame, so
# without these broom's deprecated data-frame tidier answers instead.

#' @exportS3Method generics::tidy
#' @rdname rtprep_screen
tidy.rtprep_screen <- function(x, ...) {
  .check_current_screen(x, "tidy")
  fits <- attr(x, "fits")
  keys <- attr(x, "group_keys")
  indexed <- !is.null(attr(x, "group_id"))
  rest <- fits[setdiff(names(fits), ".group")]
  if (!indexed) {
    # made before the cell index existed, or its rows were reordered: the fits
    # table is all there is, with its cell labels
    return(as.data.frame(fits))
  }
  if (is.null(keys)) {
    return(as.data.frame(rest))
  }
  clash <- intersect(names(keys), names(rest))
  .stopif(
    length(clash) > 0L,
    paste0(
      "A grouping column is named like a column of the per-cell table (",
      paste(clash, collapse = ", "), "). Rename it in '.by'."
    )
  )
  out <- c(as.list(keys), as.list(rest))
  structure(out, class = "data.frame", row.names = seq_len(nrow(fits)))
}

#' @exportS3Method generics::glance
#' @rdname rtprep_screen
glance.rtprep_screen <- function(x, ...) {
  .check_current_screen(x, "glance")
  .screen_glance(x)
}

#' @exportS3Method generics::tidy
#' @rdname screen_compare
#' @param what For `tidy()`: `"rules"` (the default) for one row per rule,
#'   `"cells"` for the drop rates per rule and cell, or `"agreement"` for the
#'   pairwise agreement.
tidy.rtprep_comparison <- function(x, what = c("rules", "cells", "agreement"),
                                   ...) {
  what <- match.arg(what)
  if (what == "cells") {
    return(x$drops)
  }
  if (what == "agreement") {
    return(x$agreement)
  }
  labels <- colnames(x$keep)
  rows <- lapply(seq_along(labels), function(i) {
    screen_counts(x$keep[, i], x$reason[, i])
  })
  fixed <- c("n_trials", "n_dropped", "prop_dropped", "n_missing")
  reason_cols <- setdiff(unique(unlist(lapply(rows, names))), fixed)
  builtin <- paste0("n_", c("too_fast", "too_slow", "contaminant"))
  reason_cols <- c(builtin, sort(setdiff(reason_cols, builtin)))
  columns <- c(fixed, reason_cols)
  rows <- lapply(rows, function(r) {
    for (col in setdiff(columns, names(r))) r[[col]] <- 0L
    r[columns]
  })
  cbind(
    data.frame(.rule = labels, stringsAsFactors = FALSE),
    do.call(rbind, rows)
  )
}

#' @exportS3Method generics::tidy
#' @rdname screen_participants
tidy.rtprep_participants <- function(x, ...) {
  as.data.frame(x)
}

#' @exportS3Method generics::glance
#' @rdname screen_participants
glance.rtprep_participants <- function(x, ...) {
  failed <- .participant_failed(x)
  n <- nrow(x)
  kept <- sum(x$.keep)
  out <- data.frame(
    n_participants = n, n_kept = kept, n_excluded = n - kept,
    prop_excluded = if (n > 0L) (n - kept) / n else NA_real_
  )
  for (name in names(failed)) {
    out[[paste0("n_failed_", name)]] <- failed[[name]]
  }
  out
}
