# Plots of a screen: the response times of kept and excluded trials per cell,
# with the rule's bounds. A screen holds no response times, so they are passed
# in. plot() draws with base graphics; autoplot() returns a ggplot. Both read
# their panels from .screen_panels().

#' @rdname rtprep_screen
#' @param y,rt For `plot()` and `autoplot()`: the response times the screen was
#'   made from, in seconds, one per row of `x`.
#' @param bounds Draw the rule's lower and upper bound, where it has them, as
#'   dashed vertical lines.
#' @param cells Which cells to draw: `NULL` for all of them, the rows of
#'   `tidy(x)` as integers, or a logical vector with one value per cell.
#' @param max_cells The most cells drawn. With `cells = NULL`, a screen with
#'   more cells than this is drawn as one pooled panel, with a message.
#' @param breaks,bins Number of histogram bins.
#' @param col Two colours, for kept and for excluded trials.
#' @export
plot.rtprep_screen <- function(x, y, bounds = TRUE, cells = NULL,
                               max_cells = 12L, breaks = 30L,
                               col = c("grey70", "#D55E00"), ...) {
  .stopif(
    missing(y),
    paste0(
      "A screen holds no response times. Pass them: plot(x, rt).",
      if (!is.null(list(...)$rt)) {
        " The argument is 'y' and is positional; autoplot() takes 'rt'."
      }
    )
  )
  .check_count(breaks, "breaks")
  .stopif(
    !is.character(col) || length(col) != 2L,
    "'col' must be two colours: kept and excluded."
  )
  panels <- .screen_panels(x, y, "plot", bounds, cells, max_cells)
  n_col <- ceiling(sqrt(length(panels)))
  n_row <- ceiling(length(panels) / n_col)
  old <- graphics::par(mfrow = c(n_row, n_col), mar = c(4, 4, 2.5, 1))
  on.exit(graphics::par(old), add = TRUE)
  for (panel in panels) {
    .draw_panel(panel, breaks, col)
  }
  invisible(x)
}

#' @rdname rtprep_screen
#' @exportS3Method ggplot2::autoplot
autoplot.rtprep_screen <- function(object, rt, bounds = TRUE, cells = NULL,
                                   max_cells = 12L, bins = 30L, ...) {
  .stopif(
    missing(rt),
    "A screen holds no response times. Pass them: autoplot(x, rt)."
  )
  .check_count(bins, "bins")
  .stopif(
    !requireNamespace("ggplot2", quietly = TRUE),
    "The 'ggplot2' package is needed for autoplot()."
  )
  panels <- .screen_panels(object, rt, "autoplot", bounds, cells, max_cells)
  titles <- vapply(panels, function(p) p$title, character(1))
  status <- c("kept", "excluded")
  dat <- data.frame(
    rt = unlist(lapply(panels, function(p) p$rt)),
    status = factor(
      unlist(lapply(panels, function(p) status[1L + p$excluded])),
      levels = status
    ),
    cell = factor(
      rep(titles, vapply(panels, function(p) length(p$rt), integer(1))),
      levels = titles
    )
  )
  if (is.null(dat$rt)) {
    dat <- data.frame(
      rt = numeric(0), status = factor(character(0), levels = status),
      cell = factor(character(0), levels = titles)
    )
  }
  edges <- data.frame(
    cell = factor(
      rep(titles, vapply(panels, function(p) length(p$bounds), integer(1))),
      levels = titles
    ),
    bound = unlist(lapply(panels, function(p) p$bounds))
  )

  out <- ggplot2::ggplot(dat, ggplot2::aes(x = rt, fill = status)) +
    ggplot2::geom_histogram(bins = bins) +
    ggplot2::labs(x = "response time (s)", y = "trials", fill = NULL)
  # faceting by a variable with no values cannot be built, so a screen with
  # nothing to draw is one empty panel titled with its cell
  out <- if (nrow(dat) > 0L) {
    out + ggplot2::facet_wrap(ggplot2::vars(cell)) +
      ggplot2::scale_fill_manual(
        values = c(kept = "grey70", excluded = "#D55E00"), drop = FALSE
      )
  } else {
    out + ggplot2::labs(title = paste(titles, collapse = "; "))
  }
  if (bounds && nrow(edges) > 0L) {
    out <- out + ggplot2::geom_vline(
      data = edges, mapping = ggplot2::aes(xintercept = bound),
      linetype = "dashed", inherit.aes = FALSE
    )
  }
  out
}

#' @rdname screen_compare
#' @exportS3Method ggplot2::autoplot
autoplot.rtprep_comparison <- function(object, ...) {
  .stopif(
    !requireNamespace("ggplot2", quietly = TRUE),
    "The 'ggplot2' package is needed for autoplot()."
  )
  drop_rate <- colMeans(!object$keep)
  rule <- colnames(object$keep)
  dat <- data.frame(
    rule = factor(rule, levels = rule[order(drop_rate)]),
    drop_rate = unname(drop_rate)
  )
  ggplot2::ggplot(dat, ggplot2::aes(x = rule, y = drop_rate)) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::labs(x = NULL, y = "proportion of trials dropped")
}

# Split a screen into the panels both plots draw: per panel its title, the
# response times and which of them were excluded, and the bounds. Trials the
# rule never saw (reason "missing") or with a non-finite response time are in
# no panel.
.screen_panels <- function(x, rt, method, bounds, cells, max_cells) {
  .stopif(
    !is.numeric(rt) || length(rt) != nrow(x),
    paste0(
      "'rt' must be a numeric vector with one value per row of the screen ",
      "(n = ", nrow(x), ")."
    )
  )
  .check_count(max_cells, "max_cells")
  .check_current_screen(x, method)
  fits <- attr(x, "fits")
  id <- attr(x, "group_id")
  keys <- attr(x, "group_keys")
  n_cells <- nrow(fits)
  drawn <- is.finite(rt) & (is.na(x$.reason) | x$.reason != "missing")
  excluded <- !x$.keep

  make <- function(title, idx, row = NULL) {
    list(
      title = title, rt = rt[idx], excluded = excluded[idx],
      bounds = if (bounds && !is.null(row)) {
        .panel_bounds(fits[row, , drop = FALSE])
      }
    )
  }
  titles <- if (is.null(keys)) {
    rep("all trials", n_cells)
  } else {
    parts <- Map(
      function(nm, col) paste0(nm, " = ", as.character(col)),
      names(keys), keys
    )
    do.call(paste, c(parts, sep = ", "))
  }

  if (is.null(id)) {
    message(
      "The screen does not say which trial is in which cell, so it is drawn ",
      "as one pooled panel without bounds."
    )
    return(list(make("all trials", which(drawn))))
  }
  if (is.null(cells) && n_cells > max_cells) {
    message(
      "The screen has ", n_cells, " cells, more than max_cells = ", max_cells,
      ", so all trials are drawn in one pooled panel without bounds. Choose ",
      "cells with 'cells'."
    )
    return(list(make("all trials", which(drawn))))
  }
  if (is.null(cells)) {
    cells <- seq_len(n_cells)
  } else if (is.logical(cells)) {
    .stopif(
      length(cells) != n_cells || anyNA(cells),
      paste0(
        "'cells' as a logical vector needs one value per cell (it has ",
        n_cells, " cells)."
      )
    )
    cells <- which(cells)
  }
  .stopif(
    !is.numeric(cells) || anyNA(cells) || length(cells) == 0L ||
      length(cells) > max_cells ||
      any(cells < 1 | cells > n_cells | cells != round(cells)) ||
      anyDuplicated(cells) > 0L,
    paste0(
      "'cells' must name at most ", max_cells, " cells of the screen (it has ",
      n_cells, ")."
    )
  )
  cells <- as.integer(cells)
  lapply(cells, function(k) make(titles[k], which(drawn & id %in% k), k))
}

# The finite bounds a rule reported for one cell: `lower` and `upper`, and a
# composite's `r<k>_lower` and `r<k>_upper`. The mixture's `bound_lower` is a
# parameter of the model, not a threshold, and is not matched.
.panel_bounds <- function(fit_row) {
  hit <- grepl("^(r[0-9]+_)?(lower|upper)$", names(fit_row))
  values <- unlist(fit_row[hit], use.names = FALSE)
  if (!is.numeric(values)) {
    return(numeric(0))
  }
  values[is.finite(values)]
}

.draw_panel <- function(panel, breaks, col) {
  rt <- panel$rt
  bounds <- panel$bounds
  if (length(rt) == 0L) {
    graphics::plot(
      NA,
      xlim = c(0, 1), ylim = c(0, 1), xlab = "response time (s)",
      ylab = "trials", main = panel$title
    )
    return(invisible())
  }
  lo <- min(rt)
  hi <- max(rt)
  if (lo == hi) {
    lo <- lo - 0.05
    hi <- hi + 0.05
  }
  edges <- seq(lo, hi, length.out = breaks + 1L)
  count <- function(v) {
    tabulate(
      findInterval(v, edges, rightmost.closed = TRUE, all.inside = TRUE),
      nbins = breaks
    )
  }
  n_kept <- count(rt[!panel$excluded])
  n_out <- count(rt[panel$excluded])
  graphics::plot(
    NA,
    xlim = range(c(lo, hi, bounds)), ylim = c(0, max(1, n_kept + n_out)),
    xlab = "response time (s)", ylab = "trials", main = panel$title
  )
  left <- edges[-length(edges)]
  right <- edges[-1L]
  graphics::rect(left, 0, right, n_kept, col = col[1L], border = "white")
  graphics::rect(
    left, n_kept, right, n_kept + n_out,
    col = col[2L], border = "white"
  )
  if (length(bounds) > 0L) {
    graphics::abline(v = bounds, lty = 2L)
  }
  graphics::legend(
    "topright",
    legend = c(
      paste0("kept (", sum(!panel$excluded), ")"),
      paste0("excluded (", sum(panel$excluded), ")")
    ),
    fill = col, bty = "n", cex = 0.8
  )
  invisible()
}

# aes() names in autoplot(), which ggplot2 evaluates in the data
utils::globalVariables(c("rt", "status", "cell", "bound", "rule", "drop_rate"))
