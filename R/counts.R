# The reasons rtprep's own rules give, in the order the count tables put them
# first, with the noun phrase the report uses for each, in the plural and for
# a count of one.
.builtin_reasons <- list(
  too_fast = c("fast trials", "a fast trial"),
  too_slow = c("slow trials", "a slow trial"),
  contaminant = c(
    "trials flagged as contaminants", "a trial flagged as a contaminant"
  )
)

#' Exclusion counts per cell, from the columns of a screen
#'
#' @description
#' How many trials each cell lost, and why, from the two columns of
#' [rt_screen()] that survive `dplyr::mutate()`. After `mutate()` the screen's
#' per-cell fits are gone; `screen_counts()` needs only `.keep` and `.reason`,
#' so it counts without refitting the rule. It is the table behind the
#' sentence "n trials were excluded, k per cell on average" that a methods
#' section owes.
#'
#' @param keep Logical vector without missing values: the `.keep` column of a
#'   screen.
#' @param reason Character vector (or factor) of the same length, `NA` where a
#'   trial carries no reason: the `.reason` column of the same screen.
#' @param .by Optional cells to count within, in any form [rt_screen()]
#'   accepts for `.by` and the length of `keep`. Without it all trials form one
#'   cell and the result has one row and no key column, which is the form
#'   `dplyr::reframe(.by = )` needs.
#' @param reasons Optional character vector of further reasons that always get
#'   a count column, 0 where a cell has none. A reason found in the data gets a
#'   column anyway, but inside `dplyr::reframe(.by = )` each cell is counted on
#'   its own, so a reason that only some cells have, such as `"outliers"` or
#'   `"not_fitted"` from [rule_residual()], would be a column in some cells and
#'   missing in others, and the cells bind with `NA`. Naming the reasons here
#'   gives every cell the same columns: inside `reframe()`, call
#'   `screen_counts(keep, reason, reasons = c("not_fitted", "outliers"))` to get
#'   the same columns in every cell.
#'
#' @return A plain `data.frame`, one row per cell.
#'
#'   **Key columns** come first, only with `.by`: one per component of `.by`,
#'   holding the component's own values in their own type, so that the table
#'   joins back to the data. They are named as in `.by` when it is a data frame
#'   (or `dplyr::pick()`) or a fully named list, `.group` for one unnamed
#'   vector, and `.group1` to `.groupk` for an unnamed or partly named list.
#'   Rows are in sorted key order, factors in level order. Trials with a
#'   missing value in any key form a last row with `NA` in every key column.
#'   Two keys with one name, or a key named like a count column, is an error.
#'
#'   **Count columns**, always in this order:
#'
#'   * `n_trials`: trials the rule saw, those whose reason is not `"missing"`
#'     (integer);
#'   * `n_dropped`: of those, the trials not kept (integer);
#'   * `prop_dropped`: `n_dropped / n_trials`, `NA` when `n_trials` is 0;
#'   * `n_missing`: trials with the reason `"missing"`, the response times and
#'     keys the rule could not use;
#'   * `n_too_fast`, `n_too_slow`, `n_contaminant`: trials with that reason,
#'     present and 0 when none, so that the cells of a `reframe()` bind;
#'   * `n_<reason>`: one further column per other reason found or named in
#'     `reasons`, as a custom rule's, in alphabetical order.
#'
#'   `n_trials`, `n_dropped` and `prop_dropped` have the meaning and the values
#'   of the same columns of [screen_fits()]. `n_trials + n_missing` is the
#'   number of trials the cell was given. Under `policy = "probabilistic"` or a
#'   `threshold` of 1 a trial can be dropped without a reason, so the reason
#'   counts need not add up to `n_dropped`; they never exceed it.
#'
#' @seealso [rt_screen()] for the columns it takes, [screen_fits()] for the
#'   rule's fitted values per cell, [report_screening()] for the table in
#'   prose.
#'
#' @examples
#' scr <- rt_screen(
#'   rt_example$rt, rule_mad(2.5),
#'   .by = rt_example[c("id", "condition")]
#' )
#'
#' # from the columns, as after mutate()
#' counts <- screen_counts(
#'   scr$.keep, scr$.reason,
#'   .by = rt_example[c("id", "condition")]
#' )
#' head(counts)
#'
#' # one row for everything
#' screen_counts(scr$.keep, scr$.reason)
#'
#' # per condition, with the rule's own reasons
#' screen_counts(scr$.keep, scr$.reason, .by = rt_example["condition"])
#'
#' # a reason that this subset does not have, so that cells bind
#' screen_counts(scr$.keep, scr$.reason, reasons = "outliers")
#' @export
screen_counts <- function(keep, reason, .by = NULL, reasons = NULL) {
  .stopif(!is.logical(keep), "'keep' must be a logical vector.")
  .stopif(
    anyNA(keep),
    paste0(
      "'keep' must not contain missing values; it should be the '.keep' ",
      "column of rt_screen()."
    )
  )
  reason_ok <- is.character(reason) || is.factor(reason) ||
    (is.logical(reason) && all(is.na(reason)))
  .stopif(
    !reason_ok,
    "'reason' must be a character vector, the '.reason' column of rt_screen()."
  )
  .stopif(
    length(reason) != length(keep),
    "'reason' must have the same length as 'keep'."
  )
  reason <- as.character(reason)
  .stopif(
    any(keep & !is.na(reason)),
    paste0(
      "Some kept trials carry a reason, so 'keep' and 'reason' do not come ",
      "from the same screen."
    )
  )

  .stopif(
    !is.null(reasons) &&
      (!is.character(reasons) || anyNA(reasons) || !all(nzchar(reasons)) ||
         "missing" %in% reasons),
    paste0(
      "'reasons' must be a character vector of reasons other than ",
      "\"missing\", without missing values."
    )
  )
  builtin <- names(.builtin_reasons)
  custom <- sort(setdiff(
    union(unique(reason[!is.na(reason)]), reasons), c("missing", builtin)
  ))
  taken <- custom[custom %in% c("trials", "dropped")]
  if (length(taken) > 0L) {
    .stop_name_clash(paste0(
      "The reason '", taken[1L], "' would give a column named like a count ",
      "column. Rename the reason."
    ))
  }
  reasons <- c(builtin, custom)
  columns <- c(
    "n_trials", "n_dropped", "prop_dropped", "n_missing",
    paste0("n_", reasons)
  )

  index <- .cell_index(.by, length(keep), columns, ref = "keep")
  tally <- function(idx) {
    k <- keep[idx]
    r <- reason[idx]
    seen <- is.na(r) | r != "missing"
    n_seen <- sum(seen)
    n_drop <- sum(seen & !k)
    c(
      n_seen, n_drop, if (n_seen > 0L) n_drop / n_seen else NA_real_,
      sum(!is.na(r) & r == "missing"),
      vapply(reasons, function(x) sum(!is.na(r) & r == x), numeric(1))
    )
  }
  rows <- matrix(
    vapply(unname(index$cells), tally, numeric(length(columns))),
    ncol = length(columns), byrow = TRUE
  )
  counts <- lapply(seq_along(columns), function(j) {
    if (columns[j] == "prop_dropped") rows[, j] else as.integer(rows[, j])
  })
  names(counts) <- columns
  structure(
    c(index$keys, counts),
    class = "data.frame", row.names = seq_len(nrow(rows))
  )
}
