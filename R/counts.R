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
#'   prose, [screen_score()] to score a screen against known truth.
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
  .stopif(missing(reason), paste0(
    "'reason' is required: pass the '.reason' column of rt_screen(), so that ",
    "a trial without a response time can be told from a flagged one."
  ))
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

#' Score a screen against known truth
#'
#' @description
#' How many contaminants and how many clean trials a screen dropped and kept,
#' and the sensitivity, the specificity and their combination `j`, from the
#' two columns of [rt_screen()] that survive `dplyr::mutate()` and the label
#' that generated data carries. It needs generated data, such as
#' [r_contaminated()] returns, because real data carries no label: the
#' function counts, it does not classify, and it recommends no rule.
#'
#' @details
#' The drop rate stands in the same row as `j` and, in the cell's row, is the
#' one [screen_counts()] reports. Trials without a response time are left out of
#' the counts and reported in `n_missing`. A trial dropped without a
#' classification, such as `"not_fitted"` from [rule_residual()], counts as
#' dropped. Under `policy = "probabilistic"`, `keep` is one random draw, and
#' the scores are that draw's.
#'
#' @param keep Logical vector without missing values: the `.keep` column of a
#'   screen.
#' @param reason Character vector (or factor) of the same length, `NA` where a
#'   trial carries no reason: the `.reason` column of the same screen. It is
#'   needed to tell a trial without a response time, reason `"missing"`, from
#'   a trial the rule dropped.
#' @param truth Logical vector of the same length without missing values,
#'   `TRUE` for a contaminant: the `contaminant` column that
#'   [r_contaminated()] and [r_contaminated_simulation()] return. A numeric
#'   vector of 0 and 1 is accepted, as in [rule_oracle()].
#' @param process Optional character vector (or factor) of the same length
#'   without missing values: the `process` column of the generators, `"clean"`
#'   exactly where `truth` is `FALSE`. With it the result gets a `process`
#'   column and one more row per contaminant process of each cell.
#' @param .by Optional cells to score within, in any form [rt_screen()]
#'   accepts for `.by` and the length of `keep`. Without it all trials form one
#'   cell and the result has no key column, which is the form
#'   `dplyr::reframe(.by = )` needs.
#'
#' @return A plain `data.frame`, one row per cell, or with `process` one row
#'   per cell and one per contaminant process the cell has.
#'
#'   **Key columns** come first, only with `.by`, named and ordered as in
#'   [screen_counts()]: trials with a missing value in any key form a last row
#'   with `NA` in every key column. With `process`, the column `process`
#'   follows. In each cell its first row has `NA` there and scores all
#'   contaminants; the rows after it, in alphabetical order, score one
#'   process each. A process row scores the screen on the cell's clean trials
#'   and the trials of that process: its sensitivity is the process's own, its
#'   specificity is the cell's, because a clean trial belongs to no process. So
#'   `n_trials`, `n_dropped` and `prop_dropped` of a process row describe that
#'   subset, not the cell.
#'
#'   **Columns**, always in this order:
#'
#'   * `n_trials`: trials with a response time, those whose reason is not
#'     `"missing"` (integer);
#'   * `n_dropped`: of those, the trials not kept (integer);
#'   * `prop_dropped`: `n_dropped / n_trials`, `NA` when `n_trials` is 0;
#'   * `n_missing`: trials with the reason `"missing"` (integer);
#'   * `n_contaminants_dropped`, `n_contaminants_kept`: contaminants not kept
#'     and kept (integer);
#'   * `n_clean_dropped`, `n_clean_kept`: clean trials not kept and kept
#'     (integer);
#'   * `sensitivity`: `n_contaminants_dropped / (n_contaminants_dropped +
#'     n_contaminants_kept)`, `NA` without contaminants;
#'   * `specificity`: `n_clean_kept / (n_clean_kept + n_clean_dropped)`, `NA`
#'     without clean trials;
#'   * `j`: `sensitivity + specificity - 1`, `NA` if either is `NA`.
#'
#'   `n_trials`, `n_dropped`, `prop_dropped` and `n_missing` have, in the
#'   cell's row, the meaning and the values of the same columns of
#'   [screen_counts()] on the same screen. The four counts add up to `n_trials`.
#'
#' @seealso [rt_screen()] for the columns it takes, [screen_counts()] for the
#'   exclusion counts without truth, [rule_oracle()] for perfect exclusion,
#'   [r_contaminated()] and [r_contaminated_simulation()] for data that carry
#'   the truth.
#'
#' @examples
#' truth <- rt_example$contaminant
#' by_cell <- rt_example[c("id", "condition")]
#'
#' # perfect exclusion drops every contaminant and nothing else
#' perfect <- rt_screen(rt_example$rt, rule_oracle(truth))
#' screen_score(perfect$.keep, perfect$.reason, truth)
#'
#' # no exclusion keeps everything; the first row, NA, scores all contaminants;
#' # each other row scores one process
#' untouched <- rt_screen(rt_example$rt, rule_none())
#' screen_score(
#'   untouched$.keep, untouched$.reason, truth,
#'   process = rt_example$process
#' )
#'
#' # per participant and condition
#' head(screen_score(perfect$.keep, perfect$.reason, truth, .by = by_cell))
#' @export
screen_score <- function(keep, reason, truth, process = NULL, .by = NULL) {
  .stopif(
    missing(keep),
    "'keep' is required: pass the '.keep' column of rt_screen()."
  )
  .stopif(
    missing(reason),
    paste0(
      "'reason' is required: pass the '.reason' column of rt_screen(), so ",
      "that a trial without a response time can be told from a flagged one."
    )
  )
  .stopif(
    missing(truth),
    paste0(
      "'truth' is required: pass the contaminant column of generated data, ",
      "TRUE for a contaminant."
    )
  )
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
    !is.logical(truth) && !(is.numeric(truth) && all(truth %in% c(0, 1, NA))),
    "'truth' must be a logical vector, or 0 and 1."
  )
  .stopif(
    length(truth) != length(keep),
    "'truth' must have the same length as 'keep'."
  )
  .stopif(anyNA(truth), "'truth' must not contain missing values.")
  truth <- as.logical(truth)
  if (!is.null(process)) {
    process <- as.character(process)
    .stopif(
      length(process) != length(keep) || anyNA(process),
      "'process' must have the same length as 'keep', without missing values."
    )
    .stopif(
      any(truth & process == "clean") || any(!truth & process != "clean"),
      paste0(
        "'process' and 'truth' disagree: a trial is \"clean\" exactly when ",
        "'truth' is FALSE."
      )
    )
  }

  columns <- c(
    "n_trials", "n_dropped", "prop_dropped", "n_missing",
    "n_contaminants_dropped", "n_contaminants_kept",
    "n_clean_dropped", "n_clean_kept", "sensitivity", "specificity", "j"
  )
  index <- .cell_index(
    .by, length(keep), c(columns, if (!is.null(process)) "process"),
    ref = "keep"
  )
  ratio <- function(num, den) if (den > 0L) num / den else NA_real_
  tally <- function(k, r, t) {
    seen <- is.na(r) | r != "missing"
    k <- k[seen]
    t <- t[seen]
    hit <- sum(t & !k)
    sens <- ratio(hit, sum(t))
    spec <- ratio(sum(!t & k), sum(!t))
    c(
      length(k), sum(!k), ratio(sum(!k), length(k)), sum(!seen),
      hit, sum(t & k), sum(!t & !k), sum(!t & k), sens, spec, sens + spec - 1
    )
  }
  per_cell <- lapply(index$cells, function(idx) {
    k <- keep[idx]
    r <- reason[idx]
    t <- truth[idx]
    rows <- list(tally(k, r, t))
    label <- NA_character_
    if (!is.null(process)) {
      p <- process[idx]
      for (name in sort(unique(p[t]))) {
        subset <- !t | p == name
        rows <- c(rows, list(tally(k[subset], r[subset], t[subset])))
        label <- c(label, name)
      }
    }
    list(rows = rows, label = label)
  })
  rows <- unlist(lapply(per_cell, `[[`, "rows"), recursive = FALSE)
  label <- as.character(unlist(lapply(per_cell, `[[`, "label")))
  cell_of_row <- rep(
    seq_along(per_cell), vapply(per_cell, function(x) length(x$label), 1L)
  )
  values <- matrix(
    as.numeric(unlist(rows)), ncol = length(columns), byrow = TRUE
  )
  counts <- lapply(seq_along(columns), function(j) {
    if (j %in% c(3L, 9L, 10L, 11L)) values[, j] else as.integer(values[, j])
  })
  names(counts) <- columns
  keys <- lapply(index$keys, function(key) key[cell_of_row])
  structure(
    c(keys, if (!is.null(process)) list(process = label), counts),
    class = "data.frame", row.names = seq_along(cell_of_row)
  )
}
