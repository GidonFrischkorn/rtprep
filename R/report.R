# report_screening(): the Methods paragraph a screen owes a reader.
#
# Everything the paragraph states is derived from the screen itself, which is
# the point. A number typed into a manuscript by hand goes stale the moment the
# rule above it is edited, and nothing catches it; a number read out of the
# object cannot.

#' Report a screening procedure in prose
#'
#' @description
#' Turns a screen into a paragraph that can go into a Methods section: which
#' rule at which setting, the grouping the criterion was computed within, how
#' much it removed in total and per cell, what it caught, whether it read
#' accuracy, the keep policy, and the references for the criteria used.
#'
#' Every number and every description is derived from the screen, so editing the
#' rule and forgetting to edit the paragraph is not a way to publish a wrong
#' Methods section.
#'
#' @details
#' The counts separate what the rule excluded from what was never screened.
#' Trials with a missing response time, a missing grouping key, or (for a rule
#' that reads accuracy) a missing response, come back with `.keep = FALSE` and
#' `.reason = "missing"`, so `sum(!.keep)` overstates the rule's work. The
#' percentages quoted for the rule are out of the trials it actually saw, and
#' the missing trials get their own sentence.
#'
#' @section Which object to pass:
#' `rt_screen()` attaches the rule and the grouping to its result, so
#' `report_screening(scr)` needs nothing else. Inside
#' `dplyr::mutate(rt_screen(rt, rule), .by = ...)` the four columns are spliced
#' into the data frame and the attributes are lost, so the data frame method
#' asks for the `rule` back and for `groups`, the names of the grouping
#' columns. It recomputes the per-cell counts from `.keep` and those columns,
#' which needs no refitting and gives the same answer.
#'
#' @section What it does not claim:
#' The reference list names the sources for the criteria used and the standard
#' caveats on them, which are not the same thing: `rule_sd()` cites Miller
#' (1991) on sample-size bias, and `rule_mad()` also cites Leys et al. (2013),
#' whose argument is that the mean and standard deviation are the wrong choice.
#' Read the sentence as a pointer to the literature, not as an endorsement.
#' `toBibtex()` on the result gives the entries.
#'
#' For a screen with [rule_residual()] the paragraph names the model's family,
#' class and formula, the number of trials it was fitted to and the criterion,
#' and says how many of the trials the rule saw had a residual. It does not
#' say that the model was refitted afterwards, that the residuals were
#' inspected before screening, or whether the model read accuracy, and it
#' cites no article for the procedure: none of these is something the screen
#' knows.
#'
#' @param x A screening result from [rt_screen()], a data frame carrying its
#'   four columns, or the table from [screen_participants()], which has its own
#'   sentences with their counts; of the arguments below it takes `max_words`.
#' @param rule The rule that produced the screen. Optional for an
#'   [rt_screen()] result, which carries it; required for a data frame, where
#'   it cannot be recovered.
#' @param groups Character vector naming the grouping variables, for the
#'   sentence that says what the criterion was computed within. Optional for an
#'   [rt_screen()] result when `.by` was a data frame or a named list, which
#'   supplies them. For a data frame these must be columns of `x`, since their
#'   values are needed to rebuild the cells.
#' @param policy,threshold The exclusion policy the screen was run under. Read
#'   from the object where it carries them; pass them for a data frame if they
#'   were not left at the defaults.
#' @param max_words A guard on the length of the paragraph. Optional clauses
#'   are dropped, lowest priority first, rather than any sentence being
#'   truncated.
#' @param ... Ignored.
#'
#' @return An object of class `rtprep_report`: a list whose `text` element is
#'   the paragraph, carrying alongside it every number the paragraph quotes
#'   (`n_trials`, `n_missing`, `n_screened`, `n_excluded`, `prop_excluded`,
#'   `reasons`, `cells`, `words`), the `fits` table it read them from, the rule,
#'   the reference keys and their `bibliography`, and any `notes`.
#'
#'   `cells` is one row, `n` (cells), `fitted` (cells with trials) and the
#'   `min` and `max` of the per-cell proportion dropped: the spread, not a
#'   table. The per-cell table the spread came from is `fits`, one row per cell
#'   with the rule's fitted values, and `counts` is the [screen_counts()] table
#'   of the same cells: key columns first, then trials, drops and one count per
#'   reason. With `groups` the key columns carry those names. `counts` is
#'   `NULL`, with a note, for a screen that predates the cell index or whose
#'   rows were changed after screening: the index is dropped by `[` with rows,
#'   by [as.data.frame()] and by dplyr's row verbs. A join that keeps the
#'   attributes is caught when it changes the trials or drops of any cell,
#'   which is compared with `fits`; a change that keeps every per-cell count
#'   (for example swapping two rows of different cells that have the same
#'   decision) is not detected, so report a screen before changing its rows.
#'   `counts` is also `NULL`, with a note, when a grouping column or a reason is
#'   named like one of its count columns.
#'
#'   For the table of [screen_participants()] the numbers are
#'   `n_participants`, `n_participants_excluded`, `prop_participants_excluded`,
#'   `n_participants_kept`, `criteria` (one row per criterion with
#'   `n_evaluated`, `n_failed` and `n_failed_only`), `n_overlap` (participants
#'   failing more than one criterion), `n_trials`, `n_trials_excluded` (all
#'   trials of excluded participants) and `n_missing_id`. Nothing is cited, so
#'   `references` is empty.
#'
#' @section With the report package:
#' `report::report()` has methods for a screen, a report and a participants
#' table. They return the same paragraph as `report_screening()`, as the
#' object the `report` package prints: `as.character()` gives the text, and
#' the one-line summary (`91 of 800 trials excluded (11.4%)`) and the counts
#' table are attributes. `max_words` and `groups` pass through `...`; the
#' arguments of `report()` that other methods take are ignored, the
#' bibliography is not attached (`toBibtex()` of `report_screening()`'s value
#' gives it), and `report::report_text()` and `report::report_table()` are not
#' extended. These methods work on the object `rt_screen()` returns when it is
#' called on vectors; inside `mutate()` the class is gone, so count with
#' [screen_counts()] there, or call `report_screening()` with the rule.
#'
#' @seealso [rt_screen()] for the screen, [screen_fits()] for the per-cell table
#'   the counts come from, and [rtprep_report] for the print and BibTeX methods.
#'
#' @examples
#' scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = rt_example$id)
#' report_screening(scr, groups = "participant")
#'
#' if (requireNamespace("report", quietly = TRUE)) {
#'   report::report(scr)
#' }
#'
#' # every number in the paragraph, for a sentence written by hand
#' rep <- report_screening(scr)
#' rep$n_excluded
#' rep$cells
#'
#' @export
report_screening <- function(x, ...) UseMethod("report_screening")

#' @rdname report_screening
#' @export
# nolint start: object_length_linter.
report_screening.rtprep_screen <- function(x, rule = NULL, groups = NULL,
                                           max_words = 300L, ...) {
  fits <- attr(x, "fits")
  # rt_screen() always attaches a fits table, so a missing one means this came
  # out of row subsetting. Reporting anyway would quote counts for rows that
  # are gone and silently lose the per-cell spread, in prose someone pastes
  # into a manuscript. A warning would not survive into the document.
  .stopif(
    is.null(fits),
    paste0(
      "This screen lost its per-group diagnostics to row subsetting, so the ",
      "counts would describe rows that are no longer here. Report the screen ",
      "and filter afterwards: report_screening(scr), then scr[scr$.keep, ]."
    )
  )

  rule <- rule %||% attr(x, "rule")
  .stopif(
    is.null(rule),
    paste0(
      "This screen does not carry its rule, so it cannot be described. Pass ",
      "the rule object that produced it as 'rule'."
    )
  )
  groups <- .resolve_groups(groups, attr(x, "group_names"), nrow(fits))

  # a screen from 0.1.0, or one whose rows dplyr has since reordered or
  # filtered, no longer says which trial is in which cell
  cell_id <- attr(x, "group_id")
  indexed <- !is.null(cell_id) && length(cell_id) == nrow(x)
  built <- list(counts = NULL, note = NULL)
  if (indexed) {
    keys <- attr(x, "group_keys")
    if (!is.null(keys) && !is.null(groups)) names(keys) <- groups
    built <- .report_counts(
      x$.keep, x$.reason,
      if (is.null(keys)) NULL else keys[cell_id, , drop = FALSE],
      fits = fits
    )
  }
  counts <- built$counts

  rep <- .report_core(
    rule = rule, keep = x$.keep, reason = x$.reason, fits = fits,
    prob = x$.prob, groups = groups,
    policy = attr(x, "policy") %||% "threshold",
    threshold = attr(x, "threshold") %||% 0.5,
    max_words = max_words, staged = TRUE
  )
  rep["counts"] <- list(counts)
  if (!indexed) {
    rep$notes <- c(rep$notes, paste0(
      "The screen does not say which trial is in which cell (it predates the ",
      "cell index, or its rows were changed after screening), so 'counts' is ",
      "NULL."
    ))
  }
  rep$notes <- c(rep$notes, built$note)
  rep
}

#' @rdname report_screening
#' @export
report_screening.data.frame <- function(x, rule, groups = NULL,
                                        policy = c(
                                          "threshold", "probabilistic"
                                        ),
                                        threshold = 0.5,
                                        max_words = 300L, ...) {
  needed <- c(".keep", ".prob", ".rule", ".reason")
  missing_cols <- setdiff(needed, names(x))
  .stopif(
    length(missing_cols) > 0L,
    paste0(
      "'x' is missing the screening column", if (length(missing_cols) > 1L) "s",
      " ", paste0("'", missing_cols, "'", collapse = ", "),
      ". It should be a result of rt_screen(), or a data frame those columns ",
      "were added to."
    )
  )
  # The label in .rule is not the rule: parsing it back into an object would be
  # a second implementation of every constructor, wrong the moment one changes.
  .stopif(
    missing(rule) || is.null(rule),
    paste0(
      "'rule' cannot be recovered from a data frame, whose attributes ",
      "dplyr::mutate() has stripped. Pass the same rule object you passed to ",
      "rt_screen()."
    )
  )
  .stopif(
    !inherits(rule, "rtprep_rule"),
    "'rule' must be a rule object, e.g. from rule_sd()."
  )
  policy <- match.arg(policy)
  .check_scalar(threshold, "threshold", lower = 0, upper = 1)

  if (!is.null(groups)) {
    .check_groups(groups)
    absent <- setdiff(groups, names(x))
    .stopif(
      length(absent) > 0L,
      paste0(
        "'groups' names ", paste0("'", absent, "'", collapse = ", "),
        ", which ", if (length(absent) > 1L) "are" else "is",
        " not a column of 'x'."
      )
    )
  }

  # The cells are rebuilt through the same helpers rt_screen() uses, so they are
  # the same cells in the same order, separator guard included. Nothing is
  # refitted: a per-cell drop rate needs only .keep and the grouping columns.
  key <- .group_key(if (is.null(groups)) NULL else x[groups], nrow(x))
  observed <- is.na(x$.reason) | x$.reason != "missing"
  idx_by_group <- .split_by_id(
    which(observed), key$id[observed], length(key$labels)
  )
  fits <- .assemble_fits(
    key$labels, idx_by_group, x$.keep, vector("list", length(key$labels))
  )

  rep <- .report_core(
    rule = rule, keep = x$.keep, reason = x$.reason, fits = fits,
    prob = x$.prob, groups = .resolve_groups(groups, key$names, nrow(fits)),
    policy = policy, threshold = threshold,
    max_words = max_words,
    # the r1_n_flagged columns do not survive mutate(), so a staged rule cannot
    # report its per-stage counts here
    staged = FALSE
  )
  built <- .report_counts(
    x$.keep, x$.reason, if (is.null(groups)) NULL else x[groups]
  )
  rep["counts"] <- list(built$counts)
  rep$notes <- c(rep$notes, built$note)
  rep
}

# The per-cell table of a report. A report must not fail because of it: a key
# or a reason named like a count column is an error in screen_counts() but was
# a valid screen before the table existed, so it gives NULL and a note. Any
# other error is passed on in the note rather than explained as a name clash.
# With the fits of a screen, the table must also agree with them cell by cell,
# matched by key and not by position; an index that disagrees (rows replaced by
# a join that kept their number) describes other trials.
.report_counts <- function(keep, reason, by, fits = NULL) {
  failure <- NULL
  counts <- tryCatch(screen_counts(keep, reason, .by = by),
    rtprep_name_clash = function(e) {
      failure <<- paste0(
        "'counts' is NULL because a grouping column or a reason is named ",
        "like one of its count columns (n_trials, n_dropped, prop_dropped, ",
        "n_missing, n_<reason>), or two grouping columns share a name."
      )
      NULL
    },
    error = function(e) {
      failure <<- paste0(
        "'counts' is NULL because screen_counts() failed: ",
        conditionMessage(e)
      )
      NULL
    }
  )
  if (is.null(counts)) {
    return(list(counts = NULL, note = failure))
  }
  if (!is.null(fits) && !.counts_match_fits(counts, fits)) {
    return(list(counts = NULL, note = paste0(
      "The cell index does not agree with the screen's per-cell counts, so ",
      "the rows were changed after screening and 'counts' is NULL."
    )))
  }
  list(counts = counts, note = NULL)
}

# The counts and the fits describe the same cells when, taken as a set of
# (label, trials, drops), they are equal: the order of the two tables does not
# matter, and a cell on one side only, or a different tally, is a mismatch.
# The cell of trials with a missing key is the one extra row allowed in the
# counts, and only while it holds no trial a rule saw. Labels may collide (the
# fits join key values with "."), so cells are compared as sorted tuples and
# not looked up by label. Anything unexpected is a mismatch, not an error.
.counts_match_fits <- function(counts, fits) {
  tuple <- function(label, n_trials, n_dropped) {
    sort(paste(label, as.integer(n_trials), as.integer(n_dropped), sep = "\r"))
  }
  same_cells <- function() {
    n_keys <- match("n_trials", names(counts)) - 1L
    if (n_keys == 0L) {
      one_cell <- nrow(counts) == 1L && nrow(fits) == 1L
      return(one_cell && isTRUE(
        counts$n_trials == fits$n_trials && counts$n_dropped == fits$n_dropped
      ))
    }
    keys <- counts[seq_len(n_keys)]
    unkeyed <- !stats::complete.cases(keys)
    nothing_seen <- all(counts$n_trials[unkeyed] == 0L) &&
      all(counts$n_dropped[unkeyed] == 0L)
    seen <- counts[!unkeyed, , drop = FALSE]
    grouping <- .group_key(keys[!unkeyed, , drop = FALSE], nrow(seen))
    nothing_seen && identical(
      tuple(grouping$labels[grouping$id], seen$n_trials, seen$n_dropped),
      tuple(fits$.group, fits$n_trials, fits$n_dropped)
    )
  }
  tryCatch(same_cells(), error = function(e) FALSE)
}

# nolint end

.check_groups <- function(groups) {
  .stopif(
    !is.character(groups) || anyNA(groups) || !all(nzchar(groups)),
    "'groups' must be a character vector of column names."
  )
}

.resolve_groups <- function(groups, stored, n_cells) {
  if (!is.null(groups)) {
    .check_groups(groups)
    if (!is.null(stored) && length(stored) != length(groups)) {
      stop(
        "'groups' names ", length(groups), " variable",
        if (length(groups) != 1L) "s", ", but the screen was grouped by ",
        length(stored), ".",
        call. = FALSE
      )
    }
    return(groups)
  }
  if (is.null(stored) || anyNA(stored)) NULL else stored
}

.report_core <- function(rule, keep, reason, fits, prob, groups,
                         policy, threshold, max_words, staged) {
  .check_count(max_words, "max_words")
  rule <- .refresh_rule(rule)
  # a residual rule describes one model and the trials it was built for; with
  # another screen's trials it would be reported as that screen's
  for (r in .residual_leaves(rule)) {
    .stopif(
      length(r$z) != length(keep),
      paste0(
        "This rule carries values for ", length(r$z), " trials but the ",
        "screen has ", length(keep), ". It is not the rule the screen was ",
        "made with."
      )
    )
  }
  # The decomposition the paragraph depends on. n_excluded and n_screened equal
  # sum(fits$n_dropped) and sum(fits$n_trials) by construction, so the prose and
  # screen_fits() cannot disagree.
  n_total <- length(keep)
  n_missing <- sum(!is.na(reason) & reason == "missing")
  n_screened <- n_total - n_missing
  n_excluded <- sum(!keep) - n_missing

  flagged <- reason[!is.na(reason) & reason != "missing"]
  ok <- !is.na(fits$prop_dropped)
  num <- list(
    n_total = n_total, n_missing = n_missing, n_screened = n_screened,
    n_excluded = n_excluded,
    prop_excluded = if (n_screened > 0L) n_excluded / n_screened else NA_real_,
    reasons = if (length(flagged) > 0L) {
      sort(table(flagged), decreasing = TRUE)
    } else {
      integer()
    },
    cells = data.frame(
      n = nrow(fits),
      fitted = sum(ok),
      min = if (any(ok)) min(fits$prop_dropped[ok]) else NA_real_,
      max = if (any(ok)) max(fits$prop_dropped[ok]) else NA_real_
    )
  )
  notes <- character()

  if (.rule_depth(rule) >= 3L) {
    notes <- c(notes, paste0(
      "The rule nests more than two levels deep, so the innermost ",
      "combination is named by its label rather than described. ",
      "See ?rules_compose."
    ))
  }
  leaves <- .leaf_rules(rule)
  unworded <- vapply(leaves, function(r) is.null(attr(r, "phrase")), NA)
  cited <- vapply(leaves, function(r) !is.null(attr(r, "references")), NA)
  if (any(unworded & !cited)) {
    notes <- c(notes, paste0(
      "One rule in this screen is not from rtprep's own roster, so it is ",
      "named by its label and carries no reference."
    ))
  }
  if (any(unworded & cited)) {
    notes <- c(notes, paste0(
      "One rule in this screen has no wording of its own, so it is named by ",
      "its label."
    ))
  }
  if (!staged && inherits(rule, "rtprep_rule_then")) {
    notes <- c(notes, paste0(
      "Per-stage counts are not available from a data frame, because the ",
      "fits table does not survive dplyr::mutate(). Call screen_fits() for ",
      "them."
    ))
  }
  if (!staged && length(.residual_leaves(rule)) > 0L) {
    notes <- c(notes, paste0(
      "The number of trials without a residual is not available from a data ",
      "frame, because the fits table does not survive dplyr::mutate(). Call ",
      "screen_fits() for it."
    ))
  }

  entries <- .rule_entries(rule)
  clauses <- .report_clauses(
    rule, num, groups, prob, policy, threshold, fits, entries, staged
  )
  clauses <- .report_assemble(
    clauses, c("cells_empty", "stages", "citations"), max_words
  )
  text <- paste(unlist(clauses), collapse = " ")
  # the lists and the BibTeX name what the paragraph cites, so they follow the
  # clause when it is dropped or never written
  if (is.null(clauses$citations)) {
    entries <- list()
  }

  structure(
    list(
      text = text,
      n_trials = num$n_total,
      n_missing = num$n_missing,
      n_screened = num$n_screened,
      n_excluded = num$n_excluded,
      prop_excluded = num$prop_excluded,
      reasons = num$reasons,
      cells = num$cells,
      fits = fits,
      rule = rule,
      rule_label = rule$label,
      group_names = groups,
      needs_response = isTRUE(attr(rule, "needs_response")),
      grouped = isTRUE(attr(rule, "grouped")),
      policy = policy,
      threshold = threshold,
      references = as.character(names(entries)),
      bibliography = if (length(entries) > 0L) {
        do.call(c, unname(entries))
      } else {
        utils::bibentry()
      },
      words = .word_count(text),
      notes = notes
    ),
    class = "rtprep_report"
  )
}

.report_clauses <- function(rule, num, groups, prob, policy, threshold,
                            fits, entries, staged) {
  cells <- num$cells
  has_grouping <- .estimates_per_group(rule) && cells$n > 1L
  out <- list()

  out$rule <- paste0(
    .rule_sentence(rule, 1L),
    if (has_grouping) paste0(", ", .grouping_clause(rule, groups, cells$n)),
    "."
  )

  # rule_none() removes nothing by construction, so counting what it removed,
  # naming the reasons it gave and citing its sources would all be noise. Only
  # the missing-data sentence still says something.
  if (inherits(rule, "rtprep_rule_none")) {
    if (num$n_missing > 0L) {
      out$missing <- .missing_clause(num)
    }
    return(out)
  }

  # nothing was screened at all, so there is no drop rate to report and the
  # missing sentence is the whole story
  if (num$n_screened == 0L) {
    out$amount <- paste0(
      "None of the ", num$n_total, " trials had a usable response time and ",
      "grouping key, so the criterion never ran."
    )
    return(out)
  }

  if (staged) {
    out$stages <- .stage_clause(rule, fits)
    out$residuals <- .residual_clauses(rule, fits)
  }

  out$amount <- .amount_clause(num, has_grouping)

  # only meaningful beside a range, which is the thing the empty cells are not
  # counted in
  if (.has_range(num) && cells$n > cells$fitted) {
    n_empty <- cells$n - cells$fitted
    out$cells_empty <- paste0(
      n_empty, " cell", if (n_empty != 1L) "s",
      " had no usable trials and ", if (n_empty != 1L) "are" else "is",
      " not counted in that range."
    )
  }

  if (length(num$reasons) > 0L) {
    reasons <- num$reasons
    label <- c(
      too_fast = "fast trials", too_slow = "slow trials",
      contaminant = "trials flagged as contaminants",
      not_fitted = .not_fitted_words(rule)
    )
    # indexing by an unknown name gives NA, not NULL, so a reason without a
    # wording of its own has to be looked up first
    named <- function(nm) unname(ifelse(nm %in% names(label), label[nm], nm))
    # One reason accounting for every exclusion is the common case, and the
    # partitive form reads as though something else was going on.
    all_one <- length(reasons) == 1L && identical(sum(reasons), num$n_excluded)
    out$reasons <- if (all_one) {
      paste0("All the exclusions were ", named(names(reasons)), ".")
    } else {
      # partitive: a trial the policy dropped without the rule flagging it
      # carries no reason, so the reasons need not account for every exclusion
      parts <- vapply(
        names(reasons),
        function(nm) paste0(unname(reasons[[nm]]), " were ", named(nm)),
        character(1)
      )
      paste0("Of the exclusions, ", .join_prose(parts), ".")
    }
  }

  if (num$n_missing > 0L) {
    out$missing <- .missing_clause(num)
  }

  # agreement follows the number of rules applied, not the number of papers
  plural <- length(.leaf_rules(rule)) > 1L
  out$accuracy <- if (isTRUE(attr(rule, "needs_response"))) {
    paste0(
      "The screen read accuracy, so the exclusions and any accuracy computed ",
      "after them are not independent."
    )
  } else if (!.fitted_outside(rule)) {
    # whether a model fitted outside the screen read accuracy is not known here
    paste0(
      "The criteri", if (plural) "a did" else "on did",
      " not read accuracy, so error trials passed through the screen on ",
      "their response times alone."
    )
  }

  # A deterministic rule at the default threshold has nothing to say about the
  # policy: the probabilities are 0 and 1 and any cut between them gives the
  # same answer.
  fractional <- any(prob > 0 & prob < 1, na.rm = TRUE)
  if (identical(policy, "probabilistic")) {
    out$policy <- paste0(
      "Each trial was kept or dropped by a single draw against its ",
      "probability of being a valid decision trial."
    )
  } else if (fractional || !isTRUE(all.equal(threshold, 0.5))) {
    out$policy <- paste0(
      "Trials were kept where the probability of being a valid decision trial ",
      "exceeded ", .fmt(threshold), "."
    )
  }

  if (length(entries) > 0L) {
    out$citations <- paste0(
      "The criteri", if (plural) "a are" else "on is", " described by ",
      .join_prose(vapply(entries, .ref_cite, character(1), USE.NAMES = FALSE)),
      "."
    )
  }

  out
}

.missing_clause <- function(num) {
  paste0(
    "A further ", num$n_missing, " of ", num$n_total, " trials (",
    .fmt_pct(num$n_missing / num$n_total),
    ") had a missing response time or grouping key and were excluded before ",
    "screening rather than by the criterion."
  )
}

# A range needs something to have been removed and at least two cells to have
# been fitted; otherwise "between 0% and 0%" is all it can say.
.has_range <- function(num) {
  num$n_excluded > 0L && num$cells$fitted >= 2L
}

.amount_clause <- function(num, has_grouping) {
  cells <- num$cells
  if (num$n_excluded == 0L) {
    return(paste0(
      "It removed none of the ", num$n_screened, " trials it screened."
    ))
  }
  head <- paste0(
    "This removed ", num$n_excluded, " of the ", num$n_screened,
    " trials it screened (", .fmt_pct(num$prop_excluded), ")"
  )
  if (!.has_range(num)) {
    return(paste0(head, "."))
  }
  span <- .fmt_pct_range(cells$min, cells$max)
  if (is.null(span)) {
    return(paste0(
      head, ", the same ", .fmt_pct(cells$min), " from every cell."
    ))
  }
  where <- if (has_grouping) {
    " per cell"
  } else {
    paste0(" across the ", cells$n, " cells")
  }
  paste0(head, ", ", span, where, ".")
}

.stage_clause <- function(rule, fits) {
  if (!inherits(rule, "rtprep_rule_then")) {
    return(NULL)
  }
  n_stages <- length(rule$rules)
  seen <- paste0("r", seq_len(n_stages), "_n_seen")
  flagged <- paste0("r", seq_len(n_stages), "_n_flagged")
  if (!all(c(seen, flagged) %in% names(fits))) {
    return(NULL)
  }
  ordinals <- c(
    "first", "second", "third", "fourth", "fifth", "sixth",
    "seventh", "eighth", "ninth", "tenth", "eleventh", "twelfth"
  )
  parts <- vapply(
    seq_len(n_stages),
    function(i) {
      paste0(
        "the ", if (i <= 12L) ordinals[i] else paste0(i, "th"),
        " stage flagged ",
        sum(fits[[flagged[i]]], na.rm = TRUE), " of the ",
        sum(fits[[seen[i]]], na.rm = TRUE), " trials it saw"
      )
    },
    character(1)
  )
  clause <- .join_prose(parts)
  paste0(toupper(substring(clause, 1, 1)), substring(clause, 2), ".")
}

# One sentence per residual rule in the screen, saying how many of the trials
# it saw had a residual. The counts are its fit columns, which a combination
# prefixes by position; `earlier` is the number of stages that removed trials
# before the rule saw any. The sentence states which sets were compared and
# nothing about how the model was estimated.
.residual_clauses <- function(rule, fits, prefix = "", earlier = 0L) {
  parts <- .components(rule)
  if (!is.null(parts)) {
    staged <- inherits(rule, "rtprep_rule_then")
    return(unlist(lapply(seq_along(parts), function(i) {
      .residual_clauses(
        parts[[i]], fits, paste0(prefix, "r", i, "_"),
        earlier + if (staged) i - 1L else 0L
      )
    })))
  }
  cols <- paste0(prefix, c("n_residual", "n_no_residual"))
  if (!inherits(rule, "rtprep_rule_residual") || !all(cols %in% names(fits))) {
    return(NULL)
  }
  n_with <- sum(fits[[cols[1L]]], na.rm = TRUE)
  n_without <- sum(fits[[cols[2L]]], na.rm = TRUE)
  if (earlier == 0L && n_without == 0L) {
    return(NULL)
  }
  subject <- if (is.null(rule$source)) {
    "The model was fitted to "
  } else {
    "The values were supplied for "
  }
  left <- if (earlier == 0L) {
    ""
  } else if (earlier == 1L) {
    " the first stage left"
  } else {
    " the earlier stages left"
  }
  if (n_without == 0L) {
    return(paste0(subject, "all ", n_with, " trials", left, "."))
  }
  lacked <- if (is.null(rule$source)) "residual" else "value"
  paste0(
    subject, n_with, " of the ", n_with + n_without, " trials", left,
    "; the other ",
    if (n_without == 1L) {
      paste0("trial had no ", lacked, " and was ")
    } else {
      paste0(n_without, " had no ", lacked, " and were ")
    },
    if (rule$unfitted == "drop") {
      "excluded."
    } else {
      "kept without being screened by this criterion."
    }
  )
}

# How the reason "not_fitted" reads. A rule built from a vector of values had
# no model, so its trials are named by what they lacked.
.not_fitted_words <- function(rule) {
  from_values <- vapply(
    .residual_leaves(rule), function(r) !is.null(r$source), NA
  )
  if (!any(from_values)) {
    "trials the model was not fitted to"
  } else if (all(from_values)) {
    "trials without a value"
  } else {
    "trials without a residual or a value"
  }
}

.grouping_clause <- function(rule, groups, n_cells) {
  cells <- paste0(n_cells, " cell", if (n_cells != 1L) "s")
  named <- !is.null(groups) && length(groups) > 0L
  # a hierarchical rule pools across the groups to shrink each one, so it is
  # not computed separately within them
  if (isTRUE(attr(rule, "grouped"))) {
    return(paste0(
      "estimated across all ", n_cells, " ",
      if (named && length(groups) == 1L) paste0(groups, " ") else "",
      "cells together"
    ))
  }
  where <- if (!named) {
    paste0("each of the ", n_cells, " groups")
  } else if (length(groups) == 1L) {
    paste0("each ", groups, " cell (", cells, ")")
  } else {
    paste0("each combination of ", .join_prose(groups), " (", cells, ")")
  }
  paste0("computed separately within ", where)
}

# The grouping sentence is about where a criterion was estimated. An absolute
# cutoff, a pass-through and an oracle estimate nothing, so saying they were
# "computed separately within each participant" would be false. A rule from
# outside that predates the argument estimates, as it was always reported to.
.estimates_per_group <- function(rule) {
  any(vapply(
    .leaf_rules(rule), function(r) !identical(attr(r, "estimates"), FALSE), NA
  ))
}

.leaf_rules <- function(rule) {
  if (is.null(.components(rule))) {
    return(list(rule))
  }
  do.call(c, lapply(rule$rules, .leaf_rules))
}

# The cap is a guard, not a design constraint: a flat rule runs to about 90
# words and the deepest composite in the roster to about 150, so this normally
# does not fire. It exists so that an unusual rule cannot produce a paragraph no
# journal would take. Clauses are dropped whole; no sentence is ever truncated.
.report_assemble <- function(clauses, optional, max_words) {
  clauses <- clauses[!vapply(clauses, is.null, logical(1))]
  for (nm in optional) {
    if (.word_count(paste(unlist(clauses), collapse = " ")) <= max_words) break
    clauses[[nm]] <- NULL
  }
  clauses
}

.word_count <- function(text) {
  if (!nzchar(trimws(text))) {
    return(0L)
  }
  length(strsplit(trimws(text), "[[:space:]]+")[[1]])
}

.fmt_pct <- function(p) {
  if (is.na(p)) {
    return("not defined")
  }
  # a positive share must not read as none at all
  if (p > 0 && round(100 * p, 1) == 0) {
    return("<0.1%")
  }
  paste0(format(round(100 * p, 1), trim = TRUE, nsmall = 1), "%")
}

# Widen the precision until the two endpoints read differently, so that a range
# never prints as "between 4% and 4%". NULL when no precision separates them.
.fmt_pct_range <- function(lo, hi) {
  for (digits in 0:2) {
    a <- format(round(100 * lo, digits), trim = TRUE, nsmall = digits)
    b <- format(round(100 * hi, digits), trim = TRUE, nsmall = digits)
    if (a != b) {
      return(paste0("between ", a, "% and ", b, "%"))
    }
  }
  NULL
}

#' Methods for a screening report
#'
#' [report_screening()] returns the paragraph together with every number in it.
#' `print()` wraps the paragraph to the console width and says how long it is;
#' `as.character()` returns it unwrapped, for pasting into a document or an
#' inline `r` chunk.
#'
#' @param x,object A report from [report_screening()].
#' @param row.names,optional Ignored.
#' @param width Wrapping width for `print()`.
#' @param ... Ignored.
#'
#' @return `format()` returns the wrapped paragraph as a character vector,
#'   `print()` returns `x` invisibly, `as.character()` returns the paragraph as
#'   a single string, and `toBibtex()` returns the BibTeX entries for the
#'   references cited. `as.data.frame()` returns a plain `data.frame` of one
#'   row, the numbers the paragraph quotes; it never holds a list column. For a
#'   report of a trial screen the columns are `rule`, `n_trials`, `n_missing`,
#'   `n_screened`, `n_excluded`, `prop_excluded`, one `n_<reason>` column per
#'   reason present in alphabetical order (none when nothing was excluded),
#'   `n_cells`, and `prop_dropped_min` and `prop_dropped_max`, the range of the
#'   proportion dropped per cell. For a report of a participants table they are
#'   the scalar elements under their own names (`n_participants`,
#'   `n_participants_excluded`, `prop_participants_excluded`,
#'   `n_participants_kept`, `n_overlap`, `n_trials`, `n_trials_excluded`,
#'   `n_missing_id`); the per-criterion table is `x$criteria` and the per-cell
#'   table of a trial report is `x$counts`. A report with neither set of
#'   elements is an error. The words, the text and the references are not
#'   tabulated.
#'
#' These methods work on the object [report_screening()] returns; inside
#' `mutate()` the screen's class is gone, so count with [screen_counts()]
#' there.
#'
#' @examples
#' scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = rt_example$id)
#' rep <- report_screening(scr, groups = "participant")
#' rep
#'
#' cat(as.character(rep))
#' utils::toBibtex(rep)
#'
#' @name rtprep_report
NULL

#' @rdname rtprep_report
#' @export
format.rtprep_report <- function(x, width = 0.9 * getOption("width"), ...) {
  strwrap(x$text, width = max(40, width))
}

#' @rdname rtprep_report
#' @export
print.rtprep_report <- function(x, ...) {
  cat(format(x), sep = "\n")
  for (note in x$notes) {
    cat("\n", strwrap(paste("Note:", note), prefix = ""), sep = "\n")
  }
  cat(sprintf(
    "\n[%d words; %d reference%s%s]\n",
    x$words, length(x$references),
    if (length(x$references) != 1L) "s" else "",
    if (length(x$references) > 0L) "; toBibtex(x) for BibTeX" else ""
  ))
  invisible(x)
}

#' @rdname rtprep_report
#' @export
as.character.rtprep_report <- function(x, ...) x$text

#' @rdname rtprep_report
#' @exportS3Method utils::toBibtex
toBibtex.rtprep_report <- function(object, ...) {
  utils::toBibtex(object$bibliography)
}
