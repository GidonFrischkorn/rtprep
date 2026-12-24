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
#' Given a rule instead of a screen, it writes the plan: the same sentence about
#' the criterion in the future tense, with no number that is not a parameter of
#' the rule, for a preregistration written before the data exist.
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
#' @section A plan before the data exist:
#' `report_screening(rule)` writes the paragraph for a preregistration. The
#' rule sentence is the one of the report in the future tense; it states what
#' will be reported afterwards, and that trials without a usable response time
#' or grouping key will be excluded before screening. It states no count: there
#' are no trials, cells or percentages yet. A rule built from data (the labels
#' of [rule_oracle()], the residuals of [rule_residual()]) is refused, since the
#' plan is written before the data exist. A residual stage is planned with
#' [plan_residual()].
#'
#' @section Citations in a manuscript:
#' With `citations = "pandoc"` the sources are `@key` in the text, and
#' `toBibtex()` of the report is the file to cite them from. The keys are the
#' package's own (`leys2013`): a bibliography of yours that has the same key
#' with other content is yours to reconcile. A key that is not a valid pandoc
#' key, such as one with a space, given to [rule_custom()] in `references`, is
#' an error.
#'
#' @section Participants and the final numbers:
#' With `participants`, the sentences of the table follow the trial screen and
#' the paragraph ends with the participants and trials that remained. The trials
#' are counted from the screen's cells when `id` is given, and from the table
#' when it was made with `keep` set to the screen's `.keep`; a table that does
#' not match the screen is an error. A table made without `keep` has its
#' criteria computed on the trials as given, which the paragraph says.
#'
#' @section What it does not claim:
#' The reference list names the sources for the criteria used and the standard
#' caveats on them, which are not the same thing: `rule_sd()` cites Miller
#' (1991) on sample-size bias, and `rule_mad()` also cites Leys et al. (2013),
#' whose argument is that the mean and standard deviation are the wrong choice.
#' Read the sentence as a pointer to the literature, not as an endorsement.
#' `toBibtex()` on the result gives the entries.
#'
#' The paragraph does not justify the criterion, describe the analysis, say that
#' a plan was followed, or claim a refit.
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
#'   four columns, the table from [screen_participants()], which has its own
#'   sentences with their counts and takes `max_words` of the arguments below,
#'   or a rule object, for the plan.
#' @param rule The rule that produced the screen. Optional for an
#'   [rt_screen()] result, which carries it; required for a data frame, where
#'   it cannot be recovered.
#' @param groups Character vector naming the grouping variables, for the
#'   sentence that says what the criterion was computed within. Optional for an
#'   [rt_screen()] result when `.by` was a data frame or a named list, which
#'   supplies them. For a data frame these must be columns of `x`, since their
#'   values are needed to rebuild the cells. For a plan, the variables the
#'   criterion will be computed within; without them the plan cannot say where,
#'   and a note says so.
#' @param id The name of the grouping variable that identifies participants,
#'   one of `groups`. It lets the paragraph count participants, and with
#'   `participants` it is checked against the table. Without `id` or
#'   `participants` the paragraph names no participant and no final number.
#' @param participants For a screen or a data frame, the table from
#'   [screen_participants()]: its sentences are added after the trial screen,
#'   and the paragraph ends with the final numbers of participants and trials.
#'   For a plan, a participant criterion or a list of them, such as
#'   [participant_lost()].
#' @param table_by Names of grouping variables, a subset of `groups`, over
#'   which to report the counts as a table: `$table` of the result, and for a
#'   plan the promise that the counts will be reported per these variables.
#' @param citations `"text"` (the default) writes the sources in prose, as
#'   author and year. `"pandoc"` writes them as the keys of the BibTeX entries
#'   in `toBibtex()` of the result, `@leys2013`, for a Quarto or R Markdown
#'   manuscript. Nothing else in the paragraph changes. A participants table
#'   cites nothing, so the argument is checked and has no effect there.
#' @param policy,threshold The exclusion policy the screen was run under. Read
#'   from the object where it carries them; pass them for a data frame if they
#'   were not left at the defaults. In a plan, the policy the screen will use.
#' @param max_words A guard on the length of the paragraph. Optional clauses
#'   are dropped, lowest priority first, rather than any sentence being
#'   truncated. Sentences that carry a number or a commitment are never
#'   dropped, so the paragraph can be longer than `max_words`.
#' @param ... Ignored.
#'
#' @return An object of class `rtprep_report`: a list whose `text` element is
#'   the paragraph, carrying alongside it every number the paragraph quotes
#'   (`n_trials`, `n_missing`, `n_screened`, `n_excluded`, `prop_excluded`,
#'   `reasons`, `cells`, `words`), the `fits` table it read them from, the rule,
#'   the reference keys and their `bibliography`, any `notes`, and `tense`,
#'   `"past"` for a screen and `"future"` for a plan. A plan has no counts: its
#'   elements are the text, the rule, the groups, the references and the notes.
#'
#'   With `id` or `participants`, `participants` is a list of the number of
#'   participants (`n`) and, with a table, `n_excluded`, `n_kept` and the
#'   per-criterion `criteria`, and `final` the participants and trials that
#'   remained (`n_participants`, `n_trials`, the latter `NULL` when it cannot
#'   be counted). With `table_by`, `table` is a data frame, one row per
#'   combination of those variables, with the columns of [screen_counts()]: the
#'   counts of `counts` summed over the other grouping variables, with
#'   `prop_dropped` recomputed from the sums, ready for [knitr::kable()],
#'   [tinytable::tt()] or [papaja::apa_table()]. Its sums are the paragraph's
#'   totals: `n_trials` adds to `n_screened`, `n_dropped` to `n_excluded`,
#'   `n_missing` to `n_missing`, and each reason column to that reason's count.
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
#'   attributes, such as `dplyr::bind_rows()` of two screens, is an error when
#'   it changes the trials or drops of any cell, which is compared with `fits`:
#'   report each screen, or screen the combined data in one call. A change that
#'   keeps every per-cell count (for example swapping two rows of different
#'   cells that have the same decision) is not detected, so report a screen
#'   before changing its rows.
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
#' the one-line summary (`88 of 800 trials excluded (11.0%)`) and the counts
#' table are attributes. `max_words` and `groups` pass through `...`; the
#' arguments of `report()` that other methods take are ignored, the
#' bibliography is not attached (`toBibtex()` of `report_screening()`'s value
#' gives it), and `report::report_text()` and `report::report_table()` are not
#' extended. These methods work on the object `rt_screen()` returns when it is
#' called on vectors; inside `mutate()` the class is gone, so count with
#' [screen_counts()] there, or call `report_screening()` with the rule.
#'
#' @seealso [rt_screen()] for the screen, [screen_fits()] for the per-cell table
#'   the counts come from, [rtprep_report] for the print and BibTeX methods,
#'   [screen_participants()] for the participants table, and [plan_residual()]
#'   for a residual stage in a plan.
#'
#' @examples
#' # a manuscript: the screen that was run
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
#' # a preregistration: the rule alone, before there are data
#' plan <- rule_all(rule_mad(2.5), rule_cutoff(0.2))
#' report_screening(plan, groups = c("participant", "condition"))
#'
#' # a residual stage in a plan
#' report_screening(
#'   rule_then(rule_cutoff(0.3, 3), plan_residual("log_rt ~ condition")),
#'   groups = "participant"
#' )
#'
#' # sources as pandoc keys, and the BibTeX file they are cited from
#' keyed <- report_screening(scr, citations = "pandoc")
#' keyed$text
#' utils::toBibtex(keyed)
#'
#' # the table of counts per condition
#' by <- rt_example[c("id", "condition")]
#' scr2 <- rt_screen(rt_example$rt, rule_mad(2.5), .by = by)
#' rep2 <- report_screening(scr2, groups = c("participant", "condition"),
#'   table_by = "condition")
#' rep2$table
#' if (requireNamespace("knitr", quietly = TRUE)) {
#'   knitr::kable(rep2$table)
#' }
#'
#' # participants: the exclusion sentences and the final numbers
#' tab <- screen_participants(
#'   rt_example$id,
#'   list(participant_accuracy(0.88, trials = "kept"), participant_lost(0.10)),
#'   response = rt_example$response, keep = scr2$.keep
#' )
#' report_screening(scr2, groups = c("participant", "condition"),
#'   id = "participant", participants = tab)
#'
#' @export
report_screening <- function(x, ...) UseMethod("report_screening")

#' @rdname report_screening
#' @export
report_screening.default <- function(x, ...) {
  stop(
    "report_screening() takes a screen from rt_screen(), a data frame with ",
    "the columns .keep, .prob, .rule and .reason and a rule, a rule alone to ",
    "describe a plan, or a table of participants; got an object of class '",
    class(x)[1L], "'.",
    call. = FALSE
  )
}

#' @rdname report_screening
#' @export
# nolint start: object_length_linter.
report_screening.rtprep_screen <- function(x, rule = NULL, groups = NULL,
                                           max_words = 300L, id = NULL,
                                           participants = NULL,
                                           table_by = NULL,
                                           citations = c("text", "pandoc"),
                                           ...) {
  citations <- .match_choice(citations)
  fits <- attr(x, "fits")
  # rt_screen() always attaches a fits table, so a missing one means this came
  # out of row subsetting. Reporting anyway would quote counts for rows that
  # are gone and silently lose the per-cell spread, in prose someone pastes
  # into a manuscript. A warning would not survive into the document.
  .stopif(
    is.null(fits),
    paste0(
      "This screen lost its per-group diagnostics to row subsetting or to a ",
      "column added with mutate(), so the counts would describe rows that ",
      "are no longer here. Report the screen and filter or add columns ",
      "afterwards: report_screening(scr), then scr[scr$.keep, ]."
    )
  )
  # dplyr::bind_rows() keeps the first screen's table over rows it does not
  # describe
  .check_current_screen(x, "report_screening")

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
  keys <- NULL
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
    max_words = max_words, staged = TRUE, citations = citations, id = id,
    participants = participants, table_by = table_by, counts = counts,
    trial_keys = if (indexed && !is.null(keys)) keys[cell_id, , drop = FALSE],
    # a screen grouped by an unnamed vector has no names but was grouped
    grouped = !is.null(groups) || !is.null(attr(x, "group_names")),
    errors_excluded = attr(x, "errors_excluded"),
    rule_rows = attr(x, "rule_rows") %||% length(x$.keep)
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
                                        max_words = 300L, id = NULL,
                                        participants = NULL, table_by = NULL,
                                        citations = c("text", "pandoc"),
                                        ...) {
  citations <- .match_choice(citations)
  .check_screen_columns(x)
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

  built <- .report_counts(
    x$.keep, x$.reason, if (is.null(groups)) NULL else x[groups]
  )
  rep <- .report_core(
    rule = rule, keep = x$.keep, reason = x$.reason, fits = fits,
    prob = x$.prob, groups = .resolve_groups(groups, key$names, nrow(fits)),
    policy = policy, threshold = threshold,
    max_words = max_words,
    # the r1_n_flagged columns do not survive mutate(), so a staged rule cannot
    # report its per-stage counts here
    staged = FALSE, citations = citations, id = id,
    participants = participants, table_by = table_by, counts = built$counts,
    trial_keys = if (is.null(groups)) NULL else x[groups]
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
                         policy, threshold, max_words, staged,
                         citations = "text", id = NULL, participants = NULL,
                         table_by = NULL, counts = NULL, trial_keys = NULL,
                         grouped = !is.null(groups), errors_excluded = NULL,
                         rule_rows = length(keep)) {
  .check_count(max_words, "max_words")
  rule <- .refresh_rule(rule)
  .stop_if_planned(rule)
  # a residual rule describes one model and the trials it was built for; with
  # another screen's trials it would be reported as that screen's
  for (r in .residual_leaves(rule)) {
    .stopif(
      length(r$z) != rule_rows,
      paste0(
        "This rule carries values for ", length(r$z), " trials but the ",
        "screen has ", rule_rows, ". It is not the rule the screen was ",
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
  notes <- .rule_notes(rule)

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

  .check_table_by(table_by, groups)
  bad_id <- !is.null(id) && (
    !is.character(id) || length(id) != 1L || is.na(id) || !nzchar(id) ||
      is.null(groups) || !id %in% groups
  )
  .stopif(
    bad_id,
    paste0(
      "'id' must name one of the grouping variables ('groups'), the one that ",
      "identifies participants."
    )
  )
  people <- .report_people(
    id, participants, counts, keep, groups, num$n_total
  )
  notes <- c(notes, people$notes)
  table <- NULL
  if (!is.null(table_by)) {
    if (is.null(counts) || is.null(trial_keys)) {
      notes <- c(notes, paste0(
        "'table' is NULL because the screen has no per-cell counts (see ",
        "'counts')."
      ))
    } else {
      table <- screen_counts(keep, reason, .by = trial_keys[table_by])
    }
  }

  entries <- .rule_entries(rule)
  if (identical(citations, "pandoc")) {
    .check_pandoc_keys(rule, entries)
  }
  clauses <- .report_clauses(
    rule, num, groups, prob, policy, threshold, fits, entries, staged,
    citations, people, grouped, errors_excluded, rule_rows
  )
  clauses <- .report_assemble(
    clauses,
    c("cells_empty", "stages", "not_evaluated", "overlap", "citations"),
    max_words
  )
  text <- paste(unlist(clauses), collapse = " ")
  # the lists and the BibTeX name what the paragraph cites, so they follow the
  # clause when it is dropped or never written
  if (is.null(clauses$citations)) {
    entries <- list()
  }

  rep <- .report_object(
    text, rule, groups, policy, threshold, entries, notes, "past",
    numbers = list(
      n_trials = num$n_total,
      n_missing = num$n_missing,
      n_screened = num$n_screened,
      n_excluded = num$n_excluded,
      prop_excluded = num$prop_excluded,
      reasons = num$reasons,
      cells = num$cells,
      fits = fits
    )
  )
  if (!is.null(people$numbers)) {
    rep["participants"] <- list(people$numbers$participants)
    rep["final"] <- list(people$numbers$final)
  }
  if (!is.null(table_by)) {
    rep["table"] <- list(table)
  }
  rep
}

# The fields a report and a plan share. A report of a screen puts its counts
# (`numbers`) between the paragraph and the rule; a plan has none.
.report_object <- function(text, rule, groups, policy, threshold, entries,
                           notes, tense, numbers = NULL) {
  structure(
    c(
      list(text = text), numbers,
      list(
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
        notes = notes,
        tense = tense
      )
    ),
    class = "rtprep_report"
  )
}

# What a rule says of itself that is not a sentence: notes for the reader of
# the report, shared by a report and a plan.
.rule_notes <- function(rule) {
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
  notes
}

.check_table_by <- function(table_by, groups) {
  if (is.null(table_by)) {
    return(invisible(NULL))
  }
  .check_groups(table_by)
  .stopif(
    is.null(groups) || !all(table_by %in% groups),
    paste0(
      "'table_by' must be a subset of the grouping variables ('groups'); ",
      "got ", paste0("'", table_by, "'", collapse = ", "), "."
    )
  )
  invisible(NULL)
}

# The sentences about participants and the numbers behind them, for a report
# that was given `id`, a participants table, or both. NULL when neither.
.report_people <- function(id, tab, counts, keep, groups, n_total) {
  if (is.null(id) && is.null(tab)) {
    return(NULL)
  }
  notes <- character()
  key <- NULL
  seen_ids <- NULL
  if (!is.null(id)) {
    if (is.null(counts) || is.null(counts[[id]])) {
      notes <- c(notes, paste0(
        "'id' is not used because the screen has no per-cell counts for it ",
        "(see 'counts'), so no participant is counted from it."
      ))
    } else {
      key <- as.character(counts[[id]])
      seen_ids <- unique(key[!is.na(key)])
    }
  }

  parts <- NULL
  n_participants <- if (!is.null(seen_ids)) length(seen_ids)
  if (!is.null(tab)) {
    .stopif(
      !inherits(tab, "rtprep_participants"),
      "A screen takes 'participants' as the table from screen_participants()."
    )
    parts <- .participants_parts(tab)
    n_participants <- nrow(tab)
    # A table from another screen would put another study's participants into
    # the paragraph. Trials without an identifier are in neither count of the
    # table, so only then may the kept totals differ.
    n_no_id <- attr(tab, "input")$n_missing_id
    different <- sum(tab$n_trials) + n_no_id != n_total
    if ("n_kept" %in% names(tab)) {
      n_tab_kept <- sum(tab$n_kept)
      different <- different || n_tab_kept > sum(keep) ||
        (n_no_id == 0L && n_tab_kept != sum(keep))
    }
    .stopif(
      different,
      paste0(
        "'participants' was not made from this screen: its trial counts do ",
        "not match the screen's. Make the table from the same trials and, for ",
        "the final numbers, with keep = the screen's .keep."
      )
    )
    if (!is.null(key)) {
      held <- unique(key[!is.na(key)])
      listed <- as.character(tab$id)
      differ <- c(setdiff(listed, held), setdiff(held, listed))
      .stopif(
        length(differ) > 0L,
        paste0(
          "'participants' and the screen do not hold the same participants; ",
          "'", differ[1L], "' is in only one of them. The table was not made ",
          "from this screen."
        )
      )
    }
  }

  sentences <- list()
  sentences$data <- paste0(
    "The data comprised ",
    if (!is.null(n_participants)) {
      paste0(
        n_participants, " ", .plural(n_participants, "participant"), " and "
      )
    },
    n_total, " ", .plural(n_total, "trial"), "."
  )
  sentences$remained <- paste0(
    "Of the ", n_total, " ", .plural(n_total, "trial"), ", ", sum(keep),
    " remained."
  )
  final <- NULL
  if (!is.null(parts)) {
    for (nm in c("total", "passed", "overlap", "not_evaluated", "missing_id")) {
      sentences[[nm]] <- parts$sentences[[nm]]
    }
    notes <- c(notes, parts$notes)
    n_kept <- sum(tab$.keep)
    n_final <- if (n_kept == 0L) {
      0L
    } else if (!is.null(key)) {
      kept_ids <- as.character(tab$id[tab$.keep])
      in_kept <- !is.na(key) & key %in% kept_ids
      sum((counts$n_trials - counts$n_dropped)[in_kept])
    } else if ("n_kept" %in% names(tab)) {
      sum(tab$n_kept[tab$.keep])
    }
    sentences$final <- if (n_kept == 0L) {
      "No participant remained."
    } else {
      paste0(
        "The final sample comprised ", n_kept, " ",
        .plural(n_kept, "participant"),
        if (!is.null(n_final)) {
          paste0(" and ", n_final, " ", .plural(n_final, "trial"))
        },
        "."
      )
    }
    final <- list(n_participants = n_kept, n_trials = n_final)
  }
  numbers <- list(
    participants = if (is.null(parts)) {
      list(n = n_participants)
    } else {
      list(
        n = n_participants, n_excluded = parts$numbers$n_excluded,
        n_kept = n_kept, criteria = parts$numbers$criteria
      )
    },
    final = final
  )
  list(sentences = sentences, notes = notes, numbers = numbers)
}

.report_clauses <- function(rule, num, groups, prob, policy, threshold,
                            fits, entries, staged, citations = "text",
                            people = NULL, grouped = length(groups) > 0L,
                            errors_excluded = NULL, n_rows = NULL) {
  cells <- num$cells
  has_grouping <- .estimates_per_group(rule) && cells$n > 1L
  scoped <- .fitted_outside(rule)
  out <- list()
  s <- people$sentences

  out$data <- s$data
  out$rule <- paste0(
    .rule_sentence(rule, 1L),
    if (has_grouping && !scoped) {
      paste0(", ", .grouping_clause(rule, groups, cells$n))
    },
    "."
  )
  if (has_grouping && scoped) {
    out$grouping <- .grouping_sentence(rule, groups, cells$n)
  }

  # error trials removed before the screen replace the sentence that says they
  # passed through it
  errors_clause <- if (!is.null(errors_excluded)) {
    if (errors_excluded == 0L) {
      "The data held no error trials to exclude before screening."
    } else {
      paste0(
        "A further ", errors_excluded, " of ", n_rows, " ",
        .plural(n_rows, "trial"), " (", .fmt_pct(errors_excluded / n_rows),
        ") ",
        .plural(errors_excluded, "was an error trial", "were error trials"),
        " and ", .plural(errors_excluded, "was", "were"), " excluded before ",
        "screening, so the criteri",
        if (length(.leaf_rules(rule)) > 1L) "a" else "on", " never saw ",
        .plural(errors_excluded, "it", "them"), "."
      )
    }
  }

  # what the paragraph says of the participants and of what remained comes
  # after the trial screen, wherever that screen's own sentences end
  closing <- function(out) {
    out$remained <- s$remained
    for (nm in c("total", "passed", "overlap", "not_evaluated", "missing_id")) {
      out[[nm]] <- s[[nm]]
    }
    out$final <- s$final
    out
  }

  # rule_none() removes nothing by construction, so counting what it removed,
  # naming the reasons it gave and citing its sources would all be noise. Only
  # the missing-data sentence still says something.
  if (inherits(rule, "rtprep_rule_none")) {
    if (num$n_missing > 0L) {
      out$missing <- .missing_clause(num, rule, grouped)
    }
    out$accuracy <- errors_clause
    return(closing(out))
  }

  # nothing was screened at all, so there is no drop rate to report and the
  # missing sentence is the whole story
  if (num$n_screened == 0L) {
    out$amount <- paste0(
      if (num$n_total == 1L) {
        "The 1 trial had no"
      } else {
        paste0("None of the ", num$n_total, " trials had a")
      },
      " usable response time and grouping key, so the criterion never ran."
    )
    return(closing(out))
  }

  if (staged) {
    out$stages <- .stage_clause(rule, fits)
    out$residuals <- .residual_text(.residual_clauses(rule, fits))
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
    # a rule built from a vector of values had no model, so its trials are
    # named by what they lacked
    from_values <- vapply(
      .residual_leaves(rule), function(r) !is.null(r$source), NA
    )
    label <- c(
      .builtin_reasons,
      list(error = c("error trials", "an error trial")),
      list(not_fitted = if (!any(from_values)) {
        c(
          "trials the model was not fitted to",
          "a trial the model was not fitted to"
        )
      } else if (all(from_values)) {
        c("trials without a value", "a trial without a value")
      } else {
        c(
          "trials without a residual or a value",
          "a trial without a residual or a value"
        )
      })
    )
    # a reason without a wording of its own, such as a custom one, is printed
    # as written
    named <- function(nm, n = 2L) {
      if (nm %in% names(label)) label[[nm]][if (n == 1L) 2L else 1L] else nm
    }
    # One reason accounting for every exclusion is the common case, and the
    # partitive form reads as though something else was going on.
    all_one <- length(reasons) == 1L && identical(sum(reasons), num$n_excluded)
    # a lone exclusion is singular only under a reason the package words
    lone <- all_one && num$n_excluded == 1L && names(reasons) %in% names(label)
    out$reasons <- if (lone) {
      paste0("The exclusion was ", named(names(reasons), 1L), ".")
    } else if (all_one) {
      paste0("All the exclusions were ", named(names(reasons)), ".")
    } else {
      # partitive: a trial the policy dropped without the rule flagging it
      # carries no reason, so the reasons need not account for every exclusion
      parts <- vapply(
        names(reasons),
        function(nm) {
          n <- unname(reasons[[nm]])
          # a reason without a singular phrase keeps its plural verb
          verb <- if (nm %in% names(label)) {
            .plural(n, "was", "were")
          } else {
            "were"
          }
          paste0(n, " ", verb, " ", named(nm, n))
        },
        character(1)
      )
      paste0("Of the exclusions, ", .join_prose(parts), ".")
    }
  }

  if (num$n_missing > 0L) {
    out$missing <- .missing_clause(num, rule, grouped)
  }

  out <- closing(out)
  out$accuracy <- errors_clause %||% .accuracy_clause(rule, "past")

  # A deterministic rule at the default threshold has nothing to say about the
  # policy: the probabilities are 0 and 1 and any cut between them gives the
  # same answer.
  out$policy <- .policy_clause(
    policy, threshold, "past", any(prob > 0 & prob < 1, na.rm = TRUE)
  )

  if (length(entries) > 0L) {
    out$citations <- .citation_clause(rule, entries, citations)
  }

  out
}

# Nothing to say about a deterministic rule at the default threshold. Fractional
# probabilities exist only in a screen, so a plan cannot know of them.
.policy_clause <- function(policy, threshold, tense, fractional) {
  future <- identical(tense, "future")
  if (identical(policy, "probabilistic")) {
    paste0(
      "Each trial ", if (future) "will be" else "was",
      " kept or dropped by a single draw against its ",
      "probability of being a valid decision trial."
    )
  } else if (fractional || !isTRUE(all.equal(threshold, 0.5))) {
    paste0(
      "Trials ", if (future) "will be" else "were",
      " kept where the probability of being a valid decision trial ",
      if (future) "exceeds " else "exceeded ", .fmt(threshold), "."
    )
  }
}

# Whether the criteria read accuracy. Beside a criterion fixed outside the
# screen the sentence is about the other criteria: what a model fitted outside
# read is not something the screen knows.
.accuracy_clause <- function(rule, tense) {
  future <- identical(tense, "future")
  if (isTRUE(attr(rule, "needs_response"))) {
    return(paste0(
      "The screen ", if (future) "will read" else "read",
      " accuracy, so the exclusions and any accuracy computed after them ",
      if (future) "will" else "are", " not ",
      if (future) "be " else "", "independent."
    ))
  }
  if (.fitted_outside(rule)) {
    scope <- .scope(rule)
    if (is.null(scope$subject)) {
      return(NULL)
    }
    return(paste0(
      scope$subject, if (future) " will not read" else " did not read",
      " accuracy."
    ))
  }
  # agreement follows the number of rules applied, not the number of papers
  plural <- length(.leaf_rules(rule)) > 1L
  paste0(
    "The criteri", if (plural) "a" else "on", if (future) " will" else " did",
    " not read accuracy, so error trials ",
    if (future) "will pass" else "passed",
    " through the screen on their response times alone."
  )
}

# The sentence that names what describes the criteria. Keys for a manuscript
# written in pandoc, author and year for prose.
.citation_clause <- function(rule, entries, citations) {
  cites <- if (identical(citations, "pandoc")) {
    paste0("@", names(entries))
  } else {
    vapply(entries, .ref_cite, character(1), USE.NAMES = FALSE)
  }
  scope <- .scope(rule)
  if (is.null(scope)) {
    plural <- length(.leaf_rules(rule)) > 1L
    subject <- paste0("The criteri", if (plural) "a" else "on")
    many <- plural
  } else {
    subject <- scope$subject
    many <- scope$n > 1L
  }
  paste0(
    subject, if (many) " are" else " is", " described by ",
    .join_prose(cites), "."
  )
}

# A key that pandoc cannot read would give a paragraph whose citations do not
# resolve, so it stops here, naming the rule that holds it.
.check_pandoc_keys <- function(rule, entries) {
  valid <- "^[A-Za-z0-9_][A-Za-z0-9_:.#$%&+?<>~/-]*$"
  bad <- names(entries)[!grepl(valid, names(entries))]
  if (length(bad) == 0L) {
    return(invisible(NULL))
  }
  holder <- Filter(
    function(r) bad[1L] %in% names(.rule_entries(r)), .leaf_rules(rule)
  )
  stop(
    "The reference key '", bad[1L], "' of the rule '",
    if (length(holder) > 0L) holder[[1L]]$label else rule$label,
    "' cannot be a pandoc citation key. Use letters, digits and ",
    "_:.#$%&+?<>~/- only, with no space, or cite in prose with ",
    "citations = \"text\".",
    call. = FALSE
  )
}

# What a trial can lack depends on what the rule reads and on whether the
# screen was grouped; the screen records only that the trial was missing.
.missing_kinds <- function(rule, grouped) {
  .join_prose(c(
    "response time",
    if (grouped) "grouping key",
    if (isTRUE(attr(rule, "needs_response"))) "response"
  ), last = "or")
}

# Without counts, the plan's form.
.missing_clause <- function(num, rule, grouped) {
  if (is.null(num)) {
    return(paste0(
      "Trials with a missing ", .missing_kinds(rule, grouped),
      " will be excluded before screening rather than by the criterion."
    ))
  }
  paste0(
    "A further ", num$n_missing, " of ", num$n_total, " ",
    .plural(num$n_total, "trial"), " (",
    .fmt_pct(num$n_missing / num$n_total),
    ") had a missing ", .missing_kinds(rule, grouped), " and ",
    .plural(num$n_missing, "was", "were"), " excluded ",
    "before screening rather than by the criterion."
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
      "It removed none of the ", num$n_screened, " ",
      .plural(num$n_screened, "trial"), " it screened."
    ))
  }
  head <- paste0(
    "This removed ", num$n_excluded, " of the ", num$n_screened, " ",
    .plural(num$n_screened, "trial"), " it screened (",
    .fmt_pct(num$prop_excluded), ")"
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
  parts <- vapply(
    seq_len(n_stages),
    function(i) {
      paste0(
        "the ", .ordinal(i), " stage flagged ",
        sum(fits[[flagged[i]]], na.rm = TRUE), " of the ",
        sum(fits[[seen[i]]], na.rm = TRUE), " ",
        .plural(sum(fits[[seen[i]]], na.rm = TRUE), "trial"), " it saw"
      )
    },
    character(1)
  )
  clause <- .join_prose(parts)
  paste0(toupper(substring(clause, 1, 1)), substring(clause, 2), ".")
}

# One sentence per residual rule: how many of the trials it saw had a residual,
# or, for a planned stage, what will be done. `earlier` counts the stages that
# removed trials before it. Each item is a list of the text and whether
# `max_words` may drop it.
.residual_clauses <- function(rule, fits = NULL, prefix = "", earlier = 0L,
                              tense = "past") {
  parts <- .components(rule)
  if (!is.null(parts)) {
    staged <- inherits(rule, "rtprep_rule_then")
    found <- lapply(seq_along(parts), function(i) {
      .residual_clauses(
        parts[[i]], fits, paste0(prefix, "r", i, "_"),
        earlier + if (staged) i - 1L else 0L, tense
      )
    })
    return(unlist(found, recursive = FALSE))
  }
  if (inherits(rule, "rtprep_rule_residual_plan")) {
    # To trials, not "to the trials": a model fitted to a subset on purpose is
    # the author's to say.
    from_values <- !is.null(rule$source)
    lacked <- if (from_values) "value" else "residual"
    fate <- if (rule$unfitted == "drop") {
      "excluded"
    } else {
      "kept without being screened by this criterion"
    }
    tail <- paste0("a trial without a ", lacked, " will be ", fate, ".")
    text <- if (earlier == 0L) {
      paste0(toupper(substring(tail, 1, 1)), substring(tail, 2))
    } else {
      paste0(
        if (from_values) {
          "The values will be supplied for "
        } else {
          "The model will be fitted to "
        },
        "trials", .left_by_earlier(earlier, c("leaves", "leave")), "; ", tail
      )
    }
    return(list(list(text = text, optional = FALSE)))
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
  left <- .left_by_earlier(earlier, "left")
  if (n_without == 0L) {
    return(list(list(
      text = paste0(subject, "all ", n_with, " trials", left, "."),
      optional = TRUE
    )))
  }
  lacked <- if (is.null(rule$source)) "residual" else "value"
  list(list(text = paste0(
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
  ), optional = FALSE))
}

.left_by_earlier <- function(earlier, verb) {
  if (earlier == 0L) {
    ""
  } else if (earlier == 1L) {
    paste0(" the first stage ", verb[1L])
  } else {
    paste0(" the earlier stages ", verb[length(verb)])
  }
}

# The clauses about the trials of the residual stages as one element of the
# paragraph, with which of them `max_words` may drop.
.residual_text <- function(items) {
  if (length(items) == 0L) {
    return(NULL)
  }
  structure(
    vapply(items, function(i) i$text, ""),
    optional = vapply(items, function(i) i$optional, NA)
  )
}

# Where a criterion was computed. Without `n_cells` (a plan, written before
# there are cells to count) the count is left out, and a clause that needs the
# groups named is left out when they are not.
.grouping_clause <- function(rule, groups, n_cells = NULL) {
  planned <- is.null(n_cells)
  count <- function(what) if (planned) "" else paste0(" (", what, ")")
  cells <- paste0(n_cells, " cell", if (!planned && n_cells != 1L) "s")
  named <- !is.null(groups) && length(groups) > 0L
  # a hierarchical rule pools across the groups to shrink each one, so it is
  # not computed separately within them
  if (isTRUE(attr(rule, "grouped"))) {
    return(paste0(
      "estimated across all ", if (!planned) paste0(n_cells, " "),
      if (named && length(groups) == 1L) paste0(groups, " ") else "",
      "cells together"
    ))
  }
  if (!named && planned) {
    return(NULL)
  }
  where <- if (!named) {
    paste0("each of the ", n_cells, " groups")
  } else if (length(groups) == 1L) {
    paste0("each ", groups, " cell", count(cells))
  } else {
    paste0("each combination of ", .join_prose(groups), count(cells))
  }
  paste0("computed separately within ", where)
}

# Beside a criterion fixed outside the screen the grouping is a sentence of its
# own, about the criteria that were estimated, because attached to the rule
# sentence it would read as a statement about the residual criterion too.
.grouping_sentence <- function(rule, groups, n_cells = NULL, tense = "past") {
  scope <- .scope(rule, estimating = TRUE)
  clause <- .grouping_clause(rule, groups, n_cells)
  if (is.null(scope$subject) || is.null(clause)) {
    return(NULL)
  }
  be <- if (identical(tense, "future")) {
    "will be"
  } else if (scope$n > 1L) {
    "were"
  } else {
    "was"
  }
  paste0(scope$subject, " ", be, " ", clause, ".")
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
    # the sentence about the trials of a residual stage goes with the per-stage
    # counts only when it has nothing to say of an unscreened trial
    if (identical(nm, "stages") && !is.null(clauses$residuals)) {
      droppable <- attr(clauses$residuals, "optional")
      kept <- clauses$residuals[!droppable]
      clauses$residuals <- if (length(kept) > 0L) kept
    }
  }
  clauses[!vapply(clauses, is.null, logical(1))]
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
  # and a share short of everything must not read as all
  if (p < 1 && round(100 * p, 1) == 100) {
    return(">99.9%")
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
#'   proportion dropped per cell. A report made with `participants` adds
#'   `n_participants`, `n_participants_excluded`, `n_participants_kept` and
#'   `n_trials_final`, the numbers of participants and trials in the final
#'   sample (`NA` when the paragraph could not count trials). For a report of a participants table they are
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
