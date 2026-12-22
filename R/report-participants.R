# report_screening() for the table of screen_participants().
#
# Every sentence is built from the criterion objects and the columns, so the
# paragraph cannot disagree with the table. Participants and trials are counted
# in digits, and no criterion cites a source: the rule inside participant_rt()
# has references that describe it as a criterion for trials, and the paragraph
# says so in a note instead of citing them.

#' @rdname report_screening
#' @export
report_screening.rtprep_participants <- function(x, max_words = 300L,
                                                 citations = c(
                                                   "text", "pandoc"
                                                 ), ...) {
  citations <- .match_choice(citations)
  .check_count(max_words, "max_words")
  parts <- .participants_parts(x)
  sentences <- .report_assemble(
    parts$sentences, c("not_evaluated", "overlap"), max_words
  )
  text <- paste(unlist(sentences), collapse = " ")
  numbers <- parts$numbers

  structure(
    list(
      text = text,
      n_participants = numbers$n,
      n_participants_excluded = numbers$n_excluded,
      prop_participants_excluded = numbers$n_excluded / numbers$n,
      n_participants_kept = numbers$n - numbers$n_excluded,
      criteria = numbers$criteria,
      n_overlap = numbers$n_overlap,
      n_trials = numbers$n_trials,
      n_trials_excluded = numbers$n_trials_excluded,
      n_missing_id = numbers$n_missing_id,
      fits = attr(x, "fits"),
      references = character(),
      bibliography = utils::bibentry(),
      words = .word_count(text),
      notes = parts$notes
    ),
    class = "rtprep_report"
  )
}

# The sentences and numbers of the participants paragraph, before any length
# guard, for the paragraph of the table alone and for the one that follows a
# trial screen.
.participants_parts <- function(x) {
  input <- attr(x, "input")
  criteria <- attr(x, "criteria")
  fits <- attr(x, "fits")
  keep_cols <- paste0(".keep_", names(criteria))
  # the added sentence is for a table that only repeats an id; one the row
  # count or the columns already gave away keeps the plain text
  repeated <- anyDuplicated(x$id) > 0L &&
    .participants_intact(x, check_id = FALSE)
  .stopif(
    !.participants_intact(x),
    paste0(
      "This table was subset or rebuilt after screen_participants() made it, ",
      "so its counts would describe participants that are no longer here. ",
      "Report first, subset afterwards.",
      if (repeated) " It also lists the same participant more than once."
    )
  )

  n_part <- nrow(x)
  n_excl <- sum(!x$.keep)
  failed_by <- vapply(keep_cols, function(col) !x[[col]], logical(nrow(x)))
  failed_by <- matrix(failed_by, nrow = nrow(x))
  n_failed <- colSums(failed_by)
  n_failed_only <- colSums(failed_by & rowSums(failed_by) == 1L)
  n_overlap <- sum(rowSums(failed_by) > 1L)
  n_trials <- sum(x$n_trials)
  n_trials_excluded <- sum(x$n_trials[!x$.keep])

  summary_table <- data.frame(
    criterion = names(criteria),
    label = vapply(criteria, function(cr) cr$label, character(1)),
    n_evaluated = fits$n_evaluated,
    n_failed = unname(n_failed),
    n_failed_only = unname(n_failed_only),
    stringsAsFactors = FALSE, row.names = NULL
  )

  notes <- character()
  clauses <- list()
  for (i in seq_along(criteria)) {
    if (n_failed[[i]] == 0L) next
    built <- .participant_clause(
      criteria[[i]], n_failed[[i]], fits[i, , drop = FALSE], input$keep
    )
    clauses[[length(clauses) + 1L]] <- built$text
    notes <- c(notes, built$notes)
  }

  none <- names(criteria)[n_failed == 0L]
  if (length(none) > 0L) {
    notes <- c(notes, paste0(
      "The ", .plural(length(none), "criterion", "criteria"), " ",
      paste(none, collapse = ", "), " ",
      .plural(length(none), "was", "were"), " set and excluded nobody."
    ))
  }
  rt_keys <- unique(unlist(lapply(criteria, function(cr) {
    if (cr$type == "rt") .participant_rule_traits(cr$rule)$references
  })))
  if (length(rt_keys) > 0L) {
    notes <- c(notes, paste0(
      "The rule inside participant_rt() has references (",
      paste(rt_keys, collapse = ", "),
      ") that describe it as a criterion for trials; they are not cited for ",
      "participants. report_screening() on a trial screen with that rule ",
      "lists them."
    ))
  }

  sentences <- list()
  sentences$total <- paste0(
    "Participant-level criteria were applied to ", n_part, " ",
    .plural(n_part, "participant"), "; ",
    if (n_excl == 0L) {
      "none was excluded"
    } else {
      paste0(
        n_excl, " (", .fmt_pct(n_excl / n_part), ") ",
        .plural(n_excl, "was", "were"), " excluded"
      )
    },
    if (length(clauses) > 0L) {
      paste0(": ", paste(unlist(clauses), collapse = "; "))
    },
    "."
  )
  if (!isTRUE(input$keep)) {
    sentences$passed <- paste0(
      "No trial-level screen was passed in, so the criteria were computed on ",
      "the trials as given."
    )
  }
  if (n_overlap > 0L) {
    sentences$overlap <- paste0(
      n_overlap, " ", .plural(n_overlap, "participant"), " met more than one ",
      "criterion, so these counts add to more than the total."
    )
  }
  unevaluated <- fits$n_evaluated < n_part
  if (any(unevaluated)) {
    gone <- n_part - fits$n_evaluated[unevaluated]
    sentences$not_evaluated <- paste(paste0(
      "The ", names(criteria)[unevaluated], " criterion could not be ",
      "evaluated for ", gone, " ", .plural(gone, "participant"), ", ",
      .plural(gone, "who was", "who were"), " kept."
    ), collapse = " ")
  }
  sentences$left <- if (n_part - n_excl == 0L) {
    "No participant remained."
  } else {
    paste0(
      "The remaining ", n_part - n_excl, " ",
      .plural(n_part - n_excl, "participant"), " contributed ",
      n_trials - n_trials_excluded, " of the ", n_trials, " trials."
    )
  }
  if (input$n_missing_id > 0L) {
    m <- input$n_missing_id
    sentences$missing_id <- paste0(
      m, " ", .plural(m, "trial"), " carried no participant identifier and ",
      .plural(m, "is", "are"), " in none of these counts."
    )
  }
  list(
    sentences = sentences,
    numbers = list(
      n = n_part, n_excluded = n_excl, criteria = summary_table,
      n_overlap = n_overlap, n_trials = n_trials,
      n_trials_excluded = n_trials_excluded,
      n_missing_id = input$n_missing_id
    ),
    notes = notes
  )
}

.fmt_seconds <- function(x) {
  r <- round(x, 2)
  .fmt(if (r == 0) signif(x, 2) else r)
}

# `n` is the number of participants a criterion excluded; without it (a plan)
# the clause is the criterion alone, in the present tense where it speaks of
# the trials.
.participant_clause <- function(cr, n, fit, has_keep, planned = FALSE) {
  count <- if (planned) "" else paste0(n, " ")
  where <- if (isTRUE(has_keep) && !is.null(cr$trials)) {
    paste0(
      if (planned) ", to be computed over " else ", computed over ",
      if (cr$trials == "kept") {
        if (planned) {
          "the trials the trial-level screen will keep"
        } else {
          "the trials the trial-level screen kept"
        }
      } else {
        "all trials"
      }
    )
  } else {
    ""
  }
  notes <- character()
  text <- switch(cr$type,
    accuracy = paste0(count, "for accuracy below ", .fmt(cr$min), where),
    chance = paste0(
      count, "for accuracy not above the chance rate of ", .fmt(cr$chance),
      " (one-sided exact binomial test, alpha = ", .fmt(cr$alpha), ")", where
    ),
    guessing = paste0(
      count, "for accuracy consistent with guessing at a chance rate of ",
      .fmt(cr$chance), " (Bayes factor for chance above ", .fmt(cr$bf),
      ", Beta(", .fmt(cr$prior_alpha), ", ", .fmt(cr$prior_beta), ") prior)",
      where
    ),
    lost = paste0(
      count, if (planned) "for more than " else "because more than ",
      .fmt(100 * cr$max), "% of their trials ",
      if (!planned) "were ", "not kept by the trial-level screen"
    ),
    trials = paste0(
      count, "for fewer than ", .fmt(cr$min), " ",
      .plural(cr$min, "trial"),
      if (isTRUE(has_keep)) " left",
      if (cr$per == "cell") " in at least one cell"
    ),
    rt = {
      traits <- .participant_rule_traits(cr$rule)
      if (traits$named_by_label) {
        notes <- paste0(
          "The rule \"", cr$rule$label, "\" inside participant_rt() is named ",
          "by its label, because ",
          if (traits$composite) {
            "a combined rule's description speaks of trials."
          } else {
            "it is not from rtprep's own roster."
          }
        )
      }
      # the rule transforms what it is given, which here is one statistic per
      # participant, and the phrase alone would read as a transformation of
      # trials
      moved <- !traits$composite && !is.null(cr$rule$transform) &&
        cr$rule$transform != "none"
      paste0(
        count,
        if (planned) "for the participants' " else "when the participants' ",
        cr$stat, " response times",
        if (cr$correct_only) " on correct trials",
        if (planned) " screened with " else " were screened with ",
        traits$phrase,
        if (moved) {
          paste0(
            ", the transformation being applied to each participant's ",
            cr$stat, " and not to their trials"
          )
        },
        .participant_bounds(fit, traits$composite), where
      )
    }
  )
  list(text = text, notes = notes)
}

# Bounds are printed only where they say something: a lower bound that is not
# positive or an upper bound that is infinite is no bound, and a composite
# reports its bounds per component, which a clause cannot hold.
.participant_bounds <- function(fit, composite) {
  if (composite || !all(c("lower", "upper") %in% names(fit))) {
    return("")
  }
  lower <- suppressWarnings(as.numeric(fit$lower))
  upper <- suppressWarnings(as.numeric(fit$upper))
  has_lower <- length(lower) == 1L && is.finite(lower) && lower > 0
  has_upper <- length(upper) == 1L && is.finite(upper)
  if (has_lower && has_upper) {
    paste0(" (bounds ", .fmt_seconds(lower), " to ", .fmt_seconds(upper), " s)")
  } else if (has_upper) {
    paste0(" (no lower bound; upper bound ", .fmt_seconds(upper), " s)")
  } else if (has_lower) {
    paste0(" (lower bound ", .fmt_seconds(lower), " s; no upper bound)")
  } else {
    ""
  }
}
