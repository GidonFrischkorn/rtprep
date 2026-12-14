# report_screening() for a rule alone: the plan of a screen, written before the
# data exist. Its sentences are built from the same parts as the report of a
# screen, in the future tense, and state no number that is not a parameter of
# the rule: there are no trials, cells or percentages to count yet.

#' @rdname report_screening
#' @export
report_screening.rtprep_rule <- function(x, groups = NULL, participants = NULL,
                                         table_by = NULL,
                                         citations = c("text", "pandoc"),
                                         policy = c("threshold",
                                                    "probabilistic"),
                                         threshold = 0.5, max_words = 300L,
                                         ...) {
  citations <- match.arg(citations)
  policy <- match.arg(policy)
  .check_scalar(threshold, "threshold", lower = 0, upper = 1)
  .check_count(max_words, "max_words")
  rule <- .refresh_rule(x)
  .check_plan_rule(rule)
  if (!is.null(groups)) {
    .check_groups(groups)
  }
  .check_table_by(table_by, groups)
  criteria <- if (!is.null(participants)) {
    .check_plan_participants(participants)
  }

  notes <- .rule_notes(rule)
  entries <- .rule_entries(rule)
  if (identical(citations, "pandoc")) {
    .check_pandoc_keys(rule, entries)
  }
  built <- .plan_clauses(
    rule, groups, criteria, table_by, entries, citations, policy, threshold
  )
  clauses <- .report_assemble(
    built$clauses, c("policy", "missing", "citations"), max_words
  )
  text <- paste(unlist(clauses), collapse = " ")
  if (is.null(clauses$citations)) {
    entries <- list()
  }

  structure(
    list(
      text = text,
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
      notes = c(notes, built$notes),
      tense = "future"
    ),
    class = "rtprep_report"
  )
}

# A plan is written before the data exist, so a rule that was built from data
# (one value per trial: the oracle's labels, a model's residuals) has no place
# in it.
.check_plan_rule <- function(rule) {
  for (r in .leaf_rules(rule)) {
    if (length(.per_trial_lengths(r)) == 0L) next
    stop(
      "A plan is written before the data exist, and the rule '", r$label,
      "' was built from data: it carries one value per trial. ",
      if (inherits(r, "rtprep_rule_residual")) {
        paste0(
          "Describe a residual stage with plan_residual(), and build ",
          "rule_residual() once the model is fitted."
        )
      } else {
        "Report the screen itself once it has run."
      },
      call. = FALSE
    )
  }
  invisible(NULL)
}

.check_plan_participants <- function(participants) {
  .stopif(
    inherits(participants, "rtprep_participants"),
    paste0(
      "'participants' is the table from screen_participants(), which a plan ",
      "cannot have. Pass the criteria, such as participant_lost(0.2), or a ",
      "list of them."
    )
  )
  .check_criteria(participants)
}

.plan_clauses <- function(rule, groups, criteria, table_by, entries,
                          citations, policy, threshold) {
  scoped <- .fitted_outside(rule)
  notes <- character()
  out <- list()
  grouping <- .estimates_per_group(rule)
  clause <- if (grouping) .grouping_clause(rule, groups)
  out$rule <- paste0(
    .rule_sentence(rule, 1L, "future"),
    if (!scoped && !is.null(clause)) paste0(", ", clause),
    "."
  )
  if (grouping && scoped) {
    out$grouping <- .grouping_sentence(rule, groups, NULL, "future")
  }
  if (grouping && is.null(clause)) {
    notes <- c(notes, paste0(
      "The rule estimates its criterion per group; name the groups with ",
      "'groups' to say where."
    ))
  }

  people <- if (!is.null(criteria)) .plan_participants(criteria)
  notes <- c(notes, people$notes)
  if (!inherits(rule, "rtprep_rule_none")) {
    out$residuals <- .residual_text(
      .residual_clauses(rule, NULL, tense = "future")
    )
    out$missing <- paste0(
      "Trials with a missing response time",
      if (!is.null(groups)) " or grouping key",
      " will be excluded before screening rather than by the criterion."
    )
    out$accuracy <- .accuracy_clause(rule, "future")
    if (identical(policy, "probabilistic")) {
      out$policy <- paste0(
        "Each trial will be kept or dropped by a single draw against its ",
        "probability of being a valid decision trial."
      )
    } else if (!isTRUE(all.equal(threshold, 0.5))) {
      out$policy <- paste0(
        "Trials will be kept where the probability of being a valid decision ",
        "trial exceeds ", .fmt(threshold), "."
      )
    }
  }
  out$participants <- people$text
  if (!inherits(rule, "rtprep_rule_none")) {
    out$reported <- paste0(
      "The number and percentage of excluded trials will be reported",
      if (!is.null(table_by)) paste0(" per ", .join_prose(table_by)), "."
    )
  }
  if (!is.null(criteria)) {
    out$reported_participants <- paste0(
      "The number of participants excluded, by criterion, and the numbers of ",
      "participants and trials remaining will be reported."
    )
  }
  if (length(entries) > 0L) {
    out$citations <- .citation_clause(rule, entries, citations)
  }
  list(clauses = out, notes = notes)
}

.plan_participants <- function(criteria) {
  built <- lapply(
    criteria, .participant_clause,
    n = NULL, fit = NULL, has_keep = TRUE, planned = TRUE
  )
  list(
    text = paste0(
      "Participants will be excluded: ",
      paste(vapply(built, function(b) b$text, ""), collapse = "; "), "."
    ),
    notes = unlist(lapply(built, function(b) b$notes), use.names = FALSE)
  )
}
