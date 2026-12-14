# Turning a rule into running prose, for report_screening().
#
# A leaf rule brings its own wording in its `phrase` attribute; only a
# combination of rules is worded here, because its text depends on how it
# nests. Two shapes of the same fact are needed:
#
#   .rule_phrase()   a noun phrase, no capital and no full stop, so it can be
#                    embedded in a larger clause or in another rule's phrase
#   .rule_sentence() a sentence without its terminal stop, so the assembler can
#                    append the grouping clause

.rule_phrase <- function(x, depth = 1L) {
  verb <- sub("^rtprep_rule_", "", class(x)[1L])
  # A composite nested inside another composite. Past two levels of nesting the
  # coordinate embedding stops being parseable English ("trials flagged by
  # either the combination of the combination of ..."), so the phrase falls
  # back to the rule's own label. That is lossless: .compose_rule() builds the
  # label recursively from the components' labels, and it is the string in the
  # .rule column, so a reader can match it to the code and to ?rules_compose.
  if (is.null(.components(x)) || depth >= 3L) {
    return(attr(x, "phrase") %||% paste0("the rule \"", x$label, "\""))
  }
  parts <- .component_phrases(x, depth)
  switch(verb,
    all = .join_prose(parts, "or"),
    any = paste0(
      if (length(parts) == 2L) "both " else "all of ",
      .join_prose(parts, "and")
    ),
    then = paste0(
      parts[1L], " followed by ", .join_prose(parts[-1L], "then"),
      if (!.fitted_outside(x)) ", estimated on the survivors"
    )
  )
}

.rule_sentence <- function(x, depth = 1L, tense = "past") {
  verb <- sub("^rtprep_rule_", "", class(x)[1L])
  future <- identical(tense, "future")
  screened <- if (future) {
    "Response times will be screened"
  } else {
    "Response times were screened"
  }
  if (is.null(.components(x))) {
    return(if (identical(verb, "none")) {
      paste0(
        "No screening rule ", if (future) "will be" else "was",
        " applied to the response times"
      )
    } else {
      paste0(screened, " with ", .rule_phrase(x, depth + 1L))
    })
  }
  parts <- .component_phrases(x, depth)
  flagged <- if (future) "flag it" else "flagged it"
  switch(verb,
    all = paste0(
      screened, " with ", .join_prose(parts, "or"),
      ", a trial being excluded when ",
      if (length(parts) == 2L) "either" else "any", " of them ",
      if (future) "flags it" else flagged
    ),
    any = paste0(
      screened, " with ", .join_prose(parts, "and"),
      ", a trial being excluded only when ",
      if (length(parts) == 2L) "both" else "all", " of them ", flagged
    ),
    then = paste0(
      screened, " in ",
      if (length(parts) <= 12L) {
        c(
          "one", "two", "three", "four", "five", "six",
          "seven", "eight", "nine", "ten", "eleven", "twelve"
        )[length(parts)]
      } else {
        length(parts)
      },
      " stages: ", parts[1L], ", then ",
      paste(parts[-1L], collapse = ", then "),
      # a criterion fixed outside the screen was not estimated on them
      if (!.fitted_outside(x)) {
        paste0(
          ", each stage estimated on the trials the previous stages ",
          if (future) "leave" else "left"
        )
      }
    )
  )
}

.component_phrases <- function(x, depth) {
  vapply(x$rules, function(r) .rule_phrase(r, depth + 1L), character(1))
}

# Composite nesting only, so a flat rule is 0 whatever it is wrapped in:
# then(a, b) is 1, all(then(a, b), c) is 2. `.rule_phrase()` falls back
# to the label at depth 3, which is exactly when this reaches 3.
.rule_depth <- function(rule) {
  if (is.null(.components(rule))) {
    return(0L)
  }
  1L + max(vapply(rule$rules, .rule_depth, integer(1)))
}

.ordinal <- function(i) {
  ordinals <- c(
    "first", "second", "third", "fourth", "fifth", "sixth",
    "seventh", "eighth", "ninth", "tenth", "eleventh", "twelfth"
  )
  if (i <= 12L) ordinals[i] else paste0(i, "th")
}

# Beside a criterion fixed outside the screen, the sentences that speak for
# "the criteria" (where they were computed, whether they read accuracy, what
# describes them) are about the other criteria only. This says which: NULL
# when no component was fitted outside, otherwise the subject of the sentence
# and its number. `estimating` restricts it to the criteria that estimate
# something, for the sentence about where that was done.
.scope <- function(rule, estimating = FALSE) {
  if (!.fitted_outside(rule)) {
    return(NULL)
  }
  counts <- function(r) {
    isTRUE(attr(r, "fitted_outside")) ||
      (estimating && identical(attr(r, "estimates"), FALSE))
  }
  leaves <- .leaf_rules(rule)
  outside <- Filter(function(r) isTRUE(attr(r, "fitted_outside")), leaves)
  n_others <- sum(!vapply(leaves, counts, NA))
  if (n_others == 0L) {
    return(list(n = 0L, subject = NULL))
  }
  parts <- rule$rules
  single_stages <- all(vapply(parts, function(p) is.null(.components(p)), NA))
  if (inherits(rule, "rtprep_rule_then") && single_stages) {
    idx <- which(!vapply(parts, counts, NA))
    return(list(n = length(idx), subject = if (length(idx) == 1L) {
      paste0("The ", .ordinal(idx), " stage's criterion")
    } else {
      paste0(
        "The criteria of the ", .join_prose(vapply(idx, .ordinal, "")),
        " stages"
      )
    }))
  }
  from_values <- vapply(outside, function(r) !is.null(r$source), NA)
  kind <- if (!any(from_values)) {
    "residuals"
  } else if (all(from_values)) {
    "the supplied values"
  } else {
    "residuals and on supplied values"
  }
  many <- length(outside) > 1L
  list(n = n_others, subject = paste0(
    "Apart from the ", if (many) "criteria" else "criterion", " on ", kind,
    ", the criteri", if (n_others > 1L) "a" else "on"
  ))
}

# "was" or "were" in the tense of the paragraph; `be` is the form that agrees
# with the number of criteria the sentence speaks for.
.be <- function(many, tense) {
  if (identical(tense, "future")) "will be" else if (many) "were" else "was"
}
