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

.rule_sentence <- function(x, depth = 1L) {
  verb <- sub("^rtprep_rule_", "", class(x)[1L])
  if (is.null(.components(x))) {
    return(if (identical(verb, "none")) {
      "No screening rule was applied to the response times"
    } else {
      paste0("Response times were screened with ", .rule_phrase(x, depth + 1L))
    })
  }
  parts <- .component_phrases(x, depth)
  switch(verb,
    all = paste0(
      "Response times were screened with ", .join_prose(parts, "or"),
      ", a trial being excluded when ",
      if (length(parts) == 2L) "either" else "any", " of them flagged it"
    ),
    any = paste0(
      "Response times were screened with ", .join_prose(parts, "and"),
      ", a trial being excluded only when ",
      if (length(parts) == 2L) "both" else "all", " of them flagged it"
    ),
    then = paste0(
      "Response times were screened in ",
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
        ", each stage estimated on the trials the previous stages left"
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
