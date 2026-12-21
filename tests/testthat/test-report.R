# Tests for report_screening().
#
# The paragraph is prose, so most of what matters here is that the numbers in it
# are the numbers in the fits table and that no branch produces a sentence with
# an "NA" or a dangling range in it.

screened <- function(rule, data = .engine_data(), grouped = TRUE,
                     needs_response = FALSE, ...) {
  suppressWarnings(rt_screen(
    data$rt, rule,
    response = if (needs_response) data$response else NULL,
    .by = if (grouped) list(participant = data$id) else NULL,
    ...
  ))
}

test_that("every rule in the roster gets a real phrase and resolvable refs", {
  # The point of the completeness check: a rule built without a phrase would
  # fall back to its label, which is legible but is not a description, and the
  # paragraph would say nothing about what the rule does.
  for (nm in names(.engine_roster())) {
    spec <- .engine_roster()[[nm]]
    rep <- report_screening(screened(
      spec$rule,
      grouped = isTRUE(spec$grouped),
      needs_response = isTRUE(spec$needs_response)
    ))
    expect_type(rep$text, "character")
    expect_length(rep$text, 1L)
    expect_false(is.na(rep$text))
    expect_true(nzchar(rep$text))
    expect_no_match(rep$text, "the rule \"", info = nm)

    # every key the paragraph cites resolves to a stored reference and is
    # written as author-year
    expect_length(rep$bibliography, length(rep$references))
    for (i in seq_along(rep$references)) {
      entry <- rep$bibliography[[i]]
      expect_s3_class(entry, "bibentry")
      # the paragraph cites this key as "<first author> ... (<year>)"
      expect_match(
        rep$text,
        paste0(entry$author[[1]]$family, "[^()]*\\(", entry$year, "\\)"),
        info = paste(nm, rep$references[i])
      )
    }
  }
})

test_that("the rules with no published reference are named, not skipped", {
  # Asserted by name so that giving one of them a reference later is a visible
  # test change rather than a silent one.
  oracle <- rule_oracle(.engine_data()$contaminant)
  for (rule in list(rule_none(), rule_hierarchical(2.5, n0 = 20), oracle)) {
    rep <- report_screening(screened(rule))
    expect_identical(rep$references, character(), info = rule$label)
    expect_no_match(rep$text, "described by", info = rule$label)
  }
})

test_that("the missing-data clause names what the screen could not use", {
  withr::local_seed(11)
  n <- 300
  rt <- rexp(n, 3) + 0.3
  response <- rbinom(n, 1, 0.8)
  response[c(5, 50, 90)] <- NA
  no_groups <- suppressWarnings(
    rt_screen(rt, rule_ewma(), response = response)
  )
  text <- report_screening(no_groups)$text
  expect_match(text, "had a missing response time or response and were",
    fixed = TRUE
  )
  expect_false(grepl("grouping key", text, fixed = TRUE))

  rt[7] <- NA
  with_groups <- suppressWarnings(
    rt_screen(rt, rule_ewma(), response = response, .by = list(id = rep(1:3, 100)))
  )
  expect_match(report_screening(with_groups)$text,
    "had a missing response time, grouping key, or response and were",
    fixed = TRUE
  )

  # a grouping vector without a name is a grouping all the same
  unnamed <- suppressWarnings(
    rt_screen(rt, rule_cutoff(0.2, 5), .by = rep(1:3, 100))
  )
  expect_match(report_screening(unnamed)$text,
    "had a missing response time or grouping key and was",
    fixed = TRUE
  )

  only_rt <- suppressWarnings(rt_screen(rt, rule_cutoff(0.2, 5)))
  expect_match(report_screening(only_rt)$text,
    "had a missing response time and was excluded",
    fixed = TRUE
  )
})

test_that("a report and a plan list their fields in the documented order", {
  shared <- c(
    "rule", "rule_label", "group_names", "needs_response", "grouped",
    "policy", "threshold", "references", "bibliography", "words", "notes",
    "tense"
  )
  plan <- report_screening(rule_cutoff(0.2, 3))
  expect_identical(names(plan), c("text", shared))
  past <- report_screening(rt_screen(rt_example$rt, rule_cutoff(0.2, 3)))
  expect_identical(
    names(past),
    c(
      "text", "n_trials", "n_missing", "n_screened", "n_excluded",
      "prop_excluded", "reasons", "cells", "fits", shared, "counts"
    )
  )
})

test_that("the missing-data sentence agrees with one missing trial", {
  one <- report_screening(
    rt_screen(c(rep(c(0.4, 0.5, 0.6, 0.7), 25), NA), rule_cutoff(0.2, 3))
  )$text
  expect_match(
    one,
    "A further 1 of 101 trials (1.0%) had a missing response time and was ",
    fixed = TRUE
  )
  expect_false(grepl("and were excluded", one, fixed = TRUE))

  two <- report_screening(
    rt_screen(c(rep(c(0.4, 0.5, 0.6, 0.7), 25), NA, NA), rule_cutoff(0.2, 3))
  )$text
  expect_match(
    two,
    "A further 2 of 102 trials (2.0%) had a missing response time and were ",
    fixed = TRUE
  )
})

test_that("the sentence on nothing removed agrees with one trial", {
  one <- report_screening(rt_screen(0.5, rule_cutoff(0.2, 3)))$text
  expect_match(one, "It removed none of the 1 trial it screened.", fixed = TRUE)
  expect_false(grepl("1 trials", one, fixed = TRUE))

  two <- report_screening(rt_screen(c(0.5, 0.6), rule_cutoff(0.2, 3)))$text
  expect_match(two, "It removed none of the 2 trials it screened.",
    fixed = TRUE
  )
})

test_that("the sentence on the reasons agrees with a count of one", {
  rt <- c(0.05, rep(0.5, 60), 4, 5)
  one <- report_screening(rt_screen(rt, rule_cutoff(0.2, 3)))$text
  expect_match(one, "2 were slow trials and 1 was a fast trial.", fixed = TRUE)
  expect_false(grepl("1 were fast trials", one, fixed = TRUE))

  many <- report_screening(
    rt_screen(c(0.05, 0.06, rt[-1]), rule_cutoff(0.2, 3))
  )$text
  expect_match(many, "2 were fast trials and 2 were slow trials.", fixed = TRUE)
})

# a screen whose rule gives the same reason to the first `n` trials
reasoned <- function(code, n, total = 200) {
  rt <- seq(0.1, 1.2, length.out = total)
  hit <- seq_len(total) <= n
  rule <- rule_custom("hits", function(rt) {
    list(prob = as.numeric(!hit), reason = ifelse(hit, code, NA), fit = NULL)
  })
  report_screening(rt_screen(rt, rule))$text
}

test_that("every built-in reason has a singular phrase for a count of one", {
  mixed <- function(code) {
    rt <- seq(0.1, 1.2, length.out = 200)
    rule <- rule_custom("hits", function(rt) {
      list(
        prob = as.numeric(!seq_along(rt) %in% 1:3),
        reason = ifelse(seq_along(rt) == 1, code,
                        ifelse(seq_along(rt) %in% 2:3, "too_fast", NA)),
        fit = NULL
      )
    })
    report_screening(rt_screen(rt, rule))$text
  }
  expect_match(mixed("too_slow"), "2 were fast trials and 1 was a slow trial.",
    fixed = TRUE
  )
  expect_match(
    mixed("contaminant"),
    "2 were fast trials and 1 was a trial flagged as a contaminant.",
    fixed = TRUE
  )
  expect_match(
    mixed("not_fitted"),
    "2 were fast trials and 1 was a trial the model was not fitted to.",
    fixed = TRUE
  )

  d <- rt_example
  d$log_rt <- log(d$rt)
  some <- rep(TRUE, nrow(d))
  some[7] <- FALSE
  fit <- stats::lm(log_rt ~ id, data = d[some, ])
  values <- stats::residuals(stats::lm(log_rt ~ id, data = d))[some]
  from_values <- rule_residual(values, keep = some, source = "values")
  from_model <- rule_residual(fit, keep = some)
  expect_match(
    report_screening(rt_screen(d$rt, from_values))$text,
    "1 was a trial without a value.",
    fixed = TRUE
  )
  expect_match(
    report_screening(rt_screen(d$rt, rule_all(from_model, from_values)))$text,
    "1 was a trial without a residual or a value.",
    fixed = TRUE
  )
})

test_that("one exclusion under a built-in reason reads in the singular", {
  expect_match(reasoned("too_slow", 1), "The exclusion was a slow trial.",
    fixed = TRUE
  )
  expect_match(reasoned("too_slow", 2), "All the exclusions were slow trials.",
    fixed = TRUE
  )
})

test_that("a reason with no singular phrase keeps its text at one trial", {
  expect_match(reasoned("lapse", 1), "All the exclusions were lapse.",
    fixed = TRUE
  )
  expect_match(reasoned("outliers", 1), "All the exclusions were outliers.",
    fixed = TRUE
  )
  rule <- rule_custom("hits", function(rt) {
    list(
      prob = as.numeric(!seq_along(rt) %in% 1:4),
      reason = ifelse(seq_along(rt) == 1, "lapse",
                      ifelse(seq_along(rt) == 2, "outliers",
                             ifelse(seq_along(rt) %in% 3:4, "too_fast", NA))),
      fit = NULL
    )
  })
  rt <- seq(0.1, 1.2, length.out = 200)
  text <- report_screening(rt_screen(rt, rule))$text
  expect_match(
    text, "2 were fast trials, 1 were lapse, and 1 were outliers.",
    fixed = TRUE
  )
})

test_that("a stage, a first sentence and a count agree with one trial", {
  stages <- report_screening(
    rt_screen(0.5, rule_then(rule_cutoff(0.2, 3), rule_cutoff(0.3, 2)))
  )$text
  expect_match(stages, "flagged 0 of the 1 trial it saw and the second stage",
    fixed = TRUE
  )
  expect_match(stages, "second stage flagged 0 of the 1 trial it saw.",
    fixed = TRUE
  )
  expect_false(grepl("1 trials", stages, fixed = TRUE))
  two <- report_screening(
    rt_screen(c(0.5, 0.6), rule_then(rule_cutoff(0.2, 3), rule_cutoff(0.3, 2)))
  )$text
  expect_match(two, "flagged 0 of the 2 trials it saw", fixed = TRUE)

  all_gone <- report_screening(rt_screen(0.1, rule_cutoff(0.2, 3)))$text
  expect_match(all_gone, "This removed 1 of the 1 trial it screened (100.0%).",
    fixed = TRUE
  )
  expect_false(grepl("1 trials", all_gone, fixed = TRUE))
  lone <- report_screening(rt_screen(NA_real_, rule_cutoff(0.2, 3)))$text
  expect_match(
    lone,
    "The 1 trial had no usable response time and grouping key, so the ",
    fixed = TRUE
  )
  both_missing <- rt_screen(c(NA_real_, NA_real_), rule_cutoff(0.2, 3))
  several <- report_screening(both_missing)$text
  expect_match(
    several,
    "None of the 2 trials had a usable response time and grouping key",
    fixed = TRUE
  )
  none_rule <- report_screening(rt_screen(NA_real_, rule_none()))$text
  expect_match(none_rule, "A further 1 of 1 trial (100.0%) had a missing",
    fixed = TRUE
  )
  other <- report_screening(rt_screen(c(NA, 0.5, 0.6), rule_none()))$text
  expect_match(other, "A further 1 of 3 trials (33.3%)", fixed = TRUE)
})

test_that("an unknown key is an error rather than a silent gap", {
  expect_error(.ref_entry("nosuchkey"), "No stored reference")
})

test_that("the counts agree with the fits table", {
  scr <- screened(rule_sd(2.5))
  rep <- report_screening(scr)
  fits <- attr(scr, "fits")

  expect_identical(rep$n_excluded, sum(fits$n_dropped))
  expect_identical(rep$n_screened, sum(fits$n_trials))
  expect_identical(rep$n_trials, nrow(scr))
  expect_identical(rep$n_missing + rep$n_screened, rep$n_trials)
  # the trap: sum(!.keep) counts the missing trials, which the rule never saw
  expect_identical(rep$n_excluded + rep$n_missing, sum(!scr$.keep))
  expect_gt(rep$n_missing, 0L)
})

test_that("missing trials are reported apart from the rule's exclusions", {
  rep <- report_screening(screened(rule_sd(2.5)))
  expect_match(rep$text, "missing response time or grouping key")
  expect_match(rep$text, paste0("A further ", rep$n_missing, " of "))
})

test_that("an unfitted cell is excluded from the range, not printed into it", {
  # .engine_data() has a group observed nowhere, so prop_dropped carries an NA
  # row. Asserting only that "NA" is absent from the text is too weak: the
  # formatter turns NA into "not defined", so a paragraph can be nonsense
  # without containing the letters. The count is what encodes the claim.
  for (nm in names(.engine_roster())) {
    spec <- .engine_roster()[[nm]]
    scr <- screened(
      spec$rule,
      grouped = isTRUE(spec$grouped),
      needs_response = isTRUE(spec$needs_response)
    )
    rep <- report_screening(scr)
    fits <- attr(scr, "fits")

    expect_identical(
      rep$cells$fitted, sum(!is.na(fits$prop_dropped)),
      info = nm
    )
    expect_identical(rep$cells$n, nrow(fits), info = nm)
    expect_no_match(rep$text, "NA", fixed = TRUE, info = nm)
    expect_no_match(rep$text, "NaN", fixed = TRUE, info = nm)
    expect_no_match(rep$text, "not defined", fixed = TRUE, info = nm)
  }

  # the empty cell is real, so the paragraph owes the reader a word about it
  grouped <- report_screening(screened(rule_sd(2.5)))
  expect_gt(grouped$cells$n, grouped$cells$fitted)
  expect_match(grouped$text, "had no usable trials")
})

test_that("a range is only reported when there is a range to report", {
  # nothing removed: no range, and no dangling note about the empty cells
  rep <- report_screening(screened(rule_cutoff(0.001)))
  expect_identical(rep$n_excluded, 0L)
  expect_no_match(rep$text, "between")
  expect_no_match(rep$text, "not counted in that range")

  # one cell: a range over it is not a range
  one <- report_screening(screened(rule_sd(2.5), grouped = FALSE))
  expect_identical(one$cells$n, 1L)
  expect_no_match(one$text, "between")
})

test_that("row subsetting is an error, not a quietly wrong paragraph", {
  scr <- screened(rule_sd(2.5))
  expect_error(
    report_screening(scr[scr$.keep, ]), "row subsetting"
  )
  # column subsetting keeps the fits table, so it still reports
  expect_s3_class(report_screening(scr[, ]), "rtprep_report")
})

test_that("the composites each get their own prose shape", {
  by_id <- list(participant = .engine_data()$id)

  staged <- report_screening(screened(
    rule_then(rule_cutoff(0.2), rule_sd(2.5))
  ))
  expect_match(staged$text, "screened in two stages")
  expect_match(
    staged$text,
    paste0(
      "with every criterion that is estimated computed on the trials the ",
      "previous stages left"
    ),
    fixed = TRUE
  )
  expect_no_match(staged$text, "each stage estimated")

  union <- report_screening(screened(rule_all(rule_cutoff(0.2), rule_sd(2.5))))
  expect_match(union$text, "excluded when either of them flagged it")

  inter <- report_screening(screened(rule_any(rule_mad(2.5), rule_iqr(1.5))))
  expect_match(inter$text, "excluded only when both of them flagged it")

  nested <- report_screening(screened(
    rule_all(rule_then(rule_cutoff(0.2), rule_sd(2.5)), rule_iqr(1.5))
  ))
  expect_match(nested$text, "followed by")
  expect_match(
    nested$text, "with its estimated criteria computed on the survivors",
    fixed = TRUE
  )
})

test_that("a rule nested more than two deep falls back to its label", {
  deep <- rule_all(
    rule_then(rule_all(rule_mad(2.5), rule_iqr()), rule_cutoff(0.2)),
    rule_sd(3)
  )
  rep <- report_screening(screened(deep))
  expect_match(rep$text, 'the rule "all(sd(2.5, median, mad), iqr(1.5))"',
    fixed = TRUE
  )
  expect_match(paste(rep$notes, collapse = " "), "nests more than two levels")
  # the fallback exists so the paragraph stays a paragraph
  expect_lt(rep$words, 300L)
})

test_that("the staged counts come from the fits table", {
  scr <- screened(rule_then(rule_cutoff(0.3), rule_sd(2.5)))
  fits <- attr(scr, "fits")
  rep <- report_screening(scr)

  expect_match(rep$text, paste0(
    "The first stage flagged ", sum(fits$r1_n_flagged, na.rm = TRUE),
    " of the ", sum(fits$r1_n_seen, na.rm = TRUE)
  ), fixed = TRUE)
  expect_match(rep$text, paste0(
    "the second stage flagged ", sum(fits$r2_n_flagged, na.rm = TRUE)
  ), fixed = TRUE)
})

test_that("the screen and the data frame methods give the same paragraph", {
  d <- .engine_data()
  d$block <- rep(c("a", "b"), length.out = nrow(d))
  rule <- rule_sd(2.5)

  scr <- suppressWarnings(
    rt_screen(d$rt, rule, .by = list(id = d$id, block = d$block))
  )
  from_screen <- report_screening(scr)
  from_frame <- report_screening(
    cbind(d, as.data.frame(scr)),
    rule = rule, groups = c("id", "block")
  )

  # the cells must be the same cells in the same order, which is why the data
  # frame method rebuilds them through .group_key() rather than pasting a key
  expect_identical(from_screen$text, from_frame$text)
  expect_equal(from_screen$cells, from_frame$cells)
  expect_identical(from_screen$fits$.group, from_frame$fits$.group)
  expect_identical(from_screen$n_excluded, from_frame$n_excluded)
})

test_that("the data frame method asks for what it cannot recover", {
  scr <- screened(rule_sd(2.5))
  plain <- as.data.frame(scr)

  expect_error(report_screening(plain), "cannot be recovered")
  expect_error(
    report_screening(plain[, c(".keep", ".prob")], rule = rule_sd(2.5)),
    "missing the screening columns"
  )
  expect_error(
    report_screening(plain, rule = "sd(2.5)"), "must be a rule object"
  )
  expect_error(
    report_screening(plain, rule = rule_sd(2.5), groups = "nosuchcol"),
    "not a column of 'x'"
  )
})

test_that("the accuracy clause follows whether the rule read accuracy", {
  blind <- report_screening(screened(rule_sd(2.5)))
  expect_match(blind$text, "did not read accuracy")
  expect_false(blind$needs_response)

  # also the first test of needs_response propagating through a composite
  reads <- report_screening(screened(
    rule_all(rule_sd(2.5), rule_ewma()),
    needs_response = TRUE
  ))
  expect_match(reads$text, "The screen read accuracy")
  expect_true(reads$needs_response)
})

test_that("the grouping clause says what it can and no more", {
  d <- .engine_data()

  named <- report_screening(screened(rule_sd(2.5)))
  expect_match(named$text, "within each participant cell (40 cells)",
    fixed = TRUE
  )

  # a bare vector carries no names, so the clause must not invent one
  bare <- suppressWarnings(rt_screen(d$rt, rule_sd(2.5), .by = d$id))
  expect_match(report_screening(bare)$text, "each of the 40 groups")

  # a hierarchical rule pools across groups rather than being computed within
  pooled <- report_screening(screened(rule_hierarchical(2.5, n0 = 20)))
  expect_match(pooled$text, "estimated across all 40")
  expect_no_match(pooled$text, "computed separately")

  # an absolute cutoff estimates nothing, so it is not "computed within"
  fixed_bounds <- report_screening(screened(rule_cutoff(0.2, 2)))
  expect_no_match(fixed_bounds$text, "computed separately")
})

# report_screening() checks the nesting depth itself and names a deep rule by
# its label before any phrase is built, and describes rule_none() in its own
# sentence, so these three fallbacks and the phrase of rule_none() are not
# reached through the export. They stay as direct tests until the code is
# removed or the report reaches them.
test_that("a phrase asked for at depth 3 falls back to the rule's label", {
  parts <- list(rule_mad(2.5), rule_iqr())
  for (rule in list(
    do.call(rule_all, parts), do.call(rule_any, parts),
    do.call(rule_then, parts)
  )) {
    expect_match(
      .rule_phrase(rule, depth = 3L), paste0("the rule \"", rule$label, "\""),
      fixed = TRUE
    )
  }
  expect_identical(.rule_phrase(rule_none()), "no screening")
})

test_that("author-year follows the number of authors", {
  # two authors take "and" in running prose, three or more take et al.
  expect_match(
    report_screening(screened(rule_sd(2.5)))$text, "described by Miller (1991)",
    fixed = TRUE
  )
  expect_match(
    report_screening(screened(rule_cutoff(0.2, 2)))$text,
    "Ulrich and Miller (1994)",
    fixed = TRUE
  )
  expect_match(
    report_screening(screened(rule_mad(2.5)))$text, "Leys et al. (2013)",
    fixed = TRUE
  )
})

test_that("references are collected over a composite and de-duplicated", {
  # both components cite Miller (1991); it must appear once
  both <- rule_all(rule_sd(2.5), rule_mad(2.5))
  keys <- report_screening(screened(both))$references
  expect_identical(sum(keys == "miller1991"), 1L)
  expect_true("leys2013" %in% keys)

  # the MAD criterion cites Leys et al., which argues against the SD criterion,
  # so a mean/SD screen must not cite it
  expect_false(
    "leys2013" %in% report_screening(screened(rule_sd(2.5)))$references
  )

  rep <- report_screening(screened(rule_recursive("modified")))
  expect_match(paste(utils::toBibtex(rep), collapse = " "), "Van Selst")
})

test_that("the word cap drops clauses whole rather than truncating", {
  for (nm in names(.engine_roster())) {
    spec <- .engine_roster()[[nm]]
    rep <- report_screening(screened(
      spec$rule,
      grouped = isTRUE(spec$grouped),
      needs_response = isTRUE(spec$needs_response)
    ))
    expect_lte(rep$words, 300L)
  }

  tight <- report_screening(screened(rule_sd(2.5)), max_words = 60L)
  expect_no_match(tight$text, "described by")
  # the rule itself is never dropped
  expect_match(tight$text, "standard deviations")
  # and no sentence was cut off mid-way
  expect_match(tight$text, "\\.$")
})

test_that("print and as.character report the same paragraph", {
  rep <- report_screening(screened(rule_mad(2.5)))

  expect_identical(as.character(rep), rep$text)
  expect_length(as.character(rep), 1L)
  expect_no_match(as.character(rep), "\n", fixed = TRUE)

  out <- paste(utils::capture.output(print(rep)), collapse = " ")
  expect_match(out, "median absolute deviations")
  expect_match(out, "words")
  expect_output(expect_invisible(print(rep)))
})

test_that("a screen with nothing usable still reports honestly", {
  empty <- suppressWarnings(rt_screen(c(NA_real_, NA_real_), rule_sd(2.5)))
  rep <- report_screening(empty)

  expect_identical(rep$n_screened, 0L)
  expect_match(rep$text, "never ran")
  expect_no_match(rep$text, "NA", fixed = TRUE)
  expect_no_match(rep$text, "between")
})

test_that("rule_none() reports that nothing was screened, once", {
  rep <- report_screening(screened(rule_none()))
  expect_match(rep$text, "No screening rule was applied")
  # counting what a pass-through removed, and citing it, would be noise
  expect_no_match(rep$text, "This removed")
  expect_no_match(rep$text, "described by")
  expect_identical(rep$references, character())
})

test_that("the policy clause appears only when it changes the answer", {
  # a deterministic rule at the default threshold has nothing to say
  plain <- report_screening(screened(rule_sd(2.5)))
  expect_no_match(plain$text, "probability of being a valid")

  # a mixture returns posteriors, so the cut matters
  mixed <- report_screening(screened(rule_mixture("lognormal")))
  expect_match(mixed$text, "probability of being a valid decision trial")

  drawn <- report_screening(screened(
    rule_mixture("lognormal"),
    policy = "probabilistic"
  ))
  expect_match(drawn$text, "single draw")
})

test_that("equal drop rates in every cell read as one rate, not twice", {
  # each cell drops its slowest trial: 1 of 20 in every one of the three cells
  rt <- rep(seq(0.3, 1.2, length.out = 20), 3)
  scr <- rt_screen(
    rt, rule_custom("slowest", function(rt) rt < max(rt)),
    .by = rep(c("a", "b", "c"), each = 20)
  )
  text <- report_screening(scr, groups = "participant")$text

  expect_match(text, "\\(5\\.0%\\), the same 5\\.0% from every cell\\.")
  expect_no_match(text, "every cell per cell", fixed = TRUE)
  expect_no_match(text, "every cell across", fixed = TRUE)
})

test_that("a share that rounds to zero is printed as below 0.1%, not as 0.0%", {
  rt <- seq(0.3, 1.5, length.out = 5001)
  scr <- rt_screen(rt, rule_custom("slowest", function(rt) rt < max(rt)))
  text <- report_screening(scr)$text

  expect_match(text, "removed 1 of the 5001 trials it screened \\(<0.1%\\)")
  expect_no_match(text, "(0.0%)", fixed = TRUE)

  # the upper end has the same guard: all but one trial is not 100.0%
  rt <- seq(0.3, 1.5, length.out = 2000)
  scr <- rt_screen(rt, rule_custom("fastest", function(rt) rt == min(rt)))
  text <- report_screening(scr)$text
  expect_match(text, "removed 1999 of the 2000 trials it screened \\(>99.9%\\)")
  expect_no_match(text, "100.0%", fixed = TRUE)
  # every trial removed is 100.0% and stays so
  scr <- rt_screen(rt, rule_custom("none", function(rt) rep(FALSE, length(rt))))
  expect_match(report_screening(scr)$text, "\\(100\\.0%\\)")

  # an exclusion that rounds to 0.1% or more keeps its figure
  rt <- seq(0.3, 1.5, length.out = 1000)
  scr <- rt_screen(rt, rule_custom("slowest", function(rt) rt < max(rt)))
  expect_match(report_screening(scr)$text, "\\(0\\.1%\\)")

  # the missing-data sentence uses the same rule
  rt <- seq(0.3, 1.5, length.out = 5001)
  rt[1] <- NA
  scr <- rt_screen(rt, rule_sd(2.5))
  expect_match(report_screening(scr)$text, "\\(<0\\.1%\\) had a missing")
})

test_that("references are listed only when the paragraph cites them", {
  scr <- screened(rule_mad(2.5))
  full <- report_screening(scr, groups = "participant")
  expect_match(full$text, "described by")
  expect_gt(length(full$references), 0L)
  expect_identical(length(full$bibliography), length(full$references))

  # a cap that drops the citation clause takes the references with it
  short <- report_screening(scr, groups = "participant", max_words = 40)
  expect_no_match(short$text, "described by")
  expect_identical(short$references, character())
  expect_length(short$bibliography, 0L)
  expect_length(utils::toBibtex(short), 0L)
  expect_match(
    paste(utils::capture.output(print(short)), collapse = "\n"),
    "0 references"
  )

  # nothing screened: no criterion ran, so none is cited
  empty <- report_screening(rt_screen(rep(NA_real_, 5), rule_sd()))
  expect_no_match(empty$text, "described by")
  expect_identical(empty$references, character())
  expect_length(empty$bibliography, 0L)
})

test_that("a reason the package does not word appears as the rule wrote it", {
  rt <- seq(0.1, 1.2, length.out = 200)
  one <- rule_custom("fast", function(rt) rt >= 0.35, reason = "anticipations")
  text <- report_screening(rt_screen(rt, one))$text
  expect_match(text, "All the exclusions were anticipations\\.")
  expect_no_match(text, "NA", fixed = TRUE)

  # two reasons, one the package words and one it does not
  both <- rule_custom("both", function(rt) {
    list(
      prob = as.numeric(rt >= 0.35 & rt <= 1),
      reason = ifelse(rt < 0.35, "anticipations",
                      ifelse(rt > 1, "too_slow", NA)),
      fit = NULL
    )
  })
  text <- report_screening(rt_screen(rt, both))$text
  expect_match(text, "were anticipations and .* were slow trials")
  expect_no_match(text, "NA", fixed = TRUE)
})

test_that("format() wraps the paragraph, never narrower than 40 characters", {
  rpt <- report_screening(screened(rule_mad(2.5)), groups = "participant")

  wrapped <- format(rpt, width = 60)
  expect_gt(length(wrapped), 1L)
  expect_lte(max(nchar(wrapped)), 60L)
  expect_identical(paste(wrapped, collapse = " "), rpt$text)

  narrow <- format(rpt, width = 5)
  expect_lte(max(nchar(narrow)), 40L)
  expect_identical(format(rpt, width = 5), format(rpt, width = 40))
  expect_identical(paste(narrow, collapse = " "), as.character(rpt))
})

test_that("the accuracy-informed ex-Gaussian mixture cites Wagenmakers et al. alone", {
  withr::local_seed(11)
  sim <- r_contaminated(300, rate = 0.1)
  rule <- rule_mixture(use_accuracy = TRUE)
  reports <- list(
    plan = report_screening(rule),
    screen = report_screening(
      rt_screen(sim$rt, rule, response = sim$response)
    )
  )
  for (rep in reports) {
    expect_match(rep$text, "Wagenmakers et al. (2008)", fixed = TRUE)
    expect_false(grepl("Tuerlinckx", rep$text, fixed = TRUE))
    expect_false(grepl("Liu", rep$text, fixed = TRUE))
    expect_identical(rep$references, "wagenmakers2008")
    bib <- paste(as.character(utils::toBibtex(rep)), collapse = "\n")
    expect_false(grepl("Liu", bib, fixed = TRUE))
  }
  keyed <- report_screening(rule, citations = "pandoc")
  expect_false(grepl("liu2020", keyed$text, fixed = TRUE))
})

test_that("the hybrid is reported as a per-trial combination of two criteria", {
  # the paper describes the two criteria; the combination per trial is the
  # package's, so the phrase must not credit it to the paper
  hybrid <- rule_recursive("hybrid")
  reports <- list(
    plan = report_screening(hybrid),
    screen = report_screening(screened(hybrid))
  )
  for (rep in reports) {
    expect_match(
      rep$text,
      paste0(
        "screened with a per-trial combination of the moving and modified ",
        "recursive criteria of Van Selst and Jolicoeur"
      ),
      fixed = TRUE
    )
    expect_no_match(rep$text, "hybrid")
    expect_identical(rep$references, c("vanselst1994", "cousineau2010"))
  }
  expect_identical(
    utils::capture.output(print(hybrid))[2],
    paste0(
      " Van Selst & Jolicoeur (1994) moving and modified recursive criteria, ",
      "combined per trial."
    )
  )
  # the other two types read as they did
  expect_match(
    report_screening(rule_recursive("moving"))$text,
    "screened with the moving criterion of Van Selst and Jolicoeur",
    fixed = TRUE
  )
  expect_match(
    report_screening(rule_recursive("modified"))$text,
    "screened with the modified recursive criterion of Van Selst and Jolicoeur",
    fixed = TRUE
  )
})

test_that("the ex-Gaussian mixture cites the paper that describes it", {
  # Ratcliff and Tuerlinckx (2002) put a uniform contaminant into a fit of the
  # diffusion model; the uniform and ex-Gaussian mixture is Wagenmakers et al.
  rule <- rule_mixture("exgaussian")
  reports <- list(
    plan = report_screening(rule),
    screen = report_screening(screened(rule))
  )
  for (rep in reports) {
    expect_match(
      rep$text, "The criterion is described by Wagenmakers et al. (2008).",
      fixed = TRUE
    )
    expect_no_match(rep$text, "Tuerlinckx")
    expect_identical(rep$references, "wagenmakers2008")
    bib <- paste(as.character(utils::toBibtex(rep)), collapse = "\n")
    expect_match(bib, "@Article{wagenmakers2008,", fixed = TRUE)
    expect_match(bib, "EZ does it! Extensions of the EZ-diffusion model",
      fixed = TRUE
    )
    expect_match(bib, "doi = {10.3758/pbr.15.6.1229}", fixed = TRUE)
    expect_no_match(bib, "Tuerlinckx")
  }
  keyed <- report_screening(rule, citations = "pandoc")
  expect_match(keyed$text, "described by @wagenmakers2008.", fixed = TRUE)
})

test_that("the lognormal and inverse Gaussian mixtures keep their citation", {
  for (core in c("lognormal", "invgaussian")) {
    rep <- report_screening(rule_mixture(core))
    expect_match(
      rep$text,
      "The criterion is described by Ratcliff and Tuerlinckx (2002).",
      fixed = TRUE, info = core
    )
    expect_identical(rep$references, "ratcliff2002", info = core)
  }
  expect_identical(
    report_screening(rule_mixture("lognormal", use_accuracy = TRUE))$references,
    "ratcliff2002"
  )
})

test_that("the staged sentence claims estimation only where one occurred", {
  d <- rt_example
  past <- function(rule) {
    report_screening(rt_screen(d$rt, rule, .by = d$id))$text
  }
  clause <- paste0(
    "with every criterion that is estimated computed on the trials the ",
    "previous stages"
  )

  expect_match(
    past(rule_then(rule_cutoff(0.2, 3), rule_sd(2.5))),
    paste0(
      "Response times were screened in two stages: absolute cutoffs at 0.2 ",
      "and 3 seconds, then a criterion of 2.5 standard deviations around ",
      "the mean, ", clause, " left"
    ),
    fixed = TRUE
  )
  expect_match(
    report_screening(
      rule_then(rule_cutoff(0.2, 3), rule_sd(2.5)), groups = "participant"
    )$text,
    paste0(clause, " leave"),
    fixed = TRUE
  )
  expect_match(
    past(rule_then(rule_cutoff(0.2), rule_sd(2.5), rule_mad(3))),
    clause, fixed = TRUE
  )

  # nothing after the first stage estimates anything
  expect_no_match(
    past(rule_then(rule_cutoff(0.2), rule_cutoff(0.1, 3))), "estimated"
  )
  expect_no_match(
    past(rule_then(rule_sd(2.5), rule_cutoff(0.2, 3))), "estimated"
  )
  expect_no_match(
    report_screening(
      rule_then(rule_cutoff(0.2), rule_cutoff(0.1, 3)), groups = "participant"
    )$text,
    "estimated"
  )
})

test_that("a staged rule nested in a combination words its criteria", {
  d <- rt_example
  text <- function(rule) {
    report_screening(rt_screen(d$rt, rule, .by = d$id))$text
  }
  expect_match(
    text(rule_all(rule_then(rule_cutoff(0.2), rule_sd(2.5)), rule_iqr(1.5))),
    ", with its estimated criteria computed on the survivors", fixed = TRUE
  )
  expect_no_match(
    text(rule_all(
      rule_then(rule_cutoff(0.2), rule_cutoff(0.1, 3)), rule_iqr(1.5)
    )),
    "estimated criteria"
  )
})

test_that("the printed description of a staged rule says what stages see", {
  expect_output(
    print(rule_then(rule_cutoff(0.2, 3), rule_sd(2.5))),
    paste0(
      "Apply in order, each stage seeing the trials the last one left ",
      "(stage threshold 0.5):"
    ),
    fixed = TRUE
  )
  expect_output(
    print(rule_then(rule_cutoff(0.2), rule_cutoff(0.1, 3))),
    "each stage seeing the trials the last one left", fixed = TRUE
  )
})

test_that("the report names the cause of missing diagnostics or columns", {
  skip_if_not_installed("dplyr")
  scr <- rt_screen(rt_example$rt, rule_sd(2.5), .by = rt_example$id)

  mutated <- dplyr::mutate(scr, z = 1)
  expect_error(
    report_screening(mutated),
    paste0(
      "This screen lost its per-group diagnostics to row subsetting or to a ",
      "column added with mutate(), so the counts would describe rows that ",
      "are no longer here. Report the screen and filter or add columns ",
      "afterwards: report_screening(scr), then scr[scr$.keep, ]."
    ),
    fixed = TRUE
  )

  renamed <- dplyr::rename(scr, why = .reason)
  missing_reason <- paste0(
    "'x' is missing the screening column '.reason'. It should be a result ",
    "of rt_screen(), or a data frame those columns were added to."
  )
  expect_error(report_screening(renamed), missing_reason, fixed = TRUE)
  expect_error(summary(renamed), missing_reason, fixed = TRUE)
  # a screen that still has its columns is not turned away
  expect_s3_class(report_screening(scr), "rtprep_report")
  expect_s3_class(summary(scr), "summary.rtprep_screen")
})

test_that("report_screening() says what it takes when given something else", {
  expect_error(
    report_screening(1:3),
    paste0(
      "report_screening() takes a screen from rt_screen(), a data frame with ",
      "the columns .keep, .prob, .rule and .reason and a rule, a rule alone ",
      "to describe a plan, or a table of participants; got an object of ",
      "class 'integer'."
    ),
    fixed = TRUE
  )
  # the class named is the first of several
  expect_error(
    report_screening(structure(list(), class = c("outer", "inner"))),
    "got an object of class 'outer'.", fixed = TRUE
  )
  expect_error(
    report_screening(matrix(1:4, 2)), "got an object of class 'matrix'.",
    fixed = TRUE
  )
  expect_error(
    report_screening("text"), "got an object of class 'character'.",
    fixed = TRUE
  )
  scr <- rt_screen(rt_example$rt, rule_sd(2.5), .by = rt_example$id)
  expect_s3_class(report_screening(scr), "rtprep_report")
})

test_that("the staged sentence has its clause when only some later stages estimate", {
  d <- rt_example
  text <- function(rule) {
    report_screening(rt_screen(d$rt, rule, .by = d$id))$text
  }
  clause <- "with every criterion that is estimated computed on the trials"
  expect_match(
    text(rule_then(rule_sd(2.5), rule_cutoff(0.2, 3), rule_mad(3))),
    clause, fixed = TRUE
  )
  expect_match(
    text(rule_then(rule_cutoff(0.2), rule_mad(3), rule_cutoff(0.1, 3))),
    clause, fixed = TRUE
  )
  expect_no_match(
    text(rule_then(rule_sd(2.5), rule_cutoff(0.1, 3), rule_cutoff(0.2))),
    "estimated"
  )
})
