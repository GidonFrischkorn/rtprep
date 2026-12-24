# What a paper needs besides the paragraph about the criterion: how many
# participants, how many trials before and after, the final numbers after
# participant exclusion, and the counts per condition. The fixtures are small
# enough that every count is tallied by hand here, so a number that comes out
# of the package is compared with a number that does not.

# 10 trials, 2 participants, 2 conditions. With rule_cutoff(0.2, 3):
#   trial 1 is too fast, trial 4 too slow, trial 8 has no response time;
#   kept: trials 2, 3, 5, 6, 7, 9, 10 (7 of 10).
#   a: 5 trials, 2 excluded, 3 kept; b: 5 trials, 1 missing, 4 kept.
#   condition x: 5 screened, 1 dropped (trial 1); y: 4 screened, 1 dropped
#   (trial 4), 1 missing (trial 8).
small <- function() {
  data.frame(
    id = rep(c("a", "b"), each = 5), cond = rep(c("x", "y"), 5),
    rt = c(0.1, 0.5, 0.6, 5.0, 0.55, 0.45, 0.4, NA, 0.5, 0.35)
  )
}

small_screen <- function(d = small()) {
  suppressWarnings(rt_screen(
    d$rt, rule_cutoff(0.2, 3),
    .by = list(participant = d$id, cond = d$cond)
  ))
}

small_groups <- c("participant", "cond")

# participant a lost 2 of 5 trials (40%), b lost 1 of 5 (20%)
small_table <- function(scr, d = small(), max = 0.3) {
  screen_participants(d$id, participant_lost(max), keep = scr$.keep)
}

test_that("the data, the remaining trials and the participants are counted", {
  scr <- small_screen()
  rep <- report_screening(scr, groups = small_groups, id = "participant")
  expect_match(rep$text, "^The data comprised 2 participants and 10 trials. ")
  expect_match(rep$text, "Of the 10 trials, 7 remained.", fixed = TRUE)
  expect_match(rep$text, "This removed 2 of the 9 trials it screened",
    fixed = TRUE
  )
  expect_match(rep$text, "A further 1 of 10 trials", fixed = TRUE)
  expect_identical(rep$participants$n, 2L)
  expect_identical(rep$n_trials, 10L)
  expect_identical(rep$n_excluded, 2L)
  # without id or participants the paragraph names no participant
  bare <- report_screening(scr, groups = small_groups)
  expect_no_match(bare$text, "participant|remained|The data")
})

test_that("every participant whose trials were passed in is counted", {
  d <- small()
  d$rt[d$id == "b"] <- NA
  scr <- small_screen(d)
  rep <- report_screening(scr, groups = small_groups, id = "participant")
  expect_match(rep$text, "The data comprised 2 participants and 10 trials.",
    fixed = TRUE
  )
  one <- data.frame(id = "a", cond = "x", rt = 0.5)
  rep1 <- report_screening(
    small_screen(one),
    groups = small_groups, id = "participant"
  )
  expect_match(rep1$text, "The data comprised 1 participant and 1 trial.",
    fixed = TRUE
  )
  expect_match(rep1$text, "Of the 1 trial, 1 remained.", fixed = TRUE)
  two <- data.frame(id = c("a", "b"), cond = "x", rt = c(0.5, 0.6))
  rep2 <- report_screening(
    small_screen(two),
    groups = small_groups, id = "participant"
  )
  expect_match(rep2$text, "The data comprised 2 participants and 2 trials.",
    fixed = TRUE
  )
  expect_match(rep2$text, "Of the 2 trials, 2 remained.", fixed = TRUE)
})

test_that("the final numbers count a kept participant's kept trials once", {
  d <- small()
  scr <- small_screen(d)
  tab <- small_table(scr, d)
  # a is excluded (40% lost); b is kept with trials 6, 7, 9 and 10
  expected_trials <- sum(scr$.keep & d$id == "b")
  expect_identical(expected_trials, 4L)
  with_id <- report_screening(
    scr,
    groups = small_groups, id = "participant", participants = tab
  )
  expect_match(
    with_id$text, "The final sample comprised 1 participant and 4 trials.",
    fixed = TRUE
  )
  expect_identical(with_id$final$n_participants, 1L)
  expect_identical(with_id$final$n_trials, 4L)
  expect_identical(with_id$participants$n_excluded, 1L)
  expect_identical(with_id$participants$n_kept, 1L)
  # from the table alone, the same final numbers
  without_id <- report_screening(scr, groups = small_groups, participants = tab)
  expect_identical(without_id$final$n_trials, 4L)
  expect_match(
    without_id$text, "The data comprised 2 participants and 10 trials.",
    fixed = TRUE
  )
  # the table's own sentences are in, its "remaining" sentence is not
  expect_match(
    with_id$text, "Participant-level criteria were applied to 2 participants;",
    fixed = TRUE
  )
  expect_no_match(with_id$text, "The remaining")
  expect_identical(with_id$text, without_id$text)
})

test_that("a table made without the screen gives no trial count alone", {
  d <- small()
  scr <- small_screen(d)
  tab <- screen_participants(d$id, participant_trials(3))
  alone <- report_screening(scr, groups = small_groups, participants = tab)
  expect_match(alone$text, "The final sample comprised 2 participants.",
    fixed = TRUE
  )
  expect_null(alone$final$n_trials)
  expect_match(alone$text, "computed on the trials as given", fixed = TRUE)
  with_id <- report_screening(
    scr,
    groups = small_groups, id = "participant", participants = tab
  )
  expect_match(
    with_id$text, "The final sample comprised 2 participants and 7 trials.",
    fixed = TRUE
  )
})

test_that("singular and plural agree for participants and when none remain", {
  d <- small()
  scr <- small_screen(d)
  all_out <- small_table(scr, d, max = 0.1)
  rep <- report_screening(
    scr,
    groups = small_groups, id = "participant", participants = all_out
  )
  expect_match(rep$text, "No participant remained.", fixed = TRUE)
  expect_no_match(rep$text, "final sample")
  expect_identical(rep$final$n_participants, 0L)
  # one kept participant with one trial; the other has two excluded trials
  d1 <- data.frame(
    id = c("a", "b", "b"), cond = "x", rt = c(0.5, 0.1, 0.1)
  )
  scr1 <- small_screen(d1)
  tab1 <- screen_participants(d1$id, participant_lost(0.5), keep = scr1$.keep)
  rep1 <- report_screening(
    scr1,
    groups = small_groups, id = "participant", participants = tab1
  )
  expect_match(rep1$text, "The data comprised 2 participants and 3 trials.",
    fixed = TRUE
  )
  expect_match(
    rep1$text, "The final sample comprised 1 participant and 1 trial.",
    fixed = TRUE
  )
  expect_match(rep1$text, "1 (50.0%) was excluded", fixed = TRUE)
})

test_that("a table from another screen is an error", {
  d <- small()
  scr <- small_screen(d)
  other_keep <- rep(TRUE, nrow(d))
  other <- screen_participants(d$id, participant_lost(0.3), keep = other_keep)
  expect_error(
    report_screening(scr, groups = small_groups, participants = other),
    "was not made from this screen"
  )
  longer <- rbind(d, d)
  longer_scr <- small_screen(longer)
  expect_error(
    report_screening(
      scr,
      groups = small_groups,
      participants = small_table(longer_scr, longer)
    ),
    "was not made from this screen"
  )
  # other participants, same trials
  renamed <- d
  renamed$id <- ifelse(renamed$id == "a", "c", "d")
  other_ids <- screen_participants(
    renamed$id, participant_lost(0.3),
    keep = scr$.keep
  )
  expect_error(
    report_screening(
      scr,
      groups = small_groups, id = "participant", participants = other_ids
    ),
    "do not hold the same participants"
  )
  expect_error(
    report_screening(scr, groups = small_groups, participants = d),
    "table from screen_participants"
  )
})

test_that("the arguments about participants and tables are checked", {
  scr <- small_screen()
  expect_error(
    report_screening(scr, groups = small_groups, id = "cond2"), "'id' must name"
  )
  expect_error(
    report_screening(
      rt_screen(small()$rt, rule_cutoff(0.2, 3)),
      id = "participant"
    ),
    "'id' must name"
  )
  expect_error(
    report_screening(scr, groups = small_groups, table_by = "id"), "subset"
  )
  expect_error(
    report_screening(scr, groups = small_groups, citations = "x"),
    "'citations' must be one of \"text\", \"pandoc\".", fixed = TRUE
  )
  # a screen without its cell index has no table, and says so
  flat <- scr[seq_len(nrow(scr)), ]
  expect_error(
    report_screening(flat, groups = small_groups, table_by = "cond"),
    "per-group diagnostics"
  )
})

test_that("the table is the counts per condition, with the shares recomputed", {
  d <- small()
  scr <- small_screen(d)
  rep <- report_screening(scr, groups = small_groups, table_by = "cond")
  tab <- rep$table
  expect_s3_class(tab, "data.frame")
  expect_named(
    tab,
    c(
      "cond", "n_trials", "n_dropped", "prop_dropped", "n_missing",
      "n_too_fast", "n_too_slow", "n_contaminant"
    )
  )
  expect_identical(as.character(tab$cond), c("x", "y"))
  # tallied by hand from the ten trials
  expect_identical(tab$n_trials, c(5L, 4L))
  expect_identical(tab$n_dropped, c(1L, 1L))
  expect_identical(tab$n_missing, c(0L, 1L))
  expect_identical(tab$n_too_fast, c(1L, 0L))
  expect_identical(tab$n_too_slow, c(0L, 1L))
  expect_identical(tab$n_contaminant, c(0L, 0L))
  expect_equal(tab$prop_dropped, c(1 / 5, 1 / 4))
  # per participant and condition the shares are 1/3 and 0 in x; their mean
  # is not the share of the condition
  both <- report_screening(scr, groups = small_groups, table_by = small_groups)
  expect_equal(both$table$prop_dropped[both$table$cond == "x"], c(1 / 3, 0))
  expect_equal(tab$prop_dropped[1], 0.2)
  # the same table as the counts of the screen, summed over participants
  by_hand <- stats::aggregate(
    cbind(n_trials, n_dropped, n_missing) ~ cond, rep$counts, sum
  )
  expect_identical(tab$n_trials, as.integer(by_hand$n_trials))
  expect_null(report_screening(scr, groups = small_groups)$table)
  expect_false("table" %in% names(report_screening(scr, groups = small_groups)))
})

test_that("the table adds up to the paragraph's totals", {
  d <- rt_example
  d$log_rt <- log(d$rt)
  by <- list(participant = d$id, condition = d$condition)
  fit <- stats::lm(log_rt ~ condition + id, data = d)
  rule <- rule_all(rule_cutoff(0.4, 3), rule_residual(fit, 2.5))
  scr <- rt_screen(d$rt, rule, .by = by)
  splits <- list("condition", "participant", c("participant", "condition"))
  for (by_vars in splits) {
    rep <- report_screening(
      scr,
      groups = c("participant", "condition"), table_by = by_vars
    )
    tab <- rep$table
    expect_identical(sum(tab$n_trials), rep$n_screened)
    expect_identical(sum(tab$n_dropped), rep$n_excluded)
    expect_identical(sum(tab$n_missing), rep$n_missing)
    for (reason in names(rep$reasons)) {
      expect_identical(
        sum(tab[[paste0("n_", reason)]]), as.integer(rep$reasons[[reason]]),
        info = reason
      )
    }
    expect_equal(tab$prop_dropped, tab$n_dropped / tab$n_trials)
  }
  # trials missing a key belong to their condition, not to a row of their own
  d$rt[1:3] <- NA
  scr_na <- suppressWarnings(rt_screen(d$rt, rule_cutoff(0.4, 3), .by = by))
  rep_na <- report_screening(
    scr_na,
    groups = c("participant", "condition"), table_by = "condition"
  )
  expect_identical(sum(rep_na$table$n_missing), 3L)
  expect_false(anyNA(rep_na$table$condition))
})

test_that("the table feeds the table functions as it is", {
  scr <- small_screen()
  tab <- report_screening(scr, groups = small_groups, table_by = "cond")$table
  skip_if_not_installed("knitr")
  expect_match(paste(knitr::kable(tab), collapse = "\n"), "n_trials")
  # neither is a dependency of the package, so they are reached by name
  skip_if_not_installed("tinytable")
  tt <- getExportedValue("tinytable", "tt")
  expect_s4_class(tt(tab), "tinytable")
  skip_if_not_installed("papaja")
  apa_table <- getExportedValue("papaja", "apa_table")
  expect_no_error(apa_table(tab))
})

test_that("a screen's report keeps its elements and gains the new ones", {
  scr <- small_screen()
  rep <- report_screening(scr, groups = small_groups)
  expect_identical(rep$tense, "past")
  expect_s3_class(as.data.frame(rep), "data.frame")
  # participants and final do not turn it into a participants report
  full <- report_screening(
    scr,
    groups = small_groups, id = "participant",
    participants = small_table(scr)
  )
  # the row of a trial report keeps its columns and gains the participant
  # numbers the paragraph quotes
  plain <- as.data.frame(rep)
  wide <- as.data.frame(full)
  expect_identical(wide[names(plain)], plain)
  expect_identical(
    setdiff(names(wide), names(plain)),
    c(
      "n_participants", "n_participants_excluded", "n_participants_kept",
      "n_trials_final"
    )
  )
  expect_null(full$n_participants)
})

test_that("a dropped sentence about participants follows the existing order", {
  d <- rt_example
  scr <- rt_screen(d$rt, rule_mad(3), .by = list(participant = d$id))
  tab <- screen_participants(
    d$id,
    list(
      participant_accuracy(0.88, trials = "kept"), participant_lost(0.10),
      participant_trials(180)
    ),
    response = d$response, keep = scr$.keep
  )
  full <- report_screening(scr, groups = "participant", participants = tab)
  expect_match(full$text, "met more than one criterion", fixed = TRUE)
  short <- report_screening(
    scr,
    groups = "participant", participants = tab, max_words = 100L
  )
  expect_no_match(short$text, "met more than one criterion")
  expect_match(short$text, "The final sample comprised", fixed = TRUE)
  expect_match(short$text, "Of the 800 trials", fixed = TRUE)
})

test_that("a participant with every trial missing is counted either way", {
  d <- small()
  d$rt[d$id == "b"] <- NA
  scr <- small_screen(d)
  tab <- screen_participants(d$id, participant_trials(1), keep = scr$.keep)
  alone <- report_screening(scr, groups = small_groups, id = "participant")
  both <- report_screening(
    scr,
    groups = small_groups, id = "participant", participants = tab
  )
  expect_match(alone$text, "The data comprised 2 participants and 10 trials.",
    fixed = TRUE
  )
  expect_match(both$text, "The data comprised 2 participants and 10 trials.",
    fixed = TRUE
  )
})

test_that("an id the screen was not grouped by is ignored, with a note", {
  d <- small()
  scr <- rt_screen(d$rt, rule_cutoff(0.2, 3))
  rep <- report_screening(scr, groups = "participant", id = "participant")
  expect_no_match(rep$text, "0 participants")
  expect_match(rep$text, "The data comprised 10 trials.", fixed = TRUE)
  expect_match(paste(rep$notes, collapse = " "), "'id' is not used")
})

test_that("the data-frame method takes citations, table_by and participants", {
  d <- small()
  scr <- small_screen(d)
  flat <- cbind(d, scr[c(".keep", ".prob", ".rule", ".reason")])
  by <- c("id", "cond")
  rule <- rule_cutoff(0.2, 3)
  tab <- screen_participants(d$id, participant_lost(0.3), keep = flat$.keep)
  with_table <- report_screening(
    flat, rule,
    groups = by, table_by = "cond", participants = tab
  )
  expect_s3_class(with_table$table, "data.frame")
  expect_identical(with_table$final$n_participants, 1L)
  expect_match(with_table$text, "The final sample comprised 1 participant",
    fixed = TRUE
  )
  bare <- report_screening(flat, rule, groups = by)
  expect_null(bare$table)
  expect_false(identical(with_table$text, bare$text))
  mad <- rule_mad(2.5)
  cited <- report_screening(flat, mad, groups = by, citations = "pandoc")
  expect_match(cited$text, "@leys2013", fixed = TRUE)
  plain <- report_screening(flat, mad, groups = by)
  expect_no_match(plain$text, "@leys2013", fixed = TRUE)
  expect_error(
    report_screening(flat, mad, groups = by, citations = "x"),
    "'citations' must be one of \"text\", \"pandoc\".", fixed = TRUE
  )
})

test_that("the final sentence comes after the participant sentences", {
  d <- small()
  scr <- small_screen(d)
  rep <- report_screening(
    scr,
    groups = small_groups, id = "participant",
    participants = small_table(scr, d)
  )
  at <- function(pattern) regexpr(pattern, rep$text, fixed = TRUE)[[1L]]
  expect_gt(at("The final sample"), at("Participant-level criteria"))
  expect_gt(at("The final sample"), at("Of the 10 trials"))
})

test_that("a table that kept fewer trials than the screen did is refused", {
  d <- small()
  scr <- small_screen(d)
  fewer <- scr$.keep
  fewer[which(fewer)[1L]] <- FALSE
  tab <- screen_participants(d$id, participant_lost(0.3), keep = fewer)
  expect_error(
    report_screening(scr, groups = small_groups, participants = tab),
    "was not made from this screen"
  )
})

test_that("a trial without an identifier does not break the table check", {
  d <- small()
  d$id[3L] <- NA
  scr <- small_screen(d)
  tab <- screen_participants(d$id, participant_lost(0.5), keep = scr$.keep)
  rep <- report_screening(scr, groups = small_groups, participants = tab)
  expect_match(rep$text, "The final sample comprised", fixed = TRUE)
  expect_match(rep$text, "carried no participant identifier", fixed = TRUE)
})

test_that("a participants table accepts and checks citations", {
  d <- small()
  scr <- small_screen(d)
  tab <- small_table(scr, d)
  expect_identical(
    report_screening(tab, citations = "pandoc")$text,
    report_screening(tab)$text
  )
  expect_error(
    report_screening(tab, citations = "bogus"),
    "'citations' must be one of \"text\", \"pandoc\".", fixed = TRUE
  )
})
