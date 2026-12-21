# Expected values come from a hand tally of the constructed data in
# helper-participants.R, not from the code under test.

excluded <- function(tab) tab$id[!tab$.keep]

test_that("the main call flags each participant for its one failed criterion", {
  tab <- screen_cases(participant_cases())
  expect_s3_class(tab, "rtprep_participants")
  expect_equal(tab$id, paste0("p", 1:6))
  expect_equal(tab$.keep, c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
  expect_equal(
    tab$.reason,
    c(NA, "accuracy", "lost", "cell_trials", "trials", "rt")
  )
  expect_equal(
    names(tab)[1:8],
    c(
      "id", ".keep", ".reason", ".keep_accuracy", ".keep_lost",
      ".keep_trials", ".keep_cell_trials", ".keep_rt"
    )
  )
})

test_that("each criterion alone excludes exactly its participant", {
  d <- participant_cases()
  cr <- participant_cases_criteria()
  alone <- c("p2", "p3", "p5", "p4", "p6")
  for (i in 1:5) {
    expect_equal(excluded(screen_cases(d, cr[i])), alone[i])
  }
})

test_that("the statistics equal the hand tally", {
  tab <- screen_cases(participant_cases())
  expect_equal(tab$n_trials, c(20L, 20L, 20L, 20L, 10L, 20L))
  expect_equal(tab$n_kept, c(20L, 20L, 12L, 14L, 10L, 20L))
  expect_equal(tab$prop_lost, c(0, 0, 0.4, 0.3, 0, 0), tolerance = 1e-12)
  expect_equal(tab$n_responses_kept, tab$n_kept)
  expect_equal(tab$n_correct_kept, c(18L, 10L, 12L, 11L, 10L, 18L))
  expect_equal(
    tab$accuracy_kept, c(0.9, 0.5, 1, 11 / 14, 1, 0.9),
    tolerance = 1e-12
  )
  expect_equal(tab$min_cell_trials, c(10, 10, 6, 4, 5, 10))
  expect_equal(tab$mean_rt_kept, c(0.60, 0.62, 0.58, 0.61, 0.59, 1.20))
})

test_that("accuracy reads all or kept trials as the criterion says", {
  d <- participant_cases()
  all_tab <- screen_cases(d, participant_accuracy(0.6, "all"))
  expect_equal(excluded(all_tab), c("p2", "p4"))
  expect_equal(all_tab$accuracy, c(0.9, 0.5, 0.7, 0.55, 1, 0.9))
  kept_tab <- screen_cases(d, participant_accuracy(0.6, "kept"))
  expect_equal(excluded(kept_tab), "p2")
  # exactly the threshold is kept
  expect_equal(
    excluded(screen_cases(d, participant_accuracy(0.5, "kept"))),
    character()
  )
})

test_that("the chance test is one-sided against the stated chance rate", {
  d <- participant_cases()
  kept <- screen_cases(d, participant_chance(0.5, 0.05, "kept"))
  expect_equal(excluded(kept), "p2")
  expect_equal(kept$p_chance_kept[2], 0.5880985, tolerance = 1e-7)
  expect_equal(kept$p_chance_kept[3], 1 / 4096, tolerance = 1e-12)
  expect_equal(kept$p_chance_kept[4], 470 / 16384, tolerance = 1e-12)
  all_tab <- screen_cases(d, participant_chance(0.5, 0.05, "all"))
  expect_equal(excluded(all_tab), c("p2", "p3", "p4"))
  # a different chance rate changes who is flagged
  hi <- screen_cases(d, participant_chance(0.8, 0.05, "kept"))
  expect_true("p1" %in% excluded(hi))
})

test_that("the guessing criterion is the Bayes factor of check_guessing()", {
  d <- participant_cases()
  kept <- screen_cases(d, participant_guessing(0.5, 3, trials = "kept"))
  expect_equal(excluded(kept), "p2")
  expect_equal(kept$bf_01_kept[2], 21 * choose(20, 10) / 2^20, tolerance = 1e-6)
  all_tab <- screen_cases(d, participant_guessing(0.5, 3, trials = "all"))
  expect_equal(excluded(all_tab), c("p2", "p4"))
  expect_equal(all_tab$bf_01[4], 3.363762, tolerance = 1e-6)
  skip_on_cran()
  ref <- check_guessing(
    keep = rep(FALSE, 20), rt = rep(0.2, 20), response = rep(c(1, 0), 10),
    threshold_type = "absolute", rt_threshold = 0.25, chance = 0.5
  )
  expect_equal(kept$bf_01_kept[2], ref$bf_01, tolerance = 1e-8)
})

test_that("the guessing criterion divides by the prior density at the chance rate", {
  d <- participant_cases()
  # p2 has 10 of 20 correct. With a Beta(2, 2) prior the posterior is
  # Beta(12, 12), whose density at 0.5 is 23 * choose(22, 11) / 2^22, and the
  # prior density there is 1.5; a Beta(1, 1) prior would make the divisor 1.
  tab <- screen_cases(
    d, participant_guessing(0.5, 3, prior_alpha = 2, prior_beta = 2,
                            trials = "kept")
  )
  expect_equal(
    tab$bf_01_kept[2], 23 * choose(22, 11) / 2^22 / 1.5, tolerance = 1e-8
  )
})

test_that("the share lost is a ratio of counts and the bound is inclusive", {
  d <- participant_cases()
  lost <- function(max) excluded(screen_cases(d, participant_lost(max)))
  expect_equal(lost(0.35), "p3")
  expect_equal(lost(0.25), c("p3", "p4"))
  expect_equal(lost(0.3), "p3")
  expect_equal(lost(0.4), character())
})

test_that("trials left are counted per participant and per smallest cell", {
  d <- participant_cases()
  n_left <- function(min, keep = TRUE) {
    dd <- if (keep) d else transform(d, keep = NULL)
    crit <- participant_trials(min)
    if (keep) {
      excluded(screen_cases(d, crit))
    } else {
      excluded(screen_participants(d$id, crit))
    }
  }
  expect_equal(n_left(12), "p5")
  expect_equal(n_left(15), c("p3", "p4", "p5"))
  expect_equal(n_left(15, keep = FALSE), "p5")
  expect_equal(
    excluded(screen_cases(d, participant_trials(5, per = "cell"))), "p4"
  )
  # a cell with no trial counts as zero, which is how a filtered-out cell shows
  dd <- d[!(d$id == "p5" & d$cell == "B"), ]
  tab <- screen_participants(
    dd$id, participant_trials(1, per = "cell"),
    condition = dd$cell
  )
  expect_equal(excluded(tab), "p5")
  expect_equal(tab$min_cell_trials[tab$id == "p5"], 0)
})

test_that("response time location uses the stated statistic and trial set", {
  d <- participant_cases()
  rt_ex <- function(...) {
    excluded(screen_cases(d, participant_rt(rule_mad(3), ...)))
  }
  kept <- screen_cases(d, participant_rt(rule_mad(3), "mean", "kept"))
  expect_equal(excluded(kept), "p6")
  fits <- attr(kept, "fits")
  expect_equal(fits$lower, 0.538283, tolerance = 1e-6)
  expect_equal(fits$upper, 0.671717, tolerance = 1e-6)
  expect_equal(rt_ex("mean", "all"), c("p3", "p6"))
  expect_equal(rt_ex("median", "kept"), "p6")
  expect_equal(rt_ex("median", "all"), "p6")
  # correct trials only changes the column name and the statistic
  corr <- screen_cases(
    d, participant_rt(rule_mad(3), "mean", "kept", correct_only = TRUE)
  )
  expect_true("mean_rt_correct_kept" %in% names(corr))
})

test_that("several failed criteria are all named in the order of the list", {
  d <- participant_cases()
  cr <- participant_cases_criteria()
  cr[[2]] <- participant_lost(0.25)
  tab <- screen_cases(d, cr)
  expect_equal(tab$.reason[4], "lost+cell_trials")
  expect_false(tab$.keep_lost[4])
  expect_false(tab$.keep_cell_trials[4])
  expect_equal(tab$.reason[3], "lost")
})

test_that("nothing is excluded when no criterion is met", {
  d <- participant_cases()
  tab <- screen_cases(d, list(
    participant_accuracy(0.4, "kept"), participant_lost(0.5),
    participant_trials(10), participant_trials(4, per = "cell"),
    participant_rt(rule_cutoff(0.1, 2), "mean", "kept")
  ))
  expect_true(all(tab$.keep))
  expect_true(all(is.na(tab$.reason)))
})

test_that("a call without a criterion is an error that lists them", {
  id <- c("a", "a", "b")
  for (bad in list(
    quote(screen_participants(id)),
    quote(screen_participants(id, list())),
    quote(screen_participants(id, NULL))
  )) {
    expect_error(eval(bad), "none is on by default.*participant_rt\\(\\)")
  }
})

test_that("each criterion names the input it lacks", {
  d <- participant_cases()
  id <- d$id
  expect_error(
    screen_participants(id, participant_lost(0.2)),
    "'lost' needs 'keep'"
  )
  expect_error(
    screen_participants(id, participant_accuracy(0.6)),
    "'accuracy' needs 'response'"
  )
  expect_error(
    screen_participants(id, participant_rt(rule_mad(3), "mean")),
    "'rt' needs 'rt'"
  )
  expect_error(
    screen_participants(id, participant_trials(2, per = "cell")),
    "'cell_trials' needs 'condition'"
  )
  expect_error(
    screen_participants(
      id, participant_accuracy(0.6, "kept"),
      response = d$correct
    ),
    "reads the kept trials, which needs 'keep'"
  )
  expect_error(
    screen_participants(
      id, participant_accuracy(0.6),
      response = d$correct, keep = d$keep
    ),
    "has to say which trials it reads"
  )
  expect_error(
    screen_participants(id, participant_trials(2), keep = c(d$keep[-1], NA)),
    "without missing values"
  )
  expect_error(
    screen_participants(id, participant_trials(2), keep = d$keep[-1]),
    "'keep' must have the same length as 'id'"
  )
  expect_error(
    screen_participants(id, list(rule_mad(3))),
    "Element\\(s\\) 1 are not.*goes inside participant_rt"
  )
  expect_error(
    screen_participants(id, list(participant_lost(0.1), participant_lost(0.2)),
      keep = d$keep
    ),
    "Duplicated: lost"
  )
})

test_that("no trial left, missing responses and one trial are handled", {
  d <- participant_cases()
  p7 <- data.frame(
    id = "p7", cell = "A", rt = 0.6, correct = TRUE, keep = FALSE
  )
  p7 <- p7[rep(1, 4), ]
  dd <- rbind(d, p7)
  cr <- list(participant_accuracy(0.6, "kept"), participant_trials(1))
  expect_warning(
    tab <- screen_participants(
      dd$id, cr,
      response = dd$correct, keep = dd$keep
    ),
    "accuracy for 1 participant"
  )
  row <- tab[tab$id == "p7", ]
  expect_equal(row$n_kept, 0L)
  expect_equal(row$prop_lost, 1)
  expect_true(is.na(row$accuracy_kept))
  expect_true(row$.keep_accuracy)
  expect_false(row$.keep_trials)

  # a missing response is in neither count
  one <- screen_participants(
    rep("a", 4), participant_accuracy(0.1),
    response = c(1, 1, NA, 0)
  )
  expect_equal(one$n_responses, 3L)
  expect_equal(one$accuracy, 2 / 3)

  # one trial is evaluated like any other
  single <- screen_participants(
    c("a", "b", "b"), list(participant_accuracy(0.5), participant_trials(2)),
    response = c(1, 1, 0)
  )
  expect_equal(single$accuracy, c(1, 0.5))
  expect_equal(single$n_responses[1], 1L)
  expect_equal(excluded(single), "a")
})

test_that("ids keep their type, unused factor levels get no row", {
  f <- factor(c("b", "a", "a"), levels = c("a", "b", "ghost"))
  expect_message(
    tab <- screen_participants(f, participant_trials(1)),
    "ghost"
  )
  expect_equal(as.character(tab$id), c("a", "b"))
  expect_equal(levels(tab$id), levels(f))
  expect_equal(attr(tab, "input")$unused_levels, "ghost")
  num <- screen_participants(c(10L, 2L, 10L), participant_trials(1))
  expect_equal(num$id, c(2L, 10L))
  expect_type(num$id, "integer")
})

test_that("trials without an id belong to no participant", {
  d <- participant_cases()
  ids <- c(d$id, rep(NA, 3))
  keep <- c(d$keep, rep(TRUE, 3))
  cr <- participant_trials(12)
  expect_message(
    tab <- screen_participants(ids, cr, keep = keep),
    "3 trials have no id"
  )
  expect_equal(nrow(tab), 6L)
  expect_equal(attr(tab, "input")$n_missing_id, 3L)
  out <- suppressMessages(
    keep_participants(ids, cr, keep = keep, quiet = TRUE)
  )
  expect_false(any(out[111:113]))
  expect_match(report_screening(tab)$text, "3 trials carried no participant")
  expect_error(screen_participants(rep(NA, 3), cr), "no participant to screen")
  expect_error(screen_participants(list(1), cr), "one value per trial")
})

test_that("keep_participants() agrees with the table and says what it did", {
  d <- participant_cases()
  cr <- participant_cases_criteria()
  args <- list(
    d$id, cr,
    rt = d$rt, response = d$correct, keep = d$keep, condition = d$cell
  )
  tab <- do.call(screen_participants, args)
  expect_message(out <- do.call(keep_participants, args), "5 of 6")
  expect_message(do.call(keep_participants, args), "90 of 110")
  expect_length(out, 110L)
  expect_equal(out, d$id == "p1")
  expect_equal(out, d$id %in% tab$id[tab$.keep])
  expect_silent(do.call(keep_participants, c(args, quiet = TRUE)))
})

test_that("the table works inside dplyr and joins back to trials", {
  skip_if_not_installed("dplyr")
  d <- participant_cases()
  cr <- participant_cases_criteria()
  kept <- dplyr::filter(d, keep_participants(
    id, cr,
    rt = rt, response = correct, keep = keep, condition = cell,
    quiet = TRUE
  ))
  expect_equal(nrow(kept), 20L)
  expect_true(all(kept$id == "p1"))
  d$.keep <- d$keep
  tab <- screen_cases(d, cr)
  joined <- dplyr::left_join(
    d, as.data.frame(tab),
    by = "id", suffix = c("", "_participant")
  )
  expect_equal(joined$.keep, d$keep)
  expect_equal(joined$.keep_participant, d$id == "p1")
  expect_false(any(is.na(joined$.keep_participant)))
})

test_that("participant_rt() refuses a single participant", {
  d <- participant_cases()
  p1 <- d[d$id == "p1", ]
  cr <- participant_rt(rule_mad(3), "mean")
  expect_error(
    screen_participants(p1$id, cr, rt = p1$rt),
    "has one participant"
  )
  skip_if_not_installed("dplyr")
  expect_error(
    dplyr::filter(
      dplyr::group_by(d, id),
      keep_participants(id, cr, rt = rt, quiet = TRUE)
    ),
    "has one participant"
  )
})

test_that("the report states the table's counts and its rule", {
  d <- participant_cases()
  tab <- screen_cases(d)
  rep <- report_screening(tab)
  expect_s3_class(rep, "rtprep_report")
  expect_equal(rep$n_participants, 6L)
  expect_equal(rep$n_participants_excluded, 5L)
  expect_equal(rep$n_participants_kept, 1L)
  expect_equal(rep$criteria$n_failed, rep(1L, 5))
  expect_equal(rep$n_trials, 110L)
  expect_equal(rep$n_trials_excluded, 90L)
  expect_equal(rep$n_overlap, 0L)
  expect_match(rep$text, "5 (83.3%)", fixed = TRUE)
  expect_match(
    rep$text,
    paste0(
      "were screened with a criterion of 3 median absolute deviations ",
      "around the median"
    ),
    fixed = TRUE
  )
  expect_length(rep$references, 0L)
  expect_true(
    any(grepl("leys2013", rep$notes) & grepl("miller1991", rep$notes))
  )

  cr <- participant_cases_criteria()
  cr[[2]] <- participant_lost(0.25)
  expect_equal(report_screening(screen_cases(d, cr))$n_overlap, 1L)
  expect_match(
    report_screening(screen_cases(d, cr))$text,
    "1 participant met more than one"
  )

  expect_error(report_screening(tab[!tab$.keep, ]), "subset or rebuilt")
  skip_if_not_installed("dplyr")
  expect_error(
    report_screening(dplyr::filter(tab, !.keep)),
    "subset or rebuilt"
  )
})

test_that("a bound is printed only when it is finite and positive", {
  d <- participant_cases()
  open <- screen_cases(
    d, participant_rt(rule_cutoff(0.59, Inf), "mean", "kept")
  )
  expect_equal(excluded(open), "p3")
  txt <- report_screening(open)$text
  expect_match(txt, "lower bound 0.59 s; no upper bound", fixed = TRUE)
  expect_no_match(txt, "Inf")
})

test_that("a composite rule is named by its label and gives no bounds", {
  d <- participant_cases()
  comp <- screen_cases(
    d, participant_rt(rule_all(rule_mad(3), rule_cutoff(0.2)), "mean", "kept")
  )
  expect_equal(excluded(comp), "p6")
  rep <- report_screening(comp)
  expect_match(rep$text, "the rule \"all(", fixed = TRUE)
  expect_no_match(rep$text, "bounds")
  expect_true(any(grepl("named by its label", rep$notes)))
})

test_that("print() summarises the columns it is given", {
  tab <- screen_cases(participant_cases())
  out <- format(tab)
  expect_match(out[1], "6 participants, 5 criteria", fixed = TRUE)
  expect_match(out[2], "kept 1 (16.7%), excluded 5 (83.3%)", fixed = TRUE)
  expect_length(out, 8L)
  expect_output(print(tab), "<rtprep participants>")
  plain <- as.data.frame(tab)
  expect_false(inherits(plain, "rtprep_participants"))
  expect_null(attr(plain, "fits"))
})

test_that("a table that lists a participant twice is not reported", {
  # Two of the four fail on accuracy, so a paragraph written from the doubled
  # rows would say something the data do not.
  d <- data.frame(
    id = rep(c("a", "b", "c", "d"), each = 10),
    rt = seq(0.4, 0.8, length.out = 40),
    correct = rep(c(TRUE, TRUE, FALSE, FALSE), each = 10)
  )
  tab <- screen_participants(
    d$id, participant_accuracy(0.6), response = d$correct
  )
  twice <- rbind(tab[1:2, ], tab[1:2, ])
  expect_equal(nrow(twice), nrow(tab))
  expect_error(report_screening(twice), "subset or rebuilt")
  expect_error(report_screening(twice), "more than once")
  expect_error(report_screening(tab[c(3, 3, 4, 4), ]), "more than once")
  # the same id on rows that differ is a repeat too
  other <- tab
  other$id[3] <- other$id[1]
  expect_error(report_screening(other), "more than once")
  # a table the row count already gave away keeps the plain text
  expect_error(
    report_screening(rbind(tab, tab)),
    "Report first, subset afterwards.$"
  )

  scr <- rt_screen(d$rt, rule_cutoff(0.2, 3), .by = d$id)
  tab <- screen_participants(
    d$id, participant_accuracy(0.6, trials = "kept"),
    response = d$correct, keep = scr$.keep
  )
  expect_match(
    report_screening(scr, participants = tab)$text, "2 (50.0%) were excluded",
    fixed = TRUE
  )
  expect_error(
    report_screening(scr, participants = rbind(tab[1:2, ], tab[1:2, ])),
    "more than once"
  )
  expect_error(
    report_screening(scr, participants = tab[c(3, 3, 4, 4), ]),
    "more than once"
  )
})

test_that("a table changed after it was made prints a header that says so", {
  tab <- screen_cases(participant_cases())
  changed <- "(changed after screen_participants(); counts describe the rows"

  out <- format(tab[, c("id", ".keep")])
  expect_match(out[1], paste("6 rows", changed), fixed = TRUE)
  expect_match(out[2], "kept 1 (16.7%), excluded 5 (83.3%)", fixed = TRUE)
  expect_length(out, 2L)

  # a column subset that keeps some criteria no longer lists any
  out <- format(tab[, c("id", ".keep", ".keep_lost")])
  expect_match(out[1], changed, fixed = TRUE)
  expect_length(out, 2L)

  # the same people twice are 12 rows, not a sample of 12
  out <- format(rbind(tab, tab))
  expect_match(out[1], paste("12 rows", changed), fixed = TRUE)
  expect_match(out[2], "kept 2 (16.7%), excluded 10 (83.3%)", fixed = TRUE)
  expect_false(any(grepl("criteri", out)))

  # rows held are counted as they are, and the trials line stays true of them
  out <- format(tab[!tab$.keep, ])
  expect_match(out[1], paste("5 rows", changed), fixed = TRUE)
  expect_match(out[2], "kept 0 (0.0%), excluded 5 (100.0%)", fixed = TRUE)
  expect_match(out[3], "trials: 0 of 90 belong to kept participants",
    fixed = TRUE
  )
  expect_match(format(tab[1, ])[1], "1 row (changed", fixed = TRUE)
  expect_match(format(tab[0, ])[1], "0 rows (changed", fixed = TRUE)

  # a missing column or attribute is a change too, and nothing is guessed
  lost <- tab
  lost$.keep <- NULL
  expect_match(format(lost)[1], paste("6 rows", changed), fixed = TRUE)
  expect_length(format(lost), 1L)
  lost <- tab
  lost$.keep_lost <- NULL
  expect_match(format(lost)[1], "changed", fixed = TRUE)
  lost <- tab
  attr(lost, "fits") <- NULL
  expect_match(format(lost)[1], "changed", fixed = TRUE)

  # a table that is as it was made keeps its header
  expect_no_match(format(tab)[1], "changed", fixed = TRUE)
  expect_no_match(format(tab[order(tab$id, decreasing = TRUE), ])[1],
    "changed",
    fixed = TRUE
  )
  tab$extra <- seq_len(nrow(tab))
  expect_match(format(tab)[1], "6 participants, 5 criteria", fixed = TRUE)

  printed <- capture.output(print(rbind(tab, tab)))
  expect_match(printed[1], "12 rows (changed", fixed = TRUE)
  expect_false(any(grepl("^  : ", printed)))
})

test_that("a table that dplyr changed prints a header that says so", {
  skip_if_not_installed("dplyr")
  tab <- screen_cases(participant_cases())
  expect_match(
    format(dplyr::select(tab, id, .keep))[1], "6 rows (changed",
    fixed = TRUE
  )
  expect_match(
    format(dplyr::bind_rows(tab, tab))[1], "12 rows (changed",
    fixed = TRUE
  )
  expect_match(
    format(dplyr::filter(tab, !.keep))[1], "5 rows (changed",
    fixed = TRUE
  )
  expect_match(
    format(dplyr::mutate(tab, z = 1))[1], "6 rows (changed",
    fixed = TRUE
  )
})

test_that("rules that cannot run on participant statistics are refused", {
  expect_error(participant_rt(rule_ewma(), "mean"), "needs 'response'")
  expect_error(
    participant_rt(rule_hierarchical(), "mean"),
    "pools across groups"
  )
  expect_error(
    participant_rt(rule_oracle(c(TRUE, FALSE)), "mean"),
    "carries one value per trial"
  )
  expect_error(participant_rt("mad", "mean"), "must be a rule object")
})

test_that("constructors have no default threshold and validate their input", {
  expect_errors_table(c(
    "participant_accuracy()" = "no default threshold: set 'min'",
    "participant_chance(0.5)" = "set 'alpha'",
    "participant_guessing(0.5)" = "set 'bf'",
    "participant_lost()" = "set 'max'",
    "participant_trials()" = "set 'min'",
    "participant_rt(rule_mad(3))" = "no default statistic",
    "participant_accuracy(1.5)" = "single number in \\[0, 1\\]",
    "participant_chance(1, 0.05)" = "'chance'",
    "participant_trials(0)" = "whole number of at least 1",
    "participant_accuracy(0.5, 'some')" = "must be \"all\" or \"kept\""
  ))
})

test_that("two criteria writing one column differently are an error", {
  d <- participant_cases()
  expect_error(
    screen_cases(d, list(
      chance = participant_chance(0.5, 0.05, "kept"),
      strict = participant_chance(0.7, 0.05, "kept")
    )),
    "'chance' and 'strict' would both write 'p_chance_kept'"
  )
})

test_that("row order does not change the table", {
  withr::local_seed(1)
  d <- participant_cases()
  shuffled <- d[sample(nrow(d)), ]
  expect_equal(
    as.data.frame(screen_cases(shuffled)),
    as.data.frame(screen_cases(d))
  )
})

test_that("correct_only restricts the statistic to correct trials", {
  d <- participant_cases()
  tab <- screen_cases(
    d, participant_rt(rule_mad(3), "mean", "all", correct_only = TRUE)
  )
  # p3: 12 kept trials at 0.58 and 2 correct dropped trials at 2.0
  expect_equal(
    tab$mean_rt_correct,
    c(0.60, 0.62, (12 * 0.58 + 2 * 2.0) / 14, 0.61, 0.59, 1.20),
    tolerance = 1e-12
  )
  expect_equal(tab$n_rt_correct, c(18L, 10L, 14L, 11L, 10L, 18L))
  all_trials <- screen_cases(d, participant_rt(rule_mad(3), "mean", "all"))
  expect_equal(all_trials$mean_rt[3], 1.148, tolerance = 1e-12)
})

test_that("the report says when nobody, or everybody, was excluded", {
  d <- participant_cases()
  none <- report_screening(screen_cases(d, list(
    participant_accuracy(0.4, "kept"), participant_lost(0.5)
  )))
  expect_match(
    none$text,
    "applied to 6 participants; none was excluded.",
    fixed = TRUE
  )
  expect_match(
    none$text,
    "The remaining 6 participants contributed 110 of the 110 trials.",
    fixed = TRUE
  )
  expect_true(
    any(grepl("accuracy, lost were set and excluded nobody", none$notes))
  )

  everyone <- report_screening(screen_cases(d, participant_trials(1000)))
  expect_match(everyone$text, "6 (100.0%) were excluded", fixed = TRUE)
  expect_match(everyone$text, "No participant remained.", fixed = TRUE)
  expect_no_match(everyone$text, "The remaining")
})

test_that("the report says which trials were read and what was not evaluated", {
  d <- participant_cases()
  no_screen <- screen_participants(
    d$id, participant_accuracy(0.6),
    response = d$correct
  )
  expect_match(
    report_screening(no_screen)$text,
    "No trial-level screen was passed in",
    fixed = TRUE
  )
  expect_no_match(
    report_screening(screen_cases(d))$text, "No trial-level screen"
  )

  p7 <- d[rep(1, 4), ]
  p7$id <- "p7"
  p7$keep <- FALSE
  dd <- rbind(d, p7)
  cr <- list(participant_accuracy(0.6, "kept"), participant_lost(0.25))
  tab <- suppressWarnings(screen_cases(dd, cr))
  txt <- report_screening(tab)$text
  expect_match(
    txt,
    paste0(
      "The accuracy criterion could not be evaluated for 1 participant, ",
      "who was kept."
    ),
    fixed = TRUE
  )
  expect_match(txt, "computed over the trials the trial-level screen kept")
})

test_that("max_words drops the not-evaluated sentence, then the overlap", {
  d <- participant_cases()
  p7 <- d[rep(1, 4), ]
  p7$id <- "p7"
  p7$keep <- FALSE
  dd <- rbind(d, p7)
  cr <- list(
    participant_accuracy(0.6, "kept"), participant_lost(0.25),
    participant_trials(5, per = "cell")
  )
  tab <- suppressWarnings(screen_cases(dd, cr))
  full <- report_screening(tab)
  expect_match(full$text, "could not be evaluated")
  expect_match(full$text, "more than one criterion")

  trimmed <- report_screening(tab, max_words = full$words - 1L)
  expect_no_match(trimmed$text, "could not be evaluated")
  expect_match(trimmed$text, "more than one criterion")

  bare <- report_screening(tab, max_words = 1L)
  expect_no_match(bare$text, "more than one criterion")
  expect_no_match(bare$text, "could not be evaluated")
  expect_match(bare$text, "were excluded")
  expect_match(bare$text, "The remaining")
})

test_that("a trial count of one is singular", {
  d <- participant_cases()
  txt <- report_screening(screen_cases(d, participant_trials(30)))$text
  expect_match(txt, "fewer than 30 trials left", fixed = TRUE)
  one <- report_screening(screen_participants(
    c("a", "b", "b"), participant_trials(2),
    keep = c(TRUE, TRUE, TRUE)
  ))$text
  expect_match(one, "fewer than 2 trials left", fixed = TRUE)
  single <- report_screening(screen_participants(
    c("a", "b", "b"), participant_trials(1),
    keep = c(FALSE, TRUE, TRUE)
  ))$text
  expect_match(single, "fewer than 1 trial left", fixed = TRUE)
})

test_that("the bounds of the chance and guessing criteria are exact", {
  d <- participant_cases()
  p <- screen_cases(d, participant_chance(0.5, 0.05, "kept"))$p_chance_kept[4]
  # a participant whose p value equals alpha is not above chance and fails
  expect_equal(
    excluded(screen_cases(d, participant_chance(0.5, p, "kept"))),
    c("p2", "p4")
  )
  bf <- screen_cases(
    d, participant_guessing(0.5, 3, trials = "kept")
  )$bf_01_kept[2]
  # a Bayes factor equal to the threshold is not above it
  expect_equal(
    excluded(screen_cases(d, participant_guessing(0.5, bf, trials = "kept"))),
    character()
  )
})

test_that("print() shows n rows and says how many it left out", {
  tab <- screen_cases(participant_cases())
  out <- capture.output(print(tab, n = 2))
  expect_true(any(grepl("^2 p2", out)))
  expect_false(any(grepl("^3 p3", out)))
  expect_true(any(grepl("with 4 more participants", out)))
})

test_that("a custom rule is worded by its own phrase, or named by its label", {
  d <- participant_cases()
  worded <- rule_custom(
    "slowmeans", function(rt, cut) rt < cut,
    cut = 1, phrase = "a ceiling of 1 s"
  )
  tab <- screen_cases(d, participant_rt(worded, "mean", "kept"))
  expect_equal(excluded(tab), "p6")
  rep <- report_screening(tab)
  expect_match(rep$text, "were screened with a ceiling of 1 s", fixed = TRUE)
  expect_false(any(grepl("named by its label", rep$notes)))

  bare <- rule_custom("slowmeans", function(rt, cut) rt < cut, cut = 1)
  rep <- report_screening(
    screen_cases(d, participant_rt(bare, "mean", "kept"))
  )
  expect_match(rep$text, "the rule \"slowmeans\"", fixed = TRUE)
  expect_true(any(grepl("named by its label", rep$notes)))
})
