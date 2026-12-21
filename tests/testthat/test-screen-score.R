# Scoring a screen against labelled truth. Every expected number below is a
# hand tally of the vectors written here, not a count taken from another
# rtprep function.

# eleven trials; the processes have different counts of contaminants
keep11 <- c(
  FALSE, FALSE, TRUE, FALSE, FALSE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE
)
truth11 <- c(rep(TRUE, 6), rep(FALSE, 5))
process11 <- c(
  "delay", "delay", "delay", "fast_guess", "lapse", "lapse", rep("clean", 5)
)
reason11 <- c(
  "contaminant", "contaminant", NA, "contaminant", "contaminant", NA,
  "too_fast", NA, NA, NA, NA
)

# ten trials with two trials without a response time added
keep12 <- c(
  FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE
)
truth12 <- c(
  TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE
)
reason12 <- c(
  "contaminant", "contaminant", "contaminant", NA, "too_fast", "too_slow",
  NA, NA, NA, NA, "missing", "missing"
)

test_that("screen_score() tallies contaminants and clean trials by hand", {
  out <- screen_score(keep12, reason12, truth12)

  expect_identical(class(out), "data.frame")
  expect_named(out, c(
    "n_trials", "n_dropped", "prop_dropped", "n_missing",
    "n_contaminants_dropped", "n_contaminants_kept",
    "n_clean_dropped", "n_clean_kept", "sensitivity", "specificity", "j"
  ))
  expect_identical(nrow(out), 1L)
  # contaminants: 3 dropped, 1 kept; clean: 2 dropped, 4 kept; the two trials
  # without a response time (one labelled a contaminant) are in no count
  expect_identical(out$n_contaminants_dropped, 3L)
  expect_identical(out$n_contaminants_kept, 1L)
  expect_identical(out$n_clean_dropped, 2L)
  expect_identical(out$n_clean_kept, 4L)
  expect_identical(out$n_missing, 2L)
})

test_that("screen_score() gives drop rate, sensitivity, specificity and j", {
  out <- screen_score(keep12, reason12, truth12)

  expect_identical(out$n_trials, 10L)
  expect_identical(out$n_dropped, 5L)
  expect_equal(out$prop_dropped, 0.5)
  expect_equal(out$sensitivity, 0.75)
  expect_equal(out$specificity, 2 / 3)
  expect_equal(out$j, 5 / 12)
})

test_that("screen_score() leaves missing trials out of every count", {
  with_reason <- screen_score(keep12, reason12, truth12)
  without <- screen_score(keep12, rep(NA_character_, 12), truth12)

  expect_identical(with_reason$n_trials, 10L)
  expect_identical(with_reason$n_missing, 2L)
  # with no reason the two trials are dropped trials, which changes the counts
  expect_identical(without$n_trials, 12L)
  expect_identical(without$n_missing, 0L)
  expect_identical(without$n_dropped, 7L)
  expect_identical(without$n_contaminants_dropped, 4L)
  expect_identical(without$n_clean_dropped, 3L)
})

test_that("a trial dropped without a classification counts as dropped", {
  out <- screen_score(
    c(FALSE, FALSE, TRUE, TRUE), c("not_fitted", NA, NA, NA),
    c(TRUE, TRUE, FALSE, FALSE)
  )

  expect_identical(out$n_contaminants_dropped, 2L)
  expect_identical(out$n_clean_kept, 2L)
  expect_identical(out$n_dropped, 2L)
})

test_that("screen_score() by process gives each process its own sensitivity", {
  out <- screen_score(keep11, reason11, truth11, process = process11)

  expect_named(out, c(
    "process", "n_trials", "n_dropped", "prop_dropped", "n_missing",
    "n_contaminants_dropped", "n_contaminants_kept",
    "n_clean_dropped", "n_clean_kept", "sensitivity", "specificity", "j"
  ))
  expect_identical(out$process, c(NA, "delay", "fast_guess", "lapse"))
  # all contaminants: 4 dropped, 2 kept; the clean trials: 1 dropped, 4 kept
  expect_identical(out$n_contaminants_dropped, c(4L, 2L, 1L, 1L))
  expect_identical(out$n_contaminants_kept, c(2L, 1L, 0L, 1L))
  expect_identical(out$n_clean_dropped, rep(1L, 4))
  expect_identical(out$n_clean_kept, rep(4L, 4))
  # a process row scores the clean trials and that process only
  expect_identical(out$n_trials, c(11L, 8L, 6L, 7L))
  expect_identical(out$n_dropped, c(5L, 3L, 2L, 2L))
  expect_equal(out$prop_dropped, c(5 / 11, 3 / 8, 1 / 3, 2 / 7))
  expect_equal(out$sensitivity, c(2 / 3, 2 / 3, 1, 0.5))
  expect_equal(out$specificity, rep(0.8, 4))
  expect_equal(out$j, c(7 / 15, 7 / 15, 0.8, 0.3))
  # the process rows add up to the row over all contaminants
  dropped <- out$n_contaminants_dropped
  kept <- out$n_contaminants_kept
  expect_identical(sum(dropped[-1]), dropped[1])
  expect_identical(sum(kept[-1]), kept[1])
})

test_that("a factor of processes scores like a character vector", {
  # levels in an order that is not alphabetical, so the row order cannot
  # follow them
  levels <- c("lapse", "delay", "fast_guess", "clean")
  out <- screen_score(
    keep11, reason11, truth11, process = factor(process11, levels = levels)
  )

  expect_identical(out$process, c(NA, "delay", "fast_guess", "lapse"))
  expect_identical(
    out, screen_score(keep11, reason11, truth11, process = process11)
  )
})

test_that("a factor reason and an all-NA logical reason are accepted", {
  expect_identical(
    screen_score(keep12, factor(reason12), truth12),
    screen_score(keep12, reason12, truth12)
  )
  out <- screen_score(c(TRUE, TRUE), c(NA, NA), c(TRUE, FALSE))

  expect_identical(out$n_trials, 2L)
  expect_identical(out$n_contaminants_kept, 1L)
})

test_that("a cell of clean trials gets one row when a process is given", {
  out <- screen_score(
    c(TRUE, FALSE, TRUE), c(NA, "too_fast", NA), c(FALSE, FALSE, FALSE),
    process = c("clean", "clean", "clean"),
    .by = c("a", "a", "a")
  )

  expect_identical(nrow(out), 1L)
  expect_identical(out$process, NA_character_)
  expect_identical(out$n_clean_kept, 2L)
  expect_identical(out$sensitivity, NA_real_)
})

test_that("input of length 0 gives what screen_counts() gives", {
  none <- screen_score(logical(0), character(0), logical(0))
  by_none <- screen_score(
    logical(0), character(0), logical(0), .by = character(0)
  )
  shared <- c("n_trials", "n_dropped", "prop_dropped", "n_missing")

  expect_identical(nrow(none), 1L)
  expect_identical(none$n_trials, 0L)
  expect_identical(none$specificity, NA_real_)
  expect_identical(nrow(by_none), 0L)
  expect_identical(
    by_none[c(".group", shared)],
    screen_counts(
      logical(0), character(0), .by = character(0)
    )[c(".group", shared)]
  )
  expect_identical(
    names(by_none),
    names(screen_score(keep11, reason11, truth11, .by = rep("a", 11)))
  )
})

test_that("truth may be 0 and 1, as rule_oracle() accepts", {
  expect_identical(
    screen_score(keep12, reason12, as.numeric(truth12)),
    screen_score(keep12, reason12, truth12)
  )
})

test_that("screen_score() by cell equals the cells scored one by one", {
  cell <- c(rep("a", 11), rep("b", 4))
  keep <- c(keep11, TRUE, FALSE, TRUE, FALSE)
  truth <- c(truth11, FALSE, FALSE, FALSE, FALSE)
  reason <- c(reason11, NA, "too_fast", NA, "too_fast")
  out <- screen_score(keep, reason, truth, .by = cell)

  expect_named(out, c(
    ".group", "n_trials", "n_dropped", "prop_dropped", "n_missing",
    "n_contaminants_dropped", "n_contaminants_kept",
    "n_clean_dropped", "n_clean_kept", "sensitivity", "specificity", "j"
  ))
  expect_identical(out$.group, c("a", "b"))
  # cell b has no contaminants: its sensitivity and j are undefined
  expect_identical(out$n_contaminants_dropped, c(4L, 0L))
  expect_identical(out$n_clean_dropped, c(1L, 2L))
  expect_identical(out$n_clean_kept, c(4L, 2L))
  expect_equal(out$sensitivity, c(2 / 3, NA))
  expect_equal(out$j, c(7 / 15, NA))
  a <- screen_score(keep11, reason11, truth11)
  b <- screen_score(keep[12:15], reason[12:15], truth[12:15])
  expect_equal(out[-1], rbind(a, b), ignore_attr = TRUE)
})

test_that("cells follow sorted key order and end with the missing-key row", {
  out <- screen_score(
    c(TRUE, FALSE, TRUE, FALSE, TRUE),
    c(NA, "contaminant", NA, "contaminant", NA),
    c(FALSE, TRUE, TRUE, TRUE, FALSE),
    .by = data.frame(g = c("b", "a", NA, "b", "a"))
  )

  expect_identical(out$g, c("a", "b", NA))
  expect_identical(out$n_trials, c(2L, 2L, 1L))
  expect_identical(out$n_contaminants_dropped, c(1L, 1L, 0L))
  expect_identical(out$n_contaminants_kept, c(0L, 0L, 1L))
  expect_identical(out$n_clean_kept, c(1L, 1L, 0L))
})

test_that("a process row is kept in each cell that has the process", {
  out <- screen_score(
    c(FALSE, TRUE, FALSE, TRUE),
    c("contaminant", NA, "contaminant", NA),
    c(TRUE, FALSE, TRUE, FALSE),
    process = c("delay", "clean", "lapse", "clean"),
    .by = c("a", "a", "b", "b")
  )

  expect_identical(out$.group, c("a", "a", "b", "b"))
  expect_identical(out$process, c(NA, "delay", NA, "lapse"))
})

test_that("a key named process is refused when a process column is returned", {
  expect_error(
    screen_score(
      c(FALSE, TRUE), c("contaminant", NA), c(TRUE, FALSE),
      process = c("delay", "clean"), .by = data.frame(process = c("a", "b"))
    ),
    "a column of the result"
  )
})

test_that("screen_score() binds inside reframe() for any processes per cell", {
  skip_if_not_installed("dplyr")
  d <- data.frame(
    cell = c("a", "a", "a", "b", "b", "b"),
    keep = c(FALSE, TRUE, TRUE, FALSE, TRUE, TRUE),
    truth = c(TRUE, FALSE, FALSE, TRUE, FALSE, TRUE),
    process = c("delay", "clean", "clean", "lapse", "clean", "delay")
  )
  d$reason <- ifelse(d$keep, NA_character_, "contaminant")
  out <- dplyr::reframe(
    d, screen_score(keep, reason, truth, process),
    .by = cell
  )

  expect_identical(out$cell, c("a", "a", "b", "b", "b"))
  expect_identical(out$process, c(NA, "delay", NA, "delay", "lapse"))
  expect_identical(out$n_contaminants_dropped, c(1L, 1L, 1L, 0L, 1L))
  expect_identical(out$n_contaminants_kept, c(0L, 0L, 1L, 1L, 0L))
  expect_false(anyNA(out$n_trials))
  expect_identical(ncol(out), 13L)
})

test_that("screen_score() works on the columns of a screen after mutate()", {
  skip_if_not_installed("dplyr")
  out <- dplyr::reframe(
    dplyr::mutate(
      rt_example,
      scr = rt_screen(rt, rule_oracle(contaminant), .by = id),
      keep = scr$.keep, reason = scr$.reason
    ),
    screen_score(keep, reason, contaminant),
    .by = condition
  )

  expect_setequal(out$condition, c("hard", "easy"))
  expect_identical(out$specificity, c(1, 1))
})

test_that("shared columns agree with screen_counts() on rt_example", {
  by <- rt_example[c("id", "condition")]
  scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = by)
  scored <- screen_score(
    scr$.keep, scr$.reason, rt_example$contaminant, .by = by
  )
  counted <- screen_counts(scr$.keep, scr$.reason, .by = by)
  shared <- c(
    "id", "condition", "n_trials", "n_dropped", "prop_dropped", "n_missing"
  )

  expect_identical(scored[shared], counted[shared])
})

test_that("perfect exclusion scores 1, 1 and 1 and no exclusion 0, 1 and 0", {
  truth <- rt_example$contaminant
  perfect <- rt_screen(rt_example$rt, rule_oracle(truth))
  nothing <- rt_screen(rt_example$rt, rule_none())
  best <- screen_score(perfect$.keep, perfect$.reason, truth)
  worst <- screen_score(nothing$.keep, nothing$.reason, truth)

  expect_identical(best$sensitivity, 1)
  expect_identical(best$specificity, 1)
  expect_identical(best$j, 1)
  expect_identical(best$n_dropped, sum(truth))
  expect_identical(worst$sensitivity, 0)
  expect_identical(worst$specificity, 1)
  expect_identical(worst$j, 0)
  expect_identical(worst$n_dropped, 0L)
})

test_that("trials without a response time are not scored as flagged", {
  rt <- rt_example$rt
  rt[c(1, 2)] <- NA
  scr <- rt_screen(rt, rule_none())
  out <- screen_score(scr$.keep, scr$.reason, rt_example$contaminant)

  expect_identical(out$n_missing, 2L)
  expect_identical(out$n_trials, nrow(rt_example) - 2L)
  expect_identical(out$n_dropped, 0L)
  expect_identical(out$specificity, 1)
})

test_that("empty denominators give NA, without a warning", {
  expect_no_warning({
    none <- screen_score(c(TRUE, FALSE), c(NA, "too_fast"), c(FALSE, FALSE))
    clean_free <- screen_score(c(TRUE, FALSE), c(NA, "too_fast"), c(TRUE, TRUE))
    all_missing <- screen_score(
      c(FALSE, FALSE), c("missing", "missing"), c(TRUE, FALSE)
    )
  })

  expect_identical(none$sensitivity, NA_real_)
  expect_identical(none$j, NA_real_)
  expect_identical(none$specificity, 0.5)
  expect_identical(clean_free$specificity, NA_real_)
  expect_identical(clean_free$j, NA_real_)
  expect_identical(clean_free$sensitivity, 0.5)
  expect_identical(all_missing$n_trials, 0L)
  expect_identical(all_missing$n_missing, 2L)
  expect_identical(all_missing$prop_dropped, NA_real_)
  expect_identical(all_missing$sensitivity, NA_real_)
  expect_identical(all_missing$specificity, NA_real_)
})

test_that("counts are integer and rates double, in every row", {
  out <- screen_score(keep11, reason11, truth11, process = process11)
  ints <- c(
    "n_trials", "n_dropped", "n_missing", "n_contaminants_dropped",
    "n_contaminants_kept", "n_clean_dropped", "n_clean_kept"
  )
  rates <- c("prop_dropped", "sensitivity", "specificity", "j")
  empty <- screen_score(c(TRUE, FALSE), c(NA, "too_fast"), c(FALSE, FALSE))

  for (x in list(out, empty)) {
    expect_true(all(vapply(x[ints], is.integer, logical(1))))
    expect_true(all(vapply(x[rates], is.double, logical(1))))
  }
  expect_type(out$process, "character")
})

test_that("a call without a required argument says which one is missing", {
  expect_error(screen_score(), "'keep' is required")
  expect_error(screen_score(TRUE), "'reason' is required")
  expect_error(screen_score(TRUE, NA_character_), "'truth' is required")
})

test_that("screen_score() refuses input that is not a screen with its truth", {
  expect_error(
    screen_score(1:2, c(NA, NA), c(TRUE, FALSE)),
    "'keep' must be a logical vector.", fixed = TRUE
  )
  expect_error(
    screen_score(c(TRUE, NA), c(NA, NA), c(TRUE, FALSE)),
    "'keep' must not contain missing values", fixed = TRUE
  )
  expect_error(
    screen_score(c(TRUE, FALSE), 1:2, c(TRUE, FALSE)),
    "'reason' must be a character vector", fixed = TRUE
  )
  expect_error(
    screen_score(c(TRUE, FALSE), NA_character_, c(TRUE, FALSE)),
    "'reason' must have the same length as 'keep'.", fixed = TRUE
  )
  expect_error(
    screen_score(c(TRUE, FALSE), c("too_fast", NA), c(TRUE, FALSE)),
    "kept trials carry a reason", fixed = TRUE
  )
  expect_error(
    screen_score(c(TRUE, FALSE), c(NA, "x"), c("yes", "no")),
    "'truth' must be a logical vector, or 0 and 1.", fixed = TRUE
  )
  expect_error(
    screen_score(c(TRUE, FALSE), c(NA, "x"), c(1, 2)),
    "'truth' must be a logical vector, or 0 and 1.", fixed = TRUE
  )
  expect_error(
    screen_score(c(TRUE, FALSE), c(NA, "x"), TRUE),
    "'truth' must have the same length as 'keep'.", fixed = TRUE
  )
  expect_error(
    screen_score(c(TRUE, FALSE), c(NA, "x"), c(TRUE, NA)),
    "'truth' must not contain missing values.", fixed = TRUE
  )
})

test_that("process and truth must agree, in both directions", {
  disagree <- "'process' and 'truth' disagree"
  expect_error(
    screen_score(
      c(TRUE, FALSE), c(NA, "x"), c(TRUE, FALSE), c("clean", "clean")
    ),
    disagree, fixed = TRUE
  )
  expect_error(
    screen_score(
      c(TRUE, FALSE), c(NA, "x"), c(TRUE, FALSE), c("delay", "delay")
    ),
    disagree, fixed = TRUE
  )
  expect_error(
    screen_score(c(TRUE, FALSE), c(NA, "x"), c(TRUE, FALSE), "delay"),
    "'process' must have the same length as 'keep'", fixed = TRUE
  )
  expect_error(
    screen_score(c(TRUE, FALSE), c(NA, "x"), c(TRUE, FALSE), c("delay", NA)),
    "without missing values", fixed = TRUE
  )
})
