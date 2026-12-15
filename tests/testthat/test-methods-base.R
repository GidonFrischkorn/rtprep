d <- methods_data()
by <- d[c("id", "condition")]
rules <- list(
  cutoff = rule_cutoff(0.18, 3),
  mad = rule_mad(2.5),
  lapse = methods_lapse_rule()
)

test_that("as.data.frame() of a comparison is one row per trial and rule", {
  cmp <- screen_compare(d$rt, rules, .by = by)
  out <- as.data.frame(cmp)

  expect_identical(class(out), "data.frame")
  expect_named(out, c(".trial", ".rule", ".keep", ".prob", ".reason"))
  expect_identical(nrow(out), nrow(d) * 3L)
  expect_identical(out$.rule, rep(c("cutoff", "mad", "lapse"), each = nrow(d)))
  expect_identical(out$.trial, rep(seq_len(nrow(d)), 3L))

  # hand tally for the two rules whose decision is one comparison
  seen <- !is.na(d$rt)
  expect_identical(
    out$.keep[out$.rule == "cutoff"], seen & d$rt >= 0.18 & d$rt <= 3
  )
  expect_identical(
    out$.keep[out$.rule == "lapse"], seen & d$rt <= 1.5,
    ignore_attr = TRUE
  )
})

test_that("a comparison's table equals each rule's own screen", {
  cmp <- screen_compare(d$rt, rules, .by = by)
  out <- as.data.frame(cmp)
  for (label in names(rules)) {
    single <- rt_screen(d$rt, rules[[label]], .by = by)
    rows <- out[out$.rule == label, ]
    expect_identical(rows$.keep, single$.keep)
    expect_equal(rows$.prob, single$.prob)
    expect_identical(rows$.reason, single$.reason)
  }
  lapse <- out[out$.rule == "lapse", ]
  expect_identical(
    lapse$.reason,
    ifelse(is.na(d$rt), "missing", ifelse(d$rt > 1.5, "lapse", NA_character_))
  )
})

test_that("as_tibble() works on a comparison through as.data.frame()", {
  skip_if_not_installed("tibble")
  cmp <- screen_compare(d$rt, rules, .by = by)
  expect_identical(nrow(tibble::as_tibble(cmp)), nrow(d) * 3L)
})

test_that("as.data.frame() of a trial report is one row of numbers", {
  scr <- methods_screen(d, methods_lapse_rule())
  rep <- report_screening(scr)
  out <- as.data.frame(rep)

  expect_identical(class(out), "data.frame")
  expect_identical(nrow(out), 1L)
  expect_identical(out$rule, "lapse")
  expect_identical(out$n_trials, nrow(d))
  expect_identical(out$n_missing, sum(is.na(d$rt)))
  expect_identical(out$n_screened, sum(!is.na(d$rt)))
  expect_identical(out$n_excluded, sum(!scr$.keep) - sum(is.na(d$rt)))
  expect_equal(
    out$prop_excluded, sum(d$rt > 1.5, na.rm = TRUE) / sum(!is.na(d$rt))
  )
  expect_identical(out$n_lapse, sum(d$rt > 1.5, na.rm = TRUE))
  expect_identical(out$n_cells, 8L)
  expect_false(any(vapply(out, is.list, logical(1))))
  expect_false(any(c("text", "words") %in% names(out)))
  # one column per reason present: the tally is complete
  reasons <- grep("^n_(lapse|missing|too_)", names(out), value = TRUE)
  expect_true("n_lapse" %in% reasons)
})

test_that("a report row's per-cell range is the cells' own drop rates", {
  scr <- methods_screen(d)
  out <- as.data.frame(report_screening(scr))
  seen <- !is.na(d$rt)
  rate <- tapply(
    !scr$.keep[seen], list(d$id[seen], d$condition[seen]), mean
  )
  expect_equal(out$prop_dropped_min, min(rate))
  expect_equal(out$prop_dropped_max, max(rate))
})

test_that("as.data.frame() of a report with participants has the numbers it quotes", {
  withr::local_seed(3)
  sim <- r_contaminated_simulation(
    8, 80, rate = c(0.02, 0.05, 0.1, 0.15, 0.2, 0.3, 0.4, 0.5)
  )
  scr <- rt_screen(sim$rt, rule_mad(2.5), .by = sim$id)
  crit <- list(participant_lost(0.1))
  tab <- screen_participants(
    sim$id, crit, response = sim$response, keep = scr$.keep
  )
  rep <- report_screening(scr, groups = "id", id = "id", participants = tab)
  out <- as.data.frame(rep)

  kept_ids <- tab$id[tab$.keep]
  expect_gt(sum(!tab$.keep), 0L)
  expect_identical(out$n_participants, 8L)
  expect_identical(out$n_participants_excluded, sum(!tab$.keep))
  expect_identical(out$n_participants_kept, sum(tab$.keep))
  expect_identical(
    out$n_trials_final, sum(scr$.keep & sim$id %in% kept_ids)
  )
  expect_match(rep$text, paste0(
    "The final sample comprised ", out$n_participants_kept, " participants and ",
    out$n_trials_final, " trials."
  ), fixed = TRUE)
  expect_false(any(vapply(out, is.list, logical(1))))
  # a report without participants keeps the columns it had
  expect_false(
    any(grepl("participants|_final", names(as.data.frame(report_screening(scr)))))
  )
})

test_that("as.data.frame() of a participant report is the scalar elements", {
  dat <- participant_cases()
  tab <- suppressMessages(screen_cases(dat))
  out <- as.data.frame(report_screening(tab))

  expect_identical(nrow(out), 1L)
  expect_identical(out$n_participants, nrow(tab))
  expect_identical(out$n_participants_excluded, sum(!tab$.keep))
  expect_identical(out$n_participants_kept, sum(tab$.keep))
  expect_equal(out$prop_participants_excluded, mean(!tab$.keep))
  expect_identical(out$n_trials_excluded, sum(tab$n_trials[!tab$.keep]))
  expect_false("n_excluded" %in% names(out))
})

test_that("as.data.frame() of a report without elements is refused", {
  expect_error(
    as.data.frame(structure(list(text = "x"), class = "rtprep_report")),
    "no elements to tabulate"
  )
})

test_that("summary() of a screen is a classed list that matches a hand tally", {
  scr <- methods_screen(d, methods_lapse_rule())
  s <- summary(scr)

  expect_s3_class(s, "summary.rtprep_screen")
  expect_named(s, c("overall", "reasons"))
  n_lapse <- sum(d$rt > 1.5, na.rm = TRUE)
  expect_identical(s$overall$n_trials, sum(!is.na(d$rt)))
  expect_identical(s$overall$n_dropped, n_lapse)
  expect_identical(s$overall$n_missing, 2L)
  expect_identical(s$reasons$reason, c("lapse", "missing"))
  expect_identical(s$reasons$n, c(n_lapse, 2L))
  # the share is of the trials the rule saw; missing trials were not seen
  expect_equal(s$reasons$prop, c(n_lapse / sum(!is.na(d$rt)), NA))
  expect_output(print(s), "lapse")
})

test_that("summary() of a screen that kept everything has no reason rows", {
  scr <- rt_screen(c(0.5, 0.6, 0.7), rule_none())
  s <- summary(scr)
  expect_identical(nrow(s$reasons), 0L)
  expect_identical(s$overall$n_dropped, 0L)
  expect_output(print(s), "0")
})

test_that("summary() ignores the four columns' statistics", {
  scr <- methods_screen(d)
  expect_false(inherits(summary(scr), "table"))
  expect_false("N.unique" %in% names(unclass(summary(scr))))
})

test_that("a report with nothing excluded tabulates without reasons", {
  for (rule in list(rule_none(), rule_cutoff(0, Inf), rule_mad(100))) {
    scr <- rt_screen(d$rt, rule, .by = by)
    expect_identical(sum(!scr$.keep & !is.na(d$rt)), 0L)
    out <- as.data.frame(report_screening(scr))
    expect_identical(nrow(out), 1L)
    expect_identical(out$n_excluded, 0L)
    expect_equal(out$prop_excluded, 0)
    expect_identical(out$n_missing, 2L)
    expect_identical(out$n_trials, nrow(d))
    expect_false(any(grepl("^n_(too_|contaminant)", names(out))))
  }
})
