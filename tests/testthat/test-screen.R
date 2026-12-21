# The engine's contract is the package's reason to exist: whatever rule goes in,
# the same four per-trial columns come out, in input order, one row per input
# trial. These tests pin that contract down independently of any rule's maths.

rt_fixture <- function() {
  c(0.10, 0.32, 0.35, 0.38, 0.41, 0.44, 0.47, 0.50, 0.55, 4.00)
}

test_that("the return object has the documented shape and types", {
  rt <- rt_fixture()
  out <- rt_screen(rt, rule = rule_cutoff(0.18, 3))

  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), length(rt))
  expect_equal(names(out), c(".keep", ".prob", ".rule", ".reason"))
  expect_type(out$.keep, "logical")
  expect_type(out$.prob, "double")
  expect_type(out$.rule, "character")
  expect_type(out$.reason, "character")
  expect_equal(unique(out$.rule), "cutoff(0.18, 3)")
  expect_equal(attr(out, "row.names"), seq_along(rt))
})

test_that("deterministic rules return probabilities of exactly 0 or 1", {
  out <- rt_screen(rt_fixture(), rule = rule_sd(2))
  expect_true(all(out$.prob %in% c(0, 1)))
})

test_that("the threshold moves the keep set as documented", {
  # hybrid is the one rule whose .prob lands on 0.5, so it is where a threshold
  # actually bites. Assert the keep sets, not the expression that produced them.
  rt <- c(0.30, 0.32, 0.34, 0.36, 0.38, 0.40, 0.42, 0.44, 0.60, 4.00)
  out <- rt_screen(rt, rule = rule_recursive("hybrid"))
  half <- out$.prob == 0.5
  expect_true(any(out$.prob == 0), info = "fixture needs a rejected trial")

  # below 0.5 the disputed trials survive; at or above it they do not
  lenient <- rt_screen(rt, rule = rule_recursive("hybrid"), threshold = 0.25)
  strict <- rt_screen(rt, rule = rule_recursive("hybrid"), threshold = 0.75)
  expect_equal(lenient$.keep, out$.prob >= 0.5)
  expect_equal(strict$.keep, out$.prob == 1)
  expect_true(all(lenient$.keep[half]))
  expect_false(any(strict$.keep[half]))

  # threshold = 1 drops everything, threshold = 0 keeps whatever the rule did
  # not reject outright
  expect_false(any(rt_screen(rt, rule = rule_none(), threshold = 1)$.keep))
  expect_equal(
    rt_screen(rt, rule = rule_recursive("hybrid"), threshold = 0)$.keep,
    out$.prob > 0
  )
})

test_that("a kept trial never carries a reason", {
  rt <- c(0.30, 0.35, 0.40, 0.45, 5.0)
  # threshold = 1 drops trials the rule never flagged: they are dropped by the
  # policy, so they carry no rule reason
  out <- rt_screen(rt, rule = rule_cutoff(0.18, 3), threshold = 1)
  expect_false(any(out$.keep))
  expect_equal(out$.reason, c(NA, NA, NA, NA, "too_slow"))

  # and under any policy, .reason is NA wherever .keep is TRUE
  for (th in c(0, 0.25, 0.5)) {
    scr <- rt_screen(rt, rule = rule_recursive("hybrid"), threshold = th)
    expect_true(all(is.na(scr$.reason[scr$.keep])))
  }
})

test_that("the probabilistic policy matches threshold for 0/1 rules", {
  rt <- rt_fixture()
  det <- rt_screen(rt, rule = rule_cutoff(0.18, 3))
  prob <- rt_screen(rt, rule = rule_cutoff(0.18, 3), policy = "probabilistic")
  expect_equal(prob$.keep, det$.keep)
  expect_equal(prob$.prob, det$.prob)
})

test_that("the rule is the second positional argument", {
  rt <- rt_fixture()
  expect_equal(
    rt_screen(rt, rule_cutoff(0.18, 3)),
    rt_screen(rt, rule = rule_cutoff(0.18, 3))
  )
  # response comes third, and is named in every documented call
  d <- data.frame(rt = c(0.2, 0.3, 0.5, 0.6), correct = c(0, 0, 1, 1))
  expect_equal(
    rt_screen(d$rt, rule_ewma(), response = d$correct),
    rt_screen(d$rt, rule_ewma(), d$correct)
  )
  # a response vector in the rule's position fails loudly, not silently
  expect_error(rt_screen(d$rt, d$correct, rule_ewma()), "must be a rule object")
})

test_that("the policy argument is policy, and the old name is refused", {
  rt <- rt_fixture()
  # partial matching cannot rescue the old spelling: "keep" is not a prefix
  expect_error(
    rt_screen(rt, rule_cutoff(0.18, 3), keep = "threshold"), "unused argument"
  )
  expect_error(
    rt_screen(rt, rule_none(), policy = "sometimes"), "should be one"
  )
})

# --- rt_keep() --------------------------------------------------------------

test_that("rt_keep() is the .keep column, and nothing else", {
  rt <- rt_fixture()
  scr <- rt_screen(rt, rule_cutoff(0.18, 3))
  keep <- suppressMessages(rt_keep(rt, rule_cutoff(0.18, 3)))

  expect_type(keep, "logical")
  expect_length(keep, length(rt))
  expect_null(attributes(keep))
  expect_equal(keep, scr$.keep)
})

test_that("rt_keep() reports the drop count once, and can be told not to", {
  rt <- rt_fixture()
  expect_message(
    rt_keep(rt, rule_cutoff(0.18, 3)),
    "cutoff\\(0.18, 3\\): dropped 2 of 10 trials \\(20.0%\\)"
  )
  expect_silent(rt_keep(rt, rule_cutoff(0.18, 3), quiet = TRUE))
  # nothing dropped is still worth one line: silence would read as "not run"
  expect_message(rt_keep(rt, rule_none()), "dropped 0 of 10 trials \\(0.0%\\)")
})

test_that("rt_keep() counts missing trials as dropped and says so", {
  rt <- c(rt_fixture(), NA, NA)
  expect_message(
    rt_keep(rt, rule_cutoff(0.18, 3)),
    "dropped 4 of 12 trials \\(33.3%\\), 2 of them missing"
  )
  expect_false(any(suppressMessages(rt_keep(rt, rule_cutoff(0.18, 3)))[11:12]))
})

test_that("rt_keep() forwards grouping, response, and the policy", {
  rt <- c(0.3, 5.0, 0.4, 0.35, 6.0, 0.45)
  id <- c("b", "a", "a", "b", "b", "a")
  expect_equal(
    suppressMessages(rt_keep(rt, rule_sd(1.5), .by = id)),
    rt_screen(rt, rule_sd(1.5), .by = id)$.keep
  )
  # one message for the whole call, not one per group
  expect_message(rt_keep(rt, rule_sd(1.5), .by = id), "dropped", all = TRUE)
  expect_length(
    capture_messages(rt_keep(rt, rule_sd(1.5), .by = id)), 1L
  )

  d <- data.frame(rt = c(0.2, 0.3, 0.5, 0.6), correct = c(0, 0, 1, 1))
  expect_equal(
    suppressMessages(rt_keep(d$rt, rule_ewma(), response = d$correct)),
    rt_screen(d$rt, rule_ewma(), response = d$correct)$.keep
  )
  expect_error(rt_keep(d$rt, rule_ewma()), "requires 'response'")

  expect_equal(
    suppressMessages(rt_keep(rt, rule_recursive("hybrid"), threshold = 0.75)),
    rt_screen(rt, rule_recursive("hybrid"), threshold = 0.75)$.keep
  )
  expect_error(rt_keep(rt, rule_none(), keep = "threshold"), "unused argument")
})

# --- screen_fits() ----------------------------------------------------------

test_that("screen_fits() is the fits table, and nothing else", {
  rt <- c(0.3, 5.0, 0.4, 0.35, 6.0, 0.45)
  id <- c("b", "a", "a", "b", "b", "a")
  scr <- rt_screen(rt, rule_sd(1.5), .by = id)
  fits <- screen_fits(rt, rule_sd(1.5), .by = id)

  expect_s3_class(fits, "data.frame")
  expect_equal(fits, attr(scr, "fits"))
  expect_equal(attr(fits, "row.names"), seq_len(nrow(fits)))
  expect_null(attr(fits, "fits"))
})

test_that("screen_fits() reports the drop counts under the stated policy", {
  rt <- rt_fixture()
  # threshold = 1 drops every trial the rule did not reject outright, so the
  # count in the table has to move with the policy, not with the rule
  expect_equal(screen_fits(rt, rule_none())$n_dropped, 0L)
  expect_equal(screen_fits(rt, rule_none(), threshold = 1)$n_dropped, 10L)
  expect_equal(
    screen_fits(rt, rule_cutoff(0.18, 3), threshold = 1)$n_dropped,
    sum(!rt_screen(rt, rule_cutoff(0.18, 3), threshold = 1)$.keep)
  )
  expect_error(
    screen_fits(rt, rule_none(), keep = "threshold"), "unused argument"
  )
})

test_that("input order is preserved for grouped input", {
  rt <- c(0.3, 5.0, 0.4, 0.35, 6.0, 0.45)
  id <- c("b", "a", "a", "b", "b", "a")

  out <- rt_screen(rt, rule = rule_cutoff(0.18, 3), .by = id)
  expect_equal(out$.keep, rt >= 0.18 & rt <= 3)

  # a rule whose statistics are group-dependent must give the same answer
  # whether or not the rows arrive sorted by group
  ord <- order(id)
  sorted <- rt_screen(rt[ord], rule = rule_sd(1.5), .by = id[ord])
  unsorted <- rt_screen(rt, rule = rule_sd(1.5), .by = id)
  expect_equal(unsorted$.keep[ord], sorted$.keep)
})

test_that(".by accepts vectors, factors, lists and data frames", {
  rt <- rep(c(0.3, 0.4, 0.5, 3.0), 4)
  a <- rep(c("x", "y"), each = 8)
  b <- rep(c("p", "q"), 8)

  ref <- rt_screen(rt, rule = rule_sd(1.5), .by = interaction(a, b))
  expect_equal(
    rt_screen(rt, rule = rule_sd(1.5), .by = list(a, b))$.keep,
    ref$.keep
  )
  expect_equal(
    rt_screen(rt, rule = rule_sd(1.5), .by = data.frame(a = a, b = b))$.keep,
    ref$.keep
  )
  expect_equal(
    rt_screen(rt, rule = rule_sd(1.5), .by = factor(a))$.keep,
    rt_screen(rt, rule = rule_sd(1.5), .by = a)$.keep
  )
})

test_that("groups are screened independently", {
  # the 0.90 is extreme within its own group but unremarkable once the slower
  # group is pooled in, so grouping has to change the answer
  fast <- c(seq(0.30, 0.39, length.out = 10), 0.90)
  slow <- seq(1.00, 1.09, length.out = 10)
  rt <- c(fast, slow)
  id <- rep(c("fast", "slow"), c(11, 10))

  grouped <- rt_screen(rt, rule = rule_sd(1.5), .by = id)
  pooled <- rt_screen(rt, rule = rule_sd(1.5))

  expect_false(grouped$.keep[11])
  expect_true(all(grouped$.keep[-11]))
  expect_true(all(pooled$.keep))
})

test_that("missing RTs are flagged and left out of the statistics", {
  rt <- c(0.3, NA, 0.4, 0.5, 0.45, 0.35)
  out <- rt_screen(rt, rule = rule_sd(2))

  expect_false(out$.keep[2])
  expect_true(is.na(out$.prob[2]))
  expect_equal(out$.reason[2], "missing")

  # the remaining rows must match a screen run on the complete data alone
  complete <- rt_screen(rt[-2], rule = rule_sd(2))
  expect_equal(out$.prob[-2], complete$.prob)
})

test_that("a group of only missing RTs does not error", {
  rt <- c(NA_real_, NA_real_, 0.3, 0.4)
  id <- c("a", "a", "b", "b")
  out <- rt_screen(rt, rule = rule_sd(2), .by = id)

  expect_equal(out$.reason[1:2], c("missing", "missing"))
  expect_false(any(out$.keep[1:2]))
  fits <- attr(out, "fits")
  expect_equal(fits$n_trials[fits$.group == "a"], 0L)
})

test_that("missing group keys are treated as missing trials", {
  rt <- c(0.3, 0.4, 0.5, 0.6)
  id <- c("a", NA, "a", "a")
  out <- rt_screen(rt, rule = rule_cutoff(0.18, 3), .by = id)

  expect_equal(out$.reason[2], "missing")
  expect_false(out$.keep[2])
  expect_true(is.na(out$.prob[2]))
})

test_that("group order follows the grouping variable, not its text", {
  rt <- rep(c(0.3, 0.4, 0.5), 4)
  ids <- rep(c(2, 10, 1, 20), each = 3)
  fits <- attr(rt_screen(rt, rule = rule_cutoff(0.18, 3), .by = ids), "fits")
  expect_equal(fits$.group, c("1", "2", "10", "20"))

  g <- factor(rep(c("low", "med", "high"), each = 4),
    levels = c("low", "med", "high")
  )
  fits <- attr(
    rt_screen(rep(c(0.3, 0.4, 0.5, 0.6), 3), rule = rule_none(), .by = g),
    "fits"
  )
  expect_equal(fits$.group, c("low", "med", "high"))
})

test_that("grouping cells containing a dot are not pooled together", {
  rt <- c(0.30, 0.35, 5.0, 0.40, 0.45, 6.0)
  a <- c("a.b", "a.b", "a.b", "a", "a", "a")
  b <- c("c", "c", "c", "b.c", "b.c", "b.c")
  fits <- attr(
    rt_screen(rt, rule = rule_cutoff(0.18, 3), .by = list(a, b)), "fits"
  )
  expect_equal(nrow(fits), 2L)
})

test_that("the fits attribute has one documented row per group", {
  rt <- c(0.3, 0.4, 5.0, 0.35, 0.45, 6.0)
  id <- c("a", "a", "a", "b", "b", "b")
  out <- rt_screen(rt, rule = rule_cutoff(0.18, 3), .by = id)
  fits <- attr(out, "fits")

  expect_s3_class(fits, "data.frame")
  expect_equal(nrow(fits), 2L)
  expect_true(all(
    c(".group", "n_trials", "n_dropped", "prop_dropped") %in% names(fits)
  ))
  expect_equal(fits$.group, c("a", "b"))
  expect_equal(fits$n_trials, c(3L, 3L))
  expect_equal(fits$n_dropped, c(1L, 1L))
  expect_equal(fits$prop_dropped, c(1 / 3, 1 / 3))

  ungrouped <- attr(rt_screen(rt, rule = rule_cutoff(0.18, 3)), "fits")
  expect_equal(ungrouped$.group, "all")
  expect_equal(ungrouped$n_trials, 6L)
})

test_that("rt_screen() rejects malformed input", {
  rt <- rt_fixture()

  expect_error(rt_screen("a", rule = rule_none()), "must be a numeric vector")
  expect_error(rt_screen(numeric(0), rule = rule_none()), "has length 0")
  expect_error(rt_screen(rt, rule = "sd"), "must be a rule object")
  expect_error(rt_screen(rt, rule = rule_sd), "must be a rule object")
  expect_error(
    rt_screen(rt, response = 1:3, rule = rule_none()), "same length as"
  )
  expect_error(rt_screen(rt, rule = rule_none(), .by = 1:3), "same length as")
  expect_error(
    rt_screen(rt, rule = rule_none(), threshold = 2), "between 0 and 1"
  )
  expect_error(
    rt_screen(rt, rule = rule_none(), threshold = NA), "between 0 and 1"
  )
  expect_error(rt_screen(c(0.3, 0), rule = rule_none()), "Non-positive RT")
  expect_error(rt_screen(c(0.3, -1), rule = rule_none()), "Non-positive RT")
  expect_error(rt_screen(rt, rule = rule_ewma()), "requires 'response'")
})

test_that("implausibly large RTs warn about seconds versus milliseconds", {
  expect_warning(rt_screen(c(300, 400, 500), rule = rule_none()), "seconds")
})

test_that("rule_none() keeps everything", {
  rt <- c(0.001, 0.3, 9.9)
  out <- suppressWarnings(rt_screen(rt, rule = rule_none()))
  expect_true(all(out$.keep))
  expect_equal(out$.prob, rep(1, 3))
  expect_true(all(is.na(out$.reason)))
})

test_that("a rule with no apply_rule() method fails loudly", {
  # and fails before any group is touched, so an empty group cannot hide it
  unknown <- structure(
    list(label = "invented"),
    class = c("rtprep_rule_invented", "rtprep_rule")
  )
  expect_error(rt_screen(rt_fixture(), rule = unknown), "not yet implemented")
  expect_error(
    rt_screen(c(NA_real_, NA_real_), rule = unknown), "not yet implemented"
  )
})

test_that("a group with no usable trials is skipped, not fitted", {
  out <- rt_screen(c(NA_real_, NA_real_), rule = rule_mixture())
  expect_false(any(out$.keep))
  expect_equal(out$.reason, c("missing", "missing"))
  expect_equal(attr(out, "fits")$n_trials, 0L)
})

test_that("a missing response is treated as a missing trial", {
  # left unchecked, one NA propagates through the EWMA recursion and silently
  # switches the rule off for the whole group
  d <- data.frame(
    rt = c(seq(0.10, 0.19, length.out = 40), seq(0.50, 0.80, length.out = 60)),
    correct = c(rep(c(1, 0), length.out = 40), rep(1, 60))
  )
  full <- rt_screen(d$rt, response = d$correct, rule = rule_ewma(lambda = 0.05))

  d$correct[3] <- NA
  holed <- rt_screen(
    d$rt,
    response = d$correct, rule = rule_ewma(lambda = 0.05)
  )

  expect_equal(holed$.reason[3], "missing")
  expect_false(holed$.keep[3])
  expect_true(is.na(holed$.prob[3]))
  # the rule still fires on the trials that do have a response
  expect_gt(sum(!holed$.keep), 0.9 * sum(!full$.keep))

  # a rule that ignores accuracy is unaffected by a missing one
  expect_equal(
    rt_screen(d$rt, response = d$correct, rule = rule_cutoff(0.18, 3))$.keep,
    d$rt >= 0.18 & d$rt <= 3
  )
})

test_that("fits is an empty data frame when every group key is missing", {
  out <- rt_screen(c(0.3, 0.4), rule = rule_sd(2), .by = c(NA, NA))
  fits <- attr(out, "fits")
  expect_s3_class(fits, "data.frame")
  expect_equal(nrow(fits), 0L)
  expect_true(all(
    c(".group", "n_trials", "n_dropped", "prop_dropped") %in% names(fits)
  ))
  expect_false(any(out$.keep))
})

# --- the returned object ----------------------------------------------------

test_that("the return is a data frame with one row per trial", {
  scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = rt_example$id)
  expect_s3_class(scr, "rtprep_screen")
  expect_s3_class(scr, "data.frame")
  expect_equal(nrow(scr), nrow(rt_example))
  expect_identical(class(as.data.frame(scr)), "data.frame")
  expect_null(attr(as.data.frame(scr), "fits"))
})

# The pipeline claim: inside a grouped verb the rule runs once per group, and
# that must give the keep vector of the plain call with the same grouping.
test_that("grouped dplyr verbs give the keep vector of the plain .by call", {
  skip_if_not_installed("dplyr")
  skip_if_not_installed("tibble")
  d <- tibble::as_tibble(rt_example)
  rule <- rule_mad(2.5)
  plain_scr <- rt_screen(d$rt, rule, .by = list(d$id, d$condition))
  plain <- plain_scr$.keep
  # the grouping has to matter, or the comparison proves nothing
  expect_false(identical(plain, rt_screen(d$rt, rule)$.keep))
  expect_false(identical(plain, rt_screen(d$rt, rule, .by = d$id)$.keep))

  by_arg <- dplyr::mutate(
    d, kept = rt_screen(rt, rule)$.keep, .by = c(id, condition)
  )
  expect_identical(by_arg$kept, plain)

  grouped <- dplyr::ungroup(dplyr::mutate(
    dplyr::group_by(d, id, condition), kept = rt_screen(rt, rule)$.keep
  ))
  expect_identical(grouped$kept, plain)

  packed <- dplyr::mutate(d, scr = rt_screen(rt, rule), .by = c(id, condition))
  expect_identical(packed$scr$.keep, plain)
  expect_identical(packed$scr$.prob, plain_scr$.prob)

  filtered <- suppressMessages(dplyr::filter(
    d, rt_keep(rt, rule), .by = c(id, condition)
  ))
  expect_equal(nrow(filtered), sum(plain))
  expect_identical(filtered$trial, d$trial[plain])
})

test_that("reframe() returns the plain call's decisions, group by group", {
  skip_if_not_installed("dplyr")
  skip_if_not_installed("tibble")
  d <- tibble::as_tibble(rt_example)
  rule <- rule_mad(2.5)
  plain <- rt_screen(d$rt, rule, .by = list(d$id, d$condition))$.keep
  out <- dplyr::reframe(
    d, trial = trial, rt_screen(rt, rule), .by = c(id, condition)
  )
  expect_equal(nrow(out), nrow(d))
  # reframe() regroups the rows; match them back on their key
  key_out <- paste(out$id, out$condition, out$trial)
  key_in <- paste(d$id, d$condition, d$trial)
  expect_identical(out$.keep[match(key_in, key_out)], plain)
})

test_that("data.table's := with by = gives the keep vector of the plain call", {
  skip_if_not_installed("data.table")
  dt <- data.table::as.data.table(rt_example)
  rule <- rule_mad(2.5)
  plain <- rt_screen(dt$rt, rule, .by = list(dt$id, dt$condition))$.keep
  # data.table only evaluates `:=` for callers it knows to be data.table-aware;
  # a test inside the package namespace is not, so the call runs in a child of
  # the global environment.
  env <- list2env(list(dt = dt, rule = rule), parent = globalenv())
  eval(quote(
    dt[, keep := rtprep::rt_screen(rt, rule)$.keep, by = .(id, condition)]
  ), env)
  expect_identical(dt$keep, plain)
})

test_that("the fits attribute survives column subsetting and not row subsetting", {
  scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = rt_example$id)
  cols <- scr[, c(".keep", ".prob", ".rule", ".reason")]
  expect_false(is.null(attr(cols, "fits")))
  expect_s3_class(cols, "rtprep_screen")

  rows <- scr[1:10, ]
  expect_null(attr(rows, "fits"))
  expect_s3_class(rows, "rtprep_screen")
  expect_s3_class(utils::head(scr), "rtprep_screen")
})

test_that("dplyr::filter() drops the diagnostics like `[`, no wrong report", {
  skip_if_not_installed("dplyr")
  scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = rt_example$id)
  kept <- dplyr::filter(scr, .keep)

  expect_equal(nrow(kept), sum(scr$.keep))
  expect_null(attr(kept, "fits"))
  expect_identical(attr(kept, "rule"), attr(scr, "rule"))
  expect_error(report_screening(kept), "lost its per-group diagnostics")
  expect_match(
    paste(utils::capture.output(print(kept)), collapse = " "),
    "dropped by subsetting"
  )
  expect_null(attr(dplyr::slice_head(scr, n = 10), "fits"))
  expect_null(attr(dplyr::slice(scr, c(1, 1)), "fits"))
  # as many rows as before, but not the same rows: the counts no longer fit
  expect_null(attr(dplyr::slice(scr, rep(1L, nrow(scr))), "fits"))

  # rows that are all still there keep their table: a reorder
  sorted <- dplyr::arrange(scr, .prob)
  expect_identical(attr(sorted, "fits"), attr(scr, "fits"))
  expect_identical(
    report_screening(sorted, groups = "participant")$text,
    report_screening(scr, groups = "participant")$text
  )
})

test_that("rbind() of screens gives a plain data frame, says if rules differ", {
  d <- rt_example[1:80, ]
  by_sd <- rt_screen(d$rt, rule_sd(2.5))
  by_mad <- rt_screen(d$rt, rule_mad(2.5))

  expect_message(both <- rbind(by_sd, by_mad), "different rules")
  expect_message(
    rbind(by_sd, by_mad), "sd\\(2\\.5, mean, sd\\), sd\\(2\\.5, median, mad\\)"
  )
  expect_identical(class(both), "data.frame")
  expect_equal(nrow(both), 160L)
  expect_identical(names(both), names(as.data.frame(by_sd)))
  expect_null(attr(both, "rule"))
  expect_null(attr(both, "fits"))
  expect_identical(both$.keep, c(by_sd$.keep, by_mad$.keep))

  # one message per call, however many screens
  msgs <- character()
  withCallingHandlers(
    rbind(by_sd, by_mad, by_sd),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_length(msgs, 1L)

  # the same rule twice has nothing to warn about, and is still a plain frame
  expect_no_message(same <- rbind(by_sd, by_sd))
  expect_identical(class(same), "data.frame")
  expect_equal(nrow(same), 160L)

  # a plain data frame after a screen joins it
  expect_identical(class(rbind(by_sd, as.data.frame(by_sd))), "data.frame")

  # the arguments of base rbind() for data frames still work, and are not
  # mistaken for screens
  plain <- rbind(by_sd, by_sd, make.row.names = FALSE)
  expect_identical(rownames(plain), as.character(seq_len(160L)))
  expect_equal(nrow(plain), 160L)
  expect_identical(
    rbind(by_sd, by_sd, stringsAsFactors = FALSE),
    rbind(as.data.frame(by_sd), as.data.frame(by_sd))
  )
})

test_that("dplyr::bind_rows() keeps the first screen's rule, as documented", {
  skip_if_not_installed("dplyr")
  d <- rt_example[1:80, ]
  by_sd <- rt_screen(d$rt, rule_sd(2.5))
  by_mad <- rt_screen(d$rt, rule_mad(2.5))
  bound <- dplyr::bind_rows(by_sd, by_mad)
  expect_equal(nrow(bound), 160L)
  expect_identical(attr(bound, "rule"), attr(by_sd, "rule"))
})

test_that("the screen carries the rule and the grouping it was run with", {
  rule <- rule_mad(2.5)
  scr <- rt_screen(rt_example$rt, rule, .by = list(id = rt_example$id))

  expect_identical(attr(scr, "rule"), rule)
  expect_identical(attr(scr, "group_names"), "id")

  # a bare vector carries no name to record
  bare <- rt_screen(rt_example$rt, rule, .by = rt_example$id)
  expect_identical(attr(bare, "group_names"), NA_character_)
  expect_null(attr(rt_screen(rt_example$rt, rule), "group_names"))

  # unlike the fits table, these name the screen rather than counting it, so
  # they stay true of any subset of the rows
  expect_identical(attr(scr[1:10, ], "rule"), rule)
  expect_identical(attr(scr[1:10, ], "group_names"), "id")
  expect_null(attr(as.data.frame(scr), "rule"))
  expect_null(attr(as.data.frame(scr), "group_names"))
})

test_that("losing one of the four columns drops the class", {
  scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = rt_example$id)
  part <- scr[, c(".keep", ".prob")]
  expect_false(inherits(part, "rtprep_screen"))
  expect_identical(class(part), "data.frame")
  expect_true(is.logical(scr[, ".keep"]))
  expect_true(is.logical(scr$.keep))
})

test_that("print() reports the screen rather than every trial", {
  scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = rt_example$id)
  out <- utils::capture.output(print(scr))
  expect_lt(length(out), 20)
  expect_match(out[1], "<rtprep screen> 800 trials")
  expect_match(paste(out, collapse = " "), "kept 712")
  expect_match(paste(out, collapse = " "), "too_slow 88")
  expect_match(paste(out, collapse = " "), "794 more trials")
  expect_match(paste(out, collapse = " "), "screen_fits")
})

test_that("print() says so when the diagnostics were subset away", {
  scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = rt_example$id)
  out <- utils::capture.output(print(scr[1:5, ]))
  expect_match(paste(out, collapse = " "), "dropped by subsetting")
})

test_that("the probabilistic policy is named in the summary", {
  withr::with_seed(9, {
    scr <- rt_screen(
      rt_example$rt, rule_mixture("lognormal"),
      .by = rt_example$id, policy = "probabilistic"
    )
  })
  expect_match(paste(format(scr), collapse = " "), "probabilistic")
})

test_that("a bind_rows() of two screens is not reported, whatever their rules", {
  skip_if_not_installed("dplyr")
  withr::local_seed(21)
  a <- r_contaminated(200, rate = 0.02)
  b <- r_contaminated(300, rate = 0.3, process = "delay")
  ida <- rep(paste0("a", 1:4), each = 50)
  idb <- rep(paste0("b", 1:6), each = 50)
  sa <- rt_screen(a$rt, rule_mad(2.5), .by = ida)
  same <- dplyr::bind_rows(sa, rt_screen(b$rt, rule_mad(2.5), .by = idb))
  other <- dplyr::bind_rows(sa, rt_screen(b$rt, rule_cutoff(0.2, 3), .by = idb))
  for (joined in list(same, other)) {
    expect_error(report_screening(joined), "report_screening\\(\\) on the screen")
    expect_error(report_screening(joined, groups = "participant"), "rows changed")
  }
})

test_that("screens that describe their rows are still reported with their own counts", {
  withr::local_seed(7)
  d <- r_contaminated(400, rate = 0.1)
  id <- rep(paste0("p", 1:8), each = 50)
  rt_missing <- d$rt
  rt_missing[c(3, 77)] <- NA
  screens <- list(
    plain = rt_screen(d$rt, rule_mad(2.5), .by = id),
    probabilistic = rt_screen(
      d$rt, rule_mad(2.5), .by = id, policy = "probabilistic"
    ),
    certain = rt_screen(d$rt, rule_mad(2.5), .by = id, threshold = 1),
    missing = rt_screen(rt_missing, rule_mad(2.5), .by = id),
    composite = rt_screen(
      d$rt, rule_then(rule_cutoff(0.2, 3), rule_mad(2.5)), .by = id
    )
  )
  screens$no_index <- screens$plain
  attr(screens$no_index, "group_id") <- NULL
  attr(screens$no_index, "group_keys") <- NULL
  for (nm in names(screens)) {
    scr <- screens[[nm]]
    rep <- report_screening(scr, groups = "participant")
    seen <- is.na(scr$.reason) | scr$.reason != "missing"
    expect_identical(rep$n_excluded, sum(!scr$.keep & seen), info = nm)
    expect_identical(rep$n_screened, sum(seen), info = nm)
    # the cell count and the per-cell range, from the screen's own columns
    expect_match(rep$text, "(8 cells)", fixed = TRUE, info = nm)
    per_cell <- tapply(!scr$.keep & seen, id, sum) / tapply(seen, id, sum)
    spread <- if (diff(range(per_cell)) == 0) {
      sprintf("the same %.1f%% from every cell", 100 * per_cell[[1]])
    } else {
      sprintf(
        "between %.0f%% and %.0f%% per cell",
        100 * min(per_cell), 100 * max(per_cell)
      )
    }
    expect_match(rep$text, spread, fixed = TRUE, info = nm)
  }
})

test_that("an unreadable response warns for a rule that ignores it", {
  d <- rt_example
  plain <- rt_screen(d$rt, rule_mad())
  warned <- character(0)
  scr <- withCallingHandlers(
    rt_screen(d$rt, rule_mad(), response = rep("banana", nrow(d))),
    warning = function(w) {
      warned <<- c(warned, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_equal(
    warned,
    paste0(
      "Unrecognized response values: banana. Expected values like 'upper', ",
      "'lower', 'correct', 'error', 1, 0, TRUE, or FALSE. The rule '",
      rule_mad()$label, "' does not read 'response', so the screen is not ",
      "affected."
    )
  )
  expect_equal(scr$.keep, plain$.keep)
  expect_equal(scr$.prob, plain$.prob)
  expect_equal(scr$.reason, plain$.reason)

  expect_warning(
    rt_screen(d$rt, rule_mad(), response = rep(c(1, 2), length.out = nrow(d))),
    "Numeric 'response' must be coded 0/1. Found: 2. The rule",
    fixed = TRUE
  )
})

test_that("a valid response is silent and a reading rule still stops", {
  d <- rt_example
  n <- nrow(d)
  expect_no_warning(rt_screen(
    d$rt, rule_mad(), response = rep(c("correct", "error"), length.out = n)
  ))
  expect_no_warning(
    rt_screen(d$rt, rule_mad(), response = rep(c(1, 0), length.out = n))
  )
  expect_error(
    rt_screen(d$rt, rule_ewma(), response = rep("banana", nrow(d))),
    "Unrecognized response values: banana"
  )
  expect_error(
    rt_screen(d$rt, rule_mad(), response = "correct"),
    "'response' must have the same length as 'rt'."
  )
})

test_that("a missing rule is named", {
  want <- "'rule' is required: pass a rule object, e.g. from rule_sd()."
  expect_error(rt_screen(rt_example$rt), want, fixed = TRUE)
  expect_error(rt_keep(rt_example$rt), want, fixed = TRUE)
  expect_error(screen_fits(rt_example$rt), want, fixed = TRUE)
  # naming the rule is not enough to trip it
  expect_s3_class(
    rt_screen(rt_example$rt, rule = rule_sd(2.5)), "rtprep_screen"
  )
})

test_that("the non-convergence warning counts groups, not fits", {
  d <- rt_example
  count_text <- function(rule) {
    msgs <- character(0)
    withCallingHandlers(
      rt_screen(d$rt, rule, .by = d$id),
      warning = function(w) {
        msgs <<- c(msgs, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    grep("did not converge", msgs, value = TRUE)
  }
  both <- count_text(rule_all(
    rule_mixture("exgaussian", maxit = 2), rule_mixture("lognormal", maxit = 2)
  ))
  expect_equal(
    both,
    paste0(
      "The model fit did not converge for 4 of 4 fitted group(s); those ",
      "trials were all kept. See attr(x, \"fits\") for which."
    )
  )
  # one component failing in some groups of four counts those groups once
  one <- count_text(rule_all(
    rule_mixture("lognormal", maxit = 2), rule_sd(2.5)
  ))
  expect_match(one, "for [0-4] of 4 fitted group\\(s\\)")
  fits <- suppressWarnings(screen_fits(
    d$rt, rule_all(rule_mixture("lognormal", maxit = 2), rule_sd(2.5)),
    .by = d$id
  ))
  failed <- sum(!fits$r1_converged, na.rm = TRUE)
  expect_match(one, paste0("for ", failed, " of 4 fitted"), fixed = TRUE)
})

test_that("the non-convergence warning counts a group once when components fail in different groups", {
  withr::local_seed(11)
  rt <- c(runif(60, 0.4, 0.9), runif(60, 1.5, 2.5), runif(60, 0.5, 2.0))
  by <- rep(1:3, each = 60)
  rule <- rule_all(
    rule_mixture("lognormal", bound = c(1.2, 3)),
    rule_mixture("lognormal", bound = c(0.2, 1))
  )
  fits <- suppressWarnings(screen_fits(rt, rule, .by = by))
  expect_equal(fits$r1_converged, c(FALSE, TRUE, TRUE))
  expect_equal(fits$r2_converged, c(TRUE, FALSE, TRUE))
  msgs <- character(0)
  withCallingHandlers(
    rt_screen(rt, rule, .by = by),
    warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_equal(
    grep("did not converge", msgs, value = TRUE),
    paste0(
      "The model fit did not converge for 2 of 3 fitted group(s); those ",
      "trials were all kept. See attr(x, \"fits\") for which."
    )
  )
})
