# A simulated study: participants x conditions x trials, with the truth on every
# row. Stochastic checks fix their seed and state where their tolerance comes
# from. Calls that do not test contamination pass `rate = 0` or
# `process = "delay"`, because a cell of a few trials at the default process
# can come out entirely contaminated, which r_contaminated() refuses.

R <- r_contaminated_simulation

two_conditions <- list(hard = list(), easy = list(drift = 0.5))

test_that("a study has the stated dimensions, columns, types and order", {
  withr::local_seed(1)
  sim <- R(3, 4, conditions = two_conditions, process = "delay")
  expect_identical(class(sim), "data.frame")
  expect_identical(nrow(sim), 24L)
  expect_identical(
    names(sim),
    c(
      "id", "condition", "trial", "rt", "response", "contaminant", "process",
      "true_drift", "true_bound", "true_ndt", "true_zr", "contam_rate"
    )
  )
  expect_type(sim$id, "character")
  expect_s3_class(sim$condition, "factor")
  expect_type(sim$trial, "integer")
  expect_type(sim$rt, "double")
  expect_type(sim$response, "integer")
  expect_type(sim$contaminant, "logical")
  expect_type(sim$process, "character")
  truth_cols <- c("true_drift", "true_bound", "true_ndt", "true_zr")
  for (col in c(truth_cols, "contam_rate")) {
    expect_type(sim[[col]], "double")
  }
  expect_identical(attributes(sim)$row.names, 1:24)

  cells <- interaction(sim$id, sim$condition, sim$trial, lex.order = TRUE)
  expect_identical(anyDuplicated(cells), 0L)
  expect_identical(levels(sim$condition), c("hard", "easy"))
  expect_identical(sim$id, rep(c("p1", "p2", "p3"), each = 8))
  expect_identical(
    as.character(sim$condition), rep(rep(c("hard", "easy"), each = 4), 3)
  )
  expect_identical(sim$trial, rep(1:4, 6))
})

test_that("ids are zero-padded to the width of the number of participants", {
  withr::local_seed(2)
  expect_identical(unique(R(4, 2, rate = 0)$id), paste0("p", 1:4))
  expect_identical(unique(R(12, 2, rate = 0)$id), sprintf("p%02d", 1:12))
  expect_identical(unique(R(100, 1, rate = 0)$id), sprintf("p%03d", 1:100))
})

test_that("without conditions there is no condition column", {
  withr::local_seed(3)
  sim <- R(2, 3, rate = 0)
  expect_identical(nrow(sim), 6L)
  expect_false("condition" %in% names(sim))
  expect_identical(ncol(sim), 11L)
})

test_that("a single condition is a factor with one level", {
  withr::local_seed(3)
  sim <- R(2, 3, rate = 0, conditions = list(all = list()))
  expect_identical(levels(sim$condition), "all")
  expect_identical(ncol(sim), 12L)
})

test_that("the racing generator has its own truth columns and defaults", {
  withr::local_seed(4)
  sim <- R(2, 3, generator = "rdm", rate = 0)
  expect_identical(
    names(sim)[7:10],
    c("true_drift_correct", "true_drift_error", "true_bound", "true_ndt")
  )
  expect_false("true_zr" %in% names(sim))
  expect_equal(unname(unlist(sim[1, 7:10])), c(3, 1.5, 1.5, 0.3))
  expect_equal(unname(unlist(sim[6, 7:10])), c(3, 1.5, 1.5, 0.3))
})

test_that("each participant is generated with their own contamination rate", {
  withr::local_seed(5)
  rates <- c(0.02, 0.10, 0.20, 0.30)
  sim <- R(4, 400, rate = rates)
  counts <- as.vector(tapply(sim$contaminant, sim$id, sum))
  # two-sided binomial bounds at 1e-6 per participant; over 200 seeded draws
  # the honest counts stayed inside them every time
  lower <- qbinom(5e-7, 400, rates)
  upper <- qbinom(1 - 5e-7, 400, rates)
  expect_true(all(counts >= lower & counts <= upper),
    info = paste(counts, collapse = ", ")
  )
  expect_equal(as.vector(tapply(sim$contam_rate, sim$id, unique)), rates)
})

test_that("a rate of zero gives no contaminant and any other rate can", {
  withr::local_seed(6)
  sim <- R(3, 20, rate = c(0, 0.5, 0), process = "delay")
  by_id <- split(sim, sim$id)
  expect_false(any(by_id$p1$contaminant))
  expect_false(any(by_id$p3$contaminant))
  expect_identical(unique(by_id$p1$process), "clean")
  expect_identical(unique(by_id$p3$process), "clean")
  expect_true(any(by_id$p2$contaminant))
})

test_that("conditions shift the participant's baseline, cell by cell", {
  withr::local_seed(7)
  sim <- R(3, 2,
    rate = 0, par = list(drift = c(1, 1.5, 2)),
    conditions = list(a = list(), b = list(drift = 0.5, bound = 0.25))
  )
  cells <- unique(sim[c(
    "id", "condition", "true_drift", "true_bound", "true_ndt", "true_zr"
  )])
  expect_equal(cells$true_drift, c(1, 1.5, 1.5, 2, 2, 2.5))
  expect_equal(cells$true_bound, rep(c(1.2, 1.45), 3))
  expect_equal(cells$true_ndt, rep(0.3, 6))
  expect_equal(cells$true_zr, rep(0.5, 6))

  sim <- R(4, 2,
    rate = 0,
    conditions = list(a = list(), b = list(drift = c(0.25, 0.5, 0.5, 0.75)))
  )
  cells <- unique(sim[c("id", "condition", "true_drift")])
  expect_equal(cells$true_drift[cells$condition == "b"], c(1.75, 2, 2, 2.25))
  expect_equal(cells$true_drift[cells$condition == "a"], rep(1.5, 4))
})

test_that("a function is called once with the number of participants", {
  withr::local_seed(8)
  calls <- integer()
  rate_fun <- function(n) {
    calls <<- c(calls, n)
    seq(0, 0.2, length.out = n)
  }
  sim <- R(5, 2, rate = rate_fun, process = "delay")
  expect_identical(calls, 5L)
  expect_equal(
    as.vector(tapply(sim$contam_rate, sim$id, unique)),
    c(0, 0.05, 0.10, 0.15, 0.20)
  )

  sim <- R(5, 2,
    rate = 0,
    par = list(bound = function(n) rep(2, n), drift = function(n) 1:n / 2)
  )
  expect_equal(sim$true_bound, rep(2, 10))
  expect_equal(
    as.vector(tapply(sim$true_drift, sim$id, unique)),
    c(0.5, 1, 1.5, 2, 2.5)
  )

  sim <- R(3, 2,
    rate = 0,
    conditions = list(a = list(), b = list(drift = function(n) seq_len(n)))
  )
  cells <- unique(sim[c("id", "condition", "true_drift")])
  expect_equal(cells$true_drift[cells$condition == "b"], 1.5 + 1:3)
})

test_that("the racing drift is a pair, a matrix of pairs or a function", {
  withr::local_seed(9)
  sim <- R(2, 2,
    generator = "rdm", rate = 0,
    par = list(drift = rbind(c(3, 1.5), c(2.5, 1))),
    conditions = list(a = list(), b = list(drift = c(0.5, 0)))
  )
  cells <- unique(sim[c(
    "id", "condition", "true_drift_correct", "true_drift_error"
  )])
  expect_equal(cells$true_drift_correct, c(3, 3.5, 2.5, 3))
  expect_equal(cells$true_drift_error, c(1.5, 1.5, 1, 1))

  # a pair always means the pair, also when there are two participants
  sim <- R(2, 2, generator = "rdm", rate = 0, par = list(drift = c(2, 1)))
  expect_equal(sim$true_drift_correct, rep(2, 4))
  expect_equal(sim$true_drift_error, rep(1, 4))

  sim <- R(3, 2,
    generator = "rdm", rate = 0,
    par = list(drift = function(n) cbind(2 + seq_len(n), 1))
  )
  expect_equal(as.vector(tapply(sim$true_drift_correct, sim$id, unique)), 3:5)
})

test_that("integer racing drifts give double truth columns", {
  withr::local_seed(12)
  sim <- R(2, 2,
    generator = "rdm", rate = 0,
    par = list(drift = c(3L, 1L))
  )
  expect_type(sim$true_drift_correct, "double")
  expect_type(sim$true_drift_error, "double")

  sim <- R(2, 2,
    generator = "rdm", rate = 0,
    par = list(drift = c(3L, 1L)),
    conditions = list(a = list(), b = list(drift = c(1L, 0L)))
  )
  expect_type(sim$true_drift_correct, "double")
  expect_type(sim$true_drift_error, "double")
  expect_equal(unique(sim$true_drift_correct[sim$condition == "b"]), 4)

  sim <- R(2, 2,
    generator = "rdm", rate = 0,
    par = list(drift = rbind(c(3L, 1L), c(2L, 1L)))
  )
  expect_type(sim$true_drift_correct, "double")
  expect_type(sim$true_drift_error, "double")

  sim <- R(2, 2,
    generator = "rdm", rate = 0,
    par = list(drift = function(n) cbind(rep(3L, n), rep(1L, n)))
  )
  expect_type(sim$true_drift_correct, "double")
  expect_type(sim$true_drift_error, "double")
})

test_that("the study generator hands a named mix on by name", {
  withr::local_seed(13)
  sim <- R(3, 60,
    process = "mixed", rate = 0.5,
    mix = c(delay = 1, leading_edge = 0, informationless = 0)
  )
  expect_gt(sum(sim$contaminant), 0L)
  expect_true(all(sim$process[sim$contaminant] == "delay"))
})

test_that("the study generator hands the fast-guess arguments on", {
  withr::local_seed(14)
  sim <- R(4, 400,
    process = "fast_guess", rate = 0.4,
    guess_mean = 0.262, guess_sd = 0.051, guess_accuracy = 0.9
  )
  expect_setequal(unique(sim$process), c("clean", "fast_guess"))
  g <- sim[sim$process == "fast_guess", ]
  k <- nrow(g)
  # five standard errors of a mean, an SD and a share from k guesses
  expect_lt(abs(mean(g$rt) - 0.262), 5 * 0.051 / sqrt(k))
  expect_lt(abs(stats::sd(g$rt) - 0.051), 5 * 0.051 / sqrt(2 * k))
  expect_lt(abs(mean(g$response) - 0.9), 5 * sqrt(0.9 * 0.1 / k))

  # a named mix of four reaches it too
  withr::local_seed(15)
  sim <- R(3, 100,
    process = "mixed", rate = 0.5,
    mix = c(fast_guess = 1, delay = 0, leading_edge = 0, informationless = 0),
    guess_mean = 0.262, guess_sd = 0.051
  )
  expect_true(all(sim$process[sim$contaminant] == "fast_guess"))
})

test_that("a cell that cannot draw fast guesses is named", {
  err <- tryCatch(
    R(2, 5, process = "fast_guess"),
    error = function(e) conditionMessage(e)
  )
  expect_match(err, "participant p1", fixed = TRUE)
  expect_match(err, "'guess_mean' and 'guess_sd' must be given", fixed = TRUE)
  err <- tryCatch(
    R(2, 5,
      process = "fast_guess", guess_mean = 0.26, guess_sd = 0.05,
      conditions = list(a = list(), b = list()), guess_accuracy = 2
    ),
    error = function(e) conditionMessage(e)
  )
  expect_match(err, "participant p1 in condition a", fixed = TRUE)
  expect_match(err, "'guess_accuracy' must be a single number", fixed = TRUE)
})

test_that("the study generator's messages list the arguments it passes on", {
  passed <- paste0(
    "process, st0, anticipation_anchor, anticipation_depth, delay_min, ",
    "delay_max, lapse_prop, mix, dt, guess_mean, guess_sd, guess_accuracy, ",
    "sv, szr"
  )
  expect_error(
    R(3, 5, foo = 1),
    paste0("Arguments passed on to r_contaminated() are ", passed, "."),
    fixed = TRUE
  )
  expect_error(
    R(3, 5, NULL, 0.05, list(), "ddm", "delay"),
    paste0("only ", passed, " are passed on to r_contaminated()."),
    fixed = TRUE
  )
  expect_error(
    R(2, 5, process = "x"),
    paste0(
      "participant p1: 'process' must be one of \"leading_edge\", ",
      "\"delay\", \"informationless\", \"fast_guess\", \"mixed\"."
    ),
    fixed = TRUE
  )
})

test_that("a condition shift moves the data the stated way", {
  withr::local_seed(10)
  sim <- R(10, 100,
    rate = 0, par = list(drift = 1),
    conditions = list(low = list(), high = list(drift = 1))
  )
  acc <- tapply(sim$response, sim$condition, mean)
  # over 100 seeded studies the difference had mean 0.146 and SD 0.0148
  # (minimum 0.115); 0.05 is more than six SD below the mean, and a shift
  # that is subtracted gives a negative difference
  expect_gt(acc[["high"]] - acc[["low"]], 0.05)
})

test_that("arguments for r_contaminated() reach it", {
  withr::local_seed(11)
  sim <- R(3, 50, rate = 0.5, process = "delay")
  expect_setequal(unique(sim$process), c("clean", "delay"))
  expect_true(all(table(sim$process) > 0))
})

test_that("the smallest study is one trial of one participant", {
  withr::local_seed(12)
  sim <- R(1, 1, rate = 0)
  expect_identical(nrow(sim), 1L)
  expect_identical(sim$id, "p1")
  expect_identical(sim$trial, 1L)
})

test_that("integer inputs are accepted and the truth stays double", {
  withr::local_seed(13)
  sim <- R(2L, 3L, rate = 0, par = list(drift = 2L))
  expect_type(sim$true_drift, "double")
  expect_identical(nrow(sim), 6L)
})

test_that("a generated study goes through a screen by id and condition", {
  withr::local_seed(14)
  sim <- R(6, 60, conditions = two_conditions, rate = 0.1, process = "delay")
  scr <- rt_screen(
    sim$rt, rule_oracle(sim$contaminant),
    .by = sim[c("id", "condition")]
  )
  expect_identical(scr$.keep, !sim$contaminant)
})

test_that("the same seed gives the same study", {
  set.seed(15)
  a <- R(3, 10, rate = c(0.1, 0.2, 0.3), process = "delay")
  set.seed(15)
  b <- R(3, 10, rate = c(0.1, 0.2, 0.3), process = "delay")
  expect_identical(a, b)
})

test_that("a call that cannot be generated stops before anything is drawn", {
  withr::local_seed(16)
  before <- .Random.seed
  expect_error(
    R(3, 5, par = list(ndt = c(0.3, 0.1, 0.3)), st0 = 0.4),
    "p2"
  )
  expect_identical(.Random.seed, before)
  expect_error(R(3, 5, rate = c(0.1, 1.2, 0.1)), "p2")
  expect_identical(.Random.seed, before)
  expect_error(
    R(3, 5, rate = function(n) c(0.1, 0.1, 2)),
    "rate.*p3"
  )
  expect_identical(.Random.seed, before)
})

test_that("a value out of range names the argument and the participant", {
  expect_errors_table(c(
    "R(3, 5, rate = c(.1, 1.2, .1))" = "rate.*p2",
    "R(3, 5, rate = c(.1, -.1, .1))" = "rate.*p2",
    "R(3, 5, conditions = list(a = list(), b = list(ndt = -.4)))" = "p1.*ndt",
    "R(3, 5, par = list(bound = c(1, 0, 1)))" = "bound",
    "R(3, 5, par = list(zr = c(.5, .5, 1)))" = "zr",
    "R(3, 5, generator = 'rdm', conditions = list(a = list(drift = -9:-8)))" =
      "drift",
    "R(3, 5, par = list(ndt = c(.3, .1, .3)), st0 = .4)" = "st0.*p2|p2.*st0"
  ))
  err <- tryCatch(
    R(4, 5, conditions = list(a = list(), b = list(ndt = -0.4))),
    error = function(e) conditionMessage(e)
  )
  expect_match(err, "condition b")
  expect_match(err, "participant p1")
  expect_match(err, "4 of 8 cells")
})

test_that("a value of the wrong length or with missing parts is refused", {
  expect_errors_table(c(
    "R(3, 5, rate = c(.1, .2))" = "rate.*3.*2",
    "R(3, 5, rate = function(n) rep(.1, n - 1))" = "function.*rate.*3",
    "R(3, 5, rate = c(.1, NA, .1))" = "rate.*p2",
    "R(3, 5, rate = c(.1, NaN, .1))" = "rate.*p2",
    "R(3, 5, par = list(drift = c(1, Inf, 1)))" = "drift.*p2",
    "R(3, 5, par = list(drift = function(n) c(1, NA, 1)))" =
      "function.*drift.*p2",
    "R(3, 5, generator = 'rdm', par = list(drift = c(3, 1.5, 2)))" =
      "drift.*pair",
    "R(3, 5, generator = 'rdm', par = list(drift = matrix(1, 2, 2)))" =
      "drift.*pair"
  ))
})

test_that("the counts must each be one whole number of at least one", {
  expect_errors_table(c(
    "R(0, 5)" = "n_participants",
    "R(3, 0)" = "n_trials",
    "R(2.5, 5)" = "n_participants",
    "R(c(2, 3), 5)" = "n_participants",
    "R(3, NA)" = "n_trials"
  ))
})

test_that("only named arguments of r_contaminated() are passed on", {
  expect_errors_table(c(
    "R(n_participants = 3, n_trials = 5, n = 4)" = "n_trials",
    "R(3, 5, foo = 1)" = "foo",
    "R(3, 5, NULL, 0.05, list(), 'ddm', 'delay')" = "named",
    "R(3, 5, st0 = c(0, 0, 0))" = "st0",
    "R(3, 5, generator = 'lba')" = "generator"
  ))
})

test_that("parameter names and shapes are checked", {
  expect_errors_table(c(
    "R(3, 5, par = list(driift = 1))" = "driift",
    "R(3, 5, par = list(zr = .5), generator = 'rdm')" = "zr",
    "R(3, 5, par = 1.5)" = "par",
    "R(3, 5, par = list(1.5))" = "par",
    "R(3, 5, par = list(drift = 'a'))" = "par\\$drift",
    "R(3, 5, rate = 'a')" = "rate"
  ))
})

test_that("the shape of conditions is checked", {
  expect_errors_table(c(
    "R(3, 5, conditions = list())" = "conditions",
    "R(3, 5, conditions = list(list()))" = "conditions",
    "R(3, 5, conditions = list(a = list(), a = list()))" =
      "conditions.*unique",
    "R(3, 5, conditions = list(a = c(drift = .4)))" = "conditions\\$a",
    "R(3, 5, conditions = list(a = NULL))" = "conditions\\$a",
    "R(3, 5, conditions = list(a = list(drif = .4)))" = "drif",
    "R(3, 5, conditions = list(a = list(drift = .4, drift = .2)))" = "drift",
    "R(3, 5, conditions = list(a = list(rate = .1)))" = "rate",
    "R(3, 5, conditions = list(a = list(drift = 'x')))" =
      "conditions\\$a\\$drift",
    "R(3, 5, conditions = c('a', 'b'))" = "conditions",
    "R(3, 5, conditions = list(a = list(), b = list(), list()))" = "conditions"
  ))
})

test_that("an error from a cell names participant, condition and n_trials", {
  withr::local_seed(17)
  err <- tryCatch(
    R(2, 2, rate = c(0, 0.999999), process = "leading_edge"),
    error = function(e) conditionMessage(e)
  )
  expect_match(err, "Every trial")
  expect_match(err, "p2")
  expect_match(err, "n_trials")
  expect_no_match(err, "'n'")

  err <- tryCatch(
    R(2, 2,
      rate = c(0, 0.999999), process = "leading_edge",
      conditions = list(a = list(), b = list(drift = 1))
    ),
    error = function(e) conditionMessage(e)
  )
  expect_match(err, "participant p2 in condition a")
})

test_that("each cell anchors its anticipations on its own clean trials", {
  withr::local_seed(19)
  sim <- R(4, 60,
    rate = 0.2, process = "leading_edge",
    conditions = list(fast = list(), slow = list(ndt = 0.6))
  )
  cells <- split(sim, list(sim$id, sim$condition))
  inside <- vapply(cells, function(cell) {
    anchor <- min(cell$rt[!cell$contaminant])
    rt_contam <- cell$rt[cell$contaminant]
    all(rt_contam >= 0.7 * anchor & rt_contam <= 1.3 * anchor)
  }, logical(1))
  # the band is uniform on anchor * (1 +/- 0.3) around the cell's own minimum
  # clean response time; an anchor taken over a participant's conditions would
  # put the slow cell's anticipations outside it
  expect_true(all(inside))
  expect_gt(sum(sim$contaminant), 20)
})

test_that("a participant's own parameters reach the generated trials", {
  withr::local_seed(20)
  sim <- R(2, 400, rate = 0, par = list(drift = c(0.2, 3)))
  acc <- tapply(sim$response, sim$id, mean)
  # drift 0.2 is near chance and drift 3 near ceiling; over 40 seeds the gap
  # was 0.355 to 0.473, and one participant's parameters for both close it
  expect_gt(acc[["p2"]] - acc[["p1"]], 0.2)

  sim <- R(2, 400,
    rate = 0, generator = "rdm",
    par = list(drift = rbind(c(3, 0.5), c(0.5, 3)))
  )
  acc <- tapply(sim$response, sim$id, mean)
  # the race is won by the correct accumulator for the first participant and
  # by the error accumulator for the second; a reversed pair swaps them. Over
  # 40 seeds the first accuracy was .882 to .948 and the second .055 to .110
  expect_gt(acc[["p1"]], 0.8)
  expect_lt(acc[["p2"]], 0.2)
})

test_that("a bound or non-decision-time shift reaches the generated trials", {
  withr::local_seed(21)
  sim <- R(4, 300,
    rate = 0, par = list(drift = 0.8),
    conditions = list(a = list(), b = list(bound = 1.5))
  )
  acc <- tapply(sim$response, sim$condition, mean)
  # a larger bound makes the response more accurate; over 40 seeds the gap
  # was 0.133 to 0.225
  expect_gt(acc[["b"]] - acc[["a"]], 0.08)

  sim <- R(4, 100,
    rate = 0,
    conditions = list(a = list(), b = list(ndt = 0.5))
  )
  # over 40 seeds the median moved by 0.462 to 0.537
  med <- tapply(sim$rt, sim$condition, median)
  expect_equal(med[["b"]] - med[["a"]], 0.5, tolerance = 0.1)
})

# ---- across-trial variability in drift and start point ----------------------

test_that("the study generator hands sv and szr on, the same for every cell", {
  withr::local_seed(22)
  plain <- R(4, 2500, rate = 0, par = list(drift = 1, bound = 1.5), dt = 5e-4)
  varied <- R(4, 2500,
    rate = 0, par = list(drift = 1, bound = 1.5), sv = 1.5, dt = 5e-4
  )
  # the accuracy of a drift of 1 with a standard deviation of 1.5 at a bound
  # of 1.5, averaged over the normal drift: .7013, against .8176 without the
  # spread. Over 20 seeded studies of this size the accuracy was above the
  # expected one by 0.0021 on average (the sampler's step bias), SD 0.0043, so
  # the bound is 5 SD above that mean; a study without the spread was never
  # less than 0.11 more accurate.
  expected <- stats::integrate(
    function(x) stats::plogis(1.5 * x) * stats::dnorm(x, 1, 1.5), -Inf, Inf
  )$value
  expect_lt(abs(mean(varied$response) - expected), 0.025)
  expect_gt(mean(plain$response) - mean(varied$response), 0.08)
  # no column records them
  expect_identical(names(varied), names(plain))

  # A varying start point makes errors faster than correct responses. Over
  # 42 seeded cells of 8000 trials the mean error time minus the mean correct
  # time was -0.044 s (SD 0.0075) with szr = 0.6 and +0.001 s (SD 0.0087)
  # without; over the three cells pooled here the SD is about 0.0045, so the
  # threshold is more than 4 SD from both.
  ranged <- R(3, 8000, rate = 0, szr = 0.6)
  gap <- mean(ranged$rt[ranged$response == 0L]) -
    mean(ranged$rt[ranged$response == 1L])
  expect_lt(gap, -0.02)
})

test_that("sv and szr at 0 leave a study as it is, for both generators", {
  for (generator in c("ddm", "rdm")) {
    withr::local_seed(23)
    without <- R(3, 40,
      conditions = list(short = list(), long = list(ndt = 0.1)),
      generator = generator, rate = 0.2, process = "mixed", st0 = 0.1
    )
    withr::local_seed(23)
    at_zero <- R(3, 40,
      conditions = list(short = list(), long = list(ndt = 0.1)),
      generator = generator, rate = 0.2, process = "mixed", st0 = 0.1,
      sv = 0, szr = 0
    )
    expect_identical(at_zero, without)
  }
})

test_that("a start-point range reaching a bound in a cell stops the study", {
  withr::local_seed(24)
  before <- .Random.seed
  expect_error(
    R(3, 5, par = list(zr = c(0.5, 0.3, 0.5)), szr = 0.7),
    paste0(
      "Parameters outside what the ddm generator accepts for 1 of 3 cells; ",
      "the first is participant p2. 'szr' (0.7) must leave the start point ",
      "between the bounds: with 'par$zr' (0.3) the range must be below 0.6, ",
      "twice the distance from 'par$zr' to the nearer bound, because the ",
      "per-trial start point is uniform on zr +/- szr / 2 of the bound and ",
      "would reach a bound on some trials. The values of that cell: ",
      "drift = 1.5, bound = 1.2, ndt = 0.3, zr = 0.3."
    ),
    fixed = TRUE
  )
  # a condition's shift of zr counts: the range fits the baseline of 0.5 and
  # not the shifted 0.8
  expect_error(
    R(2, 5, conditions = list(a = list(), b = list(zr = 0.3)), szr = 0.9),
    "2 of 4 cells; the first is participant p1 in condition b. 'szr' (0.9)",
    fixed = TRUE
  )
  expect_identical(.Random.seed, before)
  expect_no_error(
    R(3, 5, rate = 0, par = list(zr = c(0.5, 0.3, 0.5)), szr = 0.6 - 1e-9)
  )
})

test_that("sv and szr are checked once for the study, not cell by cell", {
  refusal <- paste0(
    "Across-trial variability in drift and start point is available for the ",
    "ddm generator only; for the rdm generator 'sv' and 'szr' must be 0."
  )
  message_of <- function(expr) {
    tryCatch(expr, error = function(e) conditionMessage(e))
  }
  withr::local_seed(25)
  before <- .Random.seed
  expect_identical(message_of(R(2, 5, generator = "rdm", sv = 1)), refusal)
  expect_identical(message_of(R(2, 5, generator = "rdm", szr = 0.2)), refusal)
  expect_identical(
    message_of(R(2, 5, sv = -1)),
    "'sv' must be a single number in [0, Inf)."
  )
  expect_identical(
    message_of(R(2, 5, szr = c(0.1, 0.2))),
    "'szr' must be a single number in [0, 1)."
  )
  expect_identical(.Random.seed, before)
})
