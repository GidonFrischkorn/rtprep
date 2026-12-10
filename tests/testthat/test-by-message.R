# The message for a `.by` that c() or cbind() built from several columns.

id <- rep(1:4, each = 3)
cond <- rep(c("a", "b", "a"), 4)
rt <- seq(0.30, by = 0.05, length.out = 12)

test_that("a .by that is a multiple of rt says c() joined the columns", {
  expect_error(
    rt_screen(rt, rule_none(), .by = c(id, cond)),
    "same length as 'rt', but has 24 values for 12 response times"
  )
  err <- tryCatch(
    rt_screen(rt, rule_none(), .by = c(id, cond)),
    error = conditionMessage
  )
  expect_match(err, "2 times as many", fixed = TRUE)
  expect_match(err, "c() or cbind()", fixed = TRUE)
  expect_match(err, ".by = list(a, b)", fixed = TRUE)
  expect_match(err, "dplyr::pick(a, b)", fixed = TRUE)
  expect_match(err, "dplyr::mutate(rt_screen(rt, rule), .by = c(a, b))",
    fixed = TRUE
  )
})

test_that("every function that takes .by gives the same hint", {
  by <- c(id, id)
  expect_error(rt_keep(rt, rule_none(), .by = by), "2 times as many")
  expect_error(screen_fits(rt, rule_none(), .by = by), "2 times as many")
  expect_error(
    screen_compare(rt, list(rule_none(), rule_cutoff(0.1, 1)), .by = by),
    "2 times as many"
  )
})

test_that("the multiple is computed, not assumed to be 2", {
  expect_error(
    rt_screen(rt, rule_none(), .by = factor(c(id, id, id))),
    "3 times as many"
  )
  expect_error(
    rt_screen(1, rule_none(), .by = 1:3),
    "3 times as many"
  )
})

test_that("a matrix of grouping columns gets the hint and is not accepted", {
  expect_error(
    rt_screen(rt, rule_none(), .by = cbind(id, id)),
    "2 times as many"
  )
})

test_that("a length that is not a multiple keeps the plain message", {
  err <- tryCatch(
    rt_screen(rt, rule_none(), .by = id[-1]),
    error = conditionMessage
  )
  expect_identical(err, "'.by' must have the same length as 'rt'.")
  err <- tryCatch(
    rt_screen(rt, rule_none(), .by = list(id, cond[-1])),
    error = conditionMessage
  )
  expect_identical(err, "'.by' must have the same length as 'rt'.")
})

test_that("dplyr::pick() is accepted and equals a list of the columns", {
  skip_if_not_installed("dplyr")
  dat <- data.frame(id = id, cond = cond, rt = rt)
  by_pick <- dplyr::mutate(
    dat,
    keep = rt_keep(rt, rule_cutoff(0.4, 0.6), .by = dplyr::pick(id, cond))
  )
  by_list <- dplyr::mutate(
    dat,
    keep = rt_keep(rt, rule_cutoff(0.4, 0.6), .by = list(id, cond))
  )
  expect_identical(by_pick$keep, by_list$keep)
  expect_true(any(!by_pick$keep))
})

# --- missing group keys ------------------------------------------------------

key_id <- c(1, 1, NA, 1, 2, 2, NA, 2)
key_cond <- rep(c("a", "b"), 4)
key_rt <- c(0.40, 0.45, 0.50, 0.42, 0.48, 0.46, 0.44, 5)

test_that("an addNA() key makes the missing level a cell that is screened", {
  plain <- rt_screen(key_rt, rule_cutoff(0.2, 1), .by = list(key_id, key_cond))
  kept <- rt_screen(
    key_rt, rule_cutoff(0.2, 1),
    .by = list(addNA(factor(key_id)), key_cond)
  )
  expect_identical(plain$.reason[c(3, 7)], c("missing", "missing"))
  expect_true(all(is.na(kept$.reason[c(3, 7)])))
  expect_true(all(kept$.keep[c(3, 7)]))
  expect_gt(nrow(attr(kept, "fits")), nrow(attr(plain, "fits")))
})

test_that("a grouped dplyr verb forms the missing-key group, as addNA() does", {
  skip_if_not_installed("dplyr")
  dat <- data.frame(id = key_id, cond = key_cond, rt = key_rt)
  piped <- dplyr::mutate(
    dat, rt_screen(rt, rule_cutoff(0.2, 1)), .by = c(id, cond)
  )
  vector_call <- rt_screen(
    key_rt, rule_cutoff(0.2, 1),
    .by = list(addNA(factor(key_id)), key_cond)
  )
  expect_identical(piped$.keep, vector_call$.keep)
})

test_that("filter() with rt_keep(.by = pick()) keeps the kept rows", {
  skip_if_not_installed("dplyr")
  dat <- data.frame(id = id, cond = cond, rt = rt)
  out <- dplyr::filter(
    dat, rt_keep(rt, rule_cutoff(0.4, 0.6), .by = dplyr::pick(id, cond))
  )
  expect_identical(
    nrow(out),
    sum(rt_keep(rt, rule_cutoff(0.4, 0.6), .by = list(id, cond)))
  )
})

test_that("the hint is singular for one trial", {
  expect_error(rt_screen(1, rule_none(), .by = 1:3), "for 1 response time:")
})
