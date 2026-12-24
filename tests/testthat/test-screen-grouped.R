# The hierarchical screen and the cross-group engine path it uses.
#
# The two limit tests are the rule's characterising properties.

grouped_data <- function(seed = 21) {
  withr::local_seed(seed, .local_envir = parent.frame())
  do.call(rbind, lapply(1:12, function(i) {
    x <- r_contaminated(
      sample(c(30, 80, 200), 1),
      process = "mixed", rate = 0.08
    )
    x$id <- paste0("s", i)
    x
  }))
}

test_that("n0 = 0 reproduces the same criterion estimated within each group", {
  d <- grouped_data()
  expect_identical(
    rt_screen(d$rt, rule_hierarchical(2.5, n0 = 0), .by = d$id)$.keep,
    rt_screen(d$rt, rule_sd(2.5), .by = d$id)$.keep
  )
  expect_identical(
    rt_screen(
      d$rt, rule_hierarchical(2.5, n0 = 0, center = "median", scale = "mad"),
      .by = d$id
    )$.keep,
    rt_screen(d$rt, rule_mad(2.5), .by = d$id)$.keep
  )
})

test_that("n0 = Inf gives every group one common criterion", {
  d <- grouped_data()
  fits <- screen_fits(d$rt, rule_hierarchical(2.5, n0 = Inf), .by = d$id)
  expect_equal(length(unique(round(fits$lower, 10))), 1L)
  expect_equal(length(unique(round(fits$upper, 10))), 1L)
  expect_true(all(fits$weight == 0))
})

test_that("shrinkage moves each group between its own value and the pooled one", {
  d <- grouped_data()
  fits <- screen_fits(d$rt, rule_hierarchical(2.5, n0 = 20), .by = d$id)

  pooled <- mean(fits$center_group)
  between <- (fits$center - pmin(fits$center_group, pooled)) >= -1e-9 &
    (pmax(fits$center_group, pooled) - fits$center) >= -1e-9
  expect_true(all(between))

  # a group with more trials is shrunk less
  expect_true(all(diff(fits$weight[order(
    vapply(split(d$rt, d$id), length, integer(1))[fits$.group]
  )]) >= -1e-9))
})

test_that("only a cross-group rule lets one group move another's bounds", {
  withr::local_seed(60)
  a <- rnorm(60, 0.55, 0.08)
  b <- rnorm(60, 0.60, 0.09)
  id <- rep(c("a", "b"), each = 60)
  fits_of_a <- function(rule, b_rt) {
    screen_fits(c(a, b_rt), rule, .by = id)[1, ]
  }
  # group b's spread tripled: only a rule that sees every group at once can
  # let that reach the bounds of group a
  wide_b <- 3 * (b - mean(b)) + mean(b)
  independent <- list(
    rule_sd(2.5), rule_mixture(), rule_all(rule_sd(2.5), rule_mad(2.5))
  )
  for (rule in independent) {
    expect_equal(fits_of_a(rule, b), fits_of_a(rule, wide_b),
      info = rule$label
    )
  }
  expect_false(isTRUE(all.equal(
    fits_of_a(rule_hierarchical(), b),
    fits_of_a(rule_hierarchical(), wide_b)
  )))
})

test_that("a combination refuses a rule that has to see every group at once", {
  hier <- rule_hierarchical()
  expect_error(
    rule_all(hier, rule_mad()),
    "rule_all\\(\\).*hierarchical.*every group"
  )
  expect_error(rule_any(rule_mad(), hier), "rule_any\\(\\).*hierarchical")
  expect_error(
    rule_then(rule_cutoff(0.2), hier),
    "rule_then\\(\\).*hierarchical"
  )
  # it says what to do instead
  expect_error(rule_all(hier, rule_mad()), "rt_screen\\(\\)")

  pooled <- rule_custom("pooled", function(rt, idx_by_group) {
    rep(TRUE, length(rt))
  }, grouped = TRUE)
  expect_error(rule_all(rule_sd(2.5), pooled), "'pooled'")
  # a combination is built from per-group rules only, at any depth
  expect_error(
    rule_all(rule_all(rule_sd(2.5), rule_mad()), hier), "hierarchical"
  )

  d <- grouped_data()
  both <- rule_all(rule_sd(2.5), rule_mad(2.5))
  expect_identical(
    rt_screen(d$rt, both, .by = d$id)$.keep,
    rt_screen(d$rt, rule_sd(2.5), .by = d$id)$.keep &
      rt_screen(d$rt, rule_mad(2.5), .by = d$id)$.keep
  )
})

test_that("a group whose own spread is unusable pools completely", {
  withr::local_seed(95)
  rt <- c(rep(0.5, 3), rnorm(60, 0.55, 0.08), rnorm(60, 0.6, 0.09))
  id <- c(rep("tied", 3), rep("a", 60), rep("b", 60))
  fits <- screen_fits(rt, rule_hierarchical(2.5, n0 = 20), .by = id)

  tied <- fits[fits$.group == "tied", ]
  expect_equal(tied$weight, 0)
  expect_false(is.na(tied$upper))
})

test_that("with nothing usable anywhere, nothing is removed", {
  rt <- rep(0.5, 12)
  id <- rep(c("a", "b"), each = 6)
  scr <- rt_screen(rt, rule_hierarchical(2.5), .by = id)
  expect_true(all(scr$.keep))
  expect_true(all(scr$.prob == 1))
})

test_that("missing response times do not shift the groups a cross-group rule sees", {
  d <- grouped_data()
  d$rt[c(5, 50, 300)] <- NA
  scr <- rt_screen(d$rt, rule_hierarchical(2.5), .by = d$id)

  expect_identical(scr$.reason[c(5, 50, 300)], rep("missing", 3))
  expect_false(any(scr$.keep[c(5, 50, 300)]))
  # the surviving trials get the same answer as if the NAs had never been there
  complete <- !is.na(d$rt)
  bare <- rt_screen(d$rt[complete], rule_hierarchical(2.5), .by = d$id[complete])
  expect_equal(scr$.prob[complete], bare$.prob)
})

test_that("rule_hierarchical() checks its arguments", {
  expect_error(rule_hierarchical(n_sd = 0), "'n_sd' must be a single number")
  expect_error(rule_hierarchical(n_sd = "2.5"), "'n_sd'")
  expect_error(rule_hierarchical(n0 = -1), "'n0' must be a single number")
  expect_error(rule_hierarchical(n0 = NA_real_), "'n0'")
  expect_error(rule_hierarchical(center = "mode"), "should be one of")
  expect_error(rule_hierarchical(scale = "iqr"), "should be one of")
  expect_no_error(rule_hierarchical(n0 = Inf))
})

collision_by <- function() {
  list(c("a.b", "a", "a.b", "a"), c("c", "b.c", "c", "b.c"))
}

test_that("two groups whose values join into one label get distinct labels", {
  x <- rt_screen(c(0.4, 0.5, 0.45, 0.55), rule_none(), .by = collision_by())
  fits <- attr(x, "fits")
  expect_equal(fits$.group, c("a.b.c", "a.b.c #1"))
  expect_equal(fits$n_trials, c(2L, 2L))

  cmp <- screen_compare(
    c(0.4, 0.5, 0.45, 0.55), list(none = rule_none()), .by = collision_by()
  )
  expect_equal(cmp$fits$.group, c("a.b.c", "a.b.c #1"))
})

test_that("labels of a call without a collision are the ones 0.2.0 gives", {
  dots <- rt_screen(
    c(0.4, 0.5, 0.45, 0.55), rule_none(), .by = c("a.b", "a", "a.b", "a")
  )
  expect_equal(attr(dots, "fits")$.group, c("a", "a.b"))
  two <- rt_screen(
    c(0.4, 0.5, 0.45, 0.55), rule_none(),
    .by = list(c("a", "a", "b", "b"), c("x", "y", "x", "y"))
  )
  expect_equal(attr(two, "fits")$.group, c("a.x", "a.y", "b.x", "b.y"))
})

test_that("a value that already reads like a suffix is not reused", {
  taken <- rt_screen(
    c(0.4, 0.5, 0.45), rule_none(),
    .by = list(c("a.b", "a", "a"), c("c", "b.c", "b.c #1"))
  )
  expect_equal(anyDuplicated(attr(taken, "fits")$.group), 0L)
  expect_length(attr(taken, "fits")$.group, 3L)
})

test_that("the report lists both groups whose labels would have collided", {
  x <- rt_screen(c(0.4, 0.5, 0.45, 0.55), rule_none(), .by = collision_by())
  rep <- report_screening(x, groups = c("first", "second"))
  expect_equal(rep$fits$.group, c("a.b.c", "a.b.c #1"))
})
