# Engine regression net: what rt_screen() and screen_compare() return for the
# whole rule roster on one seed-fixed data set, frozen in
# fixtures/screen-engine-reference.rds. It guards the group bookkeeping every
# rule shares, not any rule's correctness, and the fixture changes only
# together with a documented change of a rule's answer.

reference <- readRDS(test_path("fixtures", "screen-engine-reference.rds"))

# The ex-Gaussian mixture is the one rule in the roster fitted by a numerical
# optimiser, and where its fit ends for a group can turn on a single rounding
# step: at the fixture's parameters, at another point with a higher
# likelihood, or without convergence, in which case the rule keeps the group's
# trials. Its fitted parameters and probabilities therefore differ between
# platforms, as can whether a group converges, and a group whose fit ends
# elsewhere can keep other trials, 12 of its 60 in the widest case seen. So
# differing groups are counted, not differing trials. With the starting values
# perturbed by one ulp to 1e-8, 600 fits of this data set differed from the
# fixture in at most 2 groups, and in all but one fit in at most 1, counting a
# group that differs in convergence status or in any keep decision. On every
# platform this rule is therefore compared on the bookkeeping and the bounds
# exactly, which is where a trial in the wrong group shows first, and on the
# keep decisions outside at most that many groups, and on its fitted
# parameters and probabilities only off CRAN.
optim_rules <- "mix_exgaussian"
max_divergent_groups <- 2L

# The screen of an optimiser-fitted rule next to the fixture's, with the
# groups whose convergence status agrees and the groups that differ from the
# fixture in that status or in a keep decision.
optim_case <- function(nm) {
  d <- reference$data
  got <- .engine_screen(d, .engine_roster()[[nm]])
  want <- reference$screens[[nm]]
  fits <- attr(got, "fits")
  conv_got <- fits$converged %in% TRUE
  conv_want <- want$fits$converged %in% TRUE
  same <- conv_got == conv_want
  flipped <- got$.keep != want$.keep
  list(
    got = got, want = want, fits = fits,
    same = same, both = conv_got & conv_want,
    in_same = d$id %in% fits$.group[same],
    differs = !same | fits$.group %in% d$id[flipped]
  )
}

test_that("rules without an optimiser return the frozen columns and fits", {
  d <- reference$data
  for (nm in setdiff(names(reference$screens), optim_rules)) {
    got <- .engine_screen(d, .engine_roster()[[nm]])
    want <- reference$screens[[nm]]

    expect_equal(got$.rule, want$.rule, info = nm)
    expect_equal(got$.prob, want$.prob, info = nm)
    expect_equal(attr(got, "fits"), want$fits, info = nm)
  }
})

test_that("the optimiser-fitted rule keeps the frozen trials", {
  for (nm in optim_rules) {
    case <- optim_case(nm)
    got <- case$got
    want <- case$want

    expect_equal(got$.rule, want$.rule, info = nm)
    # the frozen columns come first and in order; columns added since are
    # asserted where they are specified
    frozen <- names(want$fits)
    expect_equal(names(case$fits)[seq_along(frozen)], frozen, info = nm)
    expect_equal(
      setdiff(names(case$fits), frozen), "sigma_collapsed",
      info = nm
    )
    # computed from the group's trials before the fit, so exact wherever the
    # right trials reach the right group
    exact <- c(
      ".group", "n_trials", "n_fitted", "distribution", "bound_lower",
      "bound_upper", "bound_inverted", "bound_excludes_fast",
      "bound_excludes_slow"
    )
    expect_equal(case$fits[exact], want$fits[exact], info = nm)

    expect_lte(sum(case$differs), max_divergent_groups)
    d <- reference$data
    ungrouped <- !(d$id %in% case$fits$.group)
    expect_equal(got$.keep[ungrouped], want$.keep[ungrouped], info = nm)
    agree <- !(d$id %in% case$fits$.group[case$differs])
    expect_equal(got$.reason[agree], want$.reason[agree], info = nm)
  }
})

test_that("the optimiser-fitted rule reproduces the frozen fits", {
  skip_on_cran()
  for (nm in optim_rules) {
    case <- optim_case(nm)
    got <- case$got
    want <- case$want

    # the iteration count moves with the optimiser's path while the parameters
    # it ends on stay within tolerance, so it is not compared
    num_cols <- setdiff(names(want$fits), "iterations")
    expect_equal(
      case$fits[case$both, num_cols], want$fits[case$both, num_cols],
      tolerance = 1e-2, info = nm
    )
    # the flag is a function of the fitted sigma and of convergence, whichever
    # way the optimiser ended; away from the threshold it is the same on every
    # platform
    flag <- case$fits$sigma_collapsed
    expect_equal(
      flag[case$both],
      (case$fits$par_sigma <= 0.01 * (1 + 1e-6))[case$both], info = nm
    )
    expect_true(all(is.na(flag[!(case$fits$converged %in% TRUE)])), info = nm)

    flipped <- which(case$in_same & got$.keep != want$.keep)
    # a decision may differ only for a trial whose posterior sits at the
    # threshold
    expect_true(all(abs(want$.prob[flipped] - 0.5) < 0.05), info = nm)
    expect_equal(
      got$.prob[case$in_same], want$.prob[case$in_same],
      tolerance = 1e-3, info = nm
    )
  }
})

test_that("screen_compare() returns the frozen tables", {
  d <- reference$data
  cmp <- .engine_comparison(d)
  expect_equal(cmp$keep, reference$comparison$keep)
  expect_equal(cmp$prob, reference$comparison$prob)
  expect_equal(cmp$reason, reference$comparison$reason)
  expect_equal(cmp$drops, reference$comparison$drops)
  expect_equal(cmp$agreement, reference$comparison$agreement)
  expect_equal(cmp$fits, reference$comparison$fits)
})

# No rule in the package reports different columns for different groups, so
# the roster above does not exercise the fits table's padding. It is still a
# contract -- a rule whose fit depends on which branch it took would hit it --
# so it is tested through a custom rule that reports a different fit in each
# group (told apart by the group's size).
test_that("the fits table pads groups and columns the rule did not report", {
  branching <- rule_custom("branching", function(rt) {
    fit <- switch(as.character(length(rt)),
      "2" = data.frame(lower = 0.2, upper = 2.5),
      "3" = NULL,
      "4" = data.frame(lower = 0.3, upper = 2.1, converged = TRUE)
    )
    list(
      prob = rep(1, length(rt)), reason = rep(NA_character_, length(rt)),
      fit = fit
    )
  })
  scr <- rt_screen(seq(0.3, 0.9, length.out = 9), branching,
    .by = rep(c("a", "b", "c"), c(2, 3, 4))
  )
  out <- attr(scr, "fits")

  expect_equal(out$.group, c("a", "b", "c"))
  expect_equal(
    names(out),
    c(".group", "n_trials", "n_dropped", "prop_dropped",
      "lower", "upper", "converged")
  )
  expect_equal(out$lower, c(0.2, NA, 0.3))
  expect_equal(out$upper, c(2.5, NA, 2.1))
  expect_equal(out$converged, c(NA, NA, TRUE))
  expect_equal(nrow(out), 3L)
})

test_that("a rule reporting nothing leaves only the bookkeeping columns", {
  scr <- rt_screen(c(0.3, 0.5, 0.9), rule = rule_none(), .by = c(1, 1, 2))
  expect_named(
    attr(scr, "fits"),
    c(".group", "n_trials", "n_dropped", "prop_dropped")
  )
})

test_that("the comparison tables are empty when every group key is missing", {
  cmp <- screen_compare(
    c(0.3, 0.4),
    rules = list(sd = rule_sd(2), none = rule_none()),
    .by = c(NA, NA)
  )

  for (tbl in list(cmp$drops, cmp$fits)) {
    expect_s3_class(tbl, "data.frame")
    expect_equal(nrow(tbl), 0L)
  }
  expect_type(cmp$fits$n_trials, "integer")
  expect_type(cmp$fits$prop_dropped, "double")
  expect_false(any(cmp$keep))
})

# Rescanning the full trial vector once per group is O(n x groups) and takes
# minutes for a few thousand participants. The budget is loose enough to
# survive a slow machine and tight enough that the quadratic version (188 s at
# 10,000 groups, 8.8 s at 2,000) cannot pass; it is not a benchmark.
test_that("screening stays linear in the number of groups", {
  skip_on_cran()
  skip_on_ci()

  n_groups <- 5000L
  n_trials <- 100L
  rt <- rep(seq(0.2, 1.4, length.out = n_trials), times = n_groups)
  id <- rep(seq_len(n_groups), each = n_trials)

  elapsed <- system.time(
    scr <- rt_screen(rt, rule = rule_sd(2.5), .by = id)
  )[["elapsed"]]

  expect_equal(nrow(scr), n_groups * n_trials)
  expect_equal(nrow(attr(scr, "fits")), n_groups)
  expect_lt(elapsed, 5)
})
