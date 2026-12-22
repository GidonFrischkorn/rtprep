# Composition. The claim tests here are the algebra (idempotence, identity) and
# the equivalence with trimr's published two-stage idiom.

roster <- function() {
  list(
    cutoff = rule_cutoff(0.2, 2),
    sd = rule_sd(2.5),
    mad = rule_mad(2.5),
    iqr = rule_iqr(1.5),
    recursive = rule_recursive("modified"),
    mixture = rule_mixture("lognormal")
  )
}

test_that("a combination needs at least two rules, and they must be rules", {
  expect_error(rule_all(rule_sd(2.5)), "at least two rules")
  expect_error(rule_any(), "at least two rules")
  expect_error(rule_all(rule_sd(2.5), "mad"), "must be a rule object")
})

test_that("rule_all() is idempotent and rule_none() is its identity", {
  withr::local_seed(101)
  d <- r_contaminated(300, process = "mixed", rate = 0.1)
  for (nm in names(roster())) {
    r <- roster()[[nm]]
    once <- rt_screen(d$rt, r, response = d$response)
    twice <- rt_screen(d$rt, rule_all(r, r), response = d$response)
    expect_equal(twice$.prob, once$.prob, info = nm)

    with_none <- rt_screen(d$rt, rule_all(rule_none(), r), response = d$response)
    expect_equal(with_none$.prob, once$.prob, info = nm)

    staged <- rt_screen(
      d$rt, rule_then(rule_none(), r),
      response = d$response
    )
    expect_equal(staged$.prob, once$.prob, info = nm)
  }
})

test_that("all() takes the minimum probability and any() the maximum", {
  withr::local_seed(102)
  d <- r_contaminated(200, process = "mixed", rate = 0.1)
  a <- rule_mixture("lognormal")
  b <- rule_sd(2)
  pa <- rt_screen(d$rt, a)$.prob
  pb <- rt_screen(d$rt, b)$.prob

  expect_equal(rt_screen(d$rt, rule_all(a, b))$.prob, pmin(pa, pb))
  expect_equal(rt_screen(d$rt, rule_any(a, b))$.prob, pmax(pa, pb))
  # a continuous component keeps its posterior where nothing vetoes it
  untouched <- pb == 1
  expect_equal(
    rt_screen(d$rt, rule_all(a, b))$.prob[untouched], pa[untouched]
  )
})

test_that("all() removes the union and any() the intersection", {
  withr::local_seed(103)
  d <- r_contaminated(300, process = "mixed", rate = 0.1)
  ka <- rt_screen(d$rt, rule_mad(2.5))$.keep
  kb <- rt_screen(d$rt, rule_cutoff(0.25, 1.5))$.keep

  expect_identical(
    rt_screen(d$rt, rule_all(rule_mad(2.5), rule_cutoff(0.25, 1.5)))$.keep,
    ka & kb
  )
  expect_identical(
    rt_screen(d$rt, rule_any(rule_mad(2.5), rule_cutoff(0.25, 1.5)))$.keep,
    ka | kb
  )
})

test_that("rule_then() fits each stage on the survivors of the last", {
  withr::local_seed(104)
  rt <- c(runif(15, 0.05, 0.19), rnorm(150, 0.55, 0.1), runif(35, 2.5, 5))

  staged <- rt_screen(rt, rule_then(rule_cutoff(0.2), rule_sd(2.5)))
  parallel <- rt_screen(rt, rule_all(rule_cutoff(0.2), rule_sd(2.5)))

  # the fast trials still inflate the standard deviation when both rules see
  # the raw data, so the two are not the same operation
  expect_false(identical(staged$.keep, parallel$.keep))

  # stage 2's criterion is the one computed on stage 1's survivors
  survivors <- rt[rt_screen(rt, rule_cutoff(0.2))$.keep]
  alone <- screen_fits(survivors, rule_sd(2.5))
  fits <- screen_fits(rt, rule_then(rule_cutoff(0.2), rule_sd(2.5)))
  expect_equal(fits$r2_lower, alone$lower)
  expect_equal(fits$r2_upper, alone$upper)
  expect_equal(fits$r2_n_seen, length(survivors))
})

test_that("rule_then() survives a first stage that drops every trial", {
  rule <- rule_then(rule_cutoff(0.2), rule_sd(2.5))

  # the whole sample is below the floor, so stage 2 is shown no trial
  rt <- c(0.05, 0.08, 0.1, 0.12, 0.15, 0.19)
  scr <- rt_screen(rt, rule)
  expect_false(any(scr$.keep))
  expect_true(all(scr$.reason == "too_fast"))
  fits <- screen_fits(rt, rule)
  expect_equal(fits$r1_n_flagged, length(rt))
  # stage 2 saw nothing, so it reports no diagnostics at all
  expect_false(any(grepl("^r2_", names(fits))))

  # one group entirely below the floor, one not: only the first is emptied
  rt <- c(0.05, 0.1, 0.15, 0.19, 0.4, 0.5, 0.55, 0.6, 0.7, 3)
  g <- rep(c("low", "mixed"), c(4, 6))
  scr <- rt_screen(rt, rule, .by = g)
  expect_false(any(scr$.keep[g == "low"]))
  expect_true(all(scr$.reason[g == "low"] == "too_fast"))
  expect_true(any(scr$.keep[g == "mixed"]))
  fits <- screen_fits(rt, rule, .by = g)
  low <- fits[fits$.group == "low", ]
  mixed <- fits[fits$.group == "mixed", ]
  expect_true(all(is.na(low[grep("^r2_", names(low))])))
  expect_equal(low$n_dropped, 4)
  expect_equal(mixed$r2_n_seen, 6)
})

test_that("a composite reports each stage's diagnostics under its own prefix", {
  fits <- screen_fits(
    rt_example$rt, rule_then(rule_cutoff(0.2), rule_sd(2.5)),
    .by = rt_example$id
  )
  expect_true(all(
    c("r1_lower", "r1_n_seen", "r1_n_flagged", "r2_center", "r2_n_seen") %in%
      names(fits)
  ))
  # the engine's own bookkeeping still comes first
  expect_identical(
    names(fits)[1:4], c(".group", "n_trials", "n_dropped", "prop_dropped")
  )
  expect_equal(fits$n_dropped, fits$r1_n_flagged + fits$r2_n_flagged)
})

test_that("a convergence warning still fires from inside a composite", {
  withr::local_seed(105)
  rt <- stats::rnorm(30, 0.5, 0.05)
  hard <- rule_mixture("exgaussian", maxit = 2)

  expect_warning(rt_screen(rt, hard), "did not converge")
  expect_warning(rt_screen(rt, rule_all(hard, rule_sd(2.5))), "did not converge")
  expect_warning(
    rt_screen(rt, rule_then(rule_sd(3), hard)), "did not converge"
  )
})

test_that("a composite inherits its components' need for response", {
  expect_error(
    rt_screen(rt_example$rt, rule_all(rule_ewma(), rule_sd(2.5))),
    "requires 'response'"
  )
  expect_silent(
    rt_screen(
      rt_example$rt, rule_all(rule_ewma(), rule_sd(2.5)),
      response = rt_example$response
    )
  )
})

test_that("composites nest and carry a per-trial component through grouping", {
  withr::local_seed(106)
  d <- r_contaminated(200, process = "mixed", rate = 0.1)
  d$id <- rep(1:4, each = 50)

  nested <- rule_all(rule_cutoff(0.2), rule_any(rule_sd(3), rule_mad(3)))
  expect_s3_class(rt_screen(d$rt, nested, .by = d$id), "data.frame")

  # the oracle's truth vector is subset to each group, not recycled
  with_truth <- rule_any(rule_oracle(d$contaminant), rule_none())
  expect_identical(
    rt_screen(d$rt, rule_all(rule_oracle(d$contaminant), rule_none()),
      .by = d$id
    )$.keep,
    !d$contaminant
  )
  expect_true(all(rt_screen(d$rt, with_truth, .by = d$id)$.keep))
})

test_that("print() lists the components", {
  out <- utils::capture.output(print(rule_then(rule_cutoff(0.2), rule_sd(2.5))))
  expect_match(paste(out, collapse = " "), "1\\. cutoff")
  expect_match(paste(out, collapse = " "), "2\\. sd")
})

test_that("rule_then() checks its threshold and its stages", {
  expect_error(
    rule_then(rule_cutoff(0.2), rule_sd(2.5), threshold = 2),
    "'threshold' must be a single number in \\[0, 1\\]"
  )
  expect_error(
    rule_then(rule_cutoff(0.2), rule_sd(2.5), threshold = "half"),
    "'threshold'"
  )
  expect_error(
    rule_then(rule_cutoff(0.2), rule_sd(2.5), threshold = NA_real_),
    "'threshold'"
  )
  expect_error(rule_then(rule_sd(2.5)), "at least two rules")
  expect_error(rule_then(rule_sd(2.5), "mad"), "must be a rule object")
})

test_that("a last stage without a fit keeps its counts and its sentence", {
  # a custom rule returns no diagnostics of its own
  late <- rule_custom("slow2", function(rt) rt < 2)
  rule <- rule_then(rule_cutoff(0.3), late)
  d <- rt_example
  scr <- rt_screen(d$rt, rule, .by = d$id)

  fits <- screen_fits(d$rt, rule, .by = d$id)
  expect_true(all(c("r2_n_seen", "r2_n_flagged") %in% names(fits)))
  survivors <- sum(d$rt >= 0.3)
  expect_identical(sum(fits$r2_n_seen), as.integer(survivors))
  expect_identical(sum(fits$r2_n_flagged), as.integer(sum(d$rt >= 2)))

  text <- report_screening(scr)$text
  expect_match(text, "first stage flagged", fixed = TRUE)
  expect_match(text, "second stage flagged", fixed = TRUE)
})

test_that("a middle stage without a fit does not renumber the later stages", {
  mid <- rule_custom("mid", function(rt) rt < 2.5)
  rule <- rule_then(rule_cutoff(0.3), mid, rule_sd(2.5))
  fits <- screen_fits(rt_example$rt, rule)
  expect_true(all(
    c("r1_lower", "r2_n_seen", "r3_center", "r3_n_seen") %in% names(fits)
  ))
})

test_that("rt_screen() warns once about trials rule_then() withholds", {
  d <- rt_example
  staged <- rule_then(rule_mixture("lognormal"), rule_sd(2.5), threshold = 0.95)

  warned <- character(0)
  scr <- withCallingHandlers(
    rt_screen(d$rt, staged, .by = d$id),
    warning = function(w) {
      warned <<- c(warned, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  withheld <- sum(scr$.keep & scr$.prob <= 0.95)
  expect_gt(withheld, 0)
  expect_length(warned, 1L)
  expect_equal(
    warned,
    paste0(
      "rule_then() returned a probability of validity at or below its ",
      "threshold of 0.95 for ", withheld, " trial(s), and the screen kept ",
      "them because it keeps trials above 0.5. ",
      "Pass threshold = 0.95 to rt_screen() to exclude them."
    )
  )
  # the warning is the whole change: the screen is what it was
  expect_equal(sum(!scr$.keep), 42L)
})

test_that("a probability equal to the stage threshold is counted", {
  half_way <- rule_custom("half", function(rt) rep(0.95, length(rt)))
  staged <- rule_then(half_way, rule_sd(2.5), threshold = 0.95)
  expect_warning(
    rt_screen(rt_example$rt, staged),
    paste0("or below its threshold of 0.95 for ", nrow(rt_example), " trial")
  )
  below <- rule_custom("below", function(rt) rep(0.96, length(rt)))
  expect_no_warning(
    rt_screen(rt_example$rt, rule_then(below, rule_sd(2.5), threshold = 0.95))
  )
})

test_that("no warning when the screen's threshold excludes them too", {
  d <- rt_example
  staged <- rule_then(rule_mixture("lognormal"), rule_sd(2.5), threshold = 0.95)
  expect_no_warning(rt_screen(d$rt, staged, .by = d$id, threshold = 0.95))
  # the stage threshold at its default withholds nothing the screen keeps
  expect_no_warning(rt_screen(
    d$rt, rule_then(rule_mixture("lognormal"), rule_sd(2.5)), .by = d$id
  ))
  # under a probabilistic policy the probability is the decision
  expect_no_warning(rt_screen(
    d$rt, staged, .by = d$id, policy = "probabilistic"
  ))
})

test_that("the warning is true when the stage is the last one", {
  d <- rt_example
  last <- rule_then(
    rule_cutoff(0.2, 3), rule_mixture("lognormal"), threshold = 0.95
  )
  scr <- suppressWarnings(rt_screen(d$rt, last, .by = d$id))
  n <- sum(scr$.keep & scr$.prob <= 0.95)
  expect_gt(n, 0)
  expect_warning(
    rt_screen(d$rt, last, .by = d$id),
    paste0("probability of validity at or below its threshold of 0.95 for ", n),
    fixed = TRUE
  )
})

test_that("a rule_then() nested in another rule is not checked", {
  d <- rt_example
  nested <- rule_all(
    rule_then(rule_mixture("lognormal"), rule_sd(2.5), threshold = 0.95),
    rule_mad(2.5)
  )
  expect_no_warning(rt_screen(d$rt, nested, .by = d$id))
})

test_that("the warning about withheld trials reaches the wrappers", {
  d <- rt_example
  staged <- rule_then(rule_mixture("lognormal"), rule_sd(2.5), threshold = 0.95)
  expect_warning(
    rt_keep(d$rt, staged, .by = d$id), "rule_then\\(\\) returned a probability"
  )
  expect_warning(
    screen_fits(d$rt, staged, .by = d$id),
    "rule_then\\(\\) returned a probability"
  )
  expect_warning(
    screen_compare(d$rt, list(staged = staged), .by = d$id),
    "rule_then\\(\\) returned a probability"
  )
})
