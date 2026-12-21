# Screening on log response times or on 1/RT. Expected values are written out
# here with mean(), sd(), median(), mad() and quantile() on the transformed
# vector, never through a package helper, so that a wrong scale, a wrong
# back-transformation or a swapped reason shows up as a different number.

x12 <- c(0.05, 0.42, 0.45, 0.47, 0.50, 0.52, 0.55, 0.58, 0.61, 0.65, 0.70, 9.00)
x40 <- c(0.08, round(qlnorm(ppoints(38), log(0.5), 0.2), 3), 4)
s12 <- c(0.30, 0.34, 0.37, 0.40, 0.43, 0.47, 0.52, 0.58, 0.66, 0.78, 0.95, 1.30)

# per-group bounds on the transformed scale, from first principles
hand_sd <- function(n_sd, center, scale) {
  function(y) {
    ctr <- if (center == "mean") mean(y) else median(y)
    spr <- if (scale == "sd") sd(y) else mad(y)
    c(ctr - n_sd * spr, ctr + n_sd * spr)
  }
}
hand_iqr <- function(k) {
  function(y) {
    q <- quantile(y, c(0.25, 0.75), type = 7, names = FALSE)
    c(q[1] - k * (q[2] - q[1]), q[2] + k * (q[2] - q[1]))
  }
}
# keep decision of a rule applied to log(rt) within each group
hand_keep_log <- function(rt, id, bounds) {
  keep <- logical(length(rt))
  for (g in unique(id)) {
    i <- id == g
    y <- log(rt[i])
    b <- bounds(y)
    keep[i] <- y >= b[1] & y <= b[2]
  }
  keep
}

test_that("a log criterion keeps what a hand computation on log(rt) keeps", {
  rt <- rt_example$rt
  id <- rt_example$id
  cases <- list(
    sd = list(rule_sd(2.5, transform = "log"), hand_sd(2.5, "mean", "sd")),
    mad = list(rule_mad(3, transform = "log"), hand_sd(3, "median", "mad")),
    iqr = list(rule_iqr(1.5, transform = "log"), hand_iqr(1.5)),
    hier0 = list(
      rule_hierarchical(2, n0 = 0, transform = "log"), hand_sd(2, "mean", "sd")
    )
  )
  for (nm in names(cases)) {
    rule <- cases[[nm]][[1]]
    bounds <- cases[[nm]][[2]]
    grouped <- rt_screen(rt, rule, .by = id)
    expect_identical(
      grouped$.keep, hand_keep_log(rt, id, bounds),
      info = paste(nm, "with .by")
    )
    # the bounds in the fits are those bounds, in seconds
    fits <- attr(grouped, "fits")
    for (g in fits$.group) {
      b <- exp(bounds(log(rt[id == g])))
      expect_equal(fits$lower[fits$.group == g], b[1], info = paste(nm, g))
      expect_equal(fits$upper[fits$.group == g], b[2], info = paste(nm, g))
    }
    one <- rt_screen(rt, rule)
    expect_identical(
      one$.keep, hand_keep_log(rt, rep("all", length(rt)), bounds),
      info = paste(nm, "without .by")
    )
  }
})

test_that("the hierarchical criterion pools and shrinks on the log scale", {
  rt <- rt_example$rt
  id <- rt_example$id
  y <- split(log(rt), id)
  ctr <- vapply(y, mean, numeric(1))
  spr <- vapply(y, sd, numeric(1))
  n <- lengths(y)
  # one common pair of bounds when n0 is infinite
  scr_inf <- rt_screen(
    rt, rule_hierarchical(2.5, n0 = Inf, transform = "log"),
    .by = id
  )
  common <- exp(mean(ctr) + c(-1, 1) * 2.5 * exp(mean(log(spr))))
  fits <- attr(scr_inf, "fits")
  expect_equal(fits$lower, rep(common[1], 4))
  expect_equal(fits$upper, rep(common[2], 4))
  expect_identical(scr_inf$.keep, rt >= common[1] & rt <= common[2])
  # and a partial weight: shrinkage is linear in the centre, in the log of the
  # spread, on the log scale of the response times
  scr_20 <- rt_screen(
    rt, rule_hierarchical(2.5, n0 = 20, transform = "log"),
    .by = id
  )
  w <- n / (n + 20)
  c_g <- w * ctr + (1 - w) * mean(ctr)
  s_g <- exp(w * log(spr) + (1 - w) * mean(log(spr)))
  fits <- attr(scr_20, "fits")
  expect_equal(fits$lower, unname(exp(c_g - 2.5 * s_g)))
  expect_equal(fits$upper, unname(exp(c_g + 2.5 * s_g)))
  expect_equal(fits$center, unname(c_g))
  expect_equal(fits$scale, unname(s_g))
  expect_equal(fits$center_group, unname(ctr))
})

test_that("the hierarchical criterion maps its bounds back under inverse", {
  # hand computation on speed, with no package helper
  hand <- function(rt, id, n0, k = 2.5) {
    y <- split(1 / rt, id)
    ctr <- vapply(y, mean, numeric(1))
    spr <- vapply(y, sd, numeric(1))
    w <- lengths(y) / (lengths(y) + n0)
    c_g <- w * ctr + (1 - w) * mean(ctr)
    s_g <- exp(w * log(spr) + (1 - w) * mean(log(spr)))
    lo <- c_g - k * s_g
    list(
      center = c_g, lower = 1 / (c_g + k * s_g),
      upper = ifelse(lo > 0, 1 / lo, Inf)
    )
  }
  check <- function(rt, id, n0) {
    scr <- rt_screen(
      rt, rule_hierarchical(2.5, n0 = n0, transform = "inverse"), .by = id
    )
    fits <- attr(scr, "fits")
    h <- hand(rt, id, n0)
    expect_equal(fits$center, unname(h$center))
    expect_equal(fits$lower, unname(h$lower))
    expect_equal(fits$upper, unname(h$upper))
    lower <- h$lower[as.character(id)]
    upper <- h$upper[as.character(id)]
    expect_identical(scr$.keep, unname(rt >= lower & rt <= upper))
    slow <- ifelse(rt > upper, "too_slow", NA_character_)
    expect_identical(scr$.reason, unname(ifelse(rt < lower, "too_fast", slow)))
    scr
  }
  for (n0 in c(0, 20, Inf)) check(rt_example$rt, rt_example$id, n0)

  # one fast trial among slow ones: the lower speed bound is negative, so the
  # upper bound is Inf and the fast trial is the one flagged
  rt <- c(rep(0.5, 30), 0.02, 0.55 + seq(-0.05, 0.05, length.out = 30))
  id <- rep(c("a", "b"), c(31, 30))
  scr <- check(rt, id, 0)
  expect_identical(attr(scr, "fits")$upper[1], Inf)
  expect_identical(scr$.reason[31], "too_fast")
  expect_true(all(is.na(scr$.reason[-31])))
})

test_that("under the inverse transform the fast trial is too_fast", {
  # one very fast and one very slow trial; a large speed is a fast trial
  for (rule in list(
    rule_mad(2.5, transform = "inverse"), rule_iqr(1.5, transform = "inverse")
  )) {
    scr <- rt_screen(x12, rule)
    expect_identical(scr$.reason[1], "too_fast")
    expect_identical(scr$.reason[12], "too_slow")
    expect_identical(scr$.keep, c(FALSE, rep(TRUE, 10), FALSE))
    fits <- attr(scr, "fits")
    expect_lt(fits$lower, fits$upper)
    kept <- x12[scr$.keep]
    expect_true(all(kept >= fits$lower & kept <= fits$upper))
    expect_lt(x12[1], fits$lower)
    expect_gt(x12[12], fits$upper)
  }
  # the bounds are computed from speed: 1 / upper speed, 1 / lower speed
  sp <- 1 / x12
  hi <- median(sp) + 2.5 * mad(sp)
  lo <- median(sp) - 2.5 * mad(sp)
  fits <- screen_fits(x12, rule_mad(2.5, transform = "inverse"))
  expect_equal(fits$lower, 1 / hi)
  expect_equal(fits$upper, 1 / lo)
  expect_equal(
    c(fits$lower, fits$upper), c(0.337546, 1.284195),
    tolerance = 1e-5
  )
  q <- quantile(sp, c(0.25, 0.75), type = 7, names = FALSE)
  fits <- screen_fits(x12, rule_iqr(1.5, transform = "inverse"))
  expect_equal(fits$lower, 1 / (q[2] + 1.5 * (q[2] - q[1])))
  expect_equal(fits$upper, 1 / (q[1] - 1.5 * (q[2] - q[1])))
  # the centre and the quartiles stay on the transformed (speed) scale
  expect_equal(fits$q1, q[1])
  expect_equal(fits$q3, q[2])
})

test_that("the scale decides which tail is read, and upper can be Inf", {
  rule <- function(tr) rule_sd(2.5, transform = tr)
  raw <- rt_screen(x40, rule("none"))
  expect_identical(which(!raw$.keep), 40L)
  expect_identical(raw$.reason[40], "too_slow")

  lg <- rt_screen(x40, rule("log"))
  expect_identical(which(!lg$.keep), c(1L, 40L))
  expect_identical(lg$.reason[c(1, 40)], c("too_fast", "too_slow"))
  expect_equal(
    unlist(attr(lg, "fits")[c("lower", "upper")]),
    c(lower = 0.149910, upper = 1.688820),
    tolerance = 1e-5
  )

  inv <- rt_screen(x40, rule("inverse"))
  expect_identical(which(!inv$.keep), 1L)
  expect_identical(inv$.reason[1], "too_fast")
  # the 4 s trial is kept: no response time is slow enough to have a speed at
  # or below zero
  expect_true(inv$.keep[40])
  expect_true(is.na(inv$.reason[40]))
  fits <- attr(inv, "fits")
  expect_equal(fits$lower, 0.151876, tolerance = 1e-5)
  expect_identical(fits$upper, Inf)
  sp <- 1 / x40
  expect_lte(mean(sp) - 2.5 * sd(sp), 0)
})

test_that("a monotone transform keeps ranks and moves Tukey's fences", {
  expect_identical(order(s12), order(log(s12)))
  raw <- rt_screen(s12, rule_iqr(1.5))
  lg <- rt_screen(s12, rule_iqr(1.5, transform = "log"))
  q <- quantile(s12, c(0.25, 0.75), type = 7, names = FALSE)
  expect_equal(unlist(attr(raw, "fits")[c("lower", "upper")]),
    c(lower = q[1] - 1.5 * diff(q), upper = q[2] + 1.5 * diff(q)),
    ignore_attr = TRUE
  )
  expect_identical(which(!raw$.keep), 12L)
  expect_true(all(lg$.keep))
  ql <- quantile(log(s12), c(0.25, 0.75), type = 7, names = FALSE)
  expect_equal(
    attr(lg, "fits")$upper, exp(ql[2] + 1.5 * diff(ql))
  )
})

test_that("degenerate cells keep everything on a transformed scale", {
  rules <- list(
    rule_sd(2.5, transform = "log"), rule_mad(2.5, transform = "inverse"),
    rule_iqr(1.5, transform = "log"), rule_iqr(1.5, transform = "inverse"),
    rule_hierarchical(2.5, n0 = 20, transform = "log")
  )
  for (rule in rules) {
    for (x in list(0.5, rep(0.5, 6), c(0.4, 0.5, 0.6))) {
      # three trials is degenerate for the fences only
      if (length(x) == 3L && !inherits(rule, "rtprep_rule_iqr")) next
      scr <- rt_screen(x, rule)
      info <- paste(rule$label, length(x))
      expect_true(all(scr$.keep), info = info)
      expect_true(all(is.na(scr$.reason)), info = info)
      fits <- attr(scr, "fits")
      expect_true(is.na(fits$lower), info = info)
      expect_true(is.na(fits$upper), info = info)
      expect_identical(fits$transform, rule$transform, info = info)
    }
  }
})

test_that("transform is matched like center and scale", {
  msg <- "'transform' must be one of \"none\", \"log\", \"inverse\"."
  expect_error(rule_sd(transform = "sqrt"), msg, fixed = TRUE)
  expect_error(rule_mad(transform = "sqrt"), msg, fixed = TRUE)
  expect_error(rule_iqr(transform = "sqrt"), msg, fixed = TRUE)
  expect_error(rule_hierarchical(transform = "sqrt"), msg, fixed = TRUE)
  expect_identical(rule_sd(transform = NULL)$transform, "none")
  expect_identical(rule_sd(transform = "inv")$transform, "inverse")
})

test_that("the explicit default is the default", {
  expect_identical(rule_sd(2.5, transform = "none"), rule_sd(2.5))
  expect_identical(rule_mad(2.5, transform = "none"), rule_mad(2.5))
  expect_identical(rule_iqr(1.5, transform = "none"), rule_iqr(1.5))
  expect_identical(
    rule_hierarchical(2.5, 20, transform = "none"), rule_hierarchical(2.5, 20)
  )
  # a positional 0.1.0 call means what it meant
  expect_identical(rule_sd(3, "median", "mad")$transform, "none")
  for (r in list(rule_sd(), rule_mad(), rule_iqr(), rule_hierarchical())) {
    expect_identical(r$transform, "none")
  }
})

test_that("the fits keep the 0.1.0 columns and add the transform last", {
  id <- rt_example$id
  base <- screen_fits(rt_example$rt, rule_sd(2.5), .by = id)
  expect_identical(
    names(base),
    c(
      ".group", "n_trials", "n_dropped", "prop_dropped", "center", "scale",
      "lower", "upper"
    )
  )
  lg <- screen_fits(rt_example$rt, rule_sd(2.5, transform = "log"), .by = id)
  expect_identical(names(lg), c(names(base), "transform"))
  expect_identical(lg$transform, rep("log", 4L))
  # centre and spread are on the log scale, the bounds in seconds
  by_id <- tapply(log(rt_example$rt), id, mean)
  expect_equal(lg$center, c(by_id, use.names = FALSE))
  expect_true(all(lg$lower > 0 & lg$lower < lg$upper))

  iq <- screen_fits(rt_example$rt, rule_iqr(transform = "inverse"), .by = id)
  expect_identical(
    names(iq),
    c(
      ".group", "n_trials", "n_dropped", "prop_dropped", "q1", "q3", "iqr",
      "lower", "upper", "transform"
    )
  )
  hi <- screen_fits(
    rt_example$rt, rule_hierarchical(transform = "log"),
    .by = id
  )
  expect_identical(
    names(hi),
    c(
      ".group", "n_trials", "n_dropped", "prop_dropped", "center_group",
      "scale_group", "weight", "center", "scale", "lower", "upper", "transform"
    )
  )
  hi_none <- screen_fits(rt_example$rt, rule_hierarchical(), .by = id)
  expect_false("transform" %in% names(hi_none))
})

test_that("the label, the description and the report name the scale", {
  labels <- c(
    rule_sd(2.5)$label, rule_sd(2.5, transform = "log")$label,
    rule_mad(2.5, transform = "inverse")$label, rule_iqr(1.5)$label,
    rule_iqr(1.5, transform = "log")$label,
    rule_hierarchical(2.5, n0 = 20)$label,
    rule_hierarchical(2.5, n0 = 20, transform = "log")$label
  )
  expect_identical(labels, c(
    "sd(2.5, mean, sd)", "sd(2.5, mean, sd, log)",
    "sd(2.5, median, mad, inverse)", "iqr(1.5)", "iqr(1.5, log)",
    "hierarchical(2.5, n0 = 20, mean, sd)",
    "hierarchical(2.5, n0 = 20, mean, sd, log)"
  ))
  # the label is what the .rule column carries
  expect_identical(
    unique(rt_screen(x12, rule_iqr(1.5, transform = "log"))$.rule),
    "iqr(1.5, log)"
  )

  shown <- function(rule) utils::capture.output(print(rule))[2]
  expect_identical(
    shown(rule_sd(2.5, transform = "log")),
    paste(
      " Exclude trials more than 2.5 x sd from the mean of log(rt),",
      "computed per group."
    )
  )
  expect_match(
    shown(rule_mad(2.5, transform = "inverse")), "median of 1/rt, computed"
  )
  expect_match(
    shown(rule_iqr(1.5, transform = "log")),
    paste(
      "Tukey's fences on log(rt), Q1 - 1.5 x IQR and Q3 + 1.5 x IQR,",
      "computed per group."
    ),
    fixed = TRUE
  )
  expect_match(
    shown(rule_hierarchical(2.5, n0 = 20, transform = "log")),
    paste(
      "mean of log(rt), both shrunk towards the pooled value at n0 = 20",
      "(experimental)."
    ),
    fixed = TRUE
  )
  # at the default nothing is added
  expect_identical(
    shown(rule_sd(2.5)),
    " Exclude trials more than 2.5 x sd from the mean, computed per group."
  )
})

test_that("the report writes the scale and cites the sources of the approach", {
  phrase <- function(rule) attr(rule, "phrase")
  expect_identical(
    phrase(rule_sd(2.5, transform = "log")),
    paste0(
      "a criterion of 2.5 standard deviations around the mean of the ",
      "log-transformed response times"
    )
  )
  expect_identical(
    phrase(rule_mad(2.5, transform = "log")),
    paste0(
      "a criterion of 2.5 median absolute deviations around the median of ",
      "the log-transformed response times"
    )
  )
  expect_identical(
    phrase(rule_iqr(1.5, transform = "log")),
    paste0(
      "Tukey's fences at 1.5 times the interquartile range of the ",
      "log-transformed response times"
    )
  )
  expect_identical(
    phrase(rule_hierarchical(2.5, n0 = 20, transform = "log")),
    paste0(
      "a criterion of 2.5 standard deviations around the mean of the ",
      "log-transformed response times, with each group's centre and spread ",
      "shrunk towards the values pooled over groups (n0 = 20)"
    )
  )
  expect_identical(
    phrase(rule_sd(2.5, transform = "inverse")),
    paste0(
      "a criterion of 2.5 standard deviations around the mean of the ",
      "inverse-transformed response times (1/RT)"
    )
  )
  expect_identical(
    phrase(rule_iqr(1.5, transform = "inverse")),
    paste0(
      "Tukey's fences at 1.5 times the interquartile range of the ",
      "inverse-transformed response times (1/RT)"
    )
  )

  keys <- function(rule) attr(rule, "references")
  expect_identical(
    keys(rule_sd(2.5, transform = "log")),
    c("miller1991", "cousineau2010", "miller2023")
  )
  expect_identical(keys(rule_sd(2.5, transform = "inverse")), "miller1991")
  expect_identical(
    keys(rule_mad(2.5, transform = "log")),
    c("leys2013", "miller1991", "cousineau2010")
  )
  expect_identical(
    keys(rule_mad(2.5, transform = "inverse")), c("leys2013", "miller1991")
  )
  expect_identical(
    keys(rule_sd(2.5, "median", "sd", transform = "log")),
    c("miller1991", "cousineau2010")
  )
  expect_identical(
    keys(rule_sd(2.5, "mean", "mad", transform = "log")),
    c("miller1991", "cousineau2010")
  )
  expect_identical(
    keys(rule_iqr(1.5, transform = "log")), c("tukey1977", "cousineau2010")
  )
  expect_identical(keys(rule_iqr(1.5, transform = "inverse")), "tukey1977")
  for (tr in c("none", "log", "inverse")) {
    expect_null(keys(rule_hierarchical(transform = tr)), info = tr)
  }

  by <- list(participant = rt_example$id)
  rep_log <- report_screening(
    rt_screen(rt_example$rt, rule_sd(2.5, transform = "log"), .by = by)
  )
  expect_match(
    rep_log$text, phrase(rule_sd(2.5, transform = "log")),
    fixed = TRUE
  )
  expect_identical(
    rep_log$references, c("miller1991", "cousineau2010", "miller2023")
  )
  expect_match(
    paste(utils::toBibtex(rep_log), collapse = "\n"), "10.1037/xge0001450",
    fixed = TRUE
  )
  rep_inv <- report_screening(
    rt_screen(rt_example$rt, rule_iqr(1.5, transform = "inverse"), .by = by)
  )
  expect_match(
    rep_inv$text, "of the inverse-transformed response times (1/RT)",
    fixed = TRUE
  )
  # the rest of the paragraph is the paragraph of the raw rule
  rep_raw <- report_screening(rt_screen(rt_example$rt, rule_iqr(1.5), .by = by))
  expect_match(
    rep_raw$text,
    "Tukey's fences at 1.5 times the interquartile range, computed",
    fixed = TRUE
  )
  expect_no_match(rep_raw$text, "transformed")
})

test_that("a transformed rule composes like any rule", {
  rt <- rt_example$rt
  id <- rt_example$id
  # staged: the log criterion sees only the trials the cutoff kept
  staged <- rt_screen(
    rt, rule_then(rule_cutoff(0.2), rule_sd(2.5, transform = "log")),
    .by = id
  )
  staged_fits <- attr(staged, "fits")
  expect_true(
    all(c("r2_lower", "r2_upper", "r2_transform") %in% names(staged_fits))
  )
  expect_true(all(attr(staged, "fits")$r2_transform == "log"))
  hand <- rep(FALSE, length(rt))
  hand[rt < 0.2] <- FALSE
  for (g in unique(id)) {
    i <- id == g & rt >= 0.2
    y <- log(rt[i])
    hand[i] <- abs(y - mean(y)) <= 2.5 * sd(y)
  }
  expect_identical(staged$.keep, hand)
  expect_true(all(attr(staged, "fits")$r2_lower < 2))

  # parallel: the union of what the components drop
  both <- rt_screen(
    rt, rule_all(rule_sd(2.5, transform = "log"), rule_cutoff(0.15)),
    .by = id
  )
  a <- rt_screen(rt, rule_sd(2.5, transform = "log"), .by = id)$.keep
  b <- rt_screen(rt, rule_cutoff(0.15), .by = id)$.keep
  expect_identical(both$.keep, a & b)
})

test_that("a raw and a log criterion sit side by side in screen_compare()", {
  cmp <- screen_compare(
    rt_example$rt, list(rule_mad(2.5), rule_mad(2.5, transform = "log")),
    .by = rt_example$id
  )
  one <- function(rule) {
    rt_screen(rt_example$rt, rule, .by = rt_example$id)$.keep
  }
  labels <- c("sd(2.5, median, mad)", "sd(2.5, median, mad, log)")
  expect_identical(colnames(cmp$keep), labels)
  expect_identical(unname(cmp$keep[, 1]), one(rule_mad(2.5)))
  expect_identical(unname(cmp$keep[, 2]), one(rule_mad(2.5, transform = "log")))
  # NA means seconds
  expect_true(all(is.na(cmp$fits$transform[cmp$fits$.rule == labels[1]])))
  expect_true(all(cmp$fits$transform[cmp$fits$.rule == labels[2]] == "log"))
})

test_that("a rule saved by 0.1.0 screens at the default and keeps its fits", {
  o <- readRDS(test_path("fixtures", "rules-0.1.0.rds"))
  by <- list(participant = rt_example$id)
  fresh <- list(
    sd = rule_sd(2.5), mad = rule_mad(2.5), iqr = rule_iqr(1.5),
    hierarchical = rule_hierarchical(2.5, n0 = 20)
  )
  for (nm in names(fresh)) {
    expect_null(o$rules[[nm]]$transform, info = nm)
    old <- rt_screen(rt_example$rt, o$rules[[nm]], .by = by)
    new <- rt_screen(rt_example$rt, fresh[[nm]], .by = by)
    expect_identical(old$.keep, new$.keep, info = nm)
    expect_identical(attr(old, "fits"), attr(new, "fits"), info = nm)
    expect_false("transform" %in% names(attr(old, "fits")), info = nm)
  }
})

test_that("a transformed rule in participant_rt() says what it transformed", {
  d <- rt_example
  crit <- participant_rt(rule_mad(1, transform = "log"), "mean")
  expect_match(crit$label, "sd(1, median, mad, log)", fixed = TRUE)
  tab <- screen_participants(d$id, crit, rt = d$rt)
  expect_true(any(!tab$.keep))
  txt <- report_screening(tab)$text
  expect_match(
    txt,
    paste0(
      "participants' mean response times were screened with a criterion of 1 ",
      "median absolute deviations around the median of the log-transformed ",
      "response times, the transformation being applied to each participant's ",
      "mean and not to their trials (bounds "
    ),
    fixed = TRUE
  )
  # the median statistic is named as the median, and a raw rule adds nothing
  med <- screen_participants(
    d$id, participant_rt(rule_mad(1, transform = "inverse"), "median"),
    rt = d$rt
  )
  expect_match(
    report_screening(med)$text, "applied to each participant's median and not",
    fixed = TRUE
  )
  raw <- screen_participants(
    d$id, participant_rt(rule_mad(1), "mean"),
    rt = d$rt
  )
  expect_no_match(report_screening(raw)$text, "transformation being applied")
})

test_that("an infinite upper bound is not printed as a number", {
  # one participant far faster than eleven others: the lower speed bound is
  # negative, so nobody can be too slow
  means <- c(rep(0.5, 11), 0.02)
  id <- rep(seq_along(means), each = 3L)
  tab <- screen_participants(
    id, participant_rt(rule_sd(2.5, transform = "inverse"), "mean"),
    rt = rep(means, each = 3L)
  )
  expect_identical(which(!tab$.keep), 12L)
  expect_identical(attr(tab, "fits")$upper, Inf)
  txt <- report_screening(tab)$text
  expect_match(txt, "lower bound 0.02 s; no upper bound", fixed = TRUE)
  expect_no_match(txt, "Inf")
})

test_that("an inverse criterion's remaining wording is pinned", {
  shown <- function(rule) utils::capture.output(print(rule))[2]
  expect_identical(
    shown(rule_iqr(1.5, transform = "inverse")),
    paste(
      " Exclude trials outside Tukey's fences on 1/rt, Q1 - 1.5 x IQR and",
      "Q3 + 1.5 x IQR, computed per group."
    )
  )
  hier <- rule_hierarchical(2.5, n0 = 20, transform = "inverse")
  expect_identical(hier$label, "hierarchical(2.5, n0 = 20, mean, sd, inverse)")
  expect_identical(
    shown(hier),
    paste(
      " Exclude trials more than 2.5 x sd from the mean of 1/rt, both shrunk",
      "towards the pooled value at n0 = 20 (experimental)."
    )
  )
})

test_that("a rule without a transform element screens on seconds", {
  # what a rule built before the argument existed looks like to apply_rule()
  old <- rule_sd(2.5)
  old$transform <- NULL
  expect_identical(
    apply_rule(old, x40)$fit, apply_rule(rule_sd(2.5), x40)$fit
  )
  old <- rule_iqr(1.5)
  old$transform <- NULL
  expect_identical(
    apply_rule(old, x40)$prob, apply_rule(rule_iqr(1.5), x40)$prob
  )
  old <- rule_hierarchical(2.5, n0 = 20)
  old$transform <- NULL
  idx <- list(1:20, 21:40)
  expect_identical(
    apply_rule_grouped(old, x40, idx_by_group = idx)$fit,
    apply_rule_grouped(
      rule_hierarchical(2.5, n0 = 20), x40,
      idx_by_group = idx
    )$fit
  )
})

test_that("a choice that is not valid is reported from the values the function matches against", {
  pick <- function(kind = c("one", "two", "three")) .match_choice(kind)
  expect_equal(pick(), "one")
  expect_equal(pick("tw"), "two")
  expect_error(
    pick("four"), "'kind' must be one of \"one\", \"two\", \"three\".",
    fixed = TRUE
  )
  # a value added to the formal appears without an edit to the message
  wider <- function(kind = c("one", "two", "three", "four")) .match_choice(kind)
  expect_error(
    wider("five"), "'kind' must be one of \"one\", \"two\", \"three\", \"four\".",
    fixed = TRUE
  )
})
