# rule_residual(): a criterion on the residuals of a model fitted outside the
# screen. Expected values are computed here with mean(), sd(), mad(),
# residuals() and rstandard(), so that a wrong standardisation or a residual
# placed on the wrong trial cannot agree with them.

d <- rt_example
d$log_rt <- log(d$rt)
stage1 <- rule_cutoff(0.3, 3)
keep1 <- d$rt >= 0.3 & d$rt <= 3
fit1 <- stats::lm(log_rt ~ condition + id, data = d[keep1, ])
fit_all <- stats::lm(log_rt ~ condition + id, data = d)

# values centred and divided by their standard deviation, placed on the trials
# of `keep`; every other trial has none
z_on <- function(values, keep = rep(TRUE, length(values))) {
  z <- rep(NA_real_, length(keep))
  z[keep] <- (values - mean(values, na.rm = TRUE)) /
    stats::sd(values, na.rm = TRUE)
  z
}

n_reason <- function(scr, what) sum(scr$.reason == what, na.rm = TRUE)

text_of <- function(scr, ...) report_screening(scr, ...)$text

# a model object rtprep knows nothing about: residuals in the four-column
# summary a brms fit returns, and a Gaussian family
fake_fit <- function(estimate, family = stats::gaussian()) {
  structure(list(estimate = estimate, family = family), class = "fake_fit")
}

local_fake_fit <- function(envir = parent.frame()) {
  local_s3_method(
    "residuals", "fake_fit",
    function(object, ...) {
      cbind(
        Estimate = object$estimate, Est.Error = 0.1,
        Q2.5 = object$estimate - 0.2, Q97.5 = object$estimate + 0.2
      )
    },
    envir = envir, package = "stats"
  )
  local_s3_method(
    "family", "fake_fit", function(object, ...) object$family,
    envir = envir, package = "stats"
  )
}

# --- what the rule computes --------------------------------------------------

test_that("the kept set is the standardised residual computed from scratch", {
  z <- z_on(stats::residuals(fit_all))
  expect_gt(sum(abs(z) > 2.5), 0L)
  scr <- rt_screen(d$rt, rule_residual(fit_all))
  expect_identical(scr$.keep, abs(z) <= 2.5)
  expect_identical(scr$.prob, as.numeric(abs(z) <= 2.5))
  expect_identical(
    scr$.reason, ifelse(abs(z) > 2.5, "outliers", NA_character_)
  )
  expect_identical(unique(scr$.rule), "residual(2.5)")

  # another criterion moves the set with it
  expect_identical(
    rt_screen(d$rt, rule_residual(fit_all, n_sd = 2))$.keep, abs(z) <= 2
  )
})

test_that("a value exactly at the criterion is kept", {
  # on values screened as given, where 2.5 can be written down
  values <- c(seq(-1.5, 1.5, length.out = 21), 2.5, -2.5, 2.51)
  rule <- rule_residual(values, source = "s", standardised = TRUE)
  rt <- rep(0.5, length(values))
  expect_identical(
    which(!rt_screen(rt, rule)$.keep), which(abs(values) > 2.5)
  )
  expect_identical(which(abs(values) > 2.5), 24L)
})

test_that("the criterion is on the absolute value, in both directions", {
  values <- c(seq(-1, 1, length.out = 30), 9, -9)
  scr <- rt_screen(rep(0.5, 32), rule_residual(values, source = "s"))
  expect_identical(which(!scr$.keep), c(31L, 32L))
  # and around the mean of the values, which need not be zero
  moved <- rt_screen(rep(0.5, 32), rule_residual(values + 5, source = "s"))
  expect_identical(moved$.keep, scr$.keep)
})

# --- alignment ---------------------------------------------------------------

test_that("with 'keep', each residual lands on the trial it belongs to", {
  # ten trials, the model saw eight; its fourth value is the extreme one and
  # belongs to the fifth trial
  keep <- c(TRUE, FALSE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE)
  values <- c(0.1, -0.2, 0.15, 5, -0.1, 0.05, -0.15, 0.2)
  scr <- rt_screen(
    rep(0.5, 10), rule_residual(values, 2, keep = keep, source = "s")
  )
  expect_identical(which(scr$.reason == "outliers"), 5L)
  expect_identical(which(scr$.reason == "not_fitted"), c(2L, 6L))
})

test_that("a staged screen drops what stage one and the residuals drop", {
  z <- z_on(stats::residuals(fit1), keep1)
  expected <- keep1 & !(!is.na(z) & abs(z) > 2.5)
  scr <- rt_screen(
    d$rt, rule_then(stage1, rule_residual(fit1, 2.5, keep = keep1))
  )
  expect_identical(scr$.keep, expected)
  expect_identical(
    n_reason(scr, "outliers"), sum(abs(z) > 2.5, na.rm = TRUE)
  )
  expect_identical(n_reason(scr, "too_fast"), sum(d$rt < 0.3))
  expect_gt(n_reason(scr, "outliers"), 0L)
  expect_gt(n_reason(scr, "too_fast"), 0L)
  expect_identical(n_reason(scr, "not_fitted"), 0L)
})

test_that("residuals shifted by one position flag the next trials instead", {
  r <- stats::residuals(fit1)
  n <- length(r)
  shifted <- unname(c(r[n], r[-n]))
  scr <- rt_screen(
    d$rt,
    rule_then(stage1, rule_residual(shifted, 2.5, keep = keep1, source = "s"))
  )
  z <- z_on(r, keep1)
  position <- which(keep1)
  flagged <- which(abs(z[keep1]) > 2.5)
  expect_identical(
    which(scr$.reason == "outliers"), sort(position[flagged %% n + 1L])
  )
  # so the aligned answer is not the answer here
  expect_false(identical(scr$.keep, keep1 & !(!is.na(z) & abs(z) > 2.5)))
})

# --- trials without a residual -----------------------------------------------

test_that("a trial without a residual is excluded, or kept on request", {
  z <- z_on(stats::residuals(fit1), keep1)
  rule <- rule_residual(fit1, 2.5, keep = keep1)
  scr <- rt_screen(d$rt, rule)
  expect_gt(sum(!keep1), 0L)
  expect_identical(scr$.keep[!keep1], rep(FALSE, sum(!keep1)))
  expect_identical(scr$.prob[!keep1], rep(0, sum(!keep1)))
  expect_identical(scr$.reason[!keep1], rep("not_fitted", sum(!keep1)))
  expect_identical(scr$.keep[keep1], abs(z[keep1]) <= 2.5)

  fits <- attr(scr, "fits")
  expect_identical(fits$n_residual, sum(keep1))
  expect_identical(fits$n_no_residual, sum(!keep1))
  expect_identical(
    names(fits),
    c(
      ".group", "n_trials", "n_dropped", "prop_dropped",
      "n_residual", "n_no_residual"
    )
  )

  # the console shows them as a reason with its count
  shown <- paste0("not_fitted ", sum(!keep1))
  expect_output(print(scr), shown, fixed = TRUE)
  expect_message(
    rt_keep(d$rt, rule),
    paste0("dropped ", sum(!scr$.keep), " of ", nrow(d)),
    fixed = TRUE
  )
  in_summary <- summary(scr)$reasons
  expect_identical(
    in_summary$n[in_summary$reason == "not_fitted"], sum(!keep1)
  )

  kept <- rt_screen(d$rt, rule_residual(fit1, 2.5, keep1, unfitted = "keep"))
  expect_identical(kept$.keep[!keep1], rep(TRUE, sum(!keep1)))
  expect_identical(kept$.prob[!keep1], rep(1, sum(!keep1)))
  expect_identical(kept$.reason[!keep1], rep(NA_character_, sum(!keep1)))
  expect_identical(kept$.keep[keep1], scr$.keep[keep1])
  expect_identical(attr(kept, "fits")$n_residual, sum(keep1))
  expect_identical(attr(kept, "fits")$n_no_residual, sum(!keep1))
})

test_that("no residual is one case, whatever the model's na.action", {
  # a predictor that is missing on each participant's first trial
  dl <- d
  dl$previous <- stats::ave(
    dl$log_rt, dl$id,
    FUN = function(v) c(NA, v[-length(v)])
  )
  used <- keep1 & !is.na(dl$previous)
  expect_gt(sum(keep1 & !used), 0L)

  padded <- stats::lm(
    log_rt ~ condition + previous,
    data = dl[keep1, ], na.action = stats::na.exclude
  )
  omitted <- stats::lm(log_rt ~ condition + previous, data = dl[keep1, ])
  expect_length(stats::residuals(padded), sum(keep1))
  expect_length(stats::residuals(omitted), sum(used))

  z <- z_on(stats::residuals(omitted), used)
  for (unfitted in c("drop", "keep")) {
    a <- rule_residual(padded, 2.5, keep = keep1, unfitted = unfitted)
    b <- rule_residual(omitted, 2.5, keep = used, unfitted = unfitted)
    expect_identical(a$n_model, sum(used))
    expect_identical(b$n_model, sum(used))
    for (staged in c(FALSE, TRUE)) {
      wrap <- function(rule) if (staged) rule_then(stage1, rule) else rule
      scr_a <- rt_screen(d$rt, wrap(a))
      scr_b <- rt_screen(d$rt, wrap(b))
      info <- paste(unfitted, staged)
      expect_identical(scr_a$.keep, scr_b$.keep, info = info)
      expect_identical(scr_a$.reason, scr_b$.reason, info = info)
      dropped_by_model <- keep1 & !used
      if (unfitted == "drop") {
        expect_identical(
          scr_a$.reason[dropped_by_model],
          rep("not_fitted", sum(dropped_by_model)),
          info = info
        )
        # the kept set is the set a refit of that model uses
        expect_identical(
          scr_a$.keep, used & abs(z) <= 2.5 & !is.na(z),
          info = info
        )
      } else {
        expect_true(all(scr_a$.keep[dropped_by_model]), info = info)
      }
    }
  }
})

# --- one criterion for all trials --------------------------------------------

test_that("grouping changes the per-cell counts and not the decisions", {
  rule <- rule_residual(fit_all)
  pooled <- rt_screen(d$rt, rule)
  by_id <- rt_screen(d$rt, rule, .by = list(participant = d$id))
  expect_identical(by_id$.keep, pooled$.keep)
  expect_identical(by_id$.reason, pooled$.reason)

  fits <- attr(by_id, "fits")
  expect_identical(nrow(fits), length(unique(d$id)))
  expect_identical(
    fits$n_dropped, as.integer(tapply(!pooled$.keep, d$id, sum))
  )
  expect_identical(fits$n_residual, as.integer(table(d$id)))

  # a criterion within participants would have decided otherwise
  within <- stats::ave(
    stats::residuals(fit_all), d$id,
    FUN = function(v) (v - mean(v)) / stats::sd(v)
  )
  expect_false(identical(pooled$.keep, unname(abs(within) <= 2.5)))

  for (scr in list(pooled, by_id)) {
    txt <- text_of(scr)
    expect_no_match(txt, "computed separately")
    expect_match(
      txt,
      paste0(
        "standardised with one mean and one standard deviation over all ",
        "its residuals, not within groups"
      ),
      fixed = TRUE
    )
  }
  expect_match(text_of(by_id), "across the 4 cells", fixed = TRUE)
})

# --- the report --------------------------------------------------------------

test_that("the staged report names the model and claims no more", {
  rule <- rule_residual(fit1, 2.5, keep = keep1)
  scr <- rt_screen(d$rt, rule_then(stage1, rule))
  rep <- report_screening(scr)
  txt <- rep$text
  n <- sum(keep1)

  expect_match(txt, "^Response times were screened in two stages: ")
  expect_match(
    txt,
    paste0(
      "then a criterion of 2.5 standard deviations on the residuals of a ",
      "Gaussian model of class lm (log_rt ~ condition + id) fitted to ", n,
      " trials, standardised with one mean and one standard deviation over ",
      "all its residuals, not within groups."
    ),
    fixed = TRUE
  )
  expect_match(
    txt,
    paste0(
      "the second stage flagged ", n_reason(scr, "outliers"), " of the ", n,
      " trials it saw. The model was fitted to all ", n,
      " trials the first stage left."
    ),
    fixed = TRUE
  )
  expect_no_match(txt, "refit")
  expect_no_match(txt, "each stage estimated on the trials")
  expect_no_match(txt, "Baayen")
  expect_no_match(txt, "computed separately")
  # whether the model read accuracy is not something the screen knows, so the
  # sentence is about the first stage only
  expect_match(txt, "The first stage's criterion did not read accuracy.",
    fixed = TRUE
  )
  expect_no_match(txt, "error trials passed")
  expect_match(txt, "Of the exclusions, [0-9]+ were outliers and ")

  expect_null(attr(rule, "references"))
  expect_no_match(
    paste(as.character(utils::toBibtex(rep)), collapse = "\n"), "Baayen"
  )
  alone <- report_screening(rt_screen(d$rt, rule_residual(fit_all)))
  expect_identical(alone$references, character())
  expect_identical(alone$notes, character())
  expect_no_match(alone$text, "described by")
  expect_no_match(alone$text, "The model was fitted to")
})

test_that("a combination without a residual stage is reported as before", {
  scr <- rt_screen(d$rt, rule_then(rule_cutoff(0.3, 3), rule_mad(2.5)))
  txt <- text_of(scr)
  expect_match(
    txt,
    paste0(
      ", with every criterion that is estimated computed on the trials the ",
      "previous stages left"
    ),
    fixed = TRUE
  )
  expect_match(txt, "The criteria did not read accuracy", fixed = TRUE)
  expect_output(
    print(rule_then(rule_cutoff(0.3, 3), rule_mad(2.5))),
    "each stage seeing the trials the last one left",
    fixed = TRUE
  )
  nested <- rule_all(rule_then(rule_cutoff(0.3), rule_mad(2.5)), rule_iqr())
  expect_match(
    text_of(rt_screen(d$rt, nested)),
    "with its estimated criteria computed on the survivors"
  )
})

test_that("no wording of a residual stage says it was estimated in order", {
  staged <- rule_then(stage1, rule_residual(fit1, keep = keep1))
  out <- paste(utils::capture.output(print(staged)), collapse = "\n")
  expect_no_match(out, "estimated")
  expect_match(out, "2. residual(2.5)", fixed = TRUE)
  nested <- rule_all(staged, rule_iqr())
  expect_no_match(text_of(rt_screen(d$rt, nested)), "estimated on")
})

test_that("the report says which trials of a stage the model was fitted to", {
  keep_c <- d$rt >= 0.35 & d$rt <= 3
  between <- keep1 & !keep_c
  expect_gt(sum(between), 1L)
  fit_c <- stats::lm(log_rt ~ condition + id, data = d[keep_c, ])

  dropping <- rule_then(stage1, rule_residual(fit_c, 2.5, keep = keep_c))
  scr <- rt_screen(d$rt, dropping)
  expect_identical(
    scr$.reason[between], rep("not_fitted", sum(between))
  )
  expect_identical(attr(scr, "fits")$r2_n_no_residual, sum(between))
  expect_identical(attr(scr, "fits")$r2_n_residual, sum(keep_c))
  expect_match(
    text_of(scr),
    paste0(
      "The model was fitted to ", sum(keep_c), " of the ", sum(keep1),
      " trials the first stage left; the other ", sum(between),
      " had no residual and were excluded."
    ),
    fixed = TRUE
  )
  expect_match(
    text_of(scr), " were trials the model was not fitted to",
    fixed = TRUE
  )

  keeping <- rule_then(
    stage1, rule_residual(fit_c, 2.5, keep = keep_c, unfitted = "keep")
  )
  kept <- rt_screen(d$rt, keeping)
  expect_true(all(kept$.keep[between]))
  expect_identical(kept$.keep[!between], scr$.keep[!between])
  expect_match(
    text_of(kept),
    paste0(
      "The model was fitted to ", sum(keep_c), " of the ", sum(keep1),
      " trials the first stage left; the other ", sum(between),
      " had no residual and were kept without being screened by this ",
      "criterion."
    ),
    fixed = TRUE
  )
})

test_that("the clause follows the route, the stage and the count", {
  n <- nrow(d)
  # not staged, some trials without a residual
  alone <- rt_screen(d$rt, rule_residual(fit1, keep = keep1))
  expect_match(
    text_of(alone),
    paste0(
      "The model was fitted to ", sum(keep1), " of the ", n, " trials; the ",
      "other ", sum(!keep1), " had no residual and were excluded."
    ),
    fixed = TRUE
  )

  # one trial, and values in place of a model
  one <- rep(TRUE, n)
  one[7] <- FALSE
  values <- stats::residuals(fit_all)[one]
  single <- rt_screen(
    d$rt, rule_residual(values, keep = one, source = "values of mine")
  )
  expect_match(
    text_of(single),
    paste0(
      "The values were supplied for ", n - 1L, " of the ", n, " trials; the ",
      "other trial had no value and was excluded."
    ),
    fixed = TRUE
  )
  expect_match(
    text_of(single),
    paste0(
      "a criterion of 2.5 standard deviations on values of mine, supplied ",
      "for ", n - 1L, " trials and standardised with one mean and one ",
      "standard deviation over all of them, not within groups"
    ),
    fixed = TRUE
  )

  # from the third stage on there is more than one earlier stage
  keep2 <- keep1 & d$rt <= 2.5
  fit2 <- stats::lm(log_rt ~ condition + id, data = d[keep2, ])
  third <- rt_screen(
    d$rt,
    rule_then(
      stage1, rule_cutoff(0, 2.5), rule_residual(fit2, keep = keep2)
    )
  )
  expect_match(
    text_of(third),
    paste0(
      "The model was fitted to all ", sum(keep2),
      " trials the earlier stages left."
    ),
    fixed = TRUE
  )

  # side by side with another rule there is no stage to speak of
  beside <- rt_screen(
    d$rt, rule_all(stage1, rule_residual(fit1, keep = keep1))
  )
  expect_match(
    text_of(beside),
    paste0(
      "The model was fitted to ", sum(keep1), " of the ", n, " trials; the ",
      "other ", sum(!keep1), " had no residual and were excluded."
    ),
    fixed = TRUE
  )
})

test_that("the clause counts the trials of every group", {
  by_id <- list(id = d$id)
  keep_c <- d$rt >= 0.35 & d$rt <= 3
  fit_c <- stats::lm(log_rt ~ condition + id, data = d[keep_c, ])
  # the groups differ, so one group's counts cannot stand for all of them
  first <- d$id == d$id[1]
  expect_gt(length(unique(tapply(!keep1, d$id, sum))), 1L)
  expect_lt(sum(!keep1 & first), sum(!keep1))
  expect_lt(sum(keep1 & !keep_c & first), sum(keep1 & !keep_c))

  alone <- rt_screen(
    d$rt, rule_residual(fit1, keep = keep1),
    .by = by_id
  )
  expect_identical(nrow(attr(alone, "fits")), length(unique(d$id)))
  expect_match(
    text_of(alone),
    paste0(
      "The model was fitted to ", sum(keep1), " of the ", nrow(d),
      " trials; the other ", sum(!keep1), " had no residual and were ",
      "excluded."
    ),
    fixed = TRUE
  )

  staged <- rt_screen(
    d$rt, rule_then(stage1, rule_residual(fit_c, keep = keep_c)),
    .by = by_id
  )
  expect_match(
    text_of(staged),
    paste0(
      "The model was fitted to ", sum(keep_c), " of the ", sum(keep1),
      " trials the first stage left; the other ", sum(keep1 & !keep_c),
      " had no residual and were excluded."
    ),
    fixed = TRUE
  )
})

test_that("values without a model are not called a model's", {
  n <- nrow(d)
  some <- rep(TRUE, n)
  some[c(7, 300, 512)] <- FALSE
  values <- stats::residuals(fit_all)[some]
  of_mine <- rule_residual(values, keep = some, source = "values of mine")
  txt <- text_of(rt_screen(d$rt, of_mine))
  expect_match(
    txt,
    paste0(
      "The values were supplied for ", n - 3L, " of the ", n,
      " trials; the other 3 had no value and were excluded."
    ),
    fixed = TRUE
  )
  expect_match(txt, " and 3 were trials without a value.", fixed = TRUE)
  expect_no_match(txt, "model")
  expect_no_match(txt, "no residual")

  # a model and values in one screen: the reason covers both
  both <- rt_screen(
    d$rt, rule_all(rule_residual(fit1, keep = keep1), of_mine)
  )
  expect_match(
    text_of(both), " were trials without a residual or a value.",
    fixed = TRUE
  )
  expect_match(text_of(both), " had no residual and were ", fixed = TRUE)
  expect_match(text_of(both), " had no value and were ", fixed = TRUE)
})

test_that("counts in the wording are plain digits", {
  twice <- rbind(d, d)
  fit_twice <- stats::lm(log_rt ~ condition + id, data = twice)
  values <- stats::residuals(fit_twice)
  expect_identical(length(values), 1600L)
  expect_match(
    attr(rule_residual(fit_twice), "phrase"), " fitted to 1600 trials, ",
    fixed = TRUE
  )
  expect_match(
    attr(rule_residual(values, source = "s"), "phrase"),
    "on s, supplied for 1600 trials and standardised",
    fixed = TRUE
  )
  as_given <- rule_residual(
    as.numeric(scale(values)),
    source = "s", standardised = TRUE
  )
  expect_identical(
    attr(as_given, "phrase"),
    "a criterion of 2.5 on s, supplied for 1600 trials and used as given"
  )
})

test_that("a rule that was not the screen's is refused by the report", {
  # one model per participant, the four screens stacked into one data frame
  parts <- lapply(split(d, d$id), function(part) {
    fit <- stats::lm(log_rt ~ condition, data = part)
    list(
      rule = rule_residual(fit),
      screen = as.data.frame(rt_screen(part$rt, rule_residual(fit)))
    )
  })
  stacked <- do.call(rbind, lapply(parts, function(p) p$screen))
  expect_identical(nrow(stacked), nrow(d))
  expect_error(
    report_screening(stacked, parts[[1]]$rule),
    paste0(
      "This rule carries values for ", sum(d$id == d$id[1]),
      " trials but the screen has ", nrow(d),
      ". It is not the rule the screen was made with."
    ),
    fixed = TRUE
  )

  # the screen's own rule is described, without the counts a data frame lost
  own <- rule_residual(fit1, keep = keep1)
  flat <- as.data.frame(rt_screen(d$rt, own))
  rep <- report_screening(flat, own)
  expect_match(rep$text, "Gaussian model of class lm", fixed = TRUE)
  expect_no_match(rep$text, "The model was fitted to")
  expect_match(rep$notes, "without a residual", all = FALSE)
})

# --- the two routes ----------------------------------------------------------

test_that("a weighted Gaussian glm is screened on what residuals() returns", {
  w <- rep(c(0.5, 1, 2, 4), length.out = nrow(d))
  fit_w <- stats::glm(log_rt ~ condition + id, data = d, weights = w)
  difference <- d$log_rt - unname(stats::fitted(fit_w))
  rule <- rule_residual(fit_w)
  # glm() returns the difference times the square root of the prior weight
  expect_equal(rule$z, z_on(sqrt(w) * difference))
  expect_false(
    identical(abs(rule$z) > 2.5, abs(z_on(difference)) > 2.5)
  )
  expect_identical(
    rt_screen(d$rt, rule)$.keep, abs(z_on(sqrt(w) * difference)) <= 2.5
  )
})

test_that("a model and its residuals as a vector give the same screen", {
  by_model <- rt_screen(d$rt, rule_residual(fit_all))
  rule <- rule_residual(stats::residuals(fit_all), source = "s")
  by_vector <- rt_screen(d$rt, rule)
  expect_identical(by_vector$.keep, by_model$.keep)
  expect_identical(by_vector$.reason, by_model$.reason)
  expect_match(
    attr(rule, "phrase"),
    paste0("on s, supplied for ", nrow(d), " trials"),
    fixed = TRUE
  )
  expect_identical(rule$model_class, "numeric")
  expect_null(rule$model_family)
  expect_error(
    rule_residual(stats::residuals(fit_all)),
    "'source' is required for a vector",
    fixed = TRUE
  )
})

test_that("a matrix of residual summaries is read at its Estimate column", {
  local_fake_fit()
  estimate <- unname(stats::residuals(fit_all))
  rule <- rule_residual(fake_fit(estimate))
  expect_identical(rule$model_class, "fake_fit")
  expect_identical(rule$model_family, "gaussian")
  expect_identical(
    rt_screen(d$rt, rule)$.keep,
    rt_screen(d$rt, rule_residual(estimate, source = "s"))$.keep
  )
  expect_identical(rt_screen(d$rt, rule)$.keep, abs(z_on(estimate)) <= 2.5)
  # no formula: the phrase goes from the class to the count
  expect_match(
    attr(rule, "phrase"),
    paste0("a Gaussian model of class fake_fit fitted to ", nrow(d), " "),
    fixed = TRUE
  )
})

test_that("residuals in another shape are refused, not guessed at", {
  local_s3_method(
    "family", "fake_shape", function(object, ...) stats::gaussian(),
    package = "stats"
  )
  local_s3_method(
    "residuals", "fake_shape", function(object, ...) object$out,
    package = "stats"
  )
  shaped <- function(out) structure(list(out = out), class = "fake_shape")
  no_estimate <- matrix(
    stats::residuals(fit_all),
    ncol = 2, dimnames = list(NULL, c("a", "b"))
  )
  expect_error(
    rule_residual(shaped(no_estimate)),
    "without an 'Estimate' column.*as a vector, with 'source'"
  )
  expect_error(
    rule_residual(shaped(array(0.5, c(10, 4, 2)))),
    "array of 3 dimensions.*as a vector, with 'source'"
  )
  expect_error(
    rule_residual(shaped(letters)),
    "no numeric residuals for a model of class fake_shape"
  )
  expect_error(
    rule_residual(shaped(NULL)),
    "no numeric residuals for a model of class fake_shape"
  )
  # the column is found by its name, wherever it stands
  estimate <- unname(stats::residuals(fit_all))
  by_name <- cbind(Q2.5 = rev(estimate), Estimate = estimate)
  expect_identical(
    rt_screen(d$rt, rule_residual(shaped(by_name)))$.keep,
    abs(z_on(estimate)) <= 2.5
  )
  # a matrix is not a vector of values either
  expect_error(
    rule_residual(scale(stats::residuals(fit_all)), source = "s"),
    "'x' has dimensions (800 x 1)",
    fixed = TRUE
  )
})

test_that("only a Gaussian model is standardised", {
  gamma_fit <- stats::glm(rt ~ condition + id, family = stats::Gamma, data = d)
  expect_error(
    rule_residual(gamma_fit),
    paste0(
      "rule_residual() standardises the residuals of Gaussian models only, ",
      "and this model's family is Gamma. Pass the values you want screened ",
      "as a vector, with 'source'."
    ),
    fixed = TRUE
  )

  local_s3_method(
    "residuals", "fake_familyless",
    function(object, ...) object$r,
    package = "stats"
  )
  familyless <- structure(
    list(r = stats::residuals(fit_all)),
    class = "fake_familyless"
  )
  expect_error(
    rule_residual(familyless),
    paste0(
      "rule_residual() cannot tell the family of a model of class ",
      "fake_familyless. Pass residuals(x) as a vector, with 'source'."
    ),
    fixed = TRUE
  )

  # a Gaussian family is accepted whatever its link
  log_link <- stats::glm(
    rt ~ condition + id,
    family = stats::gaussian("log"), data = d
  )
  expect_identical(
    rt_screen(d$rt, rule_residual(log_link))$.keep,
    abs(z_on(stats::residuals(log_link))) <= 2.5
  )
})

test_that("'source' and 'standardised' are refused with a model", {
  msg <- "'source' and 'standardised' describe a vector of values."
  expect_error(rule_residual(fit_all, source = "s"), msg, fixed = TRUE)
  expect_error(rule_residual(fit_all, standardised = TRUE), msg, fixed = TRUE)
})

# --- values declared standardised --------------------------------------------

test_that("values declared standardised are screened as given", {
  # one point with high leverage: its residual is small against the others and
  # large against its own standard error
  x <- c(seq(0, 1.9, by = 0.1), 6)
  y <- 2 + 0.5 * x + rep(c(0.2, -0.2, 0.1, -0.1), length.out = 21)
  y[21] <- y[21] + 0.9
  fit <- stats::lm(y ~ x)
  leverage_adjusted <- unname(stats::rstandard(fit))
  rt <- rep(0.5, 21)

  as_given <- rule_residual(
    leverage_adjusted, 2.5,
    source = "s", standardised = TRUE
  )
  scr <- rt_screen(rt, as_given)
  expect_identical(scr$.keep, abs(leverage_adjusted) <= 2.5)
  expect_identical(which(!scr$.keep), 21L)
  expect_true(all(rt_screen(rt, rule_residual(fit))$.keep))
  # the same values standardised once more decide otherwise as well
  again <- rule_residual(leverage_adjusted, 2.5, source = "s")
  expect_true(all(rt_screen(rt, again)$.keep))

  phrase <- attr(as_given, "phrase")
  expect_identical(
    phrase, "a criterion of 2.5 on s, supplied for 21 trials and used as given"
  )
  expect_no_match(phrase, "standard deviation")
  expect_identical(as_given$label, "residual(2.5, as given)")
})

test_that("a declaration of standard deviation units is checked", {
  log_resid <- unname(stats::residuals(fit_all))
  ms_resid <- unname(stats::residuals(
    stats::lm(I(rt * 1000) ~ condition + id, data = d)
  ))
  s_resid <- ms_resid / 1000
  robust <- (s_resid - stats::median(s_resid)) / stats::mad(s_resid)
  as_given <- function(v) rule_residual(v, source = "s", standardised = TRUE)

  said <- function(v) {
    paste0(
      "their standard deviation is ", format(signif(stats::sd(v), 2)),
      " and their median absolute deviation ",
      format(signif(stats::mad(v), 2)), ". Leave 'standardised' at FALSE"
    )
  }
  expect_error(as_given(log_resid), said(log_resid), fixed = TRUE)
  expect_error(as_given(ms_resid), said(ms_resid), fixed = TRUE)

  expect_s3_class(as_given(stats::rstandard(fit_all)), "rtprep_rule_residual")
  # a robust z of skewed values: the standard deviation is off, the median
  # absolute deviation is 1
  expect_gt(stats::sd(robust), 3 / 2)
  expect_s3_class(as_given(robust), "rtprep_rule_residual")

  # just inside the band, and outside it on either side
  unit <- seq(-1, 1, length.out = 41)
  unit <- unit / stats::sd(unit)
  expect_s3_class(as_given(unit * 3 / 2 * 0.999), "rtprep_rule_residual")
  expect_error(as_given(unit * 3), "Leave 'standardised' at FALSE")
  expect_error(as_given(unit / 3), "Leave 'standardised' at FALSE")

  # the band is [2/3, 3/2] for the standard deviation or the median absolute
  # deviation: a scale of 1.7, or of 0.6, is outside both statistics
  normal <- stats::qnorm(stats::ppoints(401))
  normal <- normal / stats::mad(normal)
  for (scale in c(0.6, 1.7)) {
    v <- normal * scale
    expect_false(any(c(stats::sd(v), stats::mad(v)) >= 2 / 3 &
      c(stats::sd(v), stats::mad(v)) <= 3 / 2))
    expect_error(as_given(v), "Leave 'standardised' at FALSE")
  }
})

# --- arguments ---------------------------------------------------------------

test_that("'keep' has to match the residuals, and the error names both", {
  n_resid <- length(stats::residuals(fit1))
  expect_error(
    rule_residual(fit1, keep = rep(TRUE, nrow(d))),
    paste0(
      "The model has ", n_resid, " residuals but 'keep' marks ", nrow(d),
      " of ", nrow(d), " trials. They must be the same number."
    ),
    fixed = TRUE
  )
  expect_error(
    rule_residual(
      stats::residuals(fit1),
      keep = rep(TRUE, nrow(d)), source = "s"
    ),
    paste0(
      "'x' has ", n_resid, " values but 'keep' marks ", nrow(d), " of ",
      nrow(d), " trials."
    ),
    fixed = TRUE
  )
  with_na <- keep1
  with_na[3] <- NA
  expect_error(
    rule_residual(fit1, keep = with_na),
    "'keep' must be a logical vector without NA"
  )
  expect_error(
    rule_residual(fit1, keep = which(keep1)),
    "'keep' must be a logical vector without NA"
  )
})

test_that("residuals of a subset without 'keep' stop at the length check", {
  expect_error(
    rt_screen(d$rt, rule_residual(fit1)),
    paste0(
      "Rule 'residual(2.5)' carries 'z' with ", sum(keep1),
      " values, but 'rt' has ", nrow(d), ". They must be the same length. ",
      "Pass 'keep' when the model was fitted to a subset."
    ),
    fixed = TRUE
  )
  # also inside a combination, and for a criterion screened per group
  expect_error(
    rt_screen(d$rt, rule_all(stage1, rule_residual(fit1))),
    "Pass 'keep' when the model was fitted to a subset.",
    fixed = TRUE
  )
  one <- d$id == d$id[1]
  expect_error(
    rt_screen(d$rt[one], rule_residual(fit_all)),
    paste0("with ", nrow(d), " values, but 'rt' has ", sum(one)),
    fixed = TRUE
  )
  # another rule's length error is as it was
  expect_error(
    rt_screen(d$rt, rule_oracle(d$contaminant[one])),
    "They must be the same length.$"
  )
})

test_that("values that cannot be standardised stop the constructor", {
  v <- unname(stats::residuals(fit_all))
  expect_error(
    rule_residual(replace(v, 2, Inf), source = "s"), "infinite"
  )
  expect_error(
    rule_residual(rep(0.3, 20), source = "s"), "standard deviation is zero"
  )
  expect_error(
    rule_residual(c(0.1, 0.4), source = "s"), "at least 3"
  )
  expect_error(
    rule_residual(c(0.1, NA, 0.4, NA), source = "s"), "at least 3"
  )
})

test_that("the arguments are validated where they are typed", {
  v <- unname(stats::residuals(fit_all))
  expect_errors_table(c(
    "rule_residual(v, n_sd = 0, source = 's')" =
      "'n_sd' must be a single positive number\\.",
    "rule_residual(v, n_sd = -1, source = 's')" =
      "'n_sd' must be a single positive number\\.",
    "rule_residual(v, n_sd = NA_real_, source = 's')" =
      "'n_sd' must be a single positive number\\.",
    "rule_residual(v, n_sd = c(2, 3), source = 's')" =
      "'n_sd' must be a single positive number\\.",
    "rule_residual(v, n_sd = Inf, source = 's')" =
      "'n_sd' must be a single positive number\\.",
    "rule_residual(v, source = '')" = "'source' is required for a vector",
    "rule_residual(v, source = c('a', 'b'))" =
      "'source' is required for a vector",
    "rule_residual(v, source = 's', standardised = NA)" =
      "'standardised' must be TRUE or FALSE",
    "rule_residual(v, source = 's', unfitted = 'ignore')" = "should be one of",
    "rule_residual('a')" = "cannot tell the family of a model of class char"
  ))
})

# --- staging -----------------------------------------------------------------

test_that("a model that saw removed trials cannot be staged after them", {
  staged <- rule_then(stage1, rule_residual(fit_all))
  expect_error(
    rt_screen(d$rt, staged),
    paste0(
      "Rule 'residual(2.5)' has residuals for ", sum(!keep1),
      " trials that an earlier stage removed. Fit the model to the trials ",
      "the earlier stages left, or combine the rules with rule_all()."
    ),
    fixed = TRUE
  )

  # the first group in which it happens is named, with its own count
  removed <- tapply(!keep1, d$id, sum)
  first <- names(removed)[removed > 0][1]
  expect_error(
    rt_screen(d$rt, staged, .by = d$id),
    paste0(
      "has residuals for ", removed[[first]], " trial",
      if (removed[[first]] != 1L) "s", " that an earlier stage removed in ",
      "group '", first, "'."
    ),
    fixed = TRUE
  )

  # side by side nothing is claimed about the order, and the decisions are
  # those of the two rules
  z <- z_on(stats::residuals(fit_all))
  beside <- rt_screen(d$rt, rule_all(stage1, rule_residual(fit_all)))
  expect_identical(beside$.keep, keep1 & abs(z) <= 2.5)

  # as the first stage the model saw everything the stage sees
  leading <- rt_screen(d$rt, rule_then(rule_residual(fit_all), stage1))
  expect_identical(leading$.keep, keep1 & abs(z) <= 2.5)
})

test_that("a residual on a trial without a response time stops the screen", {
  rt <- d$rt
  rt[c(5, 9)] <- NA
  expect_error(
    rt_screen(rt, rule_residual(fit_all)),
    paste0(
      "Rule 'residual(2.5)' has residuals for 2 trials whose response time ",
      "or grouping key is missing."
    ),
    fixed = TRUE
  )
  id <- d$id
  id[5] <- NA
  expect_error(
    rt_screen(d$rt, rule_residual(fit_all), .by = id),
    "has residuals for 1 trial whose response time or grouping key"
  )
  # a trial the model did not see may be missing
  keep <- !is.na(rt)
  fit <- stats::lm(log_rt ~ condition + id, data = d[keep, ])
  scr <- rt_screen(rt, rule_residual(fit, keep = keep))
  expect_identical(scr$.reason[c(5, 9)], c("missing", "missing"))
  expect_identical(
    scr$.keep[keep], abs(z_on(stats::residuals(fit))) <= 2.5
  )
})

# --- with the other parts of the package -------------------------------------

test_that("the rule prints what it screens on", {
  out <- paste(
    utils::capture.output(print(rule_residual(fit1, keep = keep1))),
    collapse = " "
  )
  expect_no_match(out, "No description available.")
  expect_match(out, "<rtprep rule> residual(2.5)", fixed = TRUE)
  expect_match(
    out,
    paste0(
      "from a Gaussian model of class lm is more than 2.5 standard ",
      "deviations from the mean residual of the ", sum(keep1),
      " trials it was fitted to. Trials without a residual are excluded."
    ),
    fixed = TRUE
  )
  kept <- paste(
    utils::capture.output(
      print(rule_residual(fit1, keep = keep1, unfitted = "keep"))
    ),
    collapse = " "
  )
  expect_match(
    kept, "Trials without a residual are kept and not screened.",
    fixed = TRUE
  )
})

test_that("the rule object says what was built, and holds no model", {
  rule <- rule_residual(fit1, keep = keep1)
  expect_s3_class(rule, c("rtprep_rule_residual", "rtprep_rule"), exact = TRUE)
  expect_identical(
    names(rule),
    c(
      "z", "in_keep", "n_sd", "unfitted", "standardised", "source",
      "model_class", "model_family", "model_formula", "n_model", "label"
    )
  )
  expect_null(rule$source)
  expect_identical(rule$in_keep, keep1)
  expect_equal(rule$z, z_on(stats::residuals(fit1), keep1))
  expect_identical(rule$model_formula, "log_rt ~ condition + id")
  expect_identical(rule$n_model, sum(keep1))
  expect_false(attr(rule, "estimates"))
  expect_false(attr(rule, "grouped"))
  expect_false(attr(rule, "needs_response"))
  expect_identical(attr(rule, "per_trial"), c("z", "in_keep"))
  expect_false(any(vapply(rule, inherits, NA, what = "lm")))
})

test_that("a rule that carries residuals is refused for participant means", {
  expect_error(
    participant_rt(rule_residual(fit_all), stat = "mean"),
    "'residual(2.5)' carries one value per trial",
    fixed = TRUE
  )
})

test_that("a comparison tells the two residual rules apart by their labels", {
  cmp <- screen_compare(
    d$rt,
    list(
      rule_mad(2.5),
      rule_residual(fit_all),
      rule_residual(
        stats::rstandard(fit_all),
        source = "s", standardised = TRUE
      )
    )
  )
  expect_identical(
    cmp$drops$.rule,
    c("sd(2.5, median, mad)", "residual(2.5)", "residual(2.5, as given)")
  )
})

test_that("the counts per cell carry the two reasons as columns", {
  scr <- rt_screen(d$rt, rule_residual(fit1, keep = keep1), .by = d$id)
  counts <- screen_counts(scr$.keep, scr$.reason, .by = d$id)
  expect_identical(sum(counts$n_not_fitted), sum(!keep1))
  expect_identical(
    sum(counts$n_outliers),
    sum(abs(z_on(stats::residuals(fit1), keep1)) > 2.5, na.rm = TRUE)
  )
})

test_that("a probabilistic policy decides as the threshold does", {
  withr::local_seed(11)
  rule <- rule_residual(fit1, keep = keep1)
  expect_identical(
    rt_screen(d$rt, rule, policy = "probabilistic")$.keep,
    rt_screen(d$rt, rule)$.keep
  )
})

test_that("the worked example of the help page runs to a smaller refit", {
  staged <- rule_then(stage1, rule_residual(fit1, 2.5, keep = keep1))
  scr <- rt_screen(d$rt, staged)
  fits <- screen_fits(d$rt, staged)
  expect_identical(fits$r2_n_seen, sum(keep1))
  refit <- stats::update(fit1, data = d[scr$.keep, ])
  expect_identical(stats::nobs(refit), sum(scr$.keep))
  expect_lt(stats::nobs(refit), stats::nobs(fit1))
})

test_that("a mixed model's scaled residuals give the same decisions", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  fit <- suppressMessages(
    lme4::lmer(log_rt ~ condition + (1 | id), data = d[keep1, ])
  )
  rule <- rule_residual(fit, 2.5, keep = keep1)
  expect_identical(rule$model_class, "lmerMod")
  expect_identical(rule$model_formula, "log_rt ~ condition + (1 | id)")
  scr <- rt_screen(d$rt, rule_then(stage1, rule))

  r <- stats::residuals(fit)
  expect_identical(scr$.keep[keep1], unname(abs(z_on(r)) <= 2.5))
  # lme4 divides by the model's residual standard deviation instead of the
  # standard deviation of the residuals; on these data the nearest residual
  # is 0.005 from the criterion and the two scales differ by less
  scaled <- stats::residuals(fit, scaled = TRUE)
  expect_identical(scr$.keep[keep1], unname(abs(scaled) <= 2.5))
  expect_match(
    text_of(scr),
    "Gaussian model of class lmerMod (log_rt ~ condition + (1 | id))",
    fixed = TRUE
  )
})

test_that("the help page cites the two articles by their DOIs", {
  text <- help_text()
  names(text) <- sub("\\.Rd$", "", names(text))
  expect_true("rule_residual" %in% names(text))
  found <- unlist(regmatches(
    text[["rule_residual"]],
    gregexpr(
      "10\\.[0-9]{4,9}/[^[:space:]{}<>\"\\\\,)]+", text[["rule_residual"]]
    )
  ))
  found <- tolower(unique(sub("[.]$", "", found)))
  # Miller (2023) is the package's stored entry; Baayen and Milin (2010) is
  # cited on this page only and no rule lists it
  expect_setequal(
    found, c(.ref_data$miller2023$doi, "10.21500/20112084.807")
  )
})

test_that("an na.exclude model of the stage-1 survivors works in rule_then()", {
  d2 <- d
  d2$log_rt[!keep1] <- NA
  fit_ex <- stats::lm(
    log_rt ~ condition + id, data = d2, na.action = stats::na.exclude
  )
  expect_identical(unname(is.na(stats::residuals(fit_ex))), !keep1)

  staged <- rt_screen(d$rt, rule_then(stage1, rule_residual(fit_ex, 2.5)))
  with_keep <- rt_screen(
    d$rt, rule_then(stage1, rule_residual(fit1, 2.5, keep = keep1))
  )
  expect_identical(staged$.keep, with_keep$.keep)
  expect_identical(staged$.reason, with_keep$.reason)
})

test_that("residuals for trials an earlier stage removed are still refused", {
  d2 <- d
  d2$log_rt[1] <- NA
  fit_one <- stats::lm(
    log_rt ~ condition + id, data = d2, na.action = stats::na.exclude
  )
  expect_error(
    rt_screen(d$rt, rule_then(stage1, rule_residual(fit_one, 2.5))),
    "earlier stage removed"
  )
})
