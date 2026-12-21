# plan_residual(): a residual stage written down before the model exists. It
# describes and cannot screen, so what the tests pin is the wording it
# produces, typed here, and every place that must refuse it.

formula_text <- "log_rt ~ condition + (1 | id)"
plan_groups <- c("participant", "condition")

test_that("the phrase forms are the report's less the count and class", {
  model <- plan_residual(formula_text)
  expect_identical(
    attr(model, "phrase"),
    paste0(
      "a criterion of 2.5 standard deviations on the residuals of a ",
      "Gaussian model (", formula_text, "), standardised with one mean and ",
      "one standard deviation over all its residuals, not within groups"
    )
  )
  # a formula object gives the same text as its string
  expect_identical(
    attr(plan_residual(log_rt ~ condition + (1 | id)), "phrase"),
    attr(model, "phrase")
  )
  bare <- plan_residual()
  expect_identical(
    attr(bare, "phrase"),
    paste0(
      "a criterion of 2.5 standard deviations on the residuals of a ",
      "Gaussian model, standardised with one mean and one standard ",
      "deviation over all its residuals, not within groups"
    )
  )
  values <- plan_residual(
    source = "deviance residuals of a Gamma model", n_sd = 3
  )
  expect_identical(
    attr(values, "phrase"),
    paste0(
      "a criterion of 3 standard deviations on deviance residuals of a ",
      "Gamma model, standardised with one mean and one standard deviation ",
      "over all of them, not within groups"
    )
  )
  given <- plan_residual(
    source = "leverage-adjusted standardised residuals", standardised = TRUE
  )
  expect_identical(
    attr(given, "phrase"),
    paste0(
      "a criterion of 2.5 on leverage-adjusted standardised residuals, ",
      "used as given"
    )
  )
  expect_identical(model$label, "residual(2.5), planned")
  expect_identical(given$label, "residual(2.5, as given), planned")
  expect_s3_class(model, "rtprep_rule_residual_plan")
  expect_s3_class(model, "rtprep_rule")
  expect_null(attr(model, "references"))
  expect_length(attr(model, "per_trial"), 0L)
})

test_that("a planned stage says what is known and nothing from data", {
  after_cutoff <- rule_then(rule_cutoff(0.3, 3), plan_residual(formula_text))
  txt <- report_screening(after_cutoff, groups = plan_groups)$text
  expect_match(
    txt,
    paste0(
      "Response times will be screened in two stages: absolute cutoffs at ",
      "0.3 and 3 seconds, then a criterion of 2.5 standard deviations on the ",
      "residuals of a Gaussian model (", formula_text, "), standardised with ",
      "one mean and one standard deviation over all its residuals, not ",
      "within groups. The model will be fitted to trials the first stage ",
      "leaves; a trial without a residual will be excluded."
    ),
    fixed = TRUE
  )
  expect_no_match(txt, "each stage estimated on the trials")
  expect_no_match(txt, "computed separately")
  expect_match(txt, "The first stage's criterion will not read accuracy.",
    fixed = TRUE
  )
  expect_match(
    txt,
    paste0(
      "The first stage's criterion is described by Ratcliff (1993) and ",
      "Ulrich and Miller (1994)."
    ),
    fixed = TRUE
  )
  expect_no_match(txt, "\\b(were|was|flagged|left|removed|did)\\b", perl = TRUE)
  expect_no_match(txt, "Baayen|refit|inspect")
  # no digit that the author or the rule did not type
  numbers <- gsub("\\(1 \\| id\\)|0\\.3|2\\.5|\\b3\\b|1993|1994", "", txt)
  expect_no_match(numbers, "[0-9]")

  after_mad <- rule_then(rule_mad(3), plan_residual(formula_text))
  mad_txt <- report_screening(after_mad, groups = plan_groups)$text
  expect_match(
    mad_txt,
    paste0(
      "The first stage's criterion will be computed separately within each ",
      "combination of participant and condition."
    ),
    fixed = TRUE
  )
  expect_no_match(mad_txt, "not within groups, computed separately")
  expect_no_match(mad_txt, "cells\\)")
  expect_match(
    mad_txt, "is described by Leys et al. (2013) and Miller (1991).",
    fixed = TRUE
  )
  expect_identical(
    report_screening(
      after_mad,
      groups = plan_groups, citations = "pandoc"
    )$references,
    c("leys2013", "miller1991")
  )
})

test_that("the clause about the trials follows unfitted and the route", {
  keep <- rule_then(rule_cutoff(0.3, 3), plan_residual(unfitted = "keep"))
  expect_match(
    report_screening(keep)$text,
    paste0(
      "The model will be fitted to trials the first stage leaves; a trial ",
      "without a residual will be kept without being screened by this ",
      "criterion."
    ),
    fixed = TRUE
  )
  alone <- report_screening(plan_residual(formula_text), groups = "participant")
  expect_match(alone$text, "A trial without a residual will be excluded.",
    fixed = TRUE
  )
  expect_no_match(alone$text, "fitted to trials")
  expect_no_match(alone$text, "computed separately|read accuracy|described by")
  expect_identical(alone$references, character())
  later <- rule_then(rule_cutoff(0.3), rule_mad(3), plan_residual())
  expect_match(
    report_screening(later)$text,
    "The model will be fitted to trials the earlier stages leave;",
    fixed = TRUE
  )
  values <- rule_then(
    rule_cutoff(0.3, 3), plan_residual(source = "my residuals")
  )
  expect_match(
    report_screening(values)$text,
    paste0(
      "The values will be supplied for trials the first stage leaves; a ",
      "trial without a value will be excluded."
    ),
    fixed = TRUE
  )
  expect_match(
    report_screening(
      plan_residual(source = "my residuals", unfitted = "keep")
    )$text,
    "A trial without a value will be kept without being screened",
    fixed = TRUE
  )
})

test_that("the clause about the trials of a plan survives a short paragraph", {
  rule <- rule_then(rule_cutoff(0.3, 3), plan_residual(formula_text))
  short <- report_screening(rule, groups = plan_groups, max_words = 20L)
  expect_match(short$text, "a trial without a residual will be excluded",
    fixed = TRUE
  )
  expect_match(short$text, "will be screened in two stages", fixed = TRUE)
})

test_that("the stage composes with other rules and is reported beside them", {
  mixed <- rule_all(rule_mad(3), plan_residual(formula_text))
  txt <- report_screening(mixed, groups = plan_groups)$text
  expect_match(
    txt,
    paste0(
      "Apart from the criterion on residuals, the criterion will be ",
      "computed separately within each combination of participant and ",
      "condition."
    ),
    fixed = TRUE
  )
  expect_match(
    txt,
    paste0(
      "Apart from the criterion on residuals, the criterion will not read ",
      "accuracy."
    ),
    fixed = TRUE
  )
  on_values <- rule_all(
    rule_mad(3), plan_residual(source = "supplied scores", standardised = TRUE)
  )
  expect_match(
    report_screening(on_values, groups = plan_groups)$text,
    "Apart from the criterion on the supplied values, the criterion will",
    fixed = TRUE
  )
})

test_that("a planned stage cannot screen, and says so wherever a rule runs", {
  plan <- plan_residual(formula_text)
  staged <- rule_then(rule_cutoff(0.3, 3), plan)
  d <- rt_example
  message <- "describes a model that does not exist yet and cannot screen"
  expect_error(rt_screen(d$rt, plan), message)
  expect_error(rt_screen(d$rt, staged, .by = d$id), message)
  expect_error(rt_keep(d$rt, plan), message)
  expect_error(screen_fits(d$rt, plan), message)
  expect_error(screen_compare(d$rt, list(a = rule_mad(3), b = plan)), message)
  expect_error(participant_rt(plan, stat = "mean"), message)
  expect_error(participant_rt(staged, stat = "mean"), message)
  scr <- rt_screen(d$rt, rule_mad(3), .by = d$id)
  expect_error(report_screening(scr, rule = plan), message)
  frame <- as.data.frame(scr)
  expect_error(report_screening(frame, plan), message)
  # the rule still prints and can be described
  expect_output(print(plan), "residual(2.5), planned", fixed = TRUE)
})

test_that("the arguments of plan_residual() are checked", {
  expect_error(
    plan_residual("a ~ b", source = "scores"), "Give one of them"
  )
  expect_error(
    plan_residual(standardised = TRUE), "needs 'source'"
  )
  expect_error(plan_residual(formula = 3), "formula or a single non-empty")
  expect_error(plan_residual(formula = c("a ~ b", "c ~ d")), "single non-empty")
  expect_error(plan_residual(formula = ""), "single non-empty")
  expect_error(plan_residual(source = ""), "'source' must be")
  expect_error(plan_residual(source = c("a", "b")), "'source' must be")
  expect_error(plan_residual(n_sd = 0), "'n_sd' must be a single positive")
  expect_error(plan_residual(n_sd = c(2, 3)), "'n_sd' must be")
  expect_error(plan_residual(unfitted = "maybe"), "should be one of")
  expect_error(plan_residual(standardised = NA), "standardised")
})

test_that("a rule built from data is refused and names plan_residual()", {
  d <- rt_example
  d$log_rt <- log(d$rt)
  residual <- rule_residual(stats::lm(log_rt ~ condition, d))
  expect_error(report_screening(residual), "plan_residual()", fixed = TRUE)
  expect_error(
    report_screening(rule_all(rule_mad(3), residual)), "plan_residual()",
    fixed = TRUE
  )
  expect_error(
    report_screening(rule_then(rule_cutoff(0.3, 3), residual)),
    "plan_residual()",
    fixed = TRUE
  )
})

test_that("a plan's report is documented to carry the rule it describes", {
  rep <- report_screening(plan_residual(formula_text), groups = "participant")
  expect_identical(rep$rule_label, "residual(2.5), planned")
  expect_identical(rep$tense, "future")
  expect_true(inherits(rep$rule, "rtprep_rule_residual_plan"))
})

test_that("the description of a planned rule on values used as given reads as a clause", {
  planned <- plan_residual(source = "z values", standardised = TRUE)
  expect_identical(
    attr(planned, "description"),
    paste0(
      "Exclude trials whose value is more than 2.5 from zero, on z values, ",
      "used as given. Trials without a value are excluded."
    )
  )
})
