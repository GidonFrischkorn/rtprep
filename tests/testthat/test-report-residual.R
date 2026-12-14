# A residual stage in the paragraph of a plan and of a screen: what the
# paragraph says of it and of the criteria beside it, counted against tallies
# made here from the residuals with mean(), sd() and table().

d <- rt_example
d$log_rt <- log(d$rt)
by <- list(participant = d$id, condition = d$condition)
groups <- c("participant", "condition")
stage1 <- rule_cutoff(0.3, 3)
keep1 <- d$rt >= 0.3 & d$rt <= 3
fit1 <- stats::lm(log_rt ~ condition + id, data = d[keep1, ])
n_fitted <- sum(keep1)

# outliers by hand: standardised over all residuals, beyond 2.5
z1 <- as.numeric(scale(stats::residuals(fit1)))
n_outliers <- sum(abs(z1) > 2.5)
n_fast <- sum(d$rt < 0.3)

cond_of_scr <- function(scr) report_screening(scr, groups = groups)

# the standardised residual of every trial, 0 where the model had none, so
# that the hand tally can pick the outliers among the fitted
z_easy_full <- function(z, easy) {
  full <- rep(0, length(easy))
  full[easy] <- z
  full
}

participants_table <- function(scr) {
  screen_participants(
    d$id,
    list(participant_lost(0.05), participant_accuracy(0.85, trials = "kept")),
    response = d$response, keep = scr$.keep
  )
}

test_that("the combined paragraph of a screen with a residual stage counts", {
  rule <- rule_then(stage1, rule_residual(fit1, 2.5, keep = keep1))
  scr <- rt_screen(d$rt, rule, .by = by)
  tab <- participants_table(scr)
  rep <- report_screening(
    scr,
    groups = groups, id = "participant", participants = tab,
    table_by = "condition"
  )
  txt <- rep$text
  expect_match(txt, "^The data comprised 4 participants and 800 trials. ")
  expect_match(
    txt,
    paste0(
      "then a criterion of 2.5 standard deviations on the residuals of a ",
      "Gaussian model of class lm (log_rt ~ condition + id) fitted to ",
      n_fitted, " trials, standardised with one mean and one standard ",
      "deviation over all its residuals, not within groups. The first ",
      "stage flagged ", n_fast, " of the 800 trials it saw and the second ",
      "stage flagged ", n_outliers, " of the ", n_fitted, " trials it saw. ",
      "The model was fitted to all ", n_fitted, " trials the first stage ",
      "left. This removed ", n_fast + n_outliers, " of the 800 trials"
    ),
    fixed = TRUE
  )
  expect_match(
    txt, paste0("Of the 800 trials, ", 800 - n_fast - n_outliers, " remained."),
    fixed = TRUE
  )
  expect_no_match(txt, "each stage estimated on the trials")
  expect_no_match(txt, "refit|Baayen|inspected")
  # the final numbers come from the screen's own decisions
  kept_ids <- tab$id[tab$.keep]
  final_by_hand <- sum(scr$.keep & d$id %in% kept_ids)
  expect_match(
    txt,
    paste0(
      "The final sample comprised ", length(kept_ids), " participant",
      if (length(kept_ids) != 1L) "s", " and ", final_by_hand, " trials."
    ),
    fixed = TRUE
  )
  # the table adds up to the paragraph
  expect_identical(sum(rep$table$n_outliers), n_outliers)
  expect_identical(sum(rep$table$n_too_fast), n_fast)
  expect_identical(sum(rep$table$n_trials), 800L)
  expect_false(
    any(grepl("n_residual|n_no_residual|n_not_fitted", names(rep$table)))
  )
})

test_that("a trial without a residual is counted once, where unfitted says", {
  easy <- d$condition == "easy"
  fit_easy <- stats::lm(log_rt ~ id, data = d[easy, ])
  z_easy <- as.numeric(scale(stats::residuals(fit_easy)))
  n_out <- sum(abs(z_easy) > 2.5)
  n_none <- sum(!easy)
  # the participants' kept trials by hand, for both ways of treating the 400
  expect_identical(n_none, 400L)
  tallies <- function(unfitted) {
    rule <- rule_residual(fit_easy, 2.5, keep = easy, unfitted = unfitted)
    scr <- rt_screen(d$rt, rule, .by = by)
    tab <- screen_participants(d$id, participant_lost(0.9), keep = scr$.keep)
    rep <- report_screening(
      scr,
      groups = groups, id = "participant", participants = tab,
      table_by = "condition"
    )
    list(scr = scr, tab = tab, rep = rep)
  }
  dropped <- tallies("drop")
  expect_match(
    dropped$rep$text,
    paste0(
      "The model was fitted to 400 of the 800 trials; the other 400 had no ",
      "residual and were excluded."
    ),
    fixed = TRUE
  )
  expect_identical(dropped$rep$n_excluded, n_out + n_none)
  expect_identical(as.integer(dropped$rep$reasons[["not_fitted"]]), n_none)
  expect_identical(sum(dropped$rep$table$n_not_fitted), n_none)
  expect_identical(sum(dropped$rep$table$n_outliers), n_out)
  # the unfitted trials are not in the final N
  kept_ids <- dropped$tab$id[dropped$tab$.keep]
  expect_identical(
    dropped$rep$final$n_trials,
    sum(easy & abs(z_easy_full(z_easy, easy)) <= 2.5 & d$id %in% kept_ids)
  )
  kept <- tallies("keep")
  expect_match(
    kept$rep$text,
    paste0(
      "the other 400 had no residual and were kept without being screened ",
      "by this criterion."
    ),
    fixed = TRUE
  )
  expect_identical(kept$rep$n_excluded, n_out)
  expect_false("not_fitted" %in% names(kept$rep$reasons))
  expect_false("n_not_fitted" %in% names(kept$rep$table))
  kept_ids <- kept$tab$id[kept$tab$.keep]
  expect_identical(
    kept$rep$final$n_trials,
    sum((!easy | abs(z_easy_full(z_easy, easy)) <= 2.5) & d$id %in% kept_ids)
  )
  # the clause about the trials survives a short paragraph where a trial had
  # none, and goes with the per-stage counts where every trial had one
  for (x in list(dropped, kept)) {
    short <- report_screening(
      x$scr,
      groups = groups, id = "participant", participants = x$tab,
      max_words = 30L
    )
    expect_match(short$text, "had no residual", fixed = TRUE)
  }
  staged <- rt_screen(
    d$rt, rule_then(stage1, rule_residual(fit1, 2.5, keep = keep1)),
    .by = by
  )
  full <- report_screening(staged, groups = groups)
  short <- report_screening(staged, groups = groups, max_words = 30L)
  expect_match(full$text, "The model was fitted to all", fixed = TRUE)
  expect_no_match(short$text, "The model was fitted to all")
  expect_no_match(short$text, "stage flagged")
})

test_that("no source is named for a residual criterion in either form", {
  rule <- rule_then(stage1, rule_residual(fit1, 2.5, keep = keep1))
  scr <- rt_screen(d$rt, rule, .by = by)
  for (style in c("text", "pandoc")) {
    rep <- report_screening(scr, groups = groups, citations = style)
    expect_no_match(rep$text, "Baayen")
    expect_no_match(rep$text, "baayen")
    expect_setequal(rep$references, c("ratcliff1993", "ulrich1994"))
    bib <- paste(as.character(utils::toBibtex(rep)), collapse = "\n")
    expect_no_match(bib, "Baayen")
  }
  alone <- report_screening(
    rt_screen(d$rt, rule_residual(fit1, keep = keep1), .by = by),
    groups = groups, citations = "pandoc"
  )
  expect_identical(alone$references, character())
  expect_length(utils::toBibtex(alone), 0L)
  expect_no_match(alone$text, "described by")
})

test_that("beside a residual stage three sentences speak for the others", {
  km <- rt_keep(d$rt, rule_mad(3), .by = by, quiet = TRUE)
  fit_m <- stats::lm(log_rt ~ condition + id, data = d[km, ])
  staged <- rule_then(rule_mad(3), rule_residual(fit_m, 2.5, keep = km))
  txt <- report_screening(
    rt_screen(d$rt, staged, .by = by),
    groups = groups
  )$text
  expect_no_match(txt, "not within groups, computed separately")
  expect_match(
    txt,
    paste0(
      "The first stage's criterion was computed separately within each ",
      "combination of participant and condition (8 cells)."
    ),
    fixed = TRUE
  )
  expect_match(txt, "The first stage's criterion did not read accuracy.",
    fixed = TRUE
  )
  expect_match(
    txt,
    paste0(
      "The first stage's criterion is described by Leys et al. (2013) and ",
      "Miller (1991)."
    ),
    fixed = TRUE
  )
  expect_no_match(txt, "error trials passed")
  parallel <- rule_all(rule_mad(3), rule_residual(
    stats::lm(log_rt ~ condition, data = d), 2.5
  ))
  all_txt <- report_screening(
    rt_screen(d$rt, parallel, .by = by),
    groups = groups
  )$text
  expect_no_match(all_txt, "flagged it, computed separately")
  expect_match(
    all_txt,
    paste0(
      "Apart from the criterion on residuals, the criterion was computed ",
      "separately within each combination of participant and condition ",
      "(8 cells)."
    ),
    fixed = TRUE
  )
  expect_match(
    all_txt,
    paste0(
      "Apart from the criterion on residuals, the criterion did not read ",
      "accuracy."
    ),
    fixed = TRUE
  )
  expect_match(
    all_txt,
    "Apart from the criterion on residuals, the criterion is described by",
    fixed = TRUE
  )
  # a residual screen alone has none of the three
  alone <- report_screening(
    rt_screen(d$rt, rule_residual(stats::lm(log_rt ~ condition, d)), .by = by),
    groups = groups
  )$text
  expect_no_match(alone, "computed separately|read accuracy|described by")
  # two criteria beside it agree in number
  two_stages <- rule_then(rule_mad(3), rule_cutoff(0.2))
  km2 <- rt_keep(d$rt, two_stages, .by = by, quiet = TRUE)
  three <- rule_then(
    two_stages$rules[[1]], two_stages$rules[[2]],
    rule_residual(stats::lm(log_rt ~ condition, data = d[km2, ]), keep = km2)
  )
  three_txt <- suppressWarnings(report_screening(
    rt_screen(d$rt, three, .by = by),
    groups = groups
  ))$text
  expect_match(three_txt, "The first stage's criterion was computed separately",
    fixed = TRUE
  )
  expect_match(
    three_txt,
    "The criteria of the first and second stages did not read accuracy.",
    fixed = TRUE
  )
  # the vector route names its values
  vec <- rule_all(rule_mad(3), rule_residual(
    stats::residuals(stats::lm(log_rt ~ condition, d)), 2.5,
    source = "residuals of a Gamma model"
  ))
  expect_match(
    report_screening(rt_screen(d$rt, vec, .by = by), groups = groups)$text,
    "Apart from the criterion on the supplied values, the criterion",
    fixed = TRUE
  )
})

test_that("texts that exist without a residual stage are as they were", {
  d <- rt_example
  scr <- rt_screen(
    d$rt, rule_all(rule_mad(2.5), rule_oracle(d$contaminant)),
    .by = list(participant = d$id)
  )
  expect_identical(
    report_screening(scr, groups = "participant")$text,
    paste0(
      "Response times were screened with a criterion of 2.5 median absolute ",
      "deviations around the median; or perfect exclusion of the 60 trials ",
      "labelled as contaminants, which requires ground truth and so is ",
      "available for simulated data only, a trial being excluded when ",
      "either of them flagged it, computed separately within each ",
      "participant cell (4 cells). This removed 128 of the 800 trials it ",
      "screened (16.0%), between 13% and 22% per cell. Of the exclusions, ",
      "88 were slow trials and 40 were trials flagged as contaminants. The ",
      "criteria did not read accuracy, so error trials passed through the ",
      "screen on their response times alone. The criteria are described by ",
      "Leys et al. (2013) and Miller (1991)."
    )
  )
})

test_that("a data frame report notes what it cannot count of a residual", {
  rule <- rule_residual(fit1, 2.5, keep = keep1, unfitted = "keep")
  scr <- rt_screen(d$rt, rule, .by = by)
  frame <- as.data.frame(scr)
  frame$participant <- d$id
  frame$condition <- d$condition
  rep <- report_screening(frame, rule, groups = groups, id = "participant")
  expect_match(
    paste(rep$notes, collapse = " "), "without a residual is not available",
    fixed = TRUE
  )
  expect_match(rep$text, "The data comprised 4 participants and 800 trials.",
    fixed = TRUE
  )
})
