# report_screening() for a rule alone, and the citation syntax. A plan is
# written before the data exist, so what it must not contain matters as much as
# what it says: no number that is not a parameter of the rule, and no verb from
# the past-tense template.

plan_groups <- c("participant", "condition")

# the digits a rule's own wording may carry: those of its label and of the
# phrases of its components
rule_digits <- function(rule) {
  parts <- c(rule$label, attr(rule, "phrase"))
  for (r in rule$rules) parts <- c(parts, rule_digits(r))
  unlist(regmatches(parts, gregexpr("[0-9]", parts)))
}

# the plan text split after the sentences about the rule itself, which start
# with "Response times will be screened" and end before the sentence about
# missing data
plan_tail <- function(text) {
  sub("^.*?(Trials with a missing)", "\\1", text, perl = TRUE)
}

past_template <- "\\b(were|was|flagged|left|removed|did|passed)\\b"

test_that("a plan from a rule says only what the rule says, in the future", {
  for (nm in names(.engine_roster())) {
    rule <- .engine_roster()[[nm]]$rule
    text <- report_screening(
      rule,
      groups = plan_groups, table_by = "condition", citations = "pandoc"
    )$text
    info <- paste(nm, text)
    expect_no_match(text, past_template, perl = TRUE, info = info)
    expect_match(
      text, "^(Response times will be screened|No screening rule will be)",
      info = info
    )
    if (!inherits(rule, "rtprep_rule_none")) {
      # no digit after the rule's own sentences, once the keys that carry a
      # year are set aside, and none in them that the rule does not carry
      tail <- gsub("@[A-Za-z0-9]+", "", plan_tail(text))
      expect_no_match(tail, "[0-9]", info = info)
      head <- sub(" Trials with a missing.*$", "", text)
      head <- gsub("@[A-Za-z0-9]+", "", head)
      digits <- unlist(regmatches(head, gregexpr("[0-9]", head)))
      expect_true(all(digits %in% rule_digits(rule)), info = info)
    }
  }
})

test_that("a plan for combinations is worded for the future in every part", {
  groups <- plan_groups
  all_rule <- rule_all(rule_mad(2.5), rule_cutoff(0.2))
  any_rule <- rule_any(rule_mad(2.5), rule_sd(3))
  then_rule <- rule_then(rule_cutoff(0.2), rule_mad(3))
  expect_match(
    report_screening(all_rule, groups = groups)$text,
    "a trial being excluded when either of them flags it",
    fixed = TRUE
  )
  expect_match(
    report_screening(any_rule, groups = groups)$text,
    "a trial being excluded only when both of them flag it",
    fixed = TRUE
  )
  expect_match(
    report_screening(then_rule, groups = groups)$text,
    paste0(
      "with every criterion that is estimated computed on the trials the ",
      "previous stages leave"
    ),
    fixed = TRUE
  )
  for (rule in list(all_rule, any_rule, then_rule)) {
    expect_no_match(
      report_screening(rule, groups = groups)$text, past_template,
      perl = TRUE
    )
  }
})

test_that("a plan states what will be reported and the missing data", {
  rule <- rule_mad(2.5)
  bare <- report_screening(rule)$text
  expect_match(
    bare, "The number and percentage of excluded trials will be reported.",
    fixed = TRUE
  )
  expect_match(
    bare,
    paste0(
      "Trials with a missing response time will be excluded before ",
      "screening rather than by the criterion."
    ),
    fixed = TRUE
  )
  with_by <- report_screening(
    rule,
    groups = plan_groups, table_by = "condition"
  )
  expect_match(
    with_by$text,
    paste0(
      "The number and percentage of excluded trials will be reported per ",
      "condition."
    ),
    fixed = TRUE
  )
  expect_match(with_by$text, "missing response time or grouping key",
    fixed = TRUE
  )
  expect_match(
    report_screening(rule_ewma(), groups = plan_groups)$text,
    "Trials with a missing response time, grouping key, or response will be",
    fixed = TRUE
  )
  expect_match(
    report_screening(rule_ewma())$text,
    "Trials with a missing response time or response will be",
    fixed = TRUE
  )
  both <- report_screening(rule, groups = plan_groups, table_by = plan_groups)
  expect_match(both$text, "reported per participant and condition.",
    fixed = TRUE
  )
  # nothing is promised about a range, and a plan has no counts to tabulate
  expect_no_match(with_by$text, "range|between|across")
  expect_null(with_by$n_trials)
  expect_identical(with_by$tense, "future")
  expect_error(as.data.frame(with_by), "no elements to tabulate")
  expect_s3_class(with_by, "rtprep_report")
  expect_identical(as.character(with_by), with_by$text)
})

test_that("a plan says where a criterion is computed, or notes it cannot", {
  rule <- rule_mad(2.5)
  named <- report_screening(rule, groups = plan_groups)
  expect_match(
    named$text,
    paste0(
      ", computed separately within each combination of participant and ",
      "condition."
    ),
    fixed = TRUE
  )
  expect_no_match(named$text, "[0-9]+ cells?")
  one <- report_screening(rule, groups = "participant")$text
  expect_match(one, "computed separately within each participant cell.",
    fixed = TRUE
  )
  unnamed <- report_screening(rule)
  expect_no_match(unnamed$text, "computed separately")
  expect_match(unnamed$notes, "name the groups with 'groups'", fixed = TRUE)
  # a rule that estimates nothing needs no groups and no note
  cutoff <- report_screening(rule_cutoff(0.2))
  expect_identical(cutoff$notes, character())
  expect_no_match(cutoff$text, "computed separately")
  hier <- report_screening(
    rule_hierarchical(2.5, n0 = 20),
    groups = "participant"
  )
  expect_match(hier$text, "estimated across all participant cells together",
    fixed = TRUE
  )
  expect_identical(
    report_screening(rule_none())$text,
    "No screening rule will be applied to the response times."
  )
})

test_that("a plan refuses a rule that was built from data", {
  d <- rt_example
  d$log_rt <- log(d$rt)
  fit <- stats::lm(log_rt ~ condition, d)
  residual <- rule_residual(fit)
  expect_error(report_screening(residual), "plan_residual()", fixed = TRUE)
  expect_error(
    report_screening(rule_then(rule_cutoff(0.3, 3), rule_residual(
      fit,
      keep = d$rt >= 0.3 & d$rt <= 3 | TRUE
    ))),
    "built from data"
  )
  oracle <- rule_oracle(d$contaminant)
  expect_error(report_screening(oracle), "built from data")
  expect_error(
    report_screening(rule_all(rule_mad(2.5), oracle)), "built from data"
  )
  perfect <- rule_custom(
    "perfect", function(rt, labels) !labels,
    labels = rep(FALSE, nrow(d)), per_trial = "labels", phrase = "a stand-in"
  )
  expect_error(report_screening(perfect), "built from data")
  # a custom rule with no values per trial goes through
  expect_match(
    report_screening(rule_custom(
      "own",
      fun = function(rt) rep(TRUE, length(rt)),
      phrase = "a rule of my own"
    ))$text,
    "will be screened with a rule of my own",
    fixed = TRUE
  )
})

test_that("a custom rule's phrase and references appear in both tenses", {
  ref <- utils::bibentry(
    "Article",
    key = "doe2020", author = utils::person("Jane", "Doe"),
    title = "A criterion", journal = "Journal", year = "2020"
  )
  own <- rule_custom(
    "own",
    fun = function(rt) rep(TRUE, length(rt)),
    phrase = "a criterion of my own, in this form", references = ref,
    estimates = FALSE
  )
  plan <- report_screening(own)
  expect_match(
    plan$text, "will be screened with a criterion of my own, in this form",
    fixed = TRUE
  )
  expect_match(plan$text, "Doe (2020)", fixed = TRUE)
  expect_identical(plan$references, "doe2020")
  scr <- rt_screen(rt_example$rt, own)
  past <- report_screening(scr)
  expect_match(
    past$text, "were screened with a criterion of my own, in this form",
    fixed = TRUE
  )
  expect_match(past$text, "Doe (2020)", fixed = TRUE)
  piped <- report_screening(own, citations = "pandoc")
  expect_match(piped$text, "described by @doe2020.", fixed = TRUE)
})

test_that("pandoc keys are the bibliography's keys, one to one", {
  rule <- rule_all(rule_mad(2.5), rule_cutoff(0.2))
  keyed <- report_screening(rule, groups = plan_groups, citations = "pandoc")
  in_text <- unlist(regmatches(
    keyed$text, gregexpr("(?<=@)[A-Za-z0-9]+", keyed$text, perl = TRUE)
  ))
  bib <- paste(as.character(utils::toBibtex(keyed)), collapse = "\n")
  in_bib <- unlist(regmatches(
    bib, gregexpr("(?<=@Article\\{)[A-Za-z0-9]+", bib, perl = TRUE)
  ))
  expect_setequal(in_text, keyed$references)
  expect_setequal(in_bib, keyed$references)
  expect_length(in_text, 4L)
  expect_match(
    keyed$text,
    "described by @leys2013, @miller1991, @ratcliff1993, and @ulrich1994.",
    fixed = TRUE
  )
  prose <- report_screening(rule, groups = plan_groups)
  expect_no_match(prose$text, "@")
  # the screen takes the same argument
  scr <- rt_screen(rt_example$rt, rule, .by = rt_example$id)
  keyed_screen <- report_screening(
    scr,
    groups = "participant", citations = "pandoc"
  )
  expect_setequal(keyed_screen$references, keyed$references)
  expect_match(keyed_screen$text, "@leys2013", fixed = TRUE)
})

test_that("the pandoc text differs from the prose text in the sources only", {
  rule <- rule_all(rule_mad(2.5), rule_cutoff(0.2))
  scr <- rt_screen(rt_example$rt, rule, .by = rt_example$id)
  for (x in list(scr, rule)) {
    prose <- report_screening(x, groups = "participant")$text
    keyed <- report_screening(
      x,
      groups = "participant", citations = "pandoc"
    )$text
    drop <- function(text) {
      sub(" The criteri[a-z]* are described by .*$", "", text)
    }
    expect_identical(drop(prose), drop(keyed))
    expect_false(identical(prose, keyed))
  }
})

test_that("a key that pandoc cannot read is an error that names it", {
  ref <- utils::bibentry(
    "Article",
    key = "my key", author = utils::person("Jane", "Doe"),
    title = "A criterion", journal = "Journal", year = "2020"
  )
  own <- rule_custom(
    "own",
    fun = function(rt) rep(TRUE, length(rt)),
    phrase = "a criterion of my own", references = ref
  )
  expect_error(
    report_screening(own, citations = "pandoc"), "'my key'",
    fixed = TRUE
  )
  scr <- rt_screen(rt_example$rt, own)
  expect_error(report_screening(scr, citations = "pandoc"), "'my key'")
  expect_match(report_screening(own)$text, "Doe (2020)", fixed = TRUE)
  expect_error(
    report_screening(own, citations = "bibtex"),
    "'citations' must be one of \"text\", \"pandoc\".", fixed = TRUE
  )
})

test_that("a dropped citations clause takes its keys with it", {
  rule <- rule_all(rule_mad(2.5), rule_cutoff(0.2))
  scr <- rt_screen(rt_example$rt, rule, .by = rt_example$id)
  for (x in list(scr, rule)) {
    short <- report_screening(x, citations = "pandoc", max_words = 20L)
    expect_no_match(short$text, "described by")
    expect_identical(short$references, character())
    expect_length(utils::toBibtex(short), 0L)
  }
})

test_that("a plan says which trials a participant criterion will be computed over", {
  plan <- report_screening(
    rule_mad(2.5),
    participants = list(
      participant_accuracy(0.6, trials = "kept"),
      participant_chance(0.5, alpha = 0.05, trials = "all")
    )
  )
  expect_match(
    plan$text,
    paste0(
      "for accuracy below 0.6, to be computed over the trials the ",
      "trial-level screen will keep;"
    ),
    fixed = TRUE
  )
  expect_match(plan$text, "(one-sided exact binomial test, alpha = 0.05), to be computed over all trials",
    fixed = TRUE
  )
  expect_no_match(plan$text, "computed over the trials the trial-level screen kept")
})

test_that("plan sentences for participants carry no count and no past tense", {
  plan <- report_screening(
    rule_mad(2.5),
    groups = "participant",
    participants = list(
      participant_lost(0.2), participant_accuracy(0.6),
      participant_trials(1)
    )
  )
  expect_match(
    plan$text,
    paste0(
      "Participants will be excluded: for more than 20% of their trials ",
      "not kept by the trial-level screen; for accuracy below 0.6; for ",
      "fewer than 1 trial left."
    ),
    fixed = TRUE
  )
  expect_match(
    plan$text,
    paste0(
      "The number of participants excluded, by criterion, and the numbers of ",
      "participants and trials remaining will be reported."
    ),
    fixed = TRUE
  )
  # "trials left" is the criterion's own wording, not a verb of the report
  expect_no_match(
    plan$text, "\\b(were|was|flagged|removed|did)\\b",
    perl = TRUE
  )
  two <- report_screening(rule_mad(2.5), participants = participant_trials(2))
  expect_match(two$text, "for fewer than 2 trials left", fixed = TRUE)
  # criteria go to a plan, the table to a screen
  scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = rt_example$id)
  expect_error(
    report_screening(scr, participants = participant_lost(0.2)),
    "table from screen_participants()",
    fixed = TRUE
  )
  tab <- screen_participants(
    rt_example$id, participant_lost(0.2),
    keep = scr$.keep
  )
  expect_error(
    report_screening(rule_mad(2.5), participants = tab),
    "criteria",
    fixed = TRUE
  )
})

test_that("the arguments of a plan are checked", {
  rule <- rule_mad(2.5)
  expect_error(report_screening(rule, table_by = "condition"), "subset")
  expect_error(
    report_screening(rule, groups = "participant", table_by = "condition"),
    "subset"
  )
  expect_error(report_screening(rule, max_words = 0), "max_words")
  expect_error(report_screening(rule, threshold = 2), "threshold")
})

test_that("a plan names a probabilistic policy and a changed threshold", {
  rule <- rule_mad(2.5)
  expect_match(
    report_screening(rule, policy = "probabilistic")$text,
    "Each trial will be kept or dropped by a single draw",
    fixed = TRUE
  )
  expect_match(
    report_screening(rule, threshold = 0.8)$text,
    paste0(
      "Trials will be kept where the probability of being a valid decision ",
      "trial exceeds 0.8."
    ),
    fixed = TRUE
  )
  expect_no_match(report_screening(rule)$text, "probability")
})

test_that("a plan drops its optional sentences first under max_words", {
  rule <- rule_all(rule_mad(2.5), rule_cutoff(0.2))
  full <- report_screening(rule, groups = plan_groups, policy = "probabilistic")
  short <- report_screening(
    rule,
    groups = plan_groups, policy = "probabilistic", max_words = 80L
  )
  expect_lt(short$words, full$words)
  expect_no_match(short$text, "single draw")
  expect_match(short$text, "will be reported", fixed = TRUE)
  expect_match(short$text, "will be screened", fixed = TRUE)
})

test_that("report() of a plan returns its text", {
  skip_if_not_installed("report")
  rule <- rule_mad(2.5)
  expect_identical(
    as.character(report::report(rule, groups = "participant")),
    report_screening(rule, groups = "participant")$text
  )
  rep <- report_screening(rule, groups = "participant")
  expect_identical(as.character(report::report(rep)), rep$text)
})

test_that("a call without the new arguments gives the 0.1.1 text, staged clause aside", {
  # typed from the output of 0.1.1 on rt_example; the harness of the 0.1.0
  # calls covers the same ground against the frozen fixtures
  d <- rt_example
  by <- list(participant = d$id, condition = d$condition)
  expected <- list(
    list(
      rule = rule_mad(2.5), by = by,
      text = paste0(
        "Response times were screened with a criterion of 2.5 median ",
        "absolute deviations around the median, computed separately ",
        "within each combination of participant and condition (8 ",
        "cells). This removed 91 of the 800 trials it screened (11.4%), ",
        "between 8% and 19% per cell. All the exclusions were slow ",
        "trials. The criterion did not read accuracy, so error trials ",
        "passed through the screen on their response times alone. The ",
        "criterion is described by Leys et al. (2013) and Miller ",
        "(1991)."
      )
    ),
    list(
      rule = rule_cutoff(0.2, 3), by = NULL,
      text = paste0(
        "Response times were screened with absolute cutoffs at 0.2 and ",
        "3 seconds. It removed none of the 800 trials it screened. The ",
        "criterion did not read accuracy, so error trials passed ",
        "through the screen on their response times alone. The ",
        "criterion is described by Ratcliff (1993) and Ulrich and ",
        "Miller (1994)."
      )
    ),
    list(
      rule = rule_all(rule_mad(2.5), rule_cutoff(0.2)), by = by,
      text = paste0(
        "Response times were screened with a criterion of 2.5 median ",
        "absolute deviations around the median or an absolute lower ",
        "cutoff at 0.2 seconds, a trial being excluded when either of ",
        "them flagged it, computed separately within each combination ",
        "of participant and condition (8 cells). This removed 91 of the ",
        "800 trials it screened (11.4%), between 8% and 19% per cell. ",
        "All the exclusions were slow trials. The criteria did not read ",
        "accuracy, so error trials passed through the screen on their ",
        "response times alone. The criteria are described by Leys et ",
        "al. (2013), Miller (1991), Ratcliff (1993), and Ulrich and ",
        "Miller (1994)."
      )
    ),
    list(
      rule = rule_any(rule_mad(2.5), rule_sd(3)), by = by,
      text = paste0(
        "Response times were screened with a criterion of 2.5 median ",
        "absolute deviations around the median and a criterion of 3 ",
        "standard deviations around the mean, a trial being excluded ",
        "only when both of them flagged it, computed separately within ",
        "each combination of participant and condition (8 cells). This ",
        "removed 18 of the 800 trials it screened (2.2%), between 1% ",
        "and 4% per cell. All the exclusions were slow trials. The ",
        "criteria did not read accuracy, so error trials passed through ",
        "the screen on their response times alone. The criteria are ",
        "described by Leys et al. (2013) and Miller (1991)."
      )
    ),
    list(
      rule = rule_then(rule_cutoff(0.2), rule_mad(3)), by = by,
      text = paste0(
        "Response times were screened in two stages: an absolute lower ",
        "cutoff at 0.2 seconds, then a criterion of 3 median absolute ",
        "deviations around the median, with every criterion that is ",
        "estimated computed on the trials the previous stages left, ",
        "computed separately within ",
        "each combination of participant and condition (8 cells). The ",
        "first stage flagged 0 of the 800 trials it saw and the second ",
        "stage flagged 69 of the 800 trials it saw. This removed 69 of ",
        "the 800 trials it screened (8.6%), between 6% and 13% per ",
        "cell. All the exclusions were slow trials. The criteria did ",
        "not read accuracy, so error trials passed through the screen ",
        "on their response times alone. The criteria are described by ",
        "Ratcliff (1993), Ulrich and Miller (1994), Leys et al. (2013), ",
        "and Miller (1991)."
      )
    ),
    list(
      rule = rule_then(rule_cutoff(0.3, 3), rule_sd(2.5), rule_mad(3)), by = by,
      text = paste0(
        "Response times were screened in three stages: absolute cutoffs ",
        "at 0.3 and 3 seconds, then a criterion of 2.5 standard ",
        "deviations around the mean, then a criterion of 3 median ",
        "absolute deviations around the median, with every criterion ",
        "that is estimated computed on the trials the previous stages ",
        "left, computed separately ",
        "within each combination of participant and condition (8 ",
        "cells). The first stage flagged 4 of the 800 trials it saw, ",
        "the second stage flagged 26 of the 796 trials it saw, and the ",
        "third stage flagged 53 of the 770 trials it saw. This removed ",
        "83 of the 800 trials it screened (10.4%), between 7% and 19% ",
        "per cell. Of the exclusions, 79 were slow trials and 4 were ",
        "fast trials. The criteria did not read accuracy, so error ",
        "trials passed through the screen on their response times ",
        "alone. The criteria are described by Ratcliff (1993), Ulrich ",
        "and Miller (1994), Miller (1991), and Leys et al. (2013)."
      )
    ),
    list(
      rule = rule_none(), by = by,
      text = paste0(
        "No screening rule was applied to the response times."
      )
    ),
    list(
      rule = rule_hierarchical(2.5, n0 = 20), by = by,
      text = paste0(
        "Response times were screened with a criterion of 2.5 standard ",
        "deviations around the mean, with each group's centre and ",
        "spread shrunk towards the values pooled over groups (n0 = 20), ",
        "estimated across all 8 cells together. This removed 26 of the ",
        "800 trials it screened (3.2%), between 2% and 5% per cell. All ",
        "the exclusions were slow trials. The criterion did not read ",
        "accuracy, so error trials passed through the screen on their ",
        "response times alone."
      )
    ),
    list(
      rule = rule_oracle(d$contaminant), by = by,
      text = paste0(
        "Response times were screened with perfect exclusion of the 60 ",
        "trials labelled as contaminants, which requires ground truth ",
        "and so is available for simulated data only. This removed 60 ",
        "of the 800 trials it screened (7.5%), between 3% and 15% ",
        "across the 8 cells. All the exclusions were trials flagged as ",
        "contaminants. The criterion did not read accuracy, so error ",
        "trials passed through the screen on their response times ",
        "alone."
      )
    )
  )
  for (case in expected) {
    scr <- rt_screen(d$rt, case$rule, .by = case$by)
    expect_identical(
      report_screening(scr, groups = names(case$by))$text, case$text,
      info = case$rule$label
    )
  }
  scr <- rt_screen(d$rt, rule_mad(2.5), .by = d[c("id", "condition")])
  expect_identical(
    report_screening(scr)$text,
    paste0(
      "Response times were screened with a criterion of 2.5 median ",
      "absolute deviations around the median, computed separately ",
      "within each combination of id and condition (8 cells). This ",
      "removed 91 of the 800 trials it screened (11.4%), between 8% ",
      "and 19% per cell. All the exclusions were slow trials. The ",
      "criterion did not read accuracy, so error trials passed ",
      "through the screen on their response times alone. The ",
      "criterion is described by Leys et al. (2013) and Miller ",
      "(1991)."
    )
  )
  scr <- rt_screen(d$rt, rule_mad(3), .by = d$id)
  tab <- screen_participants(
    d$id,
    list(
      participant_accuracy(0.88, trials = "kept"), participant_lost(0.10),
      participant_trials(180)
    ),
    response = d$response, keep = scr$.keep
  )
  expect_identical(
    report_screening(tab)$text,
    paste0(
      "Participant-level criteria were applied to 4 participants; 2 ",
      "(50.0%) were excluded: 1 for accuracy below 0.88, computed ",
      "over the trials the trial-level screen kept; 1 because more ",
      "than 10% of their trials were not kept by the trial-level ",
      "screen; 1 for fewer than 180 trials left. 1 participant met ",
      "more than one criterion, so these counts add to more than the ",
      "total. The remaining 2 participants contributed 400 of the 800 ",
      "trials."
    )
  )
})

test_that("a plan says whether the criterion will read accuracy", {
  reads <- report_screening(rule_cutoff(0.2, 3))
  expect_match(reads$text, "will not read accuracy", fixed = TRUE)
  expect_match(reads$text, "error trials will pass through", fixed = TRUE)
  expect_no_match(reads$text, "did not read accuracy")
  needs <- rule_custom(
    "uses accuracy", function(rt, response) response == 1,
    phrase = "a rule on accuracy", needs_response = TRUE
  )
  uses <- report_screening(needs)
  expect_match(uses$text, "The screen will read accuracy", fixed = TRUE)
})

test_that("a plan with participant_rt() speaks in the future tense", {
  plan <- report_screening(
    rule_mad(2.5),
    groups = "participant",
    participants = participant_rt(rule_sd(2.5), stat = "median")
  )
  expect_match(
    plan$text, "for the participants' median response times screened with",
    fixed = TRUE
  )
  expect_no_match(plan$text, " were screened with")
})

test_that("report() of a plan is a screening plan", {
  skip_if_not_installed("report")
  out <- report::report(rule_mad(2.5))
  expect_identical(attr(out, "summary"), "screening plan")
})
