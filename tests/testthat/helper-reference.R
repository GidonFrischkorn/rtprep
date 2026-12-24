# Shared by test-generate-reference.R, test-report-reference.R and the scripts
# fixtures/make-generator-reference.R and fixtures/make-report-reference.R, so
# that the frozen answers and the answers under test come from one
# specification.

# Every entry is evaluated under a seed of its own, derived from its name, and
# under the three kinds of random number generator named here. An entry
# therefore depends neither on the entries before it nor on the session's
# RNGkind(), and a change on one path moves only the entries that take it.
.reference_value <- function(name, fun) {
  seed <- 1000L + sum(utf8ToInt(name) * seq_len(nchar(name))) %% 100000L
  withr::with_seed(
    seed, fun(),
    .rng_kind = "Mersenne-Twister", .rng_normal_kind = "Inversion",
    .rng_sample_kind = "Rejection"
  )
}

# What differs between a data frame and its frozen copy, one line per finding
# and none when they agree. Columns of type double are compared to `tolerance`,
# an absolute difference, where 0 asks for the same bits; every other column,
# the names and the types are compared exactly. The largest difference is
# printed, so that a platform that disagrees says by how much. Attributes of
# the data frame and its row names are not compared.
.frame_differences <- function(got, want, tolerance = 0) {
  if (!is.data.frame(got) || !identical(names(got), names(want))) {
    return(paste0("columns: ", paste(names(got), collapse = ", ")))
  }
  if (nrow(got) != nrow(want)) {
    return(paste0("rows: ", nrow(got), ", frozen ", nrow(want)))
  }
  found <- character()
  for (col in names(want)) {
    g <- got[[col]]
    w <- want[[col]]
    if (identical(g, w)) next
    if (!identical(class(g), class(w)) || typeof(g) != typeof(w)) {
      found <- c(found, paste0(
        col, ": ", paste(class(g), collapse = "/"), " (", typeof(g),
        "), frozen ", paste(class(w), collapse = "/"), " (", typeof(w), ")"
      ))
      next
    }
    if (is.factor(w) && !identical(levels(g), levels(w))) {
      found <- c(found, paste0(col, ": other levels"))
      next
    }
    gap <- if (is.double(w)) abs(g - w) else as.numeric(g != w)
    differs <- is.na(g) != is.na(w) | (!is.na(gap) & gap > 0)
    within <- is.double(w) && !any(is.na(g) != is.na(w)) &&
      all(gap <= tolerance, na.rm = TRUE)
    if (within) next
    found <- c(found, paste0(
      col, ": ", sum(differs), " of ", length(w), " values differ",
      if (is.double(w)) {
        paste0(
          ", largest absolute difference ",
          format(max(gap, na.rm = TRUE), digits = 3)
        )
      }
    ))
  }
  found
}

# Seeded calls of the two generators, one entry per call. Each argument of
# r_contaminated() is away from its default at least once for each generator
# it applies to, and r_contaminated_simulation() takes each form of a value
# per participant. Three inputs are left out because the tests of the
# generators cover them: a `mix` whose names are not in the documented order,
# a `mix` whose names are not process names (an error), and an integer pair of
# racing drifts in r_contaminated_simulation() (double truth columns).
.generator_calls <- function() {
  entry <- function(fun, family, generator, case, ...) {
    args <- list(generator = generator, ...)
    stats::setNames(
      list(function() do.call(fun, args)),
      paste(family, generator, case, sep = "/")
    )
  }
  contaminated <- function(generator) {
    one <- function(case, ...) {
      entry(r_contaminated, "contaminated", generator, case, ...)
    }
    par <- if (generator == "ddm") {
      list(drift = 2, bound = 1.5, ndt = 0.2, zr = 0.6)
    } else {
      list(drift = c(2.5, 1.2), bound = 1.3, ndt = 0.25)
    }
    c(
      one("defaults", n = 100),
      one("leading_edge", n = 150, process = "leading_edge", rate = 0.15),
      one("delay", n = 150, process = "delay", rate = 0.15),
      one(
        "informationless",
        n = 150, process = "informationless", rate = 0.15
      ),
      one("mixed", n = 150, process = "mixed", rate = 0.15),
      one("rate_zero", n = 50, rate = 0),
      one("par_st0", n = 100, rate = 0.2, par = par, st0 = 0.1),
      one(
        "anchor_min_depth",
        n = 100, rate = 0.2, anticipation_anchor = "min",
        anticipation_depth = 0.1
      ),
      one(
        "anchor_q10_depth",
        n = 100, rate = 0.2, anticipation_anchor = "q10",
        anticipation_depth = 0.5
      ),
      one(
        "delay_window",
        n = 100, process = "delay", rate = 0.2, delay_min = 0.2,
        delay_max = 1
      ),
      one(
        "lapse_partial_st0",
        n = 100, process = "informationless", rate = 0.3, lapse_prop = 0.5,
        st0 = 0.2
      ),
      one(
        "mixed_named_mix_lapse",
        n = 100, process = "mixed", rate = 0.3, lapse_prop = 0.3,
        mix = c(leading_edge = 2, delay = 1, informationless = 1)
      ),
      one(
        "mixed_unnamed_mix",
        n = 100, process = "mixed", rate = 0.3, par = par, mix = c(1, 3, 2)
      ),
      if (generator == "ddm") {
        one("dt", n = 100, process = "mixed", rate = 0.2, dt = 0.002)
      }
    )
  }
  sim <- function(generator, case, ...) {
    entry(r_contaminated_simulation, "simulation", generator, case, ...)
  }
  c(
    contaminated("ddm"),
    contaminated("rdm"),
    sim("ddm", "defaults", n_participants = 3, n_trials = 40),
    sim(
      "ddm", "numbers",
      n_participants = 3, n_trials = 40, rate = 0.1,
      par = list(drift = 1.8, bound = 1.3, ndt = 0.25, zr = 0.45)
    ),
    sim(
      "ddm", "vectors",
      n_participants = 3, n_trials = 40, rate = c(0.02, 0.1, 0.2),
      par = list(drift = c(1.2, 1.6, 2), bound = c(1, 1.2, 1.4))
    ),
    sim(
      "ddm", "functions",
      n_participants = 4, n_trials = 30,
      rate = function(n) stats::runif(n, 0.02, 0.15),
      par = list(
        drift = function(n) stats::rnorm(n, 1.5, 0.2),
        ndt = function(n) stats::runif(n, 0.25, 0.35)
      )
    ),
    sim(
      "ddm", "conditions",
      n_participants = 3, n_trials = 30,
      conditions = list(hard = list(), easy = list(drift = 0.5)),
      rate = c(0.05, 0.1, 0.15), process = "mixed"
    ),
    sim(
      "ddm", "condition_forms",
      n_participants = 3, n_trials = 30,
      conditions = list(
        a = list(drift = c(0.2, 0.4, 0.6)),
        b = list(bound = function(n) stats::runif(n, 0, 0.2), ndt = 0.05),
        c = list()
      ),
      rate = 0.1, par = list(drift = function(n) stats::rnorm(n, 1.5, 0.1))
    ),
    sim(
      "ddm", "passed_on",
      n_participants = 3, n_trials = 40, rate = 0.25, process = "mixed",
      st0 = 0.1, anticipation_anchor = "q10", anticipation_depth = 0.2,
      delay_min = 0.1, delay_max = 1, lapse_prop = 0.2, mix = c(1, 2, 1),
      dt = 0.002
    ),
    sim("ddm", "padded_ids", n_participants = 12, n_trials = 10, rate = 0.1),
    sim("rdm", "defaults", n_participants = 3, n_trials = 40),
    sim(
      "rdm", "pair",
      n_participants = 3, n_trials = 40, rate = c(0.02, 0.1, 0.2),
      par = list(drift = c(2.5, 1.2), bound = c(1.2, 1.4, 1.6), ndt = 0.25)
    ),
    sim(
      "rdm", "matrix",
      n_participants = 3, n_trials = 40, rate = 0.1,
      par = list(drift = cbind(c(2.5, 3, 3.5), c(1, 1.25, 1.5)))
    ),
    sim(
      "rdm", "functions",
      n_participants = 4, n_trials = 30,
      rate = function(n) stats::runif(n, 0.02, 0.15),
      par = list(
        drift = function(n) {
          cbind(stats::runif(n, 2.5, 3.5), stats::runif(n, 1, 1.5))
        },
        bound = function(n) stats::runif(n, 1.3, 1.7)
      )
    ),
    sim(
      "rdm", "conditions",
      n_participants = 3, n_trials = 30,
      conditions = list(
        hard = list(), easy = list(drift = c(0.5, 0), bound = -0.1)
      ),
      rate = 0.1, process = "mixed"
    ),
    sim(
      "rdm", "passed_on",
      n_participants = 3, n_trials = 40, rate = 0.25, process = "mixed",
      st0 = 0.1, anticipation_anchor = "q10", anticipation_depth = 0.2,
      delay_min = 0.1, delay_max = 1, lapse_prop = 0.2, mix = c(1, 2, 1)
    )
  )
}

# What a reader of a report gets: the paragraph, the notes, the reference keys
# and the table of counts where one was asked for; for the entries named in
# `.report_shown()` also what print() writes and the row of numbers. The
# report itself is not kept, because it carries the rule and, with a residual
# rule, whatever the rule was built from. print() wraps at the console width,
# so the width is fixed here. Fields are read by their whole names, because
# `$` also returns a field whose longer name only begins the same.
.report_parts <- function(name, fun) {
  withr::local_options(width = 80)
  rep <- .reference_value(name, fun)
  parts <- list(
    text = rep[["text"]], notes = rep[["notes"]],
    references = rep[["references"]]
  )
  if ("table" %in% names(rep)) {
    parts["table"] <- list(rep[["table"]])
  }
  if (name %in% .report_shown()) {
    parts$print <- utils::capture.output(print(rep))
    # a plan has no numbers to tabulate
    if (!identical(rep[["tense"]], "future")) {
      parts$frame <- as.data.frame(rep)
    }
  }
  parts
}

.report_shown <- function() {
  c(
    "past/flat/mad_two_groups", "past/flat/sd_no_groups",
    "past/composite/nested_three_deep", "past/missing/several_with_response",
    "past/people/overlap", "participants/rt_median", "plan/flat/mad_no_groups"
  )
}

# The matrix of report_screening() calls, one entry per paragraph, all on
# rt_example. Inputs the example data do not hold (missing values, a count of
# one, an empty cell, equal rates) are derived from it by naming trials, never
# by drawing. The rule fitted by a numerical optimiser appears in the plan
# only, where nothing is fitted, because where its fit ends differs between
# platforms and the counts in a paragraph would follow.
.report_calls <- function() {
  d <- rt_example
  by1 <- list(participant = d$id)
  by2 <- list(participant = d$id, condition = d$condition)
  groups2 <- c("participant", "condition")
  mad <- rule_mad(2.5)
  # what the example data lack
  rt_gaps <- d$rt
  rt_gaps[c(5L, 230L, 231L, 640L)] <- NA_real_
  id_gaps <- d$id
  id_gaps[c(17L, 411L)] <- NA_character_
  resp_gaps <- d$response
  resp_gaps[c(9L, 500L, 777L)] <- NA_integer_
  rt_empty_cell <- d$rt
  rt_empty_cell[d$id == "p4" & d$condition == "easy"] <- NA_real_
  rt_empty_cells <- rt_empty_cell
  rt_empty_cells[d$id == "p1" & d$condition == "hard"] <- NA_real_
  first <- d$rt[1:101]
  first_gap <- replace(first, 1L, NA_real_)

  screen <- function(rule, by = by2, rt = d$rt, ...) {
    rt_screen(rt, rule, .by = by, ...)
  }
  report <- function(rule, by = by2, ...) {
    report_screening(screen(rule, by), ...)
  }

  # a residual stage: a model fitted to what a first stage left, and a vector
  # of values supplied in its place
  stage1 <- rule_cutoff(0.3, 2)
  keep1 <- rt_keep(d$rt, stage1, quiet = TRUE)
  model <- stats::lm(log(rt) ~ condition + id, data = d[keep1, ])
  values <- as.numeric(stats::residuals(model))
  by_model <- function(...) rule_residual(model, 2.5, keep = keep1, ...)
  by_values <- function(..., values_in = values) {
    rule_residual(
      values_in, 2.5, keep = keep1, source = "residuals of a log-linear model",
      ...
    )
  }
  values_less_one <- replace(values, 3L, NA_real_)
  values_less_two <- replace(values, 3:4, NA_real_)

  # rules from outside the package's roster
  fast <- function(rt, cut) rt >= cut
  custom_bare <- rule_custom("fast(0.3)", fast, cut = 0.3)
  custom_cited <- rule_custom(
    "fast(0.3)", fast, cut = 0.3, references = "ratcliff1993",
    reason = "too_fast"
  )
  custom_worded <- rule_custom(
    "fast(0.3)", fast, cut = 0.3,
    phrase = "a lower limit of 300 ms on the response time",
    references = c("ratcliff1993", "ulrich1994"), estimates = FALSE,
    reason = "anticipation"
  )
  custom_unkeyed <- rule_custom(
    "fast(0.3)", fast, cut = 0.3,
    references = utils::bibentry(
      "Article",
      author = utils::person("Ann", "Example"), year = "2020",
      title = "A lower limit on response times",
      journal = "Journal of Examples", volume = "1", pages = "1--10"
    )
  )

  # participants: a trial screen and tables made from its trials
  scr <- screen(mad)
  people <- function(criteria, ..., id = d$id) {
    screen_participants(id, criteria, rt = d$rt, ...)
  }
  with_screen <- function(criteria, ...) {
    tab <- people(criteria, response = d$response, keep = scr$.keep, ...)
    report_screening(
      scr, groups = groups2, id = "participant", participants = tab
    )
  }
  resp_p2_unknown <- replace(d$response, d$id == "p2", NA_integer_)
  resp_two_unknown <- replace(
    d$response, d$id %in% c("p2", "p3"), NA_integer_
  )
  two_criteria <- list(
    participant_accuracy(0.88, trials = "kept"), participant_lost(0.1)
  )
  every_criterion <- list(
    participant_accuracy(0.6, trials = "kept"),
    participant_chance(0.5, 0.05, trials = "all"),
    participant_guessing(0.5, 3, trials = "kept"),
    participant_lost(0.2),
    participant_trials(50),
    participant_trials(20, per = "cell"),
    participant_rt(
      rule_mad(2.5, transform = "log"), "mean",
      trials = "kept", correct_only = TRUE
    )
  )

  list(
    # past tense, one rule
    "past/flat/mad_two_groups" = function() report(mad),
    "past/flat/mad_one_group" = function() report(mad, by1),
    "past/flat/sd_unnamed_groups" = function() report(rule_sd(2.5), d$id),
    "past/flat/sd_no_groups" = function() report(rule_sd(2.5), NULL),
    "past/flat/cutoff_grouped_range" = function() {
      report(rule_cutoff(0.3, 2))
    },
    "past/flat/cutoff_nothing_removed" = function() {
      report(rule_cutoff(0.2, 3), NULL)
    },
    "past/flat/iqr_log" = function() {
      report(rule_iqr(1.5, transform = "log"), by1)
    },
    "past/flat/recursive_hybrid" = function() {
      report(rule_recursive("hybrid"), by1)
    },
    "past/flat/ewma_reads_accuracy" = function() {
      report_screening(rt_screen(
        d$rt, rule_ewma(), response = d$response, .by = by1
      ))
    },
    "past/flat/mixture_lognormal" = function() {
      report(rule_mixture("lognormal"), by1)
    },
    "past/flat/hierarchical" = function() {
      report(rule_hierarchical(2.5, n0 = 20), by1)
    },
    "past/flat/hierarchical_two_groups" = function() {
      report(rule_hierarchical(2.5, n0 = 20))
    },
    "past/flat/none" = function() report(rule_none(), by1),
    "past/flat/same_rate_in_every_cell" = function() {
      halves <- list(half = rep(c("a", "b"), each = 100L))
      report_screening(rt_screen(rep(d$rt[1:100], 2L), mad, .by = halves))
    },
    "past/flat/pandoc_keys" = function() report(mad, citations = "pandoc"),
    "past/flat/table_by_condition" = function() {
      report(mad, table_by = "condition")
    },

    # counts of one
    "past/one/missing_1_of_101" = function() {
      report_screening(rt_screen(first_gap, rule_cutoff(0.2, 3)))
    },
    "past/one/none_of_1_screened" = function() {
      report_screening(rt_screen(d$rt[1], rule_cutoff(0.2, 3)))
    },
    "past/one/two_slow_one_fast" = function() {
      report(rule_cutoff(0.265, 2.5), NULL)
    },
    "past/one/one_exclusion_one_reason" = function() {
      report(rule_cutoff(0.265, 3), NULL)
    },
    "past/one/stage_saw_one_trial" = function() {
      report_screening(rt_screen(
        d$rt[1], rule_then(rule_cutoff(0.2, 3), rule_cutoff(0.3, 2))
      ))
    },
    "past/one/one_trial_without_value" = function() {
      report(rule_then(stage1, by_values(values_in = values_less_one)), by1)
    },

    # trials that were never screened
    "past/missing/several" = function() {
      report_screening(rt_screen(rt_gaps, mad, .by = by2))
    },
    "past/missing/several_with_response" = function() {
      report_screening(rt_screen(
        rt_gaps, rule_ewma(), response = resp_gaps,
        .by = list(participant = id_gaps)
      ))
    },
    "past/missing/no_groups" = function() {
      report_screening(rt_screen(rt_gaps, rule_sd(2.5)))
    },
    "past/missing/none_rule" = function() {
      report_screening(rt_screen(rt_gaps, rule_none(), .by = by1))
    },
    "past/missing/one_empty_cell" = function() {
      report_screening(rt_screen(rt_empty_cell, mad, .by = by2))
    },
    "past/missing/two_empty_cells" = function() {
      report_screening(rt_screen(rt_empty_cells, mad, .by = by2))
    },
    "past/missing/all" = function() {
      report_screening(rt_screen(rep(NA_real_, 800L), mad, .by = by2))
    },

    # the keep policy
    "past/policy/probabilistic_mixture" = function() {
      report_screening(screen(
        rule_mixture("lognormal"), by1, policy = "probabilistic"
      ))
    },
    "past/policy/threshold_changed" = function() {
      report_screening(screen(rule_sd(2.5), by1, threshold = 0.3))
    },

    # combined rules
    "past/composite/all" = function() report(rule_all(mad, rule_cutoff(0.3))),
    "past/composite/any_of_three" = function() {
      report(rule_any(rule_sd(2.5), mad, rule_iqr(1.5)), by1)
    },
    "past/composite/then_of_three" = function() {
      report(rule_then(rule_cutoff(0.3, 3), rule_sd(2.5), rule_mad(3)), by1)
    },
    "past/composite/then_of_cutoffs" = function() {
      report(rule_then(rule_cutoff(0.3), rule_cutoff(0.2, 2)), by1)
    },
    "past/composite/then_inside_all" = function() {
      report(rule_all(rule_then(rule_cutoff(0.3), rule_sd(2.5)), mad), by1)
    },
    "past/composite/any_inside_all" = function() {
      report(rule_all(rule_any(mad, rule_iqr(1.5)), rule_cutoff(0.3)), by1)
    },
    "past/composite/any_of_three_inside_all" = function() {
      report(
        rule_all(rule_any(mad, rule_iqr(1.5), rule_sd(2.5)), rule_cutoff(0.3)),
        by1
      )
    },
    "past/composite/nested_three_deep" = function() {
      report(
        rule_any(
          rule_all(rule_then(rule_cutoff(0.3), rule_sd(2.5)), mad),
          rule_iqr(1.5)
        ),
        by1
      )
    },
    "past/composite/max_words_60" = function() {
      report(
        rule_then(rule_cutoff(0.3, 3), rule_sd(2.5), rule_mad(3)), by1,
        max_words = 60
      )
    },

    # a residual stage
    "past/residual/model_second_stage" = function() {
      report(rule_then(stage1, by_model()), by1)
    },
    "past/residual/model_kept_unfitted" = function() {
      report(by_model(unfitted = "keep"), by1)
    },
    "past/residual/model_third_stage" = function() {
      report(rule_then(rule_cutoff(0.3), rule_cutoff(0, 2), by_model()), by1)
    },
    "past/residual/model_beside_mad" = function() {
      report(rule_all(mad, by_model()), by1)
    },
    "past/residual/values_second_stage" = function() {
      report(rule_then(stage1, by_values()), by1)
    },
    "past/residual/values_dropped_unfitted" = function() {
      report(by_values(), by1)
    },
    "past/residual/model_and_values" = function() {
      report(rule_all(mad, by_model(), by_values(unfitted = "keep")), by1)
    },
    "past/residual/model_beside_two" = function() {
      report(rule_all(mad, rule_sd(2.5), by_model()), by1)
    },
    "past/residual/max_words_40" = function() {
      report(rule_then(stage1, by_model()), by1, max_words = 40)
    },
    "past/residual/max_words_60_two_without_value" = function() {
      report(
        rule_then(stage1, by_values(values_in = values_less_two)), by1,
        max_words = 60
      )
    },

    # rules from outside the roster
    "past/custom/no_phrase_no_references" = function() {
      report(custom_bare, by1)
    },
    "past/custom/references_only" = function() report(custom_cited, by1),
    "past/custom/phrase_and_references" = function() {
      report(custom_worded, by1)
    },
    "past/custom/reference_without_key" = function() {
      report(custom_unkeyed, by1)
    },

    # the four columns in a data frame
    "past/frame/groups_and_table" = function() {
      frame <- cbind(d[c("id", "condition")], as.data.frame(scr))
      report_screening(
        frame, mad, groups = c("id", "condition"), id = "id",
        table_by = "condition"
      )
    },
    "past/frame/then_and_residual" = function() {
      rule <- rule_then(stage1, by_model())
      frame <- cbind(d["id"], as.data.frame(screen(rule, by1)))
      report_screening(frame, rule, groups = "id")
    },
    "past/frame/probabilistic" = function() {
      frame <- as.data.frame(screen(
        rule_sd(2.5), NULL, policy = "probabilistic"
      ))
      report_screening(frame, rule_sd(2.5), policy = "probabilistic")
    },

    # participants beside a trial screen
    "past/people/id_only" = function() report(mad, id = "participant"),
    "past/people/overlap" = function() with_screen(two_criteria),
    "past/people/nobody_excluded" = function() {
      with_screen(list(participant_lost(0.5)))
    },
    "past/people/everybody_excluded" = function() {
      with_screen(list(participant_accuracy(0.99, trials = "all")))
    },
    "past/people/table_without_id" = function() {
      tab <- people(list(participant_trials(180)), keep = scr$.keep)
      report_screening(scr, groups = groups2, participants = tab)
    },
    "past/people/table_made_without_keep" = function() {
      tab <- people(list(participant_accuracy(0.85)), response = d$response)
      report_screening(
        scr, groups = groups2, id = "participant", participants = tab
      )
    },
    "past/people/max_words_100" = function() {
      tab <- people(two_criteria, response = d$response, keep = scr$.keep)
      report_screening(
        scr, groups = groups2, id = "participant", participants = tab,
        max_words = 100
      )
    },

    # the participants table alone
    "participants/accuracy" = function() {
      report_screening(people(
        list(participant_accuracy(0.85)), response = d$response
      ))
    },
    "participants/chance" = function() {
      report_screening(people(
        list(participant_chance(0.85, 0.05)), response = d$response
      ))
    },
    "participants/guessing" = function() {
      report_screening(people(
        list(participant_guessing(0.8, 3, prior_alpha = 2, prior_beta = 2)),
        response = d$response
      ))
    },
    "participants/lost" = function() {
      report_screening(people(list(participant_lost(0.1)), keep = scr$.keep))
    },
    "participants/trials" = function() {
      report_screening(people(
        list(participant_trials(180)), keep = scr$.keep
      ))
    },
    "participants/trials_per_cell" = function() {
      report_screening(people(
        list(participant_trials(86, per = "cell")),
        keep = scr$.keep, condition = d$condition
      ))
    },
    "participants/rt_median" = function() {
      report_screening(people(list(participant_rt(mad, "median"))))
    },
    "participants/rt_mean_log_correct_kept" = function() {
      report_screening(people(
        list(participant_rt(
          rule_mad(1, transform = "log"), "mean",
          trials = "kept", correct_only = TRUE
        )),
        response = d$response, keep = scr$.keep
      ))
    },
    "participants/rt_cutoff_bounds" = function() {
      report_screening(people(list(
        lower = participant_rt(rule_cutoff(0.5), "median"),
        upper = participant_rt(rule_cutoff(0, 0.6), "mean")
      )))
    },
    "participants/rt_combined_and_custom" = function() {
      report_screening(people(list(
        combined = participant_rt(rule_all(mad, rule_cutoff(0.5)), "median"),
        custom = participant_rt(
          rule_custom("slow(0.61)", function(rt, cut) rt <= cut, cut = 0.61),
          "mean"
        )
      )))
    },
    "participants/nobody_excluded" = function() {
      report_screening(people(
        list(participant_accuracy(0.5), participant_trials(50)),
        response = d$response
      ))
    },
    "participants/everybody_excluded" = function() {
      report_screening(people(
        list(participant_accuracy(0.99)), response = d$response
      ))
    },
    "participants/not_evaluated_and_no_id" = function() {
      tab <- suppressMessages(suppressWarnings(people(
        list(participant_accuracy(0.85), participant_trials(199)),
        response = resp_p2_unknown, id = id_gaps
      )))
      report_screening(tab)
    },
    "participants/two_not_evaluated" = function() {
      tab <- suppressMessages(suppressWarnings(people(
        list(participant_accuracy(0.85)), response = resp_two_unknown
      )))
      report_screening(tab)
    },
    "participants/overlap_max_words_45" = function() {
      tab <- suppressMessages(suppressWarnings(people(
        two_criteria,
        response = resp_p2_unknown, keep = scr$.keep, id = id_gaps
      )))
      report_screening(tab, max_words = 45)
    },

    # plans: the future tense
    "plan/flat/mad_no_groups" = function() report_screening(mad),
    "plan/flat/mad_one_group" = function() {
      report_screening(mad, groups = "participant")
    },
    "plan/flat/mad_two_groups_table" = function() {
      report_screening(mad, groups = groups2, table_by = "condition")
    },
    "plan/flat/cutoff" = function() {
      report_screening(rule_cutoff(0.2, 3), groups = "participant")
    },
    "plan/flat/ewma_reads_accuracy" = function() {
      report_screening(rule_ewma(), groups = "participant")
    },
    "plan/flat/mixture_exgaussian" = function() {
      report_screening(rule_mixture("exgaussian"), groups = "participant")
    },
    "plan/flat/hierarchical" = function() {
      report_screening(rule_hierarchical(2.5, n0 = 20), groups = "participant")
    },
    "plan/flat/none" = function() {
      report_screening(rule_none(), groups = "participant")
    },
    "plan/flat/custom_no_phrase" = function() {
      report_screening(custom_bare, groups = "participant")
    },
    "plan/flat/pandoc_keys" = function() {
      report_screening(mad, groups = "participant", citations = "pandoc")
    },
    "plan/policy/probabilistic" = function() {
      report_screening(
        rule_mixture("lognormal"), groups = "participant",
        policy = "probabilistic"
      )
    },
    "plan/policy/threshold_changed" = function() {
      report_screening(
        rule_mixture("lognormal"), groups = "participant", threshold = 0.8
      )
    },
    "plan/composite/all_of_three" = function() {
      report_screening(
        rule_all(rule_cutoff(0.2), rule_sd(2.5), rule_iqr(1.5)),
        groups = groups2
      )
    },
    "plan/composite/any" = function() {
      report_screening(rule_any(mad, rule_iqr(1.5)), groups = "participant")
    },
    "plan/composite/then_of_three" = function() {
      report_screening(
        rule_then(rule_cutoff(0.3, 3), rule_sd(2.5), rule_mad(3)),
        groups = "participant"
      )
    },
    "plan/policy/max_words_40" = function() {
      report_screening(
        rule_mixture("lognormal"), groups = "participant",
        policy = "probabilistic", max_words = 40
      )
    },
    "plan/residual/model_second_stage" = function() {
      report_screening(
        rule_then(stage1, plan_residual("log_rt ~ condition + id")),
        groups = "participant"
      )
    },
    "plan/residual/model_third_stage_kept" = function() {
      report_screening(
        rule_then(
          stage1, mad, plan_residual(log_rt ~ condition, unfitted = "keep")
        ),
        groups = "participant"
      )
    },
    "plan/residual/model_alone" = function() {
      report_screening(plan_residual("log_rt ~ condition"))
    },
    "plan/residual/values_second_stage" = function() {
      report_screening(
        rule_then(
          stage1,
          plan_residual(source = "residuals of a log-linear model")
        ),
        groups = "participant"
      )
    },
    "plan/residual/values_beside_mad" = function() {
      report_screening(
        rule_all(
          mad,
          plan_residual(
            source = "residuals of a log-linear model", unfitted = "keep"
          )
        ),
        groups = "participant"
      )
    },
    "plan/people/every_criterion" = function() {
      report_screening(
        mad, groups = groups2, participants = every_criterion,
        table_by = "participant"
      )
    },
    "plan/people/one_criterion_none_rule" = function() {
      report_screening(rule_none(), participants = participant_lost(0.2))
    },
    "plan/people/rt_combined_rule" = function() {
      report_screening(
        mad, groups = "participant",
        participants = participant_rt(
          rule_all(mad, rule_cutoff(0.5)), "median"
        )
      )
    }
  )
}
