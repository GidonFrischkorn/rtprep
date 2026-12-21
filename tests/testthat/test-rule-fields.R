# A rule is described where it is constructed: `phrase` and `references` say how
# the rule reads in report_screening() and what it cites, `estimates` says
# whether its criterion is computed from the trials it is given. The tests reach
# the fields through print(), rt_screen(), report_screening() and toBibtex().

scr <- function(rule, response = NULL) {
  suppressWarnings(rt_screen(
    rt_example$rt, rule,
    response = response, .by = list(participant = rt_example$id)
  ))
}

# a placeholder that cites nothing real
lab_ref <- function() {
  utils::bibentry(
    "Misc",
    key = "lab2026", author = utils::person("A.", "Author"),
    year = "2026", title = "Laboratory manual"
  )
}

fast_rule <- function(...) {
  rule_custom(
    "fast(0.35)", function(rt, cut) rt >= cut,
    cut = 0.35,
    reason = "too_fast", ...
  )
}

test_that("a custom rule is reported in its own words", {
  rule <- fast_rule(
    phrase = "a lower cutoff at 0.35 seconds", estimates = FALSE
  )
  rep <- report_screening(scr(rule))
  expect_match(
    rep$text,
    "^Response times were screened with a lower cutoff at 0.35 seconds\\."
  )
  expect_no_match(rep$text, "computed separately")
  expect_identical(rep$notes, character())
  expect_identical(rep$references, character())
})

test_that("a custom rule with a bibentry is cited and listed", {
  rule <- fast_rule(
    phrase = "a lower cutoff at 0.35 seconds", estimates = FALSE,
    references = lab_ref()
  )
  rep <- report_screening(scr(rule))
  expect_match(rep$text, "The criterion is described by Author (2026).",
    fixed = TRUE
  )
  expect_identical(rep$references, "lab2026")
  expect_match(
    as.character(utils::toBibtex(rep)), "@Misc{lab2026",
    fixed = TRUE, all = FALSE
  )
})

test_that("a custom rule without the new fields reads as it did before", {
  rule <- fast_rule(description = "Exclude trials faster than 350 ms.")
  rep <- report_screening(scr(rule))
  expect_match(
    rep$text, "^Response times were screened with the rule \"fast\\(0.35\\)\""
  )
  expect_match(rep$text, "computed separately within each participant cell")
  expect_match(rep$notes, "not from rtprep's own roster", all = FALSE)
  expect_identical(rep$references, character())
})

test_that("a rule that estimates its criterion says where it was computed", {
  rule <- fast_rule(phrase = "a lower cutoff at 0.35 seconds")
  expect_match(
    report_screening(scr(rule))$text,
    "computed separately within each participant cell \\(4 cells\\)"
  )
})

test_that("a reference key from the package works in a rule of your own", {
  rule <- rule_all(
    fast_rule(phrase = "a lower cutoff", references = "miller1991"),
    rule_sd(2.5)
  )
  rep <- report_screening(scr(rule))
  expect_identical(sum(rep$references == "miller1991"), 1L)
  expect_identical(lengths(regmatches(
    rep$text, gregexpr("Miller (1991)", rep$text, fixed = TRUE)
  )), 1L)
})

test_that("a wrong reference key fails where it is typed", {
  expect_error(
    rule_custom("x", function(rt) rt > 0, references = "nosuchkey"),
    "No stored reference for key 'nosuchkey'"
  )
})

test_that("the key of a paper no rule cites is not offered to custom rules", {
  expect_error(
    rule_custom("x", function(rt) rt > 0, references = "liu2020"),
    "No stored reference for key 'liu2020'"
  )
})

test_that("a bibentry without a key gets one from author and year", {
  ref <- utils::bibentry(
    "Misc",
    author = utils::person("A.", "Author"), year = "2026",
    title = "Laboratory manual"
  )
  rep <- report_screening(scr(fast_rule(phrase = "a cutoff", references = ref)))
  expect_identical(rep$references, "author2026")
  expect_match(as.character(utils::toBibtex(rep)), "@Misc{author2026",
    fixed = TRUE, all = FALSE
  )
  # no year: cited as undated
  undated <- utils::bibentry(
    "Misc",
    key = "nd", author = utils::person("A.", "Author"), title = "T"
  )
  rep <- report_screening(scr(
    fast_rule(phrase = "a cutoff", references = undated)
  ))
  expect_match(rep$text, "Author (n.d.)", fixed = TRUE)
})

test_that("different entries with the same author and year keep both", {
  entry <- function(title) {
    utils::bibentry(
      "Misc", author = utils::person("A.", "Author"), year = "2026",
      title = title
    )
  }
  rule <- rule_all(
    fast_rule(phrase = "a cutoff", references = entry("One")),
    rule_custom(
      "slow", function(rt) rt <= 3, phrase = "an upper cutoff",
      references = entry("Two")
    ),
    rule_custom(
      "again", function(rt) rt > 0, phrase = "a floor",
      references = entry("One")
    )
  )
  rep <- report_screening(scr(rule))
  expect_identical(rep$references, c("author2026", "author2026a"))
  bibtex <- as.character(utils::toBibtex(rep))
  expect_match(bibtex, "title = {One}", fixed = TRUE, all = FALSE)
  expect_match(bibtex, "title = {Two}", fixed = TRUE, all = FALSE)
})

test_that("an explicit key keeps its first entry", {
  other <- utils::bibentry(
    "Misc", key = "miller1991", author = utils::person("A.", "Author"),
    year = "2026", title = "Not Miller"
  )
  rep <- report_screening(scr(rule_all(
    rule_sd(2.5), fast_rule(phrase = "a cutoff", references = other)
  )))
  expect_identical(sum(rep$references == "miller1991"), 1L)
  expect_match(rep$text, "Miller (1991)", fixed = TRUE)
})

test_that("an empty references argument means nothing to cite", {
  for (empty in list(character(), utils::bibentry())) {
    rep <- report_screening(scr(
      fast_rule(phrase = "a cutoff", references = empty)
    ))
    expect_identical(rep$references, character())
    expect_no_match(rep$text, "described by")
  }
})

test_that("phrase, references and estimates are validated", {
  f <- function(rt) rt > 0
  for (bad in list(c("a", "b"), NA_character_, "", 1)) {
    expect_error(
      rule_custom("x", f, phrase = bad),
      "'phrase' must be a single non-empty string"
    )
  }
  expect_error(
    rule_custom("x", f, references = 1),
    "'references' must be a bibentry or a character vector"
  )
  expect_error(
    rule_custom("x", f, estimates = NA), "'estimates' must be TRUE or FALSE"
  )
})

test_that("a parameter called phrase is refused with a hint at the new name", {
  expect_error(
    rule_custom("x", function(rt, phrase) rt >= phrase, phrase = 0.35),
    "wording.*needs another name"
  )
})

test_that("a composite reads a custom phrase like a built-in one", {
  rule <- rule_all(
    fast_rule(
      phrase = "a lower cutoff at 0.35 seconds", estimates = FALSE,
      references = lab_ref()
    ),
    rule_mad(2.5)
  )
  rep <- report_screening(scr(rule))
  expect_match(
    rep$text,
    paste0(
      "screened with a lower cutoff at 0.35 seconds or a criterion of 2.5 ",
      "median absolute deviations around the median, a trial being excluded ",
      "when either of them flagged it"
    ),
    fixed = TRUE
  )
  expect_identical(rep$references, c("lab2026", "leys2013", "miller1991"))
  expect_identical(rep$notes, character())
})

test_that("the fields work on the method route as well", {
  rule <- new_rule(
    "fieldsmethod", "m(1)",
    phrase = "the m criterion", references = lab_ref(), estimates = FALSE
  )
  local_s3_method(
    "apply_rule", "rtprep_rule_fieldsmethod",
    function(rule, rt, response = NULL) {
      list(
        prob = rep(1, length(rt)), reason = rep(NA_character_, length(rt)),
        fit = NULL
      )
    }
  )
  rep <- report_screening(scr(rule))
  expect_match(
    rep$text, "^Response times were screened with the m criterion\\."
  )
  expect_match(rep$text, "described by Author (2026)", fixed = TRUE)
})

test_that("a rule with references but no phrase is named by its label", {
  rep <- report_screening(scr(fast_rule(references = lab_ref())))
  expect_match(rep$text, "the rule \"fast(0.35)\"", fixed = TRUE)
  expect_match(rep$text, "described by Author (2026)", fixed = TRUE)
  expect_match(rep$notes, "no wording of its own", all = FALSE)
  expect_no_match(rep$notes, "not from rtprep's own roster")
})

test_that("a rule with a phrase and no description prints without one", {
  rule <- fast_rule(phrase = "a lower cutoff")
  expect_identical(
    utils::capture.output(print(rule))[2], " No description available."
  )
})

test_that("a reason a rule names itself is reported as written", {
  rule <- rule_custom("antic", function(rt) rt >= 0.5, reason = "anticipations")
  expect_match(
    report_screening(scr(rule))$text, "All the exclusions were anticipations."
  )
})

test_that("every exported rule constructor describes and cites itself", {
  # a constructor that forgets a field is read by its label, which this catches
  args <- list(
    rule_oracle = list(contaminant = rt_example$contaminant),
    rule_residual = list(stats::lm(log(rt) ~ condition, data = rt_example)),
    rule_all = list(rule_mad(2.5), rule_iqr()),
    rule_any = list(rule_mad(2.5), rule_iqr()),
    rule_then = list(rule_mad(2.5), rule_iqr())
  )
  ctors <- sort(grep("^rule_", getNamespaceExports("rtprep"), value = TRUE))
  ctors <- setdiff(ctors, "rule_custom")
  expect_gte(length(ctors), 13L)
  rules <- lapply(ctors, function(nm) do.call(nm, args[[nm]] %||% list()))
  names(rules) <- ctors
  # the two rules kept out of the exports are described the same way
  rules$adaptive_trim <- rule_adaptive_trim()
  rules$ez_support <- rule_ez_support()
  cites <- list(
    rule_cutoff = c("ratcliff1993", "ulrich1994"),
    rule_sd = "miller1991", rule_mad = c("leys2013", "miller1991"),
    rule_iqr = "tukey1977", rule_recursive = c("vanselst1994", "cousineau2010"),
    rule_ewma = c("vandekerckhove2007", "ratcliffkang2021"),
    rule_mixture = "wagenmakers2008"
  )
  for (nm in names(rules)) {
    rule <- rules[[nm]]
    expect_identical(attr(rule, "references"), cites[[nm]], info = nm)
    shown <- utils::capture.output(print(rule))
    expect_gt(length(shown), 1L)
    expect_no_match(shown, "No description available", info = nm)
    needs <- isTRUE(attr(rule, "needs_response"))
    rep <- report_screening(scr(rule, if (needs) rt_example$response))
    expect_no_match(rep$text, "the rule \"", info = nm)
    expect_identical(rep$notes, character(), info = nm)
    expect_no_error(utils::toBibtex(rep))
    expect_length(rep$bibliography, length(rep$references))
  }
})

test_that("the settings that change a rule's answer are in its wording", {
  said <- function(rule, response = NULL) {
    report_screening(scr(rule, response))$text
  }
  expect_match(
    said(rule_mixture("exgaussian")),
    "and an ex-Gaussian response time distribution, fitted by expectation",
    fixed = TRUE
  )
  expect_match(
    said(rule_mixture("invgaussian")),
    "and an inverse Gaussian response time distribution",
    fixed = TRUE
  )
  expect_match(
    said(rule_mixture("lognormal")), "and a lognormal response time",
    fixed = TRUE
  )
  expect_match(
    said(rule_ez_support(0.8), rt_example$response),
    "exclusion of trials below 0.8 times the closed-form EZ non-decision time",
    fixed = TRUE
  )
  expect_match(
    said(rule_ez_support(1, refit = FALSE), rt_example$response),
    "below the closed-form EZ non-decision time (experimental)",
    fixed = TRUE
  )
})

# --- rules built by 0.1.0 ---------------------------------------------------
#
# The fixture holds every rule the 0.1.0 constructors made (22 of them, three
# composites and two custom rules among them), the screens they produced on
# rt_example, and the printed lines, report text, keys and BibTeX that 0.1.0
# gave for each. It was written by 0.1.0 itself and is not regenerated.

old <- function() readRDS(test_path("fixtures", "rules-0.1.0.rds"))

# The one declared change to a frozen paragraph: the phrase 0.1.0 gave the
# hybrid, which credited the per-trial combination to the paper.
# Two more declared changes to what 0.1.0 printed: the hybrid's one-line
# description, and the entries for Miller (1991) and Ratcliff and Kang (2021)
# in the BibTeX, which now carry the title prefix and the issue the publishers
# give.
hybrid_print_now <- function(lines) {
  now <- sub(
    "average of the moving and modified recursive criteria.",
    "moving and modified recursive criteria, combined per trial.",
    lines,
    fixed = TRUE
  )
  stopifnot(!identical(now, lines))
  now
}

bibtex_now <- function(bib) {
  old_title <- paste0(
    "  title = {Reaction time analysis with outlier exclusion: ",
    "Bias varies with sample size},"
  )
  bib[bib == old_title] <- sub("{Reaction", "{Short Report: Reaction",
    old_title,
    fixed = TRUE
  )
  at <- which(bib == "  volume = {11},")
  for (i in rev(at)) {
    bib <- append(bib, c(number = "  number = {1},"), after = i)
  }
  bib
}

# Declared change of the sentence for staged rules: 0.1.0 said every stage was
# estimated on the trials the earlier stages left, and the print description
# said each stage was.
staged_print_now <- function(lines) {
  now <- sub(
    "each estimated on the trials the last one left",
    "each stage seeing the trials the last one left",
    lines,
    fixed = TRUE
  )
  stopifnot(!identical(now, lines))
  now
}

staged_phrase_now <- function(text) {
  now <- sub(
    ", each stage estimated on the trials the previous stages left",
    paste0(
      ", with every criterion that is estimated computed on the trials the ",
      "previous stages left"
    ),
    text,
    fixed = TRUE
  )
  stopifnot(!identical(now, text))
  now
}

hybrid_phrase_now <- function(text) {
  now <- sub(
    "the hybrid of the moving and modified recursive criteria of Van Selst",
    paste0(
      "a per-trial combination of the moving and modified recursive criteria ",
      "of Van Selst"
    ),
    text,
    fixed = TRUE
  )
  stopifnot(!identical(now, text))
  now
}

test_that("rules built by 0.1.0 print as they did", {
  o <- old()
  for (nm in names(o$rules)) {
    then <- o$prints[[nm]]
    if (nm == "recursive_hybrid") {
      then <- hybrid_print_now(then)
    }
    if (nm == "compose_then") {
      then <- staged_print_now(then)
    }
    expect_identical(
      utils::capture.output(print(o$rules[[nm]])), then,
      info = nm
    )
  }
})

test_that("screens saved by 0.1.0 report as they did", {
  o <- old()
  for (nm in names(o$screens)) {
    rep <- report_screening(o$screens[[nm]])
    then <- o$reports[[nm]]
    # the fixture predates the change of this rule's references, so that one
    # declared difference is applied before comparing
    if (nm == "mix_accuracy") {
      then$text <- sub(" and Liu et al. (2020)", "", then$text, fixed = TRUE)
      then$references <- "ratcliff2002"
      then$bibtex <- then$bibtex[1:10]
    }
    # and a screen saved by 0.1.0 now reports the hybrid with the corrected
    # phrase, since a saved rule carries no wording of its own
    if (nm == "recursive_hybrid") {
      then$text <- hybrid_phrase_now(then$text)
    }
    if (nm == "compose_then") {
      then$text <- staged_phrase_now(then$text)
    }
    expect_identical(rep$text, then$text, info = nm)
    expect_identical(rep$references, then$references, info = nm)
    # the one addition: a saved screen has no cell index
    expect_identical(
      rep$notes[seq_along(o$reports[[nm]]$notes)], o$reports[[nm]]$notes,
      info = nm
    )
    expect_match(rep$notes[length(rep$notes)], "cell index", info = nm)
    expect_null(rep$counts, info = nm)
    expect_identical(
      unclass(utils::toBibtex(rep)), bibtex_now(then$bibtex),
      info = nm
    )
  }
})

test_that("a rule built by 0.1.0 screens the way it did", {
  # the roster includes mixtures, which are fitted; all are lognormal, whose
  # M-step is closed-form, so the comparison is by decision: the nearest
  # posterior is 3.5e-3 from the 0.5 line, and moving the EM tolerance from
  # 1e-6 to 1e-13 shifts a posterior by 4.7e-4 at most and no decision
  o <- old()
  by <- list(participant = rt_example$id)
  for (nm in names(o$rules)) {
    needs <- nm %in% c("ewma", "mix_accuracy", "ez_support", "compose_all")
    got <- suppressWarnings(rt_screen(
      rt_example$rt, o$rules[[nm]],
      response = if (needs) rt_example$response, .by = by
    ))
    expect_identical(got$.keep, o$screens[[nm]]$.keep, info = nm)
    then <- o$reports[[nm]]$text
    if (nm == "mix_accuracy") {
      then <- sub(" and Liu et al. (2020)", "", then, fixed = TRUE)
    }
    if (nm == "recursive_hybrid") {
      then <- hybrid_phrase_now(then)
    }
    if (nm == "compose_then") {
      then <- staged_phrase_now(then)
    }
    expect_identical(report_screening(got)$text, then, info = nm)
  }
})

test_that("a rule built by 0.1.0 that reads accuracy still asks for it", {
  o <- old()
  expect_error(rt_screen(rt_example$rt, o$rules$ewma), "requires 'response'")
  expect_error(
    rt_screen(rt_example$rt, o$rules$mix_accuracy), "requires 'response'"
  )
  expect_error(
    rt_screen(rt_example$rt, rule_all(o$rules$ewma, rule_mad(2.5))),
    "requires 'response'"
  )
  expect_match(
    report_screening(o$screens$ewma)$text, "The screen read accuracy"
  )
})

# --- the reference data and the help pages ---------------------------------

test_that("the DOIs on the rule help pages are those of the references", {
  text <- help_text()
  # the installed help database names pages without the extension
  names(text) <- sub("\\.Rd$", "", names(text))
  pages <- c(
    "rules", "rule_hierarchical", "rules_compose", "rules_experimental"
  )
  expect_true(all(pages %in% names(text)))
  found <- unlist(regmatches(
    text[pages],
    gregexpr("10\\.[0-9]{4,9}/[^[:space:]{}<>\"\\\\,)]+", text[pages])
  ), use.names = FALSE)
  found <- tolower(unique(sub("[.]$", "", found)))
  # Listed on ?rule_mixture as related work; no rule cites it, and this test
  # then checks nothing about that DOI.
  found <- setdiff(found, "10.1177/0013164419895068")

  # every reference a rule can cite, read from what the report lists
  every_rule <- rule_all(
    rule_cutoff(0.2, 2), rule_mad(2.5), rule_sd(2.5), rule_iqr(),
    rule_sd(2.5, transform = "log"),
    rule_recursive("moving"), rule_ewma(),
    rule_mixture("lognormal", use_accuracy = TRUE), rule_mixture("exgaussian")
  )
  bib <- report_screening(scr(every_rule, rt_example$response))$bibliography
  stored <- tolower(unlist(lapply(seq_along(bib), function(i) bib[[i]]$doi)))
  expect_gt(length(stored), 5L)
  expect_setequal(found, stored)
  # and no stored entry is left out of what the rules cite
  in_data <- tolower(unlist(lapply(.ref_data, function(d) d$doi)))
  expect_setequal(found, in_data)
})

test_that("the help page sample is one the ex-Gaussian core misses", {
  # the page says what its example shows: in this one sample the ex-Gaussian
  # core flags none of a block of fast guesses and the lognormal core flags all
  # of them. A decision, not a fitted value, so it holds across platforms where
  # the optimiser's final parameters do not.
  withr::local_seed(7)
  rt <- c(rnorm(400, 0.45, 0.05) + rexp(400, 1 / 0.15), runif(40, 0.10, 0.20))
  guess <- rep(c(FALSE, TRUE), c(400, 40))
  share <- function(core) {
    mean(!rt_screen(rt, rule_mixture(core))$.keep[guess])
  }
  expect_lt(share("exgaussian"), 0.1)
  expect_gt(share("lognormal"), 0.9)
  # the page says "none" and "all"; the exact shares are the example's output
  skip_on_cran()
  expect_identical(share("exgaussian"), 0)
  expect_identical(share("lognormal"), 1)
})
