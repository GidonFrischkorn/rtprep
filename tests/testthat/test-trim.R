# rt_trim() composes rt_screen(), rt_describe(), rt_summary() and ez_ddm(), so
# its tests state what the composition must equal, written out by hand.

trim_by <- c("id", "condition")
trim_rule <- rule_then(rule_cutoff(0.15), rule_sd(2.5))

# Cells of 12 trials: one with every trial slow, one of error trials only.
trim_cells <- function() {
  withr::local_seed(11, .local_envir = parent.frame())
  d <- data.frame(
    g = rep(c("a", "b", "c", "d"), each = 12),
    rt = c(
      runif(24, 0.4, 0.8), runif(12, 3, 4), runif(12, 0.4, 0.8)
    ),
    acc = c(rep(c(1, 1, 1, 0), 6), rep(1, 12), rep(0, 12))
  )
  d$acc[1:48 %in% c(5, 17)] <- NA
  d
}

# trimr's answers on its own example data, wide in ms, as a long table in s.
trimr_long <- function(wide) {
  conditions <- setdiff(names(wide), "participant")
  do.call(rbind, lapply(conditions, function(cond) {
    data.frame(
      participant = wide$participant, condition = cond,
      theirs = wide[[cond]] / 1000, stringsAsFactors = FALSE
    )
  }))
}

skip_without_trimr <- function() {
  skip_on_cran()
  skip_if_not_installed("trimr")
}

trimr_data <- function() {
  skip_without_trimr()
  ex <- trimr::exampleData
  ex$rt <- ex$rt / 1000
  ex$condition <- as.character(ex$condition)
  ex
}

trimr_rule <- rule_then(rule_cutoff(0.4005), rule_sd(2.5))

# Every bound of the trimr rows must be a value that no response time has,
# because trimr's bounds are strict and rtprep's inclusive.
test_that("the bounds of the trimr rows are values no response time has", {
  skip_without_trimr()
  rt <- trimr::exampleData$rt
  expect_false(any(rt == 400.5))
  expect_true(any(rt < 400.5))
  expect_false(any(rt == 1998.5))
})

compare_trimr <- function(rule, theirs, stat = "mean_rt") {
  ex <- trimr_data()
  ours <- rt_trim(
    ex, rule,
    .by = c("participant", "condition"), accuracy = "accuracy",
    stats = sub("_rt$", "", stat)
  )
  merged <- merge(ours, theirs, by = c("participant", "condition"))
  expect_identical(nrow(merged), 64L)
  expect_equal(merged[[stat]] * 1000, merged$theirs * 1000, tolerance = 1e-9)
}

test_that("rt_trim() gives the 64 cell means of trimr's sdTrim()", {
  skip_without_trimr()
  theirs <- trimr::sdTrim(
    trimr::exampleData,
    minRT = 400.5, sd = 2.5, digits = 12
  )
  compare_trimr(trimr_rule, trimr_long(theirs))
})

test_that("rt_trim() gives the cell means of trimr's absoluteRT()", {
  skip_without_trimr()
  theirs <- trimr::absoluteRT(
    trimr::exampleData,
    minRT = 400.5, maxRT = 1998.5, digits = 12
  )
  compare_trimr(rule_cutoff(0.4005, 1.9985), trimr_long(theirs))
})

# trimr's mean path removes the extreme trial by value and so drops every tied
# copy, where its raw path and rtprep remove one trial (see test-equivalence.R).
# exampleData has integer milliseconds, and one cell (participant 4, Repeat)
# has such a tie, so the means are those of trimr's raw trials.
test_that("rt_trim() keeps the trials of trimr's modifiedRecursive(), raw", {
  skip_without_trimr()
  raw <- trimr::modifiedRecursive(
    trimr::exampleData,
    minRT = 400.5, returnType = "raw"
  )
  by_cell <- aggregate(rt ~ participant + condition, raw, mean)
  theirs <- data.frame(
    participant = by_cell$participant,
    condition = as.character(by_cell$condition),
    theirs = by_cell$rt / 1000
  )
  compare_trimr(
    rule_then(rule_cutoff(0.4005), rule_recursive("modified")), theirs
  )
})

test_that("rt_trim() gives the cell means of trimr's nonRecursive()", {
  skip_without_trimr()
  theirs <- trimr::nonRecursive(
    trimr::exampleData,
    minRT = 400.5, digits = 12
  )
  compare_trimr(
    rule_then(rule_cutoff(0.4005), rule_recursive("moving")),
    trimr_long(theirs)
  )
})

test_that("rt_trim() gives the cell medians of trimr's returnType = 'median'", {
  skip_without_trimr()
  theirs <- trimr::sdTrim(
    trimr::exampleData,
    minRT = 400.5, sd = 2.5, returnType = "median", digits = 12
  )
  compare_trimr(trimr_rule, trimr_long(theirs), stat = "median_rt")
})

test_that("output = 'data' keeps every row and trimr's raw rows", {
  ex <- trimr_data()
  raw <- trimr::sdTrim(
    trimr::exampleData,
    minRT = 400.5, sd = 2.5, returnType = "raw"
  )
  out <- rt_trim(
    ex, trimr_rule,
    .by = c("participant", "condition"), accuracy = "accuracy",
    output = "data"
  )
  expect_identical(nrow(out), nrow(ex))
  expect_identical(out$rt, ex$rt)
  kept <- out[out$.keep, ]
  expect_identical(nrow(kept), nrow(raw))
  in_order <- function(d, rt) d[order(d$participant, d$condition, rt), ]
  kept <- in_order(kept, kept$rt)
  raw <- in_order(raw, raw$rt)
  expect_identical(round(kept$rt * 1000), as.numeric(raw$rt))
  expect_identical(kept$participant, raw$participant)
  expect_identical(as.character(kept$condition), as.character(raw$condition))
  wrong <- out[out$accuracy == 0, ]
  expect_true(all(wrong$.reason == "error"))
  expect_false(any(wrong$.keep))
  expect_true(all(is.na(wrong$.prob)))
})

test_that("rt_trim() equals the four steps it replaces, written out", {
  by <- c("id", "condition")
  right <- rt_example[rt_example$response == 1, ]
  scr <- rt_screen(right$rt, trim_rule, .by = right[by])
  left <- right[scr$.keep, ]
  hand <- rt_describe(left$rt, .by = left[by])
  # a different order of the keys than the call has: matched by key
  hand <- hand[order(as.character(hand$condition), hand$id), ]

  out <- rt_trim(
    rt_example, trim_rule,
    .by = by, accuracy = "response"
  )
  out <- out[order(as.character(out$condition), out$id), ]
  expect_identical(out$id, hand$id)
  expect_equal(out$mean_rt, hand$mean_rt)
  expect_equal(out$median_rt, hand$median_rt)
  expect_equal(out$sd_rt, hand$sd_rt)
  expect_equal(out$n_trials, hand$n_trials)
  removed <- tapply(!scr$.keep, list(right$id, right$condition), sum)
  expect_equal(
    out$n_removed, removed[cbind(out$id, as.character(out$condition))],
    ignore_attr = TRUE
  )
})

test_that("a cell whose trials are all removed keeps its row", {
  d <- trim_cells()
  out <- rt_trim(d, rule_cutoff(0.15, 2), .by = "g", rt = "rt")
  row <- out[out$g == "c", ]
  expect_identical(nrow(row), 1L)
  expect_identical(row$n_removed, row$n_screened)
  expect_identical(row$n_trials, 0L)
  expect_true(is.na(row$mean_rt))
  expect_identical(sort(out$g), c("a", "b", "c", "d"))
})

test_that("a cell of error trials only keeps its row", {
  d <- trim_cells()
  out <- rt_trim(d, rule_cutoff(0.15, 2), .by = "g", accuracy = "acc")
  row <- out[out$g == "d", ]
  expect_identical(nrow(row), 1L)
  expect_identical(row$n_screened, 0L)
  expect_true(is.na(row$mean_rt))
})

test_that("rt_trim() asks for the cells, and for character(0) as one cell", {
  d <- trim_cells()
  expect_error(rt_trim(d, rule_sd(2.5)), "\\.by.*character\\(0\\)")
  one <- rt_trim(d, rule_sd(2.5), .by = character(0))
  expect_identical(nrow(one), 1L)
  expect_false(any(c("g", "rt") %in% names(one)))
  expect_identical(names(one)[1:3], c("n_screened", "n_removed", "n_trials"))
})

test_that("a misspelt column is named in the error", {
  d <- trim_cells()
  expect_error(rt_trim(d, rule_sd(2.5), .by = "partcipant"), "'partcipant'")
  expect_error(rt_trim(d, rule_sd(2.5), .by = "g", rt = "rtt"), "'rtt'")
})

test_that("output = 'data' refuses a column it would overwrite", {
  d <- trim_cells()
  d$.keep <- TRUE
  expect_error(rt_trim(d, rule_sd(2.5), .by = "g", output = "data"), "\\.keep")
  expect_no_error(rt_trim(d, rule_sd(2.5), .by = "g"))
})

test_that("a rule that reads accuracy needs accuracy and errors = 'screen'", {
  d <- trim_cells()
  expect_error(rt_trim(d, rule_ewma(0.1), .by = "g"), "accuracy")
  expect_error(
    rt_trim(d, rule_ewma(0.1), .by = "g", accuracy = "acc"),
    "errors = \"screen\""
  )
  expect_no_error(rt_trim(
    d, rule_ewma(0.1), .by = "g", accuracy = "acc", errors = "screen"
  ))
})

test_that("milliseconds raise the unit warning once", {
  withr::local_options(rtprep.unit_warning_interval = 0)
  d <- trim_cells()
  d$rt <- d$rt * 1000
  seen <- 0L
  withCallingHandlers(
    rt_trim(d, rule_cutoff(0.15, 3), .by = "g"),
    rtprep_unit_warning = function(w) {
      seen <<- seen + 1L
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(seen, 1L)
})

test_that("no accuracy is computed while error trials are excluded", {
  out <- rt_trim(rt_example, trim_rule, .by = trim_by, accuracy = "response")
  expect_false(any(c("accuracy", "n_correct", "n_error") %in% names(out)))
})

test_that("accuracy is computed over the trials that remain after trimming", {
  # 10 correct trials and 2 error trials remain; 1 correct and 1 error trial
  # are beyond the cutoff, so accuracy over all trials would be 11 / 14
  d <- data.frame(
    g = "a",
    rt = c(seq(0.40, 0.49, by = 0.01), 3.0, 0.5, 0.6, 4.0),
    acc = c(rep(1, 11), 0, 0, 0)
  )
  out <- rt_trim(
    d, rule_cutoff(0.15, 2), .by = "g", accuracy = "acc", errors = "screen"
  )
  expect_identical(out$n_correct, 10L)
  expect_identical(out$n_error, 2L)
  expect_equal(out$accuracy, 10 / 12)
  expect_identical(out$n_screened, 14L)
  expect_identical(out$n_removed, 2L)
})

test_that("the report states the error trials taken out beforehand", {
  out <- rt_trim(rt_example, trim_rule, .by = trim_by, accuracy = "response")
  n_error <- sum(rt_example$response == 0)
  text <- as.character(report_screening(out))
  expect_match(text, paste0("A further ", n_error, " of 800 trials"))
  expect_false(grepl("passed through the screen", text, fixed = TRUE))
})

test_that("the report is the screen's paragraph but for the error clause", {
  out <- rt_trim(rt_example, trim_rule, .by = trim_by, accuracy = "response")
  right <- rt_example[rt_example$response == 1, ]
  manual <- rt_screen(right$rt, trim_rule, .by = right[trim_by])
  ours <- as.character(report_screening(out))
  theirs <- as.character(report_screening(manual))
  ours <- sub(
    "A further .*? excluded before screening[^.]*\\. ", "", ours,
    perl = TRUE
  )
  theirs <- sub("The criteria did not read accuracy[^.]*\\. ", "", theirs)
  expect_identical(ours, theirs)
  expect_false(identical(
    as.character(report_screening(out)), as.character(report_screening(manual))
  ))
})

test_that("errors screened with the correct trials keep the old sentence", {
  out <- rt_trim(
    rt_example, rule_mad(2.5),
    .by = trim_by, accuracy = "response", errors = "screen"
  )
  text <- as.character(report_screening(out))
  expect_match(text, "passed through the screen", fixed = TRUE)
  expect_false(grepl("A further", text, fixed = TRUE))
})

test_that("output = 'ez' holds the summary statistics and the parameters", {
  by <- trim_by
  out <- rt_trim(
    rt_example, rule_mad(2.5),
    .by = by, accuracy = "response", errors = "screen", output = "ez"
  )
  scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = rt_example[by])
  left <- rt_example[scr$.keep, ]
  hand <- rt_summary(left$rt, left$response, .by = left[by])
  key <- function(x) paste(x$id, x$condition)
  hand <- hand[match(key(out), key(hand)), ]
  for (nm in names(hand)[-(1:2)]) {
    expect_equal(out[[nm]], hand[[nm]], info = nm)
  }
  params <- ez_ddm(
    hand$mean_rt, hand$var_rt, n_trials = hand$n_trials, n_upper = hand$n_upper
  )
  for (nm in names(params)) {
    expect_equal(out[[nm]], params[[nm]], info = nm)
  }
  expect_identical(
    names(out)[1:4], c("id", "condition", "n_screened", "n_removed")
  )
  expect_identical(
    names(out)[length(names(out)) - 3:0],
    c("drift", "bound", "ndt", "edge_corrected")
  )
})

test_that("output = 'ez' sends s to ez_ddm() only, 4par included", {
  by <- trim_by
  out <- rt_trim(
    rt_example, rule_mad(2.5),
    .by = by, accuracy = "response", errors = "screen", output = "ez",
    version = "4par", s = 0.1
  )
  scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = rt_example[by])
  left <- rt_example[scr$.keep, ]
  hand <- rt_summary(left$rt, left$response, .by = left[by], version = "4par")
  key <- function(x) paste(x$id, x$condition)
  hand <- hand[match(key(out), key(hand)), ]
  params <- ez_ddm(
    hand$mean_rt_upper, hand$var_rt_upper,
    n_trials = hand$n_trials, n_upper = hand$n_upper, s = 0.1
  )
  for (nm in names(params)) {
    expect_equal(out[[nm]], params[[nm]], info = nm)
  }
  default_s <- rt_trim(
    rt_example, rule_mad(2.5),
    .by = by, accuracy = "response", errors = "screen", output = "ez",
    version = "4par"
  )
  expect_false(isTRUE(all.equal(out$drift, default_s$drift)))
  expect_equal(out$mean_rt_upper, default_s$mean_rt_upper)
})

test_that("output = 'ez' keeps a cell without trials, parameters missing", {
  d <- trim_cells()
  d$acc[is.na(d$acc)] <- 1
  expect_no_warning(
    out <- rt_trim(
      d, rule_cutoff(0.15, 2), .by = "g", accuracy = "acc",
      errors = "screen", output = "ez", min_trials = 1
    )
  )
  row <- out[out$g == "c", ]
  expect_identical(nrow(row), 1L)
  expect_identical(row$n_trials, 0L)
  expect_true(all(is.na(row[c("mean_rt", "var_rt", "drift", "bound", "ndt")])))
})

test_that("output = 'ez' names what it needs", {
  d <- trim_cells()
  expect_error(
    rt_trim(d, rule_sd(2.5), .by = "g", accuracy = "acc", output = "ez"),
    "errors = \"screen\""
  )
  expect_error(
    rt_trim(d, rule_sd(2.5), .by = "g", output = "ez"),
    "accuracy"
  )
})

test_that("an argument for rt_summary() is refused unless the output is 'ez'", {
  d <- trim_cells()
  expect_error(
    rt_trim(d, rule_sd(2.5), .by = "g", method = "robust"),
    "method"
  )
})

test_that("screen_fits() of a result is the fits of its screen", {
  out <- rt_trim(rt_example, trim_rule, .by = trim_by, accuracy = "response")
  fits <- screen_fits(out)
  expect_identical(fits, attr(attr(out, "screen"), "fits"))
  expect_identical(sum(fits$n_trials), sum(out$n_screened))
  expect_identical(sum(fits$n_dropped), sum(out$n_removed))
  # called as before, it screens
  expect_identical(
    screen_fits(rt_example$rt, rule_sd(2.5)),
    attr(rt_screen(rt_example$rt, rule_sd(2.5)), "fits")
  )
})

test_that("plot() of a result stops and opens no device", {
  before <- grDevices::dev.list()
  for (output in c("summary", "data")) {
    out <- rt_trim(
      rt_example, rule_mad(2.5),
      .by = trim_by, accuracy = "response", errors = "screen",
      output = output
    )
    expect_error(plot(out), "rt_screen\\(")
  }
  out <- rt_trim(
    rt_example, rule_mad(2.5),
    .by = trim_by, accuracy = "response", errors = "screen", output = "ez"
  )
  expect_error(plot(out), "rt_screen\\(")
  expect_identical(grDevices::dev.list(), before)
})

test_that("the reason 'error' reaches screen_counts() as a column of its own", {
  out <- rt_trim(
    rt_example, rule_mad(2.5),
    .by = trim_by, accuracy = "response", output = "data"
  )
  counts <- screen_counts(out$.keep, out$.reason)
  expect_identical(counts$n_error, sum(rt_example$response == 0))
})

test_that("a screen without error trials has no 'error' column", {
  scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = rt_example[trim_by])
  columns <- c(
    "n_trials", "n_dropped", "prop_dropped", "n_missing",
    "n_too_fast", "n_too_slow", "n_contaminant"
  )
  expect_identical(names(screen_counts(scr$.keep, scr$.reason)), columns)
  skip_if_not_installed("generics")
  tidied <- names(generics::tidy(scr))
  expect_identical(
    tidied[1:5], c(trim_by, "n_trials", "n_dropped", "prop_dropped")
  )
  expect_false("n_error" %in% tidied)
})

test_that("a tibble comes back as a tibble from output = 'data'", {
  skip_if_not_installed("tibble")
  out <- rt_trim(
    tibble::as_tibble(rt_example), rule_mad(2.5),
    .by = trim_by, output = "data"
  )
  expect_s3_class(out, "tbl_df")
  expect_identical(nrow(out), nrow(rt_example))
  expect_s3_class(
    rt_trim(tibble::as_tibble(rt_example), rule_mad(2.5), .by = trim_by),
    "data.frame"
  )
})

test_that("a probabilistic screen is random only through the seed", {
  go <- function() {
    withr::local_seed(1)
    rt_trim(
      rt_example, rule_mixture("lognormal"),
      .by = "condition", policy = "probabilistic", output = "data"
    )$.keep
  }
  expect_identical(go(), go())
})

test_that("a factor key keeps its levels and has no row for an unused one", {
  d <- trim_cells()
  d$g <- factor(d$g, levels = c("a", "b", "c", "d", "unused"))
  out <- rt_trim(d, rule_sd(2.5), .by = "g")
  expect_identical(levels(out$g), c("a", "b", "c", "d", "unused"))
  expect_false("unused" %in% as.character(out$g))
  expect_identical(nrow(out), 4L)
})

test_that("a trial without accuracy is not screened, whichever way errors go", {
  d <- trim_cells()
  for (errors in c("exclude", "screen")) {
    out <- rt_trim(
      d, rule_cutoff(0.15, 2), .by = "g", accuracy = "acc", errors = errors,
      output = "data"
    )
    expect_identical(out$.reason[is.na(d$acc)], rep("missing", 2))
  }
})

test_that("the table prints a header and the table", {
  out <- rt_trim(rt_example, trim_rule, .by = trim_by, accuracy = "response")
  printed <- capture.output(print(out))
  expect_match(printed[1], "^rt_trim: ")
  expect_match(printed[2], "n_screened")
})

test_that("a rule built from a model on the correct trials can be reported", {
  d <- rt_example
  d$log_rt <- log(d$rt)
  correct <- d$response == 1
  fit <- lm(log_rt ~ condition + id, data = d[correct, ])
  out <- rt_trim(
    d, rule_residual(fit, 2.5, keep = correct),
    .by = "id", accuracy = "response"
  )
  text <- as.character(report_screening(out))
  expect_match(text, "A further 108 of 800 trials")
  expect_match(text, "removed [0-9]+ of the 692 trials")
})

errors_data <- function(n_error) {
  data.frame(
    g = "a",
    rt = c(seq(0.40, 0.49, by = 0.01), 3.0, rep(0.5, n_error)),
    acc = c(rep(1, 11), rep(0, n_error))
  )
}

test_that("the report words the error trials at none, one and several", {
  text <- function(n_error, rule = rule_cutoff(0.15, 2)) {
    out <- rt_trim(errors_data(n_error), rule, .by = "g", accuracy = "acc")
    as.character(report_screening(out))
  }
  expect_match(
    text(0), "The data held no error trials to exclude before screening.",
    fixed = TRUE
  )
  expect_match(
    text(1),
    paste0(
      "A further 1 of 12 trials (8.3%) was an error trial and was excluded ",
      "before screening, so the criterion never saw it."
    ),
    fixed = TRUE
  )
  expect_match(
    text(2),
    paste0(
      "A further 2 of 13 trials (15.4%) were error trials and were excluded ",
      "before screening, so the criterion never saw them."
    ),
    fixed = TRUE
  )
  staged <- rule_then(rule_cutoff(0.15), rule_cutoff(0, 2))
  expect_match(text(2, staged), "so the criteria never saw them.", fixed = TRUE)
})

test_that("the attributes and the header count the error trials", {
  out <- rt_trim(errors_data(2), rule_cutoff(0.15, 2), .by = "g",
    accuracy = "acc"
  )
  expect_identical(attr(out, "trim")$n_errors_excluded, 2L)
  expect_identical(
    capture.output(print(out))[1],
    paste0(
      "rt_trim: cutoff(0.15, 2); 1 of 11 trials removed, ",
      "2 error trials excluded first"
    )
  )
  one <- rt_trim(errors_data(1), rule_cutoff(0.15, 2), .by = "g",
    accuracy = "acc"
  )
  expect_match(capture.output(print(one))[1], ", 1 error trial excluded first$")
  none <- rt_trim(errors_data(0), rule_cutoff(0.15, 2), .by = "g",
    accuracy = "acc"
  )
  expect_identical(
    capture.output(print(none))[1],
    "rt_trim: cutoff(0.15, 2); 1 of 11 trials removed"
  )
})

test_that("a subset of a result prints without header and is not reported", {
  out <- rt_trim(rt_example, trim_rule, .by = trim_by, accuracy = "response")
  part <- out[out$n_removed > 3, ]
  expect_lt(nrow(part), nrow(out))
  expect_false(any(grepl("^rt_trim: ", capture.output(print(part)))))
  expect_error(report_screening(part), "subset or filtered")
  expect_match(capture.output(print(out))[1], "^rt_trim: ")
  expect_no_error(report_screening(out))

  rows <- rt_trim(
    rt_example, rule_mad(2.5), .by = trim_by, accuracy = "response",
    output = "data"
  )
  expect_error(report_screening(rows[rows$.keep, ]), "subset or filtered")
  skip_if_not_installed("dplyr")
  filtered <- dplyr::filter(out, .data$id == "p1")
  expect_error(report_screening(filtered), "subset or filtered")
})

test_that("a result without its screen is not reported", {
  out <- rt_trim(rt_example, trim_rule, .by = trim_by, accuracy = "response")
  attr(out, "screen") <- NULL
  expect_error(report_screening(out), "subset or filtered")
  expect_error(screen_fits(out), "no longer carries")
})

test_that("a data.table input keeps working with output = 'data'", {
  skip_if_not_installed("data.table")
  dt <- data.table::as.data.table(rt_example)
  out <- rt_trim(
    dt, rule_mad(2.5), .by = trim_by, accuracy = "response", output = "data"
  )
  expect_s3_class(out, "data.table")
  aware <- asNamespace("data.table")
  kept <- eval(quote(out[.keep == TRUE]), list(out = out), aware)
  expect_identical(nrow(kept), sum(out$.keep))
  counted <- eval(quote(out[, .N, by = .reason]), list(out = out), aware)
  expect_identical(sum(counted$N), nrow(rt_example))
})

test_that("a grouped tibble is grouped by .by alone", {
  skip_if_not_installed("dplyr")
  grouped <- dplyr::group_by(dplyr::as_tibble(rt_example), trial)
  out <- rt_trim(grouped, rule_mad(2.5), .by = trim_by)
  expect_identical(nrow(out), 8L)
})

test_that("screen_fits() of a result takes nothing else", {
  out <- rt_trim(rt_example, trim_rule, .by = trim_by, accuracy = "response")
  expect_error(screen_fits(out, rule_sd(1)), "alone")
  expect_error(screen_fits(out, .by = "id"), "alone")
})

test_that("a name in ... that rt_summary() does not know is refused", {
  expect_error(
    rt_trim(
      rt_example, rule_mad(2.5), .by = trim_by, accuracy = "response",
      errors = "screen", output = "ez", vers = "4par"
    ),
    "'vers'"
  )
  expect_error(
    rt_trim(
      rt_example, rule_mad(2.5), trim_by, "rt", "response", "screen", "ez", 0.1
    ),
    "unnamed"
  )
})

test_that("a rule fitted to the error trials too is refused under 'exclude'", {
  d <- rt_example
  d$log_rt <- log(d$rt)
  fit <- lm(log_rt ~ condition + id, data = d)
  rule <- rule_residual(fit, 2.5)
  expect_error(
    rt_trim(d, rule, .by = "id", accuracy = "response"),
    "errors = \"exclude\""
  )
  expect_no_error(rt_trim(
    d, rule, .by = "id", accuracy = "response", errors = "screen"
  ))
})

test_that("a missing key gives a row with nothing screened", {
  d <- trim_cells()
  d$g[1:3] <- NA
  out <- rt_trim(d, rule_cutoff(0.15, 2), .by = "g")
  row <- out[is.na(out$g), ]
  expect_identical(nrow(row), 1L)
  expect_identical(row$n_screened, 0L)
})

test_that("a screen is random only through the seed", {
  go <- function(seed) {
    withr::local_seed(seed)
    rt_trim(
      rt_example, rule_mixture("lognormal"), .by = "condition",
      policy = "probabilistic", output = "data"
    )$.keep
  }
  expect_false(identical(go(1), go(2)))
})

test_that("the arguments are checked in order", {
  d <- trim_cells()
  expect_error(rt_trim(d[0, ], rule_sd(2.5), .by = "g"), "'data'")
  expect_error(rt_trim(list(1), rule_sd(2.5), .by = "g"), "'data'")
  expect_error(rt_trim(d, "sd", .by = "g"), "'rule'")
})

test_that("accuracy may be logical or text", {
  d <- errors_data(2)
  by_number <- rt_trim(d, rule_cutoff(0.15, 2), .by = "g", accuracy = "acc",
    errors = "screen"
  )
  d$acc <- d$acc == 1
  by_logical <- rt_trim(d, rule_cutoff(0.15, 2), .by = "g", accuracy = "acc",
    errors = "screen"
  )
  d$acc <- ifelse(d$acc, "correct", "error")
  by_text <- rt_trim(d, rule_cutoff(0.15, 2), .by = "g", accuracy = "acc",
    errors = "screen"
  )
  expect_equal(by_logical[], by_number[], ignore_attr = TRUE)
  expect_equal(by_text[], by_number[], ignore_attr = TRUE)
})
