# The per-cell table of a report and the cell index a screen stores. Ten
# trials in four cells and one trial whose key is missing, tallied by hand.

id <- c(1, 1, 1, 1, 2, 2, 2, NA, 2, 1)
cond <- c("a", "a", "b", "b", "a", "a", "a", "a", "b", "b")
rt <- c(0.5, 0.05, 0.6, NA, 0.5, 2, 0.6, 0.5, 0.5, 0.5)
rule <- rule_cutoff(0.2, 1)
by <- data.frame(id = id, cond = cond)

expected_counts <- function(names = c("id", "cond")) {
  out <- data.frame(
    id = c(1, 1, 2, 2, NA), cond = c("a", "b", "a", "b", NA),
    n_trials = c(2L, 2L, 3L, 1L, 0L), n_dropped = c(1L, 0L, 1L, 0L, 0L),
    prop_dropped = c(0.5, 0, 1 / 3, 0, NA), n_missing = c(0L, 1L, 0L, 0L, 1L),
    n_too_fast = c(1L, 0L, 0L, 0L, 0L), n_too_slow = c(0L, 0L, 1L, 0L, 0L),
    n_contaminant = 0L
  )
  names(out)[1:2] <- names
  out
}

test_that("the report of a screen carries the per-cell counts", {
  scr <- rt_screen(rt, rule, .by = by)
  expect_equal(report_screening(scr)$counts, expected_counts())
})

test_that("the data frame method gives the same table through mutate()", {
  scr <- rt_screen(rt, rule, .by = by)
  dat <- cbind(by, as.data.frame(scr))
  from_columns <- report_screening(dat, rule, groups = c("id", "cond"))$counts
  expect_equal(from_columns, expected_counts())
  expect_equal(from_columns, report_screening(scr)$counts)
})

test_that("the screen stores each trial's cell and the cells' keys", {
  scr <- rt_screen(rt, rule, .by = by)
  expect_identical(
    attr(scr, "group_id"), c(1L, 1L, 2L, 2L, 3L, 3L, 3L, NA, 4L, 2L)
  )
  keys <- attr(scr, "group_keys")
  expect_identical(keys$id, c(1, 1, 2, 2))
  expect_identical(keys$cond, c("a", "b", "a", "b"))
  expect_null(attr(rt_screen(rt, rule), "group_keys"))
})

test_that("row subsetting drops the cell index, column subsetting keeps it", {
  scr <- rt_screen(rt, rule, .by = by)
  expect_null(attr(scr[scr$.keep, ], "group_id"))
  expect_null(attr(as.data.frame(scr), "group_id"))
  cols <- scr[, c(".keep", ".prob", ".rule", ".reason")]
  expect_false(is.null(attr(cols, "group_id")))
  expect_false(is.null(attr(cols, "group_keys")))
})

test_that("groups names the key columns of an unnamed grouping", {
  scr <- rt_screen(rt, rule, .by = list(id, cond))
  out <- report_screening(scr, groups = c("participant", "condition"))$counts
  expect_named(out[1:2], c("participant", "condition"))
  expect_equal(out, expected_counts(c("participant", "condition")))
})

test_that("a screen without the index has no counts and says so", {
  scr <- rt_screen(rt, rule, .by = by)
  attr(scr, "group_id") <- NULL
  rep <- report_screening(scr)
  expect_null(rep$counts)
  expect_match(paste(rep$notes, collapse = " "), "cell index")

  skip_if_not_installed("dplyr")
  sorted <- dplyr::arrange(rt_screen(rt, rule, .by = by), .prob)
  expect_null(report_screening(sorted)$counts)
})

test_that("what the report already returned is unchanged", {
  rep <- report_screening(rt_screen(rt, rule, .by = by))
  expect_named(rep$cells, c("n", "fitted", "min", "max"))
  expect_identical(rep$cells$n, 4L)
  expect_identical(nrow(rep$fits), 4L)
})

# --- a report never fails because of its counts -----------------------------

test_that("a key named like a count column reports, without counts", {
  for (name in c("n_trials", "prop_dropped", "n_missing")) {
    key <- stats::setNames(data.frame(id), name)
    scr <- rt_screen(rt, rule, .by = key)
    rep <- expect_no_error(report_screening(scr))
    expect_null(rep$counts, info = name)
    expect_match(paste(rep$notes, collapse = " "), "'counts' is NULL",
      info = name
    )
    expect_match(rep$text, "excluded", info = name)
  }
})

test_that("two grouping columns with one name report, without counts", {
  scr <- rt_screen(rt, rule, .by = list(a = id, a = cond))
  rep <- expect_no_error(report_screening(scr))
  expect_null(rep$counts)
})

test_that("the data frame method survives the same names", {
  scr <- rt_screen(rt, rule, .by = by)
  dat <- cbind(by, as.data.frame(scr))
  names(dat)[1] <- "n_trials"
  rep <- expect_no_error(report_screening(dat, rule, groups = "n_trials"))
  expect_null(rep$counts)
  expect_match(paste(rep$notes, collapse = " "), "'counts' is NULL")

  dat <- as.data.frame(scr)
  dat$.reason[!is.na(dat$.reason) & dat$.reason == "too_fast"] <- "dropped"
  rep <- expect_no_error(report_screening(dat, rule))
  expect_null(rep$counts)
})

test_that("an index that a join left in place on other rows gives no counts", {
  skip_if_not_installed("dplyr")
  cells <- rt_example[c("id", "condition")]
  scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = cells)
  scr$id <- rt_example$id
  scr$condition <- rt_example$condition
  other <- data.frame(id = c("p1", "p1", "p2", "p3"), q = 1:4)
  joined <- dplyr::inner_join(
    scr, other, by = "id", relationship = "many-to-many"
  )
  expect_identical(nrow(joined), nrow(scr))
  expect_false(is.null(attr(joined, "group_id")))

  rep <- report_screening(joined)
  expect_null(rep$counts)
  expect_match(paste(rep$notes, collapse = " "), "does not agree")

  # the untouched screen still has its counts
  expect_false(is.null(report_screening(scr)$counts))
})

# --- the note says what actually went wrong ---------------------------------

test_that("a screen that cannot be tabulated is not blamed on a name", {
  dat <- as.data.frame(rt_screen(rt, rule, .by = by))
  dat$.reason[dat$.keep & is.na(dat$.reason)][1] <- "too_slow"
  rep <- expect_no_error(report_screening(dat, rule))
  expect_null(rep$counts)
  note <- paste(rep$notes, collapse = " ")
  expect_match(note, "'counts' is NULL")
  expect_match(note, "do not come from the same screen")
  expect_no_match(note, "named like")
})

test_that("a name clash is still explained as one", {
  scr <- rt_screen(rt, rule, .by = stats::setNames(data.frame(id), "n_trials"))
  note <- paste(report_screening(scr)$notes, collapse = " ")
  expect_match(note, "named like one of its count columns")
})

# --- the counts and the fits are compared cell by cell, not row by row -------

test_that("the table is kept when the stored fits are in another order", {
  scr <- rt_screen(rt, rule, .by = by)
  fits <- attr(scr, "fits")
  attr(scr, "fits") <- fits[rev(seq_len(nrow(fits))), , drop = FALSE]
  rep <- report_screening(scr)
  expect_equal(rep$counts, expected_counts())
})

test_that("a cell the fits do not have is not accepted as an extra row", {
  scr <- rt_screen(rt, rule, .by = by)
  keys <- attr(scr, "group_keys")
  ids <- attr(scr, "group_id")
  # trial 4 has no response time; move it into a cell of its own
  attr(scr, "group_keys") <- rbind(
    keys, data.frame(id = 3, cond = "z")
  )
  ids[4] <- 5L
  attr(scr, "group_id") <- ids
  rep <- report_screening(scr)
  expect_null(rep$counts)
  expect_match(paste(rep$notes, collapse = " "), "does not agree")
})

# --- what the agreement check must catch ------------------------------------

tampered <- function(change) {
  scr <- rt_screen(rt, rule, .by = by)
  change(scr)
}

test_that("a screen whose cell labels collide keeps its counts", {
  rt2 <- c(0.5, 0.05, 0.6, 0.5, 0.5, 2)
  a <- c("a.b", "a.b", "a", "a", "a.b", "a")
  b <- c("c", "c", "b.c", "b.c", "c", "b.c")
  scr <- rt_screen(rt2, rule, .by = list(a, b))
  expect_identical(anyDuplicated(attr(scr, "fits")$.group), 2L)
  rep <- report_screening(scr)
  expect_identical(nrow(rep$counts), 2L)
  expect_identical(rep$counts$n_trials, c(3L, 3L))
})

test_that("a stored index without keys does not make a report fail", {
  scr <- rt_screen(rt, rule, .by = by)
  attr(scr, "group_keys") <- NULL
  rep <- expect_no_error(report_screening(scr))
  expect_null(rep$counts)
  expect_match(paste(rep$notes, collapse = " "), "does not agree")
})

test_that("a trial the index puts in the missing-key cell is not accepted", {
  scr <- tampered(function(s) {
    # trial 1 leaves its cell, and the fits are edited to agree with that
    ids <- attr(s, "group_id")
    ids[1] <- NA_integer_
    attr(s, "group_id") <- ids
    f <- attr(s, "fits")
    f$n_trials[1] <- f$n_trials[1] - 1L
    attr(s, "fits") <- f
    s
  })
  rep <- report_screening(scr)
  expect_null(rep$counts)
  expect_match(paste(rep$notes, collapse = " "), "does not agree")
})

test_that("a cell the counts do not have is not matched to another", {
  scr <- tampered(function(s) {
    f <- attr(s, "fits")
    f$.group[1] <- "elsewhere"
    attr(s, "fits") <- f
    s
  })
  expect_null(report_screening(scr)$counts)
})

test_that("a different number of drops alone is a mismatch", {
  scr <- tampered(function(s) {
    f <- attr(s, "fits")
    f$n_dropped[2] <- f$n_dropped[2] + 1L
    attr(s, "fits") <- f
    s
  })
  expect_null(report_screening(scr)$counts)
})

test_that("a different number of trials alone is a mismatch", {
  scr <- tampered(function(s) {
    f <- attr(s, "fits")
    f$n_trials[2] <- f$n_trials[2] + 1L
    attr(s, "fits") <- f
    s
  })
  expect_null(report_screening(scr)$counts)
})
