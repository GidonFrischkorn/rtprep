# What a seed returns from the two generators, frozen in
# fixtures/generator-reference.rds as the released code returned it, and the
# shipped example data rebuilt from their seed. The tests of the generators'
# distributions pass when the order of the draws changes; these do not, and a
# changed order changes every data set a user has generated from a seed. An
# entry changes only with a declared change of what its call must return, and
# the fixture is then rebuilt by fixtures/make-generator-reference.R.
#
# Columns that come from draws and counting alone (responses, contaminant
# flags, process labels, ids, conditions, trial numbers), the column names,
# the types and the number of rows are compared exactly on every platform.
# Columns of type double (response times, the true parameters, the rates) are
# computed in floating point, where platforms can differ in the last bit:
# they are compared to an absolute 1e-8 everywhere and bit for bit off CRAN. A
# changed order of draws moves response times by milliseconds or more, so the
# tolerant comparison fails on it as the exact one does. How far platforms
# differ in these columns has not been measured, so the tolerance rests on no
# measured spread. Attributes of a returned data frame and its row names are
# not compared, so neither is frozen.

reference <- readRDS(test_path("fixtures", "generator-reference.rds"))
calls <- .generator_calls()

expect_frozen_trials <- function(tolerance) {
  for (name in names(calls)) {
    got <- .reference_value(name, calls[[name]])
    expect_identical(
      .frame_differences(got, reference[[name]], tolerance), character(),
      label = paste0("what differs from the fixture in '", name, "'")
    )
  }
}

# The build script of the example data is not part of the built package, so
# a check cannot read it and this repeats its construction. The two are
# changed together or not at all.
build_rt_example <- function() {
  participants <- data.frame(
    id = c("p1", "p2", "p3", "p4"),
    ability = c(0.85, 0.95, 1.05, 1.20),
    contam_rate = c(0.02, 0.05, 0.10, 0.15)
  )
  conditions <- data.frame(
    condition = c("hard", "easy"),
    drift_base = c(1.5, 1.9)
  )
  n_per_cell <- 100L
  cells <- merge(participants, conditions)
  cells <- cells[order(cells$id, cells$condition), ]

  built <- do.call(rbind, lapply(seq_len(nrow(cells)), function(i) {
    cell <- cells[i, ]
    true_drift <- cell$ability * cell$drift_base
    d <- r_contaminated(
      n_per_cell,
      generator = "ddm", process = "mixed", rate = cell$contam_rate,
      par = list(drift = true_drift, bound = 1.2, ndt = 0.30)
    )
    data.frame(
      id = cell$id,
      condition = cell$condition,
      trial = seq_len(n_per_cell),
      rt = d$rt,
      response = d$response,
      contaminant = d$contaminant,
      process = d$process,
      true_drift = true_drift,
      contam_rate = cell$contam_rate,
      stringsAsFactors = FALSE
    )
  }))
  built$condition <- factor(built$condition, levels = c("hard", "easy"))
  row.names(built) <- NULL
  built
}

rebuilt_rt_example <- function() {
  withr::with_seed(
    20260905, build_rt_example(),
    .rng_kind = "Mersenne-Twister", .rng_normal_kind = "Inversion",
    .rng_sample_kind = "Rejection"
  )
}

test_that("the fixture holds one entry for each specified call", {
  expect_identical(names(reference), names(calls))
})

test_that("seeded generator calls return the frozen trials", {
  expect_frozen_trials(tolerance = 1e-8)
})

test_that("seeded generator calls return the frozen trials bit for bit", {
  skip_on_cran()
  expect_frozen_trials(tolerance = 0)
})

test_that("the same seed gives the same trials", {
  draw <- function() withr::with_seed(5, r_contaminated(40))
  expect_identical(draw(), draw())
})

test_that("rt_example is what its seed and its call generate", {
  expect_identical(
    .frame_differences(rebuilt_rt_example(), rt_example, tolerance = 1e-8),
    character()
  )
})

test_that("rt_example is what its seed and its call generate, bit for bit", {
  skip_on_cran()
  expect_identical(
    .frame_differences(rebuilt_rt_example(), rt_example, tolerance = 0),
    character()
  )
})
