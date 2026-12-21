# The unit guard: milliseconds where seconds are expected, in the data or in a
# cutoff. Response times are written out, not generated.

rt_s <- c(0.41, 0.52, 0.48, 0.61, 0.55, 0.47, 0.50, 0.58)
rt_ms <- rt_s * 1000

unit_warnings <- function(expr) {
  seen <- list()
  withCallingHandlers(
    expr,
    rtprep_unit_warning = function(w) {
      seen[[length(seen) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  seen
}

test_that("a cutoff in milliseconds on second data warns and still drops all", {
  w <- unit_warnings(out <- rt_screen(rt_s, rule_cutoff(200, 3000)))
  expect_length(w, 1L)
  expect_match(conditionMessage(w[[1]]), "rule_cutoff(min = 200)",
    fixed = TRUE
  )
  expect_match(conditionMessage(w[[1]]), "median response time is 0.51",
    fixed = TRUE
  )
  expect_true(all(!out$.keep))
})

test_that("a whole cell removed in the right unit does not warn", {
  w <- unit_warnings(rt_screen(c(0.01, 0.012, 0.011), rule_cutoff(0.3)))
  expect_length(w, 0L)
})

test_that("the cutoff finding sees a cutoff inside a composite", {
  expect_length(
    unit_warnings(rt_screen(rt_s, rule_all(rule_cutoff(200), rule_mad(2.5)))),
    1L
  )
  expect_length(
    unit_warnings(rt_screen(rt_s, rule_then(rule_cutoff(200), rule_sd(2.5)))),
    1L
  )
})

test_that("a call raises one warning even with two findings", {
  w <- unit_warnings(rt_screen(rt_ms, rule_cutoff(0.2, 3)))
  expect_length(w, 1L)
  expect_match(conditionMessage(w[[1]]), "look like milliseconds")
  expect_match(conditionMessage(w[[1]]), "rule_cutoff(max = 3)", fixed = TRUE)
})

test_that("the median decides, so one slow trial does not warn", {
  expect_length(
    unit_warnings(rt_screen(c(0.3, 0.4, 0.5, 12), rule_none())), 0L
  )
  expect_length(
    unit_warnings(rt_screen(c(300, 400, 500), rule_none())), 1L
  )
})

test_that("the data finding starts at a median above 10", {
  expect_length(unit_warnings(rt_screen(c(9, 10, 11), rule_none())), 0L)
  expect_length(unit_warnings(rt_screen(c(10.5, 11, 12), rule_none())), 1L)
  # tens of milliseconds are still milliseconds
  expect_length(unit_warnings(rt_screen(c(30, 40, 50), rule_none())), 1L)
})

test_that("ez_ddm() warns for a mean in milliseconds, and not in seconds", {
  w <- unit_warnings(out <- ez_ddm(533, 62000, 0.9, 100))
  expect_length(w, 1L)
  expect_match(conditionMessage(w[[1]]), "divide 'mean_rt' by 1000",
    fixed = TRUE
  )
  expect_false(anyNA(out$drift))
  expect_length(unit_warnings(ez_ddm(0.533, 0.062, 0.9, 100)), 0L)
})

test_that("screen_compare() warns once, not once per rule", {
  w <- unit_warnings(
    screen_compare(rt_ms, list(rule_none(), rule_sd(2.5), rule_mad(2.5)))
  )
  expect_length(w, 1L)
})

test_that("a grouped pipeline warns once within the quiet period", {
  skip_if_not_installed("dplyr")
  dat <- data.frame(g = rep(1:20, each = 4), rt = rep(rt_ms[1:4], 20))
  count <- function(interval) {
    withr::local_options(rtprep.unit_warning_interval = interval)
    .unit_state$data <- NULL
    n <- 0L
    # dplyr collects the warnings of a verb, so the handler goes around the
    # rtprep call
    dplyr::mutate(
      dat,
      withCallingHandlers(
        rt_screen(rt, rule_none()),
        rtprep_unit_warning = function(w) {
          n <<- n + 1L
          invokeRestart("muffleWarning")
        }
      ),
      .by = g
    )
    n
  }
  expect_identical(count(60), 1L)
  expect_identical(count(0), 20L)
})

test_that("the quiet period ends", {
  # a long interval, so that a stall between the two calls cannot end it
  withr::local_options(rtprep.unit_warning_interval = 60)
  .unit_state$data <- NULL
  n <- 0L
  call <- function() {
    withCallingHandlers(
      rt_screen(rt_ms, rule_none()),
      rtprep_unit_warning = function(w) {
        n <<- n + 1L
        invokeRestart("muffleWarning")
      }
    )
  }
  call()
  call()
  expect_identical(n, 1L)
  # the last occurrence is two intervals ago, as if the period had run out
  .unit_state$data <- .unit_state$data - 120
  call()
  expect_identical(n, 2L)
})

test_that("ez_ddm() warns inside the quiet period of a warned screen", {
  withr::local_options(rtprep.unit_warning_interval = 60)
  .unit_state$data <- NULL
  .unit_state$ez_ddm <- NULL
  w <- unit_warnings({
    rt_screen(rt_ms, rule_none())
    ez_ddm(533, 62000, 0.9, 100)
  })
  expect_length(w, 2L)
  expect_match(conditionMessage(w[[2]]), "divide 'mean_rt' by 1000",
    fixed = TRUE
  )
  # its own mistake is still quiet when it repeats within the period
  expect_length(unit_warnings(ez_ddm(533, 62000, 0.9, 100)), 0L)
  expect_length(unit_warnings(rt_screen(rt_ms, rule_none())), 0L)
})

test_that("the class silences the unit warning and nothing else", {
  expect_no_warning(
    suppressWarnings(rt_screen(rt_ms, rule_none()),
      classes = "rtprep_unit_warning"
    )
  )
  expect_warning(
    suppressWarnings(
      {
        warning("another")
        rt_screen(rt_ms, rule_none())
      },
      classes = "rtprep_unit_warning"
    ),
    "another"
  )
})

test_that("a malformed interval option is an error naming the option", {
  withr::local_options(rtprep.unit_warning_interval = "a")
  expect_error(rt_screen(rt_ms, rule_none()), "rtprep.unit_warning_interval")
  withr::local_options(rtprep.unit_warning_interval = -1)
  expect_error(rt_screen(rt_ms, rule_none()), "rtprep.unit_warning_interval")
})
