# Extracted from test-summary.R:351

# prequel ----------------------------------------------------------------------
summary_data <- function(n_core = 300, n_contam = 30, seed = 51) {
  d <- exg_contaminated(n_core, n_contam, seed = seed)
  d$correct <- c(rbinom(n_core, 1, 0.85), rbinom(n_contam, 1, 0.5))
  d[c("rt", "correct", "contaminant")]
}

# test -------------------------------------------------------------------------
withr::local_seed(3)
id <- rep(1:4, each = 60)
x <- stats::rlnorm(240, -0.6, 0.4)
hits <- function(...) {
    msgs <- character(0)
    withCallingHandlers(
      rt_summary(x, method = "mixture", distribution = "lognormal",
                 bound = c(0.1, 0.6), ...),
      warning = function(w) {
        msgs <<- c(msgs, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    grep("exclude observed trials", msgs, value = TRUE)
  }
expect_length(hits(.by = id), 1L)
expect_match(hits(.by = id), "in 4 group\\(s\\)")
resp <- stats::rbinom(240, 1, 0.8)
msgs <- character(0)
withCallingHandlers(
    rt_summary(x, resp, version = "4par", method = "mixture",
               distribution = "lognormal", bound = c(0.1, 0.6)),
    warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
expect_length(grep("exclude observed trials", msgs), 1L)
