# Extracted from test-summary.R:312

# prequel ----------------------------------------------------------------------
summary_data <- function(n_core = 300, n_contam = 30, seed = 51) {
  d <- exg_contaminated(n_core, n_contam, seed = seed)
  d$correct <- c(rbinom(n_core, 1, 0.85), rbinom(n_contam, 1, 0.5))
  d[c("rt", "correct", "contaminant")]
}

# test -------------------------------------------------------------------------
withr::local_seed(2)
x <- stats::rlnorm(200, -0.6, 0.4)
expect_warning(
    rt_summary(x, method = "mixture", distribution = "lognormal",
               bound = c(0.1, 0.6)),
    "Contaminant bounds exclude observed trials in 1 group\\(s\\)"
  )
