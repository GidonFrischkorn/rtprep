.rexgauss <- function(n, mu, sigma, tau) {
  stats::rnorm(n, mu, sigma) + stats::rexp(n, rate = 1 / tau)
}

# The contaminated ex-Gaussian sample the mixture tests share: a clean core
# (mu 0.45, sigma 0.05, tau 0.15) followed by contaminants uniform on `contam`.
# Draws come in that order, core first, so a caller that seeds before the call
# (or passes `seed`, which seeds globally) and then draws more sees the stream
# the inline versions produced.
exg_contaminated <- function(n_core = 400, n_contam = 40,
                             contam = c(0.10, 0.20), seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  core <- .rexgauss(n_core, mu = 0.45, sigma = 0.05, tau = 0.15)
  data.frame(
    rt = c(core, runif(n_contam, contam[1], contam[2])),
    contaminant = rep(c(FALSE, TRUE), c(n_core, n_contam))
  )
}
