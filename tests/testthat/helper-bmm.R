# A comparison with bmm asserts nothing once the function it calls is missing,
# so the block skips and names that function; a missing function would
# otherwise surface as an error about a missing object. Every other absence
# (bmm itself, the block's own setup) is still a skip or a failure as before.
skip_if_bmm_lacks <- function(...) {
  skip_if_not_installed("bmm")
  for (name in c(...)) {
    if (!exists(name, envir = asNamespace("bmm"), inherits = FALSE)) {
      skip(paste0("bmm has no function ", name, "()"))
    }
  }
}

# bmm's deprecation notice for its accuracy correction is expected where that
# function is called for comparison; the handler removes that one message and
# lets every other warning through.
muffle_bmm_deprecation <- function(expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (grepl("`adjust_ezdm_accuracy()` is deprecated",
      conditionMessage(w),
      fixed = TRUE
    )) {
      invokeRestart("muffleWarning")
    }
  })
}
