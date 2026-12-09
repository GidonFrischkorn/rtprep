# CRAN does not accept `:::` in documentation: an example that reaches an
# unexported object depends on something the package may change at any time.
# The 0.1.0 submission was returned for exactly this, so the check runs here
# rather than at CRAN.

test_that("no help page reaches an unexported object with :::", {
  text <- help_text()
  expect_gt(length(text), 0)
  expect_equal(names(text)[grepl(":::", text, fixed = TRUE)], character())
})
