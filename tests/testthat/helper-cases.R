# Validation tables: `cases` is a character vector whose names are calls and
# whose values are the expected message pattern (NA: any error). A failure
# names the call of the row, so a changed message points at one line.
expect_errors_table <- function(cases, env = parent.frame()) {
  for (i in seq_along(cases)) {
    call <- parse(text = names(cases)[i])[[1]]
    pattern <- if (is.na(cases[[i]])) NULL else cases[[i]]
    expect_error(
      eval(call, env), pattern,
      info = paste("row", i, "-", names(cases)[i])
    )
  }
}
