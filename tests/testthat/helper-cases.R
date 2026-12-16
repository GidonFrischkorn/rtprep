# Validation tables: `cases` is a character vector whose names are calls and
# whose values are the expected message pattern (NA: any error). Each row is
# one expectation, and a failure names the call of the row and the message it
# got, so a changed message points at one line.
expect_errors_table <- function(cases, env = parent.frame()) {
  for (i in seq_along(cases)) {
    call <- names(cases)[i]
    pattern <- if (is.na(cases[[i]])) NULL else cases[[i]]
    err <- tryCatch(
      {
        eval(parse(text = call)[[1]], env)
        NULL
      },
      error = function(e) e
    )
    msg <- if (is.null(err)) {
      sprintf("row %d, `%s`: no error", i, call)
    } else if (!is.null(pattern) && !grepl(pattern, conditionMessage(err))) {
      sprintf(
        "row %d, `%s`: message '%s' does not match '%s'",
        i, call, conditionMessage(err), pattern
      )
    }
    testthat::expect(is.null(msg), if (is.null(msg)) "" else msg)
  }
}

# Register an S3 method for the duration of one test and take it out again, so
# that a method registered in one block cannot answer a call in another.
# `package` is where the generic lives, since that is where R keeps the method.
local_s3_method <- function(generic, class, method, envir = parent.frame(),
                            package = "rtprep") {
  ns <- asNamespace(package)
  registerS3method(generic, class, method, envir = ns)
  table <- get(".__S3MethodsTable__.", envir = ns)
  withr::defer(
    rm(list = paste(generic, class, sep = "."), envir = table),
    envir = envir
  )
}
