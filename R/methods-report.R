# report::report() for the objects rtprep returns. The text is the paragraph
# report_screening() writes; nothing is written twice. report_text() and
# report_table() are not extended: on the returned object they describe the
# character vector again instead of returning the paragraph and the table.

#' @exportS3Method report::report
#' @rdname report_screening
report.rtprep_screen <- function(x, ...) {
  .as_report_object(report_screening(x, ...))
}

#' @exportS3Method report::report
#' @rdname report_screening
report.rtprep_rule <- function(x, ...) {
  .as_report_object(report_screening(x, ...))
}

#' @exportS3Method report::report
#' @rdname report_screening
report.rtprep_report <- function(x, ...) {
  .as_report_object(x)
}

#' @exportS3Method report::report
#' @rdname report_screening
report.rtprep_participants <- function(x, ...) {
  .as_report_object(report_screening(x, ...))
}

# The arguments other `report` methods take (digits, n) reach report_screening()
# through `...`, which ignores them.
.as_report_object <- function(rep) {
  .stopif(
    !requireNamespace("report", quietly = TRUE),
    "The 'report' package is needed for report()."
  )
  line <- if (identical(rep$tense, "future")) {
    "screening plan"
  } else if (!is.null(rep$n_participants)) {
    sprintf(
      "%d of %d participants excluded (%.1f%%)",
      rep$n_participants_excluded, rep$n_participants,
      100 * rep$prop_participants_excluded
    )
  } else {
    sprintf(
      "%d of %d trials excluded (%.1f%%)",
      rep$n_excluded, rep$n_screened, 100 * rep$prop_excluded
    )
  }
  report::as.report(rep$text, summary = line, table = rep$counts)
}
