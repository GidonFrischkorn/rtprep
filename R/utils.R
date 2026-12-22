# Internal helpers shared across the package.
#
# Everything here is base R plus stats/utils. Validation lives at the public
# boundary (rt_screen(), rt_summary(), the rule constructors); the internal
# apply_rule() methods assume clean input so the per-group inner loop stays
# allocation-light at simulation scale.

`%||%` <- function(x, y) if (is.null(x)) y else x

# The word for a count: `one` at exactly 1, else `many`, for the sentences that
# the report and the print methods build.
.plural <- function(n, one, many = paste0(one, "s")) if (n == 1L) one else many

# An error that report_screening() tells apart from other failures of
# screen_counts().
.stop_name_clash <- function(msg) {
  stop(structure(
    class = c("rtprep_name_clash", "error", "condition"),
    list(message = msg, call = NULL)
  ))
}

.stopif <- function(cond, msg) {
  if (isTRUE(cond)) stop(msg, call. = FALSE)
  invisible(NULL)
}

# match.arg() with this package's wording for a closed set. The choices are
# read from the formal of the calling function, as match.arg() does, so a value
# added to that formal appears in the message without an edit here.
.match_choice <- function(arg) {
  name <- as.character(substitute(arg))
  caller <- sys.parent()
  choices <- eval(
    formals(sys.function(caller))[[name]], envir = sys.frame(caller)
  )
  force(arg)
  tryCatch(
    match.arg(arg, choices),
    error = function(e) {
      stop(
        "'", name, "' must be one of ",
        paste0("\"", choices, "\"", collapse = ", "), ".",
        call. = FALSE
      )
    }
  )
}

.warnif <- function(cond, msg) {
  if (isTRUE(cond)) warning(msg, call. = FALSE)
  invisible(NULL)
}

# Single number in a (possibly half-open) interval; finite unless allow_inf.
.check_scalar <- function(x, name, lower = -Inf, upper = Inf,
                          incl_lower = TRUE, incl_upper = TRUE,
                          allow_inf = FALSE) {
  ok <- is.numeric(x) && length(x) == 1L && !is.na(x) &&
    (allow_inf || is.finite(x)) &&
    (if (incl_lower) x >= lower else x > lower) &&
    (if (incl_upper) x <= upper else x < upper)
  # an interval closed at an infinite endpoint only admits Inf when we allow it
  shut_upper <- incl_upper && (allow_inf || is.finite(upper))
  shut_lower <- incl_lower && (allow_inf || is.finite(lower))
  .stopif(!ok, paste0(
    "'", name, "' must be a single number ",
    if (shut_lower) "in [" else "in (", .fmt(lower), ", ", .fmt(upper),
    if (shut_upper) "]." else ")."
  ))
  invisible(NULL)
}

.check_flag <- function(x, name) {
  .stopif(
    !is.logical(x) || length(x) != 1L || is.na(x),
    paste0("'", name, "' must be TRUE or FALSE.")
  )
  invisible(NULL)
}

.check_count <- function(x, name) {
  .stopif(
    !is.numeric(x) || length(x) != 1L || is.na(x) || x < 1 ||
      abs(x - round(x)) > .Machine$double.eps^0.5,
    paste0("'", name, "' must be a single whole number of at least 1.")
  )
  invisible(NULL)
}

# Compact formatting for rule labels: 0.18 not 0.180000, Inf not Inf.00.
.fmt <- function(x) {
  if (is.character(x)) {
    return(x)
  }
  vapply(x, function(v) format(v, trim = TRUE, digits = 7), character(1))
}

# Recode any of the response codings the package accepts to a logical
# "upper boundary / correct" indicator. Ported from bmm's
# .convert_response_to_upper() so that the two packages accept the same inputs.
.as_upper <- function(x) {
  if (is.numeric(x) || is.logical(x)) {
    # bmm coerces with as.logical(), which silently reads a 1 = error /
    # 2 = correct column as 100% accuracy. Anything outside {0, 1} is far more
    # likely to be a coding mistake than an intent, so refuse it.
    observed <- x[!is.na(x)]
    .stopif(
      is.numeric(x) && !all(observed %in% c(0, 1)),
      paste0(
        "Numeric 'response' must be coded 0/1. Found: ",
        paste(utils::head(sort(unique(observed[!observed %in% c(0, 1)])), 5),
          collapse = ", "
        ), "."
      )
    )
    return(as.logical(x))
  }

  if (is.character(x) || is.factor(x)) {
    x <- tolower(as.character(x))
    upper_patterns <- c("upper", "correct", "acc", "1", "true", "yes", "hit")
    lower_patterns <- c(
      "lower", "error", "err", "incorrect", "0", "false", "no", "miss", "fa"
    )
    is_upper <- x %in% upper_patterns
    is_lower <- x %in% lower_patterns

    unrecognized <- !is_upper & !is_lower & !is.na(x)
    .stopif(any(unrecognized), paste0(
      "Unrecognized response values: ",
      paste(unique(x[unrecognized]), collapse = ", "),
      ". Expected values like 'upper', 'lower', 'correct', 'error', ",
      "1, 0, TRUE, or FALSE."
    ))
    is_upper[is.na(x)] <- NA
    return(is_upper)
  }

  stop(
    "'response' must be numeric, logical, character, or factor, not ",
    class(x)[1], ".",
    call. = FALSE
  )
}

# RTs are in seconds, positive, and possibly missing. With `rule`, a
# rule_cutoff() whose bound is a unit away from the data is reported too.
.check_rt <- function(rt, rule = NULL) {
  .stopif(
    !is.numeric(rt) || !is.null(dim(rt)),
    paste0("'rt' must be a numeric vector, not ", class(rt)[1], ".")
  )
  .stopif(length(rt) == 0L, "'rt' has length 0.")
  observed <- rt[!is.na(rt)]
  .stopif(any(observed <= 0), "Non-positive RT values found.")
  # an infinite RT would not be caught by the spread guards below: it makes the
  # sd non-finite, the rule bails out, and the offending trial survives
  .stopif(any(is.infinite(observed)), "Infinite RT values found.")
  .warn_units(c(.finding_data(observed), .finding_cutoff(observed, rule)))
  invisible(NULL)
}

# Quiet-period bookkeeping: when each finding was last made, so that a grouped
# pipeline that calls rtprep once per cell warns once.
.unit_state <- new.env(parent = emptyenv())

# Median above 10: milliseconds, unless a task has a few slow trials, which a
# median does not mind.
.finding_data <- function(observed) {
  if (length(observed) == 0L || stats::median(observed) <= 10) {
    return(NULL)
  }
  c(data = paste0(
    "The response times look like milliseconds (median ",
    .fmt(stats::median(observed)), ", maximum ", .fmt(max(observed)),
    "). rtprep works in seconds: divide by 1000."
  ))
}

# A cutoff that removes every observed trial while bound and data differ by
# about three orders of magnitude (factor 100, so that a participant who held a
# key down under a sensible cutoff does not trigger it).
.finding_cutoff <- function(observed, rule) {
  if (is.null(rule) || length(observed) == 0L) {
    return(NULL)
  }
  cutoffs <- .cutoffs_of(rule)
  med <- stats::median(observed)
  for (cutoff in cutoffs) {
    low <- cutoff$min > 0 && all(observed < cutoff$min) &&
      cutoff$min >= 100 * med
    high <- is.finite(cutoff$max) && all(observed > cutoff$max) &&
      med >= 100 * cutoff$max
    if (low || high) {
      bound <- if (low) cutoff$min else cutoff$max
      return(c(cutoff = paste0(
        "rule_cutoff(", if (low) "min" else "max", " = ", .fmt(bound),
        ") flags all ", length(observed),
        if (length(observed) == 1L) " trial" else " trials", " as too ",
        if (low) "fast" else "slow", ": the median response time is ",
        .fmt(med), ". The cutoff looks like ",
        if (low) "milliseconds and the response times like seconds"
        else "seconds and the response times like milliseconds",
        "; rtprep works in seconds, so the cutoff would be ",
        .fmt(if (low) bound / 1000 else bound * 1000), "."
      )))
    }
  }
  NULL
}

.cutoffs_of <- function(rule) {
  if (inherits(rule, "rtprep_rule_cutoff")) {
    return(list(rule))
  }
  unlist(lapply(.components(rule), .cutoffs_of), recursive = FALSE)
}

# One warning per call, carrying the sentence of each finding not made in the
# preceding interval; every occurrence restarts the interval.
.warn_units <- function(findings) {
  if (length(findings) == 0L) {
    return(invisible(NULL))
  }
  # the option is the user's, so a malformed value is named in the error
  interval <- getOption("rtprep.unit_warning_interval", 5)
  valid <- is.numeric(interval) && length(interval) == 1L &&
    !is.na(interval) && interval >= 0
  .stopif(
    !valid,
    "'rtprep.unit_warning_interval' must be a single non-negative number."
  )
  now <- proc.time()[["elapsed"]]
  last <- vapply(
    names(findings),
    function(name) .unit_state[[name]] %||% -Inf,
    numeric(1)
  )
  for (name in names(findings)) .unit_state[[name]] <- now
  show <- findings[(now - last) >= interval]
  if (length(show) > 0L) {
    warning(structure(
      class = c("rtprep_unit_warning", "warning", "condition"),
      list(
        message = paste0(
          paste(show, collapse = " "),
          if (interval > 0) {
            paste0(
              " This warning is shown once for calls ",
              if (is.finite(interval)) {
                paste0("within ", .fmt(interval), " seconds of each other")
              } else {
                "in a session"
              },
              "; set ",
              "options(rtprep.unit_warning_interval = 0) to see every one."
            )
          }
        ),
        call = NULL
      )
    ))
  }
  invisible(NULL)
}

# Split trials into groups.
#
# Returns list(id, labels): `id` is the integer group index per trial, NA where
# any grouping component is missing; `labels` names the groups in `id` order.
#
# Grouping goes through interaction(), so component order decides group order --
# a numeric participant id sorts 1, 2, 10 rather than "1", "10", "2", and an
# existing factor keeps its levels. The composite key is built with a separator
# that cannot occur in a label, so that .by = list(c("a.b", "a"), c("c", "b.c"))
# stays two groups instead of silently collapsing into one.
#
# `names` carries the grouping variable names where there are any, because the
# labels paste the values together and a report has to say which variables the
# criterion was computed within. A data frame or a named list supplies them; a
# bare vector does not, and gets NA.
.group_key <- function(.by, n, ref = "rt") {
  if (is.null(.by)) {
    return(list(id = rep(1L, n), labels = "all", names = NULL))
  }

  components <- .by_components(.by)
  .stopif(
    length(components) == 0L,
    "'.by' must have at least one grouping component."
  )
  size <- vapply(components, length, integer(1))
  if (!all(size == n)) {
    stop(.by_length_message(.by, components, size, n, ref), call. = FALSE)
  }

  sep <- "\r"
  f <- interaction(components, drop = TRUE, sep = sep, lex.order = TRUE)
  nm <- names(components)
  if (is.null(nm)) {
    nm <- rep(NA_character_, length(components))
  }
  nm[!nzchar(nm)] <- NA_character_
  list(
    id = as.integer(f),
    # two groups can join into one label ("a.b" with "c", "a" with "b.c"); the
    # first keeps its label and the later ones are numbered
    labels = make.unique(gsub(sep, ".", levels(f), fixed = TRUE), sep = " #"),
    names = nm
  )
}

# The 0.1.0 sentence, plus a diagnosis when `.by` is an atomic vector or matrix
# whose length is a whole multiple of the trials: that is what c() or cbind()
# of several grouping columns gives, and nothing else says so.
.by_length_message <- function(.by, components, size, n, ref) {
  base <- paste0("'.by' must have the same length as '", ref, "'")
  k <- if (!is.list(.by) && n > 0L) length(.by) / n else NA_real_
  if (is.na(k) || k < 2 || k != round(k)) {
    return(paste0(base, "."))
  }
  paste0(
    base, ", but has ", length(.by), " values for ", n, " ",
    if (identical(ref, "rt")) "response time" else "trial",
    if (n != 1L) "s",
    ": ", k, " times as many, which is what c() or cbind() of ", k,
    " grouping columns gives. To group by several columns pass them as a ",
    "list, `.by = list(a, b)`, or as a data frame (`dplyr::pick(a, b)` ",
    "inside a dplyr verb). Or leave '.by' out and group the surrounding ",
    "call, as in `dplyr::mutate(rt_screen(rt, rule), .by = c(a, b))`."
  )
}

.by_components <- function(.by) {
  if (is.data.frame(.by)) {
    as.list(.by)
  } else if (is.list(.by)) {
    .by
  } else {
    list(.by)
  }
}

# Names of the key columns: the names in `.by`, else `.group` or `.group1` to
# `.groupk`.
.key_names <- function(.by, key) {
  if (!anyNA(key$names)) {
    return(key$names)
  }
  if (!is.list(.by)) ".group" else paste0(".group", seq_along(key$names))
}

# The cells of a per-cell table and their key columns, for the functions that
# return one row per cell of `.by` (rt_describe(), screen_counts()).
#
# `cells` holds the trial positions of each cell in key order, with a last
# cell for the trials that have a missing value in any key; `keys` holds the
# key columns, each in the type of its component, and is NULL without `.by`.
# `reserved` are the names of the result's own columns, which a key may not
# take.
.cell_index <- function(.by, n, reserved, ref = "rt") {
  if (is.null(.by)) {
    return(list(cells = list(seq_len(n)), keys = NULL))
  }
  key <- .group_key(.by, n, ref)
  components <- .by_components(.by)
  key_names <- .key_names(.by, key)
  clash <- c(key_names[duplicated(key_names)], intersect(key_names, reserved))
  if (length(clash) > 0L) {
    .stop_name_clash(paste0(
      "'.by' has a key named '", clash[1L], "', which is repeated or is ",
      "a column of the result. Rename it."
    ))
  }

  cells <- split(seq_len(n), factor(key$id, levels = seq_along(key$labels)))
  first <- vapply(cells, function(i) i[1L], integer(1))
  unkeyed <- which(is.na(key$id))
  if (length(unkeyed) > 0L) {
    cells <- c(cells, list(unkeyed))
    first <- c(first, NA_integer_)
  }
  keys <- lapply(components, function(component) component[first])
  names(keys) <- key_names
  list(cells = cells, keys = keys)
}

# Trial positions `x` cut by group id, one element per group in key order, empty
# for a group none of them belong to. Shared by every function that has to
# count within the cells rt_screen() fitted.
.split_by_id <- function(x, id, n_groups) {
  split(x, factor(id, levels = seq_len(n_groups)))
}

# The scale a location and spread criterion is computed on. The response times
# reaching a rule are positive and finite (the engine checks), so both are
# defined for every value.
.to_scale <- function(rt, transform) {
  switch(transform, none = rt, log = log(rt), inverse = 1 / rt)
}

# The bounds of a criterion placed on a transformed scale, as response times,
# in response-time order. A large speed is a fast trial, so the upper speed
# bound is the lower bound in seconds; a lower speed bound at or below zero
# bounds nothing, because no response time has such a speed.
.bounds_in_seconds <- function(lo, hi, transform) {
  switch(transform,
    none = list(lower = lo, upper = hi),
    log = list(lower = exp(lo), upper = exp(hi)),
    inverse = list(
      lower = 1 / hi, upper = if (lo > 0) 1 / lo else Inf
    )
  )
}

# A rule's fit with the scale named, and only when it is not seconds, so a rule
# at the default returns the columns it always did.
.scaled_fit <- function(fit, transform) {
  if (transform != "none") fit$transform <- transform
  fit
}

# Inclusive bounds: a trial is flagged only when strictly outside.
.reason_from_bounds <- function(rt, lower, upper) {
  reason <- rep(NA_character_, length(rt))
  reason[rt < lower] <- "too_fast"
  reason[rt > upper] <- "too_slow"
  reason
}

.prob_from_bounds <- function(rt, lower, upper) {
  as.numeric(rt >= lower & rt <= upper)
}
