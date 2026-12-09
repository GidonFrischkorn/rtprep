# Internal helpers shared across the package.
#
# Everything here is base R plus stats/utils. Validation lives at the public
# boundary (rt_screen(), rt_summary(), the rule constructors); the internal
# apply_rule() methods assume clean input so the per-group inner loop stays
# allocation-light at simulation scale.

`%||%` <- function(x, y) if (is.null(x)) y else x

.stopif <- function(cond, msg) {
  if (isTRUE(cond)) stop(msg, call. = FALSE)
  invisible(NULL)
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

# RTs are in seconds, positive, and possibly missing.
.check_rt <- function(rt) {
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
  .warnif(
    any(observed > 10),
    "Some RT values > 10. Ensure RTs are in seconds, not milliseconds."
  )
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

  components <- if (is.data.frame(.by)) {
    as.list(.by)
  } else if (is.list(.by)) {
    .by
  } else {
    list(.by)
  }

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
    labels = gsub(sep, ".", levels(f), fixed = TRUE),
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
    if (identical(ref, "rt")) "response times" else "trials",
    ": ", k, " times as many, which is what c() or cbind() of ", k,
    " grouping columns gives. To group by several columns pass them as a ",
    "list, `.by = list(a, b)`, or as a data frame (`dplyr::pick(a, b)` ",
    "inside a dplyr verb). Or leave '.by' out and group the surrounding ",
    "call, as in `dplyr::mutate(rt_screen(rt, rule), .by = c(a, b))`."
  )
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
  components <- if (is.data.frame(.by)) {
    as.list(.by)
  } else if (is.list(.by)) {
    .by
  } else {
    list(.by)
  }
  key_names <- key$names
  if (anyNA(key_names)) {
    key_names <- if (!is.list(.by)) {
      ".group"
    } else {
      paste0(".group", seq_along(components))
    }
  }
  clash <- c(key_names[duplicated(key_names)], intersect(key_names, reserved))
  .stopif(
    length(clash) > 0L,
    paste0(
      "'.by' has a key named '", clash[1L], "', which is repeated or is ",
      "a column of the result. Rename it."
    )
  )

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
