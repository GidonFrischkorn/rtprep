#' Generate a study with contaminants of known type
#'
#' @description
#' Generates the trials of a whole study: several participants, optionally
#' several conditions, each cell drawn by [r_contaminated()]. The contamination
#' rate and the generator's parameters can differ between participants, and the
#' parameters between conditions. Every row carries what a real data set
#' cannot: whether the trial was a contaminant, which process produced it, the
#' parameters its cell was generated from, and the participant's contamination
#' rate. That is what scoring a screen, or comparing a recovered parameter with
#' the true one, requires.
#'
#' @param n_participants Number of participants.
#' @param n_trials Number of trials in one cell, a cell being one participant
#'   in one condition (or one participant, without conditions).
#' @param conditions `NULL` for no conditions, or a named list with one entry
#'   per condition. Each entry is a list, possibly empty, of **shifts**
#'   named by the generator's parameters: a cell's parameter is the
#'   participant's baseline from `par` plus the condition's shift, so
#'   `list(easy = list(drift = 0.5))` raises every participant's drift by 0.5
#'   and `list(hard = list())` leaves the baseline as it is. A condition
#'   changes parameters only, never the contamination rate. Shifts take the
#'   forms described under "Values per participant".
#' @param rate Probability that a trial of a participant is a contaminant, in
#'   `[0, 1)`; see "Values per participant".
#' @param par Baseline parameters as a named list, as for [r_contaminated()]:
#'   `drift`, `bound`, `ndt` and `zr` for `"ddm"`, `drift`, `bound` and `ndt`
#'   for `"rdm"`. A parameter left out takes the default of
#'   [r_contaminated()]. Each component takes the forms described under
#'   "Values per participant".
#' @param generator The clean core, `"ddm"` or `"rdm"`, as for
#'   [r_contaminated()].
#' @param ... Further arguments of [r_contaminated()], by name, the same for
#'   every cell: `process`, `st0`, `anticipation_anchor`, `anticipation_depth`,
#'   `delay_min`, `delay_max`, `lapse_prop`, `mix`, `dt`, `guess_mean`,
#'   `guess_sd`, `guess_accuracy`, `sv` and `szr`. The across-trial
#'   variability in drift and start point, `sv` and `szr`, is the same for
#'   every cell, and no column of the result records it.
#'
#' @section Values per participant:
#' `rate`, each component of `par` and each shift in `conditions` is one
#' number, one number per participant, or a function that is called once with
#' the number of participants and returns that many numbers.
#' `r_contaminated_simulation()` draws none of these itself. A value that a
#' function returns is checked like one you typed, and is not redrawn or
#' truncated; write the truncation into the function if you want one.
#'
#' For the `"rdm"` generator the drift is a pair, `c(correct, error)`, so its
#' forms are a vector of length 2 (the same pair for everyone), a matrix with
#' one row per participant and two columns, or a function that returns such a
#' matrix. A vector of length 2 always means the pair, also when there are two
#' participants.
#'
#' All values are checked before the first trial is drawn, so a value outside
#' what the generator accepts stops the call with the participant (and
#' condition) named.
#'
#' @section A rate that differs between conditions:
#' In the one reanalysis that reports fitted values, the share of fast guesses
#' was .735, .201, 0, 0 and 0 in five speed-stress conditions (Ratcliff &
#' Kang, 2021, Table 1), so a design can call for fast guesses in some
#' conditions only.
#'
#' A condition changes parameters only, never the rate, and one call has one
#' rate. A study whose conditions differ in the rate is two calls, one per
#' condition, bound with `rbind()`.
#'
#' Give every parameter as one value per participant, not as a function: a
#' function is called again in each call and draws other participants (the true
#' drifts of the same ids differed by up to 0.68 in a run of six). Use the same
#' `n_participants`, name another condition in each call, and set the seed
#' once, before the first call.
#'
#' `contam_rate` is 0 in the call without contaminants; `process` is `"clean"`
#' there.
#'
#' @section Reproducibility:
#' The function sets no seed. The same seed gives the same data within one
#' version of rtprep; the order of draws may change between versions.
#'
#' @section Small cells:
#' Each cell is one call of [r_contaminated()], so the band of leading-edge
#' anticipations is anchored on the clean trials of that cell, not on the
#' participant's trials over all conditions. A cell in which every trial comes
#' out a contaminant has nothing to anchor that band on and stops the call.
#' With very few trials per cell, use `rate = 0` or a process without
#' leading-edge anticipations, such as `process = "fast_guess"`.
#'
#' @return A `data.frame` with one row per trial, ordered by participant, then
#'   condition (in the order given), then trial:
#'
#'   * `id`, the participant, as `"p1"`, `"p2"`, ... with zero padding to the
#'     width of `n_participants` (`"p01"` for 12 participants), so that the
#'     ids sort in participant order,
#'   * `condition`, a factor with the levels in the order given; absent when
#'     `conditions = NULL`,
#'   * `trial`, `1` to `n_trials` within the cell,
#'   * `rt`, `response`, `contaminant` and `process` as returned by
#'     [r_contaminated()],
#'   * `true_drift`, `true_bound`, `true_ndt` and `true_zr` for `"ddm"`, or
#'     `true_drift_correct`, `true_drift_error`, `true_bound` and `true_ndt`
#'     for `"rdm"`: the parameters the cell's clean trials were generated from,
#'     baseline plus shift. A contaminant row carries the parameters of its
#'     cell's decision process,
#'   * `contam_rate`, the participant's rate as given. The share of
#'     contaminants realised in a cell differs from it by sampling.
#'
#'   The table of truths per cell is
#'   `unique(sim[c("id", "condition", "true_drift", "contam_rate")])`.
#'
#' @references
#' Ratcliff, R., & Kang, I. (2021). Qualitative speed-accuracy tradeoff
#' effects can be explained by a diffusion/fast-guess mixture model.
#' *Scientific Reports*, *11*(1), 15169.
#' \doi{10.1038/s41598-021-94451-7}
#'
#' @seealso [r_contaminated()] for one stream of trials, [rt_screen()] and
#'   [rule_oracle()] to screen a generated study and score it against
#'   `contaminant`, [ez_ddm()] to obtain parameters from a cell's observables,
#'   [rt_example] for a small data set of this shape.
#'
#' @examples
#' set.seed(1)
#' sim <- r_contaminated_simulation(
#'   n_participants = 12, n_trials = 80,
#'   conditions = list(hard = list(), easy = list(drift = 0.5)),
#'   rate = seq(0.02, 0.13, by = 0.01),
#'   process = "mixed"
#' )
#' head(sim, 3)
#'
#' # screen within participant and condition, and score against the truth
#' scr <- rt_screen(sim$rt, rule_mad(2.5), .by = sim[c("id", "condition")])
#' table(flagged = !scr$.keep, truth = sim$contaminant)
#'
#' # values drawn by a function you write
#' drawn <- r_contaminated_simulation(
#'   n_participants = 6, n_trials = 20,
#'   rate = function(n) runif(n, 0, 0.15),
#'   par = list(drift = function(n) rnorm(n, 1.5, 0.2))
#' )
#' unique(drawn[c("id", "true_drift", "contam_rate")])
#'
#' # parameters from three numbers of a pilot: ez_ddm() turns a mean response
#' # time, its variance and an accuracy into drift, bound and ndt for one cell
#' pilot <- ez_ddm(
#'   mean_rt = 0.70, var_rt = 0.04, accuracy = 0.85, n_trials = 1e6
#' )
#' from_pilot <- r_contaminated_simulation(
#'   n_participants = 4, n_trials = 50, rate = 0,
#'   par = list(drift = pilot$drift, bound = pilot$bound, ndt = pilot$ndt)
#' )
#'
#' # a drift and a start point that vary from trial to trial, with the same
#' # spread in every cell; the values are illustrative, not typical
#' set.seed(1)
#' varied <- r_contaminated_simulation(
#'   n_participants = 4, n_trials = 50, rate = 0,
#'   sv = 1, szr = 0.3
#' )
#' head(varied)
#'
#' # fast guesses in one condition only: one call per condition, with the
#' # parameters given once per participant so that both calls describe the same
#' # people, and the seed set once before the first call
#' set.seed(1)
#' n <- 6
#' people <- list(
#'   drift = rnorm(n, 1.5, 0.3),
#'   bound = runif(n, 1.0, 1.4),
#'   ndt = runif(n, 0.25, 0.35)
#' )
#' careful <- r_contaminated_simulation(
#'   n, 100, conditions = list(accuracy = list()), rate = 0, par = people
#' )
#' speeded <- r_contaminated_simulation(
#'   n, 100, conditions = list(speed = list()), rate = 0.15, par = people,
#'   process = "fast_guess", guess_mean = 0.262, guess_sd = 0.051
#' )
#' both <- rbind(careful, speeded)
#'
#' # the participants agree across the halves: no true drift differs by id
#' tapply(both$true_drift, both$id, function(x) diff(range(x)))
#' table(both$condition, both$process)
#' unique(both[c("condition", "contam_rate")])
#'
#' @export
r_contaminated_simulation <- function(n_participants, n_trials,
                                      conditions = NULL, rate = 0.05,
                                      par = list(),
                                      generator = c("ddm", "rdm"), ...) {
  generator <- tryCatch(
    match.arg(generator),
    error = function(e) {
      stop("'generator' must be one of \"ddm\", \"rdm\".", call. = FALSE)
    }
  )
  .check_count(n_participants, "n_participants")
  .check_count(n_trials, "n_trials")
  n <- as.integer(round(n_participants))
  n_trials <- as.integer(round(n_trials))

  dots <- list(...)
  allowed <- setdiff(
    names(formals(r_contaminated)), c("n", "generator", "rate", "par")
  )
  if (length(dots) > 0L) {
    given <- names(dots)
    .stopif(
      is.null(given) || any(is.na(given) | !nzchar(given)),
      paste0(
        "Arguments after 'generator' must be named, and only ",
        paste(allowed, collapse = ", "), " are passed on to r_contaminated()."
      )
    )
    .stopif("n" %in% given, "'n' is not an argument here; use 'n_trials'.")
    .stopif(!all(given %in% allowed), paste0(
      "Unknown argument(s) ", paste(setdiff(given, allowed), collapse = ", "),
      ". Arguments passed on to r_contaminated() are ",
      paste(allowed, collapse = ", "), "."
    ))
  }

  defaults <- .check_generator_par(list(), generator)
  param_names <- names(defaults)
  is_pair <- function(name) generator == "rdm" && name == "drift"
  .check_sim_form(rate, "rate", FALSE)
  .stopif(!is.list(par), "'par' must be a list of generator parameters.")
  .check_sim_entries(par, "par", param_names, generator)
  .stopif(
    !is.null(conditions) && (!is.list(conditions) || length(conditions) == 0L),
    "'conditions' must be NULL (no conditions) or a non-empty named list."
  )
  conds <- if (is.null(conditions)) list(list()) else conditions
  if (!is.null(conditions)) {
    labels <- names(conditions)
    .stopif(
      is.null(labels) || anyNA(labels) || any(!nzchar(labels)) ||
        anyDuplicated(labels) > 0L,
      "'conditions' needs a unique, non-empty name for every condition."
    )
    for (j in seq_along(conditions)) {
      .stopif(!is.list(conditions[[j]]), paste0(
        "'conditions$", labels[j], "' must be a list of shifts, ",
        "list() for the baseline."
      ))
      .check_sim_entries(
        conditions[[j]], paste0("conditions$", labels[j]), param_names,
        generator
      )
    }
  }
  st0 <- if ("st0" %in% names(dots)) dots[["st0"]] else 0
  .check_scalar(st0, "st0", lower = 0)
  sv <- if ("sv" %in% names(dots)) dots[["sv"]] else 0
  szr <- if ("szr" %in% names(dots)) dots[["szr"]] else 0
  .check_variability(sv, szr, generator)

  ids <- paste0("p", formatC(
    seq_len(n),
    width = nchar(format(n, scientific = FALSE)), flag = "0"
  ))
  # drawn here, before any trial: the rate, the parameters in the generator's
  # order, then each condition's shifts in the order given
  rate_i <- .sim_values(rate, "rate", n, ids)
  base <- lapply(param_names, function(p) {
    value <- if (is.null(par[[p]])) defaults[[p]] else par[[p]]
    .sim_values(value, paste0("par$", p), n, ids, if (is_pair(p)) 2L else 1L)
  })
  names(base) <- param_names
  shifts <- lapply(seq_along(conds), function(j) {
    given <- intersect(param_names, names(conds[[j]]))
    out <- lapply(given, function(p) {
      .sim_values(
        conds[[j]][[p]], paste0("conditions$", names(conds)[j], "$", p),
        n, ids, if (is_pair(p)) 2L else 1L
      )
    })
    names(out) <- given
    out
  })

  k <- length(conds)
  cell_who <- rep(seq_len(n), each = k)
  cell_cond <- rep(seq_len(k), times = n)
  n_cells <- n * k
  cell_par <- lapply(param_names, function(p) {
    vals <- base[[p]][cell_who, , drop = FALSE]
    for (j in seq_len(k)) {
      if (!is.null(shifts[[j]][[p]])) {
        rows <- which(cell_cond == j)
        vals[rows, ] <- vals[rows, , drop = FALSE] +
          shifts[[j]][[p]][cell_who[rows], , drop = FALSE]
      }
    }
    vals
  })
  names(cell_par) <- param_names
  cell_label <- function(i) {
    paste0(
      "participant ", ids[cell_who[i]],
      if (!is.null(conditions)) {
        paste0(" in condition ", names(conds)[cell_cond[i]])
      }
    )
  }

  rate_msg <- vapply(rate_i, function(r) {
    .try_msg(.check_scalar(r, "rate", lower = 0, upper = 1, incl_upper = FALSE))
  }, character(1))
  if (!all(is.na(rate_msg))) {
    first <- which(!is.na(rate_msg))[1]
    stop(
      sub("a single number", "a number", rate_msg[first], fixed = TRUE),
      " Participant ", ids[first], " has ",
      .fmt(rate_i[first]), " (", sum(!is.na(rate_msg)), " of ", n,
      " participants are outside).",
      call. = FALSE
    )
  }
  cell_msg <- vapply(seq_len(n_cells), function(i) {
    par_i <- lapply(cell_par, function(m) m[i, ])
    .try_msg({
      par_i <- .check_generator_par(par_i, generator)
      .check_st0(st0, par_i$ndt)
      .check_szr(szr, par_i$zr)
    })
  }, character(1))
  if (!all(is.na(cell_msg))) {
    first <- which(!is.na(cell_msg))[1]
    stop(
      "Parameters outside what the ", generator, " generator accepts for ",
      sum(!is.na(cell_msg)), " of ", n_cells, " cells; the first is ",
      cell_label(first), ". ", cell_msg[first], " The values of that cell: ",
      paste0(param_names, " = ", vapply(cell_par, function(m) {
        paste(.fmt(m[first, ]), collapse = "/")
      }, character(1)), collapse = ", "), ".",
      call. = FALSE
    )
  }

  cells <- vector("list", n_cells)
  for (i in seq_len(n_cells)) {
    par_i <- lapply(cell_par, function(m) m[i, ])
    cells[[i]] <- tryCatch(
      r_contaminated(
        n_trials,
        generator = generator, rate = rate_i[cell_who[i]], par = par_i, ...
      ),
      error = function(e) {
        stop(
          "For ", cell_label(i), ": ",
          sub("'n'", "'n_trials'", conditionMessage(e), fixed = TRUE),
          call. = FALSE
        )
      }
    )
  }
  trials <- do.call(rbind, cells)

  per_row <- function(x) rep(x, each = n_trials)
  truth <- list()
  for (p in param_names) {
    if (is_pair(p)) {
      truth$true_drift_correct <- per_row(cell_par[[p]][, 1])
      truth$true_drift_error <- per_row(cell_par[[p]][, 2])
    } else {
      truth[[paste0("true_", p)]] <- per_row(cell_par[[p]][, 1])
    }
  }
  columns <- c(
    list(id = per_row(ids[cell_who])),
    if (!is.null(conditions)) {
      list(condition = factor(
        names(conds)[per_row(cell_cond)],
        levels = names(conds)
      ))
    },
    list(trial = rep(seq_len(n_trials), times = n_cells)),
    as.list(trials), truth,
    list(contam_rate = per_row(rate_i[cell_who]))
  )
  as.data.frame(columns, stringsAsFactors = FALSE)
}

# The message of the error `expr` raises, or NA when it raises none.
.try_msg <- function(expr) {
  tryCatch(
    {
      expr
      NA_character_
    },
    error = function(e) conditionMessage(e)
  )
}

# The form of a value per participant, before any function is called: a
# number or a function, and for the racing drift also a vector or matrix.
.check_sim_form <- function(x, label, pair) {
  .stopif(!is.numeric(x) && !is.function(x), paste0(
    "'", label, "' must be ",
    if (pair) {
      paste0(
        "a pair c(correct, error), a matrix of pairs with one row per ",
        "participant, "
      )
    } else {
      "one number, one number per participant, "
    },
    "or a function that returns them."
  ))
}

# A named list of parameters (the baseline in `par`, or the shifts of one
# condition): names present, unique and known to the generator, every entry a
# number or a function.
.check_sim_entries <- function(x, label, known, generator) {
  if (length(x) == 0L) {
    return(invisible(NULL))
  }
  given <- names(x)
  .stopif(
    is.null(given) || anyNA(given) || any(!nzchar(given)),
    paste0("'", label, "' must be a list with a name for every component.")
  )
  .stopif(anyDuplicated(given) > 0L, paste0(
    "'", label, "' has a duplicated name: ",
    paste(unique(given[duplicated(given)]), collapse = ", "), "."
  ))
  unknown <- setdiff(given, known)
  .stopif(length(unknown) > 0L, paste0(
    "Unknown '", label, "' component(s) for the ", generator, " generator: ",
    paste(unknown, collapse = ", "), ". Expected: ",
    paste(known, collapse = ", "), ".",
    if (label != "par" && "rate" %in% unknown) {
      " A condition cannot change the contamination rate."
    }
  ))
  for (p in given) {
    .check_sim_form(
      x[[p]], paste0(label, "$", p), generator == "rdm" && p == "drift"
    )
  }
  invisible(NULL)
}

# Resolve one value per participant to a numeric matrix with `n` rows and
# `width` columns (1, or 2 for the racing drift), calling a function once with
# `n`. A value of another length is an error rather than recycled.
.sim_values <- function(x, label, n, ids, width = 1L) {
  from_fun <- is.function(x)
  if (from_fun) x <- x(n)
  subject <- if (from_fun) {
    paste0("The function given as '", label, "'")
  } else {
    paste0("'", label, "'")
  }
  if (width == 1L) {
    .stopif(!is.numeric(x) || !is.null(dim(x)), paste0(
      subject, " must ", if (from_fun) "return" else "be", " numbers, one per ",
      "participant."
    ))
    ok_length <- if (from_fun) length(x) == n else length(x) %in% c(1L, n)
    .stopif(!ok_length, paste0(
      subject, if (from_fun) " must return " else " must be one number or ",
      "one number per participant (", n, " participants), not ", length(x),
      " values."
    ))
    bad <- which(!is.finite(x))
    .stopif(length(bad) > 0L, paste0(
      subject, if (from_fun) " returned" else " has",
      " a missing or non-finite value",
      if (length(x) == n && n > 1L) paste0(" for participant ", ids[bad[1]]),
      "."
    ))
    return(matrix(rep_len(as.numeric(x), n), ncol = 1L))
  }
  if (!from_fun && is.null(dim(x))) {
    ok <- is.numeric(x) && length(x) == 2L
    if (ok) x <- matrix(x, nrow = n, ncol = 2L, byrow = TRUE)
  } else {
    ok <- is.numeric(x) && is.matrix(x) && identical(dim(x), c(n, 2L))
  }
  .stopif(!ok, paste0(
    subject, " must be a pair c(correct, error), a matrix with ", n,
    " rows (participants) and 2 columns, or a function returning that matrix."
  ))
  bad <- which(!is.finite(x), arr.ind = TRUE)
  .stopif(nrow(bad) > 0L, paste0(
    subject, " has a missing or non-finite value for participant ",
    ids[bad[1, 1]], "."
  ))
  matrix(as.double(x), nrow = nrow(x), ncol = ncol(x))
}
