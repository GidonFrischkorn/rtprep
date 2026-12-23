# The extension seam: everything an outside package needs to add a screening
# rule. The generic and the constructor are exported; the contract they define
# is enforced by .check_rule_result() below, so a malformed method fails where
# it went wrong rather than three columns later.

#' Add a screening rule
#'
#' A rule is a parameter object; the engine applies it. Adding one takes a
#' single call to `new_rule()` with `fun =`, the function that decides which
#' trials to keep. The function travels on the rule object, so there is no S3
#' method to write and nothing to register, and [rt_screen()], [rt_keep()],
#' [screen_fits()] and [screen_compare()] all pick the rule up unchanged.
#'
#' [rule_custom()] does the same thing in one call, without a constructor, for
#' a rule used once. A package shipping a family of rules can instead write a
#' method for the [apply_rule()] generic; see "If you are writing a package".
#'
#' @section What the screening function receives:
#' The function declares what it needs by name, and the engine passes exactly
#' that and nothing else. It can supply:
#'
#' \describe{
#'   \item{`rt`}{the response times of one group, in seconds, with missing
#'     values already removed and never empty. The function therefore does no
#'     validation of its own.}
#'   \item{`response`}{accuracy for the same trials, coerced to 0/1 when the rule
#'     needs it (`needs_response = TRUE`, which is the default for a function
#'     that declares `response`) and as it was passed otherwise, or `NULL`.
#'     Declaring it makes it mandatory; see "Declaring what a rule needs".}
#'   \item{`rule`}{the rule object itself, for a function that would rather read
#'     `rule$name` than take parameters one by one.}
#'   \item{`idx_by_group`}{for a `grouped = TRUE` rule only: a list of integer
#'     vectors giving each group's positions in `rt`.}
#'   \item{any parameter stored on the rule}{everything passed to `new_rule()`
#'     through `...`, by the name it was given there.}
#' }
#'
#' A formal the engine cannot supply is an error when the rule is built, rather
#' than in the middle of a screen — unless it has a default, in which case the
#' engine leaves it alone and the default applies. Declaring `...` means "and
#' everything else": the function then receives the whole lot.
#'
#' @section What the screening function must return:
#' The answer is always in *keep* terms: `TRUE`, or a probability near 1, means
#' the trial stays. That is the direction of the `.keep` and `.prob` columns and
#' the opposite of how an exclusion criterion is usually phrased, so it is worth
#' checking once on data whose answer you know.
#'
#' There are three ways to say it, and a rule can start with the first and move
#' to the third without anything else changing.
#'
#' \enumerate{
#'   \item A **logical vector**, one value per trial, `TRUE` for a trial to
#'     keep. The simplest rule, and what most rules are. `.prob` becomes 0 or 1,
#'     and every dropped trial is labelled with the rule's `reason`.
#'   \item A **numeric vector**, one value per trial, in \[0, 1\]: the
#'     probability that the trial came from the decision process. Use this when
#'     the rule is a model rather than a cutoff, as [rule_mixture()] is.
#'     [rt_screen()] turns it into a decision with its own `policy` and
#'     `threshold`, so the function does not decide and must not round.
#'   \item A **list of `prob`, `reason` and `fit`**, the full contract under "If
#'     you are writing a package". Use it when different trials are dropped for
#'     different reasons, or when the rule estimates something per group — a
#'     criterion, a pair of bounds, whether a fit converged — that should become
#'     a column of [screen_fits()]. `reason` is then ignored: the function owns
#'     the reason column.
#' }
#'
#' Whichever shape it returns, it returns one value per trial, in the order `rt`
#' came in, and no `NA`. A rule that cannot evaluate a trial or a whole group,
#' because it has too few trials, a spread of zero, or a fit that did not
#' converge, returns `TRUE`, or 1, and removes nothing. Silence is not evidence
#' of contamination.
#'
#' @section Declaring what a rule needs:
#' Three arguments change how the engine calls the rule.
#'
#' `needs_response = TRUE` makes `response` mandatory: [rt_screen()] then errors
#' when it is not supplied, instead of the function receiving `NULL`. Left
#' unset, it is `TRUE` for a function that declares a `response` argument.
#'
#' `per_trial` names the elements of `...` that hold one value per trial rather
#' than a parameter. The engine checks their length against `rt` up front and
#' subsets them to the group before dispatch, so the function sees only its own
#' group's values. [rule_oracle()] uses this to carry ground truth.
#'
#' `grouped = TRUE` marks a rule that has to see every group at once, one that
#' pools information across participants, say. The engine then calls it once,
#' with all groups, and hands it `idx_by_group`.
#'
#' @section A rule that reads a flag you recorded:
#' A flag recorded trial by trial, such as the trials an experimenter marked
#' during the session, reaches the function as a per-trial argument. The
#' function returns which trials to keep, so for a flag `lost` it returns
#' `!lost`, and `per_trial = "lost"` says that `lost` holds one value per
#' trial. Name the per-trial argument `lost`, not `f`: R reads `f` as `fun`,
#' and the call stops.
#'
#' An `NA` in the flag is an error, because a rule that cannot evaluate a
#' trial has to keep it. Decide what a missing flag means, for instance
#' `!(lost %in% TRUE)` keeps it. The example below shows both.
#'
#' @section If you are writing a package:
#' A package shipping a family of rules can write a method for the
#' [apply_rule()] generic instead of carrying a function on the object. The two
#' routes are equivalent; a registered `apply_rule.rtprep_rule_<subclass>()`
#' method takes precedence, and a `fun` on the same rule is then ignored.
#'
#' `apply_rule()` is called once per group, with `rt` already stripped of
#' missing values and guaranteed non-empty, and `response` coerced to 0/1 when
#' the rule was built with `needs_response = TRUE` and as it was passed
#' otherwise (or `NULL`). Methods therefore do no validation of their own. A
#' method returns a list of three elements:
#'
#' \describe{
#'   \item{`prob`}{numeric, `length(rt)`, in \[0, 1\]: the probability that the
#'     trial came from the decision process. Note the direction: this is
#'     P(valid), not P(contaminant). A deterministic rule returns 0 and 1.
#'     `NA` is an error, whichever route the rule takes.}
#'   \item{`reason`}{character, `length(rt)`, `NA` wherever the trial is valid.
#'     A vector that is `NA` throughout is accepted whatever its type, so a
#'     group with no flagged trial can return `ifelse(cond, "x", NA)`.
#'     `rtprep`'s own rules use `"too_fast"`, `"too_slow"` and `"contaminant"`;
#'     a new rule may use any label.}
#'   \item{`fit`}{a one-row `data.frame` of whatever the rule estimated for that
#'     group (bounds, criteria, convergence), or `NULL` if it estimated
#'     nothing. These become the extra columns of [screen_fits()]. The names
#'     `.group`, `n_trials`, `n_dropped` and `prop_dropped` are the screen's own
#'     columns and are reserved: a `fit` column with one of them is an error.}
#' }
#'
#' A rule that cannot be evaluated on a group returns
#' `prob = rep(1, length(rt))` and removes nothing, for the same reason a
#' screening function returns `TRUE`.
#'
#' A `grouped = TRUE` rule gets a method for [apply_rule_grouped()] instead,
#' called once with every group, and returns `fit` as a list of one-row data
#' frames, one per group.
#'
#' @section Describing a rule for the report:
#' [report_screening()] writes a rule into a Methods paragraph from three
#' arguments that are set when the rule is built, so a rule from outside the
#' package is reported in its own words, not by its label.
#'
#' `phrase` completes the sentence "Response times were screened with ...".
#' Write a noun phrase, with the settings that change the answer in it, and no
#' tense: the same string is embedded in the sentence for a combination of
#' rules, where it is joined to the phrases of the other rules. A phrase is used
#' as given; nothing checks its capitals or its full stop.
#'
#' `references` is a `bibentry`, or keys of the references `rtprep` holds:
#' `ratcliff1993`, `ratcliff2002`, `ratcliffkang2021`, `cousineau2010`,
#' `leys2013`, `miller1991`, `miller2023`, `tukey1977`, `ulrich1994`,
#' `vandekerckhove2007`, `vanselst1994` and `wagenmakers2008`. A key that is not
#' on that list is an error when the rule is built. When several rules in one
#' screen name the same key, it is cited once.
#'
#' `estimates = FALSE` marks a criterion fixed in advance.
#'
#' The wording is written when the rule is built and is not recomputed. A rule
#' whose settings change is built again with the new settings, never edited:
#' after `rule$min <- 0.5` the rule screens with 0.5 and still reports the
#' wording it was built with.
#'
#' `reason` is worded by the report for the three reasons `rtprep` uses
#' (`"too_fast"`, `"too_slow"` and `"contaminant"`) and for `"not_fitted"`,
#' which [rule_residual()] gives a trial without a residual; any other reason
#' appears as written, so a plural noun reads best: `reason = "anticipations"`
#' gives "All the exclusions were anticipations."
#'
#' @section Saving a rule:
#' The function travels with the rule, and a screen carries the rule that made
#' it, so saving either saves the function *and the environment it was written
#' in*. A function defined at the top level costs nothing. One defined inside
#' another function drags whatever that function was holding into the file with
#' it, which is how a rule ends up megabytes wide. Define screening functions at
#' the top level, and pass what they need through `...`.
#'
#' @param subclass A string naming the rule family. The object's class becomes
#'   `c("rtprep_rule_<subclass>", "rtprep_rule")`, with `"rtprep_rule_fun"`
#'   between them when the rule carries its own function.
#' @param label A string identifying the rule and its settings, used as the
#'   `.rule` column and by `print()`. Conventionally
#'   `"family(setting, setting)"`.
#' @param ... Named parameters stored on the rule, passed to `fun` by name and
#'   available to an [apply_rule()] method as `rule$name`.
#' @param fun The screening function, or `NULL` to write an [apply_rule()]
#'   method instead. See "What the screening function receives" and "What the
#'   screening function must return".
#' @param description A sentence saying what the rule does, shown by `print()`.
#' @param phrase How the rule reads in a Methods paragraph, after "Response
#'   times were screened with": a noun phrase with no capital, no full stop and
#'   no tense, carrying the settings that change the answer ("a lower cutoff at
#'   0.35 seconds"). [report_screening()] uses it as given, also inside
#'   [rule_all()], [rule_any()] and [rule_then()], and in the future tense
#'   ("will be screened with") when it writes a plan from the rule alone, so a
#'   phrase with a verb in it would read wrongly in one of the two. Without
#'   one, the report names the rule by its `label` and says so in `notes`. See
#'   "Describing a rule for the report".
#' @param references What the criterion cites: a `bibentry` (one or several
#'   entries; one without a key gets one from the first author's family name
#'   and the year), or a character vector of keys of references `rtprep` holds,
#'   listed in "Describing a rule for the report". `NULL` means nothing to cite.
#' @param estimates Whether the rule computes its criterion from the trials it
#'   is given, within each group. `FALSE` for a criterion fixed in advance, such
#'   as an absolute cutoff; the report then leaves out the sentence that says
#'   where the criterion was computed.
#' @param reason A string naming what a dropped trial was dropped for, used for
#'   the `.reason` column when `fun` returns a bare vector. `rtprep`'s own rules
#'   use `"too_fast"`, `"too_slow"` and `"contaminant"`; the report words those
#'   three ("fast trials", "slow trials", "trials flagged as contaminants") and
#'   writes any other reason as given, so a plural noun reads best
#'   (`"anticipations"`).
#' @param needs_response,per_trial,grouped See "Declaring what a rule needs".
#' @param rule A rule object, as built by `new_rule()`.
#' @param rt Numeric vector of response times for one group, in seconds, with
#'   missing values already removed.
#' @param response Numeric 0/1 vector of the same length, or `NULL`.
#'
#' @return `new_rule()` returns an object of class
#'   `c("rtprep_rule_<subclass>", "rtprep_rule")`, with `"rtprep_rule_fun"`
#'   inserted before the last when `fun` is given. `apply_rule()` returns the
#'   three-element list described under "If you are writing a package".
#'
#' @examples
#' # a rule that keeps the middle 90% of each group by quantile
#' rule_middle <- function(p = 0.05) {
#'   new_rule(
#'     "middle",
#'     label = paste0("middle(", p, ")"),
#'     p = p,
#'     description = "Keep the middle 90% of each group by quantile.",
#'     phrase = paste0(
#'       "the middle ", 100 * (1 - 2 * p), "% of each participant's trials"
#'     ),
#'     fun = function(rt, p) {
#'       b <- stats::quantile(rt, c(p, 1 - p), names = FALSE)
#'       rt >= b[1] & rt <= b[2]
#'     }
#'   )
#' }
#' rule_middle()
#' screen_fits(rt_example$rt, rule_middle(), .by = rt_example$id)
#' report_screening(
#'   rt_screen(rt_example$rt, rule_middle(), .by = rt_example$id)
#' )$text
#'
#' # a graded rule returns a probability and lets rt_screen() decide
#' shrinking <- rule_custom(
#'   "shrinking",
#'   function(rt) pmin(1, 0.2 / rt),
#'   description = "The slower the trial, the less likely it is a decision."
#' )
#' head(rt_screen(rt_example$rt, shrinking, .by = rt_example$id))
#'
#' # the package way: a method, for a family with diagnostics to report
#' rule_bounded <- function(p = 0.05) {
#'   new_rule("bounded", label = paste0("bounded(", p, ")"), p = p)
#' }
#' apply_rule.rtprep_rule_bounded <- function(rule, rt, response = NULL) {
#'   b <- stats::quantile(rt, c(rule$p, 1 - rule$p), names = FALSE)
#'   list(
#'     prob = as.numeric(rt >= b[1] & rt <= b[2]),
#'     reason = ifelse(
#'       rt < b[1], "too_fast",
#'       ifelse(rt > b[2], "too_slow", NA_character_)
#'     ),
#'     fit = data.frame(lower = b[1], upper = b[2])
#'   )
#' }
#' registerS3method(
#'   "apply_rule", "rtprep_rule_bounded", apply_rule.rtprep_rule_bounded
#' )
#' screen_fits(rt_example$rt, rule_bounded(), .by = rt_example$id)
#'
#' # a rule that reads a flag recorded trial by trial, here a made-up flag
#' set.seed(1)
#' lost <- runif(nrow(rt_example)) < 0.05
#' rule_flagged <- rule_custom(
#'   "flagged",
#'   function(rt, lost) !lost,
#'   lost = lost,
#'   per_trial = "lost",
#'   reason = "flagged during recording",
#'   phrase = "trials flagged by the experimenter at the time of recording"
#' )
#' scr <- rt_screen(rt_example$rt, rule_flagged)
#' table(kept = scr$.keep, flagged = lost)
#' report_screening(scr)$text
#'
#' # an NA in the flag stops the screen, with a message that says why
#' lost_na <- lost
#' lost_na[2] <- NA
#' rule_na <- rule_custom(
#'   "flagged", function(rt, lost) !lost, lost = lost_na, per_trial = "lost"
#' )
#' try(rt_screen(rt_example$rt, rule_na))
#'
#' # deciding what a missing flag means: here it keeps the trial
#' rule_na_kept <- rule_custom(
#'   "flagged", function(rt, lost) !(lost %in% TRUE), lost = lost_na,
#'   per_trial = "lost"
#' )
#' table(rt_screen(rt_example$rt, rule_na_kept)$.keep)
#'
#' @seealso [rule_custom()] for a rule in one call, [rules] for the families
#'   `rtprep` ships.
#' @name extending
NULL

#' @rdname extending
#' @export
new_rule <- function(subclass, label, ..., fun = NULL, description = NULL,
                     phrase = NULL, references = NULL, estimates = TRUE,
                     reason = "contaminant", needs_response = NULL,
                     per_trial = character(), grouped = FALSE) {
  .check_string(subclass, "subclass")
  .check_string(label, "label")
  .check_flag(grouped, "grouped")
  pars <- list(...)
  .stopif(
    length(pars) > 0L && (is.null(names(pars)) || any(names(pars) == "")),
    "All parameters passed to new_rule() through `...` must be named."
  )
  # `label` is stored alongside the parameters, so one passed through `...`
  # would shadow the argument and rule$label would report the wrong thing
  .stopif(
    "label" %in% names(pars),
    "'label' is an argument of new_rule(); it cannot also be passed in `...`."
  )
  .stopif(
    !is.character(per_trial),
    "'per_trial' must be a character vector of parameter names."
  )
  missing_pars <- setdiff(per_trial, names(pars))
  .stopif(
    length(missing_pars) > 0L,
    paste0(
      "'per_trial' names a parameter that was not supplied: ",
      paste(missing_pars, collapse = ", "), "."
    )
  )
  # the three fields take names out of `...`, so a refusal says what the name
  # now means
  hint <- " A parameter for the screening function needs another name."
  .stopif(
    !is.null(phrase) && (
      !is.character(phrase) || length(phrase) != 1L || is.na(phrase) ||
        !nzchar(phrase)
    ),
    paste0(
      "'phrase' must be a single non-empty string: the rule's wording in ",
      "report_screening().", hint
    )
  )
  .stopif(
    !is.null(references) && !inherits(references, "bibentry") &&
      !is.character(references),
    paste0(
      "'references' must be a bibentry or a character vector of reference ",
      "keys.", hint
    )
  )
  .check_flag(estimates, "estimates")
  references <- .as_reference_entries(references)
  # needs_response is settled below, on either route, but it is named here so
  # that the attributes keep a fixed order: replacing one leaves it in place,
  # while adding it later would append it after the rest.
  out <- structure(
    c(pars, list(label = label)),
    class = c(paste0("rtprep_rule_", subclass), "rtprep_rule"),
    needs_response = FALSE,
    per_trial = per_trial,
    grouped = grouped
  )
  if (!is.null(description)) {
    .check_string(description, "description")
    attr(out, "description") <- description
  }
  attr(out, "phrase") <- phrase
  attr(out, "references") <- references
  attr(out, "estimates") <- estimates

  # The method route: the object is finished, and a registered apply_rule()
  # method will do the work.
  if (is.null(fun)) {
    if (is.null(needs_response)) needs_response <- FALSE
    .check_flag(needs_response, "needs_response")
    attr(out, "needs_response") <- needs_response
    return(out)
  }

  # The function route: the rule carries its own screening function, so no
  # method has to be written or registered for it.
  .check_string(reason, "reason")
  .check_rule_fun(fun, out, grouped)
  # a function that asks for `response` is a function that needs one, unless the
  # caller said otherwise in so many words
  if (is.null(needs_response)) {
    needs_response <- "response" %in% .fun_formals(fun)
  }
  .check_flag(needs_response, "needs_response")
  attr(out, "needs_response") <- needs_response
  attr(out, "fun") <- fun
  attr(out, "reason") <- reason
  # after the subclass, so a registered apply_rule.rtprep_rule_<subclass> method
  # still wins; before "rtprep_rule", so this is the fallback and not the first
  # thing found
  class(out) <- c(
    paste0("rtprep_rule_", subclass), "rtprep_rule_fun", "rtprep_rule"
  )
  out
}

.check_string <- function(x, name) {
  .stopif(
    !is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x),
    paste0("'", name, "' must be a single non-empty string.")
  )
  invisible(NULL)
}

# Formals of any function, primitives included, where formals() is NULL.
.fun_formals <- function(fun) {
  nms <- names(formals(args(fun)))
  if (is.null(nms)) character() else nms
}

# Checked when the rule is built, so a function that asks for something the
# engine will never supply fails at new_rule() rather than in the middle of a
# screen, with the list of what it could have asked for instead.
.check_rule_fun <- function(fun, rule, grouped) {
  .stopif(!is.function(fun), "'fun' must be a function.")
  supplied <- c("rt", "response", "rule", "idx_by_group")
  clash <- intersect(supplied, names(rule))
  .stopif(
    length(clash) > 0L,
    paste0(
      "A rule parameter cannot be called '", clash[1],
      "': the engine supplies that name to 'fun' itself."
    )
  )

  # `label` is stored on the rule like any other value, so a function may
  # declare it.
  supply <- c(
    "rt", "response", "rule", if (grouped) "idx_by_group", names(rule)
  )
  # a formal with a default is left alone: the engine simply does not pass it
  # and the default applies, which is ordinary R. One without a default would
  # be an error at call time, so it is an error here instead, where the message
  # can say what went wrong. A formal with no default holds the empty symbol,
  # the only symbol whose name is the empty string; `...` is never supplied.
  fmls <- formals(args(fun))
  no_default <- vapply(
    fmls,
    function(d) is.symbol(d) && !nzchar(as.character(d)),
    logical(1)
  )
  unknown <- setdiff(names(fmls)[no_default], c(supply, "..."))
  .stopif(
    length(unknown) > 0L,
    paste0(
      "'fun' takes ", paste0("'", unknown, "'", collapse = ", "),
      ", which the engine cannot supply. It can supply ",
      paste0("'", supply, "'", collapse = ", "),
      ". Anything else has to be stored on the rule, by passing it to ",
      "new_rule() through `...`."
    )
  )
  invisible(NULL)
}

#' A screening rule from a function, in one call
#'
#' @description
#' The short form of [new_rule()]: pass the function that decides which trials
#' to keep, and get a rule back. No constructor, no S3 method, nothing to
#' register. The result goes anywhere a rule goes — [rt_screen()], [rt_keep()],
#' [screen_fits()], [screen_compare()], and inside [rule_all()] and its
#' relatives.
#'
#' @param label A string identifying the rule, used as the `.rule` column, by
#'   `print()`, and by [screen_compare()], which needs the rules it compares to
#'   be named apart. Conventionally `"family(setting, setting)"`.
#' @param fun The screening function. What it may take is listed under "What the
#'   screening function receives" in [extending]; what it may return, under
#'   "What the screening function must return".
#' @param ... Named parameters stored on the rule and passed to `fun` by name.
#'   R matches an argument named `f` or `fu` to `fun`, and one named `l`, `la`
#'   or `lab` to `label`, because both come before the dots; give a parameter
#'   another name, or name `fun = ` and `label = ` in the call. A call that
#'   would take a parameter for the function stops and says so.
#' @inheritParams new_rule
#' @param subclass The rule family, for the rare case of wanting a class to hang
#'   a method on later. The default is shared by every `rule_custom()` rule,
#'   which costs nothing: the function travels on the object, not on the class,
#'   so two rules built this way never collide.
#'
#' @return An object of class
#'   `c("rtprep_rule_custom", "rtprep_rule_fun", "rtprep_rule")`.
#'
#' @examples
#' fast <- rule_custom(
#'   "fast(0.35)",
#'   function(rt, cut) rt >= cut,
#'   cut = 0.35,
#'   description = "Exclude trials faster than 350 ms.",
#'   phrase = "a lower cutoff at 0.35 seconds",
#'   references = "ratcliff1993",
#'   estimates = FALSE,
#'   reason = "too_fast"
#' )
#' fast
#' scr <- rt_screen(rt_example$rt, fast, .by = rt_example$id)
#' report_screening(scr)$text
#'
#' # against one of the rules rtprep ships
#' screen_compare(
#'   rt_example$rt,
#'   list(fast = fast, mad = rule_mad(2.5)),
#'   .by = rt_example$id
#' )
#'
#' # a flag recorded beside the response times is one value per trial, named
#' # in `per_trial`; call it `lost`, not `f`, which R would take for `fun`
#' off_task <- rep(c(FALSE, TRUE), length.out = nrow(rt_example))
#' focus <- rule_custom(
#'   "focus", function(rt, lost) !lost,
#'   lost = off_task, per_trial = "lost"
#' )
#' table(rt_screen(rt_example$rt, focus)$.keep)
#'
#' @seealso [extending] for the full contract, [new_rule()] to wrap a rule of
#'   your own in a constructor.
#' @export
rule_custom <- function(label, fun, ..., description = NULL,
                        phrase = NULL, references = NULL, estimates = TRUE,
                        reason = "contaminant", needs_response = NULL,
                        per_trial = character(), grouped = FALSE,
                        subclass = "custom") {
  .stopif(
    missing(fun),
    "'fun' is required: rule_custom() takes the screening function itself."
  )
  # checked first so that `l = ` and `lab = `, which partially match `label`,
  # keep the message that names it
  .check_string(label, "label")
  # `f = ` and `fu = ` partially match `fun`, which comes before the dots, so
  # the function itself ends up unnamed in them
  if (!is.null(fun) && !is.function(fun)) {
    taken <- intersect(c("f", "fu"), names(sys.call()))
    stop(
      "'fun' must be a function.",
      if (length(taken) > 0L) {
        paste0(
          " The argument named '", taken[1L], "' was taken for 'fun' because ",
          "R matches abbreviated names; name the function 'fun = ' ",
          "explicitly, or give the argument another name."
        )
      },
      call. = FALSE
    )
  }
  new_rule(
    subclass, label = label, ...,
    fun = fun, description = description, phrase = phrase,
    references = references, estimates = estimates, reason = reason,
    needs_response = needs_response, per_trial = per_trial, grouped = grouped
  )
}

#' @rdname extending
#' @export
apply_rule <- function(rule, rt, response = NULL) UseMethod("apply_rule")

#' @exportS3Method
apply_rule.default <- function(rule, rt, response = NULL) {
  stop(
    "apply_rule() is not yet implemented for rule class '",
    class(rule)[1], "'.",
    call. = FALSE
  )
}

#' @rdname extending
#'
#' @param idx_by_group A list of integer vectors, one per group, giving each
#'   group's positions in `rt`.
#'
#' @export
apply_rule_grouped <- function(rule, rt, response = NULL, idx_by_group) {
  UseMethod("apply_rule_grouped")
}

#' @exportS3Method
apply_rule_grouped.default <- function(rule, rt, response = NULL,
                                       idx_by_group) {
  stop(
    "apply_rule_grouped() is not implemented for rule class '",
    class(rule)[1], "'.",
    call. = FALSE
  )
}

# Names where a result came from, so a rule built from a function is not
# blamed on a method it does not have. Two callers: the result and the fit
# check.
.rule_source <- function(rule, what) {
  if (inherits(rule, "rtprep_rule_fun")) {
    paste0("The function of rule '", rule$label, "' ")
  } else {
    paste0("The ", what, " method for '", class(rule)[1], "' ")
  }
}

# Checked on every return, because the generic is public: without this a method
# returning the wrong length recycles into prob[idx] and produces a wrong answer
# under a warning R raises three assignments later.
.check_rule_result <- function(res, n, rule, grouped = FALSE) {
  what <- if (grouped) "apply_rule_grouped()" else "apply_rule()"
  where <- .rule_source(rule, what)
  .stopif(
    !is.list(res) || !all(c("prob", "reason", "fit") %in% names(res)),
    paste0(where, "must return a list with elements 'prob', 'reason', 'fit'.")
  )
  .stopif(
    !is.numeric(res$prob) || length(res$prob) != n,
    paste0(
      where, "returned 'prob' of length ", length(res$prob),
      "; it must be numeric of length ", n, "."
    )
  )
  .stopif(
    anyNA(res$prob),
    paste0(
      where, "returned NA in 'prob' for ", sum(is.na(res$prob)), " trial(s). ",
      "A rule that cannot evaluate a trial keeps it: return 1 for that trial."
    )
  )
  .stopif(
    !all(res$prob >= 0 & res$prob <= 1),
    paste0(
      where, "returned 'prob' outside [0, 1]. 'prob' is the probability ",
      "that a trial is valid."
    )
  )
  .stopif(
    !(is.character(res$reason) ||
      (is.logical(res$reason) && all(is.na(res$reason)))) ||
      length(res$reason) != n,
    paste0(
      where, "returned 'reason' of length ", length(res$reason),
      "; it must be a character vector of length ", n, "."
    )
  )
  invisible(res)
}

# One row per group for a grouped rule, one row overall for a per-group rule.
.check_rule_fit <- function(fit, rule, grouped = FALSE, n_groups = 1L) {
  if (is.null(fit)) {
    return(invisible(NULL))
  }
  what <- if (grouped) "apply_rule_grouped()" else "apply_rule()"
  where <- .rule_source(rule, what)
  # the engine puts its own counts under these names, and a second column with
  # the same name would sit beside them in the fits table
  reserved <- c(".group", "n_trials", "n_dropped", "prop_dropped")
  no_clash <- function(f) {
    clash <- intersect(names(f), reserved)
    .stopif(
      length(clash) > 0L,
      paste0(
        where, "returned a 'fit' column named '", clash[1], "'. ",
        paste0("'", reserved, "'", collapse = ", "),
        " are reserved for the screen's own counts; rename it."
      )
    )
  }
  if (grouped) {
    .stopif(
      !is.list(fit) || length(fit) != n_groups,
      paste0(
        where, "must return 'fit' as NULL or a list of ", n_groups,
        " one-row data frames, one per group."
      )
    )
    for (f in fit) {
      .stopif(
        !is.null(f) && (!is.data.frame(f) || nrow(f) != 1L),
        paste0(
          where, "returned a 'fit' entry that is not a one-row data frame."
        )
      )
      if (!is.null(f)) no_clash(f)
    }
  } else {
    .stopif(
      !is.data.frame(fit) || nrow(fit) != 1L,
      paste0(
        where, "must return 'fit' as NULL or a one-row data frame; got ",
        if (is.data.frame(fit)) paste0(nrow(fit), " rows") else class(fit)[1],
        "."
      )
    )
    no_clash(fit)
  }
  invisible(fit)
}
