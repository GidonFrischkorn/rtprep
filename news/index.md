# Changelog

## rtprep 0.1.1

- [`check_guessing()`](https://www.gfrischkorn.org/rtprep/reference/check_guessing.md)
  no longer counts a trial with a missing response as an error. Such
  trials are left out of the test, and `n_tested` is the number of
  excluded fast trials that have a response. Before, missing responses
  lowered the proportion correct and could turn evidence for guessing
  into evidence against it.

- [`r_contaminated()`](https://www.gfrischkorn.org/rtprep/reference/r_contaminated.md)
  stops with an error when `st0` is larger than twice the non-decision
  time. Such a call could return negative response times, because the
  per-trial non-decision time, uniform on `ndt ± st0 / 2`, could be
  negative. A call with `st0` only a little above that limit, which
  returned positive response times before, is now an error as well.

- [`?rule_mixture`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  now says that with the ex-Gaussian core the fitted parameters and
  log-likelihood reported for a group can be the point where the
  numerical optimisation stopped, not the maximum-likelihood values, and
  can differ between platforms. No result changes.

## rtprep 0.1.0

CRAN release: 2026-10-05

Initial CRAN release. `rtprep` gives the response time preprocessing
steps that precede an evidence accumulation model fit one interface:
screening, aggregation, EZ-diffusion estimation, and data generation
with known ground truth.

- [`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
  applies any screening rule to a response time vector and returns the
  same per-trial columns (`.keep`, `.prob`, `.rule`, `.reason`)
  whichever rule was used, with `.by` grouping so it works inside
  [`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html)
  and
  [`dplyr::reframe()`](https://dplyr.tidyverse.org/reference/reframe.html).

- [`rt_keep()`](https://www.gfrischkorn.org/rtprep/reference/rt_keep.md)
  returns the keep decision as a logical vector and reports how many
  trials were dropped, so `dplyr::filter(rt_keep(rt, rule, .by = id))`
  is the whole exclusion step.

- [`screen_fits()`](https://www.gfrischkorn.org/rtprep/reference/screen_fits.md)
  returns the per-group fit diagnostics of a rule as a data frame.

- [`report_screening()`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
  turns a screen into a Methods paragraph: the rule and its setting, the
  grouping the criterion was computed within, how much it removed in
  total and per cell, what it caught, whether it read accuracy, the keep
  policy, and the references for the criteria used. It separates what
  the rule excluded from what it never saw, so a missing response time
  is not counted as an exclusion. The returned object carries every
  number the paragraph quotes, and
  [`toBibtex()`](https://rdrr.io/r/utils/toLatex.html) on it gives the
  BibTeX entries.

- [`rule_cutoff()`](https://www.gfrischkorn.org/rtprep/reference/rules.md),
  [`rule_sd()`](https://www.gfrischkorn.org/rtprep/reference/rules.md),
  [`rule_mad()`](https://www.gfrischkorn.org/rtprep/reference/rules.md),
  [`rule_iqr()`](https://www.gfrischkorn.org/rtprep/reference/rules.md),
  [`rule_recursive()`](https://www.gfrischkorn.org/rtprep/reference/rules.md),
  [`rule_ewma()`](https://www.gfrischkorn.org/rtprep/reference/rules.md),
  and
  [`rule_none()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  implement absolute cutoffs, the SD and MAD criteria, Tukey’s quartile
  fences, the recursive criteria of van Selst and Jolicoeur (1994), the
  EWMA control chart of Vandekerckhove and Tuerlinckx (2007), and a
  pass-through baseline.

- [`rule_all()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md),
  [`rule_any()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
  and
  [`rule_then()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
  combine rules.
  [`rule_all()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
  removes the union of what its components remove, which is how a
  slow-tail criterion and a leading-edge detector cover between them
  what neither covers alone.
  [`rule_then()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
  stages them, each fitted on the trials the last one left, which is
  what `trimr::sdTrim(minRT = , sd = )` does and what a two-stage
  description in a Methods section usually means.

- [`rule_hierarchical()`](https://www.gfrischkorn.org/rtprep/reference/rule_hierarchical.md)
  shrinks each group’s centre and spread towards the values pooled over
  all groups, so a participant’s criterion is not estimated entirely
  from the data it is meant to clean. Experimental.

- [`rule_oracle()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  removes exactly the trials named as contaminants. Only meaningful on
  generated data, where it is the ceiling the other rules are read
  against.

- [`rule_mixture()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  fits a uniform-contaminant mixture with an ex-Gaussian, lognormal, or
  inverse Gaussian core by expectation maximisation and returns a
  per-trial posterior probability that the trial came from the decision
  process.

- `rule_mixture(use_accuracy = TRUE)` is an experimental, off-by-default
  variant that puts accuracy inside the mixture likelihood.

- `.prob` is always the probability that a trial is valid, and
  `policy = "threshold"` or `"probabilistic"` turns it into the `.keep`
  decision.

- [`rt_summary()`](https://www.gfrischkorn.org/rtprep/reference/rt_summary.md)
  aggregates surviving trials into EZ-diffusion summary statistics by
  sample moments, robust moments, trimmed or Winsorized moments, or the
  analytic moments of a fitted mixture, and accepts `.prob` as weights.

- [`ez_ddm()`](https://www.gfrischkorn.org/rtprep/reference/ez_ddm.md)
  inverts those statistics into drift, bound, and non-decision time
  (Wagenmakers et al., 2007), with the published edge correction and
  `s = 1` as the scaling convention.

- [`adjust_accuracy()`](https://www.gfrischkorn.org/rtprep/reference/adjust_accuracy.md)
  corrects accuracy counts for estimated contamination, vectorised over
  the rows of a summary table.

- [`check_guessing()`](https://www.gfrischkorn.org/rtprep/reference/check_guessing.md)
  tests whether the fast trials a rule removed were guesses, by a Bayes
  factor against the chance rate.

- [`screen_compare()`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md)
  applies several rules at once and reports drop rates, pairwise
  agreement, and the Jaccard overlap of the excluded sets.
  [`summary()`](https://rdrr.io/r/base/summary.html) returns those
  tables as an object with its own
  [`print()`](https://rdrr.io/r/base/print.html) method, so assigning it
  is quiet; [`print()`](https://rdrr.io/r/base/print.html) and
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) return their
  input invisibly, and
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws with
  ggplot2 when it is installed and base graphics when it is not.

- [`r_contaminated()`](https://www.gfrischkorn.org/rtprep/reference/r_contaminated.md)
  generates response times from a diffusion or racing diffusion core
  with leading-edge anticipations, delayed start-ups, or informationless
  responses added at a known rate, and returns the ground truth with the
  data.

- [`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)’s
  result prints as a summary of the screen, reporting what was removed
  and why, rather than as one row per trial.

- `new_rule(fun = )` takes the screening function itself, so adding a
  rule needs neither an S3 method nor a
  [`registerS3method()`](https://rdrr.io/r/base/ns-internal.html) call.
  The function declares what it needs by name – `rt`, `response`,
  `rule`, `idx_by_group` for a grouped rule, and any parameter stored on
  the rule – and the engine passes exactly that; an argument it cannot
  supply is an error when the rule is built rather than in the middle of
  a screen. The function may return a logical vector (`TRUE` = keep), a
  numeric vector of probabilities, or the full
  `list(prob, reason, fit)`. `description =` gives the rule a sentence
  for [`print()`](https://rdrr.io/r/base/print.html), and `reason =`
  names what a dropped trial was dropped for.

- [`rule_custom()`](https://www.gfrischkorn.org/rtprep/reference/rule_custom.md)
  does the whole thing in one call, for a rule used once:
  `rule_custom("fast(0.35)", function(rt, cut) rt >= cut, cut = 0.35)`.

- [`new_rule()`](https://www.gfrischkorn.org/rtprep/reference/extending.md)
  and the
  [`apply_rule()`](https://www.gfrischkorn.org/rtprep/reference/extending.md)
  generic are exported, so a package can add a screening family with one
  constructor and one method instead.
  [`?extending`](https://www.gfrischkorn.org/rtprep/reference/extending.md)
  documents both routes, and the engine checks the contract on every
  return.

- [`?rtprep`](https://www.gfrischkorn.org/rtprep/reference/rtprep-package.md)
  describes the package and `?rtprep-glossary` defines the terms the
  rest of the documentation uses.

- `rt_example` is a small simulated data set with ground truth, used by
  the examples and the get-started vignette
  ([`vignette("rtprep")`](https://www.gfrischkorn.org/rtprep/articles/rtprep.md)).

- Equivalence tests check the screening rules against `trimr` and the
  mixture, aggregation, and accuracy functions against `bmm`.
