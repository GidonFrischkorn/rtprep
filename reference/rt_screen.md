# Screen response times with any rule

Applies a screening rule and returns one row per input trial: the keep
decision, the probability behind it, the rule's label, and the reason
for a flag. The four columns are the same whichever rule went in, so
changing the rule changes one word and nothing around it.

## Usage

``` r
rt_screen(
  rt,
  rule,
  response = NULL,
  .by = NULL,
  policy = c("threshold", "probabilistic"),
  threshold = 0.5
)
```

## Arguments

- rt:

  Numeric vector of response times **in seconds**. `NA` is allowed;
  non-positive and infinite values are an error, and a median above 10
  warns that the times may be in milliseconds; see "Units".

- rule:

  A rule object; see
  [rules](https://www.gfrischkorn.org/rtprep/reference/rules.md).

- response:

  Optional accuracy of each trial, of the same length as `rt`: `1`,
  `TRUE` or a label such as `"correct"` for a correct response, and `0`,
  `FALSE` or `"error"` for an error. A numeric value other than 0 or 1
  is an error. The labels `"upper"` and `"lower"` are accepted as
  synonyms of `"correct"` and `"error"`: `response` is always read as
  accuracy, never as the boundary reached, so a column that codes the
  boundary is right only when the upper boundary is the correct
  response. A missing value marks a trial without a response. Required
  by
  [`rule_ewma()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  and by
  [`rule_mixture()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  with `use_accuracy = TRUE`.

- .by:

  Optional grouping of the same length as `rt`: a vector, factor, list
  of vectors, or data frame. Rules are fitted separately within each
  group. `NULL` treats all trials as one group. Several columns go in as
  a list or a data frame, which is what `dplyr::pick(id, condition)`
  returns inside a dplyr verb; `c(id, condition)` joins them into one
  vector twice as long and is an error.

- policy:

  Exclusion policy. `"threshold"` keeps a trial when its probability of
  validity exceeds `threshold`. `"probabilistic"` keeps it with that
  probability, drawing once per trial.

- threshold:

  Cut for `policy = "threshold"`, in `[0, 1]`. Ignored under the
  probabilistic policy.

## Value

A `data.frame` with one row per element of `rt`, in input order:

- `.keep`:

  logical; keep this trial under the stated policy.

- `.prob`:

  numeric; the probability that the trial came from the decision
  process, that is **P(valid)**. Deterministic rules return 0 or 1. Note
  that
  [`bmm::flag_contaminant_rts()`](https://venpopov.com/bmm/reference/flag_contaminant_rts.html)
  returns the complement.

- `.rule`:

  character; the rule's label.

- `.reason`:

  character; why the **rule** flagged the trial: `"too_fast"`,
  `"too_slow"`, `"contaminant"`, or `"missing"`
  ([`rule_residual()`](https://www.gfrischkorn.org/rtprep/reference/rule_residual.md)
  gives `"outliers"` and `"not_fitted"`). `NA` whenever the rule did not
  flag it, which includes trials the keep policy dropped anyway (at
  `threshold = 1`, or on a probabilistic draw against a fractional
  `.prob`). A kept trial never carries a reason.

Per-group fit diagnostics are attached as `attr(x, "fits")`: one row per
group with `.group`, `n_trials`, `n_dropped`, and `prop_dropped`, plus
whatever the rule reports (bounds, iterations, EM convergence).
[`screen_fits()`](https://www.gfrischkorn.org/rtprep/reference/screen_fits.md)
returns that table on its own.

## Details

Separating the probability from the decision is deliberate. A mixture
rule produces a genuine posterior probability; a cutoff produces a
degenerate one. Keeping both in the same object means a probabilistic
screen can feed
[`rt_summary()`](https://www.gfrischkorn.org/rtprep/reference/rt_summary.md)
as a weight vector without being forced through a threshold first, and
that the same comparison machinery covers both families.

Trials with a missing response time, or a missing value in any `.by`
component, are excluded from every rule's computation and returned with
`.keep = FALSE`, `.prob = NA`, and `.reason = "missing"`.

A missing grouping key is treated differently on the two routes, because
dplyr forms a group of the missing key before rtprep is called. Through
`.by`, trials with a missing key come back as `.reason = "missing"`.
Inside `dplyr::mutate(.by = )` they are a group of their own and are
screened. To make the vector call do the second, wrap the key in
`addNA(factor())`; to do the first in a grouped verb,
`filter(!is.na(id))` beforehand.

Under `policy = "probabilistic"` the decision is stochastic by design;
see "Randomness" in
[rtprep-package](https://www.gfrischkorn.org/rtprep/reference/rtprep-package.md).

## Inside a data-frame pipeline

The function takes vectors and returns a data frame, so it drops into
[`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html)
unchanged: `mutate(rt_screen(rt, rule_sd(2.5)), .by = id)` splices the
four columns in, and `filter(.keep)` then drops the flagged trials. Two
things to know. `attr(x, "fits")` does not survive `mutate()`; use
[`screen_fits()`](https://www.gfrischkorn.org/rtprep/reference/screen_fits.md)
when the per-group table is what you want. And dplyr reads `.keep =` as
its own argument, so assign the column by splicing rather than by name.
When only the filter is needed,
[`rt_keep()`](https://www.gfrischkorn.org/rtprep/reference/rt_keep.md)
returns the logical vector directly.

## Units

Every time in rtprep is in seconds: `rt`, the bounds of
[`rule_cutoff()`](https://www.gfrischkorn.org/rtprep/reference/rules.md),
a numeric `bound` of
[`rule_mixture()`](https://www.gfrischkorn.org/rtprep/reference/rules.md),
an absolute `rt_threshold` of
[`check_guessing()`](https://www.gfrischkorn.org/rtprep/reference/check_guessing.md),
`mean_rt` and (in squared seconds) `var_rt` of
[`ez_ddm()`](https://www.gfrischkorn.org/rtprep/reference/ez_ddm.md),
and the `ndt` it returns. There is no `unit` argument.

Two mistakes are caught, each as a warning, never an error, because some
tasks do have response times above 10 s. The first is data that look
like milliseconds: the median of the observed response times is above 10
(in
[`ez_ddm()`](https://www.gfrischkorn.org/rtprep/reference/ez_ddm.md),
any `mean_rt` above 10). The second is a
[`rule_cutoff()`](https://www.gfrischkorn.org/rtprep/reference/rules.md),
alone or inside a combination, that removes every observed trial of the
call while its bound is at least 100 times the median (or the median at
least 100 times the bound): a cutoff of 200 on data in seconds. A call
raises at most one warning, of class `rtprep_unit_warning`. A cutoff in
milliseconds on data whose median is above `min / 100` seconds is not
caught.

Inside a grouped pipeline the function is called once per cell, so the
warning is shown once for calls less than
`getOption("rtprep.unit_warning_interval")` seconds apart (5 by
default). A call that is quiet for that reason is not evidence that the
units are right, and a warning you suppressed also restarts the period.
`options(rtprep.unit_warning_interval = 0)` shows every one and `Inf`
shows one per session. To silence it for one call,
`suppressWarnings(rt_screen(...), classes = "rtprep_unit_warning")`;
inside a dplyr verb the wrapper goes around the rtprep call, not the
verb.

## See also

[rules](https://www.gfrischkorn.org/rtprep/reference/rules.md) for the
rules themselves;
[`rt_keep()`](https://www.gfrischkorn.org/rtprep/reference/rt_keep.md)
for the keep vector alone;
[`screen_fits()`](https://www.gfrischkorn.org/rtprep/reference/screen_fits.md)
for the per-group table alone;
[`screen_compare()`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md)
to apply several rules at once;
[`rt_summary()`](https://www.gfrischkorn.org/rtprep/reference/rt_summary.md)
to aggregate what survives.

## Examples

``` r
rt <- c(0.12, 0.31, 0.35, 0.38, 0.42, 0.47, 0.55, 2.90)
rt_screen(rt, rule_cutoff(0.18, 2.5))
#> <rtprep screen> 8 trials, cutoff(0.18, 2.5), 1 group
#>   kept 6 (75.0%), dropped 2 (25.0%)
#>   reasons: too_fast 1, too_slow 1
#>   policy: keep where .prob > 0.5
#>   per-group diagnostics: screen_fits(), or attr(x, "fits") -- 1 row
#> 
#>   .keep .prob             .rule  .reason
#> 1 FALSE     0 cutoff(0.18, 2.5) too_fast
#> 2  TRUE     1 cutoff(0.18, 2.5)     <NA>
#> 3  TRUE     1 cutoff(0.18, 2.5)     <NA>
#> 4  TRUE     1 cutoff(0.18, 2.5)     <NA>
#> 5  TRUE     1 cutoff(0.18, 2.5)     <NA>
#> 6  TRUE     1 cutoff(0.18, 2.5)     <NA>
#> # 2 more trials; as.data.frame(x) for all of them

# rules are group-aware without the package depending on dplyr
id <- rep(c("a", "b"), each = 4)
scr <- rt_screen(rt, rule_sd(2), .by = id)
attr(scr, "fits")
#>   .group n_trials n_dropped prop_dropped center     scale       lower    upper
#> 1      a        4         0            0  0.290 0.1169045  0.05619096 0.523809
#> 2      b        4         0            0  1.085 1.2111840 -1.33736799 3.507368

# a missing key: left unscreened, or screened as a group of its own
id <- c(1, 1, NA, 1, 2, 2, NA, 2)
rt <- c(0.40, 0.45, 0.50, 0.42, 0.48, 0.46, 0.44, 0.52)
rt_screen(rt, rule_sd(2), .by = id)$.reason
#> [1] NA        NA        "missing" NA        NA        NA        "missing"
#> [8] NA       
rt_screen(rt, rule_sd(2), .by = addNA(factor(id)))$.reason
#> [1] NA NA NA NA NA NA NA NA

# a rule that reads accuracy takes it by name
correct <- c(0, 1, 1, 1, 0, 1, 1, 1)
rt_screen(rt, rule_ewma(lambda = 0.1), response = correct)
#> <rtprep screen> 8 trials, ewma(0.1, 1.5), 1 group
#>   kept 4 (50.0%), dropped 4 (50.0%)
#>   reasons: too_fast 4
#>   policy: keep where .prob > 0.5
#>   per-group diagnostics: screen_fits(), or attr(x, "fits") -- 1 row
#> 
#>   .keep .prob          .rule  .reason
#> 1 FALSE     0 ewma(0.1, 1.5) too_fast
#> 2 FALSE     0 ewma(0.1, 1.5) too_fast
#> 3  TRUE     1 ewma(0.1, 1.5)     <NA>
#> 4 FALSE     0 ewma(0.1, 1.5) too_fast
#> 5  TRUE     1 ewma(0.1, 1.5)     <NA>
#> 6  TRUE     1 ewma(0.1, 1.5)     <NA>
#> # 2 more trials; as.data.frame(x) for all of them
```
