# Describe a residual stage before the model exists

Stands for
[`rule_residual()`](https://www.gfrischkorn.org/rtprep/reference/rule_residual.md)
in a plan: a
[`report_screening()`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
of a rule, written before there are data. The plan can say that trials
will be screened on the residuals of a Gaussian model, with the
criterion, the formula you give and what happens to a trial without a
residual. It cannot say which class of model was fitted, to how many
trials, or what the residuals showed, because none of that exists yet.

The object describes and cannot screen:
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md),
[`rt_keep()`](https://www.gfrischkorn.org/rtprep/reference/rt_keep.md),
[`screen_fits()`](https://www.gfrischkorn.org/rtprep/reference/screen_fits.md),
[`screen_compare()`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md),
[`participant_rt()`](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md)
and the report of a screen stop with an error. When the model is fitted,
build the rule with
[`rule_residual()`](https://www.gfrischkorn.org/rtprep/reference/rule_residual.md).

## Usage

``` r
plan_residual(
  formula = NULL,
  n_sd = 2.5,
  unfitted = c("drop", "keep"),
  source = NULL,
  standardised = FALSE
)
```

## Arguments

- formula:

  The formula of the model that will be fitted, as a formula or a single
  string, written in parentheses after "a Gaussian model" in the plan.
  Left out, the plan says "a Gaussian model" and no more. Not given
  together with `source`.

- n_sd:

  A single positive number: the criterion, in standard deviations.

- unfitted:

  What will happen to a trial without a residual: `"drop"` (the default)
  says it will be excluded, `"keep"` that it will be kept without being
  screened by this criterion. Use the value the later
  [`rule_residual()`](https://www.gfrischkorn.org/rtprep/reference/rule_residual.md)
  call will have.

- source:

  For a vector of values rather than a model: a few words naming the
  values, as they read after "on", such as
  `"leverage-adjusted standardised residuals"`. Given, it selects the
  vector route and `formula` must be left out.

- standardised:

  For a vector only. `TRUE` says the values will be compared with `n_sd`
  as given; the default says they will be standardised with one mean and
  one standard deviation.

## Value

An object of class `c("rtprep_rule_residual_plan", "rtprep_rule")` with
the elements `n_sd`, `unfitted`, `standardised`, `formula` (the text of
the formula, or `NULL`) and `source`, and the `label`
`residual(2.5), planned`, or `residual(2.5, as given), planned` with
`standardised = TRUE`. It has no values per trial and no references, and
it composes with
[`rule_then()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md),
[`rule_all()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
and
[`rule_any()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md).

## Details

Nothing here is checked against a model, because there is none. That the
later call uses the same `n_sd` and `unfitted`, and that the model is
Gaussian and has the formula given, is yours to keep. The model route of
[`rule_residual()`](https://www.gfrischkorn.org/rtprep/reference/rule_residual.md)
takes Gaussian models only; for a model of another family, plan the
stage with `source` and later pass the values you want screened as a
vector.

The plan says nothing about whether the criterion depends on what the
residuals show, and names no source for the procedure. What licenses the
rule, and the sentences to add by hand for it, are in
[`rule_residual()`](https://www.gfrischkorn.org/rtprep/reference/rule_residual.md).

## See also

[`rule_residual()`](https://www.gfrischkorn.org/rtprep/reference/rule_residual.md)
for the rule that screens, and
[`report_screening()`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
for the plan.

## Examples

``` r
plan <- rule_then(
  rule_cutoff(0.3, 3),
  plan_residual("log_rt ~ condition + (1 | id)")
)
report_screening(plan, groups = "participant")
#> Response times will be screened in two stages: absolute cutoffs at 0.3
#> and 3 seconds, then a criterion of 2.5 standard deviations on the
#> residuals of a Gaussian model (log_rt ~ condition + (1 | id)),
#> standardised with one mean and one standard deviation over all its
#> residuals, not within groups. The model will be fitted to trials the
#> first stage leaves; a trial without a residual will be excluded. Trials
#> with a missing response time or grouping key will be excluded before
#> screening rather than by the criterion. The first stage's criterion
#> will not read accuracy. The number and percentage of excluded trials
#> will be reported. The first stage's criterion is described by Ratcliff
#> (1993) and Ulrich and Miller (1994).
#> 
#> [121 words; 2 references; toBibtex(x) for BibTeX]
```
