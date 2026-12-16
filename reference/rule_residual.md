# Screen on the residuals of a fitted model

Flags the trials whose standardised residual from a model you have
fitted lies more than `n_sd` from zero, in either direction. The model
is fitted before the screen and outside it. The rule takes the fitted
model, or a vector of values, standardises the residuals once over all
trials and carries them to
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
one per trial, so it composes with
[`rule_then()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
and
[`rule_all()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
like any rule.
[`report_screening()`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
names the model's family, class and formula, the number of trials it was
fitted to and the criterion.

## Usage

``` r
rule_residual(
  x,
  n_sd = 2.5,
  keep = NULL,
  unfitted = c("drop", "keep"),
  source = NULL,
  standardised = FALSE
)
```

## Arguments

- x:

  A fitted Gaussian model with
  [`residuals()`](https://rdrr.io/r/stats/residuals.html) and
  [`family()`](https://rdrr.io/r/stats/family.html) methods, or a
  numeric vector of values to screen. The model itself is not stored.

- n_sd:

  A single positive number. A trial is flagged when its absolute
  standardised value exceeds `n_sd`; a value equal to it is kept.

- keep:

  Which trials of the data passed to
  [`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
  the model was fitted to: a logical vector without `NA`, in data order.
  `NULL` (the default) means there is one value per trial.

- unfitted:

  What happens to a trial without a residual: `"drop"` (the default)
  excludes it with the reason `"not_fitted"`, `"keep"` keeps it without
  screening it. See "Trials without a residual".

- source:

  For a vector, a few words naming the values as they read after "on" in
  the report, such as `"leverage-adjusted standardised residuals"`.
  Required for a vector and an error with a model, which is named by its
  family and class.

- standardised:

  For a vector only. `FALSE` (the default) centres the values and
  divides them by their standard deviation. `TRUE` says they are already
  in standard deviation units: they are compared with `n_sd` as given,
  and the declaration is checked; see "Gaussian models only".

## Value

An object of class `c("rtprep_rule_residual", "rtprep_rule")`. Its
elements are the standardised values `z` and the logical `in_keep`, one
per trial; `n_sd`, `unfitted`, `standardised` and `source` as given;
`model_class`, `model_family` and `model_formula` (text, `NULL` where
there is none) describing the model; `n_model`, the number of trials
with a residual; and the `label`, `residual(2.5)` or, for values
screened as given, `residual(2.5, as given)`.

## Details

The criterion comes from a model you have fitted, and rtprep does not
refit it. A refit on the trials that remain computes its standard errors
and p values as if those trials had not been chosen by looking at the
model, and rtprep does not correct for that. Choose the criterion before
you look at the estimates your analysis is about.
[`screen_compare()`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md)
shows how far other rules would have changed which trials were excluded;
if you report the analysis under several rules, report every one and say
which was chosen in advance. Trying several exclusion procedures and
reporting one of them inflates the Type 1 error rate (Miller, 2023).

A flagged trial has `.reason` `"outliers"`, and a trial excluded for
having no residual has `"not_fitted"`.
[`screen_fits()`](https://www.gfrischkorn.org/rtprep/reference/screen_fits.md)
reports, per cell, `n_residual` (trials with a residual) and
`n_no_residual` (trials without one). There are no bounds on the
response time: the criterion is on the residual, and the response time
it corresponds to differs from trial to trial with the model's
prediction.

## The procedure

Baayen and Milin (2010, pp. 17-18) describe the procedure. After a mild
first screen they fit the model, inspect its residuals in a
quantile-quantile plot and, finding the model stressed, remove the
trials beyond 2.5 standard deviations of the standardised residuals and
refit. They add that without evidence of stress in the fit the removal
"is not necessary and should not be carried out". Their model was fitted
to inverse-transformed response times, and they name Cook's distance
among the diagnostics that may remove fewer trials.

The rule is the removal step only. Looking at the residuals first, with
`qqnorm(residuals(fit))` for example, and refitting afterwards are
yours.

## What standardised means here

The residuals are centred on their mean and divided by their standard
deviation, `(r - mean(r)) / sd(r)`, with one mean and one standard
deviation over all of them. That is what `scale(resid(fit))` computes,
the code of Baayen and Milin (2010).

Leverage is not applied, so the values are not those of
[`stats::rstandard()`](https://rdrr.io/r/stats/influence.measures.html),
and with few trials per parameter the two can decide differently. To
screen on leverage-adjusted residuals, pass them as values that are
already standardised:

    rule_residual(
      rstandard(fit), 2.5,
      source = "leverage-adjusted standardised residuals",
      standardised = TRUE
    )

For a model fitted with lme4, `residuals(fit, scaled = TRUE)` divides by
the model's residual standard deviation and does not centre; the two
scales are close and can differ for a trial near the criterion.

## Gaussian models only

A model is accepted when `family(x)` says it is Gaussian, whatever its
class and link: [`lm()`](https://rdrr.io/r/stats/lm.html), a Gaussian
[`glm()`](https://rdrr.io/r/stats/glm.html),
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html). For these the
residual that `residuals(x)` returns by default is the observed value
minus the fitted one, with one exception: for a
[`glm()`](https://rdrr.io/r/stats/glm.html) fitted with `weights` it is
that difference multiplied by the square root of the trial's weight. The
rule screens what `residuals(x)` returns. When that is a matrix with a
column `Estimate`, as it is for a brms model, that column is used.

A model of another family is refused, and so is one whose class has no
[`family()`](https://rdrr.io/r/stats/family.html) method
([`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) models have
none): what a standardised residual is there is a decision the rule does
not take for you. Compute the values you want screened and pass them as
a vector with a `source`.

Values passed with `standardised = TRUE` are compared with `n_sd` as
they are. Values that are not in standard deviation units would then
flag no trial, or nearly every trial, with nothing to show for it, so
the declaration is checked: the standard deviation or the median
absolute deviation ([`stats::mad()`](https://rdrr.io/r/stats/mad.html))
of the values has to lie between 2/3 and 3/2. The check guards against a
wrong scale and does not prove a right one. Values that are not
standardised pass it when their standard deviation happens to lie near
1, as response times in seconds with many slow trials can, and
externally studentised residuals
([`stats::rstudent()`](https://rdrr.io/r/stats/influence.measures.html))
from a model fitted to about ten trials can be refused.

## One standard deviation for all trials

The criterion is fixed when the rule is built, from one mean and one
standard deviation over all residuals. `.by` in
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
therefore changes the per-cell counts and not the decisions, and the
report does not say that the criterion was computed within groups.

For a criterion within participants, standardise within participant and
pass the vector:

    z <- ave(residuals(fit), d$id, FUN = function(r) (r - mean(r)) / sd(r))
    rule_residual(
      z, 2.5,
      source = "residuals standardised within participant",
      standardised = TRUE
    )

Do not fit the model or build the rule inside
[`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
or a grouped `mutate()`. A rule built from all trials stops there on the
length check, and one model per group gives one rule per group, all with
the same label and with no screen that
[`report_screening()`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
could describe.

## Trials without a residual

A trial has no residual when it lies outside `keep`, or when the model
returned `NA` for it, as it does for a missing predictor under
`na.action = na.exclude`. The two are treated alike. By default the
trial is excluded with the reason `"not_fitted"`, so that `.keep` marks
the trials a refit of the same model uses, and
[`print()`](https://rdrr.io/r/base/print.html) of the screen shows how
many there were. `unfitted = "keep"` keeps such trials, unscreened, for
a model that was fitted to a subset on purpose: correct responses only,
say, with the error trials needed afterwards.

Residuals are matched to trials by position. Without `keep` there has to
be one value per trial of the `rt` passed to
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md),
in the same order. With `keep`, the values are placed in order on the
trials where `keep` is `TRUE`, and `sum(keep)` has to equal the number
of values; the errors name the two numbers that met. Under the default
`na.omit` a model drops the rows with a missing outcome or predictor and
returns fewer residuals than the rows it was given: build `keep` from
the rows it used, or fit with `na.action = na.exclude`. The names of the
residuals are not used, because they are row names, which a tibble or a
reordered data frame does not preserve.

Inside
[`rule_then()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
the trials `keep` marks are also compared with the trials the stage
sees. When the model was fitted to trials that an earlier stage removed,
the screen stops: the criterion was fixed before the screen ran, so the
staged form would only add the claim that the model came after those
stages. Fit the model to the trials the earlier stages left, or combine
the rules with
[`rule_all()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md).
Without `keep`, the trials the model was fitted to are those with a
residual, so a model fitted with `na.action = na.exclude` to the trials
the earlier stages left is accepted. A trial the stage sees and the
model did not follows `unfitted`.

## What the rule cannot know

- Whether each residual belongs to its trial. Between `keep` and the
  model only a count is compared, and inside
  [`rule_then()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
  the set of trials `keep` marks. Neither checks how the model was
  estimated.

- Whether you refitted the model after the screen. The report does not
  say that you did.

- Whether the residuals were inspected before screening, which is the
  condition Baayen and Milin (2010) set for screening at all.

- Whether the rule was built from a model fitted to one group of
  several.

## References

Baayen, R. H., & Milin, P. (2010). Analyzing reaction times.
*International Journal of Psychological Research*, *3*(2), 12–28.
[doi:10.21500/20112084.807](https://doi.org/10.21500/20112084.807)

Miller, J. (2023). Outlier exclusion procedures for reaction time
analysis: The cures are generally worse than the disease. *Journal of
Experimental Psychology: General*, *152*(11), 3189–3217.
[doi:10.1037/xge0001450](https://doi.org/10.1037/xge0001450)

## See also

[rules](https://www.gfrischkorn.org/rtprep/reference/rules.md) for the
criteria computed from the response times themselves;
[`rule_then()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
and
[`rule_all()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
to combine this rule with them;
[`screen_compare()`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md)
for what other rules would have excluded;
[`report_screening()`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
for the paragraph;
[`plan_residual()`](https://www.gfrischkorn.org/rtprep/reference/plan_residual.md)
to describe the stage in a plan before the model exists.

## Examples

``` r
d <- rt_example
d$log_rt <- log(d$rt)

# a mild first screen, and a model on what it left
stage1 <- rule_cutoff(0.3, 3)
keep1 <- rt_keep(d$rt, stage1, quiet = TRUE)
fit1 <- lm(log_rt ~ condition + id, data = d[keep1, ])

# screen on the residuals only where they show strain
qqnorm(residuals(fit1))


staged <- rule_then(stage1, rule_residual(fit1, 2.5, keep = keep1))
scr <- rt_screen(d$rt, staged)
screen_fits(d$rt, staged)
#>   .group n_trials n_dropped prop_dropped r1_lower r1_upper r1_n_seen
#> 1    all      800        25      0.03125      0.3        3       800
#>   r1_n_flagged r2_n_residual r2_n_no_residual r2_n_seen r2_n_flagged
#> 1            4           796                0       796           21

# the refit is yours; the report does not claim it
fit2 <- update(fit1, data = d[scr$.keep, ])
report_screening(scr)
#> Response times were screened in two stages: absolute cutoffs at 0.3 and
#> 3 seconds, then a criterion of 2.5 standard deviations on the residuals
#> of a Gaussian model of class lm (log_rt ~ condition + id) fitted to 796
#> trials, standardised with one mean and one standard deviation over all
#> its residuals, not within groups. The first stage flagged 4 of the 800
#> trials it saw and the second stage flagged 21 of the 796 trials it saw.
#> The model was fitted to all 796 trials the first stage left. This
#> removed 25 of the 800 trials it screened (3.1%). Of the exclusions, 21
#> were outliers and 4 were fast trials. The first stage's criterion did
#> not read accuracy. The first stage's criterion is described by Ratcliff
#> (1993) and Ulrich and Miller (1994).
#> 
#> [133 words; 2 references; toBibtex(x) for BibTeX]
```
