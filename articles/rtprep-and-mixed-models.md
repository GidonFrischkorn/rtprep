# Before a mixed model: lme4 and brms

A mixed model of response times is fitted to trials, so every decision
about which trials to keep is made before the model sees them. This page
follows that decision through `lme4` and `brms`: on which scale a
criterion is evaluated, how much the fixed effect depends on the rule,
what screening on a fitted model’s residuals involves, and what the data
have to look like for `brms` to accept them. Nothing here recommends a
rule. The page shows what each choice does to the trials and to the
estimate. Every number in the prose is computed when the page is built;
quotations and statements about `brms` say where they come from.

``` r

library(rtprep)
library(dplyr)
library(lme4)
```

The data are a simulated study from
[`r_contaminated_simulation()`](https://www.gfrischkorn.org/rtprep/reference/r_contaminated_simulation.md),
so the contaminants are labelled. The page does not use the labels.
There are 30 participants, two conditions (`hard` and `easy`, with a
higher drift in `easy`) and 60 trials per participant and condition.
`rate` is each participant’s probability of a contaminant trial, drawn
here between .02 and .12, and `process = "mixed"` mixes the three
contaminant processes: leading-edge anticipations, delayed start-ups and
informationless responses. The data frame has `id`, `condition`,
`trial`, `rt` in seconds, `response` (1 for a correct response, 0 for an
error), the labels and the generating values; `drift`, `bound` and `ndt`
are the diffusion model’s drift rate, boundary separation and
non-decision time
([`?r_contaminated_simulation`](https://www.gfrischkorn.org/rtprep/reference/r_contaminated_simulation.md)
has the rest).

``` r

set.seed(2026)
study <- r_contaminated_simulation(
  n_participants = 30, n_trials = 60,
  conditions = list(hard = list(), easy = list(drift = 0.5)),
  rate = function(n) runif(n, 0.02, 0.12),
  par = list(
    drift = function(n) rnorm(n, 1.5, 0.2),
    bound = function(n) rnorm(n, 1.2, 0.1),
    ndt = function(n) rnorm(n, 0.3, 0.03)
  ),
  process = "mixed"
)
study$log_rt <- log(study$rt)
cells <- study[c("id", "condition")] # one cell per participant and condition
```

## The scale a criterion is evaluated on

`rule_sd(2.5)` flags a trial more than 2.5 standard deviations from the
mean and `rule_mad(2.5)` more than 2.5 median absolute deviations from
the median, each computed within the cells that `.by` names (a vector or
a data frame of grouping columns; here `cells`). Both take a
`transform`: the location and spread are computed on seconds (`"none"`),
on log response times (`"log"`) or on speed, 1/rt (`"inverse"`). The
bounds that
[`screen_fits()`](https://www.gfrischkorn.org/rtprep/reference/screen_fits.md)
reports stay in seconds whichever scale was used.
[`rule_cutoff()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
and
[`rule_mixture()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
have no `transform`; a cutoff is always in seconds. The same multiplier
flags different trials on different scales, because a criterion that is
symmetric on one scale is not symmetric on another.
[`screen_compare()`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md)
puts the decisions side by side before any model is fitted. “Dropped” is
the share of trials flagged; the Jaccard index is the trials two rules
both flag divided by the trials either flags; `n_only_x` and `n_only_y`
count the trials only the first or only the second rule of a row flags:

``` r

scales <- list(
  "SD 2.5, seconds" = rule_sd(2.5),
  "SD 2.5, log"     = rule_sd(2.5, transform = "log"),
  "SD 2.5, speed"   = rule_sd(2.5, transform = "inverse"),
  "MAD 2.5, log"    = rule_mad(2.5, transform = "log")
)
cmp <- screen_compare(study$rt, scales, .by = cells)
cmp
#> <rtprep comparison> 3600 trials, 4 rules
#> 
#>   SD 2.5, seconds              dropped   2.9%
#>   SD 2.5, log                  dropped   2.3%
#>   SD 2.5, speed                dropped   0.8%
#>   MAD 2.5, log                 dropped   4.2%
#> 
#>   least agreement: SD 2.5, speed vs MAD 2.5, log, 96.0% of decisions (Jaccard 0.12)
cmp$agreement[c("rule_x", "rule_y", "n_only_x", "n_only_y", "n_both", "jaccard")]
#>            rule_x        rule_y n_only_x n_only_y n_both   jaccard
#> 1 SD 2.5, seconds   SD 2.5, log       24        1     81 0.7641509
#> 2 SD 2.5, seconds SD 2.5, speed       86       11     19 0.1637931
#> 3 SD 2.5, seconds  MAD 2.5, log       11       58     94 0.5766871
#> 4     SD 2.5, log SD 2.5, speed       63       11     19 0.2043011
#> 5     SD 2.5, log  MAD 2.5, log        4       74     78 0.5000000
#> 6   SD 2.5, speed  MAD 2.5, log       11      133     19 0.1165644
```

On seconds and on log the SD rule flags 81 trials in common, seconds
alone flags 24 and log alone 1 (Jaccard 0.76). On speed the same
multiplier flags both tails: 11 of the trials it flags are too fast and
19 too slow, and it shares 19 of its 30 trials with the seconds rule
(Jaccard 0.16). The rule MAD 2.5, log flags the most trials, 152 in all.

Which scale to screen on, given the scale the model uses, is not settled
on this page. The comparison shows what each option does to the trials;
whether a criterion should match the model’s scale is an open question.

## A sensitivity analysis with `lmer()`

Fitting the same model under several rules needs no helper.
[`rt_keep()`](https://www.gfrischkorn.org/rtprep/reference/rt_keep.md)
returns the logical vector of kept trials
([`rule_none()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
keeps all), so the loop is a function that screens, fits and returns the
row of a table. The model has a random intercept per participant. The
criteria are evaluated on the scale each rule names, while every model
here is fitted to log response times.

``` r

rules <- list(
  "no screen"       = rule_none(),
  "cutoff 0.3-3 s"  = rule_cutoff(0.3, 3),
  "SD 2.5, seconds" = rule_sd(2.5),
  "SD 2.5, log"     = rule_sd(2.5, transform = "log"),
  "MAD 2.5, log"    = rule_mad(2.5, transform = "log")
)

fit_under <- function(rule) {
  kept <- rt_keep(study$rt, rule, .by = cells, quiet = TRUE)
  fit <- lmer(log_rt ~ condition + (1 | id), data = study[kept, ])
  coefs <- summary(fit)$coefficients["conditioneasy", ]
  data.frame(
    n_kept = sum(kept), estimate = coefs[["Estimate"]],
    se = coefs[["Std. Error"]], singular = isSingular(fit)
  )
}
sensitivity <- do.call(rbind, lapply(rules, fit_under))
sensitivity[c("estimate", "se")] <- round(sensitivity[c("estimate", "se")], 4)
sensitivity
#>                 n_kept estimate     se singular
#> no screen         3600  -0.0793 0.0114    FALSE
#> cutoff 0.3-3 s    3567  -0.0808 0.0113    FALSE
#> SD 2.5, seconds   3495  -0.0772 0.0099    FALSE
#> SD 2.5, log       3518  -0.0833 0.0101    FALSE
#> MAD 2.5, log      3448  -0.0836 0.0096    FALSE
```

The estimate is the `easy` minus `hard` difference in log response time,
negative because `easy` is faster. This page reports its range across
the rules and does not pick a rule: the estimate runs from -0.0836 to
-0.0772, a spread of 0.0064, and the standard error from 0.0096 to
0.0114, a spread of 0.0018. What the change in standard error means is
left open here. In a report, give every rule that was tried and say
which was fixed before the models were fitted.

## Trimming on the residuals of a model

A routine established in the mixed-model literature fits the model,
removes the trials whose standardised residual exceeds 2.5 in absolute
value, and refits. Standardised means centred and divided by one
standard deviation over all the model’s residuals, as
`scale(resid(fit))` computes; it is not
[`rstandard()`](https://rdrr.io/r/stats/influence.measures.html). Baayen
and Milin (2010, pp. 17 to 18) describe it for response times, after a
mild first screen; the page cites them for the procedure and not for its
properties. They apply it only where the model fit shows stress: “If
there is no evidence for stress in the model fit, then removal of
outliers is not necessary and should not be carried out” (p. 18). The
rule does not check that condition. The model is fitted to the trials
the cutoff kept, and `scr` below covers all 3600 trials of `study`, one
row each:

``` r

stage1 <- rule_cutoff(0.3, 3)
keep1 <- rt_keep(study$rt, stage1, quiet = TRUE)
fit1 <- lmer(log_rt ~ condition + (1 | id), data = study[keep1, ])

qqnorm(residuals(fit1), main = "Residuals of the first fit", asp = 1)
qqline(residuals(fit1))
```

![](rtprep-and-mixed-models_files/figure-html/residual-fit-1.png)

[`rule_residual()`](https://www.gfrischkorn.org/rtprep/reference/rule_residual.md)
is the removal step only. It takes the fitted model, and `keep` says
which rows of `study` the model was fitted to, so that each residual is
matched to its trial.
[`rule_then()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
puts it after the cutoff, so that the one screen object carries both
stages:

``` r

staged <- rule_then(stage1, rule_residual(fit1, 2.5, keep = keep1))
scr <- rt_screen(study$rt, staged)
scr
#> <rtprep screen> 3600 trials, then(cutoff(0.3, 3), residual(2.5)), 1 group
#>   kept 3485 (96.8%), dropped 115 (3.2%)
#>   reasons: outliers 82, too_fast 33
#>   policy: keep where .prob > 0.5
#>   per-group diagnostics: screen_fits(), or attr(x, "fits") -- 1 row
#> 
#>   .keep .prob                               .rule .reason
#> 1  TRUE     1 then(cutoff(0.3, 3), residual(2.5))    <NA>
#> 2  TRUE     1 then(cutoff(0.3, 3), residual(2.5))    <NA>
#> 3  TRUE     1 then(cutoff(0.3, 3), residual(2.5))    <NA>
#> 4  TRUE     1 then(cutoff(0.3, 3), residual(2.5))    <NA>
#> 5  TRUE     1 then(cutoff(0.3, 3), residual(2.5))    <NA>
#> 6  TRUE     1 then(cutoff(0.3, 3), residual(2.5))    <NA>
#> # 3594 more trials; as.data.frame(x) for all of them
```

`.keep` marks the trials to keep, `.prob` is the probability that a
trial came from the decision process (0 or 1 for these rules) and
`.reason` says why a trial was dropped: `too_fast` comes from the cutoff
stage and `outliers` from the residual stage.

The refit is yours; `rtprep` does not refit the model. A refit on the
trials that remain computes its standard errors and p values as if those
trials had not been chosen by looking at the model, and `rtprep` does
not correct for that. The report lists its own references;
`toBibtex(scr)` returns them as BibTeX.

``` r

fit2 <- update(fit1, data = study[scr$.keep, ])
rbind(
  first_fit = c(n = nobs(fit1), summary(fit1)$coefficients["conditioneasy", 1:2]),
  refit     = c(n = nobs(fit2), summary(fit2)$coefficients["conditioneasy", 1:2])
)
#>              n    Estimate  Std. Error
#> first_fit 3567 -0.08081460 0.011345794
#> refit     3485 -0.07891552 0.009942576
report_screening(scr)
#> Response times were screened in two stages: absolute cutoffs at 0.3 and
#> 3 seconds, then a criterion of 2.5 standard deviations on the residuals
#> of a Gaussian model of class lmerMod (log_rt ~ condition + (1 | id))
#> fitted to 3567 trials, standardised with one mean and one standard
#> deviation over all its residuals, not within groups. The first stage
#> flagged 33 of the 3600 trials it saw and the second stage flagged 82 of
#> the 3567 trials it saw. The model was fitted to all 3567 trials the
#> first stage left. This removed 115 of the 3600 trials it screened
#> (3.2%). Of the exclusions, 82 were outliers and 33 were fast trials.
#> The first stage's criterion did not read accuracy. The first stage's
#> criterion is described by Ratcliff (1993) and Ulrich and Miller (1994).
#> 
#> [135 words; 2 references; toBibtex(x) for BibTeX]
```

The report names the model’s class and formula, the criterion, and the
number of trials the model was fitted to; it does not say that you
refitted.

For a brms model the rule screens the `Estimate` column of
`residuals(fit)`, observed minus fitted; the page does not fit one. The
call has the same form:

``` r

rule_residual(fit, 2.5, keep = keep)
```

## Preparing the data for `brms`

The [`brm()`](https://paulbuerkner.com/brms/reference/brm.html) calls on
this page are shown and not run (their chunk is marked `eval = FALSE`):
nothing here compiles or samples. What does run is
[`brms::make_standata()`](https://paulbuerkner.com/brms/reference/standata.html),
which builds the data list that
[`brm()`](https://paulbuerkner.com/brms/reference/brm.html) would hand
to Stan, so a formula and a data frame that it accepts are at least well
formed. Three families come up for response times:

``` r

kept <- study[scr$.keep, ]
```

``` r

library(brms)

brm(rt ~ condition + (1 | id), data = kept, family = lognormal())
brm(rt ~ condition + (1 | id), data = kept, family = shifted_lognormal())
brm(rt | dec(response) ~ condition + (1 | id), data = kept, family = wiener())
```

``` r

prepared <- list(
  lognormal = brms::make_standata(
    rt ~ condition + (1 | id), data = kept, family = brms::lognormal()
  ),
  shifted_lognormal = brms::make_standata(
    rt ~ condition + (1 | id), data = kept, family = brms::shifted_lognormal()
  ),
  wiener = brms::make_standata(
    rt | dec(response) ~ condition + (1 | id), data = kept,
    family = brms::wiener()
  )
)
vapply(prepared, function(sd) sd$N, numeric(1))
#>         lognormal shifted_lognormal            wiener 
#>              3485              3485              3485
```

`N` is the number of trials in the data list; the call fails when a
formula, family and data frame do not fit together. `dec(response)`
tells the Wiener model which boundary each response reached. `rtprep`
reads `response` as accuracy, and here the generator’s drift is
positive, so a correct response is also the upper boundary and the same
column serves both. In data where the upper boundary is not the correct
response, `dec()` needs the boundary coding, which is a different column
from the accuracy `rtprep` reads.

### Weights

With `rt | weights(.prob)`, `brms` multiplies each trial’s log density
by its probability of coming from the decision process. A trial with
weight 0 still sets the upper bound of `ndt`. A deterministic rule has a
`.prob` of 0 or 1;
[`rule_mixture()`](https://www.gfrischkorn.org/rtprep/reference/rules.md),
which fits a mixture of the decision process and a contaminant process
in each cell, returns fractions. Passing every trial with its weight,
and not only the kept ones, shows the 0/1 case in `brms`, and the
quantiles show the fractions of the mixture rule:

``` r

study$w_cutoff <- rt_screen(study$rt, rule_cutoff(0.3, 3))$.prob
study$w_mixture <- rt_screen(study$rt, rule_mixture(), .by = cells)$.prob
#> Warning: The model fit did not converge for 1 of 60 fitted group(s); those
#> trials were all kept. See attr(x, "fits") for which.

weighted <- brms::make_standata(
  rt | weights(w_cutoff) ~ condition + (1 | id), data = study,
  family = brms::shifted_lognormal()
)
round(c(
  trials_passed = weighted$N, weight_0 = sum(weighted$weights == 0),
  min_rt_passed = min(weighted$Y),
  min_rt_with_weight = min(weighted$Y[weighted$weights > 0])
), 3)
#>      trials_passed           weight_0      min_rt_passed min_rt_with_weight 
#>           3600.000             33.000              0.214              0.300
round(quantile(study$w_mixture, c(0, 0.05, 0.5, 1)), 3)
#>    0%    5%   50%  100% 
#> 0.000 0.966 0.997 1.000
```

### The bound on `ndt`

For
[`shifted_lognormal()`](https://paulbuerkner.com/brms/reference/brmsfamily.html)
and
[`wiener()`](https://paulbuerkner.com/brms/reference/brmsfamily.html),
`brms` sets the upper bound of `ndt` to the minimum response time in the
data it receives. This was checked in the Stan code
[`make_stancode()`](https://paulbuerkner.com/brms/reference/stancode.html)
generates for brms 2.24.1 and is not claimed for other versions or
models:

``` r

code <- strsplit(brms::make_stancode(
  rt ~ condition + (1 | id), data = kept, family = brms::shifted_lognormal()
), "\n")[[1]]
grep("min_Y|ndt;", code, value = TRUE)
#> [1] "  real min_Y = min(Y);"                                                             
#> [2] "  real<lower=0,upper=min_Y> ndt;  // non-decision time parameter"                   
#> [3] "  lprior += uniform_lpdf(ndt | 0, min_Y)"                                           
#> [4] "    - 1 * log_diff_exp(uniform_lcdf(min_Y | 0, min_Y), uniform_lcdf(0 | 0, min_Y));"
```

The `min_Y` line is the bound; `ndt` is the non-decision time. The
screen therefore sets the bound: the minimum of the response times that
`brms` receives is 0.3003 s after the two-stage screen and 0.2138 s in
the unscreened data.

### Truncation

Data cut at fixed bounds are truncated data (Ulrich & Miller, 1994;
Henrich & Klauer, 2026) and `brms` can model that for
[`lognormal()`](https://paulbuerkner.com/brms/reference/brmsfamily.html)
and
[`shifted_lognormal()`](https://paulbuerkner.com/brms/reference/brmsfamily.html),
not for
[`wiener()`](https://paulbuerkner.com/brms/reference/brmsfamily.html).
The formula takes the bounds, `rt | trunc(lb = 0.3, ub = 3)`. The check
below passes the kept trials, which the screen has already cut at 0.3
and 3 seconds, so it only shows which formulas `brms` accepts:

``` r

accepted <- function(family, formula) {
  tryCatch(
    {
      brms::make_standata(formula, data = kept, family = family)
      "accepted"
    },
    error = function(e) conditionMessage(e)
  )
}
c(
  lognormal = accepted(
    brms::lognormal(), rt | trunc(lb = 0.3, ub = 3) ~ condition + (1 | id)
  ),
  shifted_lognormal = accepted(
    brms::shifted_lognormal(), rt | trunc(lb = 0.3, ub = 3) ~ condition + (1 | id)
  ),
  wiener = accepted(
    brms::wiener(),
    rt | trunc(lb = 0.3, ub = 3) + dec(response) ~ condition + (1 | id)
  )
)
#>                                                          lognormal 
#>                                                         "accepted" 
#>                                                  shifted_lognormal 
#>                                                         "accepted" 
#>                                                             wiener 
#> "Argument 'trunc' is not supported for family 'wiener(identity)'."
```

Ulrich and Miller (1994, p. 35) note that truncation at fixed bounds
does not depend on the response times in the sample, whereas a criterion
in standard deviations from the mean does. What to do about a criterion
that does depend on the sample is not answered here.

### Starting values

EZ estimates (the closed-form diffusion estimates of
[`ez_ddm()`](https://www.gfrischkorn.org/rtprep/reference/ez_ddm.md))
from the screened data can serve as starting values for a `brms` fit;
check that the EZ `ndt` lies below the fastest kept response time first
(a response faster than `ndt` has zero density under a shifted response
time distribution, so a starting `ndt` at or above the fastest kept
response time is an impossible start).
[`rt_summary()`](https://www.gfrischkorn.org/rtprep/reference/rt_summary.md)
with `.by` returns each condition’s mean, variance and counts, the
inputs of
[`ez_ddm()`](https://www.gfrischkorn.org/rtprep/reference/ez_ddm.md),
and the check is one comparison:

``` r

by_condition <- rt_summary(kept$rt, kept$response, .by = kept["condition"])
ez <- ez_ddm(
  by_condition$mean_rt, by_condition$var_rt,
  n_trials = by_condition$n_trials, n_upper = by_condition$n_upper
)
cbind(condition = by_condition$condition, round(ez[c("drift", "bound", "ndt")], 3))
#>   condition drift bound   ndt
#> 1      hard 1.394 1.134 0.316
#> 2      easy 2.078 1.121 0.310
ez$ndt < min(kept$rt)
#> [1] FALSE FALSE
```

`TRUE` means the check is passed. It is passed in 0 of the 2 conditions:
the fastest kept response time is 0.3003 s. Where the check fails, the
EZ `ndt` lies above the bound `brms` places on `ndt` (the `min_Y` line
above), so it cannot serve as a starting value for `ndt` as it stands.

## What to report

The Methods paragraph for a mixed-model analysis names the screen, its
scale and the number of trials it removed, as
[`report_screening()`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
writes it. For a rule on a transformed scale it says so:

``` r

report_screening(
  rt_screen(study$rt, rule_sd(2.5, transform = "log"), .by = cells)
)
#> Response times were screened with a criterion of 2.5 standard
#> deviations around the mean of the log-transformed response times,
#> computed separately within each combination of id and condition (60
#> cells). This removed 82 of the 3600 trials it screened (2.3%), between
#> 0% and 7% per cell. All the exclusions were slow trials. The criterion
#> did not read accuracy, so error trials passed through the screen on
#> their response times alone. The criterion is described by Miller
#> (1991), Cousineau and Chartier (2010), and Miller (2023).
#> 
#> [84 words; 3 references; toBibtex(x) for BibTeX]
```

Report the model’s formula and family, and whether weights or truncation
were used, beside the screen.

## Versions this page was built against

``` r

pkg_version <- function(pkg) {
  if (requireNamespace(pkg, quietly = TRUE)) as.character(packageVersion(pkg)) else "not installed"
}
vapply(c("rtprep", "lme4", "brms"), pkg_version, character(1))
#>   rtprep     lme4     brms 
#>  "0.2.0"  "2.1.0" "2.24.1"
```

## References

Baayen, R. H., & Milin, P. (2010). Analyzing reaction times.
*International Journal of Psychological Research*, *3*(2), 12-28.
<https://doi.org/10.21500/20112084.807>

Henrich, F., & Klauer, K. C. (2026). Modeling truncated and censored
data with the diffusion model in Stan. *Behavior Research Methods*,
*58*, 42. <https://doi.org/10.3758/s13428-025-02822-z>

Ulrich, R., & Miller, J. (1994). Effects of truncation on reaction time
analysis. *Journal of Experimental Psychology: General*, *123*(1),
34-80. <https://doi.org/10.1037/0096-3445.123.1.34>
