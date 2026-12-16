# Descriptive summaries of response times, one row per cell

The table a classical analysis starts from: trial counts, accuracy, and
the mean, median and standard deviation of the correct and of the error
response times, with quantiles on request. It is what a
repeated-measures ANOVA, a *t*-test or a plot of condition means needs,
written by the package instead of by hand.

[`rt_summary()`](https://www.gfrischkorn.org/rtprep/reference/rt_summary.md)
answers a different question. It returns the inputs of the EZ-diffusion
equations, which are moments over *all* trials, so its `mean_rt` is not
the mean of the correct response times (and under `method = "robust"` it
holds a median). Use `rt_describe()` to describe the data and
[`rt_summary()`](https://www.gfrischkorn.org/rtprep/reference/rt_summary.md)
to fit a model.

## Usage

``` r
rt_describe(
  rt,
  response = NULL,
  .by = NULL,
  weights = NULL,
  stats = c("mean", "median", "sd"),
  probs = NULL
)
```

## Arguments

- rt:

  Numeric vector of response times **in seconds**. `NA` is allowed;
  non-positive and infinite values are an error, and a median above 10
  warns that the times may be in milliseconds; see "Units".

- response:

  Optional response coding of the same length as `rt`, in any form
  [`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
  accepts, read as accuracy: 1 is a correct response and 0 an error. A
  missing response marks a trial that is neither. Without it every trial
  is summarised together and the accuracy columns are absent.

- .by:

  Optional grouping: a vector, a factor, a list of vectors or a data
  frame, each component the length of `rt`. Without it all trials form
  one cell and the result has one row, which is the form
  `dplyr::reframe(.by = )` and `data.table`'s `by =` need.

- weights:

  Optional per-trial weights, typically the `.prob` column of
  [`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md).
  A missing weight is read as 0. Weights enter the mean, the standard
  deviation and the accuracy, and not the counts; see the section on
  weights. They cannot be combined with `"median"` in `stats` or with
  `probs`.

- stats:

  Which of `"mean"`, `"median"` and `"sd"` to return. `NULL` returns
  none, leaving the counts, the accuracy and any quantiles.

- probs:

  Quantile probabilities to add, distinct numbers in \[0, 1\], returned
  in the order given. `NULL` adds none; there is no default set, because
  a default would become a convention.

## Value

A plain `data.frame`. With `.by`, one row per cell that has trials,
preceded by one key column per component of `.by`; without it, exactly
one row. Which columns appear depends on the arguments and never on the
data, so that `reframe()` binds like with like.

**Key columns.** They hold the component's own values and keep its type
(a factor keeps all its levels, including those without trials, which
have no row). They are named as in `.by` when it is a data frame or a
fully named list, `.group` for one unnamed vector, and `.group1` to
`.groupk` for an unnamed or partly named list. Rows are in sorted key
order, factors in level order. Trials with a missing value in any key
form a last row, with `NA` in every key column; there is no warning,
because the row is the notice. Two keys with one name, or a key named
like a column of the result, is an error.

**With `response`:**

- `n_trials`: trials with an observed response time (integer).

- `n_correct`, `n_error`: of those, the trials with a correct and with
  an error response (integer).

- `accuracy`: `n_correct / (n_correct + n_error)`, so over the trials
  that have a response.

- `mean_rt_correct`, `median_rt_correct`, `sd_rt_correct`: statistics of
  the correct trials' response times.

- `q<p>_rt_correct`: one column per element of `probs`.

- `mean_rt_error`, `median_rt_error`, `sd_rt_error`, `q<p>_rt_error`:
  the same for the error trials.

The error block is present whenever `response` is, and is `NA` in a cell
without errors. `n_trials - n_correct - n_error` is the number of trials
whose response is missing.

**Without `response`:** `n_trials`, `mean_rt`, `median_rt`, `sd_rt` and
`q<p>_rt`, over all trials. The names carry no `_correct` because the
trials are not known to be correct.

`<p>` is `100 * probs` to seven significant digits, so
`probs = c(0.1, 0.025)` gives `q10_rt_correct` and `q2.5_rt_correct`.
Only the counts are integer; every other column is double in every row.

## Missing values and small cells

A trial without a response time is left out of every column, the counts
included, whatever its response and its key. An omission coded as an
`NA` response time and an error is therefore not an error here.

A statistic over no trials is `NA`, never `NaN`; the counts are 0. The
standard deviation of one trial is `NA`. There is no minimum cell size
(unlike `min_trials` in
[`rt_summary()`](https://www.gfrischkorn.org/rtprep/reference/rt_summary.md)):
the counts are in every row, and a filter on `n_correct` in your own
script says what you required.

A factor level without trials, or a combination of keys that does not
occur, has no row.

## Weights

With `weights`, the mean is `sum(w * x) / sum(w)` and the standard
deviation uses the reliability-weight variance,
`sum(w * (x - m)^2) / (sum(w) - sum(w^2) / sum(w))`, as
[`rt_summary()`](https://www.gfrischkorn.org/rtprep/reference/rt_summary.md)
does; it reduces to [`sd()`](https://rdrr.io/r/stats/sd.html) for equal
weights and is `NA` with fewer than two trials of positive weight.
Accuracy is `sum(w[correct]) / (sum(w[correct]) + sum(w[error]))`. A
cell whose weights are all 0 has `NA` for these, not an error (where
[`rt_summary()`](https://www.gfrischkorn.org/rtprep/reference/rt_summary.md)
stops).

The counts do not use the weights: `n_trials`, `n_correct` and `n_error`
count the trials passed in, a trial with weight 0 included, as
`n_trials` and `n_upper` do in
[`rt_summary()`](https://www.gfrischkorn.org/rtprep/reference/rt_summary.md).
Weights of 0 and 1 therefore give the statistics of the subset and the
counts of the full cell (see the examples). To count only the trials a
screen kept, subset them first.

The median and the quantiles have no weighted form that is agreed on,
and choosing one would be a preprocessing decision made for you, so
`weights` with `"median"` or with `probs` is an error.

## Quantiles

Quantiles are
[`stats::quantile()`](https://rdrr.io/r/stats/quantile.html) with
`type = 7`, R's default, and there is no `type` argument. With it the
50% quantile equals the median in every cell, so the table cannot
disagree with itself.

## Input from a screen

The function summarises what it is given. After
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
either drop the trials the screen flagged first, or pass
`weights = .prob`; the examples show both. Per-cell results join back to
the data through the key columns and go into
[`stats::aov()`](https://rdrr.io/r/stats/aov.html) or
[`stats::t.test()`](https://rdrr.io/r/stats/t.test.html) as they are.

## See also

[`rt_summary()`](https://www.gfrischkorn.org/rtprep/reference/rt_summary.md)
for the EZ-diffusion inputs,
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
and
[`rt_keep()`](https://www.gfrischkorn.org/rtprep/reference/rt_keep.md)
to decide which trials get here,
[`screen_compare()`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md)
for how rules differ in what they drop.

## Examples

``` r
# one row per participant and condition
cells <- rt_example[c("id", "condition")]
tab <- rt_describe(rt_example$rt, rt_example$response, .by = cells)
tab[1:3, c("id", "condition", "n_trials", "accuracy", "mean_rt_correct")]
#>   id condition n_trials accuracy mean_rt_correct
#> 1 p1      hard      100     0.75       0.5640400
#> 2 p1      easy      100     0.85       0.6273692
#> 3 p2      hard      100     0.89       0.6467469

# a condition table, from the participant means
aggregate(
  cbind(accuracy, mean_rt_correct) ~ condition,
  data = tab, FUN = mean
)
#>   condition accuracy mean_rt_correct
#> 1      hard   0.8425       0.6105378
#> 2      easy   0.8875       0.6098977

# quantiles for a quantile-probability plot
rt_describe(
  rt_example$rt, rt_example$response,
  .by = rt_example$condition,
  stats = NULL, probs = c(0.1, 0.3, 0.5, 0.7, 0.9)
)
#>   .group n_trials n_correct n_error accuracy q10_rt_correct q30_rt_correct
#> 1   hard      400       337      63   0.8425         0.3880          0.456
#> 2   easy      400       355      45   0.8875         0.3934          0.452
#>   q50_rt_correct q70_rt_correct q90_rt_correct q10_rt_error q30_rt_error
#> 1          0.542         0.6426         0.8980    0.3646000       0.4576
#> 2          0.518         0.6214         0.9184    0.3631522       0.4480
#>   q50_rt_error q70_rt_error q90_rt_error
#> 1        0.540       0.7094       1.0802
#> 2        0.533       0.6608       1.0492

# after a screen: drop the flagged trials first ...
keep <- rt_keep(rt_example$rt, rule_mad(2.5), .by = cells)
#> sd(2.5, median, mad): dropped 91 of 800 trials (11.4%)
kept <- rt_example[keep, ]
rt_describe(kept$rt, kept$response, .by = kept$condition)
#>   .group n_trials n_correct n_error  accuracy mean_rt_correct median_rt_correct
#> 1   hard      359       308      51 0.8579387       0.5506037            0.5070
#> 2   easy      350       312      38 0.8914286       0.5248398            0.4915
#>   sd_rt_correct mean_rt_error median_rt_error sd_rt_error
#> 1     0.1545838     0.5280488           0.501   0.1567991
#> 2     0.1280968     0.5192535           0.486   0.1527125

# ... or let each trial count by the probability that it is genuine
scr <- rt_screen(rt_example$rt, rule_mixture("lognormal"), .by = cells)
rt_describe(
  rt_example$rt, rt_example$response,
  .by = rt_example$condition, weights = scr$.prob, stats = c("mean", "sd")
)
#>   .group n_trials n_correct n_error  accuracy mean_rt_correct sd_rt_correct
#> 1   hard      400       337      63 0.8461677       0.5772612     0.1977649
#> 2   easy      400       355      45 0.8890719       0.5580377     0.1726651
#>   mean_rt_error sd_rt_error
#> 1     0.5977743   0.2341549
#> 2     0.5746398   0.2216227

# weights of 0 and 1 equal subsetting for the statistics, not the counts
rt <- c(0.40, 0.50, 0.60, 1.30, 0.30, 0.50)
correct <- c(1, 1, 1, 1, 0, 0)
w <- c(1, 1, 1, 0, 0, 1)
rt_describe(rt, correct, weights = w, stats = c("mean", "sd"))
#>   n_trials n_correct n_error accuracy mean_rt_correct sd_rt_correct
#> 1        6         4       2     0.75             0.5           0.1
#>   mean_rt_error sd_rt_error
#> 1           0.5          NA
rt_describe(rt[w == 1], correct[w == 1], stats = c("mean", "sd"))
#>   n_trials n_correct n_error accuracy mean_rt_correct sd_rt_correct
#> 1        4         3       1     0.75             0.5           0.1
#>   mean_rt_error sd_rt_error
#> 1           0.5          NA
```
