# Compare what several screening rules would remove

Applies every rule once and reports where they disagree. This is the
question the package exists to make askable: *what would a different
preprocessing choice have removed?* That is normally unanswerable,
because each rule's implementation returns a different shape.

## Usage

``` r
screen_compare(
  rt,
  rules,
  response = NULL,
  .by = NULL,
  policy = c("threshold", "probabilistic"),
  threshold = 0.5
)

# S3 method for class 'rtprep_comparison'
print(x, ...)

# S3 method for class 'rtprep_comparison'
summary(object, ...)

# S3 method for class 'rtprep_comparison_summary'
print(x, ...)

# S3 method for class 'rtprep_comparison'
plot(x, ...)

# S3 method for class 'rtprep_comparison'
as.data.frame(x, row.names = NULL, optional = FALSE, ...)

# S3 method for class 'rtprep_comparison'
tidy(x, what = c("rules", "cells", "agreement"), ...)

# S3 method for class 'rtprep_comparison'
autoplot(object, ...)
```

## Arguments

- rt, response, .by, policy, threshold:

  As in
  [`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md),
  and forwarded unchanged.

- rules:

  A [`list()`](https://rdrr.io/r/base/list.html) of rule objects; see
  [rules](https://www.gfrischkorn.org/rtprep/reference/rules.md). Names
  become the labels in the output; unnamed entries take the rule's own
  label.

- x:

  An `rtprep_comparison`, or for `print.rtprep_comparison_summary()` an
  `rtprep_comparison_summary`.

- ...:

  Ignored.

- object:

  An `rtprep_comparison`.

- row.names, optional:

  Ignored.

- what:

  For `tidy()`: `"rules"` (the default) for one row per rule, `"cells"`
  for the drop rates per rule and cell, or `"agreement"` for the
  pairwise agreement.

## Value

An object of class `rtprep_comparison`: a list with

- `keep`, `prob`, `reason`:

  matrices, `length(rt)` rows by one column per rule, so downstream
  analysis needs nothing else.

- `drops`:

  one row per rule and group: `n_trials`, `n_dropped`, `prop_dropped`,
  and a count column per reason, named by the reason. A reason that
  shares a name with one of the other columns gets a suffix, such as
  `n_trials_1`.

- `agreement`:

  one row per rule pair: `agree`, `jaccard`, and the counts behind them,
  computed on the trials both rules could use (see Details).

- `fits`:

  the per-group fit diagnostics, stacked, with a `.rule` column.

[`summary()`](https://rdrr.io/r/base/summary.html) returns an
`rtprep_comparison_summary`: the `drops` and `agreement` tables, printed
by their own method. It is a value, not a side effect, so
`s <- summary(cmp)` is quiet and `s$drops` is the table.
[`print()`](https://rdrr.io/r/base/print.html) and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) return their
input invisibly.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws the drop
rate of each rule with
[`graphics::barplot()`](https://rdrr.io/r/graphics/barplot.html),
whether or not ggplot2 is installed; `autoplot()` returns the same bars
as a ggplot, with one row per rule (`rule`, `drop_rate`) in its data.

[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) returns
one row per trial and rule, all trials of the first rule and then the
next, a plain `data.frame`: `.trial` (the trial's position in the input
vectors, integer), `.rule` (the label in `colnames(x$keep)`), and that
rule's `.keep`, `.prob` and `.reason`. The grouping is not stored in a
comparison, so it is not in the table; `.trial` joins it back to the
data. `tidy()` is described in the Methods section below.

## Details

`agree` and `jaccard` answer different questions and diverge exactly
where it matters. Two rules that each drop 2% of trials and never the
same one agree on 96% of decisions, and have a Jaccard index of zero.
Agreement alone would call them interchangeable. Jaccard is `NA`, not 1,
when neither rule dropped anything: no overlap can be computed from two
empty sets.

Each pair is compared on the trials both rules could use: those for
which neither rule gives the reason `"missing"` (a missing response
time, a missing `.by` key, or a missing `response` for a rule that reads
it). A trial that is missing for either rule of a pair is left out of
that pair, so a trial missing for one rule only still counts in that
rule's pairs with rules that could use it. In `agreement`, `agree` is
the share of the compared trials that the two rules keep or drop alike;
`n_only_x` and `n_only_y` count the compared trials that only the first
or only the second rule drops, and `n_both` those that both drop;
`jaccard` is `n_both` over the compared trials that at least one rule
drops. When no trial can be compared, `agree` is `NA`. `keep`, `prob`,
`reason` and `drops` cover every trial, missing ones included.

## Units

Every time is in seconds. See "Units" in
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
for what is checked and how often it warns.

## Methods

These methods work on the object `screen_compare()` returns; the trials
of a comparison are in `x$keep`, `x$prob` and `x$reason`, or in the long
table [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)
makes of them.

`tidy()` is registered on the `generics` package, which `broom`
re-exports. With `what = "rules"`, the default, it returns one row per
rule: `.rule`, `n_trials` (the trials the rule saw), `n_dropped`,
`prop_dropped`, `n_missing`, and one `n_<reason>` column per reason
found in any rule, 0 where a rule never gives it. `what = "cells"`
returns `x$drops` and `what = "agreement"` returns `x$agreement`, both
unchanged. There is no `glance()` of a comparison.

## See also

[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
for a single rule,
[`r_contaminated()`](https://www.gfrischkorn.org/rtprep/reference/r_contaminated.md)
to score the comparison against known ground truth.

## Examples

``` r
set.seed(2)
d <- r_contaminated(300, process = "mixed", rate = 0.1)
cmp <- screen_compare(
  d$rt,
  list(
    cutoff = rule_cutoff(0.18, 3),
    sd = rule_sd(2.5),
    recursive = rule_recursive("modified")
  )
)
cmp
#> <rtprep comparison> 300 trials, 3 rules
#> 
#>   cutoff                       dropped   0.0%
#>   sd                           dropped   2.3%
#>   recursive                    dropped   1.7%
#> 
#>   least agreement: cutoff vs sd, 97.7% of decisions (Jaccard 0.00)
cmp$agreement
#>   rule_x    rule_y     agree   jaccard n_only_x n_only_y n_both
#> 1 cutoff        sd 0.9766667 0.0000000        0        7      0
#> 2 cutoff recursive 0.9833333 0.0000000        0        5      0
#> 3     sd recursive 0.9933333 0.7142857        2        0      5

# one row per trial and rule
head(as.data.frame(cmp))
#>   .trial  .rule .keep .prob .reason
#> 1      1 cutoff  TRUE     1    <NA>
#> 2      2 cutoff  TRUE     1    <NA>
#> 3      3 cutoff  TRUE     1    <NA>
#> 4      4 cutoff  TRUE     1    <NA>
#> 5      5 cutoff  TRUE     1    <NA>
#> 6      6 cutoff  TRUE     1    <NA>

plot(cmp)

if (requireNamespace("generics", quietly = TRUE)) {
  generics::tidy(cmp)
}
#>       .rule n_trials n_dropped prop_dropped n_missing n_too_fast n_too_slow
#> 1    cutoff      300         0   0.00000000         0          0          0
#> 2        sd      300         7   0.02333333         0          0          7
#> 3 recursive      300         5   0.01666667         0          0          5
#>   n_contaminant
#> 1             0
#> 2             0
#> 3             0
if (requireNamespace("ggplot2", quietly = TRUE)) {
  ggplot2::autoplot(cmp)
}

```
