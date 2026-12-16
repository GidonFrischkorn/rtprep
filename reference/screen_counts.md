# Exclusion counts per cell, from the columns of a screen

How many trials each cell lost, and why, from the two columns of
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
that survive
[`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html).
After `mutate()` the screen's per-cell fits are gone; `screen_counts()`
needs only `.keep` and `.reason`, so it counts without refitting the
rule. It is the table behind the sentence "n trials were excluded, k per
cell on average" that a methods section owes.

## Usage

``` r
screen_counts(keep, reason, .by = NULL, reasons = NULL)
```

## Arguments

- keep:

  Logical vector without missing values: the `.keep` column of a screen.

- reason:

  Character vector (or factor) of the same length, `NA` where a trial
  carries no reason: the `.reason` column of the same screen.

- .by:

  Optional cells to count within, in any form
  [`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
  accepts for `.by` and the length of `keep`. Without it all trials form
  one cell and the result has one row and no key column, which is the
  form `dplyr::reframe(.by = )` needs.

- reasons:

  Optional character vector of further reasons that always get a count
  column, 0 where a cell has none. A reason found in the data gets a
  column anyway, but inside `dplyr::reframe(.by = )` each cell is
  counted on its own, so a reason that only some cells have, such as
  `"outliers"` or `"not_fitted"` from
  [`rule_residual()`](https://www.gfrischkorn.org/rtprep/reference/rule_residual.md),
  would be a column in some cells and missing in others, and the cells
  bind with `NA`. Naming the reasons here gives every cell the same
  columns: inside `reframe()`, call
  `screen_counts(keep, reason, reasons = c("not_fitted", "outliers"))`
  to get the same columns in every cell.

## Value

A plain `data.frame`, one row per cell.

**Key columns** come first, only with `.by`: one per component of `.by`,
holding the component's own values in their own type, so that the table
joins back to the data. They are named as in `.by` when it is a data
frame (or
[`dplyr::pick()`](https://dplyr.tidyverse.org/reference/pick.html)) or a
fully named list, `.group` for one unnamed vector, and `.group1` to
`.groupk` for an unnamed or partly named list. Rows are in sorted key
order, factors in level order. Trials with a missing value in any key
form a last row with `NA` in every key column. Two keys with one name,
or a key named like a count column, is an error.

**Count columns**, always in this order:

- `n_trials`: trials the rule saw, those whose reason is not `"missing"`
  (integer);

- `n_dropped`: of those, the trials not kept (integer);

- `prop_dropped`: `n_dropped / n_trials`, `NA` when `n_trials` is 0;

- `n_missing`: trials with the reason `"missing"`, the response times
  and keys the rule could not use;

- `n_too_fast`, `n_too_slow`, `n_contaminant`: trials with that reason,
  present and 0 when none, so that the cells of a `reframe()` bind;

- `n_<reason>`: one further column per other reason found or named in
  `reasons`, as a custom rule's, in alphabetical order.

`n_trials`, `n_dropped` and `prop_dropped` have the meaning and the
values of the same columns of
[`screen_fits()`](https://www.gfrischkorn.org/rtprep/reference/screen_fits.md).
`n_trials + n_missing` is the number of trials the cell was given. Under
`policy = "probabilistic"` or a `threshold` of 1 a trial can be dropped
without a reason, so the reason counts need not add up to `n_dropped`;
they never exceed it.

## See also

[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
for the columns it takes,
[`screen_fits()`](https://www.gfrischkorn.org/rtprep/reference/screen_fits.md)
for the rule's fitted values per cell,
[`report_screening()`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
for the table in prose.

## Examples

``` r
scr <- rt_screen(
  rt_example$rt, rule_mad(2.5),
  .by = rt_example[c("id", "condition")]
)

# from the columns, as after mutate()
counts <- screen_counts(
  scr$.keep, scr$.reason,
  .by = rt_example[c("id", "condition")]
)
head(counts)
#>   id condition n_trials n_dropped prop_dropped n_missing n_too_fast n_too_slow
#> 1 p1      hard      100        15         0.15         0          0         15
#> 2 p1      easy      100        10         0.10         0          0         10
#> 3 p2      hard      100         8         0.08         0          0          8
#> 4 p2      easy      100        10         0.10         0          0         10
#> 5 p3      hard      100         8         0.08         0          0          8
#> 6 p3      easy      100        11         0.11         0          0         11
#>   n_contaminant
#> 1             0
#> 2             0
#> 3             0
#> 4             0
#> 5             0
#> 6             0

# one row for everything
screen_counts(scr$.keep, scr$.reason)
#>   n_trials n_dropped prop_dropped n_missing n_too_fast n_too_slow n_contaminant
#> 1      800        91      0.11375         0          0         91             0

# per condition, with the rule's own reasons
screen_counts(scr$.keep, scr$.reason, .by = rt_example["condition"])
#>   condition n_trials n_dropped prop_dropped n_missing n_too_fast n_too_slow
#> 1      hard      400        41       0.1025         0          0         41
#> 2      easy      400        50       0.1250         0          0         50
#>   n_contaminant
#> 1             0
#> 2             0

# a reason that this subset does not have, so that cells bind
screen_counts(scr$.keep, scr$.reason, reasons = "outliers")
#>   n_trials n_dropped prop_dropped n_missing n_too_fast n_too_slow n_contaminant
#> 1      800        91      0.11375         0          0         91             0
#>   n_outliers
#> 1          0
```
