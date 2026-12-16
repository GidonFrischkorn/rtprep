# Methods for a screening result

[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
returns one row per trial with the per-group diagnostics attached as an
attribute. [`print()`](https://rdrr.io/r/base/print.html) reports what
was removed and why before the rows, because the count is usually the
answer wanted and the rows are usually too many to read.

## Usage

``` r
# S3 method for class 'rtprep_screen'
summary(object, ...)

# S3 method for class 'summary.rtprep_screen'
print(x, ...)

# S3 method for class 'rtprep_screen'
tidy(x, ...)

# S3 method for class 'rtprep_screen'
glance(x, ...)

# S3 method for class 'rtprep_screen'
plot(
  x,
  y,
  bounds = TRUE,
  cells = NULL,
  max_cells = 12L,
  breaks = 30L,
  col = c("grey70", "#D55E00"),
  ...
)

# S3 method for class 'rtprep_screen'
autoplot(
  object,
  rt,
  bounds = TRUE,
  cells = NULL,
  max_cells = 12L,
  bins = 30L,
  ...
)

# S3 method for class 'rtprep_screen'
format(x, ...)

# S3 method for class 'rtprep_screen'
print(x, n = 6L, ...)

# S3 method for class 'rtprep_screen'
as.data.frame(x, row.names = NULL, optional = FALSE, ...)

# S3 method for class 'rtprep_screen'
x[i, j, drop = TRUE]

# S3 method for class 'rtprep_screen'
rbind(
  ...,
  deparse.level = 1,
  make.row.names = TRUE,
  stringsAsFactors = FALSE,
  factor.exclude = TRUE
)
```

## Arguments

- ...:

  Ignored.

- x, object:

  A screening result from
  [`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md),
  or for [`print()`](https://rdrr.io/r/base/print.html) of a summary a
  `summary.rtprep_screen`.

- y, rt:

  For [`plot()`](https://rdrr.io/r/graphics/plot.default.html) and
  `autoplot()`: the response times the screen was made from, in seconds,
  one per row of `x`.

- bounds:

  Draw the rule's lower and upper bound, where it has them, as dashed
  vertical lines.

- cells:

  Which cells to draw: `NULL` for all of them, the rows of `tidy(x)` as
  integers, or a logical vector with one value per cell.

- max_cells:

  The most cells drawn. With `cells = NULL`, a screen with more cells
  than this is drawn as one pooled panel, with a message.

- breaks, bins:

  Number of histogram bins.

- col:

  Two colours, for kept and for excluded trials.

- n:

  Number of trials to show.
  [`print()`](https://rdrr.io/r/base/print.html) shows the screen
  summary in full whatever this is.

- row.names, optional:

  Passed to
  [`base::as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html).

- i, j:

  Row and column indices.

- drop:

  Whether to drop to a vector when one column is selected.

- deparse.level, make.row.names, stringsAsFactors, factor.exclude:

  As in [`base::rbind()`](https://rdrr.io/r/base/cbind.html) for data
  frames.

## Value

[`print()`](https://rdrr.io/r/base/print.html) returns `x` invisibly.
[`format()`](https://rdrr.io/r/base/format.html) returns the summary as
a character vector.
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html),
[`rbind()`](https://rdrr.io/r/base/cbind.html), `tidy()` and `glance()`
return a plain `data.frame`.
[`summary()`](https://rdrr.io/r/base/summary.html) returns a
`summary.rtprep_screen`.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) returns `x`
invisibly and `autoplot()` returns a ggplot.

## Details

The `fits` attribute describes the screen, so it survives column
subsetting and is dropped by row subsetting: after `scr[scr$.keep, ]`
its `n_dropped` and `prop_dropped` count rows that are no longer there,
and carrying it along would attach a table that quietly disagrees with
the object. The class survives for as long as the four columns do. The
dplyr verbs that choose rows
([`filter()`](https://rdrr.io/r/stats/filter.html), `slice()`) do the
same, and
[`report_screening()`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
then asks for the screen to be reported before it is filtered;
`arrange()` keeps the table, because every row is still there.

The `rule` and `group_names` attributes, which
[`report_screening()`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
reads, name the screen rather than count it, so they survive row
subsetting too.

[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) strips
the class and the attributes, for when a plain frame is wanted.

## Tables, plots and other packages' generics

These methods work on the object
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
returns when it is called on vectors; inside `mutate()` the class is
gone, so count with
[`screen_counts()`](https://www.gfrischkorn.org/rtprep/reference/screen_counts.md)
there. Each refuses a screen whose per-group diagnostics no longer match
its rows, as after
[`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html),
and says to call it before filtering.

[`summary()`](https://rdrr.io/r/base/summary.html) returns a
`summary.rtprep_screen`, a list of `overall` (the row `glance()` gives)
and `reasons` (`reason`, `n`, `prop`, one row per reason present,
largest first, `prop` being the share of the trials the rule saw and
`NA` for `"missing"`). Its
[`print()`](https://rdrr.io/r/base/print.html) method writes the rule,
the counts, the reasons and the range of the proportion dropped per
cell.

`tidy()` and `glance()` are registered on the `generics` package, which
`broom` re-exports, so `broom::tidy(scr)` reaches them. `tidy()` returns
one row per cell the rule was fitted on, in the order of
[`screen_fits()`](https://www.gfrischkorn.org/rtprep/reference/screen_fits.md):
the key columns first, typed as the input and named as in
[`screen_counts()`](https://www.gfrischkorn.org/rtprep/reference/screen_counts.md),
then every column of the fits table except `.group`, whatever the rule
reports. Without `.by` it is one row and no key column. A screen made
before the cell index existed, or one whose rows were reordered, gives
the fits table with `.group` instead. A `.by` column named like a column
of that table (`center`, `lower`, `n_trials`, ...) makes `tidy()` stop,
with a message naming it; rename the column in `.by`. `glance()` returns
one row: `rule`, then the columns of
[`screen_counts()`](https://www.gfrischkorn.org/rtprep/reference/screen_counts.md)
for the whole screen, then `n_cells`. Both follow the meaning of
[`screen_counts()`](https://www.gfrischkorn.org/rtprep/reference/screen_counts.md):
`n_trials` is the trials the rule saw, not those missing.

[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws, per
cell, a histogram of the response times in which the excluded trials are
stacked on the kept ones, so that the height of a bar is the number of
trials, with the rule's bounds as dashed lines and the number kept and
excluded in the legend. It uses base graphics only. The response times
are the second argument, `plot(scr, rt)`, in seconds. The panel title is
the cell's keys. A screen with more than `max_cells` cells is drawn as
one pooled panel without bounds, with a message; `cells` chooses which
to draw instead. The bounds are the finite `lower` and `upper` columns
of the fits table, and in a composite rule the `r<k>_lower` and
`r<k>_upper` columns, each stage's bound computed on the trials the
stage before kept. A bound that is infinite or missing is not drawn, and
a rule without bounds draws none. Trials with a missing response time or
a missing grouping key are in no panel, so the counts in the legend
equal `n_dropped` in `tidy()`. `autoplot()` draws the same panels with
ggplot2 and returns the plot, whose data hold one row per drawn trial
(`rt`, `status`, `cell`).

[`performance::check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.html)
on a screen reaches the method for data frames of the `performance`
package, which tests the numeric `.prob` column for extreme values, by
default with a Mahalanobis distance. When a rule gives `.prob` only the
values 0 (removed) and 1 (kept), the distance of a removed trial is (1 -
p) / p for the share p removed, so the method flags exactly the removed
trials when p is small and none when p is large; the switch lies where
that distance equals the 0.999 quantile of a chi-squared distribution
with one degree of freedom, at p = 1 / (1 + 10.83), about 8.5%. When
`.prob` is fractional, as for a mixture rule, it flags the trials whose
`.prob` is extreme in the column, which need not be the removed ones,
and may flag trials of a screen that removed none. Its answer follows
the distribution of `.prob` and does not describe what the rule did.
When `.prob` is constant, as for
[`rule_none()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
or a cutoff that removed nothing, the method stops with an error about a
singular matrix. Read the screen with
[`summary()`](https://rdrr.io/r/base/summary.html), or call
`check_outliers()` on the response times themselves.

[`rbind()`](https://rdrr.io/r/base/cbind.html) of screens returns a
plain data frame, because a screen describes one rule and the stacked
rows come from several. It says so, once, when the screens were made
with different rules.
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
has no such method here: it keeps the class and attributes of the first
screen, so the result carries that screen's rule and per-cell table for
all its rows.
[`report_screening()`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md),
[`summary()`](https://rdrr.io/r/base/summary.html), `tidy()`, `glance()`
and [`plot()`](https://rdrr.io/r/graphics/plot.default.html) refuse it.
Use [`rbind()`](https://rdrr.io/r/base/cbind.html) or
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) first, or
screen the combined data in one call.

## Examples

``` r
scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = rt_example$id)
scr
#> <rtprep screen> 800 trials, sd(2.5, median, mad), 4 groups
#>   kept 712 (89.0%), dropped 88 (11.0%)
#>   reasons: too_slow 88
#>   policy: keep where .prob > 0.5
#>   per-group diagnostics: screen_fits(), or attr(x, "fits") -- 4 rows
#> 
#>   .keep .prob                .rule  .reason
#> 1  TRUE     1 sd(2.5, median, mad)     <NA>
#> 2  TRUE     1 sd(2.5, median, mad)     <NA>
#> 3 FALSE     0 sd(2.5, median, mad) too_slow
#> 4  TRUE     1 sd(2.5, median, mad)     <NA>
#> 5  TRUE     1 sd(2.5, median, mad)     <NA>
#> 6  TRUE     1 sd(2.5, median, mad)     <NA>
#> # 794 more trials; as.data.frame(x) for all of them

# the per-group diagnostics the summary points at
head(attr(scr, "fits"))
#>   .group n_trials n_dropped prop_dropped center     scale      lower     upper
#> 1     p1      200        23        0.115 0.5385 0.1393644 0.19008900 0.8869110
#> 2     p2      200        23        0.115 0.5270 0.1551555 0.13911121 0.9148888
#> 3     p3      200        17        0.085 0.5390 0.1842486 0.07837841 0.9996216
#> 4     p4      200        25        0.125 0.4915 0.1475187 0.12270325 0.8602967

summary(scr)
#> <rtprep screen summary> sd(2.5, median, mad)
#>   800 trials seen by the rule, 88 excluded (11.0%), 0 missing
#> 
#> Reasons
#>    reason  n prop
#>  too_slow 88 0.11
#> 
#> Proportion dropped per cell (4 cells): 8.5% to 12.5%

# the response times go in as the second argument
plot(scr, rt_example$rt, cells = 1:4)


if (requireNamespace("generics", quietly = TRUE)) {
  by_cell <- rt_screen(
    rt_example$rt, rule_mad(2.5), .by = rt_example[c("id", "condition")]
  )
  generics::tidy(by_cell)
  generics::glance(by_cell)
}
#>                   rule n_trials n_dropped prop_dropped n_missing n_too_fast
#> 1 sd(2.5, median, mad)      800        91      0.11375         0          0
#>   n_too_slow n_contaminant n_cells
#> 1         91             0       8
```
