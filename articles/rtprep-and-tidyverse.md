# rtprep in a tidyverse or data.table pipeline

A response time study arrives as one tibble with a row per trial. This
page takes it through the steps a user takes, with `dplyr` and then with
`data.table`: mark the contaminated trials, count what each cell lost,
make the table of cell means, decide about participants. A contaminant
is a trial that the decision process did not produce, such as an
anticipation, a delayed start or a random key press. The page assumes
you know the tidyverse and have not used `rtprep`.

``` r

library(rtprep)
library(dplyr)

set.seed(20261214)
n_participants <- 30
n_trials <- 60
drift_shift <- 0.5
rate <- 0.10
study <- r_contaminated_simulation(
  n_participants = n_participants, n_trials = n_trials,
  conditions = list(easy = list(drift = drift_shift), hard = list()),
  rate = rate, process = "mixed"
)
d <- as_tibble(study)
```

The data come from a diffusion model with contaminants added, so that
the contaminants are known. Each of the 30 participants contributes 60
trials in each of two conditions. `easy` raises the model’s drift, its
rate of evidence accumulation, by 0.5 over the participant’s baseline,
which `hard` keeps. A contamination rate of 0.1 replaces that share of
the trials, and `process = "mixed"` draws them from the three processes
`rtprep` generates: leading-edge anticipations, delayed start-ups and
informationless responses. A real data set has the columns `id`,
`condition`, `rt` (in seconds) and `response` (1 for correct, 0 for an
error). The generator adds `contaminant` (`TRUE` for a replaced trial),
`process` and the true parameters; only `contaminant` is used here, to
check the screen. There are 3600 trials in 60 cells, a cell being one
participant in one condition.

## Screen within participant and condition

A rule is built once.
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
applies it and returns a data frame with one row per trial and four
columns: `.keep` (keep the trial), `.prob` (the probability that it came
from the decision process, 0 or 1 for a rule without a model), `.rule`
(the rule’s label) and `.reason` (why a rule flagged it, `NA` for a kept
trial). The rule below combines two: `rule_cutoff(0.2, Inf)` drops
responses faster than 0.2 s, and `rule_mad(3)` then drops, within each
cell, those more than 3 scaled median absolute deviations from the
cell’s median.
[`rule_then()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
applies them in that order.

``` r

rule <- rule_then(rule_cutoff(0.2, Inf), rule_mad(3))
```

Each cell is screened on its own, so the call has to know the cells.
With `.by` in
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) the verb
supplies them:

``` r

s <- d |>
  mutate(rt_screen(rt, rule), .by = c(id, condition))
s |> select(id, condition, rt, .keep, .prob, .reason) |> slice(1:4)
#> # A tibble: 4 × 6
#>   id    condition    rt .keep .prob .reason 
#>   <chr> <fct>     <dbl> <lgl> <dbl> <chr>   
#> 1 p01   easy      0.425 TRUE      1 NA      
#> 2 p01   easy      0.419 TRUE      1 NA      
#> 3 p01   easy      0.721 TRUE      1 NA      
#> 4 p01   easy      2.13  FALSE     0 too_slow
```

An unnamed data-frame result in
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) is
unpacked into its columns, which is how the four columns land in the
data. Name the call (`mutate(scr = rt_screen(...))`) and you get a
single data-frame column called `scr` instead, and `mutate(.keep = )` is
dplyr’s own argument, so the keep column cannot be created by name.
`group_by(id, condition)` followed by the same
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) gives
the same decisions, and so does
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html) with
[`rt_keep()`](https://www.gfrischkorn.org/rtprep/reference/rt_keep.md),
which returns the keep vector alone:

``` r

s_grouped <- d |>
  group_by(id, condition) |>
  mutate(rt_screen(rt, rule)) |>
  ungroup()
identical(s_grouped$.keep, s$.keep)
#> [1] TRUE

kept <- d |> filter(rt_keep(rt, rule, .by = pick(id, condition)))
#> then(cutoff(0.2, Inf), sd(3, median, mad)): dropped 273 of 3600 trials (7.6%)
nrow(kept) == sum(s$.keep)
#> [1] TRUE
```

[`rt_keep()`](https://www.gfrischkorn.org/rtprep/reference/rt_keep.md)
reports once, for the whole call, how many trials it dropped: the
message printed above, which names the rule by its label. A grouped
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html)
evaluates the call once per group, so it reports once per cell, 60 lines
here. Give it the cells through `.by`, as above, or set `quiet = TRUE`.

### What `.by` inside `rt_screen()` takes

You can also leave the verb ungrouped and pass the cells to
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md).
`.by` takes a vector, a factor, a list of vectors or a data frame.
Inside a dplyr verb the way to get several columns as a data frame is
[`pick()`](https://dplyr.tidyverse.org/reference/pick.html), and a
[`list()`](https://rdrr.io/r/base/list.html) of columns works as well.
What it does not take is `c(id, condition)`, which glues the two columns
into one vector twice as long as the data, and the message says so:

``` r

by_pick <- d |> mutate(rt_screen(rt, rule, .by = pick(id, condition)))
by_list <- d |> mutate(rt_screen(rt, rule, .by = list(id, condition)))
c(identical(by_pick$.keep, s$.keep), identical(by_list$.keep, s$.keep))
#> [1] TRUE TRUE

msg <- tryCatch(
  d |> mutate(rt_screen(rt, rule, .by = c(id, condition))),
  error = function(e) conditionMessage(e$parent)
)
cat(strwrap(msg, width = 78), sep = "\n")
#> '.by' must have the same length as 'rt', but has 7200 values for 3600
#> response times: 2 times as many, which is what c() or cbind() of 2 grouping
#> columns gives. To group by several columns pass them as a list, `.by =
#> list(a, b)`, or as a data frame (`dplyr::pick(a, b)` inside a dplyr verb). Or
#> leave '.by' out and group the surrounding call, as in
#> `dplyr::mutate(rt_screen(rt, rule), .by = c(a, b))`.
```

Outside a pipeline the cells come from the data frame itself:
`rt_screen(d$rt, rule, .by = d[c("id", "condition")])`.

## What `mutate()` keeps, and two ways to count

Called on its own,
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
returns an object of class `rtprep_screen` that carries a table of what
the rule fitted in every cell (for the median absolute deviation rule,
the centre, the scale and the two bounds). Spliced by
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) it is
only four columns, and the class and the table are gone:

``` r

scr <- rt_screen(d$rt, rule, .by = d[c("id", "condition")])
c(on_its_own = class(scr)[1], after_mutate = class(s)[1])
#>      on_its_own    after_mutate 
#> "rtprep_screen"        "tbl_df"
c(fits_on_its_own = !is.null(attr(scr, "fits")),
  fits_after_mutate = !is.null(attr(s, "fits")))
#>   fits_on_its_own fits_after_mutate 
#>              TRUE             FALSE
```

The count of what each cell lost needs only the two columns that
survive.
[`screen_counts()`](https://www.gfrischkorn.org/rtprep/reference/screen_counts.md)
computes it from `.keep` and `.reason`, with no refit, and returns one
row per cell: the trials seen and dropped, the share dropped, and a
column per reason (`n_too_fast`, `n_too_slow`, `n_contaminant` for a
model-based rule, and `n_missing`).
[`reframe()`](https://dplyr.tidyverse.org/reference/reframe.html) is
[`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
for a result with more than one row:

``` r

counts <- s |>
  reframe(screen_counts(.keep, .reason), .by = c(id, condition))
counts |> slice(1:3)
#> # A tibble: 3 × 9
#>   id    condition n_trials n_dropped prop_dropped n_missing n_too_fast
#>   <chr> <fct>        <int>     <int>        <dbl>     <int>      <int>
#> 1 p01   easy            60         3       0.05           0          0
#> 2 p01   hard            60         4       0.0667         0          0
#> 3 p02   easy            60         7       0.117          0          0
#> # ℹ 2 more variables: n_too_slow <int>, n_contaminant <int>
```

The other is
[`screen_fits()`](https://www.gfrischkorn.org/rtprep/reference/screen_fits.md),
which applies the rule again and returns what it fitted. The columns
`r2_lower` and `r2_upper` are the bounds of the second rule, the median
absolute deviation, in seconds:

``` r

fits <- d |>
  reframe(screen_fits(rt, rule), .by = c(id, condition))
fits |> select(id, condition, n_dropped, r2_lower, r2_upper) |> slice(1:3)
#> # A tibble: 3 × 5
#>   id    condition n_dropped r2_lower r2_upper
#>   <chr> <fct>         <int>    <dbl>    <dbl>
#> 1 p01   easy              3  -0.0543    1.22 
#> 2 p01   hard              4   0.0228    1.05 
#> 3 p02   easy              7   0.0960    0.870
```

``` r

all(counts$n_dropped == fits$n_dropped)
#> [1] TRUE
range(counts$n_dropped)
#> [1]  1 10
```

The two agree on the counts, and a cell lost between 1 and 10 trials. A
lower bound below zero means the rule removes nothing on the fast side
of that cell; the cutoff does that. Use
[`screen_counts()`](https://www.gfrischkorn.org/rtprep/reference/screen_counts.md)
for how many trials went and
[`screen_fits()`](https://www.gfrischkorn.org/rtprep/reference/screen_fits.md)
for where the bounds sit. Across the study the screen removed 273 of
3600 trials. Because the data are simulated, we can also ask how many of
those were contaminants:

``` r

table(removed = !s$.keep, contaminant = s$contaminant)
#>        contaminant
#> removed FALSE TRUE
#>   FALSE  3069  258
#>   TRUE    168  105
```

The rows are the decision and the columns the truth. Contaminants that
land inside the bounds stay, because their response time cannot tell
them from a valid trial, and some valid slow trials go.

## Missing keys and units

A missing grouping key behaves differently on the two routes, because
dplyr makes a group of the missing key before `rtprep` is called. Give
three trials no participant:

``` r

d_na <- d
d_na$id[1:3] <- NA

via_mutate <- d_na |> mutate(rt_screen(rt, rule), .by = c(id, condition))
via_by <- d_na |> mutate(rt_screen(rt, rule, .by = pick(id, condition)))

rbind(mutate_by = via_mutate$.reason[1:3], rt_screen_by = via_by$.reason[1:3])
#>              [,1]      [,2]      [,3]      
#> mutate_by    NA        NA        "too_slow"
#> rt_screen_by "missing" "missing" "missing"
```

In the first row, through `mutate(.by = )`, the three trials are a group
of their own and are screened like any other, so a slow one is flagged
`too_slow`. Through `rt_screen(.by = )` they are returned as
`.keep = FALSE` with `.reason = "missing"` and are left out of every
rule’s computation. Choose the route on purpose. `filter(!is.na(id))`
before the screen removes the rows instead of flagging them.

Every time in `rtprep` is in seconds, and there is no unit argument.
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
warns, without being asked, when the median response time is above 10,
which means milliseconds. It shows the warning once for calls less than
5 seconds apart, so that a grouped pipeline shows one and not one for
each cell:

``` r

d_ms <- d |> mutate(rt = rt * 1000)
ms_screen <- d_ms |> mutate(rt_screen(rt, rule), .by = c(id, condition))
#> Warning: There was 1 warning in `mutate()`.
#> ℹ In argument: `rt_screen(rt, rule)`.
#> ℹ In group 1: `id = "p01"`, `condition = easy`.
#> Caused by warning:
#> ! The response times look like milliseconds (median 584, maximum 2126.586). rtprep works in seconds: divide by 1000. This warning is shown once for calls within 5 seconds of each other; set options(rtprep.unit_warning_interval = 0) to see every one.
```

The warning above appears once, though
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
is called once per cell. A cutoff written in milliseconds on data in
seconds, such as `rule_cutoff(200, Inf)`, drops every trial and warns
too. Neither mistake raises an error;
[`?rt_screen`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
has the details under “Units”.

## Per-cell summaries, for an ANOVA or a plot

[`rt_describe()`](https://www.gfrischkorn.org/rtprep/reference/rt_describe.md)
is the function behind a table of cell means: counts, accuracy and the
mean, median and standard deviation of the correct and of the error
response times. It takes the response times and the response, and the
verb supplies the cells. Its result is one row per cell, so that
[`reframe()`](https://dplyr.tidyverse.org/reference/reframe.html) binds
them. Here it is given the kept trials:

``` r

cells <- s |>
  filter(.keep) |>
  reframe(rt_describe(rt, response), .by = c(id, condition))
cells |>
  select(id, condition, n_trials, accuracy, mean_rt_correct, sd_rt_correct) |>
  slice(1:3)
#> # A tibble: 3 × 6
#>   id    condition n_trials accuracy mean_rt_correct sd_rt_correct
#>   <chr> <fct>        <int>    <dbl>           <dbl>         <dbl>
#> 1 p01   easy            57    0.930           0.584         0.184
#> 2 p01   hard            56    0.804           0.574         0.156
#> 3 p02   easy            53    0.868           0.501         0.115
```

[`rt_summary()`](https://www.gfrischkorn.org/rtprep/reference/rt_summary.md)
is a different table, the inputs of the EZ-diffusion model for a model
fit; see
[`?rt_summary`](https://www.gfrischkorn.org/rtprep/reference/rt_summary.md).

To see what was removed, plot the response times with the decision as
the fill. For a result that is still a screen object,
`autoplot(scr, rt)` draws this per cell. After
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) it is a
few lines of `ggplot2`:

``` r

library(ggplot2)
ggplot(s, aes(rt, fill = .keep)) +
  geom_histogram(bins = 60) +
  facet_wrap(~condition) +
  scale_fill_manual(
    values = c(`TRUE` = "grey70", `FALSE` = "#D55E00"),
    labels = c(`TRUE` = "kept", `FALSE` = "excluded"), name = NULL
  ) +
  labs(x = "Response time (s)", y = "Trials") +
  theme_minimal() +
  theme(legend.position = "bottom")
```

![](rtprep-and-tidyverse_files/figure-html/plot-1.png)

## Which participants to exclude, and whether before or after the trial screen

[`screen_participants()`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md)
is the participant-level counterpart of
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md):
one row per participant with the decision, the criteria that failed and
the statistics behind them.
[`keep_participants()`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md)
returns the decision per trial, for
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html). Which
criteria to apply is yours to say, and none is on by default.
[`?participant_criteria`](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md)
lists them. This page uses one, a minimum accuracy of 0.85, to show the
order question. In the table the function returns, `.keep` is the
decision for the participant.

A criterion can read all of a participant’s trials or only those the
trial screen kept, and the function makes you say which. With
`trials = "kept"` and the screen’s decision passed as `keep`, accuracy
is computed after the trial screen. Without `keep`, it is computed on
every trial:

``` r

before <- screen_participants(
  s$id, list(accuracy = participant_accuracy(0.85)),
  response = s$response
)
after <- screen_participants(
  s$id, list(accuracy = participant_accuracy(0.85, trials = "kept")),
  response = s$response, keep = s$.keep
)
differ <- before$id[before$.keep != after$.keep]
c(excluded_before = sum(!before$.keep), excluded_after = sum(!after$.keep),
  participants_that_differ = length(differ))
#>          excluded_before           excluded_after participants_that_differ 
#>                       10                       10                        6
```

Screening participants on all trials excludes 10 of them and screening
trials first excludes 10. Of the 30, 6 are excluded under one order and
kept under the other, because a participant just under the line on all
trials can clear it on the kept trials, and the reverse. The trials that
reach the analysis differ as well:

``` r

trials_kept <- function(excluded_ids) {
  sum(s$.keep & !s$id %in% excluded_ids)
}
c(
  screen_first = trials_kept(after$id[!after$.keep]),
  participants_first = trials_kept(before$id[!before$.keep])
)
#>       screen_first participants_first 
#>               2214               2207
```

Screening the trials of the participants who remain (`survivors`) does
not change the decision for any trial, because a rule fitted within a
cell sees only that cell:

``` r

in_survivors <- d$id %in% before$id[before$.keep]
survivors <- d |> filter(id %in% before$id[before$.keep])
second <- survivors |>
  mutate(rt_screen(rt, rule), .by = c(id, condition))
identical(second$.keep, s$.keep[in_survivors])
#> [1] TRUE
```

Which trials a criterion reads is set per criterion.
[`participant_lost()`](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md)
needs the trial screen’s decision.
[`participant_trials()`](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md)
counts the kept trials whenever `keep` is passed, and the accuracy,
chance, guessing and response-time criteria take `trials = "all"` or
`"kept"`, so each of them can be placed on either side of the trial
screen.

## The same screen in data.table

[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
takes vectors, so `data.table` calls it as it is: `:=` adds the four
columns and `by =` supplies the cells.

``` r

library(data.table, warn.conflicts = FALSE)
dt <- as.data.table(d)

dt[, c(".keep", ".prob", ".rule", ".reason") := rt_screen(rt, rule),
   by = .(id, condition)]
identical(dt$.keep, s$.keep)
#> [1] TRUE

# or leave the table ungrouped; .by is rtprep's argument here, not data.table's
dt2 <- as.data.table(d)
dt2[, c(".keep", ".prob", ".rule", ".reason") :=
      rt_screen(rt, rule, .by = list(id, condition))]
identical(dt2$.keep, s$.keep)
#> [1] TRUE
```

The cell table is a `by =` as well:

``` r

dt[.keep == TRUE, rt_describe(rt, response), by = .(id, condition)][
  1:3, .(id, condition, n_trials, accuracy, mean_rt_correct)
]
#>        id condition n_trials  accuracy mean_rt_correct
#>    <char>    <fctr>    <int>     <num>           <num>
#> 1:    p01      easy       57 0.9298246       0.5838292
#> 2:    p01      hard       56 0.8035714       0.5744667
#> 3:    p02      easy       53 0.8679245       0.5009407
```

## Reporting the screen

[`report_screening()`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
writes the Methods paragraph from the screen itself, so the numbers in
the text are the numbers of the screen. It uses the objects made above:
`s`, the screened trials, `rule`, the screening rule, and `after`, the
participants table of the participant section, made with
`keep = s$.keep`. After
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) the rule
and the grouping (a cell is a participant in one condition) are no
longer attached to `s`, so the call passes them as `rule` and `groups`.
`id` names the participants, `participants = after` lets the paragraph
end on the final sample, and `table_by` asks for the counts per
condition as a table. `citations = "pandoc"` writes the sources as
`@key` for a Quarto or R Markdown manuscript.

``` r

rpt <- report_screening(
  s, rule = rule, groups = c("id", "condition"), id = "id",
  participants = after, table_by = "condition", citations = "pandoc"
)
cat(strwrap(rpt$text, width = 78), sep = "\n")
#> The data comprised 30 participants and 3600 trials. Response times were
#> screened in two stages: an absolute lower cutoff at 0.2 seconds, then a
#> criterion of 3 median absolute deviations around the median, each stage
#> estimated on the trials the previous stages left, computed separately within
#> each combination of id and condition (60 cells). This removed 273 of the 3600
#> trials it screened (7.6%), between 2% and 17% per cell. All the exclusions
#> were slow trials. Of the 3600 trials, 3327 remained. Participant-level
#> criteria were applied to 30 participants; 10 (33.3%) were excluded: 10 for
#> accuracy below 0.85, computed over the trials the trial-level screen kept.
#> The final sample comprised 20 participants and 2214 trials. The criteria did
#> not read accuracy, so error trials passed through the screen on their
#> response times alone. The criteria are described by @ratcliff1993,
#> @ulrich1994, @leys2013, and @miller1991.
```

The final sample is the kept trials of the participants who remain,
which is why its trial count is below the 3327 trials the screen kept.
The sentence that the criteria did not read accuracy is about the trial
rules; the participant criterion is the one before it.

The table is `rpt$table`: the trial screen’s counts per condition, with
`prop_dropped` recomputed from the sums. `n_missing` counts the trials
the rule could not use, and `n_too_fast`, `n_too_slow` and
`n_contaminant` count trials by their `.reason`; `n_contaminant` is 0 in
both rows here. Its totals are the screen’s: 273 dropped trials against
273 in `s`. It is ready for
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html),
`tinytable::tt()` or `papaja::apa_table()`:

``` r

knitr::kable(rpt$table, digits = 3)
```

| condition | n_trials | n_dropped | prop_dropped | n_missing | n_too_fast | n_too_slow | n_contaminant |
|:---|---:|---:|---:|---:|---:|---:|---:|
| easy | 1800 | 138 | 0.077 | 0 | 0 | 138 | 0 |
| hard | 1800 | 135 | 0.075 | 0 | 0 | 135 | 0 |

[`toBibtex()`](https://rdrr.io/r/utils/toLatex.html) of the report gives
the entries for the keys in the text, to be written to the manuscript’s
`.bib` file, for instance with `writeLines(toBibtex(rpt), "refs.bib")`.
The keys are the package’s own, so an entry of yours with the same key
and other content is yours to reconcile.

``` r

toBibtex(rpt)
#> @Article{ratcliff1993,
#>   author = {Roger Ratcliff},
#>   title = {Methods for dealing with reaction time outliers},
#>   journal = {Psychological Bulletin},
#>   year = {1993},
#>   volume = {114},
#>   number = {3},
#>   pages = {510--532},
#>   doi = {10.1037/0033-2909.114.3.510},
#> }
#> 
#> @Article{ulrich1994,
#>   author = {Rolf Ulrich and Jeff Miller},
#>   title = {Effects of truncation on reaction time analysis},
#>   journal = {Journal of Experimental Psychology: General},
#>   year = {1994},
#>   volume = {123},
#>   number = {1},
#>   pages = {34--80},
#>   doi = {10.1037/0096-3445.123.1.34},
#> }
#> 
#> @Article{leys2013,
#>   author = {Christophe Leys and Christophe Ley and Olivier Klein and Philippe Bernard and Laurent Licata},
#>   title = {Detecting outliers: Do not use standard deviation around the mean, use absolute deviation around the median},
#>   journal = {Journal of Experimental Social Psychology},
#>   year = {2013},
#>   volume = {49},
#>   number = {4},
#>   pages = {764--766},
#>   doi = {10.1016/j.jesp.2013.03.013},
#> }
#> 
#> @Article{miller1991,
#>   author = {Jeff Miller},
#>   title = {Reaction time analysis with outlier exclusion: Bias varies with sample size},
#>   journal = {The Quarterly Journal of Experimental Psychology Section A},
#>   year = {1991},
#>   volume = {43},
#>   number = {4},
#>   pages = {907--912},
#>   doi = {10.1080/14640749108400962},
#> }
```

The paragraph does not justify the criterion, describe the analysis or
say that a plan was followed. Those sentences are yours. Its sources are
a pointer to the literature on the criteria, not an endorsement, and the
list also carries the standard caveats on them, such as Miller (1991) on
sample-size bias. For a preregistration,
`report_screening(rule, groups = c("id", "condition"))` writes the plan
in the future tense with no counts, and
[`?plan_residual`](https://www.gfrischkorn.org/rtprep/reference/plan_residual.md)
covers a screen on a model’s residuals.

The page was built with these versions:

    #>               package  version
    #> rtprep         rtprep    0.2.0
    #> dplyr           dplyr    1.2.1
    #> ggplot2       ggplot2    4.0.5
    #> data.table data.table 1.18.6.1
