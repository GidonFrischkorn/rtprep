# Decide which participants to exclude

Applies participant-level criteria to trial-level vectors and returns
one row per participant: the decision, every criterion that applied and
the statistics behind them. It is the counterpart of
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
one level up. Which participants to exclude is a decision that belongs
in a table you can read and report, not in a `summarise()` line with a
threshold buried in it.

`keep_participants()` runs the same screen and returns a logical vector
as long as `id`, for
[`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html).

## Usage

``` r
# S3 method for class 'rtprep_participants'
tidy(x, ...)

# S3 method for class 'rtprep_participants'
glance(x, ...)

screen_participants(
  id,
  criteria,
  rt = NULL,
  response = NULL,
  keep = NULL,
  condition = NULL
)

keep_participants(
  id,
  criteria,
  rt = NULL,
  response = NULL,
  keep = NULL,
  condition = NULL,
  quiet = FALSE
)
```

## Arguments

- x:

  A table from `screen_participants()`, for `tidy()` and `glance()`.

- ...:

  Ignored.

- id:

  A vector or factor with one participant identifier per trial. A
  missing value belongs to no participant.

- criteria:

  One criterion from
  [participant_criteria](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md)
  or a list of them.

- rt:

  Response times in seconds, as in
  [`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md).
  Needed by
  [`participant_rt()`](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md).

- response:

  Accuracy of each trial (1 correct, 0 error), in any coding
  [`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
  accepts. Needed by the accuracy criteria.

- keep:

  The trial screen's decision, a logical vector without missing values,
  such as the `.keep` column of
  [`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md).
  Needed by
  [`participant_lost()`](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md),
  and by any criterion with `trials = "kept"`.

- condition:

  The design cells, in the forms `.by` takes in
  [`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md).
  Needed by `participant_trials(per = "cell")`.

- quiet:

  If `FALSE` (the default), `keep_participants()` states how many
  participants and trials it removed, once.

## Value

`screen_participants()` returns the table described above.
`keep_participants()` returns a logical vector the length of `id`:
`TRUE` for the trials of kept participants, `FALSE` for those of
excluded participants and for trials with a missing `id`.

## Details

No criterion is on by default. `criteria` takes one criterion or a list;
the names of the list become the names of the criteria, and an unnamed
element takes the criterion's own (`accuracy`, `chance`, `guessing`,
`lost`, `trials`, `cell_trials`, `rt`). Names are unique and begin with
a letter, because they become column names and the tokens of `.reason`.
See
[participant_criteria](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md)
for what each criterion does and which inputs it needs.

Which trials a criterion reads, before or after the trial screen, is for
you to say, per criterion; see "Which trials a criterion reads" in
[participant_criteria](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md).
A criterion that cannot be evaluated for a participant (no trial with a
response, no usable response time) leaves the participant in and its
statistic is `NA`; one warning per call says for which criteria and how
many participants. A participant with a missing `id` does not exist:
those trials get no row, and one message names how many there are, and
the unused levels of a factor `id`, which also get no row.

Call it on the whole data set. Inside
[`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
or `mutate(.by = )` every call sees one participant,
[`participant_rt()`](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md)
has nothing to compare them with and stops. `keep_participants()` inside
a grouped [`filter()`](https://rdrr.io/r/stats/filter.html) also reports
once per group; call it ungrouped. The message of `keep_participants()`
counts all trials of the participants it dropped, not only those the
trial screen had kept.

## The table

A `data.frame` of class `rtprep_participants`, one row per participant,
ordered by the ids (level order for a factor, numeric order for
numbers):

- `id`, with the type and, for a factor, the levels of the input, so the
  table joins back to the trials.

- `.keep`, `TRUE` when no criterion failed, and `.reason`, `NA` when
  kept and otherwise the names of all criteria that failed in the order
  of `criteria`, joined by `"+"` (`"lost+cell_trials"`).

- `.keep_<name>`, one per criterion, `FALSE` when that criterion failed.

- `n_trials`, every row with this id, whatever its response time or
  `keep`. Counts of "trials" elsewhere in the package may exclude trials
  with a missing response time or key; this one does not.

- `n_kept` and `prop_lost` when `keep` was passed.

- The statistics of the criteria, in order. A suffix says which trials a
  statistic was computed over: `_kept` for the kept trials, `_correct`
  for correct trials only (`mean_rt_correct_kept`).

The attributes are `criteria`, the criteria as applied; `fits`, one row
per criterion with the number evaluated and failed and, for
[`participant_rt()`](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md),
what the rule reported (`center`, `scale`, `lower`, `upper`, in
seconds); and `input`, the counts and which inputs were passed.

The table has no row-subsetting method:
[`report_screening()`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
compares its row count with the number of participants screened and
stops after subsetting or filtering, so report first and subset
afterwards.

## Joining back to trials

The table keeps the package's `.keep` and `.reason` names, so a plain
join to trials collides with the trial screen's columns. Use `suffix`:
`left_join(dat, tab, by = "id", suffix = c("", "_participant"))`. To
filter trials, `filter(keep_participants(id, criteria, ...))` is the
shorter route.

## Methods

`tidy()` and `glance()` are registered on the `generics` package, which
`broom` re-exports. `tidy()` returns the table as a plain data frame.
`glance()` returns one row: `n_participants`, `n_kept`, `n_excluded`,
`prop_excluded`, then `n_failed_<name>` for each criterion, counted from
the `.keep_<name>` columns. Counts come from the columns, so they are
true of whatever rows the table holds. Without these methods
[`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html) would
treat the table as any data frame and return the statistics of its
columns. These methods work on the table `screen_participants()`
returns; inside `mutate()` the class is gone.

## See also

[participant_criteria](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md)
for the criteria,
[`report_screening()`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
for the sentences with their counts,
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
and
[`rt_keep()`](https://www.gfrischkorn.org/rtprep/reference/rt_keep.md)
for the trial level.

## Examples

``` r
# trial screen first, then participants on what survived
scr <- rt_screen(rt_example$rt, rule_mad(3), .by = rt_example$id)
criteria <- list(
  participant_accuracy(0.88, trials = "kept"),
  participant_lost(0.10),
  participant_trials(180)
)
tab <- screen_participants(
  rt_example$id, criteria,
  response = rt_example$response, keep = scr$.keep
)
tab
#> <rtprep participants> 4 participants, 3 criteria
#>   kept 2 (50.0%), excluded 2 (50.0%)
#>   accuracy(min = 0.88, trials = kept): 1
#>   lost(max = 0.1): 1
#>   trials(min = 180): 1
#>   trials: 400 of 800 belong to kept participants
#> 
#>   id .keep     .reason .keep_accuracy .keep_lost .keep_trials n_trials n_kept
#> 1 p1 FALSE    accuracy          FALSE       TRUE         TRUE      200    185
#> 2 p2  TRUE        <NA>           TRUE       TRUE         TRUE      200    188
#> 3 p3  TRUE        <NA>           TRUE       TRUE         TRUE      200    186
#> 4 p4 FALSE lost+trials           TRUE      FALSE        FALSE      200    177
#>   prop_lost n_responses_kept n_correct_kept accuracy_kept
#> 1     0.075              185            149     0.8054054
#> 2     0.060              188            166     0.8829787
#> 3     0.070              186            165     0.8870968
#> 4     0.115              177            162     0.9152542

# the trial-level filter and the sentence for a Methods section
kept <- keep_participants(
  rt_example$id, criteria,
  response = rt_example$response, keep = scr$.keep
)
#> participants: dropped 2 of 4 (50.0%) with 400 of 800 trials; accuracy 1, lost 1, trials 1
table(kept)
#> kept
#> FALSE  TRUE 
#>   400   400 
report_screening(tab)
#> Participant-level criteria were applied to 4 participants; 2 (50.0%)
#> were excluded: 1 for accuracy below 0.88, computed over the trials the
#> trial-level screen kept; 1 because more than 10% of their trials were
#> not kept by the trial-level screen; 1 for fewer than 180 trials left. 1
#> participant met more than one criterion, so these counts add to more
#> than the total. The remaining 2 participants contributed 400 of the 800
#> trials.
#> 
#> [72 words; 0 references]

# the order matters: the same threshold on the kept trials and on all
# trials excludes different participants
on_kept <- screen_participants(
  rt_example$id, participant_accuracy(0.88, trials = "kept"),
  response = rt_example$response, keep = scr$.keep
)
on_all <- screen_participants(
  rt_example$id, participant_accuracy(0.88, trials = "all"),
  response = rt_example$response, keep = scr$.keep
)
as.data.frame(on_kept)[c("id", ".keep", "accuracy_kept")]
#>   id .keep accuracy_kept
#> 1 p1 FALSE     0.8054054
#> 2 p2  TRUE     0.8829787
#> 3 p3  TRUE     0.8870968
#> 4 p4  TRUE     0.9152542
as.data.frame(on_all)[c("id", ".keep", "accuracy")]
#>   id .keep accuracy
#> 1 p1 FALSE    0.800
#> 2 p2 FALSE    0.875
#> 3 p3 FALSE    0.875
#> 4 p4  TRUE    0.910

# participants first, on every trial: no `keep`
screen_participants(
  rt_example$id, participant_accuracy(0.88),
  response = rt_example$response
)
#> <rtprep participants> 4 participants, 1 criterion
#>   kept 1 (25.0%), excluded 3 (75.0%)
#>   accuracy(min = 0.88): 3
#>   trials: 200 of 800 belong to kept participants
#> 
#>   id .keep  .reason .keep_accuracy n_trials n_responses n_correct accuracy
#> 1 p1 FALSE accuracy          FALSE      200         200       160    0.800
#> 2 p2 FALSE accuracy          FALSE      200         200       175    0.875
#> 3 p3 FALSE accuracy          FALSE      200         200       175    0.875
#> 4 p4  TRUE     <NA>           TRUE      200         200       182    0.910

# where a participant's response times lie in the sample
screen_participants(
  rt_example$id, participant_rt(rule_mad(3), stat = "mean"),
  rt = rt_example$rt
)
#> <rtprep participants> 4 participants, 1 criterion
#>   kept 4 (100.0%), excluded 0 (0.0%)
#>   rt(mean, sd(3, median, mad)): 0
#>   trials: 800 of 800 belong to kept participants
#> 
#>   id .keep .reason .keep_rt n_trials   mean_rt n_rt
#> 1 p1  TRUE    <NA>     TRUE      200 0.6029486  200
#> 2 p2  TRUE    <NA>     TRUE      200 0.6125909  200
#> 3 p3  TRUE    <NA>     TRUE      200 0.6327961  200
#> 4 p4  TRUE    <NA>     TRUE      200 0.6173370  200
```
