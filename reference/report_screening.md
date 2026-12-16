# Report a screening procedure in prose

Turns a screen into a paragraph that can go into a Methods section:
which rule at which setting, the grouping the criterion was computed
within, how much it removed in total and per cell, what it caught,
whether it read accuracy, the keep policy, and the references for the
criteria used.

Every number and every description is derived from the screen, so
editing the rule and forgetting to edit the paragraph is not a way to
publish a wrong Methods section.

Given a rule instead of a screen, it writes the plan: the same sentence
about the criterion in the future tense, with no number that is not a
parameter of the rule, for a preregistration written before the data
exist.

## Usage

``` r
# S3 method for class 'rtprep_screen'
report(x, ...)

# S3 method for class 'rtprep_rule'
report(x, ...)

# S3 method for class 'rtprep_report'
report(x, ...)

# S3 method for class 'rtprep_participants'
report(x, ...)

# S3 method for class 'rtprep_participants'
report_screening(x, max_words = 300L, citations = c("text", "pandoc"), ...)

# S3 method for class 'rtprep_rule'
report_screening(
  x,
  groups = NULL,
  participants = NULL,
  table_by = NULL,
  citations = c("text", "pandoc"),
  policy = c("threshold", "probabilistic"),
  threshold = 0.5,
  max_words = 300L,
  ...
)

report_screening(x, ...)

# S3 method for class 'rtprep_screen'
report_screening(
  x,
  rule = NULL,
  groups = NULL,
  max_words = 300L,
  id = NULL,
  participants = NULL,
  table_by = NULL,
  citations = c("text", "pandoc"),
  ...
)

# S3 method for class 'data.frame'
report_screening(
  x,
  rule,
  groups = NULL,
  policy = c("threshold", "probabilistic"),
  threshold = 0.5,
  max_words = 300L,
  id = NULL,
  participants = NULL,
  table_by = NULL,
  citations = c("text", "pandoc"),
  ...
)
```

## Arguments

- x:

  A screening result from
  [`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md),
  a data frame carrying its four columns, the table from
  [`screen_participants()`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md),
  which has its own sentences with their counts and takes `max_words` of
  the arguments below, or a rule object, for the plan.

- ...:

  Ignored.

- max_words:

  A guard on the length of the paragraph. Optional clauses are dropped,
  lowest priority first, rather than any sentence being truncated.
  Sentences that carry a number or a commitment are never dropped, so
  the paragraph can be longer than `max_words`.

- citations:

  `"text"` (the default) writes the sources in prose, as author and
  year. `"pandoc"` writes them as the keys of the BibTeX entries in
  [`toBibtex()`](https://rdrr.io/r/utils/toLatex.html) of the result,
  `@leys2013`, for a Quarto or R Markdown manuscript. Nothing else in
  the paragraph changes. A participants table cites nothing, so the
  argument is checked and has no effect there.

- groups:

  Character vector naming the grouping variables, for the sentence that
  says what the criterion was computed within. Optional for an
  [`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
  result when `.by` was a data frame or a named list, which supplies
  them. For a data frame these must be columns of `x`, since their
  values are needed to rebuild the cells. For a plan, the variables the
  criterion will be computed within; without them the plan cannot say
  where, and a note says so.

- participants:

  For a screen or a data frame, the table from
  [`screen_participants()`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md):
  its sentences are added after the trial screen, and the paragraph ends
  with the final numbers of participants and trials. For a plan, a
  participant criterion or a list of them, such as
  [`participant_lost()`](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md).

- table_by:

  Names of grouping variables, a subset of `groups`, over which to
  report the counts as a table: `$table` of the result, and for a plan
  the promise that the counts will be reported per these variables.

- policy, threshold:

  The exclusion policy the screen was run under. Read from the object
  where it carries them; pass them for a data frame if they were not
  left at the defaults. In a plan, the policy the screen will use.

- rule:

  The rule that produced the screen. Optional for an
  [`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
  result, which carries it; required for a data frame, where it cannot
  be recovered.

- id:

  The name of the grouping variable that identifies participants, one of
  `groups`. It lets the paragraph count participants, and with
  `participants` it is checked against the table. Without `id` or
  `participants` the paragraph names no participant and no final number.

## Value

An object of class `rtprep_report`: a list whose `text` element is the
paragraph, carrying alongside it every number the paragraph quotes
(`n_trials`, `n_missing`, `n_screened`, `n_excluded`, `prop_excluded`,
`reasons`, `cells`, `words`), the `fits` table it read them from, the
rule, the reference keys and their `bibliography`, any `notes`, and
`tense`, `"past"` for a screen and `"future"` for a plan. A plan has no
counts: its elements are the text, the rule, the groups, the references
and the notes.

With `id` or `participants`, `participants` is a list of the number of
participants (`n`) and, with a table, `n_excluded`, `n_kept` and the
per-criterion `criteria`, and `final` the participants and trials that
remained (`n_participants`, `n_trials`, the latter `NULL` when it cannot
be counted). With `table_by`, `table` is a data frame, one row per
combination of those variables, with the columns of
[`screen_counts()`](https://www.gfrischkorn.org/rtprep/reference/screen_counts.md):
the counts of `counts` summed over the other grouping variables, with
`prop_dropped` recomputed from the sums, ready for
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html),
`tinytable::tt()` or `papaja::apa_table()`. Its sums are the paragraph's
totals: `n_trials` adds to `n_screened`, `n_dropped` to `n_excluded`,
`n_missing` to `n_missing`, and each reason column to that reason's
count.

`cells` is one row, `n` (cells), `fitted` (cells with trials) and the
`min` and `max` of the per-cell proportion dropped: the spread, not a
table. The per-cell table the spread came from is `fits`, one row per
cell with the rule's fitted values, and `counts` is the
[`screen_counts()`](https://www.gfrischkorn.org/rtprep/reference/screen_counts.md)
table of the same cells: key columns first, then trials, drops and one
count per reason. With `groups` the key columns carry those names.
`counts` is `NULL`, with a note, for a screen that predates the cell
index or whose rows were changed after screening: the index is dropped
by `[` with rows, by
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) and by
dplyr's row verbs. A join that keeps the attributes, such as
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
of two screens, is an error when it changes the trials or drops of any
cell, which is compared with `fits`: report each screen, or screen the
combined data in one call. A change that keeps every per-cell count (for
example swapping two rows of different cells that have the same
decision) is not detected, so report a screen before changing its rows.
`counts` is also `NULL`, with a note, when a grouping column or a reason
is named like one of its count columns.

For the table of
[`screen_participants()`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md)
the numbers are `n_participants`, `n_participants_excluded`,
`prop_participants_excluded`, `n_participants_kept`, `criteria` (one row
per criterion with `n_evaluated`, `n_failed` and `n_failed_only`),
`n_overlap` (participants failing more than one criterion), `n_trials`,
`n_trials_excluded` (all trials of excluded participants) and
`n_missing_id`. Nothing is cited, so `references` is empty.

## Details

The counts separate what the rule excluded from what was never screened.
Trials with a missing response time, a missing grouping key, or (for a
rule that reads accuracy) a missing response, come back with
`.keep = FALSE` and `.reason = "missing"`, so `sum(!.keep)` overstates
the rule's work. The percentages quoted for the rule are out of the
trials it actually saw, and the missing trials get their own sentence.

## Which object to pass

[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
attaches the rule and the grouping to its result, so
`report_screening(scr)` needs nothing else. Inside
`dplyr::mutate(rt_screen(rt, rule), .by = ...)` the four columns are
spliced into the data frame and the attributes are lost, so the data
frame method asks for the `rule` back and for `groups`, the names of the
grouping columns. It recomputes the per-cell counts from `.keep` and
those columns, which needs no refitting and gives the same answer.

## A plan before the data exist

`report_screening(rule)` writes the paragraph for a preregistration. The
rule sentence is the one of the report in the future tense; it states
what will be reported afterwards, and that trials without a usable
response time or grouping key will be excluded before screening. It
states no count: there are no trials, cells or percentages yet. A rule
built from data (the labels of
[`rule_oracle()`](https://www.gfrischkorn.org/rtprep/reference/rules.md),
the residuals of
[`rule_residual()`](https://www.gfrischkorn.org/rtprep/reference/rule_residual.md))
is refused, since the plan is written before the data exist. A residual
stage is planned with
[`plan_residual()`](https://www.gfrischkorn.org/rtprep/reference/plan_residual.md).

## Citations in a manuscript

With `citations = "pandoc"` the sources are `@key` in the text, and
[`toBibtex()`](https://rdrr.io/r/utils/toLatex.html) of the report is
the file to cite them from. The keys are the package's own (`leys2013`):
a bibliography of yours that has the same key with other content is
yours to reconcile. A key that is not a valid pandoc key, such as one
with a space, given to
[`rule_custom()`](https://www.gfrischkorn.org/rtprep/reference/rule_custom.md)
in `references`, is an error.

## Participants and the final numbers

With `participants`, the sentences of the table follow the trial screen
and the paragraph ends with the participants and trials that remained.
The trials are counted from the screen's cells when `id` is given, and
from the table when it was made with `keep` set to the screen's `.keep`;
a table that does not match the screen is an error. A table made without
`keep` has its criteria computed on the trials as given, which the
paragraph says.

## What it does not claim

The reference list names the sources for the criteria used and the
standard caveats on them, which are not the same thing:
[`rule_sd()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
cites Miller (1991) on sample-size bias, and
[`rule_mad()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
also cites Leys et al. (2013), whose argument is that the mean and
standard deviation are the wrong choice. Read the sentence as a pointer
to the literature, not as an endorsement.
[`toBibtex()`](https://rdrr.io/r/utils/toLatex.html) on the result gives
the entries.

The paragraph does not justify the criterion, describe the analysis, say
that a plan was followed, or claim a refit.

For a screen with
[`rule_residual()`](https://www.gfrischkorn.org/rtprep/reference/rule_residual.md)
the paragraph names the model's family, class and formula, the number of
trials it was fitted to and the criterion, and says how many of the
trials the rule saw had a residual. It does not say that the model was
refitted afterwards, that the residuals were inspected before screening,
or whether the model read accuracy, and it cites no article for the
procedure: none of these is something the screen knows.

## With the report package

[`report::report()`](https://easystats.github.io/report/reference/report.html)
has methods for a screen, a report and a participants table. They return
the same paragraph as `report_screening()`, as the object the `report`
package prints:
[`as.character()`](https://rdrr.io/r/base/character.html) gives the
text, and the one-line summary (`91 of 800 trials excluded (11.4%)`) and
the counts table are attributes. `max_words` and `groups` pass through
`...`; the arguments of `report()` that other methods take are ignored,
the bibliography is not attached
([`toBibtex()`](https://rdrr.io/r/utils/toLatex.html) of
`report_screening()`'s value gives it), and
[`report::report_text()`](https://easystats.github.io/report/reference/report_text.html)
and
[`report::report_table()`](https://easystats.github.io/report/reference/report_table.html)
are not extended. These methods work on the object
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
returns when it is called on vectors; inside `mutate()` the class is
gone, so count with
[`screen_counts()`](https://www.gfrischkorn.org/rtprep/reference/screen_counts.md)
there, or call `report_screening()` with the rule.

## See also

[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
for the screen,
[`screen_fits()`](https://www.gfrischkorn.org/rtprep/reference/screen_fits.md)
for the per-cell table the counts come from,
[rtprep_report](https://www.gfrischkorn.org/rtprep/reference/rtprep_report.md)
for the print and BibTeX methods,
[`screen_participants()`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md)
for the participants table, and
[`plan_residual()`](https://www.gfrischkorn.org/rtprep/reference/plan_residual.md)
for a residual stage in a plan.

## Examples

``` r
# a manuscript: the screen that was run
scr <- rt_screen(rt_example$rt, rule_mad(2.5), .by = rt_example$id)
report_screening(scr, groups = "participant")
#> Response times were screened with a criterion of 2.5 median absolute
#> deviations around the median, computed separately within each
#> participant cell (4 cells). This removed 88 of the 800 trials it
#> screened (11.0%), between 8% and 12% per cell. All the exclusions were
#> slow trials. The criterion did not read accuracy, so error trials
#> passed through the screen on their response times alone. The criterion
#> is described by Leys et al. (2013) and Miller (1991).
#> 
#> [75 words; 2 references; toBibtex(x) for BibTeX]

if (requireNamespace("report", quietly = TRUE)) {
  report::report(scr)
}
#> Response times were screened with a criterion of 2.5 median absolute deviations
#> around the median, computed separately within each of the 4 groups. This
#> removed 88 of the 800 trials it screened (11.0%), between 8% and 12% per cell.
#> All the exclusions were slow trials. The criterion did not read accuracy, so
#> error trials passed through the screen on their response times alone. The
#> criterion is described by Leys et al. (2013) and Miller (1991).

# every number in the paragraph, for a sentence written by hand
rep <- report_screening(scr)
rep$n_excluded
#> [1] 88
rep$cells
#>   n fitted   min   max
#> 1 4      4 0.085 0.125

# a preregistration: the rule alone, before there are data
plan <- rule_all(rule_mad(2.5), rule_cutoff(0.2))
report_screening(plan, groups = c("participant", "condition"))
#> Response times will be screened with a criterion of 2.5 median absolute
#> deviations around the median or an absolute lower cutoff at 0.2
#> seconds, a trial being excluded when either of them flags it, computed
#> separately within each combination of participant and condition. Trials
#> with a missing response time or grouping key will be excluded before
#> screening rather than by the criterion. The criteria will not read
#> accuracy, so error trials will pass through the screen on their
#> response times alone. The number and percentage of excluded trials will
#> be reported. The criteria are described by Leys et al. (2013), Miller
#> (1991), Ratcliff (1993), and Ulrich and Miller (1994).
#> 
#> [109 words; 4 references; toBibtex(x) for BibTeX]

# a residual stage in a plan
report_screening(
  rule_then(rule_cutoff(0.3, 3), plan_residual("log_rt ~ condition")),
  groups = "participant"
)
#> Response times will be screened in two stages: absolute cutoffs at 0.3
#> and 3 seconds, then a criterion of 2.5 standard deviations on the
#> residuals of a Gaussian model (log_rt ~ condition), standardised with
#> one mean and one standard deviation over all its residuals, not within
#> groups. The model will be fitted to trials the first stage leaves; a
#> trial without a residual will be excluded. Trials with a missing
#> response time or grouping key will be excluded before screening rather
#> than by the criterion. The first stage's criterion will not read
#> accuracy. The number and percentage of excluded trials will be
#> reported. The first stage's criterion is described by Ratcliff (1993)
#> and Ulrich and Miller (1994).
#> 
#> [117 words; 2 references; toBibtex(x) for BibTeX]

# sources as pandoc keys, and the BibTeX file they are cited from
keyed <- report_screening(scr, citations = "pandoc")
keyed$text
#> [1] "Response times were screened with a criterion of 2.5 median absolute deviations around the median, computed separately within each of the 4 groups. This removed 88 of the 800 trials it screened (11.0%), between 8% and 12% per cell. All the exclusions were slow trials. The criterion did not read accuracy, so error trials passed through the screen on their response times alone. The criterion is described by @leys2013 and @miller1991."
utils::toBibtex(keyed)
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

# the table of counts per condition
by <- rt_example[c("id", "condition")]
scr2 <- rt_screen(rt_example$rt, rule_mad(2.5), .by = by)
rep2 <- report_screening(scr2, groups = c("participant", "condition"),
  table_by = "condition")
rep2$table
#>   condition n_trials n_dropped prop_dropped n_missing n_too_fast n_too_slow
#> 1      hard      400        41       0.1025         0          0         41
#> 2      easy      400        50       0.1250         0          0         50
#>   n_contaminant
#> 1             0
#> 2             0
if (requireNamespace("knitr", quietly = TRUE)) {
  knitr::kable(rep2$table)
}
#> 
#> 
#> |condition | n_trials| n_dropped| prop_dropped| n_missing| n_too_fast| n_too_slow| n_contaminant|
#> |:---------|--------:|---------:|------------:|---------:|----------:|----------:|-------------:|
#> |hard      |      400|        41|       0.1025|         0|          0|         41|             0|
#> |easy      |      400|        50|       0.1250|         0|          0|         50|             0|

# participants: the exclusion sentences and the final numbers
tab <- screen_participants(
  rt_example$id,
  list(participant_accuracy(0.88, trials = "kept"), participant_lost(0.10)),
  response = rt_example$response, keep = scr2$.keep
)
report_screening(scr2, groups = c("participant", "condition"),
  id = "participant", participants = tab)
#> The data comprised 4 participants and 800 trials. Response times were
#> screened with a criterion of 2.5 median absolute deviations around the
#> median, computed separately within each combination of participant and
#> condition (8 cells). This removed 91 of the 800 trials it screened
#> (11.4%), between 8% and 19% per cell. All the exclusions were slow
#> trials. Of the 800 trials, 709 remained. Participant-level criteria
#> were applied to 4 participants; 2 (50.0%) were excluded: 1 for accuracy
#> below 0.88, computed over the trials the trial-level screen kept; 2
#> because more than 10% of their trials were not kept by the trial-level
#> screen. 1 participant met more than one criterion, so these counts add
#> to more than the total. The final sample comprised 2 participants and
#> 363 trials. The criterion did not read accuracy, so error trials passed
#> through the screen on their response times alone. The criterion is
#> described by Leys et al. (2013) and Miller (1991).
#> 
#> [156 words; 2 references; toBibtex(x) for BibTeX]
```
