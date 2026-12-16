# Criteria for excluding participants

The six criteria
[`screen_participants()`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md)
and
[`keep_participants()`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md)
apply. Each constructor only records its settings: it validates them,
describes itself and computes nothing, as the `rule_*()` constructors do
for trials. None has a default threshold, because a default would become
a convention, and a call to
[`screen_participants()`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md)
with no criterion is an error.

## Usage

``` r
participant_accuracy(min, trials = NULL)

participant_chance(chance, alpha, trials = NULL)

participant_guessing(
  chance,
  bf,
  prior_alpha = 1,
  prior_beta = 1,
  trials = NULL
)

participant_lost(max)

participant_trials(min, per = c("participant", "cell"))

participant_rt(rule, stat, trials = NULL, correct_only = FALSE)
```

## Arguments

- min:

  For `participant_accuracy()`, the lowest accuracy that is kept, in
  `[0, 1]`. For `participant_trials()`, the smallest number of trials
  left that is kept, a whole number of at least 1.

- trials:

  `NULL` (the default), `"all"` or `"kept"`: which trials the criterion
  reads, see the details. Without `keep` `NULL` reads every trial
  passed; with `keep` it has to be set.

- chance:

  The proportion correct of a guess, known from the design, in `(0, 1)`.

- alpha:

  The significance level, in `(0, 1)`. A participant whose one-sided p
  value is at least `alpha` fails.

- bf:

  The Bayes factor in favour of the chance rate above which a
  participant fails, greater than 0.

- prior_alpha, prior_beta:

  The Beta prior on the proportion correct, each greater than 0. The
  default `1, 1` is the uniform prior, as in
  [`check_guessing()`](https://www.gfrischkorn.org/rtprep/reference/check_guessing.md).

- max:

  The largest share of a participant's trials the trial screen may have
  removed, in `[0, 1]`.

- per:

  `"participant"` (the default) counts all of a participant's trials
  left, `"cell"` the trials left in their smallest cell.

- rule:

  A rule object, such as
  [`rule_mad()`](https://www.gfrischkorn.org/rtprep/reference/rules.md),
  applied to one value per participant.

- stat:

  `"mean"` or `"median"`: the statistic of each participant's response
  times that `rule` screens. Required.

- correct_only:

  If `TRUE`, the statistic is computed over correct trials only, which
  needs `response`.

## Value

An object of class `rtprep_participant_criterion` that
[`screen_participants()`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md)
and
[`keep_participants()`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md)
read: a list holding the validated settings, a `key` (the name the
criterion gets in the result unless the list is named), a `label` and a
one-line `description`. [`print()`](https://rdrr.io/r/base/print.html)
shows the label and the description.

## Details

**Accuracy.** Three criteria read the proportion of correct responses,
and they answer different questions. For 58 correct out of 100 against a
chance rate of 0.5, the one-sided exact binomial test gives p = .067 and
the Bayes factor for chance 2.25; for 30 correct out of 100 the test
gives p close to 1 and the Bayes factor 0.002, which is evidence for a
rate other than 0.5 and not a reason to keep the participant. Put them
side by side in one call to see where they disagree.

- `participant_accuracy()` excludes a participant whose accuracy is
  below `min`. A participant at exactly `min` is kept.

- `participant_chance()` excludes a participant whose accuracy is not
  significantly above `chance` in a one-sided exact binomial test: the
  participant fails when `p >= alpha`. A participant reliably below
  chance has not shown above-chance performance and fails too. With few
  trials the test has no power and excludes for that reason alone: 6
  correct out of 8 gives p = .145.

- `participant_guessing()` excludes a participant for whom the Bayes
  factor for the chance rate, with a Beta prior on the proportion
  correct, is above `bf`. It is the quantity
  [`check_guessing()`](https://www.gfrischkorn.org/rtprep/reference/check_guessing.md)
  returns for the same counts and prior, and it is two-sided: a
  participant far below chance is not flagged; use
  `participant_chance()` or `participant_accuracy()` for that case. With
  little data the Bayes factor stays near 1 and the participant is kept,
  the mirror image of `participant_chance()`.

Accuracy is counted over the trials with a response, whether or not they
have a response time: `n_correct` out of `n_responses`. `response` is
read as accuracy, as in
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md):
1 for a correct response, 0 for an error.

**Trials lost.** `participant_lost()` excludes a participant for whom
more than `max` of their trials were not kept by the trial-level screen;
exactly `max` is kept. The share is a ratio of counts, so the bound is
exact. Every trial with `keep = FALSE` counts, including those the
screen returned as `"missing"`. Pass every trial to get the share of
trials lost for any reason; passing only the trials the rule saw gives
the rule's share alone. It needs `keep`.

**Trials left.** `participant_trials()` excludes a participant with
fewer than `min` trials left: the trials kept when `keep` is passed, all
of them otherwise. With `per = "cell"` the smallest cell decides, and
`condition` is needed. Cells are the combinations of `condition` that
occur anywhere in the call. A cell a participant has no trial in counts
as zero for them, and a trial with a missing value in `condition`
belongs to no cell.

**Response times in the sample.** `participant_rt()` computes the mean
or median response time of each participant, in seconds, and screens
that vector with a trial rule such as
[`rule_mad()`](https://www.gfrischkorn.org/rtprep/reference/rules.md): a
participant fails when the rule does not keep their value. The rule's
own fit (for
[`rule_mad()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
the centre, scale and bounds) is stored in `attr(x, "fits")` of the
result, so the bounds actually applied are in the object and in the
report. A rule that needs `response`, carries per-trial values or pools
across groups is refused, because a vector of participant statistics has
none of those. A composite rule is accepted and is named by its label in
the report. The call needs at least two participants, and an error says
so inside `group_by()`.

**Which trials a criterion reads.** The function never chooses between
screening participants before or after screening trials. Without `keep`
every trial passed is read. With `keep` (the trial screen's decision),
each criterion that reads a trial set says which: `trials = "all"` reads
every trial, including those the trial screen dropped, and
`trials = "kept"` reads only the kept ones. The statistic's column name
carries the choice (`accuracy` against `accuracy_kept`).

- Participants first, on all trials: pass no `keep`, and screen trials
  afterwards among the kept participants.

- Trials first, participant statistics on what survived: pass all trials
  with `keep = .keep` and `trials = "kept"`.

- Trials first, but accuracy on everything: the same call with
  `participant_accuracy(..., trials = "all")`.

- Already filtered data: pass no `keep`. The function sees only what is
  left, and a participant who lost every trial is no longer in the data.

## See also

[`screen_participants()`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md)
for the engine and the table it returns,
[`keep_participants()`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md)
for the filter,
[`check_guessing()`](https://www.gfrischkorn.org/rtprep/reference/check_guessing.md)
for the Bayes factor,
[rules](https://www.gfrischkorn.org/rtprep/reference/rules.md) for the
trial rules `participant_rt()` accepts.

## Examples

``` r
participant_accuracy(0.6)
#> <rtprep participant criterion> accuracy(min = 0.6)
#>   Excludes a participant whose accuracy is below 0.6, over every trial
#>   passed.
participant_chance(0.5, alpha = 0.05)
#> <rtprep participant criterion> chance(0.5, alpha = 0.05)
#>   Excludes a participant whose accuracy is not above the chance rate of
#>   0.5 in a one-sided exact binomial test at alpha = 0.05, over every
#>   trial passed.
participant_guessing(0.5, bf = 3)
#> <rtprep participant criterion> guessing(0.5, bf = 3)
#>   Excludes a participant for whom the Bayes factor for the chance rate
#>   of 0.5 is above 3, over every trial passed.
participant_lost(0.25)
#> <rtprep participant criterion> lost(max = 0.25)
#>   Excludes a participant when more than 25% of their trials were not
#>   kept by the trial-level screen.
participant_trials(20, per = "cell")
#> <rtprep participant criterion> cell_trials(min = 20)
#>   Excludes a participant with fewer than 20 trials left in their
#>   smallest cell.
participant_rt(rule_mad(3), stat = "mean")
#> <rtprep participant criterion> rt(mean, sd(3, median, mad))
#>   Excludes a participant whose mean response time is not kept by sd(3,
#>   median, mad) applied across participants, over every trial passed.

# the criteria are applied by screen_participants()
screen_participants(
  rt_example$id,
  list(participant_accuracy(0.6), participant_trials(100)),
  response = rt_example$response
)
#> <rtprep participants> 4 participants, 2 criteria
#>   kept 4 (100.0%), excluded 0 (0.0%)
#>   accuracy(min = 0.6): 0
#>   trials(min = 100): 0
#>   trials: 800 of 800 belong to kept participants
#> 
#>   id .keep .reason .keep_accuracy .keep_trials n_trials n_responses n_correct
#> 1 p1  TRUE    <NA>           TRUE         TRUE      200         200       160
#> 2 p2  TRUE    <NA>           TRUE         TRUE      200         200       175
#> 3 p3  TRUE    <NA>           TRUE         TRUE      200         200       175
#> 4 p4  TRUE    <NA>           TRUE         TRUE      200         200       182
#>   accuracy
#> 1    0.800
#> 2    0.875
#> 3    0.875
#> 4    0.910
```
