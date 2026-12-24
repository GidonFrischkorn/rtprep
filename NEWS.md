# rtprep 0.3.0

## New features

* New `rt_trim()` goes from a data frame of trials to trimmed cell summaries in
  one call: name the rule, the cells (`.by`) and, if you have it, the accuracy
  column. It returns one row per cell with the statistics of the trials that
  remain, the EZ-diffusion inputs and parameters (`output = "ez"`), or your data
  with the screen's columns (`output = "data"`). Error trials are excluded
  before screening by default and carry the reason `"error"`. `report_screening()`
  and `screen_fits()` work on the result, and the report states how many error
  trials were removed first.

* `r_contaminated()` has a new process, `process = "fast_guess"`: responses made
  without processing the stimulus, at a time drawn from a normal distribution
  whose mean and SD you give (`guess_mean`, `guess_sd`), with a settable
  accuracy (`guess_accuracy`, chance by default). It can be named in `mix` and
  passed through `r_contaminated_simulation()`. A `mix` that names `fast_guess`
  has to name all four processes. The messages for an invalid `process`, for
  `mix` and for an unknown argument of `r_contaminated_simulation()` now list
  the new names. No existing call changes unless it abbreviated `generator`
  to `g`, which R can no longer tell from the new arguments.

* `r_contaminated()` can now draw the drift and the start point of the diffusion
  generator anew on every trial: `sv` is the standard deviation of the drift,
  `szr` the range of the start point as a proportion of the bound. Both are 0 by
  default, and no existing call changes unless it abbreviated `st0` to `s`,
  which R can no longer tell from the new names. The racing generator refuses
  values above 0. `r_contaminated_simulation()` passes both on, the same for
  every cell, and the message that lists the arguments it passes on now names
  them.

* New `accuracy_by_rt()` returns the number of correct and error responses and the
  accuracy in each of several response time bins, for every cell in one call. The
  bins are quantile bins cut within each cell, so every trial with a response time
  falls into exactly one, the fastest and the slowest included. `rt_describe()` and
  the other functions are unchanged.

* New `screen_score()` scores a screen against known truth. For each cell it
  returns how many contaminants and clean trials the screen dropped and kept,
  the sensitivity, the specificity, their combination J, and the drop rate. It
  takes the `.keep` and `.reason` columns, so it works after `dplyr::mutate()`
  and inside `dplyr::reframe()`, and with a process label it scores each
  contaminant process on its own. It needs generated data, because real data
  carries no labels.

## Changes you may notice

* A `mix` whose names are not the three process names, that names one process
  twice, or that names only some of its weights is now an error, whichever
  `process` you choose, so a call that passed such a `mix` with another
  process and returned data now stops. A `mix` without names is read in the
  order leading_edge, delay, informationless, as before.

* The columns `true_drift_correct` and `true_drift_error` of
  `r_contaminated_simulation(generator = "rdm")` were integer when the drifts
  were given as integers. They are now double, like the other truth columns.

* `screen_fits()` and `rt_screen()` report `sigma_collapsed` for the ex-Gaussian
  mixture: `TRUE` when the fitted `sigma` is at or below 0.01 seconds, the floor
  of the starting values, which a cell of identical response times returns. The
  column reports; no decision, probability or default changes, and the
  lognormal and inverse Gaussian tables are as before.

* `rt_screen()` now warns when `rule_then()` returns a probability of validity
  at or below its threshold for trials that the screen keeps, because the
  screen's `threshold` is lower than the rule's. Results are unchanged; pass
  the same `threshold` to `rt_screen()` to exclude them.

* `rt_screen()` now warns when `response` holds values that cannot be read as
  accuracy, also for a rule that does not read it. The screen itself is
  unchanged.

## Fixes

* `report_screening()` now agrees in number when a count is 1: "was excluded"
  for one missing trial, "the 1 trial it screened" and "the 1 trial it saw" for
  a screen or a stage of one trial, "The 1 trial had no usable response time",
  "1 of 1 trial", and "1 was a fast trial" or "The exclusion was a fast trial"
  for a built-in reason. A custom reason or
  `outliers`, and every paragraph with other counts, read as before. If you
  pasted a paragraph with a count of 1 into a manuscript, check those sentences.

* The paragraph `report_screening()` writes for `rule_recursive("hybrid")`,
  alone or in a combination of rules, said the screen used "the hybrid of the
  moving and modified recursive criteria of Van Selst and Jolicoeur". The paper
  describes the two criteria; combining them trial by trial is rtprep's own.
  The paragraph now says "a per-trial combination of the moving and modified
  recursive criteria of Van Selst and Jolicoeur", and the rule's printed
  description follows, also for a screen saved by an earlier version. If you
  pasted the earlier paragraph into a manuscript, check that sentence.

* The paragraph for `rule_mixture()` with an ex-Gaussian core, the default,
  alone or in a combination of rules, cited Ratcliff and Tuerlinckx (2002). It
  now cites Wagenmakers et al. (2008), who describe the mixture of a uniform and
  an ex-Gaussian distribution. The lognormal and inverse Gaussian cores keep
  their citation. If you pasted the earlier paragraph or its reference into a
  manuscript, check the sentence and your reference list.

* The reference list of a report now gives the issue of Ratcliff and Kang
  (2021) and the full title of Miller (1991), which begins "Short Report:".
  If you copied either entry into a manuscript, check it.

* `r_contaminated()` and `r_contaminated_simulation()` read a `mix` with names
  by position, so a call such as `mix = c(delay = 1, leading_edge = 0,
  informationless = 0)` gave the weights to the wrong processes without a
  message. The names now decide. If you generated data with a named `mix`
  whose names were not in the order leading_edge, delay, informationless,
  generate them again.

* `report_screening()` on the table from `screen_participants()` now stops when
  the table lists a participant more than once with the row count unchanged, as
  after `rbind(tab[1:2, ], tab[1:2, ])` on four participants, where it wrote a
  paragraph with the wrong counts. Report first, then combine or subset.

* A table from `screen_participants()` that was subset, combined or otherwise
  changed after it was made now says so when printed: "N rows (changed after
  screen_participants(); counts describe the rows held)". It no longer shows
  "0 criteria", a stray colon line, or a doubled number of participants.

* `ez_ddm()` and `rt_screen()` now each warn about milliseconds even within a few
  seconds of a unit warning from the other; before, the second mistake was
  silent. Repeating a call of the same function still warns once per period.

* Groups whose values joined into the same label, as `a.b` with `c` and `a` with
  `b.c`, now get distinct labels (`a.b.c` and `a.b.c #1`) in the fits table,
  `screen_compare()` and the report. Labels of calls without such a collision are
  unchanged.

* `report_screening()` no longer says that a cutoff in `rule_then()` is
  estimated on the trials earlier stages left; it says so only for criteria that
  are estimated, and `print()` of the rule follows. Numbers in a report are
  unchanged.

* `rule_custom()` now says what went wrong when a per-trial argument called `f`
  or `fu` is mistaken for the function: R matches the abbreviation to `fun`.
  Name `fun` or choose another argument name. Calls that work are unchanged.

* Several error and warning messages now name the argument and say what to pass:
  an invalid `transform`, `citations` or `process`, a missing `rule` or `reason`,
  an object `report_screening()` cannot report, and a `rename()`d or `mutate()`d
  screen. The non-convergence warning counts groups, not fits, and
  `screen_compare()` names the rule it comes from.

# rtprep 0.2.0

## New features

* `report_screening()` takes a rule and writes the screen in the future tense,
  with no numbers from data, for a preregistration. `citations = "pandoc"`
  writes the sources as keys for a Quarto or R Markdown manuscript, and
  `participants` and `id` add participant exclusion and the final numbers of
  participants and trials. `table_by` returns the counts per condition as a
  data frame. `plan_residual()` describes a screen on a model's residuals in
  such a plan, before the model exists. Other calls are unchanged.

* New `rule_residual()` screens trials on the standardised residuals of a
  Gaussian model you have fitted, or on a vector of values you supply. It
  takes `keep` when the model was fitted to a subset of the trials, excludes
  trials the model has no residual for unless `unfitted = "keep"`, and
  composes with `rule_then()`. `report_screening()` names the model's family,
  class and formula, the criterion, and that one standard deviation was used
  for all trials. It does not refit.

* `rt_summary()` gains `.by`, which returns the EZ-diffusion inputs per cell,
  one row for each combination of grouping values, with the grouping columns
  first. A cell whose weights are all zero gives `NA` moments instead of
  stopping the call, and the mixture's fallback warning is given once for all
  cells. Calls without `.by` return what they returned before.

* `rule_sd()`, `rule_mad()`, `rule_iqr()` and `rule_hierarchical()` gain
  `transform = c("none", "log", "inverse")`, which places the criterion on log
  response times or on 1/RT instead of on seconds. Response times are still
  passed in seconds; `screen_fits()` reports the bounds in seconds and
  `report_screening()` names the scale. The default leaves every result
  unchanged.

* New methods for the objects rtprep returns. `as.data.frame()` works on a
  comparison (one row per trial and rule) and on a report (one row of numbers).
  `summary()` of a screen reports the rule, the trials, those excluded and the
  reasons. `tidy()` and `glance()` give a per-cell table and a one-row summary
  of a screen, a per-rule table of a comparison, and a one-row summary of a
  participants table, and `report::report()` returns the Methods paragraph.

* New `screen_counts()` counts, per cell, the trials a screen saw, dropped and
  could not use, with one column per reason, from the `.keep` and `.reason`
  columns alone. It works after `dplyr::mutate()` has removed the screen's
  fits, with `.by` or inside `dplyr::reframe(.by = )`, and needs no refit.
  `report_screening()` returns the same table as `$counts` (its `$cells` stays
  the one-row range of the per-cell drop rate), and a screen now records which
  cell each trial is in; a screen saved by an earlier version has no `$counts`
  and says so in `$notes`.

* `ez_ddm()` takes `n_upper`, the count of correct responses, as an
  alternative to `accuracy`, so the output of `rt_summary()` goes in without a
  division. Give one of the two; positional calls are unchanged.

* New `rt_describe()` returns the per-cell descriptive statistics a classical
  analysis needs: trial counts, accuracy, and the mean, median and standard
  deviation of correct and of error response times, with quantiles on request.
  With `.by` it returns one row per cell; without, one row, so it works inside
  `dplyr::reframe()`. `rt_summary()` still returns the EZ-diffusion inputs.

* `r_contaminated_simulation()` generates a whole study with ground truth:
  participants, conditions and trials in one long data frame, with the
  contaminant label, its process, the generating parameters and the
  participant's contamination rate on every row. The rate and the parameters
  can differ between participants (one number, one per participant, or a
  function that draws them), and conditions are given as shifts of the
  parameters.

* A rule you write can now say how it reads in `report_screening()` and what it
  cites. `rule_custom()` and `new_rule()` take `phrase` (the rule as it appears
  after "Response times were screened with"), `references` (a `bibentry`, or the
  keys listed in `?extending`) and `estimates = FALSE` for a criterion fixed in
  advance. Without them the report names the rule by its label, as before.
  `phrase`, `references` and `estimates` can no longer be the names of a rule's
  own parameters.

* `screen_participants()` decides which participants to exclude and returns one
  row per participant with the decision, every reason and the statistics behind
  them. Criteria are set with `participant_accuracy()`, `participant_chance()`,
  `participant_guessing()`, `participant_lost()`, `participant_trials()` and
  `participant_rt()`; none is on by default. `keep_participants()` is the
  matching filter for trial-level data, and `report_screening()` writes the
  exclusion sentence with its counts.

## Changes you may notice

* `plot()` of a comparison now draws with base graphics whether or not ggplot2
  is installed; use `autoplot()` for the ggplot2 version. Before, a user with
  ggplot2 saw a ggplot2 bar chart and one without saw a base one.

* `plot()` of a screen, which drew a pairs plot of its four columns, and
  `autoplot()` now show the response times of kept and excluded trials per
  cell; pass the response times as the second argument.

* The units check is sharper and quieter. Response times warn as milliseconds
  when their median is above 10 (a single slow trial no longer does), a
  `rule_cutoff()` in the wrong unit that removes every trial now warns too, and
  `ez_ddm()` warns for a `mean_rt` above 10. A call raises one warning, and
  calls less than 5 seconds apart share it, so a grouped pipeline shows one
  instead of one per group; `options(rtprep.unit_warning_interval = 0)` brings
  back every warning. The warning has class `rtprep_unit_warning`.

* A screen now carries two more attributes, one of them the cell each trial is
  in, so `identical()` or `testthat::expect_equal()` of a new screen against
  one stored by 0.1.x fails; compare the columns instead. The columns are
  unchanged.

* `check_guessing()` now checks `rt` as `rt_screen()` does: text, non-positive
  and infinite response times are errors, and values that look like
  milliseconds give the usual warning. Before, they were accepted and gave an
  answer built on them.

* A `.by` built with `c()` or `cbind()` from several columns now gets an error
  that says so and gives the two fixes (`list(id, condition)`, or the grouping
  of the surrounding `mutate()`), instead of only "must have the same length".
  The first sentence is unchanged.

* `rbind()` of screens returns a plain data frame, with a message when the
  screens were made with different rules. Before, the result kept the first
  screen's rule and diagnostics, so `report_screening()` described only the
  first. `dplyr::bind_rows()` still does this; `?rtprep_screen` says so.

* `rule_all()`, `rule_any()` and `rule_then()` now stop when they are built
  with a rule that works across every group at once, such as
  `rule_hierarchical()`, and say what to do instead. Before, the combination
  was built and failed with "not yet implemented" when it was screened.

* A custom rule that returns `NA` as the probability of a trial now stops with
  an error that names the rule. Before, the `NA` reached `.keep` and the
  dropped counts, as the screen's own documentation said it must not. The
  error for a rule built from a function now names that rule, not a method it
  does not have.

* A custom rule whose diagnostics have a column called `.group`, `n_trials`,
  `n_dropped` or `prop_dropped` now stops with an error that says the name is
  reserved. Before, the table from `screen_fits()` came back with two columns
  of that name.

* In `screen_compare()`, a custom rule whose reason is called `n_trials`,
  `n_dropped`, `prop_dropped`, `.group` or `.rule` no longer overwrites that
  column of `drops`; the count for the reason gets a suffix, such as
  `n_trials_1`.

* After `dplyr::filter()` or `dplyr::slice()` a screen no longer carries the
  per-group counts of the unfiltered screen, so `report_screening()` stops with
  the message it already gave after `scr[rows, ]`, instead of reporting that
  nothing was removed from a screen that removed trials. `dplyr::arrange()`
  keeps them.

* `ez_ddm()` accepts a missing value of any type, such as a bare `NA`, and
  returns a row of `NA` for it. A variance that is infinite or `NaN` now also
  gives `NA` instead of numbers that mean nothing. `?ez_ddm` lists the inputs
  that give an `NA` row.

* `report_screening()` names a custom rule's own reason as the rule wrote it
  ("All the exclusions were anticipations.") instead of "NA".

* `report_screening()` lists a reference, and `toBibtex()` returns it, only when
  the paragraph cites it. Before, a paragraph shortened by `max_words`, or one
  for a screen in which nothing could be screened, still listed references it
  did not mention.

* `report_screening()` writes "<0.1%" for a share of exclusions that rounds to
  zero, instead of "0.0%".

* `report_screening()` no longer writes "the same 5.0% from every cell per
  cell" when every cell lost the same share of its trials.

* `screen_compare()` no longer counts missing trials as dropped by both rules.
  `agree`, `jaccard`, `n_only_x`, `n_only_y` and `n_both` compare each pair of
  rules on the trials neither reports as missing. With missing data `jaccard`
  and `n_both` fall and `agree` changes; without missing trials nothing
  changes.

* `rt_summary(method = "mixture")` now gives the warnings `rt_screen()` gives
  about `bound`, once per call: when `bound` leaves trials outside it and when
  it resolves to a lower value that is not below the upper one. The values it
  returns are unchanged.

* The Methods paragraph for `rule_mixture(use_accuracy = TRUE)` cited Liu et
  al. (2020) as describing the criterion. That paper models effort at the
  level of persons and does not describe this trial-level mixture, so the
  paragraph now cites Ratcliff and Tuerlinckx (2002) alone. If you pasted the
  earlier paragraph or reference into a manuscript, check your reference list.

* The sentence in `report_screening()` about trials excluded before screening
  now names what they lacked: the response time, the grouping key when the
  screen was grouped, and the response when the rule reads accuracy. It always
  said "response time or grouping key" before.

* `report_screening()` writes ">99.9%" for a share of exclusions that rounds
  to 100.0% although some trials were kept, instead of "100.0%".

## Fixes

* `check_guessing()` no longer counts a trial with a missing response as an
  error. Such trials are left out of the test, and `n_tested` is the number of
  excluded fast trials that have a response. Before, missing responses lowered
  the proportion correct and could turn evidence for guessing into evidence
  against it.

* `r_contaminated()` stops with an error when `st0` is larger than twice the
  non-decision time. Such a call could return negative response times,
  because the per-trial non-decision time, uniform on `ndt ± st0 / 2`, could
  be negative. A call with `st0` only a little above that limit, which
  returned positive response times before, is now an error as well.

* A custom rule with a parameter called `rules` no longer fails with
  "$ operator is invalid for atomic vectors" when it is screened or reported.

* `broom::tidy()` of a screen no longer ends in an error after warnings.

* `?rt_summary` now says that `n_upper` and `n_trials` count the trials passed
  in whatever the method or weights, that `mean_rt` is over all of them, and
  that it holds the median under `method = "robust"`. No number changes.

* `?rule_mixture` now says that with the ex-Gaussian core the fitted
  parameters and log-likelihood reported for a group can be the point where
  the numerical optimisation stopped, not the maximum-likelihood values, and
  can differ between platforms. No result changes.

* `report_screening()` no longer blames a name clash when `$counts` is `NULL`
  for another reason: the note now gives the error `screen_counts()` raised. A
  screen whose stored cell index does not match its per-cell counts is now
  detected whatever order the two are in, and an extra cell no longer passes.

* `citation("rtprep")` now gives the version you have installed. The entry
  named a fixed version, so a citation copied from it could carry the wrong
  one.

* `report_screening()` now stops on a screen made with `dplyr::bind_rows()`.
  It wrote a paragraph with the first screen's number of cells and range of
  exclusions, for rows that held more cells. Report each screen, or screen the
  combined data in one call.

* `screen_fits()` and `report_screening()` of a `rule_then()` whose last stage
  returns no fit, a custom rule for example, now include that stage's counts of
  trials seen and flagged and its sentence. They were missing.

* A custom rule may return `ifelse(condition, "reason", NA)` as its reason. In
  a group where no trial was flagged the result is logical, and the call used
  to stop with "returned 'reason' of length ...; it must be a character
  vector"; an `NA` reason of the right length is now accepted.

# rtprep 0.1.0

Initial CRAN release. `rtprep` gives the response time preprocessing steps
that precede an evidence accumulation model fit one interface: screening,
aggregation, EZ-diffusion estimation, and data generation with known ground
truth.

* `rt_screen()` applies any screening rule to a response time vector and
  returns the same per-trial columns (`.keep`, `.prob`, `.rule`, `.reason`)
  whichever rule was used, with `.by` grouping so it works inside
  `dplyr::mutate()` and `dplyr::reframe()`.

* `rt_keep()` returns the keep decision as a logical vector and reports how
  many trials were dropped, so `dplyr::filter(rt_keep(rt, rule, .by = id))`
  is the whole exclusion step.

* `screen_fits()` returns the per-group fit diagnostics of a rule as a data
  frame.

* `report_screening()` turns a screen into a Methods paragraph: the rule and
  its setting, the grouping, how much it removed in total and per cell, the
  keep policy and the references. A missing response time is not counted as an
  exclusion. The returned object carries every number the paragraph quotes, and
  `toBibtex()` on it gives the BibTeX entries.

* `rule_cutoff()`, `rule_sd()`, `rule_mad()`, `rule_iqr()`,
  `rule_recursive()`, `rule_ewma()`, and `rule_none()` implement absolute
  cutoffs, the SD and MAD criteria, Tukey's quartile fences, the recursive
  criteria of van Selst and Jolicoeur (1994), the EWMA control chart of
  Vandekerckhove and Tuerlinckx (2007), and a pass-through baseline.

* `rule_all()`, `rule_any()` and `rule_then()` combine rules. `rule_all()`
  removes the union of what its components remove; `rule_then()` fits each
  stage on the trials the last one left, as `trimr::sdTrim(minRT = , sd = )`
  does.

* `rule_hierarchical()` shrinks each group's centre and spread towards the
  values pooled over all groups, so a participant's criterion is not estimated
  entirely from the data it is meant to clean. Experimental.

* `rule_oracle()` removes exactly the trials named as contaminants. Only
  meaningful on generated data, where it is the ceiling the other rules are
  read against.

* `rule_mixture()` fits a uniform-contaminant mixture with an ex-Gaussian,
  lognormal, or inverse Gaussian core by expectation maximisation and returns
  a per-trial posterior probability that the trial came from the decision
  process.

* `rule_mixture(use_accuracy = TRUE)` is an experimental, off-by-default
  variant that puts accuracy inside the mixture likelihood.

* `.prob` is always the probability that a trial is valid, and
  `policy = "threshold"` or `"probabilistic"` turns it into the `.keep`
  decision.

* `rt_summary()` aggregates surviving trials into EZ-diffusion summary
  statistics by sample moments, robust moments, trimmed or Winsorized moments,
  or the analytic moments of a fitted mixture, and accepts `.prob` as weights.

* `ez_ddm()` inverts those statistics into drift, bound, and non-decision time
  (Wagenmakers et al., 2007), with the published edge correction and `s = 1`
  as the scaling convention.

* `adjust_accuracy()` corrects accuracy counts for estimated contamination,
  vectorised over the rows of a summary table.

* `check_guessing()` tests whether the fast trials a rule removed were guesses,
  by a Bayes factor against the chance rate.

* `screen_compare()` applies several rules at once and reports drop rates,
  pairwise agreement, and the Jaccard overlap of the excluded sets. `summary()`
  returns those tables; `print()` and `plot()` return their input invisibly,
  and `plot()` draws with ggplot2 when it is installed and base graphics when
  it is not.

* `r_contaminated()` generates response times from a diffusion or racing
  diffusion core with leading-edge anticipations, delayed start-ups, or
  informationless responses added at a known rate, and returns the ground
  truth with the data.

* `rt_screen()`'s result prints as a summary of the screen, reporting what was
  removed and why, rather than as one row per trial.

* `new_rule(fun = )` takes the screening function itself, so adding a rule needs
  no S3 method. The function names what it needs as arguments, and an argument
  the engine cannot supply is an error when the rule is built. It may return a
  logical keep vector, probabilities, or `list(prob, reason, fit)`;
  `description =` and `reason =` label it.

* `rule_custom()` does the whole thing in one call, for a rule used once:
  `rule_custom("fast(0.35)", function(rt, cut) rt >= cut, cut = 0.35)`.

* `new_rule()` and the `apply_rule()` generic are exported, so a package can add
  a screening family with one constructor and one method instead. `?extending`
  documents both routes, and the engine checks the contract on every return.

* `rt_example` is a small simulated data set with ground truth, used by the
  examples and the get-started vignette (`vignette("rtprep")`).
