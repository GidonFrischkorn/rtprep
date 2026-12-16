# Package index

## About rtprep

- [`rtprep`](https://www.gfrischkorn.org/rtprep/reference/rtprep-package.md)
  [`rtprep-package`](https://www.gfrischkorn.org/rtprep/reference/rtprep-package.md)
  : rtprep: Screening, Trimming, and Aggregating Response Time Data
- [`rtprep-glossary`](https://www.gfrischkorn.org/rtprep/reference/rtprep-glossary.md)
  [`glossary`](https://www.gfrischkorn.org/rtprep/reference/rtprep-glossary.md)
  : Terms used in rtprep

## Screening

One engine, one return shape, whichever rule is applied.

- [`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
  : Screen response times with any rule
- [`rt_keep()`](https://www.gfrischkorn.org/rtprep/reference/rt_keep.md)
  : Keep vector from a screening rule
- [`screen_fits()`](https://www.gfrischkorn.org/rtprep/reference/screen_fits.md)
  : Per-group fit diagnostics from a screening rule
- [`screen_counts()`](https://www.gfrischkorn.org/rtprep/reference/screen_counts.md)
  : Exclusion counts per cell, from the columns of a screen
- [`rule_cutoff()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`rule_sd()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`rule_mad()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`rule_iqr()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`rule_recursive()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`rule_ewma()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`rule_mixture()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`rule_none()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`rule_oracle()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`print(`*`<rtprep_rule>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  : Screening rules
- [`rule_residual()`](https://www.gfrischkorn.org/rtprep/reference/rule_residual.md)
  : Screen on the residuals of a fitted model
- [`summary(`*`<rtprep_screen>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rtprep_screen.md)
  [`print(`*`<summary.rtprep_screen>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rtprep_screen.md)
  [`tidy(`*`<rtprep_screen>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rtprep_screen.md)
  [`glance(`*`<rtprep_screen>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rtprep_screen.md)
  [`plot(`*`<rtprep_screen>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rtprep_screen.md)
  [`autoplot(`*`<rtprep_screen>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rtprep_screen.md)
  [`format(`*`<rtprep_screen>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rtprep_screen.md)
  [`print(`*`<rtprep_screen>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rtprep_screen.md)
  [`as.data.frame(`*`<rtprep_screen>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rtprep_screen.md)
  [`` `[`( ``*`<rtprep_screen>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rtprep_screen.md)
  [`rbind(`*`<rtprep_screen>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rtprep_screen.md)
  : Methods for a screening result

## Combining rules

No single conventional rule reaches both the slow tail and the leading
edge; these put two together.

- [`rule_all()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
  [`rule_any()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
  [`rule_then()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
  : Combine screening rules
- [`rule_hierarchical()`](https://www.gfrischkorn.org/rtprep/reference/rule_hierarchical.md)
  : Hierarchical screening

## Participant-level exclusion

Which participants to exclude, decided from the same vectors and
reported with counts.

- [`tidy(`*`<rtprep_participants>`*`)`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md)
  [`glance(`*`<rtprep_participants>`*`)`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md)
  [`screen_participants()`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md)
  [`keep_participants()`](https://www.gfrischkorn.org/rtprep/reference/screen_participants.md)
  : Decide which participants to exclude
- [`participant_accuracy()`](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md)
  [`participant_chance()`](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md)
  [`participant_guessing()`](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md)
  [`participant_lost()`](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md)
  [`participant_trials()`](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md)
  [`participant_rt()`](https://www.gfrischkorn.org/rtprep/reference/participant_criteria.md)
  : Criteria for excluding participants

## Reporting

The Methods paragraph a screen owes a reader, written from the screen
rather than from memory.

- [`report(`*`<rtprep_screen>`*`)`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
  [`report(`*`<rtprep_rule>`*`)`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
  [`report(`*`<rtprep_report>`*`)`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
  [`report(`*`<rtprep_participants>`*`)`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
  [`report_screening()`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
  : Report a screening procedure in prose
- [`as.data.frame(`*`<rtprep_report>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rtprep_report.md)
  [`format(`*`<rtprep_report>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rtprep_report.md)
  [`print(`*`<rtprep_report>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rtprep_report.md)
  [`as.character(`*`<rtprep_report>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rtprep_report.md)
  [`toBibtex(`*`<rtprep_report>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rtprep_report.md)
  : Methods for a screening report
- [`plan_residual()`](https://www.gfrischkorn.org/rtprep/reference/plan_residual.md)
  : Describe a residual stage before the model exists

## Aggregation and estimation

From surviving trials to descriptive statistics per cell, and to
EZ-diffusion inputs and parameters;
[`rt_summary()`](https://www.gfrischkorn.org/rtprep/reference/rt_summary.md)
returns the inputs for every cell at once with `.by`.

- [`rt_describe()`](https://www.gfrischkorn.org/rtprep/reference/rt_describe.md)
  : Descriptive summaries of response times, one row per cell
- [`rt_summary()`](https://www.gfrischkorn.org/rtprep/reference/rt_summary.md)
  : Aggregate response times into EZ-diffusion summary statistics
- [`adjust_accuracy()`](https://www.gfrischkorn.org/rtprep/reference/adjust_accuracy.md)
  : Correct accuracy counts for contamination
- [`ez_ddm()`](https://www.gfrischkorn.org/rtprep/reference/ez_ddm.md) :
  Invert summary statistics into diffusion parameters

## Comparison and diagnostics

What a different choice would have removed, and whether the removed
trials were what you thought.

- [`screen_compare()`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md)
  [`print(`*`<rtprep_comparison>`*`)`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md)
  [`summary(`*`<rtprep_comparison>`*`)`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md)
  [`print(`*`<rtprep_comparison_summary>`*`)`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md)
  [`plot(`*`<rtprep_comparison>`*`)`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md)
  [`as.data.frame(`*`<rtprep_comparison>`*`)`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md)
  [`tidy(`*`<rtprep_comparison>`*`)`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md)
  [`autoplot(`*`<rtprep_comparison>`*`)`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md)
  : Compare what several screening rules would remove
- [`check_guessing()`](https://www.gfrischkorn.org/rtprep/reference/check_guessing.md)
  : Test whether the fast trials a rule removed were really guesses

## Ground truth

Generate data whose contaminants are labelled, and remove exactly those,
so a screen can be scored and read against perfect exclusion.

- [`r_contaminated()`](https://www.gfrischkorn.org/rtprep/reference/r_contaminated.md)
  : Generate response time data with contaminants of known type
- [`r_contaminated_simulation()`](https://www.gfrischkorn.org/rtprep/reference/r_contaminated_simulation.md)
  : Generate a study with contaminants of known type
- [`rule_cutoff()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`rule_sd()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`rule_mad()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`rule_iqr()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`rule_recursive()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`rule_ewma()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`rule_mixture()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`rule_none()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`rule_oracle()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  [`print(`*`<rtprep_rule>`*`)`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
  : Screening rules

## Extending rtprep

Adding a screening rule of your own, from a function or from a method.

- [`new_rule()`](https://www.gfrischkorn.org/rtprep/reference/extending.md)
  [`apply_rule()`](https://www.gfrischkorn.org/rtprep/reference/extending.md)
  [`apply_rule_grouped()`](https://www.gfrischkorn.org/rtprep/reference/extending.md)
  : Add a screening rule
- [`rule_custom()`](https://www.gfrischkorn.org/rtprep/reference/rule_custom.md)
  : A screening rule from a function, in one call

## Data

- [`rt_example`](https://www.gfrischkorn.org/rtprep/reference/rt_example.md)
  : Simulated response times from four participants, with ground truth
