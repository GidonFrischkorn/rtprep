# A screening rule from a function, in one call

The short form of
[`new_rule()`](https://www.gfrischkorn.org/rtprep/reference/extending.md):
pass the function that decides which trials to keep, and get a rule
back. No constructor, no S3 method, nothing to register. The result goes
anywhere a rule goes —
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md),
[`rt_keep()`](https://www.gfrischkorn.org/rtprep/reference/rt_keep.md),
[`screen_fits()`](https://www.gfrischkorn.org/rtprep/reference/screen_fits.md),
[`screen_compare()`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md),
and inside
[`rule_all()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
and its relatives.

## Usage

``` r
rule_custom(
  label,
  fun,
  ...,
  description = NULL,
  phrase = NULL,
  references = NULL,
  estimates = TRUE,
  reason = "contaminant",
  needs_response = NULL,
  per_trial = character(),
  grouped = FALSE,
  subclass = "custom"
)
```

## Arguments

- label:

  A string identifying the rule, used as the `.rule` column, by
  [`print()`](https://rdrr.io/r/base/print.html), and by
  [`screen_compare()`](https://www.gfrischkorn.org/rtprep/reference/screen_compare.md),
  which needs the rules it compares to be named apart. Conventionally
  `"family(setting, setting)"`.

- fun:

  The screening function. What it may take is listed under "What the
  screening function receives" in
  [extending](https://www.gfrischkorn.org/rtprep/reference/extending.md);
  what it may return, under "What the screening function must return".

- ...:

  Named parameters stored on the rule and passed to `fun` by name.

- description:

  A sentence saying what the rule does, shown by
  [`print()`](https://rdrr.io/r/base/print.html).

- phrase:

  How the rule reads in a Methods paragraph, after "Response times were
  screened with": a noun phrase with no capital, no full stop and no
  tense, carrying the settings that change the answer ("a lower cutoff
  at 0.35 seconds").
  [`report_screening()`](https://www.gfrischkorn.org/rtprep/reference/report_screening.md)
  uses it as given, also inside
  [`rule_all()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md),
  [`rule_any()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md)
  and
  [`rule_then()`](https://www.gfrischkorn.org/rtprep/reference/rules_compose.md),
  and in the future tense ("will be screened with") when it writes a
  plan from the rule alone, so a phrase with a verb in it would read
  wrongly in one of the two. Without one, the report names the rule by
  its `label` and says so in `notes`. See "Describing a rule for the
  report".

- references:

  What the criterion cites: a `bibentry` (one or several entries; one
  without a key gets one from the first author's family name and the
  year), or a character vector of keys of references `rtprep` holds,
  listed in "Describing a rule for the report". `NULL` means nothing to
  cite.

- estimates:

  Whether the rule computes its criterion from the trials it is given,
  within each group. `FALSE` for a criterion fixed in advance, such as
  an absolute cutoff; the report then leaves out the sentence that says
  where the criterion was computed.

- reason:

  A string naming what a dropped trial was dropped for, used for the
  `.reason` column when `fun` returns a bare vector. `rtprep`'s own
  rules use `"too_fast"`, `"too_slow"` and `"contaminant"`; the report
  words those three ("fast trials", "slow trials", "trials flagged as
  contaminants") and writes any other reason as given, so a plural noun
  reads best (`"anticipations"`).

- needs_response, per_trial, grouped:

  See "Declaring what a rule needs".

- subclass:

  The rule family, for the rare case of wanting a class to hang a method
  on later. The default is shared by every `rule_custom()` rule, which
  costs nothing: the function travels on the object, not on the class,
  so two rules built this way never collide.

## Value

An object of class
`c("rtprep_rule_custom", "rtprep_rule_fun", "rtprep_rule")`.

## See also

[extending](https://www.gfrischkorn.org/rtprep/reference/extending.md)
for the full contract,
[`new_rule()`](https://www.gfrischkorn.org/rtprep/reference/extending.md)
to wrap a rule of your own in a constructor.

## Examples

``` r
fast <- rule_custom(
  "fast(0.35)",
  function(rt, cut) rt >= cut,
  cut = 0.35,
  description = "Exclude trials faster than 350 ms.",
  phrase = "a lower cutoff at 0.35 seconds",
  references = "ratcliff1993",
  estimates = FALSE,
  reason = "too_fast"
)
fast
#> <rtprep rule> fast(0.35) 
#>  Exclude trials faster than 350 ms.
#>   screened by a function of (rt, cut)
scr <- rt_screen(rt_example$rt, fast, .by = rt_example$id)
report_screening(scr)$text
#> [1] "Response times were screened with a lower cutoff at 0.35 seconds. This removed 19 of the 800 trials it screened (2.4%), between 2.0% and 2.5% across the 4 cells. All the exclusions were fast trials. The criterion did not read accuracy, so error trials passed through the screen on their response times alone. The criterion is described by Ratcliff (1993)."

# against one of the rules rtprep ships
screen_compare(
  rt_example$rt,
  list(fast = fast, mad = rule_mad(2.5)),
  .by = rt_example$id
)
#> <rtprep comparison> 800 trials, 2 rules
#> 
#>   fast                         dropped   2.4%
#>   mad                          dropped  11.0%
#> 
#>   least agreement: fast vs mad, 86.6% of decisions (Jaccard 0.00)
```
