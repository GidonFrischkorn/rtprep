# Generate a study with contaminants of known type

Generates the trials of a whole study: several participants, optionally
several conditions, each cell drawn by
[`r_contaminated()`](https://www.gfrischkorn.org/rtprep/reference/r_contaminated.md).
The contamination rate and the generator's parameters can differ between
participants, and the parameters between conditions. Every row carries
what a real data set cannot: whether the trial was a contaminant, which
process produced it, the parameters its cell was generated from, and the
participant's contamination rate. That is what scoring a screen, or
comparing a recovered parameter with the true one, requires.

## Usage

``` r
r_contaminated_simulation(
  n_participants,
  n_trials,
  conditions = NULL,
  rate = 0.05,
  par = list(),
  generator = c("ddm", "rdm"),
  ...
)
```

## Arguments

- n_participants:

  Number of participants.

- n_trials:

  Number of trials in one cell, a cell being one participant in one
  condition (or one participant, without conditions).

- conditions:

  `NULL` for no conditions, or a named list with one entry per
  condition. Each entry is a list, possibly empty, of **shifts** named
  by the generator's parameters: a cell's parameter is the participant's
  baseline from `par` plus the condition's shift, so
  `list(easy = list(drift = 0.5))` raises every participant's drift by
  0.5 and `list(hard = list())` leaves the baseline as it is. A
  condition changes parameters only, never the contamination rate.
  Shifts take the forms described under "Values per participant".

- rate:

  Probability that a trial of a participant is a contaminant, in
  `[0, 1)`; see "Values per participant".

- par:

  Baseline parameters as a named list, as for
  [`r_contaminated()`](https://www.gfrischkorn.org/rtprep/reference/r_contaminated.md):
  `drift`, `bound`, `ndt` and `zr` for `"ddm"`, `drift`, `bound` and
  `ndt` for `"rdm"`. A parameter left out takes the default of
  [`r_contaminated()`](https://www.gfrischkorn.org/rtprep/reference/r_contaminated.md).
  Each component takes the forms described under "Values per
  participant".

- generator:

  The clean core, `"ddm"` or `"rdm"`, as for
  [`r_contaminated()`](https://www.gfrischkorn.org/rtprep/reference/r_contaminated.md).

- ...:

  Further arguments of
  [`r_contaminated()`](https://www.gfrischkorn.org/rtprep/reference/r_contaminated.md),
  by name, the same for every cell: `process`, `st0`,
  `anticipation_anchor`, `anticipation_depth`, `delay_min`, `delay_max`,
  `lapse_prop`, `mix` and `dt`.

## Value

A `data.frame` with one row per trial, ordered by participant, then
condition (in the order given), then trial:

- `id`, the participant, as `"p1"`, `"p2"`, ... with zero padding to the
  width of `n_participants` (`"p01"` for 12 participants), so that the
  ids sort in participant order,

- `condition`, a factor with the levels in the order given; absent when
  `conditions = NULL`,

- `trial`, `1` to `n_trials` within the cell,

- `rt`, `response`, `contaminant` and `process` as returned by
  [`r_contaminated()`](https://www.gfrischkorn.org/rtprep/reference/r_contaminated.md),

- `true_drift`, `true_bound`, `true_ndt` and `true_zr` for `"ddm"`, or
  `true_drift_correct`, `true_drift_error`, `true_bound` and `true_ndt`
  for `"rdm"`: the parameters the cell's clean trials were generated
  from, baseline plus shift. A contaminant row carries the parameters of
  its cell's decision process,

- `contam_rate`, the participant's rate as given. The share of
  contaminants realised in a cell differs from it by sampling.

The table of truths per cell is
`unique(sim[c("id", "condition", "true_drift", "contam_rate")])`.

## Values per participant

`rate`, each component of `par` and each shift in `conditions` is one
number, one number per participant, or a function that is called once
with the number of participants and returns that many numbers.
`r_contaminated_simulation()` draws none of these itself. A value that a
function returns is checked like one you typed, and is not redrawn or
truncated; write the truncation into the function if you want one.

For the `"rdm"` generator the drift is a pair, `c(correct, error)`, so
its forms are a vector of length 2 (the same pair for everyone), a
matrix with one row per participant and two columns, or a function that
returns such a matrix. A vector of length 2 always means the pair, also
when there are two participants.

All values are checked before the first trial is drawn, so a value
outside what the generator accepts stops the call with the participant
(and condition) named.

## Reproducibility

The function sets no seed. The same seed gives the same data within one
version of rtprep; the order of draws may change between versions.

## Small cells

Each cell is one call of
[`r_contaminated()`](https://www.gfrischkorn.org/rtprep/reference/r_contaminated.md),
so the band of leading-edge anticipations is anchored on the clean
trials of that cell, not on the participant's trials over all
conditions. A cell in which every trial comes out a contaminant has
nothing to anchor that band on and stops the call. With very few trials
per cell, use `rate = 0` or a process without leading-edge
anticipations.

## See also

[`r_contaminated()`](https://www.gfrischkorn.org/rtprep/reference/r_contaminated.md)
for one stream of trials,
[`rt_screen()`](https://www.gfrischkorn.org/rtprep/reference/rt_screen.md)
and
[`rule_oracle()`](https://www.gfrischkorn.org/rtprep/reference/rules.md)
to screen a generated study and score it against `contaminant`,
[`ez_ddm()`](https://www.gfrischkorn.org/rtprep/reference/ez_ddm.md) to
obtain parameters from a cell's observables,
[rt_example](https://www.gfrischkorn.org/rtprep/reference/rt_example.md)
for a small data set of this shape.

## Examples

``` r
set.seed(1)
sim <- r_contaminated_simulation(
  n_participants = 12, n_trials = 80,
  conditions = list(hard = list(), easy = list(drift = 0.5)),
  rate = seq(0.02, 0.13, by = 0.01),
  process = "mixed"
)
head(sim, 3)
#>    id condition trial    rt response contaminant process true_drift true_bound
#> 1 p01      hard     1 0.441        0       FALSE   clean        1.5        1.2
#> 2 p01      hard     2 0.843        1       FALSE   clean        1.5        1.2
#> 3 p01      hard     3 0.364        1       FALSE   clean        1.5        1.2
#>   true_ndt true_zr contam_rate
#> 1      0.3     0.5        0.02
#> 2      0.3     0.5        0.02
#> 3      0.3     0.5        0.02

# screen within participant and condition, and score against the truth
scr <- rt_screen(sim$rt, rule_mad(2.5), .by = sim[c("id", "condition")])
table(flagged = !scr$.keep, truth = sim$contaminant)
#>        truth
#> flagged FALSE TRUE
#>   FALSE  1653   94
#>   TRUE    126   47

# values drawn by a function you write
drawn <- r_contaminated_simulation(
  n_participants = 6, n_trials = 20,
  rate = function(n) runif(n, 0, 0.15),
  par = list(drift = function(n) rnorm(n, 1.5, 0.2))
)
unique(drawn[c("id", "true_drift", "contam_rate")])
#>     id true_drift contam_rate
#> 1   p1   1.529703 0.070523975
#> 21  p2   1.683806 0.139930420
#> 41  p3   1.565534 0.007120815
#> 61  p4   1.360125 0.029366717
#> 81  p5   1.412740 0.049395469
#> 101 p6   1.360146 0.143509742

# parameters from three numbers of a pilot: ez_ddm() turns a mean response
# time, its variance and an accuracy into drift, bound and ndt for one cell
pilot <- ez_ddm(
  mean_rt = 0.70, var_rt = 0.04, accuracy = 0.85, n_trials = 1e6
)
from_pilot <- r_contaminated_simulation(
  n_participants = 4, n_trials = 50, rate = 0,
  par = list(drift = pilot$drift, bound = pilot$bound, ndt = pilot$ndt)
)
```
