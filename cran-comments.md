## Release

This is rtprep 0.2.0, a minor release. It adds features, and it contains the
fixes of a 0.1.1 that was never submitted: the test change for the ERROR that
rtprep 0.1.0 shows on r-oldrel-macos-arm64, and bug fixes. `NEWS.md`
lists what is new, what users may notice and what is fixed.

New in 0.2.0: screening on a log or inverse scale (`transform`), screening on
the residuals of a fitted model (`rule_residual()`), participant-level
exclusion (`screen_participants()`), per-cell summaries (`rt_describe()`,
`rt_summary(.by = )`, `screen_counts()`), methods for `as.data.frame()`,
`summary()`, `plot()`, `tidy()`, `glance()` and `report::report()`, a
`report_screening()` that also writes a plan in the future tense, a generator
for a whole study with ground truth, and three articles. No exported function
was removed or renamed and no screening rule changed its answer; where a
message, a warning, a default plot, the agreement figures of `screen_compare()`
for data with missing trials or the wording of a generated report differs from
0.1.0, `NEWS.md` says so.

## The ERROR on r-oldrel-macos-arm64

The failing test compared the fitted parameters of an ex-Gaussian mixture with
values stored on another platform. The mixture is fitted by EM, and for the
ex-Gaussian each M-step calls `stats::optim(method = "L-BFGS-B")`. One of the
38 groups the rule fits in the test data came out with sigma 0.001 on that
flavour against the stored 0.020.

What I established for that group before changing the test:

* The stored value is not an optimum. It is the point where the optimiser's
  line search stopped; the package then keeps the previous parameters, and the
  EM meets its tolerance.
* The value r-oldrel-macos-arm64 reports is what the same optimiser step gives
  when it completes. I reproduced it on my machine by keeping that step's
  result. It has the higher likelihood (17.8 against 14.1).
* Which of the two a platform reaches turns on a single rounding step:
  perturbing the starting values by one ulp changed where the fit ended in 44
  of 100 runs, in 19 of them without convergence, where the rule keeps all of
  the group's trials.
* Both fits keep the same trials: the same 2 of the group's 60 are dropped and
  no keep decision differs.

So a fit at the value that flavour reports screens the group like the stored
one, and the test was comparing a quantity that is not stable across
platforms. For this rule the test now compares, on every platform, the group
bookkeeping, the bounds of the uniform component and the keep decisions, and
allows 2 of the groups to differ in whether the fit converges or in a keep
decision. The comparison of the fitted parameters runs where `skip_on_cran()`
allows it. No function's result changed for this fix.

## R CMD check results

0 errors | 0 warnings | 0 notes on win-builder (R-devel, R-release and
R-oldrelease) and on GitHub Actions (five platforms, listed below).

On the local machine described below the check gave 1 note. It reads
"Found the following (possibly) invalid URLs" for
`https://orcid.org/0000-0002-5055-9764` (from `man/rtprep-package.Rd`) and
"Found the following (possibly) invalid ORCID iDs" for the same iD (from
`DESCRIPTION` and `inst/CITATION`). That machine reaches the internet only
through a proxy, which answered the lookup with "CONNECT tunnel failed,
response 403"; the iD is correct and its check digit is valid, and neither
win-builder nor GitHub Actions reported it.

## Test environments

* local macOS 27.2.1, R 4.6.1 (2026-06-24), aarch64-apple-darwin23:
  `R CMD check --as-cran` on the built tarball, 1 note as above. The tests ran
  under CRAN conditions: 4758 passed, 0 failed, 37 skipped, in 32 s.
  With the suggested packages made unloadable (`NOT_CRAN=true`), the tests
  gave 4740 passed, 0 failed, 72 skipped, 0 errors, so every test that needs
  one of them is guarded.
* win-builder: R-devel (2026-12-15 r91103 ucrt), R 4.6.2 (2026-10-29 ucrt)
  and R 4.5.3 (2026-03-11 ucrt). Status OK on each.
* GitHub Actions on the release pull request, with `NOT_CRAN=true`:
  ubuntu-latest with R-devel (2026-12-14 r91092), R 4.6.2 and R 4.5.3;
  macos-latest and windows-latest with R 4.6.2. Status OK on each: 0 errors,
  0 warnings, 0 notes, and the spelling test reports no word.
* R 4.5 on macOS arm64, the flavour that failed: not available to me.

## Reverse dependencies

None: the CRAN package page for rtprep lists no reverse dependencies (read
2026-12-14).

## Notes for the reviewers

* Tests that compare live against `bmm`, `trimr` and `rtdists`, the
  tolerance-based parameter-recovery tests, and the comparison of the
  ex-Gaussian mixture's fitted parameters are skipped on CRAN
  (`skip_on_cran()`); they run in the package's continuous integration.
* The new methods for `tidy()`, `glance()` and `report::report()` are
  registered with `@exportS3Method` on generics from packages in `Suggests`;
  they are not used unless that package is loaded.
