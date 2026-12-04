## Patch release

This is rtprep 0.1.1. It fixes the test failure that rtprep 0.1.0 shows on
r-oldrel-macos-arm64, and two bugs.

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
platforms.

What changed: for this rule the test now compares, on every platform, the
group bookkeeping, the bounds of the uniform component and the keep decisions.
Up to 2 of the groups may differ from the stored result in whether the fit
converges or in a keep decision; before, the allowance was 2 groups for
convergence and 0.5 % of all keep decisions. The comparison of the fitted
parameters runs where `skip_on_cran()` allows it.
The rules that involve no numerical optimiser are still compared exactly
everywhere. No function's result changed for this fix.

## Other changes

* `check_guessing()` counted a trial with a missing response as an error. Such
  trials are now left out of the test.
* `r_contaminated()` could return negative response times when `st0` was
  larger than twice the non-decision time. It now stops with an error.
* `?rule_mixture` now says that the ex-Gaussian parameters reported for a
  group can be the point where the optimisation stopped and can differ between
  platforms.

## R CMD check results

0 errors | 0 warnings | 0 notes

## Test environments

* local macOS 27.2.1, R 4.6.1 (2026-06-24), aarch64-apple-darwin23:
  0 errors, 0 warnings, 0 notes.
* win-builder R-devel (2026-11-17 r90926 ucrt): Status OK.
* win-builder R-release, R 4.6.2 (2026-10-29 ucrt): Status OK.
* win-builder R-oldrelease, R 4.5.3 (2026-03-11 ucrt): Status OK.
* GitHub Actions: ubuntu-latest (devel, release, oldrel-1), macos-latest
  (release), windows-latest (release): passed.
* R 4.5 on macOS arm64, the flavour that failed: not available to me. The
  tests pass under R 4.5.3 on Windows.

## Notes for the reviewers

* Tests that compare live against `bmm`, `trimr` and `rtdists`, the
  tolerance-based parameter-recovery tests, and now the comparison of the
  ex-Gaussian mixture's fitted parameters are skipped on CRAN
  (`skip_on_cran()`); they run in the package's continuous integration.
