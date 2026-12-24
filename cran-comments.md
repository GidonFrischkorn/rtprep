## Release

This is rtprep 0.3.0, a minor release that follows 0.2.0 (published
2026-12-16). It adds features and fixes defects in what 0.2.0 reports and
returns. `NEWS.md` lists what is new, what users may notice and what is fixed.

New in 0.3.0: `rt_trim()`, which goes from a data frame of trials to trimmed
cell summaries in one call; `accuracy_by_rt()`, accuracy in response time bins;
`screen_score()`, which scores a screen against known truth; a
`"fast_guess"` process for `r_contaminated()`; and drift and start-point
variability (`sv`, `szr`) for its diffusion generator. Every new argument
defaults to the 0.2.0 behaviour. No exported function was removed or renamed,
and `Imports` is unchanged.

Compared with 0.2.0, on 317 seeded calls recorded with 0.2.0 and repeated with
this version, no screening rule keeps different trials or returns a different
probability. What
differs is text and structure: the generated report paragraphs for a count of
1, for `rule_recursive("hybrid")` and for the ex-Gaussian mixture, the
reference list, some error and warning messages, and the fits table of the
ex-Gaussian mixture, which gains a column. `NEWS.md` lists every call whose
output differs from 0.2.0.

## R CMD check results

0 errors | 0 warnings | 1 note on the local machine described below.

The note reads "Found the following (possibly) invalid URLs" for
`https://orcid.org/0000-0002-5055-9764` (from `man/rtprep-package.Rd`) and
"Found the following (possibly) invalid ORCID iDs" for the same iD (from
`DESCRIPTION` and `inst/CITATION`). That machine reaches the internet only
through a proxy, which answered the lookup with "CONNECT tunnel failed,
response 403"; the iD is correct and its check digit is valid.

[TO FILL BEFORE SUBMISSION: the result of win-builder with R-devel, R-release
and R-oldrelease, from the logs win-builder returns for the submitted
version.]

## Test environments

* local macOS 27.2.1, R 4.6.1 (2026-06-24), aarch64-apple-darwin23:
  `R CMD check --as-cran` on the built tarball, 1 note as above, 0 errors and
  0 warnings. The same check with `_R_CHECK_DEPENDS_ONLY_=true` gave the same
  result. The tests inside the check ran under CRAN conditions: 5753 passed,
  0 failed, 30 skipped (all "On CRAN"), in 49 s.
* local, the full test suite on the installed build, `NOT_CRAN` unset in the
  test process: 5775 passed, 0 failed, 33 skipped (all "On CRAN"; three of them
  are in a test of the source tree that the tarball leaves out).
* local, with `NOT_CRAN=true`, `trimr` 1.1.1 and `bmm` 1.4.2 installed: 6852
  passed, 0 failed, 0 skipped.
* local, with the suggested packages made unloadable: `NOT_CRAN=true` gave
  5602 passed, 0 failed, 91 skipped, and CRAN conditions gave 5550 passed,
  0 failed, 98 skipped, so every test that needs one of them is guarded.
* [TO FILL BEFORE SUBMISSION: GitHub Actions on the release pull request, the
  five legs of `R-CMD-check` (ubuntu-latest with R-devel, release and oldrel;
  macos-latest and windows-latest with release), with the R version of each
  and the status.]
* R 4.5 on macOS arm64, the flavour that failed for 0.1.0: not available to me.

## Reverse dependencies

None: the CRAN package page for rtprep lists no reverse dependencies (read
2026-12-24).

## Notes for the reviewers

* Tests that compare live against `bmm`, `trimr`, `rtdists` and `lme4`, the
  tolerance-based parameter-recovery test, the comparisons of optimiser-fitted
  values and the run-time budget of the engine are skipped on CRAN
  (`skip_on_cran()`); they run in the package's continuous integration. The
  new `rt_trim()` is compared with `trimr` in the same way.
* The methods for `tidy()`, `glance()` and `report::report()` are registered
  with `@exportS3Method` on generics from packages in `Suggests`; they are not
  used unless that package is loaded. 0.3.0 adds no method of this kind. Its
  new methods, `print()`, `plot()` and `report_screening()` for the result of
  `rt_trim()` and a default method of `report_screening()`, are on generics of
  this package or of base R.
