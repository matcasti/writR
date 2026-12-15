## Resubmission

This is a resubmission. In this version I have:

* Changed the links in README.md to the contributing guide and the code of
  conduct, which are not part of the package, into full URLs on GitHub.

## Submission

This is a new submission. writR checks the assumptions of common inferential
tests, runs the test that fits and reports it in the style of the American
Psychological Association: the sentence of the results section, effect sizes
with their confidence intervals, figures, tables for manuscripts and a
methods paragraph with references, alone or together in a Word, HTML or
Markdown report. It also has correlation, equivalence and post-hoc tests,
linear, mixed and nonlinear regression, a reader for spreadsheet and
statistical software files, and simulated data for teaching.

## Test environments

* Local: Ubuntu 24.04, R 4.3.3.
* GitHub Actions: Ubuntu (R-devel 2026-12-13 r91077, R 4.6.2 and R 4.5.3),
  macOS (R 4.6.2) and Windows (R 4.6.2 and R 4.2.3).
* GitHub Actions, with the CRAN incoming checks (remote ones included) and
  `urlchecker::url_check()`: Ubuntu, R 4.6.2.

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Notes for the reviewers

* `write_report()` writes only to the file the user names; its example writes
  to `tempdir()` and needs pandoc, so it is wrapped in `\donttest{}`.
* Examples, tests and vignettes reset every option they set, and write
  only to `tempdir()`.
* `read_data()` uses readxl and haven, in Suggests, only for Excel, SPSS,
  Stata and SAS files, and says how to install them when they are missing;
  tests that need them are skipped without them.
* The example files in `inst/extdata` are simulated data made for the
  package.

## Reverse dependencies

None: the package is not yet on CRAN.
