## Submission

This is a new submission. writR checks the assumptions of common inferential
tests, runs the test that fits and reports it in the style of the American
Psychological Association: the sentence of the results section, effect sizes
with their confidence intervals, figures, tables for manuscripts and a
methods paragraph with references, alone or together in a Word, HTML or
Markdown report. It also has correlation, equivalence and post-hoc tests and
simulated data for teaching.

## Test environments

* Local: Ubuntu 24.04, R 4.3.3.
* GitHub Actions: Ubuntu (R devel, release and oldrel-1), macOS (R release)
  and Windows (R release and R 4.1).

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Notes for the reviewers

* `write_report()` writes only to the file the user names; its example writes
  to `tempdir()` and needs pandoc, so it is wrapped in `\donttest{}`.
* Examples, tests and vignettes reset every option they set.

## Reverse dependencies

None: the package is not yet on CRAN.
