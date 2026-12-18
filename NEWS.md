# writR 2.2.2

* `corr_matrix()` no longer stops when one pair of variables has fewer than
  four rows with both values present, or a variable with a single value in
  them: that pair is left out of the table with a warning that names it, and
  the other pairs are estimated as before with pairwise deletion. It stops
  only when no pair has a correlation.
* `corr_test()` says which two variables have too few complete rows, and how
  many they have.
* A numeric variable with infinite values (`Inf` or `-Inf`) now gets an error
  that names it and its rows, instead of "missing value where TRUE/FALSE
  needed". This covers `desc_table()` and `check_assumptions()` too.
* Blank group labels (`""` or spaces) count as missing values, as `NA` does,
  instead of forming an empty group that broke `pairwise_test()`,
  `pairs_two_sample()` and the text of their results. Blank subject ids in
  `aov_r()` are treated the same way.
* A group whose values of the response are all missing is no longer dropped
  silently: a warning names it.
* `aov_r()`, `linear_reg()` and `mixed_reg()` name the factor left with a
  single level in the rows with complete data, instead of passing on the
  modelling package's message about contrasts.
* `contingency(paired = TRUE)` explains that `x` and `y` must be the same
  variable measured twice (one row per subject) when they share no categories,
  says so when no subject changed category, and keeps Bowker's test finite
  when a pair of off-diagonal cells is empty.
* `results_text()` copes with missing p values.
* New tests run every main function on messy data (missing, infinite, blank,
  constant and one-group values) so these cases stay covered.

# writR 2.2.1

The functions that share an argument now share its default.

* `test_many()` and `table_one()` adjust the p values with Holm's method by
  default (`p.adjust.method = "holm"`), as `corr_matrix()`,
  `pairs_two_sample()`, `pairwise_test()` and `aov_pairs()` already did. Use
  `p.adjust.method = "none"` for the unadjusted p values of earlier versions.
* `nboot` defaults to `1000` everywhere. `k_sample()` used `100` and
  `corr_test()` and `corr_matrix()` used `599`, so their bootstrap intervals
  are now more stable from run to run.

# writR 2.2.0

Every function now behaves the same way where they overlap.

## Arguments

* Every function that takes column names accepts `character.only`:
  `linear_reg()`, `nonlinear_reg()`, `mixed_reg()`, `corr_matrix()`,
  `desc_table()`, `test_many()` and `table_one()` warned that it was unknown,
  and `test_many()` and `table_one()` failed with it.
* `nboot` is checked by `two_sample()`, `one_sample()` and `k_sample()` too,
  as by `corr_test()`.
* `test_many()`, `table_one()` and `autest()` report a misspelled argument
  under their own name, not under the test they pass it to, and
  `test_many()` checks `paired` and `conf.level` before running any test.
* `table_one()` and `desc_table()` take the full names of the families
  (`type = "nonparametric"`), as the tests do. `desc_table()` gains `lang`.

## Edge cases

* A response with a single value stops every test with the same message
  ("The response \"y\" has a single value, so there is nothing to test.")
  instead of returning a test without a p value, an infinite statistic or an
  unclear error. `test_many()` and `table_one()` leave such a variable out,
  with the reason, and so a column of numbers stored as text, which they
  compared as categories before.
* An effect size at its bound (a correlation of -1 or 1, a rank-biserial
  correlation of -1 or 1) has its interval reported as not estimable, with
  a message, for every test, not only for rank-based tests.

## Results

* `check_assumptions()` of a `test_many()` or `table_one()` result returns
  the checks of every variable in one table. For pairwise comparisons and
  descriptive tables it says why there are none.
* `plot()` of a table of tests (`test_many()`, `table_one()`, pairwise
  comparisons) says how to draw one of its tests, instead of failing with a
  base graphics error or drawing a meaningless scatterplot matrix.
* `report_table()` of a `table_one()` table returns it, and stops when asked
  for another language. `results_text()`, `methods_text()` and
  `report_table()` of a `desc_table()` say it has no tests.
* `pairs_two_sample()`, `pairwise_test()` and `test_many()` report the rows
  left out for missing values, in `print()` and in `methods_text()`, as the
  single tests do.
* In Spanish, `compare_models()` names its models "Modelo 1", "Modelo 2", and
  the effect size column of `aov_pairs()` in `report_table()` is translated.

# writR 2.1.2

More follow-ups from the same study (#8).

* `corr_test()`, `two_sample()`, `k_sample()` and every other function that
  takes the names of columns now also take a variable that holds them, as
  `linear_reg()` and `test_many()` already did: with `v <- "b"`,
  `corr_test(d, a, v)` uses column `b`. This makes loops over variables
  work without `do.call()`. A missing column is reported for the argument
  that names it (`y`), not as "`x and y`".
* Rank-based tests where every non-zero difference goes the same way (a
  rank-biserial correlation of -1 or 1) print `V = 0` instead of
  `ln(V) = -Inf`, report the confidence interval as not estimable
  (`95% CI not estimable`, `IC 95% no estimable`) instead of a zero-width
  interval, with a message, and `results_text()` of a paired test says so
  in words ("All 17 subjects whose value changed increased; the other 3 did
  not change.").

# writR 2.1.1

Follow-ups to #5 (#8).

* `table_one()` now lists the variables it leaves out, with the reason, in
  its own `attr(, "info")$dropped`, as `test_many()` does, and
  `methods_text()` of both says which variables were left out and why
  ("z was not compared because it had no values in level B of g."), in
  English or Spanish.
* `report_table()` heads the confidence interval column with its level
  (`95% CI`, `90% CI`; `IC 95%` in Spanish), as `table_one(ci = TRUE)` does,
  for every result with a confidence interval.
* `?results_text` and `?test_many` show how to get the text of one variable
  of a `test_many()` table with its adjusted p value
  (`results_text(tm[variable == "y1"])`) and how it differs from the single
  test in `attr(tm, "results")`.

# writR 2.1.0

Fixes and suggestions from using `table_one()`, `test_many()` and
`corr_matrix()` in a paper (#5).

## New features

* Spanish output: `results_text()`, `methods_text()`, `table_one()`,
  `report_table()` and `write_report()` take `lang = "es"`, or
  `options(writR.lang = "es")` once, and write the sentences, the methods
  paragraph, the names of the tests and effect sizes, the descriptive
  statistics (`M`, `DE`, `Mdn`, `RIC`), the confidence intervals (`IC 95%`)
  and the table headers in Spanish. See `?"writR-lang"`.
* `table_one()` and `test_many()` gain `consistent = TRUE`, which uses one
  family of tests for every numeric variable (rank-based for all when any one
  fails its checks, parametric otherwise), so a table no longer mixes means
  and medians. The checks are kept with each result and the methods
  paragraph explains the choice.
* `table_one()` heads the p column with the adjustment (`p (Holm)`), as
  `report_table()` does, and gains `ci = TRUE` to add the confidence interval
  of each effect size.
* `options(writR.math = "unicode")` makes `markdown = TRUE` write Markdown
  italics with Unicode symbols (`*r*`, `ln(*W*)`) instead of LaTeX, which needs
  no MathJax and survives copying into a word processor.

## Bug fixes

* `results_text()` took the direction of a difference from the medians, and
  named the first group as higher when they tied. The sign of the effect size
  now decides when the centres tie, for independent, paired and one-sample
  designs.
* `methods_text()` of `table_one()` and `test_many()` now uses the labels of
  `options(writR.labels = ...)`.
* `methods_text()` of `table_one()` and `test_many()` no longer says that the
  tests were chosen from the checks when `type` was set: it says which tests
  were set before the analysis. "Expected cell counts were checked" now agrees
  in number.
* A subset of a `test_many()` table made with `[` prints as a `data.table`
  instead of failing, and `results_text()` and `methods_text()` explain that
  it has lost its tests.
* `table_one()` and `test_many()` no longer stop with a misleading error when a
  variable has no values in one group: the variable is left out with a message
  that names it and gives the reason (also in `attr(, "info")$dropped` of
  either result), and the rest of the table is built.

# writR 2.0.0

A rewrite of the package. Every test now returns the same kind of result,
checks its assumptions, reports an effect size with a two-sided confidence
interval and can be printed, plotted, tabulated, written as text and
described in a methods paragraph.

## New features

* For students and anyone new to R: `read_data()` reads Excel, csv, text,
  SPSS, Stata and SAS files in one call. It finds the separator, reads
  decimal commas, treats the usual marks (`""`, `"NA"`, `"-"`) and codes
  given in `na` (such as `999`) as missing, makes the column names easy to
  type while keeping the originals as labels for the text and tables, and
  says what it changed and what looks odd (a value such as 999 far from the
  rest, a column of numbers stored as text). The article "From a
  spreadsheet to your thesis" goes from installing R to a Word document.
* Clearer errors for the usual slips: a column of numbers stored as text
  points to `read_data()`; group and value columns given the other way
  round are reported as swapped, with the call to write; a formula such as
  `y ~ group` gets the call with the two columns; columns written as
  `data$col` or `data[["col"]]` are accepted; and `read_data(file.csv)`
  without quotes asks for them.
* `desc_table()`, `table_one()` and `test_many()` leave identifiers (a text
  column, or a column named `id`, with a different value in each row) out
  of their default columns, and say so.
* `autest()` chooses the test from the data: one-sample, two-sample, k-sample
  or contingency, parametric or rank-based, from the assumption checks.
  `check_assumptions()` runs the checks on their own, and
  `check_assumptions(result)` shows the full checks that any result kept
  (for a model, those behind the one-line summary of `print()`).
* Correlations: `corr_test()` (Pearson, Spearman, Kendall and the percentage
  bend correlation, each with its confidence interval) and `corr_matrix()`
  (every pair, with adjusted p values and a heat map).
* Equivalence tests: `equivalence_test()` runs two one-sided tests (TOST) for
  independent, paired and one-sample designs, with bounds in raw units or in
  standard deviations.
* Tables for papers: `desc_table()` (descriptives by group), `table_one()`
  (the first table of a clinical paper, with a test per variable),
  `test_many()` (the same comparison for many outcomes, with one correction
  for multiplicity) and `report_table()` (any result as a table).
* From data to paper: `results_text()` writes the sentence of the results
  section for any result (direction, descriptive statistics of each group
  and the test in APA style), `methods_text()` writes the statistical
  analysis paragraph of one result or of a list of them (the checks behind
  an automatic choice, the test, the effect size, the correction for
  multiplicity, the rows left out for missing values and the software), with
  the references of each, and `write_report()` puts the methods, results,
  tables, figures and references of several analyses in one Word, HTML or
  Markdown document. Variable names can be replaced by labels, given in the
  call or once with `options(writR.labels = ...)`.
* `aov_pairs()` follows a factorial ANOVA with the comparison of every pair of
  levels of a factor, overall or within each level of the others (simple
  effects), on the estimated marginal means of the model (emmeans), with the
  mean difference, its confidence interval and adjusted p values.
* Regression and model-based inference, in their own section of the
  reference and their own article:
  - `linear_reg()` fits simple, multiple and polynomial regressions or any
    model formula (interactions, transformations, splines), with one row per
    coefficient (b, its confidence interval and t test, and the standardized
    coefficient), the model F test, R squared, adjusted R squared, AIC and
    BIC. It checks the normality of the residuals, constant variance
    (studentized Breusch-Pagan), multicollinearity (generalized variance
    inflation factors) and influential rows (Cook's distance), and with
    `type = "auto"` switches to HC3 heteroscedasticity-consistent standard
    errors when the variance is not constant.
  - `mixed_reg()` fits linear mixed models for grouped and repeated data
    (lme4): random intercepts, or intercepts and slopes, for one or more
    grouping columns, or any lme4 formula (nested, crossed and uncorrelated
    random effects). Coefficients, terms and the whole model are tested with
    Satterthwaite or Kenward-Roger degrees of freedom (lmerTest, pbkrtest);
    it reports the marginal and conditional R squared, the ICC and the
    standard deviations and correlations of the random effects, and checks
    the normality of the residuals and random effects, constant variance,
    multicollinearity, boundary (singular) fits and convergence. Its plot
    shows the line of the fixed effects with the fitted line of each group.
  - `nonlinear_reg()` fits logistic, Gompertz, Michaelis-Menten, asymptotic,
    exponential and power curves with automatic starting values, or any
    curve given as a formula with its starting values, and reports each
    parameter with what it means.
  - `compare_models()` compares models of the same rows by AIC, BIC and
    Akaike weights (each model described by the terms of its formula, with
    the number of parameters that AIC counts), nested linear models with the extra sum-of-squares
    F test and nested mixed models with a likelihood-ratio test (refitting
    REML fits by maximum likelihood).
  - All four print, plot (the fitted line or curve with its confidence
    band, lines by group, or the coefficients), and go into
    `results_text()`, `methods_text()`, `lablr()`, `report_table()` and
    `write_report()`. None forms a matrix of size n by n: the linear and
    nonlinear models work from their QR decomposition and the mixed models
    from the sparse matrices of lme4, so a million rows take seconds (about
    20 for a mixed model with 20,000 groups).
* The package is spell-checked in British English (`Language: en-GB`, with
  the names and terms in `inst/WORDLIST`).
* `table_one()` shows the *n* of each group in its column headers and, with
  `overall = TRUE`, adds a column for the whole sample.
* Labels (from `labels` or `options(writR.labels = ...)`) are used in
  sentences, methods, `table_one()`, `report_table()`, the captions of
  `write_report()` and the axes of every figure. `var_labels()` collects the
  variable labels of data imported with haven and adds your own.
* `to_long()` turns repeated measures stored one column per time into one row
  per time, ready for the paired tests.
* Paired results are written as a change ("increased from pre to post"), and
  McNemar's test says which proportion changed and from what to what.
* A methods paragraph for several automatic tests states the assumption
  checks once, and says why a rank-based test was chosen when it was.
* `table_one()`, `test_many()`, `desc_table()` and `corr_matrix()` take
  column names with or without quotes, in `c()` or as a range (`age:bmi`).
* Every result says how many rows (or subjects, for repeated measures) were
  left out for missing values.
* `plot()` methods for every result: groups with every point, paired data
  with a line per subject, cell means of factorial designs, contingency
  tables, correlations, correlation matrices, equivalence tests and
  descriptives, in a steel-blue theme (`theme_writr()`, `writr_colors()`)
  that can be replaced with options.
* Robust tests on trimmed means for one sample (Tukey-McLaughlin), two
  samples (Yuen) and k samples (with `WRS2`), with robust effect sizes.
* Post-hoc tests matched to the omnibus test in `pairwise_test()`:
  Games-Howell, Dunn, paired t tests, Durbin-Conover and Wilcox's linear
  contrasts, written in closed form and checked against `PMCMRplus`.
* Simulated data for teaching: `simulate_groups()` and
  `simulate_correlation()` make data with a known truth and normal, skewed,
  heavy-tailed or contaminated errors. A new data set, `clinic`, is a
  simulated two-arm trial.
* `summary()` of a result shows the checks behind it; `as.data.frame()` turns
  it into one row.
* Misspelled arguments give a warning with the closest name, and errors for
  unknown columns or choices suggest the closest one. `type` accepts the full
  words `"parametric"`, `"nonparametric"` and `"robust"`.
* `options(writR.ascii = TRUE)` writes Greek letters as names, for pdfLaTeX
  and the `pdf()` device.
* A website with articles on choosing a test, each kind of design, tables,
  reporting in R Markdown and Quarto, teaching, a visual tour, a guide to
  the functions, an FAQ and a style guide for contributors.

## Breaking changes

* Results are `writR` objects (lists with the fields `y`, `x`, `statistic`,
  `df`, `df.error`, `p.value`, `method`, `alternative`, `estimate`,
  `conf.level`, `conf.low`, `conf.high`, `effectsize` and `n_obs`), and
  `lablr()` writes them as text. The `markdown` argument of the tests is gone;
  use `lablr(result, markdown = TRUE)`.
* `rm_anova()` and `k_sample()` take `sphericity = "auto"`, `"none"`, `"GG"` or
  `"HF"`. The old `is_spherical` and `adjust` arguments still work, with a
  deprecation warning.
* `pairwise_test()` and `pairs_two_sample()` adjust p values with Holm's
  method by default (Games-Howell needs no adjustment).
* `is_var.equal()` and `style.p()` are deprecated in favour of
  `is_var_equal()` and `style_p()`; `sphericity()` is deprecated in favour of
  `stats::mauchly.test()` and `check_assumptions()`.
* `PMCMRplus` moved to Suggests (it is used only in tests) and `glue` is no
  longer needed. R 4.1.0 or later is required.

## Documentation

* New article, "Validation against reference implementations", which
  recomputes 180 results of the package with base R, afex, emmeans,
  effectsize, WRS2, PMCMRplus, sandwich, lmtest and car at every website
  build and shows the differences.

## Bug fixes

* The repeated-measures ANOVA computes its sums of squares and the
  Greenhouse-Geisser and Huynh-Feldt epsilons exactly, and checks them
  against `afex` and `stats::mauchly.test()`.

# writR 1.0.1

* Last release of the first version of the package.
