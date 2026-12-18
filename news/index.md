# Changelog

## writR 2.2.2

- [`corr_matrix()`](https://matcasti.github.io/writR/reference/corr_matrix.md)
  no longer stops when one pair of variables has fewer than four rows
  with both values present, or a variable with a single value in them:
  that pair is left out of the table with a warning that names it, and
  the other pairs are estimated as before with pairwise deletion. It
  stops only when no pair has a correlation.
- [`corr_test()`](https://matcasti.github.io/writR/reference/corr_test.md)
  says which two variables have too few complete rows, and how many they
  have.
- A numeric variable with infinite values (`Inf` or `-Inf`) now gets an
  error that names it and its rows, instead of “missing value where
  TRUE/FALSE needed”. This covers
  [`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md)
  and
  [`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md)
  too.
- Blank group labels (`""` or spaces) count as missing values, as `NA`
  does, instead of forming an empty group that broke
  [`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md),
  [`pairs_two_sample()`](https://matcasti.github.io/writR/reference/pairs_two_sample.md)
  and the text of their results. Blank subject ids in
  [`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md) are
  treated the same way.
- A group whose values of the response are all missing is no longer
  dropped silently: a warning names it.
- [`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md),
  [`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md)
  and
  [`mixed_reg()`](https://matcasti.github.io/writR/reference/mixed_reg.md)
  name the factor left with a single level in the rows with complete
  data, instead of passing on the modelling package’s message about
  contrasts.
- `contingency(paired = TRUE)` explains that `x` and `y` must be the
  same variable measured twice (one row per subject) when they share no
  categories, says so when no subject changed category, and keeps
  Bowker’s test finite when a pair of off-diagonal cells is empty.
- [`results_text()`](https://matcasti.github.io/writR/reference/results_text.md)
  copes with missing p values.
- New tests run every main function on messy data (missing, infinite,
  blank, constant and one-group values) so these cases stay covered.

## writR 2.2.1

The functions that share an argument now share its default.

- [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  and
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  adjust the p values with Holm’s method by default
  (`p.adjust.method = "holm"`), as
  [`corr_matrix()`](https://matcasti.github.io/writR/reference/corr_matrix.md),
  [`pairs_two_sample()`](https://matcasti.github.io/writR/reference/pairs_two_sample.md),
  [`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md)
  and
  [`aov_pairs()`](https://matcasti.github.io/writR/reference/aov_pairs.md)
  already did. Use `p.adjust.method = "none"` for the unadjusted p
  values of earlier versions.
- `nboot` defaults to `1000` everywhere.
  [`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
  used `100` and
  [`corr_test()`](https://matcasti.github.io/writR/reference/corr_test.md)
  and
  [`corr_matrix()`](https://matcasti.github.io/writR/reference/corr_matrix.md)
  used `599`, so their bootstrap intervals are now more stable from run
  to run.

## writR 2.2.0

Every function now behaves the same way where they overlap.

### Arguments

- Every function that takes column names accepts `character.only`:
  [`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md),
  [`nonlinear_reg()`](https://matcasti.github.io/writR/reference/nonlinear_reg.md),
  [`mixed_reg()`](https://matcasti.github.io/writR/reference/mixed_reg.md),
  [`corr_matrix()`](https://matcasti.github.io/writR/reference/corr_matrix.md),
  [`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md),
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  and
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  warned that it was unknown, and
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  and
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  failed with it.
- `nboot` is checked by
  [`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md),
  [`one_sample()`](https://matcasti.github.io/writR/reference/one_sample.md)
  and
  [`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
  too, as by
  [`corr_test()`](https://matcasti.github.io/writR/reference/corr_test.md).
- [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md),
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  and [`autest()`](https://matcasti.github.io/writR/reference/autest.md)
  report a misspelled argument under their own name, not under the test
  they pass it to, and
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  checks `paired` and `conf.level` before running any test.
- [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  and
  [`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md)
  take the full names of the families (`type = "nonparametric"`), as the
  tests do.
  [`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md)
  gains `lang`.

### Edge cases

- A response with a single value stops every test with the same message
  (“The response "y" has a single value, so there is nothing to test.”)
  instead of returning a test without a p value, an infinite statistic
  or an unclear error.
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  and
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  leave such a variable out, with the reason, and so a column of numbers
  stored as text, which they compared as categories before.
- An effect size at its bound (a correlation of -1 or 1, a rank-biserial
  correlation of -1 or 1) has its interval reported as not estimable,
  with a message, for every test, not only for rank-based tests.

### Results

- [`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md)
  of a
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  or
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  result returns the checks of every variable in one table. For pairwise
  comparisons and descriptive tables it says why there are none.
- [`plot()`](https://rdrr.io/r/graphics/plot.default.html) of a table of
  tests
  ([`test_many()`](https://matcasti.github.io/writR/reference/test_many.md),
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md),
  pairwise comparisons) says how to draw one of its tests, instead of
  failing with a base graphics error or drawing a meaningless
  scatterplot matrix.
- [`report_table()`](https://matcasti.github.io/writR/reference/report_table.md)
  of a
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  table returns it, and stops when asked for another language.
  [`results_text()`](https://matcasti.github.io/writR/reference/results_text.md),
  [`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
  and
  [`report_table()`](https://matcasti.github.io/writR/reference/report_table.md)
  of a
  [`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md)
  say it has no tests.
- [`pairs_two_sample()`](https://matcasti.github.io/writR/reference/pairs_two_sample.md),
  [`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md)
  and
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  report the rows left out for missing values, in
  [`print()`](https://rdrr.io/r/base/print.html) and in
  [`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md),
  as the single tests do.
- In Spanish,
  [`compare_models()`](https://matcasti.github.io/writR/reference/compare_models.md)
  names its models “Modelo 1”, “Modelo 2”, and the effect size column of
  [`aov_pairs()`](https://matcasti.github.io/writR/reference/aov_pairs.md)
  in
  [`report_table()`](https://matcasti.github.io/writR/reference/report_table.md)
  is translated.

## writR 2.1.2

More follow-ups from the same study
([\#8](https://github.com/matcasti/writR/issues/8)).

- [`corr_test()`](https://matcasti.github.io/writR/reference/corr_test.md),
  [`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md),
  [`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
  and every other function that takes the names of columns now also take
  a variable that holds them, as
  [`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md)
  and
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  already did: with `v <- "b"`, `corr_test(d, a, v)` uses column `b`.
  This makes loops over variables work without
  [`do.call()`](https://rdrr.io/r/base/do.call.html). A missing column
  is reported for the argument that names it (`y`), not as “`x and y`”.
- Rank-based tests where every non-zero difference goes the same way (a
  rank-biserial correlation of -1 or 1) print `V = 0` instead of
  `ln(V) = -Inf`, report the confidence interval as not estimable
  (`95% CI not estimable`, `IC 95% no estimable`) instead of a
  zero-width interval, with a message, and
  [`results_text()`](https://matcasti.github.io/writR/reference/results_text.md)
  of a paired test says so in words (“All 17 subjects whose value
  changed increased; the other 3 did not change.”).

## writR 2.1.1

Follow-ups to [\#5](https://github.com/matcasti/writR/issues/5)
([\#8](https://github.com/matcasti/writR/issues/8)).

- [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  now lists the variables it leaves out, with the reason, in its own
  `attr(, "info")$dropped`, as
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  does, and
  [`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
  of both says which variables were left out and why (“z was not
  compared because it had no values in level B of g.”), in English or
  Spanish.
- [`report_table()`](https://matcasti.github.io/writR/reference/report_table.md)
  heads the confidence interval column with its level (`95% CI`,
  `90% CI`; `IC 95%` in Spanish), as `table_one(ci = TRUE)` does, for
  every result with a confidence interval.
- [`?results_text`](https://matcasti.github.io/writR/reference/results_text.md)
  and
  [`?test_many`](https://matcasti.github.io/writR/reference/test_many.md)
  show how to get the text of one variable of a
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  table with its adjusted p value (`results_text(tm[variable == "y1"])`)
  and how it differs from the single test in `attr(tm, "results")`.

## writR 2.1.0

Fixes and suggestions from using
[`table_one()`](https://matcasti.github.io/writR/reference/table_one.md),
[`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
and
[`corr_matrix()`](https://matcasti.github.io/writR/reference/corr_matrix.md)
in a paper ([\#5](https://github.com/matcasti/writR/issues/5)).

### New features

- Spanish output:
  [`results_text()`](https://matcasti.github.io/writR/reference/results_text.md),
  [`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md),
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md),
  [`report_table()`](https://matcasti.github.io/writR/reference/report_table.md)
  and
  [`write_report()`](https://matcasti.github.io/writR/reference/write_report.md)
  take `lang = "es"`, or `options(writR.lang = "es")` once, and write
  the sentences, the methods paragraph, the names of the tests and
  effect sizes, the descriptive statistics (`M`, `DE`, `Mdn`, `RIC`),
  the confidence intervals (`IC 95%`) and the table headers in Spanish.
  See
  [`?"writR-lang"`](https://matcasti.github.io/writR/reference/writR-lang.md).
- [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  and
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  gain `consistent = TRUE`, which uses one family of tests for every
  numeric variable (rank-based for all when any one fails its checks,
  parametric otherwise), so a table no longer mixes means and medians.
  The checks are kept with each result and the methods paragraph
  explains the choice.
- [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  heads the p column with the adjustment (`p (Holm)`), as
  [`report_table()`](https://matcasti.github.io/writR/reference/report_table.md)
  does, and gains `ci = TRUE` to add the confidence interval of each
  effect size.
- `options(writR.math = "unicode")` makes `markdown = TRUE` write
  Markdown italics with Unicode symbols (`*r*`, `ln(*W*)`) instead of
  LaTeX, which needs no MathJax and survives copying into a word
  processor.

### Bug fixes

- [`results_text()`](https://matcasti.github.io/writR/reference/results_text.md)
  took the direction of a difference from the medians, and named the
  first group as higher when they tied. The sign of the effect size now
  decides when the centres tie, for independent, paired and one-sample
  designs.
- [`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
  of
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  and
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  now uses the labels of `options(writR.labels = ...)`.
- [`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
  of
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  and
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  no longer says that the tests were chosen from the checks when `type`
  was set: it says which tests were set before the analysis. “Expected
  cell counts were checked” now agrees in number.
- A subset of a
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  table made with `[` prints as a `data.table` instead of failing, and
  [`results_text()`](https://matcasti.github.io/writR/reference/results_text.md)
  and
  [`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
  explain that it has lost its tests.
- [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  and
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  no longer stop with a misleading error when a variable has no values
  in one group: the variable is left out with a message that names it
  and gives the reason (also in `attr(, "info")$dropped` of either
  result), and the rest of the table is built.

## writR 2.0.0

A rewrite of the package. Every test now returns the same kind of
result, checks its assumptions, reports an effect size with a two-sided
confidence interval and can be printed, plotted, tabulated, written as
text and described in a methods paragraph.

### New features

- For students and anyone new to R:
  [`read_data()`](https://matcasti.github.io/writR/reference/read_data.md)
  reads Excel, csv, text, SPSS, Stata and SAS files in one call. It
  finds the separator, reads decimal commas, treats the usual marks
  (`""`, `"NA"`, `"-"`) and codes given in `na` (such as `999`) as
  missing, makes the column names easy to type while keeping the
  originals as labels for the text and tables, and says what it changed
  and what looks odd (a value such as 999 far from the rest, a column of
  numbers stored as text). The article “From a spreadsheet to your
  thesis” goes from installing R to a Word document.
- Clearer errors for the usual slips: a column of numbers stored as text
  points to
  [`read_data()`](https://matcasti.github.io/writR/reference/read_data.md);
  group and value columns given the other way round are reported as
  swapped, with the call to write; a formula such as `y ~ group` gets
  the call with the two columns; columns written as `data$col` or
  `data[["col"]]` are accepted; and `read_data(file.csv)` without quotes
  asks for them.
- [`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md),
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  and
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  leave identifiers (a text column, or a column named `id`, with a
  different value in each row) out of their default columns, and say so.
- [`autest()`](https://matcasti.github.io/writR/reference/autest.md)
  chooses the test from the data: one-sample, two-sample, k-sample or
  contingency, parametric or rank-based, from the assumption checks.
  [`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md)
  runs the checks on their own, and `check_assumptions(result)` shows
  the full checks that any result kept (for a model, those behind the
  one-line summary of [`print()`](https://rdrr.io/r/base/print.html)).
- Correlations:
  [`corr_test()`](https://matcasti.github.io/writR/reference/corr_test.md)
  (Pearson, Spearman, Kendall and the percentage bend correlation, each
  with its confidence interval) and
  [`corr_matrix()`](https://matcasti.github.io/writR/reference/corr_matrix.md)
  (every pair, with adjusted p values and a heat map).
- Equivalence tests:
  [`equivalence_test()`](https://matcasti.github.io/writR/reference/equivalence_test.md)
  runs two one-sided tests (TOST) for independent, paired and one-sample
  designs, with bounds in raw units or in standard deviations.
- Tables for papers:
  [`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md)
  (descriptives by group),
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  (the first table of a clinical paper, with a test per variable),
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  (the same comparison for many outcomes, with one correction for
  multiplicity) and
  [`report_table()`](https://matcasti.github.io/writR/reference/report_table.md)
  (any result as a table).
- From data to paper:
  [`results_text()`](https://matcasti.github.io/writR/reference/results_text.md)
  writes the sentence of the results section for any result (direction,
  descriptive statistics of each group and the test in APA style),
  [`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
  writes the statistical analysis paragraph of one result or of a list
  of them (the checks behind an automatic choice, the test, the effect
  size, the correction for multiplicity, the rows left out for missing
  values and the software), with the references of each, and
  [`write_report()`](https://matcasti.github.io/writR/reference/write_report.md)
  puts the methods, results, tables, figures and references of several
  analyses in one Word, HTML or Markdown document. Variable names can be
  replaced by labels, given in the call or once with
  `options(writR.labels = ...)`.
- [`aov_pairs()`](https://matcasti.github.io/writR/reference/aov_pairs.md)
  follows a factorial ANOVA with the comparison of every pair of levels
  of a factor, overall or within each level of the others (simple
  effects), on the estimated marginal means of the model (emmeans), with
  the mean difference, its confidence interval and adjusted p values.
- Regression and model-based inference, in their own section of the
  reference and their own article:
  - [`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md)
    fits simple, multiple and polynomial regressions or any model
    formula (interactions, transformations, splines), with one row per
    coefficient (b, its confidence interval and t test, and the
    standardized coefficient), the model F test, R squared, adjusted R
    squared, AIC and BIC. It checks the normality of the residuals,
    constant variance (studentized Breusch-Pagan), multicollinearity
    (generalized variance inflation factors) and influential rows
    (Cook’s distance), and with `type = "auto"` switches to HC3
    heteroscedasticity-consistent standard errors when the variance is
    not constant.
  - [`mixed_reg()`](https://matcasti.github.io/writR/reference/mixed_reg.md)
    fits linear mixed models for grouped and repeated data (lme4):
    random intercepts, or intercepts and slopes, for one or more
    grouping columns, or any lme4 formula (nested, crossed and
    uncorrelated random effects). Coefficients, terms and the whole
    model are tested with Satterthwaite or Kenward-Roger degrees of
    freedom (lmerTest, pbkrtest); it reports the marginal and
    conditional R squared, the ICC and the standard deviations and
    correlations of the random effects, and checks the normality of the
    residuals and random effects, constant variance, multicollinearity,
    boundary (singular) fits and convergence. Its plot shows the line of
    the fixed effects with the fitted line of each group.
  - [`nonlinear_reg()`](https://matcasti.github.io/writR/reference/nonlinear_reg.md)
    fits logistic, Gompertz, Michaelis-Menten, asymptotic, exponential
    and power curves with automatic starting values, or any curve given
    as a formula with its starting values, and reports each parameter
    with what it means.
  - [`compare_models()`](https://matcasti.github.io/writR/reference/compare_models.md)
    compares models of the same rows by AIC, BIC and Akaike weights
    (each model described by the terms of its formula, with the number
    of parameters that AIC counts), nested linear models with the extra
    sum-of-squares F test and nested mixed models with a
    likelihood-ratio test (refitting REML fits by maximum likelihood).
  - All four print, plot (the fitted line or curve with its confidence
    band, lines by group, or the coefficients), and go into
    [`results_text()`](https://matcasti.github.io/writR/reference/results_text.md),
    [`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md),
    [`lablr()`](https://matcasti.github.io/writR/reference/lablr.md),
    [`report_table()`](https://matcasti.github.io/writR/reference/report_table.md)
    and
    [`write_report()`](https://matcasti.github.io/writR/reference/write_report.md).
    None forms a matrix of size n by n: the linear and nonlinear models
    work from their QR decomposition and the mixed models from the
    sparse matrices of lme4, so a million rows take seconds (about 20
    for a mixed model with 20,000 groups).
- The package is spell-checked in British English (`Language: en-GB`,
  with the names and terms in `inst/WORDLIST`).
- [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  shows the *n* of each group in its column headers and, with
  `overall = TRUE`, adds a column for the whole sample.
- Labels (from `labels` or `options(writR.labels = ...)`) are used in
  sentences, methods,
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md),
  [`report_table()`](https://matcasti.github.io/writR/reference/report_table.md),
  the captions of
  [`write_report()`](https://matcasti.github.io/writR/reference/write_report.md)
  and the axes of every figure.
  [`var_labels()`](https://matcasti.github.io/writR/reference/var_labels.md)
  collects the variable labels of data imported with haven and adds your
  own.
- [`to_long()`](https://matcasti.github.io/writR/reference/to_long.md)
  turns repeated measures stored one column per time into one row per
  time, ready for the paired tests.
- Paired results are written as a change (“increased from pre to post”),
  and McNemar’s test says which proportion changed and from what to
  what.
- A methods paragraph for several automatic tests states the assumption
  checks once, and says why a rank-based test was chosen when it was.
- [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md),
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md),
  [`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md)
  and
  [`corr_matrix()`](https://matcasti.github.io/writR/reference/corr_matrix.md)
  take column names with or without quotes, in
  [`c()`](https://rdrr.io/r/base/c.html) or as a range (`age:bmi`).
- Every result says how many rows (or subjects, for repeated measures)
  were left out for missing values.
- [`plot()`](https://rdrr.io/r/graphics/plot.default.html) methods for
  every result: groups with every point, paired data with a line per
  subject, cell means of factorial designs, contingency tables,
  correlations, correlation matrices, equivalence tests and
  descriptives, in a steel-blue theme
  ([`theme_writr()`](https://matcasti.github.io/writR/reference/theme_writr.md),
  [`writr_colors()`](https://matcasti.github.io/writR/reference/theme_writr.md))
  that can be replaced with options.
- Robust tests on trimmed means for one sample (Tukey-McLaughlin), two
  samples (Yuen) and k samples (with `WRS2`), with robust effect sizes.
- Post-hoc tests matched to the omnibus test in
  [`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md):
  Games-Howell, Dunn, paired t tests, Durbin-Conover and Wilcox’s linear
  contrasts, written in closed form and checked against `PMCMRplus`.
- Simulated data for teaching:
  [`simulate_groups()`](https://matcasti.github.io/writR/reference/simulate.md)
  and
  [`simulate_correlation()`](https://matcasti.github.io/writR/reference/simulate.md)
  make data with a known truth and normal, skewed, heavy-tailed or
  contaminated errors. A new data set, `clinic`, is a simulated two-arm
  trial.
- [`summary()`](https://rdrr.io/r/base/summary.html) of a result shows
  the checks behind it;
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) turns
  it into one row.
- Misspelled arguments give a warning with the closest name, and errors
  for unknown columns or choices suggest the closest one. `type` accepts
  the full words `"parametric"`, `"nonparametric"` and `"robust"`.
- `options(writR.ascii = TRUE)` writes Greek letters as names, for
  pdfLaTeX and the [`pdf()`](https://rdrr.io/r/grDevices/pdf.html)
  device.
- A website with articles on choosing a test, each kind of design,
  tables, reporting in R Markdown and Quarto, teaching, a visual tour, a
  guide to the functions, an FAQ and a style guide for contributors.

### Breaking changes

- Results are `writR` objects (lists with the fields `y`, `x`,
  `statistic`, `df`, `df.error`, `p.value`, `method`, `alternative`,
  `estimate`, `conf.level`, `conf.low`, `conf.high`, `effectsize` and
  `n_obs`), and
  [`lablr()`](https://matcasti.github.io/writR/reference/lablr.md)
  writes them as text. The `markdown` argument of the tests is gone; use
  `lablr(result, markdown = TRUE)`.
- [`rm_anova()`](https://matcasti.github.io/writR/reference/rm_anova.md)
  and
  [`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
  take `sphericity = "auto"`, `"none"`, `"GG"` or `"HF"`. The old
  `is_spherical` and `adjust` arguments still work, with a deprecation
  warning.
- [`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md)
  and
  [`pairs_two_sample()`](https://matcasti.github.io/writR/reference/pairs_two_sample.md)
  adjust p values with Holm’s method by default (Games-Howell needs no
  adjustment).
- [`is_var.equal()`](https://matcasti.github.io/writR/reference/is_var_equal.md)
  and
  [`style.p()`](https://matcasti.github.io/writR/reference/style_p.md)
  are deprecated in favour of
  [`is_var_equal()`](https://matcasti.github.io/writR/reference/is_var_equal.md)
  and
  [`style_p()`](https://matcasti.github.io/writR/reference/style_p.md);
  [`sphericity()`](https://matcasti.github.io/writR/reference/sphericity.md)
  is deprecated in favour of
  [`stats::mauchly.test()`](https://rdrr.io/r/stats/mauchly.test.html)
  and
  [`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md).
- `PMCMRplus` moved to Suggests (it is used only in tests) and `glue` is
  no longer needed. R 4.1.0 or later is required.

### Documentation

- New article, “Validation against reference implementations”, which
  recomputes 180 results of the package with base R, afex, emmeans,
  effectsize, WRS2, PMCMRplus, sandwich, lmtest and car at every website
  build and shows the differences.

### Bug fixes

- The repeated-measures ANOVA computes its sums of squares and the
  Greenhouse-Geisser and Huynh-Feldt epsilons exactly, and checks them
  against `afex` and
  [`stats::mauchly.test()`](https://rdrr.io/r/stats/mauchly.test.html).

## writR 1.0.1

- Last release of the first version of the package.
