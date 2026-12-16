# Package index

## About the package

- [`writR`](https://matcasti.github.io/writR/reference/writR-package.md)
  [`writR-package`](https://matcasti.github.io/writR/reference/writR-package.md)
  : writR: Inferential Statistics and Reporting in APA Style
- [`print(`*`<writR>`*`)`](https://matcasti.github.io/writR/reference/writR-result.md)
  [`summary(`*`<writR>`*`)`](https://matcasti.github.io/writR/reference/writR-result.md)
  [`as.data.frame(`*`<writR>`*`)`](https://matcasti.github.io/writR/reference/writR-result.md)
  : The result of a writR test

## Read and prepare the data

Read an Excel, csv, SPSS, Stata or SAS file, reshape wide data, use the
variable labels and see which rows a test keeps.

- [`read_data()`](https://matcasti.github.io/writR/reference/read_data.md)
  : Read a data file, ready for analysis
- [`to_long()`](https://matcasti.github.io/writR/reference/to_long.md) :
  Wide data to long format
- [`var_labels()`](https://matcasti.github.io/writR/reference/var_labels.md)
  : Variable labels for text, tables and figures
- [`clean_data()`](https://matcasti.github.io/writR/reference/clean_data.md)
  : Prepare data for a group comparison

## Choose the test for me

Check the assumptions and run the test that fits the data.

- [`autest()`](https://matcasti.github.io/writR/reference/autest.md) :
  Choose and run the right test from the data
- [`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md)
  [`print(`*`<writR_checks>`*`)`](https://matcasti.github.io/writR/reference/check_assumptions.md)
  : Check the assumptions behind a group comparison

## Compare groups

One group, two groups, several groups, repeated measures and factorial
designs, each with an effect size and its confidence interval.

- [`one_sample()`](https://matcasti.github.io/writR/reference/one_sample.md)
  : One-sample test against a reference value
- [`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md)
  : Compare two groups
- [`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
  : Compare more than two groups
- [`rm_anova()`](https://matcasti.github.io/writR/reference/rm_anova.md)
  : One-way repeated-measures ANOVA
- [`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md) :
  ANOVA for factorial and mixed designs
- [`equivalence_test()`](https://matcasti.github.io/writR/reference/equivalence_test.md)
  : Equivalence test with two one-sided tests (TOST)

## Post-hoc comparisons

- [`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md)
  : Post-hoc comparisons between every pair of levels
- [`pairs_two_sample()`](https://matcasti.github.io/writR/reference/pairs_two_sample.md)
  : Two-group tests on every pair of levels
- [`aov_pairs()`](https://matcasti.github.io/writR/reference/aov_pairs.md)
  : Post-hoc comparisons after a factorial ANOVA

## Relate variables

- [`corr_test()`](https://matcasti.github.io/writR/reference/corr_test.md)
  : Correlation between two numeric variables
- [`corr_matrix()`](https://matcasti.github.io/writR/reference/corr_matrix.md)
  [`print(`*`<writR_corr>`*`)`](https://matcasti.github.io/writR/reference/corr_matrix.md)
  [`plot(`*`<writR_corr>`*`)`](https://matcasti.github.io/writR/reference/corr_matrix.md)
  : Correlations between every pair of several variables
- [`contingency()`](https://matcasti.github.io/writR/reference/contingency.md)
  : Tests for categorical data

## Regression and model-based inference

Linear models (simple, multiple, polynomial or any formula), mixed
models with random effects for grouped and repeated data, and nonlinear
curves, with their checks, standardized and robust estimates, and the
comparison of competing models.

- [`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md)
  : Linear regression
- [`mixed_reg()`](https://matcasti.github.io/writR/reference/mixed_reg.md)
  : Linear mixed model
- [`nonlinear_reg()`](https://matcasti.github.io/writR/reference/nonlinear_reg.md)
  : Nonlinear regression
- [`compare_models()`](https://matcasti.github.io/writR/reference/compare_models.md)
  : Compare regression models

## Describe and tabulate

Descriptive tables, the first table of a paper, many tests at once and
any result as a table.

- [`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md)
  [`print(`*`<writR_desc>`*`)`](https://matcasti.github.io/writR/reference/desc_table.md)
  [`plot(`*`<writR_desc>`*`)`](https://matcasti.github.io/writR/reference/desc_table.md)
  : Descriptive statistics for several variables, by group
- [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
  : A table of groups for a paper ("Table 1")
- [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  [`print(`*`<writR_many>`*`)`](https://matcasti.github.io/writR/reference/test_many.md)
  : The same comparison for several response variables
- [`report_table()`](https://matcasti.github.io/writR/reference/report_table.md)
  [`print(`*`<writR_report>`*`)`](https://matcasti.github.io/writR/reference/report_table.md)
  : Results as a formatted table
- [`cent_disp()`](https://matcasti.github.io/writR/reference/cent_disp.md)
  : Centre and dispersion as text

## From data to paper

The results and methods sections, written for you, and the whole report
as a Word, HTML or Markdown document.

- [`results_text()`](https://matcasti.github.io/writR/reference/results_text.md)
  : A results paragraph for a result
- [`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
  : A methods paragraph for a result
- [`write_report()`](https://matcasti.github.io/writR/reference/write_report.md)
  : Write the analyses to a Word, HTML or Markdown document
- [`writR-lang`](https://matcasti.github.io/writR/reference/writR-lang.md)
  : Language of the text

## Write and draw

Results in APA style and figures.

- [`lablr()`](https://matcasti.github.io/writR/reference/lablr.md) :
  Inline results in APA style
- [`style_p()`](https://matcasti.github.io/writR/reference/style_p.md)
  [`style.p()`](https://matcasti.github.io/writR/reference/style_p.md) :
  Format p values in APA style
- [`plot(`*`<writR_models>`*`)`](https://matcasti.github.io/writR/reference/plot.writR.md)
  [`plot(`*`<writR_reg>`*`)`](https://matcasti.github.io/writR/reference/plot.writR.md)
  [`plot(`*`<writR>`*`)`](https://matcasti.github.io/writR/reference/plot.writR.md)
  [`plot(`*`<writR_aov>`*`)`](https://matcasti.github.io/writR/reference/plot.writR.md)
  : Plot a writR result
- [`theme_writr()`](https://matcasti.github.io/writR/reference/theme_writr.md)
  [`writr_colors()`](https://matcasti.github.io/writR/reference/theme_writr.md)
  : Theme and colours of the writR plots

## Assumption checks

- [`is_normal()`](https://matcasti.github.io/writR/reference/is_normal.md)
  : Check normality
- [`is_var_equal()`](https://matcasti.github.io/writR/reference/is_var_equal.md)
  [`is_var.equal()`](https://matcasti.github.io/writR/reference/is_var_equal.md)
  : Check homogeneity of variances
- [`sphericity_check()`](https://matcasti.github.io/writR/reference/sphericity_check.md)
  : Choose a sphericity correction

## Data and simulation

Data sets for examples and teaching, and data with a known truth.

- [`clinic`](https://matcasti.github.io/writR/reference/clinic.md) :
  Simulated two-arm trial of an exercise programme
- [`stroop`](https://matcasti.github.io/writR/reference/stroop.md) :
  Simulated Stroop task with a between and a within factor
- [`approval`](https://matcasti.github.io/writR/reference/approval.md) :
  Presidential approval in two surveys of the same voters
- [`simulate_groups()`](https://matcasti.github.io/writR/reference/simulate.md)
  [`simulate_correlation()`](https://matcasti.github.io/writR/reference/simulate.md)
  : Simulated data for teaching and checking tests

## Deprecated

Kept so that scripts written for version 1 still run.

- [`sphericity()`](https://matcasti.github.io/writR/reference/sphericity.md)
  **\[deprecated\]** : Mauchly's test of sphericity, low level
