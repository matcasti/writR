# Which function do I need?

Find your question in the left column. Every function returns a result
that prints in APA style and works with
[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md),
[`plot()`](https://rdrr.io/r/graphics/plot.default.html),
[`report_table()`](https://matcasti.github.io/writR/reference/report_table.md),
[`results_text()`](https://matcasti.github.io/writR/reference/results_text.md)
and
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md).

New to R? The article [From a spreadsheet to your
thesis](https://matcasti.github.io/writR/articles/beginners.md) walks
through the whole path, from installing R to a Word document.

## Compare groups or conditions

| Question | Function |
|----|----|
| I don’t know which test fits; choose for me | [`autest()`](https://matcasti.github.io/writR/reference/autest.md) |
| Is the mean (or median) of one variable different from a value? | [`one_sample()`](https://matcasti.github.io/writR/reference/one_sample.md) |
| Do two groups differ? Did a measure change between two times? | [`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md) |
| Do three or more groups (or times) differ? | [`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md) |
| A repeated-measures ANOVA, with sphericity handled | [`rm_anova()`](https://matcasti.github.io/writR/reference/rm_anova.md) |
| Which pairs of groups differ, after the omnibus test? | [`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md) |
| Every pair of groups, each with its own effect size | [`pairs_two_sample()`](https://matcasti.github.io/writR/reference/pairs_two_sample.md) |
| Two or more factors, between and within subjects, and their interaction | [`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md) |
| Which cells differ, after a factorial ANOVA? | [`aov_pairs()`](https://matcasti.github.io/writR/reference/aov_pairs.md) |
| Are two groups equivalent, within a margin I set? | [`equivalence_test()`](https://matcasti.github.io/writR/reference/equivalence_test.md) |

## Relate variables

| Question | Function |
|----|----|
| Are two numeric variables correlated? | [`corr_test()`](https://matcasti.github.io/writR/reference/corr_test.md) |
| All the correlations among several variables | [`corr_matrix()`](https://matcasti.github.io/writR/reference/corr_matrix.md) |
| Are two categorical variables associated? Did a yes/no answer change? | [`contingency()`](https://matcasti.github.io/writR/reference/contingency.md) |

## Regression and models

| Question | Function |
|----|----|
| How does a response change with one or more predictors (numeric or factors)? | [`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md) |
| Is the relation curved? Polynomials, interactions, any model formula | `linear_reg(degree = 2)`, `linear_reg(formula = )` |
| Repeated measures or grouped data (patients in clinics) with numeric predictors, unbalanced designs or missing visits? | [`mixed_reg()`](https://matcasti.github.io/writR/reference/mixed_reg.md) |
| Which growth, saturation or decay curve do the data follow? | [`nonlinear_reg()`](https://matcasti.github.io/writR/reference/nonlinear_reg.md) |
| Which of several models describes the data best? | [`compare_models()`](https://matcasti.github.io/writR/reference/compare_models.md) |

## Describe and tabulate

| Question | Function |
|----|----|
| Mean and SD (or median and IQR) of each variable, by group | [`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md) |
| The first table of a paper: descriptives by group, with a test per variable | [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md) |
| The same test for many variables, with a correction for multiplicity | [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md) |
| A table of one or many results, ready for a manuscript | [`report_table()`](https://matcasti.github.io/writR/reference/report_table.md) |
| Mean and SD, or median and IQR, as text | [`cent_disp()`](https://matcasti.github.io/writR/reference/cent_disp.md) |

## Check assumptions

| Question | Function |
|----|----|
| All the checks that `type = "auto"` would run | [`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md) |
| Is a variable normal? | [`is_normal()`](https://matcasti.github.io/writR/reference/is_normal.md) |
| Are the variances equal? | [`is_var_equal()`](https://matcasti.github.io/writR/reference/is_var_equal.md) |
| Sphericity of a model fitted with afex | [`sphericity_check()`](https://matcasti.github.io/writR/reference/sphericity_check.md) |

## Write and draw

| Question | Function |
|----|----|
| The statistic, *p* value and effect size as text | [`lablr()`](https://matcasti.github.io/writR/reference/lablr.md) |
| A *p* value in APA style | [`style_p()`](https://matcasti.github.io/writR/reference/style_p.md) |
| The sentence of the results section | [`results_text()`](https://matcasti.github.io/writR/reference/results_text.md) |
| A methods paragraph with references, for one or several analyses | [`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md) |
| Methods, results, tables, figures and references in a Word, HTML or Markdown document | [`write_report()`](https://matcasti.github.io/writR/reference/write_report.md) |
| The figure of a result | [`plot()`](https://rdrr.io/r/graphics/plot.default.html) |
| The package theme and colours, for your own figures | [`theme_writr()`](https://matcasti.github.io/writR/reference/theme_writr.md), [`writr_colors()`](https://matcasti.github.io/writR/reference/theme_writr.md) |

## Prepare the data

| Question | Function |
|----|----|
| My data are in an Excel, csv, SPSS, Stata or SAS file | [`read_data()`](https://matcasti.github.io/writR/reference/read_data.md) |
| My repeated measures are one column per time | [`to_long()`](https://matcasti.github.io/writR/reference/to_long.md) |
| My data came from SPSS, Stata or SAS with variable labels | [`var_labels()`](https://matcasti.github.io/writR/reference/var_labels.md) |
| Which rows does a test keep, after missing values? | [`clean_data()`](https://matcasti.github.io/writR/reference/clean_data.md) |

## Practise and teach

| Question | Function |
|----|----|
| Groups with a known effect, normal or not | [`simulate_groups()`](https://matcasti.github.io/writR/reference/simulate.md) |
| Two variables with a known correlation | [`simulate_correlation()`](https://matcasti.github.io/writR/reference/simulate.md) |
| A realistic data set to try everything on | `clinic` |

## The same data, from question to report

``` r

two_sample(clinic, arm, sbp_post)
#> <writR> Two Sample t-test 
#>   sbp_post by arm, n = 120
#>   t(118) = 2.70, p = .008, g = 0.49, 95% CI [0.13, 0.85] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
table_one(clinic, "arm", c("age", "sbp_pre", "sbp_post"))
#>  Variable control (n = 60)     exercise (n = 60)    Test             
#>  age      M = 57.2, SD = 9.9   M = 59.4, SD = 8.1   Two-sample t-test
#>  sbp_pre  M = 151.3, SD = 14.0 M = 151.9, SD = 11.2 Two-sample t-test
#>  sbp_post M = 148.6, SD = 17.0 M = 141.0, SD = 13.6 Two-sample t-test
#>  Statistic      p (Holm) Effect size
#>  t(118) = -1.37 .346     g = -0.25  
#>  t(118) = -0.26 .796     g = -0.05  
#>  t(118) = 2.70  .024     g = 0.49
```
