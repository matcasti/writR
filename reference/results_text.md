# A results paragraph for a result

Writes the result as the sentence a paper needs in its results section:
what was compared, the direction of the difference or association, the
descriptive statistics of each group and the test in APA style. Whether
a difference is called significant depends on `alpha`.

## Usage

``` r
# S3 method for class 'writR_models'
results_text(
  x,
  alpha = 0.05,
  labels = NULL,
  digits = 1,
  markdown = FALSE,
  lang = getOption("writR.lang", "en"),
  ...
)

# S3 method for class 'writR_reg'
results_text(
  x,
  alpha = 0.05,
  labels = NULL,
  digits = 1,
  markdown = FALSE,
  lang = getOption("writR.lang", "en"),
  ...
)

results_text(
  x,
  alpha = 0.05,
  labels = NULL,
  digits = 1,
  markdown = FALSE,
  lang = getOption("writR.lang", "en"),
  ...
)

# Default S3 method
results_text(
  x,
  alpha = 0.05,
  labels = NULL,
  digits = 1,
  markdown = FALSE,
  lang = getOption("writR.lang", "en"),
  ...
)

# S3 method for class 'writR'
results_text(
  x,
  alpha = 0.05,
  labels = NULL,
  digits = 1,
  markdown = FALSE,
  lang = getOption("writR.lang", "en"),
  ...
)

# S3 method for class 'list'
results_text(
  x,
  alpha = 0.05,
  labels = NULL,
  digits = 1,
  markdown = FALSE,
  lang = getOption("writR.lang", "en"),
  ...
)

# S3 method for class 'writR_aov'
results_text(
  x,
  alpha = 0.05,
  labels = NULL,
  digits = 1,
  markdown = FALSE,
  lang = getOption("writR.lang", "en"),
  ...
)

# S3 method for class 'writR_pairwise'
results_text(
  x,
  alpha = 0.05,
  labels = NULL,
  digits = 1,
  markdown = FALSE,
  lang = getOption("writR.lang", "en"),
  ...
)

# S3 method for class 'writR_pairs'
results_text(
  x,
  alpha = 0.05,
  labels = NULL,
  digits = 1,
  markdown = FALSE,
  lang = getOption("writR.lang", "en"),
  ...
)

# S3 method for class 'writR_corr'
results_text(
  x,
  alpha = 0.05,
  labels = NULL,
  digits = 1,
  markdown = FALSE,
  lang = getOption("writR.lang", "en"),
  ...
)

# S3 method for class 'writR_many'
results_text(
  x,
  alpha = 0.05,
  labels = NULL,
  digits = 1,
  markdown = FALSE,
  lang = getOption("writR.lang", "en"),
  ...
)

# S3 method for class 'writR_report'
results_text(
  x,
  alpha = 0.05,
  labels = NULL,
  digits = 1,
  markdown = FALSE,
  lang = getOption("writR.lang", "en"),
  ...
)
```

## Arguments

- x:

  A result of a writR test,
  [`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md),
  [`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md),
  [`pairs_two_sample()`](https://matcasti.github.io/writR/reference/pairs_two_sample.md),
  [`corr_matrix()`](https://matcasti.github.io/writR/reference/corr_matrix.md),
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
  or
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md),
  or a list of these.

- alpha:

  Significance level. Default `0.05`.

- labels:

  A named character vector that replaces variable names in the text,
  such as `c(sbp_post = "systolic pressure at 12 weeks")`. Defaults to
  the option `writR.labels`, so labels set once with
  `options(writR.labels = c(...))` apply to every sentence. Names
  without a label are written exactly as in the data.

- digits:

  Decimals of the descriptive statistics. Default `1`.

- markdown:

  `TRUE` writes the symbols in italics for R Markdown or Quarto.

- lang:

  Language of the text: `"en"` (English, the default) or `"es"`
  (Spanish). Defaults to the option `writR.lang`, so
  `options(writR.lang = "es")` sets it once for every call; see
  [writR-lang](https://matcasti.github.io/writR/reference/writR-lang.md).

- ...:

  Not used; misspelled arguments are reported.

## Value

A character vector of class `writR_text`, one sentence per element, that
prints as a paragraph. Use `paste(x, collapse = " ")` for a single
string, or write it inline in R Markdown with
`` `r knitr::inline_expr("results_text(res)")` ``.

## Details

The descriptive statistics follow the test: the mean and standard
deviation for parametric tests, the median and interquartile range for
rank-based tests, and the 20% trimmed mean and winsorized standard
deviation for robust tests. Variable names can be replaced by the words
of the paper with `labels`.

For one variable of a
[`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
table, take its row: `results_text(tm[variable == "y1"])` gives that
variable's sentence with its adjusted p value, while
`results_text(attr(tm, "results")$y1)` gives the single test, without
the adjustment.

## See also

[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
for the methods section,
[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md) for the
test alone,
[`write_report()`](https://matcasti.github.io/writR/reference/write_report.md)
to put everything in a document.

## Examples

``` r
res <- two_sample(clinic, arm, sbp_post)
results_text(res)
#> sbp_post was significantly higher in control (M = 148.6, SD = 17.0)
#> than in exercise (M = 141.0, SD = 13.6), t(118) = 2.70, p = .008, g =
#> 0.49, 95% CI [0.13, 0.85].
results_text(res, labels = c(sbp_post = "Systolic pressure after 12 weeks",
                             arm = "group"))
#> Systolic pressure after 12 weeks was significantly higher in control (M
#> = 148.6, SD = 17.0) than in exercise (M = 141.0, SD = 13.6), t(118) =
#> 2.70, p = .008, g = 0.49, 95% CI [0.13, 0.85].

results_text(k_sample(clinic, activity, steps))
#> steps differed significantly across the levels of activity (low: Mdn =
#> 5473.0, IQR = 4329.5; moderate: Mdn = 8227.0, IQR = 5275.0; high: Mdn =
#> 6122.0, IQR = 4442.5), χ²(2) = 10.25, p = .006, ε² = .09, 95% CI [.01,
#> .22].
results_text(corr_test(clinic, sbp_pre, sbp_post))
#> sbp_pre and sbp_post were significantly positively correlated, t(118) =
#> 18.88, p < .001, r = .87, 95% CI [.81, .91].
results_text(aov_r(stroop, score, between = gender, within = time, rowid = subject))
#> The effect of gender on score was significant, F(1, 58) = 18.78, p <
#> .001, ω² = .23, 95% CI [.07, .40]. The effect of time on score was
#> significant, F(2, 116) = 5.99, p = .003, ω² = .01, 95% CI [.00, .06].
#> The gender by time interaction on score was significant, F(2, 116) =
#> 41.93, p < .001, ω² = .08, 95% CI [.01, .18].

# One variable of a test_many() table: its row keeps the adjusted p value,
# the result in attr(, "results") is the single test without it
tm <- test_many(clinic, arm, c(age, bmi, sbp_post), p.adjust.method = "holm")
results_text(tm[variable == "bmi"])
#> bmi did not differ significantly between control (M = 28.8, SD = 4.1)
#> and exercise (M = 28.6, SD = 3.1), t(118) = 0.28, p = .778, g = 0.05,
#> 95% CI [-0.30, 0.41] (Holm-adjusted p = .778).
results_text(attr(tm, "results")$bmi)
#> bmi did not differ significantly between control (M = 28.8, SD = 4.1)
#> and exercise (M = 28.6, SD = 3.1), t(118) = 0.28, p = .778, g = 0.05,
#> 95% CI [-0.30, 0.41].
```
