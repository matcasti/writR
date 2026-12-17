# Results as a formatted table

Turns any result of the package into a data frame of formatted text, one
row per test, term or comparison, with the statistic, p value, effect
size and confidence interval written in APA style. Paste it into a
manuscript or pass it to
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html).

## Usage

``` r
report_table(x, markdown = FALSE, lang = getOption("writR.lang", "en"), ...)

# S3 method for class 'writR_report'
print(x, ...)
```

## Arguments

- x:

  A result of a writR test,
  [`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md),
  [`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md),
  [`pairs_two_sample()`](https://matcasti.github.io/writR/reference/pairs_two_sample.md),
  [`corr_matrix()`](https://matcasti.github.io/writR/reference/corr_matrix.md)
  or
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md),
  or a list of writR results (named, to label the rows).

- markdown:

  `TRUE` writes the symbols for R Markdown or Quarto.

- lang:

  Language of the text: `"en"` (English, the default) or `"es"`
  (Spanish). Defaults to the option `writR.lang`, so
  `options(writR.lang = "es")` sets it once for every call; see
  [writR-lang](https://matcasti.github.io/writR/reference/writR-lang.md).

- ...:

  Not used; misspelled arguments are reported.

## Value

A `writR_report` data frame with columns `Effect` (what was tested),
`Test`, `Statistic`, `p`, `Effect size` and the confidence interval,
headed with its level (`95% CI`, `IC 95%` in Spanish).

## See also

[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md) for the
same text inline,
[`table_one()`](https://matcasti.github.io/writR/reference/table_one.md).

## Examples

``` r
report_table(aov_r(stroop, score, between = gender, within = time, rowid = subject))
#>  Effect      Test                    Statistic         p      Effect size
#>  gender      Fisher's ANOVA          F(1, 58) = 18.78  < .001 ω² = .23   
#>  time        Repeated measures ANOVA F(2, 116) = 5.99  .003   ω² = .01   
#>  gender:time Repeated measures ANOVA F(2, 116) = 41.93 < .001 ω² = .08   
#>  95% CI    
#>  [.07, .40]
#>  [.00, .06]
#>  [.01, .18]
report_table(list(Sepal = k_sample(iris, Species, Sepal.Length),
                  Petal = k_sample(iris, Species, Petal.Length)))
#>  Effect Test          Statistic             p      Effect size 95% CI    
#>  Sepal  Welch's ANOVA F(2, 92.21) = 138.91  < .001 ω² = .74    [.65, .80]
#>  Petal  Welch's ANOVA F(2, 78.07) = 1828.09 < .001 ω² = .98    [.97, .98]
```
