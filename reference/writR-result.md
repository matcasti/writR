# The result of a writR test

Every test in writR
([`one_sample()`](https://matcasti.github.io/writR/reference/one_sample.md),
[`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md),
[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md),
[`rm_anova()`](https://matcasti.github.io/writR/reference/rm_anova.md),
[`contingency()`](https://matcasti.github.io/writR/reference/contingency.md)
and [`autest()`](https://matcasti.github.io/writR/reference/autest.md))
returns an object of class `writR`: a list with one value per field
below, plus attributes that keep what was done, so that the result can
be printed, plotted, reported and audited later.

## Usage

``` r
# S3 method for class 'writR'
print(x, ...)

# S3 method for class 'writR'
summary(object, ...)

# S3 method for class 'writR'
as.data.frame(x, row.names = NULL, optional = FALSE, ...)
```

## Arguments

- x, object:

  A `writR` result.

- ...:

  Not used; unknown arguments give a warning.

- row.names, optional:

  Passed to
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html).

## Value

[`print()`](https://rdrr.io/r/base/print.html) returns `x` invisibly;
[`summary()`](https://rdrr.io/r/base/summary.html) returns an object
that prints the result with its assumption checks and methods text;
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) returns a
one-row data frame with the fields above.

## Fields

- `y`, `x`:

  Names of the response and of the grouping factor.

- `statistic`:

  Test statistic (for Wilcoxon tests its natural logarithm, as reported
  by [`lablr()`](https://matcasti.github.io/writR/reference/lablr.md)).

- `df`, `df.error`:

  Degrees of freedom (numerator and denominator for F tests).

- `p.value`:

  p value of the test.

- `method`:

  Name of the test.

- `alternative`:

  Alternative hypothesis, when the test has one.

- `estimate`, `conf.level`, `conf.low`, `conf.high`:

  Effect size and its confidence interval.

- `effectsize`:

  Name of the effect size.

- `n_obs`:

  Number of observations (subjects, for repeated measures).

## Attributes

- `data`:

  The data the test used, after
  [`clean_data()`](https://matcasti.github.io/writR/reference/clean_data.md).

- `assumptions`:

  The checks behind the choice of test, as returned by
  [`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md)
  (empty when the test was chosen by the user).

- `info`:

  How the test was chosen and run (type, design, corrections).

## Methods

[`print()`](https://rdrr.io/r/base/print.html),
[`summary()`](https://rdrr.io/r/base/summary.html),
[`plot()`](https://rdrr.io/r/graphics/plot.default.html),
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html),
[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md) for the
inline APA text and
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
for a methods paragraph.

## See also

[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md),
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md),
[`plot.writR()`](https://matcasti.github.io/writR/reference/plot.writR.md),
[`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md).

## Examples

``` r
res <- two_sample(ToothGrowth, supp, len)
res
#> <writR> Wilcoxon rank sum exact test 
#>   len by supp, n = 60
#>   ln(W) = 6.36, p = .064, r = .28, 95% CI [-.01, .52] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
as.data.frame(res)
#>     y    x statistic df df.error    p.value                       method
#> 1 len supp     575.5 NA       NA 0.06366221 Wilcoxon rank sum exact test
#>   alternative  estimate conf.level     conf.low conf.high
#> 1   two.sided 0.2788889       0.95 -0.008121879 0.5234469
#>                  effectsize n_obs
#> 1 rank-biserial correlation    60
summary(res)
#> <writR> Wilcoxon rank sum exact test 
#> 
#>         y      x statistic    p.value                       method alternative
#>    <char> <char>     <num>      <num>                       <char>      <char>
#> 1:    len   supp     575.5 0.06366221 Wilcoxon rank sum exact test   two.sided
#>     estimate conf.level     conf.low conf.high                effectsize n_obs
#>        <num>      <num>        <num>     <num>                    <char> <int>
#> 1: 0.2788889       0.95 -0.008121879 0.5234469 rank-biserial correlation    60
#> 
#> Assumption checks
#> Index: <check>
#>        check  group                                  test statistic    p.value
#>       <char> <char>                                <char>     <num>      <num>
#> 1: normality     OJ                          Shapiro-Wilk 0.9178434 0.02358773
#> 2: normality     VC                          Shapiro-Wilk 0.9656715 0.42844646
#> 3:  variance   <NA> Levene's test (centred on the median) 1.2135721 0.27517646
#>       met   note
#>    <lgcl> <char>
#> 1:  FALSE   <NA>
#> 2:   TRUE   <NA>
#> 3:   TRUE   <NA>
#> 
#> Report: ln(W) = 6.36, p = .064, r = .28, 95% CI [-.01, .52] 
#> 
#> Methods: Normality of each group was checked with the Shapiro-Wilk test (rejected in at least one group). Assumptions were judged at alpha = .05. Therefore, the response len was compared across the levels of supp with the Wilcoxon rank sum exact test. The effect size was the rank-biserial correlation, with its 95% confidence interval. 
attr(res, "assumptions")
#> Index: <check>
#>        check  group                                  test statistic    p.value
#>       <char> <char>                                <char>     <num>      <num>
#> 1: normality     OJ                          Shapiro-Wilk 0.9178434 0.02358773
#> 2: normality     VC                          Shapiro-Wilk 0.9656715 0.42844646
#> 3:  variance   <NA> Levene's test (centred on the median) 1.2135721 0.27517646
#>       met   note
#>    <lgcl> <char>
#> 1:  FALSE   <NA>
#> 2:   TRUE   <NA>
#> 3:   TRUE   <NA>
```
