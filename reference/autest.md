# Choose and run the right test from the data

Looks at the design and calls the matching function:
[`one_sample()`](https://matcasti.github.io/writR/reference/one_sample.md)
when there is no `x`,
[`contingency()`](https://matcasti.github.io/writR/reference/contingency.md)
when the response is categorical,
[`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md)
for two levels of `x` and
[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
for more. Each of those then checks the assumptions and picks the test
(unless you set `type`).

## Usage

``` r
autest(
  data,
  x = NULL,
  y,
  rowid = NULL,
  paired = FALSE,
  type = "auto",
  character.only = FALSE,
  ...
)
```

## Arguments

- data:

  A data frame.

- x:

  Name of the grouping variable, or `NULL` for a one-sample test.

- y:

  Name of the response. If it is a factor, character or logical column,
  a test for categorical data is run.

- rowid:

  Name of the subject identifier, for paired data. If `NULL`, values are
  paired by their order within each level of `x`.

- paired:

  `TRUE` for repeated measures (the same subjects in both levels).
  Default `FALSE`.

- type:

  Test family: `"auto"` (default), `"p"` (parametric), `"np"`
  (non-parametric) or `"r"` (robust). Longer spellings such as
  `"parametric"` are accepted.

- character.only:

  If `TRUE`, `y` is taken as a character string. Useful inside functions
  and loops.

- ...:

  Further arguments for the function that is called, such as
  `test.value` for
  [`one_sample()`](https://matcasti.github.io/writR/reference/one_sample.md)
  or `alternative` for
  [`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md).

## Value

A `writR` result (see
[writR-result](https://matcasti.github.io/writR/reference/writR-result.md)).

## See also

The functions it calls, and the article *Choosing a test* on the package
website.

## Examples

``` r
autest(ToothGrowth, supp, len)                 # two groups
#> <writR> Wilcoxon rank sum exact test 
#>   len by supp, n = 60
#>   ln(W) = 6.36, p = .064, r = .28, 95% CI [-.01, .52] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
autest(iris, Species, Sepal.Length)            # three groups
#> <writR> Welch's ANOVA 
#>   Sepal.Length by Species, n = 150
#>   F(2, 92.21) = 138.91, p < .001, ω² = .74, 95% CI [.65, .80] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
autest(ToothGrowth, y = len, test.value = 20)  # one sample
#> <writR> One Sample t-test 
#>   len against 20, n = 60
#>   t(59) = -1.20, p = .234, g = -0.15, 95% CI [-0.40, 0.10] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
autest(stroop, time, score, rowid = subject, paired = TRUE)
#> <writR> Repeated measures ANOVA with Huynh-Feldt correction 
#>   score by time, n = 60 subjects
#>   F(1.79, 105.52) = 3.54, p = .037, ω² = .04, 95% CI [.00, .12] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
```
