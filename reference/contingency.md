# Tests for categorical data

Tests the counts of one or two categorical variables and returns the
test, an effect size with its confidence interval, and the checks behind
the choice.

## Usage

``` r
contingency(
  data,
  x,
  y = NULL,
  paired = FALSE,
  ratio = NULL,
  type = "auto",
  conf.level = 0.95,
  character.only = FALSE,
  ...
)
```

## Arguments

- data:

  A data frame with one row per observation (subject).

- x:

  Name of the first categorical variable.

- y:

  Name of the second categorical variable, or `NULL` for a
  goodness-of-fit test.

- paired:

  `TRUE` when `x` and `y` are the same variable measured twice on the
  same subjects (McNemar's test). Default `FALSE`. The data need one row
  per subject, with the first measurement in `x` and the second in `y`,
  sharing the same categories.

- ratio:

  Expected proportions for the goodness-of-fit test, one per level of
  `x`; rescaled to sum one. Default: equal proportions.

- type:

  `"auto"` (default) chooses between the chi-squared test and Fisher's
  exact test from the expected counts; `"p"` forces the chi-squared
  test, `"exact"` forces Fisher's exact test.

- conf.level:

  Confidence level of the effect-size interval. Default `0.95`.

- character.only:

  If `TRUE`, `x` and `y` are taken as character strings.

- ...:

  Not used; unknown arguments give a warning.

## Value

A `writR` result (see
[writR-result](https://matcasti.github.io/writR/reference/writR-result.md)).
Its `data` attribute holds the table of counts.

## Details

- With `x` only: the chi-squared goodness-of-fit test against `ratio`
  (equal proportions by default), with Pearson's contingency coefficient
  C.

- With `x` and `y` (independent): Pearson's chi-squared test of
  independence with Cramer's V (bias-adjusted). With `type = "auto"`
  (default) Fisher's exact test is used instead when any expected count
  is below 5 (Cochran's rule); for a 2 x 2 table its effect size is the
  conditional maximum-likelihood odds ratio.

- With `paired = TRUE`: McNemar's test for the same subjects measured
  twice (`x` is the first measurement, `y` the second), with Cohen's g.

Confidence intervals are two-sided.

## References

Pearson, K. (1900). On the criterion that a given system of deviations
from the probable in the case of a correlated system of variables is
such that it can be reasonably supposed to have arisen from random
sampling. *Philosophical Magazine*, 50(302), 157-175.
[doi:10.1080/14786440009463897](https://doi.org/10.1080/14786440009463897)

Fisher, R. A. (1922). On the interpretation of chi-squared from
contingency tables, and the calculation of P. *Journal of the Royal
Statistical Society*, 85(1), 87-94.
[doi:10.2307/2340521](https://doi.org/10.2307/2340521)

McNemar, Q. (1947). Note on the sampling error of the difference between
correlated proportions or percentages. *Psychometrika*, 12(2), 153-157.
[doi:10.1007/BF02295996](https://doi.org/10.1007/BF02295996)

Cochran, W. G. (1954). Some methods for strengthening the common
chi-squared tests. *Biometrics*, 10(4), 417-451.
[doi:10.2307/3001616](https://doi.org/10.2307/3001616)

## See also

[`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md)
and
[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
for numeric responses,
[`autest()`](https://matcasti.github.io/writR/reference/autest.md) to
choose the function from the data.

## Examples

``` r
# Goodness of fit: are the three cylinder counts equally common?
contingency(mtcars, cyl)
#> <writR> Chi-squared test for given probabilities 
#>   cyl, n = 32
#>   χ²(2) = 2.31, p = .315, C = .26, 95% CI [.00, .50] 

# Independence: transmission and engine shape (small counts -> Fisher)
contingency(mtcars, am, vs)
#> <writR> Pearson's Chi-squared test with Yates' continuity correction 
#>   am by vs, n = 32
#>   χ²(1) = 0.35, p = .556, V = .00, 95% CI [.00, .49] 
#>   Test chosen from the assumption checks: see summary() or methods_text().

# Same voters asked twice (McNemar)
contingency(approval, first, second, paired = TRUE)
#> <writR> McNemar's Chi-squared test with continuity correction 
#>   first then second, n = 1600 subjects
#>   χ²(1) = 16.82, p < .001, g = .14, 95% CI [.07, .19] 
```
