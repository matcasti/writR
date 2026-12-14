# Check homogeneity of variances

Tests whether two or more groups have the same variance, which writR
uses to choose between Student's and Welch's t-test (or Fisher's and
Welch's ANOVA). The default is Levene's test centred on the median (the
Brown-Forsythe variant), which stays valid when the data are not normal.

`is_var.equal()` is the name used up to version 1; it still works and
calls `is_var_equal()`.

## Usage

``` r
is_var_equal(y, x, alpha = 0.05, test = "levene", center = stats::median)

is_var.equal(y, x, alpha = 0.05, test = "levene", center = stats::median)
```

## Arguments

- y:

  Numeric response.

- x:

  Grouping factor of the same length as `y`.

- alpha:

  Significance level used to reject equal variances (default 0.05).

- test:

  Which test to use: `"levene"` (default), `"bartlett"` or `"fligner"`
  (Fligner-Killeen). Only the first letter is needed.

- center:

  Function giving the centre of each group in Levene's test. `median`
  (the default) gives the Brown-Forsythe test, `mean` the original
  Levene test.

## Value

A single `TRUE` (variances can be treated as equal) or `FALSE`.

## Details

Bartlett's test is more powerful when the data are normal but very
sensitive to non-normality, which is why it is not the default (see the
FAQ on the package website).

## References

Levene, H. (1960). Robust tests for equality of variances. In I. Olkin
(Ed.), *Contributions to probability and statistics* (pp. 278-292).
Stanford University Press.

Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of
variances. *Journal of the American Statistical Association*, 69(346),
364-367.
[doi:10.1080/01621459.1974.10482955](https://doi.org/10.1080/01621459.1974.10482955)

## See also

[`is_normal()`](https://matcasti.github.io/writR/reference/is_normal.md),
[`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md).

## Examples

``` r
is_var_equal(PlantGrowth$weight, PlantGrowth$group)
#> [1] TRUE
is_var_equal(PlantGrowth$weight, PlantGrowth$group, test = "bartlett")
#> [1] TRUE
is_var_equal(InsectSprays$count, InsectSprays$spray)
#> [1] FALSE
```
