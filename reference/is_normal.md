# Check normality

Tests whether a numeric sample looks normally distributed, which is how
writR decides between a parametric and a non-parametric test. By default
it runs the Shapiro-Wilk test and returns `TRUE` when its p value is
above `alpha`.

## Usage

``` r
is_normal(x, alpha = 0.05, test)
```

## Arguments

- x:

  Numeric vector, with or without missing values (they are removed).

- alpha:

  Significance level used to reject normality (default 0.05).

- test:

  Optional function of one numeric vector that returns a single p value,
  to use instead of the Shapiro-Wilk test.

## Value

A single `TRUE` or `FALSE`.

## Details

The Shapiro-Wilk test needs between 3 and 5000 values that are not all
equal. Outside that range `is_normal()` cannot test and returns `FALSE`
for fewer than 3 values or constant values (a mean-based test would not
be sensible), and `TRUE` above 5000 values, where the sampling
distribution of the mean is close to normal whatever the shape of the
data.

## References

Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for
normality (complete samples). *Biometrika*, 52(3-4), 591-611.
[doi:10.1093/biomet/52.3-4.591](https://doi.org/10.1093/biomet/52.3-4.591)

## See also

[`is_var_equal()`](https://matcasti.github.io/writR/reference/is_var_equal.md)
for the variance check,
[`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md)
to see every check that an automatic test selection makes.

## Examples

``` r
set.seed(1)
is_normal(rnorm(40))
#> [1] TRUE
is_normal(rexp(40))
#> [1] FALSE

# Any other test that returns a p value
is_normal(rexp(40), test = function(v) ks.test(scale(v), "pnorm")$p.value)
#> [1] TRUE
```
