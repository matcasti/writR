# Simulated data for teaching and checking tests

Generate data whose truth you know: groups with a chosen standardized
difference between them, or two variables with a chosen correlation. The
shape of the errors can be normal, skewed, heavy-tailed or contaminated
with outliers, so that students can see when each test works and when it
fails, and how the automatic choice of
[`autest()`](https://matcasti.github.io/writR/reference/autest.md)
reacts.

## Usage

``` r
simulate_groups(
  n = 30,
  k = 2,
  effect = 0.5,
  mean = 50,
  sd = 10,
  paired = FALSE,
  rho = 0.5,
  distribution = "normal",
  seed = NULL
)

simulate_correlation(n = 50, rho = 0.5, distribution = "normal", seed = NULL)
```

## Arguments

- n:

  Number of subjects per group (one number, or one per group for unequal
  groups), or of pairs for `simulate_correlation()`.

- k:

  Number of groups or occasions. Default `2`.

- effect:

  Standardized difference between consecutive groups. Default `0.5`.

- mean, sd:

  Mean of the first group and the standard deviation of the errors.
  Defaults `50` and `10`.

- paired:

  `TRUE` for repeated measures of the same subjects.

- rho:

  For `simulate_groups()`: correlation between measurements of a subject
  (with `paired = TRUE`). For `simulate_correlation()`: the correlation
  of the underlying normal variables. Default `0.5`.

- distribution:

  Shape of the errors: `"normal"` (default), `"skewed"` (exponential),
  `"heavy"` (t with 3 degrees of freedom) or `"outliers"` (normal, with
  5% of the values drawn with five times the SD). For
  `simulate_correlation()`: `"normal"`, `"skewed"`, `"outliers"` or
  `"monotonic"`.

- seed:

  Optional random seed, for reproducible data. Your own random number
  stream is left as it was.

## Value

A data frame: `subject`, `group` (a factor) and `y` for
`simulate_groups()`; `x` and `y` for `simulate_correlation()`. The
settings are in `attr(, "truth")`.

## Details

`simulate_groups()` gives group `j` the mean
`mean + effect * (j - 1) * sd`, so `effect` is the standardized
difference (Cohen's d) between consecutive groups. For repeated measures
(`paired = TRUE`) each subject has its own level, and `rho` is the
correlation between two measurements of the same subject. Every error
distribution is scaled to mean 0 and standard deviation `sd`, so
`effect` keeps its meaning across shapes.

`simulate_correlation()` draws two standard normal variables with
correlation `rho`, then applies the chosen shape: `"skewed"`
exponentiates both (log-normal), `"outliers"` moves 5% of the pairs far
from the cloud, and `"monotonic"` keeps the ranks but bends the relation
(`y` cubed), which rank correlations handle and Pearson's does not.

## See also

The article *Teaching with writR* on the package website, and the tests
to try on the data:
[`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md),
[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md),
[`corr_test()`](https://matcasti.github.io/writR/reference/corr_test.md).

## Examples

``` r
d <- simulate_groups(n = 25, effect = 0.8, seed = 1)
two_sample(d, group, y)
#> <writR> Two Sample t-test 
#>   y by group, n = 50
#>   t(48) = -2.80, p = .007, g = -0.78, 95% CI [-1.34, -0.21] 
#>   Test chosen from the assumption checks: see summary() or methods_text().

# Skewed data: the automatic choice moves to a rank test
s <- simulate_groups(n = 25, effect = 0.8, distribution = "skewed", seed = 1)
two_sample(s, group, y)$method
#> [1] "Wilcoxon rank sum exact test"

# Three occasions of the same subjects
r <- simulate_groups(n = 20, k = 3, paired = TRUE, rho = 0.7, seed = 2)
k_sample(r, group, y, rowid = subject, paired = TRUE)
#> <writR> Repeated measures ANOVA 
#>   y by group, n = 20 subjects
#>   F(2, 38) = 9.02, p < .001, ω² = .28, 95% CI [.05, .47] 
#>   Test chosen from the assumption checks: see summary() or methods_text().

# A monotonic but curved relation
m <- simulate_correlation(40, rho = 0.7, distribution = "monotonic", seed = 3)
corr_test(m, x, y)
#> <writR> Spearman's rank correlation rho 
#>   x and y (pairs), n = 40
#>   S = 2869.32, p < .001, ρ = .73, 95% CI [.51, .86] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
```
