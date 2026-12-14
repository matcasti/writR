# Correlation between two numeric variables

Tests the association between two numeric variables and reports the
correlation coefficient with its confidence interval, in the same result
format as the other tests of the package.

## Usage

``` r
corr_test(
  data,
  x,
  y,
  type = "auto",
  rank.method = "spearman",
  beta = 0.2,
  nboot = 599L,
  alternative = "two.sided",
  conf.level = 0.95,
  character.only = FALSE,
  ...
)
```

## Arguments

- data:

  A data frame.

- x, y:

  The two numeric variables, as bare names or (with
  `character.only = TRUE`) as strings.

- type:

  `"auto"` (default), `"p"` (parametric), `"np"` (rank based) or `"r"`
  (robust). Longer spellings such as `"parametric"` are accepted.

- rank.method:

  For `type = "np"`: `"spearman"` (default) or `"kendall"`.

- beta:

  Bending constant of the percentage bend correlation, between 0 and
  0.5. Default `0.2`.

- nboot:

  Bootstrap samples for the confidence interval of the percentage bend
  correlation. Default `599`, the value recommended by Wilcox for a 95%
  interval.

- alternative:

  `"two.sided"` (default), `"greater"` (positive association) or
  `"less"` (negative association).

- conf.level:

  Confidence level of the interval. Default `0.95`.

- character.only:

  `TRUE` to give `x` and `y` as strings.

- ...:

  Not used; misspelled arguments are reported.

## Value

A [writR
result](https://matcasti.github.io/writR/reference/writR-result.md).
`statistic` is t (Pearson, percentage bend), S (Spearman), T or z
(Kendall); `estimate` is the correlation and `attr(, "data")` holds the
complete pairs.

## Details

|  |  |  |  |
|----|----|----|----|
| `type` | Test | Coefficient | Confidence interval |
| `"p"` | Pearson's t test | Pearson's r | Fisher's z (exact under normality) |
| `"np"` | Spearman's (or Kendall's) rank test | rho (or tau) | Fisher's z with the Bonett-Wright (or Fieller) variance |
| `"r"` | Percentage bend test | percentage bend r | Percentile bootstrap |

With `type = "auto"` (default) both variables are checked with the
Shapiro-Wilk test: Pearson's correlation is used when neither departs
from normality, and Spearman's otherwise.

Spearman's and Kendall's p values are exact for small samples without
ties (as in
[`stats::cor.test()`](https://rdrr.io/r/stats/cor.test.html)); the
statistic is then Spearman's S or Kendall's T, and the standard normal z
otherwise. The confidence interval is always two-sided, also for a
one-sided test.

## References

Pearson, K. (1895). Notes on regression and inheritance in the case of
two parents. *Proceedings of the Royal Society of London*, 58, 240-242.
[doi:10.1098/rspl.1895.0041](https://doi.org/10.1098/rspl.1895.0041)

Spearman, C. (1904). The proof and measurement of association between
two things. *The American Journal of Psychology*, 15(1), 72-101.
[doi:10.2307/1412159](https://doi.org/10.2307/1412159)

Kendall, M. G. (1938). A new measure of rank correlation. *Biometrika*,
30(1-2), 81-93.
[doi:10.1093/biomet/30.1-2.81](https://doi.org/10.1093/biomet/30.1-2.81)

Bonett, D. G., & Wright, T. A. (2000). Sample size requirements for
estimating Pearson, Kendall and Spearman correlations. *Psychometrika*,
65(1), 23-28.
[doi:10.1007/BF02294183](https://doi.org/10.1007/BF02294183)

Wilcox, R. R. (1994). The percentage bend correlation coefficient.
*Psychometrika*, 59(4), 601-616.
[doi:10.1007/BF02294395](https://doi.org/10.1007/BF02294395)

## See also

[`corr_matrix()`](https://matcasti.github.io/writR/reference/corr_matrix.md)
for every pair of several variables,
[`simulate_correlation()`](https://matcasti.github.io/writR/reference/simulate.md)
for practice data,
[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md),
[`plot.writR()`](https://matcasti.github.io/writR/reference/plot.writR.md).

## Examples

``` r
res <- corr_test(mtcars, wt, mpg)
res
#> <writR> Pearson's product-moment correlation 
#>   wt and mpg (pairs), n = 32
#>   t(30) = -9.56, p < .001, r = -.87, 95% CI [-.93, -.74] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
lablr(res)$full
#> [1] "t(30) = -9.56, p < .001, r = -.87, 95% CI [-.93, -.74]"

# Rank correlation with Kendall's tau
corr_test(mtcars, wt, mpg, type = "np", rank.method = "kendall")
#> <writR> Kendall's rank correlation tau (normal approximation) 
#>   wt and mpg (pairs), n = 32
#>   z = -5.80, p < .001, τ = -.73, 95% CI [-.82, -.59] 

# Robust to outliers in both variables
corr_test(mtcars, hp, qsec, type = "r", nboot = 200)
#> <writR> Percentage bend correlation 
#>   hp and qsec (pairs), n = 32
#>   t(30) = -5.28, p < .001, rpb = -.69, 95% CI [-.85, -.45] 
```
