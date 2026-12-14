# Categorical data

[`contingency()`](https://matcasti.github.io/writR/reference/contingency.md)
tests the association between two categorical variables, the
distribution of one, or the change of a yes/no answer measured twice.

## Two variables

Were smokers equally common in both arms of the `clinic` trial?

``` r

res <- contingency(clinic, smoker, arm)
res
#> <writR> Pearson's Chi-squared test with Yates' continuity correction 
#>   smoker by arm, n = 120
#>   χ²(1) = 0.86, p = .354, V = .05, 95% CI [.00, .27] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
plot(res)
```

![](categorical_files/figure-html/unnamed-chunk-2-1.svg)

With `type = "auto"` writR uses Pearson’s chi-squared test when every
expected count is at least 5 (Cochran’s rule) and Fisher’s exact test
otherwise. The effect size is Cramer’s *V*, or the odds ratio when
Fisher’s test is used on a 2 x 2 table.

``` r

contingency(mtcars, am, vs)
#> <writR> Pearson's Chi-squared test with Yates' continuity correction 
#>   am by vs, n = 32
#>   χ²(1) = 0.35, p = .556, V = .00, 95% CI [.00, .49] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
contingency(clinic, smoker, arm, type = "exact")
#> <writR> Fisher's exact test 
#>   smoker by arm, n = 120
#>   p = .354, OR = 0.58, 95% CI [0.20, 1.60]
```

## One variable: goodness of fit

Without a second variable, the counts are compared with the proportions
in `ratio` (equal by default). Were men and women recruited in equal
numbers?

``` r

contingency(clinic, sex)
#> <writR> Chi-squared test for given probabilities 
#>   sex, n = 120
#>   χ²(1) = 3.33, p = .068, C = .16, 95% CI [.00, .33]
contingency(clinic, sex, ratio = c(0.55, 0.45))
#> <writR> Chi-squared test for given probabilities 
#>   sex, n = 120
#>   χ²(1) = 0.54, p = .463, C = .07, 95% CI [.00, .24]
```

## The same people, asked twice

With `paired = TRUE`, the two variables are the same yes/no question
asked twice, and McNemar’s test asks whether the answers changed. In
`approval`, 1600 voters rated a politician twice:

``` r

res <- contingency(approval, first, second, paired = TRUE)
res
#> <writR> McNemar's Chi-squared test with continuity correction 
#>   first then second, n = 1600 subjects
#>   χ²(1) = 16.82, p < .001, g = .14, 95% CI [.07, .19]
plot(res)
```

![](categorical_files/figure-html/unnamed-chunk-5-1.svg)

The effect size is Cohen’s *g*, the distance from .5 of the proportion
of changes that went one way.

## Writing it up

``` r

lablr(contingency(clinic, smoker, arm), markdown = TRUE)$full
#> [1] "$\\chi^2_{~Pearson}$(1) = 0.86, *p* = .354, $V_{~Cramer}$ = .05, 95% CI [.00, .27]"
methods_text(contingency(clinic, smoker, arm))$text
#> [1] "Expected counts were at least 5 in every cell. Assumptions were judged at alpha = .05. Therefore, the association between smoker and arm was tested with the Pearson's Chi-squared test with Yates' continuity correction. The effect size was Cramer's V (bias-adjusted), with its 95% confidence interval. Analyses were run in R (version 4.6.2) with the writR package (version 2.0.0)."
```

## References

Cochran, W. G. (1954). Some methods for strengthening the common
chi-squared tests. *Biometrics*, 10(4), 417-451.
<https://doi.org/10.2307/3001616>

Fisher, R. A. (1922). On the interpretation of chi-squared from
contingency tables, and the calculation of P. *Journal of the Royal
Statistical Society*, 85(1), 87-94. <https://doi.org/10.2307/2340521>

McNemar, Q. (1947). Note on the sampling error of the difference between
correlated proportions or percentages. *Psychometrika*, 12(2), 153-157.
<https://doi.org/10.1007/BF02295996>
