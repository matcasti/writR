# Correlations

## Two variables

[`corr_test()`](https://matcasti.github.io/writR/reference/corr_test.md)
tests the correlation between two numeric variables. Does the systolic
pressure at baseline relate to age in the `clinic` trial?

``` r

res <- corr_test(clinic, age, sbp_pre)
res
#> <writR> Pearson's product-moment correlation 
#>   age and sbp_pre (pairs), n = 120
#>   t(118) = 1.56, p = .121, r = .14, 95% CI [-.04, .31] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
plot(res)
```

![](correlations_files/figure-html/unnamed-chunk-2-1.svg)

With `type = "auto"`, Pearson’s *r* is used when both variables look
normal (Shapiro-Wilk) and Spearman’s rho otherwise. Each type has its
own interval:

| `type` | Coefficient | Test | Confidence interval |
|----|----|----|----|
| `"p"` | Pearson’s *r* | *t* test | Fisher’s *z* |
| `"np"` | Spearman’s rho (`rank.method = "spearman"`) | exact or AS 89 | Fisher’s *z* with the Bonett-Wright standard error |
| `"np"` | Kendall’s tau (`rank.method = "kendall"`) | exact or normal approximation | Fisher’s *z* with the Fieller standard error |
| `"r"` | percentage bend *r* | *t* test | percentile bootstrap |

``` r

corr_test(clinic, bmi, steps, type = "np")
#> <writR> Spearman's rank correlation rho 
#>   bmi and steps (pairs), n = 120
#>   S = 268521.26, p = .463, ρ = .07, 95% CI [-.11, .24]
corr_test(clinic, bmi, steps, type = "np", rank.method = "kendall")
#> <writR> Kendall's rank correlation tau (normal approximation) 
#>   bmi and steps (pairs), n = 120
#>   z = 0.88, p = .381, τ = .05, 95% CI [-.07, .17]
```

## When outliers pull the line

A handful of extreme points can make or break a Pearson correlation. The
percentage bend correlation (Wilcox, 1994) down-weights them. With
simulated data where the true correlation is 0.5 but a few points are
wild:

``` r

d <- simulate_correlation(n = 60, rho = 0.5, distribution = "outliers", seed = 4)
corr_test(d, x, y, type = "p")
#> <writR> Pearson's product-moment correlation 
#>   x and y (pairs), n = 60
#>   t(58) = -2.66, p = .010, r = -.33, 95% CI [-.54, -.08]
corr_test(d, x, y, type = "r", nboot = 999)
#> <writR> Percentage bend correlation 
#>   x and y (pairs), n = 60
#>   t(58) = 1.84, p = .071, rpb = .24, 95% CI [-.10, .50]
```

The bootstrap interval of the robust coefficient changes slightly from
run to run; [`set.seed()`](https://rdrr.io/r/base/Random.html) makes it
reproducible.

## Many variables

[`corr_matrix()`](https://matcasti.github.io/writR/reference/corr_matrix.md)
runs every pair with one kind of coefficient, and adjusts the *p* values
for the number of pairs (Holm’s method by default):

``` r

cm <- corr_matrix(clinic, c("age", "bmi", "sbp_pre", "sbp_post", "steps"))
cm
#> <writR> Spearman's rank correlation rho for 10 pairs; p values adjusted by Holm 
#>         x        y     r            CI      p p.adjusted   n
#>       age      bmi  0.19  [0.01, 0.36]   .039       .349 120
#>       age  sbp_pre  0.11 [-0.08, 0.28]   .250     > .999 120
#>       age sbp_post  0.10 [-0.08, 0.27]   .280     > .999 120
#>       age    steps  0.01 [-0.17, 0.19]   .939     > .999 120
#>       bmi  sbp_pre  0.04 [-0.14, 0.21]   .697     > .999 120
#>       bmi sbp_post  0.02 [-0.16, 0.20]   .798     > .999 120
#>       bmi    steps  0.07 [-0.11, 0.24]   .463     > .999 120
#>   sbp_pre sbp_post  0.87  [0.81, 0.91] < .001     < .001 120
#>   sbp_pre    steps -0.01 [-0.19, 0.17]   .942     > .999 120
#>  sbp_post    steps -0.01 [-0.18, 0.17]   .950     > .999 120
plot(cm)
```

![](correlations_files/figure-html/unnamed-chunk-5-1.svg)

The figure marks with an asterisk the pairs whose adjusted *p* value is
below .05.

## Writing it up

``` r

lablr(res)$full
#> [1] "t(118) = 1.56, p = .121, r = .14, 95% CI [-.04, .31]"
methods_text(res)$text
#> [1] "Normality of each variable was checked with the Shapiro-Wilk test (not rejected). Assumptions were judged at alpha = .05. Therefore, the association between age and sbp_pre was tested with Pearson's product-moment correlation test. The effect size was Pearson's r, with its 95% confidence interval. Analyses were run in R (version 4.6.2) with the writR package (version 2.2.1)."
report_table(cm)
#>  Effect               Test                            Statistic     p (Holm)
#>  age and bmi          Spearman's rank correlation rho S = 233574.52 .349    
#>  age and sbp_pre      Spearman's rank correlation rho S = 257523.75 > .999  
#>  age and sbp_post     Spearman's rank correlation rho S = 259376.22 > .999  
#>  age and steps        Spearman's rank correlation rho S = 285941.15 > .999  
#>  bmi and sbp_pre      Spearman's rank correlation rho S = 277650.58 > .999  
#>  bmi and sbp_post     Spearman's rank correlation rho S = 281178.25 > .999  
#>  bmi and steps        Spearman's rank correlation rho S = 268521.26 > .999  
#>  sbp_pre and sbp_post Spearman's rank correlation rho S = 37492.69  < .001  
#>  sbp_pre and steps    Spearman's rank correlation rho S = 289901.92 > .999  
#>  sbp_post and steps   Spearman's rank correlation rho S = 289650.81 > .999  
#>  Effect size 95% CI     
#>  ρ = .19     [.01, .36] 
#>  ρ = .11     [-.08, .28]
#>  ρ = .10     [-.08, .27]
#>  ρ = .01     [-.17, .19]
#>  ρ = .04     [-.14, .21]
#>  ρ = .02     [-.16, .20]
#>  ρ = .07     [-.11, .24]
#>  ρ = .87     [.81, .91] 
#>  ρ = -.01    [-.19, .17]
#>  ρ = -.01    [-.18, .17]
```

## References

Bonett, D. G., & Wright, T. A. (2000). Sample size requirements for
estimating Pearson, Kendall and Spearman correlations. *Psychometrika*,
65(1), 23-28. <https://doi.org/10.1007/BF02294183>

Kendall, M. G. (1938). A new measure of rank correlation. *Biometrika*,
30(1-2), 81-93. <https://doi.org/10.1093/biomet/30.1-2.81>

Spearman, C. (1904). The proof and measurement of association between
two things. *The American Journal of Psychology*, 15(1), 72-101.
<https://doi.org/10.2307/1412159>

Wilcox, R. R. (1994). The percentage bend correlation coefficient.
*Psychometrika*, 59(4), 601-616. <https://doi.org/10.1007/BF02294395>
