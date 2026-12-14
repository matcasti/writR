# How writR chooses a test

Every test function in writR has a `type` argument. With
`type = "auto"`, the default, writR runs the usual checks of the
parametric test and falls back to a rank-based test when they fail. This
page shows each decision, so you know what will happen before you run
it, and how to report it.

## The decision, step by step

| Your data | Check | If it holds | If it fails |
|----|----|----|----|
| One numeric variable | Shapiro-Wilk on the values | one-sample *t* test | Wilcoxon signed-rank test |
| Two independent groups | Shapiro-Wilk in each group | Levene’s test decides Student’s or Welch’s *t* | Wilcoxon rank-sum (Mann-Whitney) |
| Two paired measures | Shapiro-Wilk on the differences | paired *t* test | Wilcoxon signed-rank test |
| Three or more independent groups | Shapiro-Wilk in each group | Levene’s test decides Fisher’s or Welch’s ANOVA | Kruskal-Wallis |
| Three or more repeated measures | Shapiro-Wilk in each condition | repeated-measures ANOVA, corrected if Mauchly’s test rejects sphericity | Friedman |
| Two numeric variables | Shapiro-Wilk on each | Pearson’s *r* | Spearman’s rho |
| Two categorical variables | expected counts (Cochran’s rule) | Pearson’s chi-squared | Fisher’s exact test |
| One categorical variable, measured twice |  | McNemar’s test |  |

Levene’s test is centred on the median (the Brown-Forsythe version),
which is far less fooled by skewed data than the original. Bartlett’s
test is not used because it is itself sensitive to non-normality.

[`autest()`](https://matcasti.github.io/writR/reference/autest.md) adds
one more step at the start: it looks at the response and the grouping
column and calls
[`one_sample()`](https://matcasti.github.io/writR/reference/one_sample.md),
[`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md),
[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
or
[`contingency()`](https://matcasti.github.io/writR/reference/contingency.md).

## See the checks

[`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md)
runs the checks without the test:

``` r

check_assumptions(ToothGrowth, supp, len)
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

and [`summary()`](https://rdrr.io/r/base/summary.html) of any result
shows the checks that led to it:

``` r

res <- autest(iris, Species, Sepal.Width)
summary(res)
#> <writR> Fisher's ANOVA 
#> 
#>              y       x statistic    df df.error      p.value         method
#>         <char>  <char>     <num> <num>    <num>        <num>         <char>
#> 1: Sepal.Width Species  49.16004     2      147 4.492017e-17 Fisher's ANOVA
#>     estimate conf.level  conf.low conf.high              effectsize n_obs
#>        <num>      <num>     <num>     <num>                  <char> <int>
#> 1: 0.3910362       0.95 0.2708678 0.4910782 Omega-squared (partial)   150
#> 
#> Assumption checks
#> Index: <check>
#>        check      group                                  test statistic
#>       <char>     <char>                                <char>     <num>
#> 1: normality     setosa                          Shapiro-Wilk 0.9717195
#> 2: normality versicolor                          Shapiro-Wilk 0.9741333
#> 3: normality  virginica                          Shapiro-Wilk 0.9673905
#> 4:  variance       <NA> Levene's test (centred on the median) 0.5902116
#>      p.value    met   note
#>        <num> <lgcl> <char>
#> 1: 0.2715264   TRUE   <NA>
#> 2: 0.3379951   TRUE   <NA>
#> 3: 0.1808960   TRUE   <NA>
#> 4: 0.5555179   TRUE   <NA>
#> 
#> Report: F(2, 147) = 49.16, p < .001, ω² = .39, 95% CI [.27, .49] 
#> 
#> Methods: Normality of each group was checked with the Shapiro-Wilk test (not rejected). Homogeneity of variances was checked with Levene's test (centred on the median) (not rejected). Assumptions were judged at alpha = .05. Therefore, the response Sepal.Width was compared across the levels of Species with the Fisher's ANOVA. The effect size was partial omega squared, with its 95% confidence interval.
```

## Reporting the choice

[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
says which checks were run and what they found, and lists their
references, so a reader can follow the choice:

``` r

methods_text(res)
#> Normality of each group was checked with the Shapiro-Wilk test (not
#> rejected). Homogeneity of variances was checked with Levene's test
#> (centred on the median) (not rejected). Assumptions were judged at
#> alpha = .05. Therefore, the response Sepal.Width was compared across
#> the levels of Species with the Fisher's ANOVA. The effect size was
#> partial omega squared, with its 95% confidence interval. Analyses were
#> run in R (version 4.6.2) with the writR package (version 2.0.0).
#> 
#> References
#> - Ben-Shachar, M. S., Ludecke, D., & Makowski, D. (2020). effectsize: Estimation of effect size indices and standardized parameters. Journal of Open Source Software, 5(56), 2815. https://doi.org/10.21105/joss.02815
#> - Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of variances. Journal of the American Statistical Association, 69(346), 364-367. https://doi.org/10.1080/01621459.1974.10482955
#> - Castillo-Aguilar, M. (2026). writR: Inferential statistics and reporting in APA style. R package version 2.0.0. https://doi.org/10.5281/zenodo.4603838
#> - Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared statistics: Measures of effect size for some common research designs. Psychological Methods, 8(4), 434-447. https://doi.org/10.1037/1082-989X.8.4.434
#> - R Core Team. (2024). R: A language and environment for statistical computing. R Foundation for Statistical Computing. https://www.R-project.org/
#> - Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). Biometrika, 52(3-4), 591-611. https://doi.org/10.1093/biomet/52.3-4.591
```

When you name the test yourself (`type = "p"`, `"np"` or `"r"`), writR
does not run the checks and the paragraph says only which test you used.

## Should you let the data choose?

Choosing the test from the same data is common and journals accept it,
but it has a cost: the error rates of the two-step procedure are not
exactly those of either test, and the checks have little power in small
samples and too much in large ones. Three good practices:

- **Plan the test when you can.** If a protocol or a preregistration
  names the test, use that `type`, and report the checks as description
  only.
- **Look at the data.**
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) shows every
  point; a Shapiro-Wilk *p* value is not a substitute for a look.
- **Prefer a robust test when in doubt.** `type = "r"` compares trimmed
  means, keeps most of the power of the *t* test with normal data and
  loses little with skewed data or outliers (Wilcox, 2017).

``` r

two_sample(ToothGrowth, supp, len, type = "r")
#> <writR> Yuen's test on trimmed means for independent samples 
#>   len by supp, n = 60
#>   t(33.49) = 2.29, p = .029, dR = 0.64, 95% CI [0.03, 1.37]
```

## The significance level of the checks

The checks are judged at alpha = .05, the level most papers report. The
lower-level helpers take another level if you need one:

``` r

is_normal(ToothGrowth$len, alpha = 0.01)
#> [1] TRUE
is_var_equal(ToothGrowth$len, ToothGrowth$supp)
#> [1] TRUE
```

## References

Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of
variances. *Journal of the American Statistical Association*, 69(346),
364-367. <https://doi.org/10.1080/01621459.1974.10482955>

Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for
normality (complete samples). *Biometrika*, 52(3-4), 591-611.
<https://doi.org/10.1093/biomet/52.3-4.591>

Wilcox, R. R. (2017). *Introduction to robust estimation and hypothesis
testing* (4th ed.). Academic Press.
