# A methods paragraph for a result

Writes what was done, and why, as a paragraph for the methods section of
a paper: the assumption checks and their outcome, the test that was
chosen, the effect size and the software, with the references to cite
(each with its DOI when it has one).

## Usage

``` r
# S3 method for class 'writR_models'
methods_text(x, software = TRUE, ...)

methods_text(x, software = TRUE, ...)

# Default S3 method
methods_text(x, software = TRUE, ...)

# S3 method for class 'writR'
methods_text(x, software = TRUE, ...)

# S3 method for class 'writR_aov'
methods_text(x, software = TRUE, ...)

# S3 method for class 'writR_pairwise'
methods_text(x, software = TRUE, ...)

# S3 method for class 'writR_pairs'
methods_text(x, software = TRUE, ...)

# S3 method for class 'writR_corr'
methods_text(x, software = TRUE, ...)

# S3 method for class 'writR_many'
methods_text(x, software = TRUE, ...)

# S3 method for class 'list'
methods_text(x, software = TRUE, ...)

# S3 method for class 'writR_report'
methods_text(x, software = TRUE, ...)

# S3 method for class 'writR_reg'
methods_text(x, software = TRUE, ...)
```

## Arguments

- x:

  A result of
  [`one_sample()`](https://matcasti.github.io/writR/reference/one_sample.md),
  [`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md),
  [`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md),
  [`rm_anova()`](https://matcasti.github.io/writR/reference/rm_anova.md),
  [`contingency()`](https://matcasti.github.io/writR/reference/contingency.md),
  [`autest()`](https://matcasti.github.io/writR/reference/autest.md),
  [`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md),
  [`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md)
  or
  [`pairs_two_sample()`](https://matcasti.github.io/writR/reference/pairs_two_sample.md).

- software:

  `TRUE` (default) adds a sentence on the R and writR versions.

- ...:

  Not used; unknown arguments give a warning.

## Value

A list of class `writR_methods` with `text` (the paragraph) and
`references` (a character vector, one reference per element). It prints
both.

## See also

[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md) for the
results text,
[summary()](https://matcasti.github.io/writR/reference/writR-result.md).

## Examples

``` r
res <- two_sample(ToothGrowth, supp, len)
methods_text(res)
#> Normality of each group was checked with the Shapiro-Wilk test
#> (rejected in at least one group). Assumptions were judged at alpha =
#> .05. Therefore, the response len was compared across the levels of supp
#> with the Wilcoxon rank sum exact test. The effect size was the
#> rank-biserial correlation, with its 95% confidence interval. Analyses
#> were run in R (version 4.6.2) with the writR package (version 2.0.0).
#> 
#> References
#> - Ben-Shachar, M. S., Ludecke, D., & Makowski, D. (2020). effectsize: Estimation of effect size indices and standardized parameters. Journal of Open Source Software, 5(56), 2815. https://doi.org/10.21105/joss.02815
#> - Castillo-Aguilar, M. (2026). writR: Inferential statistics and reporting in APA style (R package version 2.0.0). https://doi.org/10.5281/zenodo.4603838
#> - Kerby, D. S. (2014). The simple difference formula: An approach to teaching nonparametric correlation. Comprehensive Psychology, 3, 11.IT.3.1. https://doi.org/10.2466/11.IT.3.1
#> - Mann, H. B., & Whitney, D. R. (1947). On a test of whether one of two random variables is stochastically larger than the other. The Annals of Mathematical Statistics, 18(1), 50-60. https://doi.org/10.1214/aoms/1177730491
#> - R Core Team. (2026). R: A language and environment for statistical computing (Version 4.6.2). R Foundation for Statistical Computing. https://www.R-project.org/
#> - Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). Biometrika, 52(3-4), 591-611. https://doi.org/10.1093/biomet/52.3-4.591
#> - Wilcoxon, F. (1945). Individual comparisons by ranking methods. Biometrics Bulletin, 1(6), 80-83. https://doi.org/10.2307/3001968

methods_text(k_sample(stroop, time, score, rowid = subject, paired = TRUE))
#> Normality of each group was checked with the Shapiro-Wilk test (not
#> rejected). Assumptions were judged at alpha = .05. Therefore, the
#> response score was compared across the levels of time with the repeated
#> measures ANOVA with Huynh-Feldt correction. Measurements were paired
#> within subjects. Because Mauchly's test showed a violation of
#> sphericity, degrees of freedom were corrected with the Huynh-Feldt
#> epsilon. The effect size was partial omega squared, with its 95%
#> confidence interval. Analyses were run in R (version 4.6.2) with the
#> writR package (version 2.0.0).
#> 
#> References
#> - Ben-Shachar, M. S., Ludecke, D., & Makowski, D. (2020). effectsize: Estimation of effect size indices and standardized parameters. Journal of Open Source Software, 5(56), 2815. https://doi.org/10.21105/joss.02815
#> - Castillo-Aguilar, M. (2026). writR: Inferential statistics and reporting in APA style (R package version 2.0.0). https://doi.org/10.5281/zenodo.4603838
#> - Huynh, H., & Feldt, L. S. (1976). Estimation of the Box correction for degrees of freedom from sample data in randomized block and split-plot designs. Journal of Educational Statistics, 1(1), 69-82. https://doi.org/10.3102/10769986001001069
#> - Mauchly, J. W. (1940). Significance test for sphericity of a normal n-variate distribution. The Annals of Mathematical Statistics, 11(2), 204-209. https://doi.org/10.1214/aoms/1177731915
#> - Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared statistics: Measures of effect size for some common research designs. Psychological Methods, 8(4), 434-447. https://doi.org/10.1037/1082-989X.8.4.434
#> - R Core Team. (2026). R: A language and environment for statistical computing (Version 4.6.2). R Foundation for Statistical Computing. https://www.R-project.org/
#> - Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). Biometrika, 52(3-4), 591-611. https://doi.org/10.1093/biomet/52.3-4.591
```
