
<!-- README.md is generated from README.Rmd. Please edit that file -->

# writR <img src="man/figures/logo.png" align="right" height="139" alt="writR logo" />

<!-- badges: start -->

[![R-CMD-check](https://github.com/matcasti/writR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/matcasti/writR/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/matcasti/writR/graph/badge.svg)](https://app.codecov.io/gh/matcasti/writR)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.4603838.svg)](https://doi.org/10.5281/zenodo.4603838)
<!-- badges: end -->

writR checks the assumptions of the usual inferential tests, runs the
one that fits the data (or the one you choose), and writes the result
the way a journal expects it: the numbers in APA style, an effect size
with its confidence interval, a figure, a table and a methods paragraph
with references.

- **Compare groups**: one, two or more groups, independent or repeated
  measures, with parametric, rank-based and robust tests (`autest()`,
  `one_sample()`, `two_sample()`, `k_sample()`, `rm_anova()`), factorial
  and mixed ANOVA (`aov_r()`), post-hoc comparisons (`pairwise_test()`)
  and equivalence tests (`equivalence_test()`).
- **Relate variables**: correlations and correlation matrices
  (`corr_test()`, `corr_matrix()`) and contingency tables
  (`contingency()`).
- **Regression and models**: simple, multiple and polynomial regression
  or any model formula (`linear_reg()`), linear mixed models with random
  intercepts and slopes for grouped and repeated data (`mixed_reg()`,
  with marginal and conditional R squared and the ICC), growth,
  saturation and decay curves (`nonlinear_reg()`) and the comparison of
  competing models (`compare_models()`), with their checks, standardized
  coefficients and robust standard errors when the variance is not
  constant; built for large data.
- **From data to paper**: the sentence of the results section
  (`results_text()`), a methods paragraph with references
  (`methods_text()`), tables for papers (`desc_table()`, `table_one()`,
  `report_table()`), figures (`plot()`) and all of them in one Word,
  HTML or Markdown document (`write_report()`).
- **Prepare the data**: repeated measures from one column per time to
  one row per time (`to_long()`) and variable labels from SPSS, Stata or
  SAS files (`var_labels()`).
- **Teach**: data with a known truth (`simulate_groups()`,
  `simulate_correlation()`) and a simulated trial (`clinic`).

Every number is checked against the reference implementation (base R,
afex, emmeans, effectsize, WRS2, PMCMRplus, sandwich, lmtest, car, lme4,
lmerTest and pbkrtest); the [validation
article](https://matcasti.github.io/writR/articles/validation.html)
shows each comparison.

Documentation, articles and a visual tour are at
<https://matcasti.github.io/writR/>.

## Installation

``` r
# install.packages("remotes")
remotes::install_github("matcasti/writR")
```

New to R? [From a spreadsheet to your
thesis](https://matcasti.github.io/writR/articles/beginners.html) goes
from installing R to a Word document, step by step. Your own data come
in with `read_data("my_data.xlsx")`, which reads Excel, csv, SPSS, Stata
and SAS files, decimal commas and missing-value codes included.

## Example

Was systolic blood pressure lower after 12 weeks of exercise than with
usual care? `clinic` is a simulated trial that ships with the package.

``` r
library(writR)
res <- two_sample(clinic, arm, sbp_post)
res
#> <writR> Two Sample t-test 
#>   sbp_post by arm, n = 120
#>   t(118) = 2.70, p = .008, g = 0.49, 95% CI [0.13, 0.85] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
```

The groups looked normal and had similar variances, so writR ran
Student’s *t* test and reported Hedges’ *g*. The result goes into the
sentence of the results section, a figure and a methods paragraph:

``` r
results_text(res)
#> sbp_post was significantly higher in control (M = 148.6, SD = 17.0)
#> than in exercise (M = 141.0, SD = 13.6), t(118) = 2.70, p = .008, g =
#> 0.49, 95% CI [0.13, 0.85].
```

``` r
plot(res)
```

<img src="man/figures/README-plot-1.png" alt="" width="100%" />

``` r
methods_text(res)
#> Normality of each group was checked with the Shapiro-Wilk test (not
#> rejected). Homogeneity of variances was checked with Levene's test
#> centred on the median (not rejected). Assumptions were judged at alpha
#> = .05. Therefore, the response sbp_post was compared across the levels
#> of arm with the two-sample t-test. The effect size was Hedges' g
#> (bias-corrected standardized mean difference), with its 95% confidence
#> interval. Analyses were run in R (version 4.6.1) with the writR package
#> (version 2.2.2).
#> 
#> References
#> - Ben-Shachar, M. S., Ludecke, D., & Makowski, D. (2020). effectsize: Estimation of effect size indices and standardized parameters. Journal of Open Source Software, 5(56), 2815. https://doi.org/10.21105/joss.02815
#> - Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of variances. Journal of the American Statistical Association, 69(346), 364-367. https://doi.org/10.1080/01621459.1974.10482955
#> - Castillo-Aguilar, M. (2026). writR: Inferential statistics and reporting in APA style (R package version 2.2.2). https://doi.org/10.5281/zenodo.4603838
#> - Hedges, L. V. (1981). Distribution theory for Glass's estimator of effect size and related estimators. Journal of Educational Statistics, 6(2), 107-128. https://doi.org/10.3102/10769986006002107
#> - R Core Team. (2026). R: A language and environment for statistical computing (Version 4.6.1). R Foundation for Statistical Computing. https://www.R-project.org/
#> - Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). Biometrika, 52(3-4), 591-611. https://doi.org/10.1093/biomet/52.3-4.591
#> - Student. (1908). The probable error of a mean. Biometrika, 6(1), 1-25. https://doi.org/10.1093/biomet/6.1.1
```

The first table of a paper, with a test for each variable:

``` r
table_one(clinic, arm, c(age, sex, bmi, activity, steps))
#>  Variable Level    control (n = 60)           exercise (n = 60)         
#>  age               M = 57.2, SD = 9.9         M = 59.4, SD = 8.1        
#>  sex      female   39 (65.0%)                 31 (51.7%)                
#>           male     21 (35.0%)                 29 (48.3%)                
#>  bmi               M = 28.8, SD = 4.1         M = 28.6, SD = 3.1        
#>  activity low      28 (46.7%)                 27 (45.0%)                
#>           moderate 24 (40.0%)                 21 (35.0%)                
#>           high     8 (13.3%)                  12 (20.0%)                
#>  steps             Mdn = 5741.0, IQR = 4338.0 Mdn = 7176.0, IQR = 6308.2
#>  Test                                 Statistic      p (Holm) Effect size
#>  Two-sample t-test                    t(118) = -1.37 .692     g = -0.25  
#>  Chi-squared test (Yates' correction) χ²(1) = 1.68   .692     V = .10    
#>                                                                          
#>  Two-sample t-test                    t(118) = 0.28  > .999   g = 0.05   
#>  Chi-squared test                     χ²(2) = 1.02   > .999   V = .00    
#>                                                                          
#>                                                                          
#>  Wilcoxon rank sum test               ln(W) = 7.23   .144     r = -.23
```

And everything in one Word document, ready to edit:

``` r
write_report("Baseline characteristics" = table_one(clinic, arm, c(age, sex, bmi)),
             "Systolic pressure after 12 weeks" = res,
             file = "report.docx")
```

## Citation

``` r
citation("writR")
To cite package 'writR' in publications use:

  Castillo-Aguilar, M. (2026). writR: Inferential statistics and
  reporting in APA style. R package version 2.2.2.
  https://doi.org/10.5281/zenodo.4603838

A BibTeX entry for LaTeX users is

  @Manual{,
    title = {{writR}: Inferential Statistics and Reporting in {APA} Style},
    author = {Matías Castillo-Aguilar},
    year = {2026},
    note = {R package version 2.2.2},
    doi = {10.5281/zenodo.4603838},
    url = {https://matcasti.github.io/writR/},
  }
```

## Contributing

Please read the [contributing
guide](https://github.com/matcasti/writR/blob/main/.github/CONTRIBUTING.md)
and the [style
guide](https://matcasti.github.io/writR/articles/style-guide.html). This
project follows a [code of
conduct](https://github.com/matcasti/writR/blob/main/.github/CODE_OF_CONDUCT.md).
