# A table of groups for a paper ("Table 1")

Describes every variable of `vars` in each level of `x` and adds the
test that compares the groups, its p value and effect size: the usual
first table of a paper. Numeric variables are described as in
[`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md)
(mean and SD, or median and IQR when a group departs from normality),
categorical variables as counts and percentages.

## Usage

``` r
table_one(
  data,
  x,
  vars = NULL,
  type = "auto",
  digits = 1,
  p.adjust.method = "none",
  markdown = FALSE,
  ...
)
```

## Arguments

- data:

  A data frame.

- x:

  Name of the grouping variable, as a string.

- vars:

  Names of the response variables, as a character vector. Defaults to
  every column except `x` and `rowid`.

- type:

  Test family: `"auto"` (default), `"p"` (parametric), `"np"`
  (non-parametric) or `"r"` (robust). Longer spellings such as
  `"parametric"` are accepted.

- digits:

  Decimals of the descriptive statistics. Default `1`.

- p.adjust.method:

  Method of [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html)
  across the variables. Default `"none"`, as usual for a descriptive
  table; use `"holm"` when the variables answer one question together.

- markdown:

  `TRUE` writes the test labels for R Markdown or Quarto.

- ...:

  Further arguments for the tests, such as `test.value` or `conf.level`.

## Value

A `writR_report` data frame with columns `Variable`, `Level`, one column
per group, `Test`, `Statistic`, `p` and `Effect size`, ready for
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html) or a word
processor. The tests are in `attr(, "tests")`.

## See also

[`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md),
[`test_many()`](https://matcasti.github.io/writR/reference/test_many.md),
[`report_table()`](https://matcasti.github.io/writR/reference/report_table.md).

## Examples

``` r
t1 <- table_one(clinic, "arm", c("age", "sex", "bmi", "smoker", "activity", "sbp_pre"))
t1
#>  Variable Level    control              exercise            
#>  age               M = 57.2, SD = 9.9   M = 59.4, SD = 8.1  
#>  sex      female   39 (65.0%)           31 (51.7%)          
#>           male     21 (35.0%)           29 (48.3%)          
#>  bmi               M = 28.8, SD = 4.1   M = 28.6, SD = 3.1  
#>  smoker   no       46 (76.7%)           51 (85.0%)          
#>           yes      14 (23.3%)           9 (15.0%)           
#>  activity low      28 (46.7%)           27 (45.0%)          
#>           moderate 24 (40.0%)           21 (35.0%)          
#>           high     8 (13.3%)            12 (20.0%)          
#>  sbp_pre           M = 151.3, SD = 14.0 M = 151.9, SD = 11.2
#>  Test                                                         Statistic     
#>  Two Sample t-test                                            t(118) = -1.37
#>  Pearson's Chi-squared test with Yates' continuity correction χ²(1) = 1.68  
#>                                                                             
#>  Two Sample t-test                                            t(118) = 0.28 
#>  Pearson's Chi-squared test with Yates' continuity correction χ²(1) = 0.86  
#>                                                                             
#>  Pearson's Chi-squared test                                   χ²(2) = 1.02  
#>                                                                             
#>                                                                             
#>  Two Sample t-test                                            t(118) = -0.26
#>  p    Effect size
#>  .173 g = -0.25  
#>  .195 V = .10    
#>                  
#>  .778 g = 0.05   
#>  .354 V = .05    
#>                  
#>  .601 V = .00    
#>                  
#>                  
#>  .796 g = -0.05  
methods_text(t1)
#> For each variable, normality with the Shapiro-Wilk test, homogeneity of
#> variances with Levene's test (median-centred) and expected cell counts
#> were checked (alpha = .05), and the test was chosen from these checks.
#> The difference between the levels of arm was tested with the Pearson's
#> Chi-squared test for activity, the Pearson's Chi-squared test with
#> Yates' continuity correction for sex and smoker and the Two Sample
#> t-test for age, bmi and sbp_pre. Effect sizes were Hedges' g
#> (bias-corrected standardized mean difference) and Cramer's V
#> (bias-adjusted), with 95% confidence intervals. Analyses were run in R
#> (version 4.6.2) with the writR package (version 2.0.0).
#> 
#> References
#> - Ben-Shachar, M. S., Ludecke, D., & Makowski, D. (2020). effectsize: Estimation of effect size indices and standardized parameters. Journal of Open Source Software, 5(56), 2815. https://doi.org/10.21105/joss.02815
#> - Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of variances. Journal of the American Statistical Association, 69(346), 364-367. https://doi.org/10.1080/01621459.1974.10482955
#> - Castillo-Aguilar, M. (2026). writR: Inferential statistics and reporting in APA style. R package version 2.0.0. https://doi.org/10.5281/zenodo.4603838
#> - Cochran, W. G. (1954). Some methods for strengthening the common chi-squared tests. Biometrics, 10(4), 417-451. https://doi.org/10.2307/3001616
#> - Hedges, L. V. (1981). Distribution theory for Glass's estimator of effect size and related estimators. Journal of Educational Statistics, 6(2), 107-128. https://doi.org/10.3102/10769986006002107
#> - Pearson, K. (1900). On the criterion that a given system of deviations from the probable in the case of a correlated system of variables is such that it can be reasonably supposed to have arisen from random sampling. Philosophical Magazine, 50(302), 157-175. https://doi.org/10.1080/14786440009463897
#> - R Core Team. (2024). R: A language and environment for statistical computing. R Foundation for Statistical Computing. https://www.R-project.org/
#> - Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). Biometrika, 52(3-4), 591-611. https://doi.org/10.1093/biomet/52.3-4.591
#> - Student. (1908). The probable error of a mean. Biometrika, 6(1), 1-25. https://doi.org/10.1093/biomet/6.1.1

# In R Markdown or Quarto
if (requireNamespace("knitr", quietly = TRUE))
  knitr::kable(table_one(clinic, "arm", c("age", "sex"), markdown = TRUE))
#> 
#> 
#> |Variable |Level  |control            |exercise           |Test                                                         |Statistic                     |p    |Effect size           |
#> |:--------|:------|:------------------|:------------------|:------------------------------------------------------------|:-----------------------------|:----|:---------------------|
#> |age      |       |M = 57.2, SD = 9.9 |M = 59.4, SD = 8.1 |Two Sample t-test                                            |$t_{~Student}$(118) = -1.37   |.173 |$g_{~Hedges}$ = -0.25 |
#> |sex      |female |39 (65.0%)         |31 (51.7%)         |Pearson's Chi-squared test with Yates' continuity correction |$\chi^2_{~Pearson}$(1) = 1.68 |.195 |$V_{~Cramer}$ = .10   |
#> |         |male   |21 (35.0%)         |29 (48.3%)         |                                                             |                              |     |                      |
```
