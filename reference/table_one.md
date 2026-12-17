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
  p.adjust.method = "holm",
  overall = FALSE,
  consistent = FALSE,
  ci = FALSE,
  markdown = FALSE,
  lang = getOption("writR.lang", "en"),
  character.only = FALSE,
  ...
)
```

## Arguments

- data:

  A data frame.

- x:

  The grouping variable, with or without quotes.

- vars:

  The response variables, with or without quotes: `c(age, bmi)`,
  `c("age", "bmi")` or a range such as `age:bmi`. Defaults to every
  column except `x`, `rowid` and identifiers (text columns, or columns
  named `id`, with a different value in each row).

- type:

  Test family: `"auto"` (default), `"p"` (parametric), `"np"`
  (non-parametric) or `"r"` (robust). Longer spellings such as
  `"parametric"` are accepted.

- digits:

  Decimals of the descriptive statistics. Default `1`.

- p.adjust.method:

  Method of [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html)
  across the variables. Default `"holm"`, as in the other functions that
  make several tests; use `"none"` for unadjusted p values.

- overall:

  `TRUE` adds a column with the whole sample.

- consistent:

  With `type = "auto"`, `TRUE` uses one family of tests for all the
  numeric variables: rank-based tests for all of them when the checks
  lead away from the parametric test for any one, parametric tests
  otherwise. A table then describes every numeric variable in the same
  way (median and IQR, or mean and SD). The checks are kept with each
  result. Default `FALSE`: each test is chosen from its own checks.

- ci:

  `TRUE` adds a column with the confidence interval of the effect size.
  Default `FALSE`.

- markdown:

  `TRUE` writes the test labels for R Markdown or Quarto.

- lang:

  Language of the text: `"en"` (English, the default) or `"es"`
  (Spanish). Defaults to the option `writR.lang`, so
  `options(writR.lang = "es")` sets it once for every call; see
  [writR-lang](https://matcasti.github.io/writR/reference/writR-lang.md).

- character.only:

  If `TRUE`, `y` is taken as a character string. Useful inside functions
  and loops.

- ...:

  Further arguments for the tests, such as `test.value` or `conf.level`.

## Value

A `writR_report` data frame with columns `Variable`, `Level`, one column
per group, `Test`, `Statistic`, `p` (`p (Holm)` and so on when the p
values are adjusted), `Effect size` and, with `ci = TRUE`, the
confidence interval (`95% CI`), ready for
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html) or a word
processor. The tests are in `attr(, "tests")`; variables left out are
listed, with the reason, in `attr(, "info")$dropped`.

## Details

With `consistent = TRUE` every numeric variable is described and tested
in the same way (see
[`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)).
A variable that cannot be compared across the groups (with no values in
one of them, say) is left out with a message, and the rest of the table
is still built.

## See also

[`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md),
[`test_many()`](https://matcasti.github.io/writR/reference/test_many.md),
[`report_table()`](https://matcasti.github.io/writR/reference/report_table.md).

## Examples

``` r
t1 <- table_one(clinic, "arm", c("age", "sex", "bmi", "smoker", "activity", "sbp_pre"))
t1
#>  Variable Level    control (n = 60)     exercise (n = 60)   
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
#>  Test                                 Statistic      p (Holm) Effect size
#>  Two-sample t-test                    t(118) = -1.37 > .999   g = -0.25  
#>  Chi-squared test (Yates' correction) χ²(1) = 1.68   > .999   V = .10    
#>                                                                          
#>  Two-sample t-test                    t(118) = 0.28  > .999   g = 0.05   
#>  Chi-squared test (Yates' correction) χ²(1) = 0.86   > .999   V = .05    
#>                                                                          
#>  Chi-squared test                     χ²(2) = 1.02   > .999   V = .00    
#>                                                                          
#>                                                                          
#>  Two-sample t-test                    t(118) = -0.26 > .999   g = -0.05  
methods_text(t1)
#> For each variable, normality with the Shapiro-Wilk test, homogeneity of
#> variances with Levene's test (median-centred) and expected cell counts
#> were checked (alpha = .05), and the test was chosen from these checks.
#> The difference between the levels of arm was tested with Pearson's
#> chi-squared test for activity, Pearson's chi-squared test with Yates'
#> continuity correction for sex and smoker and the two-sample t-test for
#> age, bmi and sbp_pre. P values were adjusted across variables by the
#> Holm method. Effect sizes were Hedges' g (bias-corrected standardized
#> mean difference) and Cramer's V (bias-adjusted), with 95% confidence
#> intervals. Analyses were run in R (version 4.6.2) with the writR
#> package (version 2.2.1).
#> 
#> References
#> - Ben-Shachar, M. S., Ludecke, D., & Makowski, D. (2020). effectsize: Estimation of effect size indices and standardized parameters. Journal of Open Source Software, 5(56), 2815. https://doi.org/10.21105/joss.02815
#> - Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of variances. Journal of the American Statistical Association, 69(346), 364-367. https://doi.org/10.1080/01621459.1974.10482955
#> - Castillo-Aguilar, M. (2026). writR: Inferential statistics and reporting in APA style (R package version 2.2.1). https://doi.org/10.5281/zenodo.4603838
#> - Cochran, W. G. (1954). Some methods for strengthening the common chi-squared tests. Biometrics, 10(4), 417-451. https://doi.org/10.2307/3001616
#> - Hedges, L. V. (1981). Distribution theory for Glass's estimator of effect size and related estimators. Journal of Educational Statistics, 6(2), 107-128. https://doi.org/10.3102/10769986006002107
#> - Holm, S. (1979). A simple sequentially rejective multiple test procedure. Scandinavian Journal of Statistics, 6(2), 65-70.
#> - Pearson, K. (1900). On the criterion that a given system of deviations from the probable in the case of a correlated system of variables is such that it can be reasonably supposed to have arisen from random sampling. Philosophical Magazine, 50(302), 157-175. https://doi.org/10.1080/14786440009463897
#> - R Core Team. (2026). R: A language and environment for statistical computing (Version 4.6.2). R Foundation for Statistical Computing. https://www.R-project.org/
#> - Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). Biometrika, 52(3-4), 591-611. https://doi.org/10.1093/biomet/52.3-4.591
#> - Student. (1908). The probable error of a mean. Biometrika, 6(1), 1-25. https://doi.org/10.1093/biomet/6.1.1

# The same family of tests for every numeric variable, with Holm-adjusted
# p values and the confidence interval of each effect size
table_one(clinic, arm, c(age, bmi, steps), consistent = TRUE,
          p.adjust.method = "holm", ci = TRUE)
#>  Variable control (n = 60)           exercise (n = 60)         
#>  age      Mdn = 56.0, IQR = 15.2     Mdn = 60.0, IQR = 9.5     
#>  bmi      Mdn = 28.9, IQR = 5.0      Mdn = 28.0, IQR = 4.0     
#>  steps    Mdn = 5741.0, IQR = 4338.0 Mdn = 7176.0, IQR = 6308.2
#>  Test                   Statistic    p (Holm) Effect size 95% CI      
#>  Wilcoxon rank sum test ln(W) = 7.32 .244     r = -.16    [-.36, .04] 
#>  Wilcoxon rank sum test ln(W) = 7.51 .908     r = .01     [-.19, .22] 
#>  Wilcoxon rank sum test ln(W) = 7.23 .086     r = -.23    [-.42, -.03]

# In R Markdown or Quarto
if (requireNamespace("knitr", quietly = TRUE))
  knitr::kable(table_one(clinic, "arm", c("age", "sex"), markdown = TRUE))
#> 
#> 
#> |Variable |Level  |control (n = 60)   |exercise (n = 60)  |Test                                 |Statistic                     |p (Holm) |Effect size           |
#> |:--------|:------|:------------------|:------------------|:------------------------------------|:-----------------------------|:--------|:---------------------|
#> |age      |       |M = 57.2, SD = 9.9 |M = 59.4, SD = 8.1 |Two-sample t-test                    |$t_{~Student}$(118) = -1.37   |.346     |$g_{~Hedges}$ = -0.25 |
#> |sex      |female |39 (65.0%)         |31 (51.7%)         |Chi-squared test (Yates' correction) |$\chi^2_{~Pearson}$(1) = 1.68 |.346     |$V_{~Cramer}$ = .10   |
#> |         |male   |21 (35.0%)         |29 (48.3%)         |                                     |                              |         |                      |
```
