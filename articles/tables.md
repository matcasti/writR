# Tables for papers

Most papers report their numbers in tables. writR builds four kinds, all
as plain data frames, so they can go to
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html), gt,
flextable or a spreadsheet without conversion.

## Descriptive statistics

[`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md)
describes each variable, by group if you want. Numeric variables get the
mean and SD, or the median and IQR when they do not look normal
(`type = "auto"`); categorical variables get counts and percentages.

``` r

d <- desc_table(clinic, c("age", "bmi", "steps", "sex"), by = "arm")
d
#> <writR> Descriptive statistics by arm 
#>  variable  level    group  n missing                       text
#>       age         control 60       0         M = 57.2, SD = 9.9
#>       age        exercise 60       0         M = 59.4, SD = 8.1
#>       bmi         control 60       0         M = 28.8, SD = 4.1
#>       bmi        exercise 60       0         M = 28.6, SD = 3.1
#>     steps         control 60       0 Mdn = 5741.0, IQR = 4338.0
#>     steps        exercise 60       0 Mdn = 7176.0, IQR = 6308.2
#>       sex female  control 39       0                 39 (65.0%)
#>       sex   male  control 21       0                 21 (35.0%)
#>       sex female exercise 31       0                 31 (51.7%)
#>       sex   male exercise 29       0                 29 (48.3%)
plot(d)
```

![](tables_files/figure-html/unnamed-chunk-2-1.svg)

The numbers are in their own columns (`mean`, `sd`, `median`, `iqr`,
`n`, `percent`…) and the formatted text in `text`, so you can use
either.

## The first table of a paper

[`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
puts each group in a column, adds the test that compares them for each
variable and the effect size:

``` r

t1 <- table_one(clinic, "arm", c("age", "sex", "bmi", "smoker", "activity",
                                  "sbp_pre", "steps"))
t1
#>  Variable Level    control (n = 60)           exercise (n = 60)         
#>  age               M = 57.2, SD = 9.9         M = 59.4, SD = 8.1        
#>  sex      female   39 (65.0%)                 31 (51.7%)                
#>           male     21 (35.0%)                 29 (48.3%)                
#>  bmi               M = 28.8, SD = 4.1         M = 28.6, SD = 3.1        
#>  smoker   no       46 (76.7%)                 51 (85.0%)                
#>           yes      14 (23.3%)                 9 (15.0%)                 
#>  activity low      28 (46.7%)                 27 (45.0%)                
#>           moderate 24 (40.0%)                 21 (35.0%)                
#>           high     8 (13.3%)                  12 (20.0%)                
#>  sbp_pre           M = 151.3, SD = 14.0       M = 151.9, SD = 11.2      
#>  steps             Mdn = 5741.0, IQR = 4338.0 Mdn = 7176.0, IQR = 6308.2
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
#>  Wilcoxon rank sum test               ln(W) = 7.23   .202     r = -.23
```

With `markdown = TRUE`, symbols and italics are written for R Markdown
and Quarto, and
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html) renders the
table:

``` r

knitr::kable(table_one(clinic, "arm", c("age", "sex", "steps"), markdown = TRUE))
```

| Variable | Level | control (n = 60) | exercise (n = 60) | Test | Statistic | p (Holm) | Effect size |
|:---|:---|:---|:---|:---|:---|:---|:---|
| age |  | M = 57.2, SD = 9.9 | M = 59.4, SD = 8.1 | Two-sample t-test | $`t_{~Student}`$(118) = -1.37 | .346 | $`g_{~Hedges}`$ = -0.25 |
| sex | female | 39 (65.0%) | 31 (51.7%) | Chi-squared test (Yates’ correction) | $`\chi^2_{~Pearson}`$(1) = 1.68 | .346 | $`V_{~Cramer}`$ = .10 |
|  | male | 21 (35.0%) | 29 (48.3%) |  |  |  |  |
| steps |  | Mdn = 5741.0, IQR = 4338.0 | Mdn = 7176.0, IQR = 6308.2 | Wilcoxon rank sum test | $`\ln(W)`$ = 7.23 | .086 | $`\widehat{r}_{biserial}`$ = -.23 |

[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
describes how the table was built, with references for every test used:

``` r

methods_text(t1)$text
#> [1] "For each variable, normality with the Shapiro-Wilk test, homogeneity of variances with Levene's test (median-centred) and expected cell counts were checked (alpha = .05), and the test was chosen from these checks. The difference between the levels of arm was tested with Pearson's chi-squared test for activity, Pearson's chi-squared test with Yates' continuity correction for sex and smoker, the two-sample t-test for age, bmi and sbp_pre and the Wilcoxon rank sum test with continuity correction for steps. P values were adjusted across variables by the Holm method. Effect sizes were Hedges' g (bias-corrected standardized mean difference), Cramer's V (bias-adjusted) and the rank-biserial correlation, with 95% confidence intervals. Analyses were run in R (version 4.6.2) with the writR package (version 2.2.2)."
```

### One family of tests, adjusted p values and intervals

By default each variable gets the test its own checks call for, so one
table can mix t-tests (with means and SDs) and rank-based tests (with
medians and IQRs). `consistent = TRUE` keeps one family for every
numeric variable: rank-based tests for all of them as soon as one fails
its checks. The checks are still kept with each result, and the methods
paragraph says why. The *p* values are adjusted with Holm’s method by
default, and the column says so (`p (Holm)`); `p.adjust.method = "none"`
keeps them unadjusted. `ci = TRUE` adds the confidence interval of each
effect size:

``` r

table_one(clinic, arm, c(age, bmi, steps), consistent = TRUE, ci = TRUE)
#>  Variable control (n = 60)           exercise (n = 60)         
#>  age      Mdn = 56.0, IQR = 15.2     Mdn = 60.0, IQR = 9.5     
#>  bmi      Mdn = 28.9, IQR = 5.0      Mdn = 28.0, IQR = 4.0     
#>  steps    Mdn = 5741.0, IQR = 4338.0 Mdn = 7176.0, IQR = 6308.2
#>  Test                   Statistic    p (Holm) Effect size 95% CI      
#>  Wilcoxon rank sum test ln(W) = 7.32 .244     r = -.16    [-.36, .04] 
#>  Wilcoxon rank sum test ln(W) = 7.51 .908     r = .01     [-.19, .22] 
#>  Wilcoxon rank sum test ln(W) = 7.23 .086     r = -.23    [-.42, -.03]
```

A variable that cannot be compared, such as one measured in only one of
the groups, is left out with a message that names it, and the rest of
the table is still built.

## Many outcomes, one correction

[`test_many()`](https://matcasti.github.io/writR/reference/test_many.md)
runs the right test for each variable and adjusts the *p* values
together (Holm’s method by default), so a long list of outcomes does not
inflate the error rate:

``` r

tm <- test_many(clinic, "arm", c("age", "bmi", "sbp_pre", "sbp_post", "steps"))
tm
#> <writR> 5 variables compared by arm 
#>  variable test                                             
#>  age      Two Sample t-test                                
#>  bmi      Two Sample t-test                                
#>  sbp_pre  Two Sample t-test                                
#>  sbp_post Two Sample t-test                                
#>  steps    Wilcoxon rank sum test with continuity correction
#>  result                                                    p.adjusted
#>  t(118) = -1.37, p = .173, g = -0.25, 95% CI [-0.61, 0.11] .519      
#>  t(118) = 0.28, p = .778, g = 0.05, 95% CI [-0.30, 0.41]   > .999    
#>  t(118) = -0.26, p = .796, g = -0.05, 95% CI [-0.40, 0.31] > .999    
#>  t(118) = 2.70, p = .008, g = 0.49, 95% CI [0.13, 0.85]    .039      
#>  ln(W) = 7.23, p = .029, r = -.23, 95% CI [-.42, -.03]     .115
```

Each full result is kept, so any of them can be plotted or described:

``` r

plot(attr(tm, "results")$sbp_post)
```

![](tables_files/figure-html/unnamed-chunk-8-1.svg)

## Any result, as a table

[`report_table()`](https://matcasti.github.io/writR/reference/report_table.md)
turns a result, a list of results, an ANOVA, a set of post-hoc
comparisons or a correlation matrix into rows of formatted text:

``` r

report_table(list(
  "Systolic pressure" = two_sample(clinic, arm, sbp_post),
  "Daily steps"       = two_sample(clinic, arm, steps)
))
#>  Effect            Test                   Statistic     p    Effect size
#>  Systolic pressure Two-sample t-test      t(118) = 2.70 .008 g = 0.49   
#>  Daily steps       Wilcoxon rank sum test ln(W) = 7.23  .029 r = -.23   
#>  95% CI      
#>  [0.13, 0.85]
#>  [-.42, -.03]
report_table(aov_r(stroop, score, between = gender, within = time, rowid = subject))
#>  Effect      Test                    Statistic         p      Effect size
#>  gender      Fisher's ANOVA          F(1, 58) = 18.78  < .001 ω² = .23   
#>  time        Repeated measures ANOVA F(2, 116) = 5.99  .003   ω² = .01   
#>  gender:time Repeated measures ANOVA F(2, 116) = 41.93 < .001 ω² = .08   
#>  95% CI    
#>  [.07, .40]
#>  [.00, .06]
#>  [.01, .18]
report_table(pairwise_test(clinic, activity, steps))
#>  Effect           Test        Statistic p (Holm) Effect size CI
#>  low vs moderate  Dunn's test z = -3.09 .006                   
#>  low vs high      Dunn's test z = -1.87 .123                   
#>  moderate vs high Dunn's test z = 0.49  .622
```

## Writing tables to a file

Every table is a data frame:

``` r

write.csv(t1, "table1.csv", row.names = FALSE)
writexl::write_xlsx(t1, "table1.xlsx")
```
