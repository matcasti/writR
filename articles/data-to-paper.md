# From data to paper

This article follows one study from the data frame to the text of a
paper. The data are `clinic`: 120 adults with high blood pressure,
randomised to a 12-week exercise programme or to usual care. Every step
below is one function, and every number in the text comes from the data.

## 1. Describe the sample

The first table of a paper compares the arms at baseline. Name the
columns with or without quotes, or as a range. Each column header
carries its *n*, and `overall = TRUE` adds the whole sample:

``` r

t1 <- table_one(clinic, arm, c(age, sex, bmi, smoker, sbp_pre), overall = TRUE)
t1
#>  Variable Level  control (n = 60)     exercise (n = 60)    Overall (n = 120)   
#>  age             M = 57.2, SD = 9.9   M = 59.4, SD = 8.1   M = 58.3, SD = 9.1  
#>  sex      female 39 (65.0%)           31 (51.7%)           70 (58.3%)          
#>           male   21 (35.0%)           29 (48.3%)           50 (41.7%)          
#>  bmi             M = 28.8, SD = 4.1   M = 28.6, SD = 3.1   M = 28.7, SD = 3.6  
#>  smoker   no     46 (76.7%)           51 (85.0%)           97 (80.8%)          
#>           yes    14 (23.3%)           9 (15.0%)            23 (19.2%)          
#>  sbp_pre         M = 151.3, SD = 14.0 M = 151.9, SD = 11.2 M = 151.6, SD = 12.6
#>  Test                                 Statistic      p (Holm) Effect size
#>  Two-sample t-test                    t(118) = -1.37 .865     g = -0.25  
#>  Chi-squared test (Yates' correction) χ²(1) = 1.68   .865     V = .10    
#>                                                                          
#>  Two-sample t-test                    t(118) = 0.28  > .999   g = 0.05   
#>  Chi-squared test (Yates' correction) χ²(1) = 0.86   > .999   V = .05    
#>                                                                          
#>  Two-sample t-test                    t(118) = -0.26 > .999   g = -0.05
```

Data imported from SPSS, Stata or SAS with haven keep their variable
labels as attributes.
[`var_labels()`](https://matcasti.github.io/writR/reference/var_labels.md)
collects them, and takes more labels of your own, so that tables,
sentences and figures use the words of the paper (see step 3).

When the repeated measures of each subject sit in one column per time,
[`to_long()`](https://matcasti.github.io/writR/reference/to_long.md)
puts them in one row per time, ready for
[`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md)
or
[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
with `paired = TRUE`.

## 2. Run the tests

Each test checks its assumptions, chooses the test that fits and returns
the effect size with its confidence interval:

``` r

bp <- two_sample(clinic, arm, sbp_post)
bp
#> <writR> Two Sample t-test 
#>   sbp_post by arm, n = 120
#>   t(118) = 2.70, p = .008, g = 0.49, 95% CI [0.13, 0.85] 
#>   Test chosen from the assumption checks: see summary() or methods_text().

steps <- k_sample(clinic, activity, steps)
steps
#> <writR> Kruskal-Wallis rank sum test 
#>   steps by activity, n = 120
#>   χ²(2) = 10.25, p = .006, ε² = .09, 95% CI [.02, .21] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
```

When a row has a missing value, the result says how many rows were left
out, and so does the methods paragraph:

``` r

with_missing <- clinic
with_missing$sbp_post[c(3, 50, 90)] <- NA
two_sample(with_missing, arm, sbp_post)
#> <writR> Two Sample t-test 
#>   sbp_post by arm, n = 117 (3 rows with missing values left out)
#>   t(115) = 2.49, p = .014, g = 0.46, 95% CI [0.09, 0.82] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
```

## 3. Write the results

[`results_text()`](https://matcasti.github.io/writR/reference/results_text.md)
writes the sentence that a results section needs: what was compared, the
direction, the descriptive statistics that go with the test and the
statistics in APA style.

``` r

results_text(bp)
#> sbp_post was significantly higher in control (M = 148.6, SD = 17.0)
#> than in exercise (M = 141.0, SD = 13.6), t(118) = 2.70, p = .008, g =
#> 0.49, 95% CI [0.13, 0.85].
results_text(steps)
#> steps differed significantly across the levels of activity (low: Mdn =
#> 5473.0, IQR = 4329.5; moderate: Mdn = 8227.0, IQR = 5275.0; high: Mdn =
#> 6122.0, IQR = 4442.5), χ²(2) = 10.25, p = .006, ε² = .09, 95% CI [.02,
#> .21].
```

Variable names are replaced by the words of the paper with `labels`. Set
them once with an option and every sentence uses them:

``` r

options(writR.labels = var_labels(clinic,
                                   sbp_post = "systolic pressure after 12 weeks",
                                   steps = "daily steps", activity = "physical activity"))
results_text(bp)
#> Systolic pressure after 12 weeks was significantly higher in control (M
#> = 148.6, SD = 17.0) than in exercise (M = 141.0, SD = 13.6), t(118) =
#> 2.70, p = .008, g = 0.49, 95% CI [0.13, 0.85].
results_text(steps)
#> Daily steps differed significantly across the levels of physical
#> activity (low: Mdn = 5473.0, IQR = 4329.5; moderate: Mdn = 8227.0, IQR
#> = 5275.0; high: Mdn = 6122.0, IQR = 4442.5), χ²(2) = 10.25, p = .006,
#> ε² = .09, 95% CI [.02, .21].
```

The labels reach the figures and the tables as well:

``` r

plot(bp)
```

![Systolic pressure after 12 weeks by arm, with every patient
shown.](data-to-paper_files/figure-html/unnamed-chunk-7-1.png)

Tables of results are written too, one sentence per term, comparison or
variable:

``` r

results_text(pairwise_test(clinic, activity, steps))
#> Pairwise comparisons with Dunn's test (Holm adjustment) showed
#> significant differences between low and moderate (p = .006). The other
#> 2 pairs did not differ significantly.
results_text(t1)
#> age did not differ significantly between control (M = 57.2, SD = 9.9)
#> and exercise (M = 59.4, SD = 8.1), t(118) = -1.37, p = .173, g = -0.25,
#> 95% CI [-0.61, 0.11] (Holm-adjusted p = .865). sex was not
#> significantly associated with arm, χ²(1) = 1.68, p = .195, V = .10, 95%
#> CI [.00, .30] (Holm-adjusted p = .865). bmi did not differ
#> significantly between control (M = 28.8, SD = 4.1) and exercise (M =
#> 28.6, SD = 3.1), t(118) = 0.28, p = .778, g = 0.05, 95% CI [-0.30,
#> 0.41] (Holm-adjusted p > .999). smoker was not significantly associated
#> with arm, χ²(1) = 0.86, p = .354, V = .05, 95% CI [.00, .27]
#> (Holm-adjusted p > .999). sbp_pre did not differ significantly between
#> control (M = 151.3, SD = 14.0) and exercise (M = 151.9, SD = 11.2),
#> t(118) = -0.26, p = .796, g = -0.05, 95% CI [-0.40, 0.31]
#> (Holm-adjusted p > .999).
```

## 4. Write the methods

[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
describes the checks, the tests and the effect sizes, names the software
with its version and lists the references. Give it several analyses and
it writes one paragraph, with each sentence once:

``` r

methods_text(list(t1, bp, steps))
#> Before each test, normality with the Shapiro-Wilk test and homogeneity
#> of variances with Levene's test centred on the median were checked
#> (alpha = .05), and the test was chosen from these checks. For each
#> variable, normality with the Shapiro-Wilk test, homogeneity of
#> variances with Levene's test (median-centred) and expected cell counts
#> were checked (alpha = .05), and the test was chosen from these checks.
#> The difference between the levels of arm was tested with Pearson's
#> chi-squared test with Yates' continuity correction for sex and smoker
#> and the two-sample t-test for age, bmi and sbp_pre. P values were
#> adjusted across variables by the Holm method. Effect sizes were Hedges'
#> g (bias-corrected standardized mean difference) and Cramer's V
#> (bias-adjusted), with 95% confidence intervals. The response systolic
#> pressure after 12 weeks was compared across the levels of arm with the
#> two-sample t-test. The effect size was Hedges' g (bias-corrected
#> standardized mean difference), with its 95% confidence interval. The
#> response daily steps was compared across the levels of physical
#> activity with the Kruskal-Wallis rank sum test, because normality was
#> rejected in at least one group. The effect size was rank epsilon
#> squared, with its 95% confidence interval. Analyses were run in R
#> (version 4.6.2) with the writR package (version 2.2.2).
#> 
#> References
#> - Ben-Shachar, M. S., Ludecke, D., & Makowski, D. (2020). effectsize: Estimation of effect size indices and standardized parameters. Journal of Open Source Software, 5(56), 2815. https://doi.org/10.21105/joss.02815
#> - Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of variances. Journal of the American Statistical Association, 69(346), 364-367. https://doi.org/10.1080/01621459.1974.10482955
#> - Castillo-Aguilar, M. (2026). writR: Inferential statistics and reporting in APA style (R package version 2.2.2). https://doi.org/10.5281/zenodo.4603838
#> - Cochran, W. G. (1954). Some methods for strengthening the common chi-squared tests. Biometrics, 10(4), 417-451. https://doi.org/10.2307/3001616
#> - Hedges, L. V. (1981). Distribution theory for Glass's estimator of effect size and related estimators. Journal of Educational Statistics, 6(2), 107-128. https://doi.org/10.3102/10769986006002107
#> - Holm, S. (1979). A simple sequentially rejective multiple test procedure. Scandinavian Journal of Statistics, 6(2), 65-70.
#> - Kruskal, W. H., & Wallis, W. A. (1952). Use of ranks in one-criterion variance analysis. Journal of the American Statistical Association, 47(260), 583-621. https://doi.org/10.1080/01621459.1952.10483441
#> - Pearson, K. (1900). On the criterion that a given system of deviations from the probable in the case of a correlated system of variables is such that it can be reasonably supposed to have arisen from random sampling. Philosophical Magazine, 50(302), 157-175. https://doi.org/10.1080/14786440009463897
#> - R Core Team. (2026). R: A language and environment for statistical computing (Version 4.6.2). R Foundation for Statistical Computing. https://www.R-project.org/
#> - Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). Biometrika, 52(3-4), 591-611. https://doi.org/10.1093/biomet/52.3-4.591
#> - Student. (1908). The probable error of a mean. Biometrika, 6(1), 1-25. https://doi.org/10.1093/biomet/6.1.1
```

### In Spanish

`lang = "es"`, or `options(writR.lang = "es")` once, writes the
sentences, the methods paragraph and the table headers in Spanish:

``` r

results_text(bp, lang = "es")
#> Systolic pressure after 12 weeks fue significativamente mayor en
#> control (M = 148.6, DE = 17.0) que en exercise (M = 141.0, DE = 13.6),
#> t(118) = 2.70, p = .008, g = 0.49, IC 95% [0.13, 0.85].
```

## 5. Write the document

[`write_report()`](https://matcasti.github.io/writR/reference/write_report.md)
puts all of it in one document: the Methods and Results paragraphs, a
numbered table for each analysis, a figure for each one that has a plot,
and the references. The format follows the file name: `.docx` for Word,
`.html` or `.md`. Names given to the analyses become the captions.

``` r

write_report(
  "Baseline characteristics" = t1,
  "Systolic pressure after 12 weeks" = bp,
  "Daily steps by activity level" = steps,
  file = "trial-report.docx",
  title = "Exercise and blood pressure"
)
```

The document is a first draft to paste into the manuscript and edit: the
sentences are plain, the numbers are exact, and a new run after a change
to the data writes them all again.

## Inside R Markdown or Quarto

In a manuscript written in R Markdown or Quarto, the same sentences go
inline, with the symbols in italics:

``` markdown
`r results_text(bp, markdown = TRUE)`
```

See [Reporting in R Markdown and
Quarto](https://matcasti.github.io/writR/articles/reporting.md) for
inline statistics and [Tables for
papers](https://matcasti.github.io/writR/articles/tables.md) for more on
tables.
