# Get started

writR runs the inferential tests that most papers in the health and
social sciences need, and writes their results the way a journal expects
them. It checks the assumptions of each test, picks the test that suits
the data (or runs the one you ask for), and gives you four things from a
single result: the numbers in APA style, a plot, a table and a methods
paragraph with its references.

## Installation

``` r

install.packages("writR")                    # CRAN release
# install.packages("remotes")
remotes::install_github("matcasti/writR")    # development version
```

## One function, the right test

[`autest()`](https://matcasti.github.io/writR/reference/autest.md) looks
at the data and runs the test that fits. Give it the data, the grouping
column and the response; names can go with or without quotes.

``` r

res <- autest(ToothGrowth, x = supp, y = len)
res
#> <writR> Wilcoxon rank sum exact test 
#>   len by supp, n = 60
#>   ln(W) = 6.36, p = .064, r = .28, 95% CI [-.01, .52] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
```

The lengths are not normal in one of the groups, so writR ran a Wilcoxon
rank sum test instead of a *t* test, and reported the rank-biserial
correlation as the effect size.
[`summary()`](https://rdrr.io/r/base/summary.html) shows the checks
behind that choice:

``` r

summary(res)
#> <writR> Wilcoxon rank sum exact test 
#> 
#>         y      x statistic    p.value                       method alternative
#>    <char> <char>     <num>      <num>                       <char>      <char>
#> 1:    len   supp     575.5 0.06366221 Wilcoxon rank sum exact test   two.sided
#>     estimate conf.level     conf.low conf.high                effectsize n_obs
#>        <num>      <num>        <num>     <num>                    <char> <int>
#> 1: 0.2788889       0.95 -0.008121879 0.5234469 rank-biserial correlation    60
#> 
#> Assumption checks
#> Index: <check>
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
#> 
#> Report: ln(W) = 6.36, p = .064, r = .28, 95% CI [-.01, .52] 
#> 
#> Methods: Normality of each group was checked with the Shapiro-Wilk test (rejected in at least one group). Assumptions were judged at alpha = .05. Therefore, the response len was compared across the levels of supp with the Wilcoxon rank sum exact test. The effect size was the rank-biserial correlation, with its 95% confidence interval.
```

The same call works for one group, two or more groups, paired designs
(`rowid` names the subject) and categorical variables. The [guide to
choosing a
test](https://matcasti.github.io/writR/articles/choosing-a-test.md)
shows the whole decision.

## The result in APA style

[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md) turns a
result into text. Each part is available on its own, and
`markdown = TRUE` gives the italics and symbols that R Markdown and
Quarto render:

``` r

lab <- lablr(res)
lab$full
#> [1] "ln(W) = 6.36, p = .064, r = .28, 95% CI [-.01, .52]"
lab$p
#> [1] "p = .064"
lablr(res, markdown = TRUE)$full
#> [1] "$\\ln(W)$ = 6.36, *p* = .064, $\\widehat{r}_{biserial}$ = .28, 95% CI [-.01, .52]"
```

In an R Markdown or Quarto document you write the sentence and let writR
fill in the numbers:

``` markdown
Tooth length did not differ by supplement (`r lablr(res, markdown = TRUE)$full`).
```

Tooth length did not differ by supplement ($`\ln(W)`$ = 6.36, *p* =
.064, $`\widehat{r}_{biserial}`$ = .28, 95% CI \[-.01, .52\]).

## A plot

Every result has a
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) method, drawn
with ggplot2 in the package theme, with the test written in the
subtitle:

``` r

plot(res)
```

![](writR_files/figure-html/unnamed-chunk-5-1.svg)

## A methods paragraph with references

[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
describes what was done, including the checks that led to the test, and
lists the references for everything it mentions:

``` r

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
#> - Castillo-Aguilar, M. (2026). writR: Inferential statistics and reporting in APA style. R package version 2.0.0. https://doi.org/10.5281/zenodo.4603838
#> - Kerby, D. S. (2014). The simple difference formula: An approach to teaching nonparametric correlation. Comprehensive Psychology, 3, 11.IT.3.1. https://doi.org/10.2466/11.IT.3.1
#> - Mann, H. B., & Whitney, D. R. (1947). On a test of whether one of two random variables is stochastically larger than the other. The Annals of Mathematical Statistics, 18(1), 50-60. https://doi.org/10.1214/aoms/1177730491
#> - R Core Team. (2024). R: A language and environment for statistical computing. R Foundation for Statistical Computing. https://www.R-project.org/
#> - Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). Biometrika, 52(3-4), 591-611. https://doi.org/10.1093/biomet/52.3-4.591
#> - Wilcoxon, F. (1945). Individual comparisons by ranking methods. Biometrics Bulletin, 1(6), 80-83. https://doi.org/10.2307/3001968
```

## Choosing the test yourself

Every test function has a `type` argument: `"p"` for parametric, `"np"`
for nonparametric, `"r"` for robust (trimmed means) and `"auto"` to let
writR decide. When you have planned your analysis in advance, name it:

``` r

two_sample(ToothGrowth, supp, len, type = "p")
#> <writR> Welch Two Sample t-test 
#>   len by supp, n = 60
#>   t(55.31) = 1.92, p = .061, g = 0.49, 95% CI [-0.02, 0.99]
two_sample(ToothGrowth, supp, len, type = "r")
#> <writR> Yuen's test on trimmed means for independent samples 
#>   len by supp, n = 60
#>   t(33.49) = 2.29, p = .029, dR = 0.64, 95% CI [0.03, 1.37]
```

## Several variables at once

[`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
describes each variable by group and adds the test of each one, in the
layout of the first table of most clinical papers. The `clinic` data are
a simulated trial that ship with the package:

``` r

table_one(clinic, "arm", c("age", "sex", "bmi", "activity", "steps"))
#>  Variable Level    control                    exercise                  
#>  age               M = 57.2, SD = 9.9         M = 59.4, SD = 8.1        
#>  sex      female   39 (65.0%)                 31 (51.7%)                
#>           male     21 (35.0%)                 29 (48.3%)                
#>  bmi               M = 28.8, SD = 4.1         M = 28.6, SD = 3.1        
#>  activity low      28 (46.7%)                 27 (45.0%)                
#>           moderate 24 (40.0%)                 21 (35.0%)                
#>           high     8 (13.3%)                  12 (20.0%)                
#>  steps             Mdn = 5741.0, IQR = 4338.0 Mdn = 7176.0, IQR = 6308.2
#>  Test                                                         Statistic     
#>  Two Sample t-test                                            t(118) = -1.37
#>  Pearson's Chi-squared test with Yates' continuity correction χ²(1) = 1.68  
#>                                                                             
#>  Two Sample t-test                                            t(118) = 0.28 
#>  Pearson's Chi-squared test                                   χ²(2) = 1.02  
#>                                                                             
#>                                                                             
#>  Wilcoxon rank sum test with continuity correction            ln(W) = 7.23  
#>  p    Effect size
#>  .173 g = -0.25  
#>  .195 V = .10    
#>                  
#>  .778 g = 0.05   
#>  .601 V = .00    
#>                  
#>                  
#>  .029 r = -.23
```

## Where to go next

- [Which function do I
  need?](https://matcasti.github.io/writR/articles/function-guide.md)
  maps questions to functions.
- [Visual
  tour](https://matcasti.github.io/writR/articles/visual-tour.md) shows
  every kind of result as a figure.
- [Reporting in R Markdown and
  Quarto](https://matcasti.github.io/writR/articles/reporting.md) shows
  how to write a results section that updates itself.
- [FAQ](https://matcasti.github.io/writR/articles/faq.md) answers the
  questions that come up most.
