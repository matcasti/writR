# Factorial and mixed ANOVA

[`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md) fits an
ANOVA with any number of between- and within-subject factors, through
afex, and returns one row per term with its *F* test, partial omega
squared and its confidence interval.

## A mixed design

In the `stroop` data, 60 people (`subject`), men and women (`gender`),
were tested three times (`time`). The question is whether the change
over time differs between men and women, that is, the interaction:

``` r

res <- aov_r(stroop, response = score, between = gender, within = time,
             rowid = subject)
res
#> <writR> ANOVA for score 
#>   Sphericity correction: none 
#>   n = 60
#>         term                                                     text
#>       <char>                                                   <char>
#>       gender  F(1, 58) = 18.78, p < .001, ω² = .23, 95% CI [.07, .40]
#>         time  F(2, 116) = 5.99, p = .003, ω² = .01, 95% CI [.00, .06]
#>  gender:time F(2, 116) = 41.93, p < .001, ω² = .08, 95% CI [.01, .18]
```

[`plot()`](https://rdrr.io/r/graphics/plot.default.html) shows the cell
means with their 95% confidence intervals, one line per level of the
second factor:

``` r

plot(res)
```

![](factorial-anova_files/figure-html/unnamed-chunk-3-1.svg)

## Text for each term

[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md) returns
the text of every term, so each one can go in its own sentence:

``` r

lab <- lablr(res)
lab
#>              x             stats        p       es                ci
#>         <char>            <char>   <char>   <char>            <char>
#> 1:      gender  F(1, 58) = 18.78 p < .001 ω² = .23 95% CI [.07, .40]
#> 2:        time  F(2, 116) = 5.99 p = .003 ω² = .01 95% CI [.00, .06]
#> 3: gender:time F(2, 116) = 41.93 p < .001 ω² = .08 95% CI [.01, .18]
#>                                                        full
#>                                                      <char>
#> 1:  F(1, 58) = 18.78, p < .001, ω² = .23, 95% CI [.07, .40]
#> 2:  F(2, 116) = 5.99, p = .003, ω² = .01, 95% CI [.00, .06]
#> 3: F(2, 116) = 41.93, p < .001, ω² = .08, 95% CI [.01, .18]
```

## Which cells differ

A significant interaction says that the change over time is not the same
for men and women, but not where it differs.
[`aov_pairs()`](https://matcasti.github.io/writR/reference/aov_pairs.md)
compares every pair of levels of one factor within each level of the
other (the simple effects), on the estimated marginal means of the same
model, with Holm-adjusted p values in each set of comparisons:

``` r

ph <- aov_pairs(res, time, by = gender)
ph
#> <writR> Pairwise comparisons: t-tests on estimated marginal means 
#>   score by time within gender, p values adjusted by the Holm method
#>  gender group1 group2 estimate           95% CI statistic    df p.value
#>  <char> <char> <char>    <num>           <char>     <num> <num>  <char>
#>    male    pre    mid   -13.26  [-19.43, -7.09]     -4.30    58  < .001
#>    male    pre   post   -27.01 [-32.94, -21.08]     -9.11    58  < .001
#>    male    mid   post   -13.75  [-20.03, -7.47]     -4.38    58  < .001
#>  female    pre    mid     2.89    [-3.28, 9.06]      0.94    58    .352
#>  female    pre   post    12.44    [6.51, 18.37]      4.20    58  < .001
#>  female    mid   post     9.55    [3.26, 15.83]      3.04    58    .004
#>  p.adjusted
#>      <char>
#>      < .001
#>      < .001
#>      < .001
#>        .352
#>      < .001
#>        .007
results_text(ph)
#> Post-hoc comparisons of time within each level of gender (Holm
#> adjustment) showed significant differences between pre and mid (gender
#> = male, p < .001), pre and post (gender = male, p < .001), mid and post
#> (gender = male, p < .001), pre and post (gender = female, p < .001) and
#> mid and post (gender = female, p = .007). The other pair did not differ
#> significantly.
```

Without `by`, the comparisons average over the other factors, which
suits a main effect without an interaction:

``` r

aov_pairs(res, time)
#> <writR> Pairwise comparisons: t-tests on estimated marginal means 
#>   score by time, p values adjusted by the Holm method
#>  group1 group2 estimate          95% CI statistic    df p.value p.adjusted
#>  <char> <char>    <num>          <char>     <num> <num>  <char>     <char>
#>     pre    mid    -5.18  [-9.54, -0.82]     -2.38    58    .021       .041
#>     pre   post    -7.28 [-11.48, -3.09]     -3.48    58  < .001       .003
#>     mid   post    -2.10   [-6.55, 2.34]     -0.95    58    .348       .348
```

## Between-subject designs

Without `within`, each row is a subject. Here, tooth length by
supplement and dose:

``` r

tg <- transform(ToothGrowth, dose = factor(dose))
aov_r(tg, len, between = c(supp, dose))
#> <writR> ANOVA for len 
#>   n = 60
#>       term                                                    text
#>     <char>                                                  <char>
#>       supp F(1, 54) = 15.57, p < .001, ω² = .20, 95% CI [.04, .37]
#>       dose F(2, 54) = 92.00, p < .001, ω² = .75, 95% CI [.63, .82]
#>  supp:dose  F(2, 54) = 4.11, p = .022, ω² = .09, 95% CI [.00, .25]
```

## Sums of squares and effect sizes

Type III sums of squares (with sum-to-zero contrasts, set by afex) are
the default, because they give the same answer as most statistical
packages when cells are unbalanced. `ss_type = 2` gives type II.
`effsize.type = "biased"` reports partial eta squared instead of omega
squared; omega squared is less biased in small samples (Olejnik &
Algina, 2003).

``` r

aov_r(tg, len, between = c(supp, dose), ss_type = 2, effsize.type = "biased")
#> <writR> ANOVA for len 
#>   n = 60
#>       term                                                    text
#>     <char>                                                  <char>
#>       supp F(1, 54) = 15.57, p < .001, η² = .22, 95% CI [.06, .40]
#>       dose F(2, 54) = 92.00, p < .001, η² = .77, 95% CI [.66, .84]
#>  supp:dose  F(2, 54) = 4.11, p = .022, η² = .13, 95% CI [.00, .29]
```

## Sphericity

For each within-subject term with three or more levels,
`sphericity = "auto"` applies no correction when Mauchly’s test does not
reject sphericity, the Greenhouse-Geisser correction when it does and
the epsilon is 0.75 or less, and the Huynh-Feldt correction otherwise.
Name a correction to apply it to every term:

``` r

aov_r(stroop, score, between = gender, within = time, rowid = subject,
      sphericity = "GG")
#> <writR> ANOVA for score 
#>   Sphericity correction: GG 
#>   n = 60
#>         term                                                           text
#>       <char>                                                         <char>
#>       gender        F(1, 58) = 18.78, p < .001, ω² = .23, 95% CI [.07, .40]
#>         time  F(1.99, 115.47) = 5.99, p = .003, ω² = .01, 95% CI [.00, .06]
#>  gender:time F(1.99, 115.47) = 41.93, p < .001, ω² = .08, 95% CI [.01, .18]
```

[`sphericity_check()`](https://matcasti.github.io/writR/reference/sphericity_check.md)
shows Mauchly’s test and both epsilons for a model fitted with afex:

``` r

sphericity_check(attr(res, "model"))
#> [1] "none"
```

## When a mixed model fits better

[`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md) needs
every subject measured in every condition, and treats time as
categories. When visits are missing, the design is unbalanced or a
predictor is numeric (days, doses), a linear mixed model is the better
tool: it keeps every observation and gives each subject their own
intercept, and their own slope if needed. For balanced data like these,
its F test of each term matches the ANOVA:

``` r

mixed_reg(stroop, formula = score ~ time * gender + (1 | subject))
#> Warning: the 'findbars' function has moved to the reformulas package. Please
#> update your imports, or ask an upstream package maintainer to do so.
#> <writR> Linear mixed model of score
#>   n = 180 in 60 groups of subject
#>   Model: F(5, 129.72) = 22.92, p < .001, marginal R² = .27, conditional R² = .86, ICC = .81 
#>                           term      b           95% CI     SE     df      t
#>                         <char> <char>           <char> <char> <char> <char>
#>                    (Intercept) 149.63 [139.74, 159.51]   4.96  75.30  30.15
#>                     time [mid]  13.26    [7.19, 19.32]   3.06    116   4.33
#>                    time [post]  27.01   [20.94, 33.07]   3.06    116   8.82
#>                gender [female]  -9.88   [-23.86, 4.10]   7.02  75.30  -1.41
#>   time [mid] × gender [female] -16.15  [-24.73, -7.57]   4.33    116  -3.73
#>  time [post] × gender [female] -39.45 [-48.03, -30.87]   4.33    116  -9.11
#>       p
#>  <char>
#>  < .001
#>  < .001
#>  < .001
#>    .163
#>  < .001
#>  < .001
#>   Random effects (SD): subject: intercept 24.45; residual 11.86 
#>   Terms: time F(2, 116) = 5.99, p = .003; gender F(1, 58) = 18.78, p < .001; time:gender F(2, 116) = 41.93, p < .001 
#>   Checks: all met.
```

The [regression
article](https://matcasti.github.io/writR/articles/regression.md) covers
mixed models in full.

## Writing it up

``` r

methods_text(list(res, ph))
#> The response score was analysed with an analysis of variance (ANOVA)
#> with type 3 sums of squares and between-subject factor gender and
#> within-subject factor time. Sphericity was checked with Mauchly's test
#> and no correction was needed. Effect sizes were partial omega squared,
#> with 95% confidence intervals. Every pair of levels of time within each
#> level of gender was compared on the estimated marginal means of the
#> ANOVA model, with t tests on the model's error term and p values
#> adjusted by the Holm method in each set of comparisons. Analyses were
#> run in R (version 4.6.2) with the writR package (version 2.0.0).
#> 
#> References
#> - Ben-Shachar, M. S., Ludecke, D., & Makowski, D. (2020). effectsize: Estimation of effect size indices and standardized parameters. Journal of Open Source Software, 5(56), 2815. https://doi.org/10.21105/joss.02815
#> - Castillo-Aguilar, M. (2026). writR: Inferential statistics and reporting in APA style (R package version 2.0.0). https://doi.org/10.5281/zenodo.4603838
#> - Holm, S. (1979). A simple sequentially rejective multiple test procedure. Scandinavian Journal of Statistics, 6(2), 65-70.
#> - Lenth, R. V. (2024). emmeans: Estimated marginal means, aka least-squares means. R package. https://CRAN.R-project.org/package=emmeans
#> - Mauchly, J. W. (1940). Significance test for sphericity of a normal n-variate distribution. The Annals of Mathematical Statistics, 11(2), 204-209. https://doi.org/10.1214/aoms/1177731915
#> - Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared statistics: Measures of effect size for some common research designs. Psychological Methods, 8(4), 434-447. https://doi.org/10.1037/1082-989X.8.4.434
#> - R Core Team. (2026). R: A language and environment for statistical computing (Version 4.6.2). R Foundation for Statistical Computing. https://www.R-project.org/
#> - Searle, S. R., Speed, F. M., & Milliken, G. A. (1980). Population marginal means in the linear model: An alternative to least squares means. The American Statistician, 34(4), 216-221. https://doi.org/10.1080/00031305.1980.10483031
#> - Singmann, H., Bolker, B., Westfall, J., Aust, F., & Ben-Shachar, M. S. (2024). afex: Analysis of factorial experiments. R package. https://CRAN.R-project.org/package=afex
report_table(res)
#>  Effect      Test                    Statistic         p      Effect size
#>  gender      Fisher's ANOVA          F(1, 58) = 18.78  < .001 ω² = .23   
#>  time        Repeated measures ANOVA F(2, 116) = 5.99  .003   ω² = .01   
#>  gender:time Repeated measures ANOVA F(2, 116) = 41.93 < .001 ω² = .08   
#>  CI        
#>  [.07, .40]
#>  [.00, .06]
#>  [.01, .18]
report_table(ph)
#>  Effect                        Test                               
#>  pre vs mid (gender = male)    t-tests on estimated marginal means
#>  pre vs post (gender = male)   t-tests on estimated marginal means
#>  mid vs post (gender = male)   t-tests on estimated marginal means
#>  pre vs mid (gender = female)  t-tests on estimated marginal means
#>  pre vs post (gender = female) t-tests on estimated marginal means
#>  mid vs post (gender = female) t-tests on estimated marginal means
#>  Statistic     p (Holm) Effect size CI              
#>  t(58) = -4.30 < .001   MD = -13.26 [-19.43, -7.09] 
#>  t(58) = -9.11 < .001   MD = -27.01 [-32.94, -21.08]
#>  t(58) = -4.38 < .001   MD = -13.75 [-20.03, -7.47] 
#>  t(58) = 0.94  .352     MD = 2.89   [-3.28, 9.06]   
#>  t(58) = 4.20  < .001   MD = 12.44  [6.51, 18.37]   
#>  t(58) = 3.04  .007     MD = 9.55   [3.26, 15.83]
```

## References

Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared
statistics: Measures of effect size for some common research designs.
*Psychological Methods*, 8(4), 434-447.
<https://doi.org/10.1037/1082-989X.8.4.434>

Greenhouse, S. W., & Geisser, S. (1959). On methods in the analysis of
profile data. *Psychometrika*, 24(2), 95-112.
<https://doi.org/10.1007/BF02289823>

Huynh, H., & Feldt, L. S. (1976). Estimation of the Box correction for
degrees of freedom from sample data in randomized block and split-plot
designs. *Journal of Educational Statistics*, 1(1), 69-82.
<https://doi.org/10.3102/10769986001001069>
