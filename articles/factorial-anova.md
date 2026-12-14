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

## Writing it up

``` r

methods_text(res)$text
#> [1] "The response score was analysed with an analysis of variance (ANOVA) with type 3 sums of squares and between-subject factor gender and within-subject factor time. Sphericity was checked with Mauchly's test and no correction was needed. Effect sizes were partial omega squared, with 95% confidence intervals. Analyses were run in R (version 4.6.2) with the writR package (version 2.0.0)."
report_table(res)
#>  Effect      Test                    Statistic         p      Effect size
#>  gender      Fisher's ANOVA          F(1, 58) = 18.78  < .001 ω² = .23   
#>  time        Repeated measures ANOVA F(2, 116) = 5.99  .003   ω² = .01   
#>  gender:time Repeated measures ANOVA F(2, 116) = 41.93 < .001 ω² = .08   
#>  CI        
#>  [.07, .40]
#>  [.00, .06]
#>  [.01, .18]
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
