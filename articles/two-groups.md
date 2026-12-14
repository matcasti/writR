# One and two groups

## One group against a value

[`one_sample()`](https://matcasti.github.io/writR/reference/one_sample.md)
compares a variable with a reference value (`test.value`, zero by
default). Did the participants of the `clinic` trial start above the 120
mmHg that marks elevated systolic pressure?

``` r

res <- one_sample(clinic, sbp_pre, test.value = 120)
res
#> <writR> One Sample t-test 
#>   sbp_pre against 120, n = 120
#>   t(119) = 27.41, p < .001, g = 2.49, 95% CI [2.12, 2.85] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
plot(res)
```

![](two-groups_files/figure-html/unnamed-chunk-2-1.svg)

The three types give the one-sample *t* test with Cohen’s *d* (or
Hedges’ *g*), the Wilcoxon signed-rank test with the rank-biserial
correlation, and the test on the trimmed mean (Tukey and McLaughlin)
with a robust effect size:

``` r

one_sample(clinic, sbp_pre, test.value = 120, type = "np")
#> <writR> Wilcoxon signed rank test 
#>   sbp_pre against 120, n = 120
#>   ln(V) = 8.89, p < .001, r = 1.00, 95% CI [1.00, 1.00]
one_sample(clinic, sbp_pre, test.value = 120, type = "r")
#> <writR> One sample trimmed mean t-test 
#>   sbp_pre against 120, n = 120
#>   t(71) = 25.59, p < .001, dR = 2.50, 95% CI [2.06, 3.11]
```

## Two independent groups

[`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md)
compares the two levels of a grouping variable. The effect size compares
the first level with the second. In `clinic` the first level of `arm` is
`control`, so a positive value means the control arm ended the trial
with higher pressure than the exercise arm:

``` r

res <- two_sample(clinic, arm, sbp_post)
res
#> <writR> Two Sample t-test 
#>   sbp_post by arm, n = 120
#>   t(118) = 2.70, p = .008, g = 0.49, 95% CI [0.13, 0.85] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
plot(res)
```

![](two-groups_files/figure-html/unnamed-chunk-4-1.svg)

| `type` | Test | Effect size |
|----|----|----|
| `"p"` | Student’s or Welch’s *t* test (`var.equal`) | Hedges’ *g* (default) or Cohen’s *d* |
| `"np"` | Wilcoxon rank-sum (Mann-Whitney) | rank-biserial *r* |
| `"r"` | Yuen’s test on trimmed means | AKP robust *d* |

``` r

two_sample(clinic, arm, sbp_post, type = "p", var.equal = TRUE)
#> <writR> Two Sample t-test 
#>   sbp_post by arm, n = 120
#>   t(118) = 2.70, p = .008, g = 0.49, 95% CI [0.13, 0.85]
two_sample(clinic, arm, sbp_post, type = "p", effsize.type = "d")
#> <writR> Welch Two Sample t-test 
#>   sbp_post by arm, n = 120
#>   t(112.46) = 2.70, p = .008, d = 0.49, 95% CI [0.13, 0.86]
two_sample(clinic, arm, steps, type = "r", trim = 0.2)
#> <writR> Yuen's test on trimmed means for independent samples 
#>   steps by arm, n = 120
#>   t(61.25) = -1.65, p = .103, dR = -0.32, 95% CI [-0.67, 0.02]
```

## Paired measures

With `paired = TRUE` the two levels are two measures of the same people.
`rowid` names the subject, so the pairs are matched by identity and not
by row order. The `stroop` data have a score at three times; here we
keep two:

``` r

pre_post <- subset(stroop, time != "mid")
res <- two_sample(pre_post, time, score, rowid = subject, paired = TRUE)
res
#> <writR> Paired t-test 
#>   score by time, n = 60 subjects
#>   t(59) = -2.21, p = .031, g = -0.28, 95% CI [-0.53, -0.03] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
plot(res)
```

![](two-groups_files/figure-html/unnamed-chunk-6-1.svg)

With `type = "auto"` the checks are made on the differences, since that
is what the paired *t* test assumes.

## One-sided hypotheses

`alternative` takes `"two.sided"` (default), `"less"` or `"greater"`.
The direction refers to the first level minus the second:

``` r

two_sample(clinic, arm, sbp_post, type = "p", alternative = "less")
#> <writR> Welch Two Sample t-test 
#>   sbp_post by arm, n = 120
#>   t(112.46) = 2.70, p = .996, g = 0.49, 95% CI [0.13, 0.85]
```

## When the difference is not the question

A non-significant *p* value does not show that two groups are the same.
To show that a difference is too small to matter, use an [equivalence
test](https://matcasti.github.io/writR/articles/equivalence.md).

## Writing it up

``` r

res <- two_sample(clinic, arm, sbp_post)
lablr(res)$full
#> [1] "t(118) = 2.70, p = .008, g = 0.49, 95% CI [0.13, 0.85]"
methods_text(res)$text
#> [1] "Normality of each group was checked with the Shapiro-Wilk test (not rejected). Homogeneity of variances was checked with Levene's test (centred on the median) (not rejected). Assumptions were judged at alpha = .05. Therefore, the response sbp_post was compared across the levels of arm with the Two Sample t-test. The effect size was Hedges' g (bias-corrected standardized mean difference), with its 95% confidence interval. Analyses were run in R (version 4.6.2) with the writR package (version 2.0.0)."
```

## References

Algina, J., Keselman, H. J., & Penfield, R. D. (2005). An alternative to
Cohen’s standardized mean difference effect size. *Psychological
Methods*, 10(3), 317-328. <https://doi.org/10.1037/1082-989X.10.3.317>

Kerby, D. S. (2014). The simple difference formula: An approach to
teaching nonparametric correlation. *Comprehensive Psychology*, 3,
11.IT.3.1. <https://doi.org/10.2466/11.IT.3.1>

Yuen, K. K. (1974). The two-sample trimmed t for unequal population
variances. *Biometrika*, 61(1), 165-170.
<https://doi.org/10.1093/biomet/61.1.165>
