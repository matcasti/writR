# Equivalence tests

A non-significant test does not show that two groups are alike: it may
only mean that the study was too small to see a difference. To claim
that groups are equivalent you must say how large a difference would
matter, and then show that the difference is smaller than that. This is
what an equivalence test does.

## Two one-sided tests

[`equivalence_test()`](https://matcasti.github.io/writR/reference/equivalence_test.md)
runs two one-sided *t* tests (Schuirmann, 1987): one against the lower
bound and one against the upper bound. Equivalence is shown when both
reject, which is the same as the 90% confidence interval of the
difference lying inside the bounds (for alpha = .05).

Were the two arms of the `clinic` trial similar in age at baseline,
within 5 years?

``` r

res <- equivalence_test(clinic, arm, age, bounds = 5)
res
#> <writR> Two-sample TOST equivalence test (Welch) 
#>   age by arm, n = 120
#>   t(113.76) = 1.65, p = .051, MD = -2.27, 90% CI [-5.01, 0.48] 
#>   Equivalence not shown: the 90% CI is not inside the bounds [-5.00, 5.00].
plot(res)
```

![](equivalence_files/figure-html/unnamed-chunk-2-1.svg)

The shaded band is the region of equivalence; the point and bar are the
difference and its 90% interval.

## Bounds in standard deviations

When there is no natural unit, the bounds can be a standardized
difference, `bounds.type = "d"`. A bound of 0.3 means 0.3 standard
deviations:

``` r

equivalence_test(clinic, arm, bmi, bounds = 0.3, bounds.type = "d")
#> <writR> Two-sample TOST equivalence test (Welch) 
#>   bmi by arm, n = 120
#>   t(110.80) = -1.36, p = .088, MD = 0.19, 90% CI [-0.91, 1.28] 
#>   Equivalence not shown: the 90% CI is not inside the bounds [-1.09, 1.09].
```

Bounds can be asymmetric (`bounds = c(-2, 4)`) when a difference in one
direction matters more than in the other.

## Paired and one-sample designs

``` r

pre_post <- subset(stroop, time != "mid")
equivalence_test(pre_post, time, score, rowid = subject, paired = TRUE,
                 bounds = 0.2, bounds.type = "d")
#> <writR> Paired TOST equivalence test 
#>   score by time, n = 60 subjects
#>   t(59) = -0.66, p = .743, MD = -7.28, 90% CI [-12.80, -1.76] 
#>   Equivalence not shown: the 90% CI is not inside the bounds [-5.12, 5.12].
equivalence_test(clinic, y = bmi, test.value = 28, bounds = 1)
#> <writR> One-sample TOST equivalence test 
#>   bmi against 28, n = 120
#>   t(119) = -0.84, p = .201, MD = 0.72, 90% CI [0.18, 1.27] 
#>   Equivalence not shown: the 90% CI is not inside the bounds [-1.00, 1.00].
```

## Choosing the bounds

The bounds are the heart of the test and must be set before seeing the
data, from what is known about the outcome: the smallest change a
patient would notice, a regulatory margin, or the smallest effect your
theory cares about (Lakens, 2017). Report them, and why you chose them.

## Writing it up

``` r

lablr(res)$full
#> [1] "t(113.76) = 1.65, p = .051, MD = -2.27, 90% CI [-5.01, 0.48]"
methods_text(res)$text
#> [1] "Equivalence of age in the arm groups control and exercise was tested with two one-sided t-tests (TOST) with Welch's correction against bounds of -5 and 5, set before the analysis. Each one-sided test used alpha = .05, so equivalence was concluded when the 90% confidence interval of the mean difference lay inside the bounds. Analyses were run in R (version 4.6.2) with the writR package (version 2.2.0)."
```

## References

Lakens, D. (2017). Equivalence tests: A practical primer for t tests,
correlations, and meta-analyses. *Social Psychological and Personality
Science*, 8(4), 355-362. <https://doi.org/10.1177/1948550617697177>

Schuirmann, D. J. (1987). A comparison of the two one-sided tests
procedure and the power approach for assessing the equivalence of
average bioavailability. *Journal of Pharmacokinetics and
Biopharmaceutics*, 15(6), 657-680. <https://doi.org/10.1007/BF01068419>
