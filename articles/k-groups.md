# Three or more groups

## Independent groups

[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
runs the omnibus test across the levels of a grouping variable. Does
daily step count differ with the activity level the participants of the
`clinic` trial reported?

``` r

res <- k_sample(clinic, activity, steps)
res
#> <writR> Kruskal-Wallis rank sum test 
#>   steps by activity, n = 120
#>   χ²(2) = 10.25, p = .006, ε² = .09, 95% CI [.02, .21] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
plot(res)
```

![](k-groups_files/figure-html/unnamed-chunk-2-1.svg)

| `type` | Independent groups | Effect size |
|----|----|----|
| `"p"` | Fisher’s or Welch’s ANOVA (`var.equal`) | omega squared (or eta squared) |
| `"np"` | Kruskal-Wallis | rank epsilon squared |
| `"r"` | ANOVA on trimmed means | explanatory measure xi |

## Repeated measures

With `paired = TRUE`, `rowid` names the subject. The `stroop` data have
three scores per person:

``` r

res <- k_sample(stroop, time, score, rowid = subject, paired = TRUE)
res
#> <writR> Repeated measures ANOVA with Huynh-Feldt correction 
#>   score by time, n = 60 subjects
#>   F(1.79, 105.52) = 3.54, p = .037, ω² = .04, 95% CI [.00, .12] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
plot(res)
```

![](k-groups_files/figure-html/unnamed-chunk-3-1.svg)

The parametric test is a repeated-measures ANOVA, and
[`rm_anova()`](https://matcasti.github.io/writR/reference/rm_anova.md)
runs it directly. Its sphericity correction comes from Mauchly’s test by
default, or from you:

``` r

rm_anova(stroop, time, score, rowid = subject)
#> <writR> Repeated measures ANOVA with Huynh-Feldt correction 
#>   score by time, n = 60 subjects
#>   F(1.79, 105.52) = 3.54, p = .037, ω² = .04, 95% CI [.00, .12]
rm_anova(stroop, time, score, rowid = subject, sphericity = "GG")
#> <writR> Repeated measures ANOVA with Greenhouse-Geisser correction 
#>   score by time, n = 60 subjects
#>   F(1.74, 102.66) = 3.54, p = .039, ω² = .04, 95% CI [.00, .12]
```

The rank-based test for repeated measures is Friedman’s, with Kendall’s
*W* as the effect size:

``` r

k_sample(stroop, time, score, rowid = subject, paired = TRUE, type = "np")
#> <writR> Friedman rank sum test 
#>   score by time, n = 60 subjects
#>   χ²(2) = 4.13, p = .127, W = .03, 95% CI [.00, .14]
```

## Which groups differ?

A significant omnibus test says that the groups are not all equal, not
which ones differ.
[`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md)
runs the post-hoc test that matches the omnibus test:

| Omnibus                   | Post-hoc                  |
|---------------------------|---------------------------|
| Fisher’s or Welch’s ANOVA | Games-Howell              |
| Kruskal-Wallis            | Dunn’s test               |
| Repeated-measures ANOVA   | paired *t* tests          |
| Friedman                  | Durbin-Conover            |
| Trimmed means             | Wilcox’s linear contrasts |

``` r

pairwise_test(clinic, activity, steps)
#> <writR> Pairwise comparisons: Dunn's test 
#>   steps by activity, p values adjusted: holm
#>    group1   group2 estimate statistic    df p.value p.adjusted
#>    <char>   <char>    <num>     <num> <num>  <char>     <char>
#>       low moderate  -21.574    -3.085    NA    .002       .006
#>       low     high  -16.968    -1.868    NA    .062       .123
#>  moderate     high    4.606     0.493    NA    .622       .622
pairwise_test(stroop, time, score, rowid = subject, paired = TRUE)
#> <writR> Pairwise comparisons: Paired t-test 
#>   score by time, p values adjusted: holm
#>  group1 group2 estimate statistic    df p.value p.adjusted
#>  <char> <char>    <num>     <num> <num>  <char>     <char>
#>     pre    mid   -5.182    -2.156    59    .035       .094
#>     pre   post   -7.283    -2.205    59    .031       .094
#>     mid   post   -2.102    -0.786    59    .435       .435
```

Games-Howell controls the error rate by itself; the other tests are
adjusted with Holm’s method unless you choose another
(`p.adjust.method`).

[`pairs_two_sample()`](https://matcasti.github.io/writR/reference/pairs_two_sample.md)
runs a full two-group test on every pair instead, each with its effect
size and confidence interval, which is often what a table in a paper
needs:

``` r

pairs_two_sample(clinic, activity, steps)
#> <writR> Two-group tests on every pair: Wilcoxon rank sum test with continuity correction 
#>   p values adjusted: holm
#>    group1   group2                                                  text
#>    <char>   <char>                                                <char>
#>       low moderate ln(W) = 6.67, p = .002, r = -.36, 95% CI [-.54, -.15]
#>       low     high  ln(W) = 5.99, p = .071, r = -.27, 95% CI [-.52, .02]
#>  moderate     high   ln(W) = 6.17, p = .677, r = .07, 95% CI [-.24, .36]
#>  p.adjusted
#>      <char>
#>        .006
#>        .143
#>        .677
```

## Writing it up

``` r

res <- k_sample(clinic, activity, steps)
methods_text(res)$text
#> [1] "Normality of each group was checked with the Shapiro-Wilk test (rejected in at least one group). Assumptions were judged at alpha = .05. Therefore, the response steps was compared across the levels of activity with the Kruskal-Wallis rank sum test. The effect size was rank epsilon squared, with its 95% confidence interval. Analyses were run in R (version 4.6.2) with the writR package (version 2.0.0)."
report_table(pairwise_test(clinic, activity, steps))
#>  Effect           Test        Statistic p (Holm) Effect size CI
#>  low vs moderate  Dunn's test z = -3.09 .006                   
#>  low vs high      Dunn's test z = -1.87 .123                   
#>  moderate vs high Dunn's test z = 0.49  .622
```

## References

Games, P. A., & Howell, J. F. (1976). Pairwise multiple comparison
procedures with unequal n’s and/or variances: A Monte Carlo study.
*Journal of Educational Statistics*, 1(2), 113-125.
<https://doi.org/10.3102/10769986001002113>

Dunn, O. J. (1964). Multiple comparisons using rank sums.
*Technometrics*, 6(3), 241-252.
<https://doi.org/10.1080/00401706.1964.10490181>

Mauchly, J. W. (1940). Significance test for sphericity of a normal
n-variate distribution. *The Annals of Mathematical Statistics*, 11(2),
204-209. <https://doi.org/10.1214/aoms/1177731915>

Welch, B. L. (1951). On the comparison of several mean values: An
alternative approach. *Biometrika*, 38(3-4), 330-336.
<https://doi.org/10.1093/biomet/38.3-4.330>
