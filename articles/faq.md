# Frequently asked questions

### Why does writR use Levene’s test and not Bartlett’s or the F test?

The *F* test and Bartlett’s test assume that the data are normal, and
they are very sensitive to that assumption: with skewed data or heavy
tails they reject equal variances far more often than they should, even
when the variances are equal (Conover, Johnson & Johnson, 1981). That is
the opposite of what a check is for. Levene’s test centred on the median
(the Brown-Forsythe version) keeps its error rate close to the nominal
level with non-normal data, and has good power.

There is also a simpler argument. Welch’s tests lose very little when
the variances are equal and protect you when they are not. If you would
rather not depend on a variance check at all, name the parametric test
and keep the default `var.equal = FALSE`:

``` r

two_sample(ToothGrowth, supp, len, type = "p")
#> <writR> Welch Two Sample t-test 
#>   len by supp, n = 60
#>   t(55.31) = 1.92, p = .061, g = 0.49, 95% CI [-0.02, 0.99]
```

### Why did the test change when I added data?

With `type = "auto"`, the test depends on the checks, and the checks
depend on the data. A few new values can move a Shapiro-Wilk *p* value
across .05. If the analysis is planned, name the test with `type`, and
the checks are no longer run. See [How writR chooses a
test](https://matcasti.github.io/writR/articles/choosing-a-test.md).

### Why is the Wilcoxon statistic written as ln(W)?

*W* (and *V* for paired data) grows with the square of the sample size
and quickly runs to five or six digits. Its natural logarithm keeps the
text short; the *p* value is computed from *W* itself. The value is in
`res$statistic` if you prefer to report *W*.

### The Greek letters do not show in my PDF.

pdfLaTeX and the [`pdf()`](https://rdrr.io/r/grDevices/pdf.html) device
do not handle Unicode letters such as chi or omega. Use
`markdown = TRUE` (which writes them as LaTeX math), knit with XeLaTeX
or LuaLaTeX, or set `options(writR.ascii = TRUE)` to write their names
(`chi2`, `omega2`). See [Reporting in R Markdown and
Quarto](https://matcasti.github.io/writR/articles/reporting.md).

### Which effect size does each test report?

| Test | Effect size |
|----|----|
| *t* tests | Hedges’ *g* (default) or Cohen’s *d* |
| Wilcoxon tests | rank-biserial correlation |
| Yuen’s tests | AKP robust *d* |
| ANOVA, Welch’s ANOVA | omega squared (default) or eta squared |
| Repeated-measures and factorial ANOVA | partial omega squared (default) or partial eta squared |
| Kruskal-Wallis | rank epsilon squared |
| Friedman | Kendall’s *W* |
| Trimmed-means ANOVA | explanatory measure of effect size |
| Chi-squared | Cramer’s *V*, or Pearson’s *C* for goodness of fit |
| Fisher’s exact test (2 x 2) | odds ratio |
| McNemar | Cohen’s *g* |
| Correlations | the coefficient itself |
| Linear and mixed regression | the coefficient *b* and the standardized coefficient β; R² (marginal and conditional R² and the ICC for mixed models) |
| Comparison of models | Akaike weight |

All come with a confidence interval, computed with effectsize or WRS2.

### What happens to missing values?

Rows with a missing response or group are dropped, and the number of
observations actually used is printed with the result (`n`). For paired
data, a subject with a missing measure is dropped from every condition,
because the test needs complete pairs;
[`clean_data()`](https://matcasti.github.io/writR/reference/clean_data.md)
shows what is kept.

### My repeated measures have missing visits, or time is a number.

The repeated-measures tests and
[`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md) need
every subject measured in every condition, so a subject with a missing
visit is dropped. A linear mixed model keeps every observation, takes
numeric predictors (days, doses, age) and groups of any size:
`mixed_reg(data, x = time, y = score, group = subject)` gives each
subject their own intercept, and `random = "slope"` their own slope as
well. The [regression
article](https://matcasti.github.io/writR/articles/regression.md) shows
it in full.

### My paired data are in wide format.

writR works with long data: one row per measure.
[`to_long()`](https://matcasti.github.io/writR/reference/to_long.md)
turns one column per occasion into one row per occasion, and the subject
column goes to `rowid`:

``` r

set.seed(1)
wide <- data.frame(subject = 1:20, pre = round(rnorm(20, 140, 12)),
                   post = round(rnorm(20, 134, 12)))
long <- to_long(wide, c(pre, post), id = subject, values_to = "sbp")
two_sample(long, time, sbp, paired = TRUE, rowid = subject)
#> <writR> Paired t-test 
#>   sbp by time, n = 20 subjects
#>   t(19) = 2.25, p = .036, g = 0.48, 95% CI [0.03, 0.93] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
```

[`clean_data()`](https://matcasti.github.io/writR/reference/clean_data.md)
with `wide = TRUE` goes the other way:

``` r

head(clean_data(stroop, time, score, rowid = subject, paired = TRUE, wide = TRUE))
#> Key: <rowid>
#>     rowid   pre   mid  post
#>    <fctr> <num> <num> <num>
#> 1:    S01 147.7 166.6 160.6
#> 2:    S02 158.8 167.3 173.3
#> 3:    S03 161.7 146.2 185.3
#> 4:    S04 148.1 141.5 193.5
#> 5:    S05 170.7 206.4 201.7
#> 6:    S06  99.7 127.4 133.5
```

### Can I use names in quotes?

Yes. Names can be given bare (`arm`) or quoted (`"arm"`). To pass names
stored in a variable, use `character.only = TRUE`:

``` r

v <- "sbp_post"
two_sample(clinic, "arm", v, character.only = TRUE)
#> <writR> Two Sample t-test 
#>   sbp_post by arm, n = 120
#>   t(118) = 2.70, p = .008, g = 0.49, 95% CI [0.13, 0.85] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
```

### How do I know the numbers are right?

Every statistic, p value, interval and effect size is checked against
the implementation that defines it: base R, afex, emmeans, effectsize,
WRS2, PMCMRplus, sandwich, lmtest and car. The [validation
article](https://matcasti.github.io/writR/articles/validation.md)
recomputes 180 of these comparisons each time the website is built and
shows both values side by side.

### Does writR replace a statistician?

No. It runs common tests correctly and writes them up consistently, but
the design of a study, the choice of the outcome, the handling of
missing data and the interpretation of the results are still your
decisions.

### How do I cite writR?

``` r

citation("writR")
#> To cite package 'writR' in publications use:
#> 
#>   Castillo-Aguilar, M. (2026). writR: Inferential statistics and
#>   reporting in APA style. R package version 2.0.0.
#>   https://doi.org/10.5281/zenodo.4603838
#> 
#> A BibTeX entry for LaTeX users is
#> 
#>   @Manual{,
#>     title = {{writR}: Inferential Statistics and Reporting in {APA} Style},
#>     author = {Matías Castillo-Aguilar},
#>     year = {2026},
#>     note = {R package version 2.0.0},
#>     doi = {10.5281/zenodo.4603838},
#>     url = {https://matcasti.github.io/writR/},
#>   }
```

### References

Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of
variances. *Journal of the American Statistical Association*, 69(346),
364-367. <https://doi.org/10.1080/01621459.1974.10482955>

Conover, W. J., Johnson, M. E., & Johnson, M. M. (1981). A comparative
study of tests for homogeneity of variances, with applications to the
outer continental shelf bidding data. *Technometrics*, 23(4), 351-361.
<https://doi.org/10.1080/00401706.1981.10487680>
