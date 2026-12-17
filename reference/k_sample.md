# Compare more than two groups

Compares a numeric response across the levels of `x`, for independent
groups or for repeated measures (`paired = TRUE`), and returns the
omnibus test, an effect size with its confidence interval, and the
checks behind the choice. Follow it with
[`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md)
to see which levels differ.

## Usage

``` r
k_sample(
  data,
  x,
  y,
  rowid = NULL,
  type = "auto",
  paired = FALSE,
  var.equal = FALSE,
  sphericity = "auto",
  trim = 0.2,
  nboot = 1000L,
  effsize.type = "unbiased",
  conf.level = 0.95,
  character.only = FALSE,
  ...
)
```

## Arguments

- data:

  A data frame.

- x:

  Name of the grouping variable (two or more levels).

- y:

  Name of the numeric response, quoted or not.

- rowid:

  Name of the subject identifier, for paired data. If `NULL`, values are
  paired by their order within each level of `x`.

- type:

  Test family: `"auto"` (default), `"p"` (parametric), `"np"`
  (non-parametric) or `"r"` (robust). Longer spellings such as
  `"parametric"` are accepted.

- paired:

  `TRUE` for repeated measures (the same subjects in both levels).
  Default `FALSE`.

- var.equal:

  For the parametric test on independent groups: `TRUE` for Student's
  t-test, `FALSE` (default) for Welch's. With `type = "auto"` Levene's
  test decides.

- sphericity:

  Correction for repeated measures with the parametric test: `"auto"`
  (default; from Mauchly's test), `"none"`, `"GG"` (Greenhouse-Geisser)
  or `"HF"` (Huynh-Feldt).

- trim:

  Proportion trimmed from each tail by the robust test. Default `0.2`.

- nboot:

  Bootstrap samples for the confidence interval of the robust effect
  size (independent groups). Default `1000`, as in the other tests.

- effsize.type:

  `"unbiased"` for omega squared (default) or `"biased"` for eta
  squared. Only used by the parametric tests.

- conf.level:

  Confidence level of the effect-size interval. Default `0.95`.

- character.only:

  If `TRUE`, `y` is taken as a character string. Useful inside functions
  and loops.

- ...:

  Not used; unknown arguments give a warning.

## Value

A `writR` result (see
[writR-result](https://matcasti.github.io/writR/reference/writR-result.md)).

## Details

With `type = "auto"` (the default) the Shapiro-Wilk test is run in every
group. If all look normal a parametric test is used: for independent
groups Levene's test (centred on the median) decides between Fisher's
and Welch's ANOVA; for repeated measures
[`rm_anova()`](https://matcasti.github.io/writR/reference/rm_anova.md)
applies the sphericity correction that Mauchly's test calls for.
Otherwise the rank-based test is used.

|  |  |  |  |
|----|----|----|----|
| `type` | Independent groups | Repeated measures | Effect size |
| `"p"` | Fisher's or Welch's ANOVA | repeated-measures ANOVA | omega or eta squared (partial) |
| `"np"` | Kruskal-Wallis | Friedman | epsilon squared / Kendall's W |
| `"r"` | ANOVA on trimmed means ([`WRS2::t1way()`](https://rdrr.io/pkg/WRS2/man/t1way.html)) | RM ANOVA on trimmed means ([`WRS2::rmanova()`](https://rdrr.io/pkg/WRS2/man/rmanova.html)) | explanatory measure xi / none |

## References

Welch, B. L. (1951). On the comparison of several mean values: An
alternative approach. *Biometrika*, 38(3-4), 330-336.
[doi:10.1093/biomet/38.3-4.330](https://doi.org/10.1093/biomet/38.3-4.330)

Kruskal, W. H., & Wallis, W. A. (1952). Use of ranks in one-criterion
variance analysis. *Journal of the American Statistical Association*,
47(260), 583-621.
[doi:10.1080/01621459.1952.10483441](https://doi.org/10.1080/01621459.1952.10483441)

Friedman, M. (1937). The use of ranks to avoid the assumption of
normality implicit in the analysis of variance. *Journal of the American
Statistical Association*, 32(200), 675-701.
[doi:10.1080/01621459.1937.10503522](https://doi.org/10.1080/01621459.1937.10503522)

Mair, P., & Wilcox, R. (2020). Robust statistical methods in R using the
WRS2 package. *Behavior Research Methods*, 52, 464-488.
[doi:10.3758/s13428-019-01246-w](https://doi.org/10.3758/s13428-019-01246-w)

## See also

[`rm_anova()`](https://matcasti.github.io/writR/reference/rm_anova.md)
for the repeated-measures ANOVA alone,
[`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md)
for post-hoc comparisons,
[`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md) for
factorial designs.

## Examples

``` r
# Independent groups: sepal length by species
k_sample(iris, Species, Sepal.Length)
#> <writR> Welch's ANOVA 
#>   Sepal.Length by Species, n = 150
#>   F(2, 92.21) = 138.91, p < .001, ω² = .74, 95% CI [.65, .80] 
#>   Test chosen from the assumption checks: see summary() or methods_text().

# Repeated measures: the same subjects at three times
k_sample(stroop, time, score, rowid = subject, paired = TRUE)
#> <writR> Repeated measures ANOVA with Huynh-Feldt correction 
#>   score by time, n = 60 subjects
#>   F(1.79, 105.52) = 3.54, p = .037, ω² = .04, 95% CI [.00, .12] 
#>   Test chosen from the assumption checks: see summary() or methods_text().

# Force the Kruskal-Wallis test
k_sample(iris, Species, Sepal.Length, type = "np")
#> <writR> Kruskal-Wallis rank sum test 
#>   Sepal.Length by Species, n = 150
#>   χ²(2) = 96.94, p < .001, ε² = .65, 95% CI [.57, .73] 
```
