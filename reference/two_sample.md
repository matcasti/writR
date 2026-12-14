# Compare two groups

Compares a numeric response between the two levels of `x`, for
independent groups or for repeated measures (`paired = TRUE`), and
returns the test, an effect size with its confidence interval, and the
checks behind the choice.

## Usage

``` r
two_sample(
  data,
  x,
  y,
  rowid = NULL,
  type = "auto",
  paired = FALSE,
  var.equal = FALSE,
  trim = 0.2,
  nboot = 1000L,
  effsize.type = "unbiased",
  alternative = "two.sided",
  conf.level = 0.95,
  character.only = FALSE,
  ...
)
```

## Arguments

- data:

  A data frame.

- x:

  Name of the grouping variable, with two levels (after dropping missing
  values).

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

- trim:

  Proportion trimmed from each tail by the robust test. Default `0.2`.

- nboot:

  Bootstrap samples for the confidence interval of the robust effect
  size. Default `1000`.

- effsize.type:

  `"unbiased"` for Hedges' g (default) or `"biased"` for Cohen's d. Only
  used by the parametric test.

- alternative:

  `"two.sided"` (default), `"less"` or `"greater"`.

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

With `type = "auto"` (the default) the Shapiro-Wilk test decides between
a parametric and a non-parametric test. For independent groups each
group is checked, and Levene's test (centred on the median) decides
between Student's and Welch's t-test. For paired data the differences
are checked, since that is what the paired t-test assumes.

|  |  |  |  |
|----|----|----|----|
| `type` | Independent groups | Paired | Effect size |
| `"p"` | Student's or Welch's t-test | paired t-test | Hedges' g or Cohen's d |
| `"np"` | Wilcoxon rank-sum (Mann-Whitney) | Wilcoxon signed-rank | rank-biserial r |
| `"r"` | Yuen's test on trimmed means | Yuen's paired test | AKP robust d |

The effect size compares the first level of `x` with the second, so a
positive value means the first group is higher.

## References

Welch, B. L. (1947). The generalization of 'Student's' problem when
several different population variances are involved. *Biometrika*,
34(1-2), 28-35.
[doi:10.1093/biomet/34.1-2.28](https://doi.org/10.1093/biomet/34.1-2.28)

Mann, H. B., & Whitney, D. R. (1947). On a test of whether one of two
random variables is stochastically larger than the other. *The Annals of
Mathematical Statistics*, 18(1), 50-60.
[doi:10.1214/aoms/1177730491](https://doi.org/10.1214/aoms/1177730491)

Yuen, K. K. (1974). The two-sample trimmed t for unequal population
variances. *Biometrika*, 61(1), 165-170.
[doi:10.1093/biomet/61.1.165](https://doi.org/10.1093/biomet/61.1.165)

Hedges, L. V. (1981). Distribution theory for Glass's estimator of
effect size and related estimators. *Journal of Educational Statistics*,
6(2), 107-128.
[doi:10.3102/10769986006002107](https://doi.org/10.3102/10769986006002107)

Kerby, D. S. (2014). The simple difference formula: An approach to
teaching nonparametric correlation. *Comprehensive Psychology*, 3,
11.IT.3.1. [doi:10.2466/11.IT.3.1](https://doi.org/10.2466/11.IT.3.1)

## See also

[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
for more than two groups,
[`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md)
for every pair of levels,
[`autest()`](https://matcasti.github.io/writR/reference/autest.md) to
choose the function from the data.

## Examples

``` r
# Independent groups: tooth length by supplement
two_sample(ToothGrowth, supp, len)
#> <writR> Wilcoxon rank sum exact test 
#>   len by supp, n = 60
#>   ln(W) = 6.36, p = .064, r = .28, 95% CI [-.01, .52] 
#>   Test chosen from the assumption checks: see summary() or methods_text().

# Paired data: the same subjects at two times
st <- stroop[stroop$time != "post", ]
two_sample(st, time, score, rowid = subject, paired = TRUE)
#> <writR> Paired t-test 
#>   score by time, n = 60 subjects
#>   t(59) = -2.16, p = .035, g = -0.27, 95% CI [-0.53, -0.02] 
#>   Test chosen from the assumption checks: see summary() or methods_text().

# Force Welch's t-test and report it in Markdown
res <- two_sample(ToothGrowth, supp, len, type = "p")
lablr(res, markdown = TRUE)$full
#> [1] "$t_{~Welch}$(55.31) = 1.92, *p* = .061, $g_{~Hedges}$ = 0.49, 95% CI [-0.02, 0.99]"

# \donttest{
# Robust comparison of 20% trimmed means
two_sample(ToothGrowth, supp, len, type = "r")
#> <writR> Yuen's test on trimmed means for independent samples 
#>   len by supp, n = 60
#>   t(33.49) = 2.29, p = .029, dR = 0.64, 95% CI [0.08, 1.38] 
# }
```
