# One-sample test against a reference value

Tests whether the centre of a numeric variable differs from `test.value`
and returns the test, an effect size with its confidence interval, and
the checks behind the choice of test.

## Usage

``` r
one_sample(
  data,
  y,
  type = "auto",
  test.value = 0,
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

- y:

  Name of the numeric response, quoted or not.

- type:

  Test family: `"auto"` (default), `"p"` (parametric), `"np"`
  (non-parametric) or `"r"` (robust). Longer spellings such as
  `"parametric"` are accepted.

- test.value:

  The reference value (\\\mu_0\\). Default `0`.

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
Print it, pass it to
[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md) for
inline text, to
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
for a methods paragraph or to
[plot()](https://matcasti.github.io/writR/reference/plot.writR.md) for a
figure.

## Details

With `type = "auto"` (the default) the Shapiro-Wilk test decides: if the
values look normal, a one-sample Student's t-test is used; otherwise the
Wilcoxon signed-rank test. You can force a family with `type`:

|  |  |  |
|----|----|----|
| `type` | Test | Effect size |
| `"p"` | Student's t-test ([`stats::t.test()`](https://rdrr.io/r/stats/t.test.html)) | Hedges' g or Cohen's d |
| `"np"` | Wilcoxon signed-rank test ([`stats::wilcox.test()`](https://rdrr.io/r/stats/wilcox.test.html)) | rank-biserial r |
| `"r"` | Test on the trimmed mean (Tukey and McLaughlin, 1963) | AKP robust d ([`WRS2::dep.effect()`](https://rdrr.io/pkg/WRS2/man/yuend.html)) |

The robust test compares the `trim`-trimmed mean with `test.value` using
the winsorized variance, \\t = (\bar{x}\_t - \mu_0) / (s_w / ((1 -
2\gamma)\sqrt{n}))\\ with \\n - 2g - 1\\ degrees of freedom, where \\g =
\lfloor \gamma n \rfloor\\.

## References

Student (1908). The probable error of a mean. *Biometrika*, 6(1), 1-25.
[doi:10.1093/biomet/6.1.1](https://doi.org/10.1093/biomet/6.1.1)

Wilcoxon, F. (1945). Individual comparisons by ranking methods.
*Biometrics Bulletin*, 1(6), 80-83.
[doi:10.2307/3001968](https://doi.org/10.2307/3001968)

Tukey, J. W., & McLaughlin, D. H. (1963). Less vulnerable confidence and
significance procedures for location based on a single sample. *Sankhya
A*, 25(3), 331-352.

Algina, J., Keselman, H. J., & Penfield, R. D. (2005). An alternative to
Cohen's standardized mean difference effect size. *Psychological
Methods*, 10(3), 317-328.
[doi:10.1037/1082-989X.10.3.317](https://doi.org/10.1037/1082-989X.10.3.317)

## See also

[`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md)
for two groups,
[`autest()`](https://matcasti.github.io/writR/reference/autest.md) to
choose the function from the data,
[`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md)
for the checks alone.

## Examples

``` r
# Is the mean tooth length different from 20?
one_sample(ToothGrowth, len, test.value = 20)
#> <writR> One Sample t-test 
#>   len against 20, n = 60
#>   t(59) = -1.20, p = .234, g = -0.15, 95% CI [-0.40, 0.10] 
#>   Test chosen from the assumption checks: see summary() or methods_text().

# Force the non-parametric test and get the text for a report
res <- one_sample(ToothGrowth, len, type = "np", test.value = 20)
lablr(res)$full
#> [1] "ln(V) = 6.62, p = .323, r = -.15, 95% CI [-.42, .14]"

# \donttest{
# Robust test on the 20% trimmed mean
one_sample(ToothGrowth, len, type = "r", test.value = 20)
#> <writR> One sample trimmed mean t-test 
#>   len against 20, n = 60
#>   t(35) = -0.60, p = .549, dR = -0.08, 95% CI [-0.38, 0.20] 
# }
```
