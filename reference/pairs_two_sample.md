# Two-group tests on every pair of levels

Runs
[`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md)
on every pair of levels of `x`, with the same test family for all pairs,
and returns the full results (statistic, effect size and confidence
interval) with adjusted p values. Use it when you want to report an
effect size for each comparison;
[`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md)
gives the classic post-hoc procedures.

## Usage

``` r
pairs_two_sample(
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
  p.adjust.method = "holm",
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

- p.adjust.method:

  Method of [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html)
  for the p values of all pairs. Default `"holm"`.

- character.only:

  If `TRUE`, `y` is taken as a character string. Useful inside functions
  and loops.

- ...:

  Not used; unknown arguments give a warning.

## Value

A `writR_pairs` table (a `data.table`) with one row per pair: `group1`,
`group2`, the fields of a [writR
result](https://matcasti.github.io/writR/reference/writR-result.md),
`p.adjusted` and `p.adjust.method`.
[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md) gives
the text of each row.

## Details

With `type = "auto"` the family is chosen once, from the checks on all
the groups (as in
[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)),
so that every pair is tested the same way.

## See also

[`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md),
[`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md),
[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md).

## Examples

``` r
res <- pairs_two_sample(iris, Species, Sepal.Length)
res
#> <writR> Two-group tests on every pair: Welch Two Sample t-test 
#>   p values adjusted: holm
#>      group1     group2
#>      <char>     <char>
#>      setosa versicolor
#>      setosa  virginica
#>  versicolor  virginica
#>                                                           text p.adjusted
#>                                                         <char>     <char>
#>  t(86.54) = -10.52, p < .001, g = -2.09, 95% CI [-2.58, -1.58]     < .001
#>  t(76.52) = -15.39, p < .001, g = -3.05, 95% CI [-3.66, -2.42]     < .001
#>   t(94.03) = -5.63, p < .001, g = -1.12, 95% CI [-1.53, -0.69]     < .001
lablr(res)$full
#> [1] "t(86.54) = -10.52, p < .001, g = -2.09, 95% CI [-2.58, -1.58]"
#> [2] "t(76.52) = -15.39, p < .001, g = -3.05, 95% CI [-3.66, -2.42]"
#> [3] "t(94.03) = -5.63, p < .001, g = -1.12, 95% CI [-1.53, -0.69]" 
```
