# Post-hoc comparisons between every pair of levels

Compares every pair of levels of `x` after an omnibus test, with the
post-hoc procedure that matches the omnibus test of
[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md),
and adjusts the p values for multiple comparisons.

## Usage

``` r
pairwise_test(
  data,
  x,
  y,
  rowid = NULL,
  type = "auto",
  paired = FALSE,
  var.equal = FALSE,
  trim = 0.2,
  p.adjust.method = "holm",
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

- trim:

  Proportion trimmed from each tail by the robust test. Default `0.2`.

- p.adjust.method:

  Method of
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html). Default
  `"holm"`.

- character.only:

  If `TRUE`, `y` is taken as a character string. Useful inside functions
  and loops.

- ...:

  Not used; unknown arguments give a warning.

## Value

A `writR_pairwise` table (a `data.table`) with one row per pair and the
columns `group1`, `group2`, `estimate` (difference of means, mean ranks
or trimmed means), `statistic`, `df`, `p.value`, `p.adjusted`, `method`
and `p.adjust.method`.

## Details

|  |  |  |
|----|----|----|
| `type` | Independent groups | Repeated measures |
| `"p"` | Games-Howell (`var.equal = FALSE`) or pooled-SD t-tests | paired t-tests |
| `"np"` | Dunn's test | Durbin-Conover test |
| `"r"` | trimmed means ([`WRS2::lincon()`](https://rdrr.io/pkg/WRS2/man/t1way.html)) | trimmed means of the differences ([`WRS2::rmmcp()`](https://rdrr.io/pkg/WRS2/man/rmanova.html)) |

`type = "auto"` picks the family with the same checks as
[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md).
The Games-Howell test already controls the family-wise error through the
studentized range distribution, so its p values are not adjusted again;
every other procedure uses `p.adjust.method` (Holm by default).

The Games-Howell, Dunn and Durbin-Conover tests are computed in closed
form, following the formulas of the PMCMRplus package (Pohlert, 2024):

- Games-Howell: \\t = (\bar{y}\_i - \bar{y}\_j) / \sqrt{s_i^2/n_i +
  s_j^2/n_j}\\ with Welch's degrees of freedom; the p value is that of
  \\q = \sqrt{2}\|t\|\\ in the studentized range distribution with `k`
  means.

- Dunn: \\z = (\bar{R}\_i - \bar{R}\_j) / \sqrt{(N(N+1)/12 - C)(1/n_i +
  1/n_j)}\\, with the tie correction \\C = \sum (t^3 - t) / (12(N -
  1))\\.

- Durbin-Conover: ranks within subjects, compared with a t statistic on
  \\bk - b - k + 1\\ degrees of freedom.

## References

Games, P. A., & Howell, J. F. (1976). Pairwise multiple comparison
procedures with unequal n's and/or variances: A Monte Carlo study.
*Journal of Educational Statistics*, 1(2), 113-125.
[doi:10.3102/10769986001002113](https://doi.org/10.3102/10769986001002113)

Dunn, O. J. (1964). Multiple comparisons using rank sums.
*Technometrics*, 6(3), 241-252.
[doi:10.1080/00401706.1964.10490181](https://doi.org/10.1080/00401706.1964.10490181)

Durbin, J. (1951). Incomplete blocks in ranking experiments. *British
Journal of Statistical Psychology*, 4(2), 85-90.
[doi:10.1111/j.2044-8317.1951.tb00299.x](https://doi.org/10.1111/j.2044-8317.1951.tb00299.x)

Holm, S. (1979). A simple sequentially rejective multiple test
procedure. *Scandinavian Journal of Statistics*, 6(2), 65-70.

## See also

[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
for the omnibus test,
[`pairs_two_sample()`](https://matcasti.github.io/writR/reference/pairs_two_sample.md)
for full two-group tests (with effect sizes) on every pair.

## Examples

``` r
# After a Welch ANOVA: Games-Howell
pairwise_test(iris, Species, Sepal.Length, type = "p")
#> <writR> Pairwise comparisons: Games-Howell 
#>   Sepal.Length by Species, p values adjusted: none (studentized range)
#>      group1     group2 estimate statistic     df p.value p.adjusted
#>      <char>     <char>    <num>     <num>  <num>  <char>     <char>
#>      setosa versicolor   -0.930   -10.521 86.538  < .001     < .001
#>      setosa  virginica   -1.582   -15.386 76.516  < .001     < .001
#>  versicolor  virginica   -0.652    -5.629 94.025  < .001     < .001

# After a Kruskal-Wallis test: Dunn's test with Holm's adjustment
pairwise_test(iris, Species, Sepal.Length, type = "np")
#> <writR> Pairwise comparisons: Dunn's test 
#>   Sepal.Length by Species, p values adjusted: holm
#>      group1     group2 estimate statistic    df p.value p.adjusted
#>      <char>     <char>    <num>     <num> <num>  <char>     <char>
#>      setosa versicolor   -53.01    -6.106    NA  < .001     < .001
#>      setosa  virginica   -84.57    -9.742    NA  < .001     < .001
#>  versicolor  virginica   -31.56    -3.635    NA  < .001     < .001

# Repeated measures
pairwise_test(stroop, time, score, rowid = subject, paired = TRUE)
#> <writR> Pairwise comparisons: Paired t-test 
#>   score by time, p values adjusted: holm
#>  group1 group2 estimate statistic    df p.value p.adjusted
#>  <char> <char>    <num>     <num> <num>  <char>     <char>
#>     pre    mid   -5.182    -2.156    59    .035       .094
#>     pre   post   -7.283    -2.205    59    .031       .094
#>     mid   post   -2.102    -0.786    59    .435       .435
```
