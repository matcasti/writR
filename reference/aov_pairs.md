# Post-hoc comparisons after a factorial ANOVA

Compares every pair of levels of a term of an
[`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md) model
through its estimated marginal means (Searle, Speed & Milliken, 1980),
computed with emmeans from the fitted model. With `by`, the pairs are
compared within each level of the other factors (simple effects), which
is the usual follow-up of a significant interaction.

## Usage

``` r
aov_pairs(
  x,
  term,
  by = NULL,
  p.adjust.method = "holm",
  conf.level = 0.95,
  character.only = FALSE,
  ...
)
```

## Arguments

- x:

  A result of
  [`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md).

- term:

  The factor (or factors, for their cells) whose levels are compared,
  named with or without quotes.

- by:

  Factors within whose levels the pairs are compared (`NULL`, the
  default, averages over them).

- p.adjust.method:

  Method of
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html). Default
  `"holm"`.

- conf.level:

  Confidence level of the mean differences. Default `0.95`.

- character.only:

  If `TRUE`, the names are taken as character strings.

- ...:

  Not used; unknown arguments give a warning.

## Value

A `writR_pairwise` table (a `data.table`) with one row per pair: the two
levels (`group1`, `group2`), the level of `by` (when given), the mean
difference (`estimate`) with its confidence interval, the t statistic,
its degrees of freedom and the raw and adjusted p values. It prints,
becomes a data frame and is written by
[`results_text()`](https://matcasti.github.io/writR/reference/results_text.md)
and
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md).

## Details

Each comparison is a t test on the model's error term (the multivariate
model for within-subject factors, so sphericity is not assumed), with
the mean difference and its confidence interval. P values are adjusted
within each level of `by` (each family of comparisons).

## References

Lenth, R. V. (2024). *emmeans: Estimated marginal means, aka
least-squares means*. R package.
<https://CRAN.R-project.org/package=emmeans>

Searle, S. R., Speed, F. M., & Milliken, G. A. (1980). Population
marginal means in the linear model: An alternative to least squares
means. *The American Statistician*, 34(4), 216-221.
[doi:10.1080/00031305.1980.10483031](https://doi.org/10.1080/00031305.1980.10483031)

## See also

[`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md) for the
ANOVA,
[`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md)
for one factor without a model.

## Examples

``` r
res <- aov_r(stroop, score, between = gender, within = time, rowid = subject)

# The interaction is significant: compare the times within each gender
aov_pairs(res, time, by = gender)
#> <writR> Pairwise comparisons: t-tests on estimated marginal means 
#>   score by time within gender, p values adjusted by the Holm method
#>  gender group1 group2 estimate           95% CI statistic    df p.value
#>  <char> <char> <char>    <num>           <char>     <num> <num>  <char>
#>    male    pre    mid   -13.26  [-19.43, -7.09]     -4.30    58  < .001
#>    male    pre   post   -27.01 [-32.94, -21.08]     -9.11    58  < .001
#>    male    mid   post   -13.75  [-20.03, -7.47]     -4.38    58  < .001
#>  female    pre    mid     2.89    [-3.28, 9.06]      0.94    58    .352
#>  female    pre   post    12.44    [6.51, 18.37]      4.20    58  < .001
#>  female    mid   post     9.55    [3.26, 15.83]      3.04    58    .004
#>  p.adjusted
#>      <char>
#>      < .001
#>      < .001
#>      < .001
#>        .352
#>      < .001
#>        .007

# A main effect, averaged over gender
aov_pairs(res, time)
#> <writR> Pairwise comparisons: t-tests on estimated marginal means 
#>   score by time, p values adjusted by the Holm method
#>  group1 group2 estimate          95% CI statistic    df p.value p.adjusted
#>  <char> <char>    <num>          <char>     <num> <num>  <char>     <char>
#>     pre    mid    -5.18  [-9.54, -0.82]     -2.38    58    .021       .041
#>     pre   post    -7.28 [-11.48, -3.09]     -3.48    58  < .001       .003
#>     mid   post    -2.10   [-6.55, 2.34]     -0.95    58    .348       .348
```
