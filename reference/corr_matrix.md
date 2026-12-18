# Correlations between every pair of several variables

Runs
[`corr_test()`](https://matcasti.github.io/writR/reference/corr_test.md)
on every pair of the variables in `vars`, with the same type of
correlation for all pairs, and returns one row per pair with the
coefficient, its confidence interval and the adjusted p value. Pairs use
all the rows complete for that pair (pairwise deletion), so missing
values (`NA`) in some rows only shorten the pairs they touch. A pair
with fewer than four complete rows, or with a variable that takes a
single value in them, has no correlation: it is left out of the table
with a warning.

## Usage

``` r
corr_matrix(
  data,
  vars = NULL,
  type = "auto",
  rank.method = "spearman",
  beta = 0.2,
  nboot = 1000L,
  conf.level = 0.95,
  p.adjust.method = "holm",
  character.only = FALSE,
  ...
)

# S3 method for class 'writR_corr'
print(x, ...)

# S3 method for class 'writR_corr'
plot(x, title = NULL, subtitle = NULL, ...)
```

## Arguments

- data:

  A data frame.

- vars:

  Two or more numeric columns of `data`, with or without quotes:
  `c(mpg, wt)`, `c("mpg", "wt")` or a range such as `mpg:wt`. Defaults
  to all the numeric columns.

- type:

  `"auto"` (default), `"p"` (parametric), `"np"` (rank based) or `"r"`
  (robust). Longer spellings such as `"parametric"` are accepted.

- rank.method:

  For `type = "np"`: `"spearman"` (default) or `"kendall"`.

- beta:

  Bending constant of the percentage bend correlation, between 0 and
  0.5. Default `0.2`.

- nboot:

  Bootstrap samples for the confidence interval of the percentage bend
  correlation. Default `1000`, as in the other tests.

- conf.level:

  Confidence level of the interval. Default `0.95`.

- p.adjust.method:

  Method of [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html)
  for the p values of all pairs. Default `"holm"`.

- character.only:

  `TRUE` to give `vars` as strings held in a variable; names with or
  without quotes are read either way.

- ...:

  Not used; misspelled arguments are reported.

- x:

  A `writR_corr` table.

- title, subtitle:

  Plot labels.

## Value

A `writR_corr` table (a `data.table`) with one row per pair: `x`, `y`,
the fields of a [writR
result](https://matcasti.github.io/writR/reference/writR-result.md),
`p.adjusted` and `p.adjust.method`.
[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md) writes
each row, [`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws
the matrix and
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
describes it.

## Details

With `type = "auto"` every variable is checked with the Shapiro-Wilk
test and Pearson's correlation is used only when none departs from
normality, so that all coefficients in the table are of the same kind.

## See also

[`corr_test()`](https://matcasti.github.io/writR/reference/corr_test.md)
for one pair.

## Examples

``` r
cm <- corr_matrix(mtcars, c("mpg", "wt", "hp", "qsec"))
cm
#> <writR> Spearman's rank correlation rho for 6 pairs; p values adjusted by Holm 
#>    x    y     r             CI      p p.adjusted  n
#>  mpg   wt -0.89 [-0.95, -0.75] < .001     < .001 32
#>  mpg   hp -0.89 [-0.95, -0.77] < .001     < .001 32
#>  mpg qsec  0.47   [0.12, 0.71]   .007       .014 32
#>   wt   hp  0.77   [0.55, 0.90] < .001     < .001 32
#>   wt qsec -0.23  [-0.54, 0.14]   .215       .215 32
#>   hp qsec -0.67 [-0.84, -0.38] < .001     < .001 32
plot(cm)
```
