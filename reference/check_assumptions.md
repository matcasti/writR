# Check the assumptions behind a group comparison

Runs the checks that the automatic test selection of
[`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md),
[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
and
[`one_sample()`](https://matcasti.github.io/writR/reference/one_sample.md)
relies on, and returns them as a table: normality in each group
(Shapiro-Wilk), equality of variances between independent groups
(Levene's test centred on the median) and, for three or more repeated
measures, sphericity (Mauchly's test).

## Usage

``` r
check_assumptions(
  data,
  x,
  y,
  rowid = NULL,
  paired = FALSE,
  alpha = 0.05,
  character.only = FALSE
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

- paired:

  `TRUE` for repeated measures (the same subjects in both levels).
  Default `FALSE`.

- alpha:

  Significance level of the checks (default 0.05).

- character.only:

  If `TRUE`, `y` is taken as a character string. Useful inside functions
  and loops.

## Value

A `data.table` with one row per check and the columns `check`
(`"normality"`, `"variance"` or `"sphericity"`), `group`, `test`,
`statistic`, `p.value`, `met` (logical) and `note`.

## Details

Every result of writR keeps this table, so that the choice of test can
be audited later with `attr(result, "assumptions")` or explained with
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md).

## References

Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for
normality (complete samples). *Biometrika*, 52(3-4), 591-611.
[doi:10.1093/biomet/52.3-4.591](https://doi.org/10.1093/biomet/52.3-4.591)

Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of
variances. *Journal of the American Statistical Association*, 69(346),
364-367.
[doi:10.1080/01621459.1974.10482955](https://doi.org/10.1080/01621459.1974.10482955)

Mauchly, J. W. (1940). Significance test for sphericity of a normal
n-variate distribution. *The Annals of Mathematical Statistics*, 11(2),
204-209.
[doi:10.1214/aoms/1177731915](https://doi.org/10.1214/aoms/1177731915)

## See also

[`is_normal()`](https://matcasti.github.io/writR/reference/is_normal.md),
[`is_var_equal()`](https://matcasti.github.io/writR/reference/is_var_equal.md),
[`sphericity_check()`](https://matcasti.github.io/writR/reference/sphericity_check.md),
and
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
to turn the checks into a sentence.

## Examples

``` r
check_assumptions(PlantGrowth, group, weight)
#>        check  group                                  test statistic   p.value
#>       <char> <char>                                <char>     <num>     <num>
#> 1: normality   ctrl                          Shapiro-Wilk 0.9566815 0.7474734
#> 2: normality   trt1                          Shapiro-Wilk 0.9304107 0.4519440
#> 3: normality   trt2                          Shapiro-Wilk 0.9410052 0.5642519
#> 4:  variance   <NA> Levene's test (centred on the median) 1.1191857 0.3412266
#>       met   note
#>    <lgcl> <char>
#> 1:   TRUE   <NA>
#> 2:   TRUE   <NA>
#> 3:   TRUE   <NA>
#> 4:   TRUE   <NA>

# Repeated measures: normality of each occasion and sphericity
check_assumptions(stroop, time, score, rowid = subject, paired = TRUE)
#>         check  group         test statistic     p.value    met
#>        <char> <char>       <char>     <num>       <num> <lgcl>
#> 1:  normality    pre Shapiro-Wilk 0.9678039 0.113841561   TRUE
#> 2:  normality    mid Shapiro-Wilk 0.9847521 0.657135103   TRUE
#> 3:  normality   post Shapiro-Wilk 0.9643367 0.076818728   TRUE
#> 4: sphericity   <NA>      Mauchly 0.8506188 0.009168835  FALSE
#>                                                               note
#>                                                             <char>
#> 1:                                                            <NA>
#> 2:                                                            <NA>
#> 3:                                                            <NA>
#> 4: Greenhouse-Geisser epsilon = 0.870, Huynh-Feldt epsilon = 0.894
```
