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

# S3 method for class 'writR_checks'
print(x, ...)
```

## Arguments

- data:

  A data frame, or a result of writR to show the checks it kept (then
  `x` and `y` are left out).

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

- ...:

  Not used; misspelled arguments are reported.

## Value

A `data.table` with one row per check and the columns `check`
(`"normality"`, `"variance"` or `"sphericity"`), `group`, `test`,
`statistic`, `p.value`, `met` (logical) and `note`.

## Details

Every result of writR keeps this table, so that the choice of test can
be audited later with `check_assumptions(result)` (or
`attr(result, "assumptions")`) or explained with
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md).
For models
([`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md),
[`mixed_reg()`](https://matcasti.github.io/writR/reference/mixed_reg.md),
[`nonlinear_reg()`](https://matcasti.github.io/writR/reference/nonlinear_reg.md))
this is the way to see the full checks behind the one-line summary that
[`print()`](https://rdrr.io/r/base/print.html) shows.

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
#> <writR> Assumption checks (alpha = 0.05)
#>  check     group test                                  statistic p    met
#>  normality ctrl  Shapiro-Wilk                          0.957     .747 yes
#>  normality trt1  Shapiro-Wilk                          0.930     .452 yes
#>  normality trt2  Shapiro-Wilk                          0.941     .564 yes
#>  variance        Levene's test (centred on the median) 1.12      .341 yes
#>   All met. 

# Repeated measures: normality of each occasion and sphericity
check_assumptions(stroop, time, score, rowid = subject, paired = TRUE)
#> <writR> Assumption checks (alpha = 0.05)
#>  check      group test         statistic p    met
#>  normality  pre   Shapiro-Wilk 0.968     .114 yes
#>  normality  mid   Shapiro-Wilk 0.985     .657 yes
#>  normality  post  Shapiro-Wilk 0.964     .077 yes
#>  sphericity       Mauchly      0.851     .009 no 
#>  note                                                           
#>                                                                 
#>                                                                 
#>                                                                 
#>  Greenhouse-Geisser epsilon = 0.870, Huynh-Feldt epsilon = 0.894
#>   Not met: sphericity. 

# The checks kept by a result, such as a regression model
check_assumptions(linear_reg(mtcars, c(hp, wt), mpg))
#> <writR> Assumption checks (alpha = 0.05)
#>  check             group      test                        statistic p    met
#>  normality         residuals  Shapiro-Wilk                0.928     .034 no 
#>  variance          residuals  Breusch-Pagan (studentized) 0.881     .644 yes
#>  multicollinearity predictors Variance inflation factor   1.77           yes
#>  influence         rows       Cook's distance             0.424          yes
#>  note                            
#>                                  
#>  df = 2                          
#>  largest for hp                  
#>  largest at row Chrysler Imperial
#>   Not met: normality. 
```
