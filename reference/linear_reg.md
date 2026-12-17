# Linear regression

Fits a linear model by ordinary least squares, checks its assumptions
and returns one row per coefficient, with its confidence interval, t
test and standardized coefficient, ready for
[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md),
[`results_text()`](https://matcasti.github.io/writR/reference/results_text.md)
and
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md).

## Usage

``` r
linear_reg(
  data,
  x,
  y,
  formula = NULL,
  type = "auto",
  degree = 1,
  conf.level = 0.95,
  character.only = FALSE,
  ...
)
```

## Arguments

- data:

  A data frame.

- x:

  Predictors, named with or without quotes, in
  [`c()`](https://rdrr.io/r/base/c.html) or as a range (`age:bmi`).
  Ignored when `formula` is given.

- y:

  The numeric response. Ignored when `formula` is given.

- formula:

  A model formula (`y ~ a + b`), for models that `x` and `y` cannot
  describe.

- type:

  `"auto"` (default), `"p"` (usual standard errors) or `"r"` (HC3
  standard errors). See Details.

- degree:

  Degree of the polynomial for each numeric predictor in `x` (1, the
  default, is a straight line; 2 adds a squared term).

- conf.level:

  Confidence level of the intervals. Default `0.95`.

- character.only:

  `TRUE` to give the column names as strings held in variables; names
  with or without quotes are read either way.

- ...:

  Not used; unknown arguments give a warning.

## Value

A `writR_reg` table (a `data.table`) with one row per coefficient and
the columns of a [writR
result](https://matcasti.github.io/writR/reference/writR-result.md): `x`
holds the coefficient, `estimate` the unstandardized coefficient *b*
with its confidence interval, `statistic` and `df` its t test;
`std.error`, `beta`, `beta.low` and `beta.high` are added. The model
test, R squared, adjusted R squared, AIC and BIC are in
`attr(, "info")$fit`, the checks in
[`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md)
and the fitted [`stats::lm()`](https://rdrr.io/r/stats/lm.html) model in
`attr(, "model")`.

## Details

Name the predictors in `x` and the response in `y` for simple, multiple
and polynomial regression, or give a `formula` for anything
[`stats::lm()`](https://rdrr.io/r/stats/lm.html) accepts: interactions
(`a * b`), transformations (`log(dose)`) or splines
(`splines::ns(age, 3)`).

**Checks.** The residuals are checked for normality (Shapiro-Wilk, up to
5000 residuals; above that the coefficients are approximately normal
whatever the residuals), constant variance (the studentized
Breusch-Pagan test of Koenker, 1981), multicollinearity (generalized
variance inflation factors, Fox & Monette, 1992, for models without
interactions or powers, where they are not meaningful) and influential
rows (Cook's distance above 1).

**Standard errors.** With `type = "auto"` (default), the usual standard
errors are kept when the variance of the residuals is constant and
replaced by the heteroscedasticity-consistent HC3 estimator (Long &
Ervin, 2000) when the Breusch-Pagan test rejects it. `type = "p"` always
uses the usual ones and `type = "r"` always uses HC3. The model F test
follows the same choice (a Wald test with HC3).

**Standardized coefficients.** `beta` is the change in the response, in
standard deviations, per standard deviation of a numeric term, or
between the levels of a factor (standardizing only the response). It is
left empty for terms that mix factors and numbers.

**Large data.** Everything is computed from the QR decomposition that
[`stats::lm()`](https://rdrr.io/r/stats/lm.html) already holds, without
matrices of size n by n, so the time grows linearly with the number of
rows.

## References

Cook, R. D. (1977). Detection of influential observation in linear
regression. *Technometrics*, 19(1), 15-18.
[doi:10.1080/00401706.1977.10489493](https://doi.org/10.1080/00401706.1977.10489493)

Fox, J., & Monette, G. (1992). Generalized collinearity diagnostics.
*Journal of the American Statistical Association*, 87(417), 178-183.
[doi:10.1080/01621459.1992.10475190](https://doi.org/10.1080/01621459.1992.10475190)

Koenker, R. (1981). A note on studentizing a test for
heteroscedasticity. *Journal of Econometrics*, 17(1), 107-112.
[doi:10.1016/0304-4076(81)90062-2](https://doi.org/10.1016/0304-4076%2881%2990062-2)

Long, J. S., & Ervin, L. H. (2000). Using heteroscedasticity consistent
standard errors in the linear regression model. *The American
Statistician*, 54(3), 217-224.
[doi:10.1080/00031305.2000.10474549](https://doi.org/10.1080/00031305.2000.10474549)

## See also

[`mixed_reg()`](https://matcasti.github.io/writR/reference/mixed_reg.md)
for grouped or repeated data,
[`nonlinear_reg()`](https://matcasti.github.io/writR/reference/nonlinear_reg.md)
for curves that are not linear in their parameters,
[`compare_models()`](https://matcasti.github.io/writR/reference/compare_models.md)
to choose between models,
[`corr_test()`](https://matcasti.github.io/writR/reference/corr_test.md)
for the association of two variables.

## Examples

``` r
# Simple regression
fit <- linear_reg(clinic, sbp_pre, sbp_post)
fit
#> <writR> Linear regression of sbp_post
#>   n = 120
#>   Model: F(1, 118) = 356.61, p < .001, R² = .75, adjusted R² = .75 
#>         term      b          95% CI     SE      t      p      β
#>       <char> <char>          <char> <char> <char> <char> <char>
#>  (Intercept) -19.57 [-36.87, -2.27]   8.74  -2.24   .027       
#>      sbp_pre   1.08    [0.97, 1.20]  0.057  18.88 < .001   0.87
#>   Checks: all met.
results_text(fit)
#> The linear regression of sbp_post on sbp_pre explained 75.1% of its
#> variance, F(1, 118) = 356.61, p < .001, R² = .75, adjusted R² = .75.
#> sbp_post increased by 1.08 per unit of sbp_pre (b = 1.08, 95% CI [0.97,
#> 1.20], t(118) = 18.88, p < .001, β = 0.87).

# Multiple regression with a factor
linear_reg(clinic, c(sbp_pre, age, arm), sbp_post)
#> <writR> Multiple linear regression of sbp_post
#>   n = 120
#>   Model: F(3, 116) = 176.82, p < .001, R² = .82, adjusted R² = .82 
#>            term      b          95% CI     SE      t      p      β
#>          <char> <char>          <char> <char> <char> <char> <char>
#>     (Intercept) -17.99 [-33.93, -2.06]   8.05  -2.24   .027       
#>         sbp_pre   1.09    [0.99, 1.19]  0.050  21.91 < .001   0.87
#>             age  0.032 [-0.105, 0.170]  0.070   0.47   .642   0.02
#>  arm [exercise]  -8.33 [-10.80, -5.86]   1.25  -6.68 < .001  -0.53
#>   Checks: all met.

# A curve: a quadratic term for each numeric predictor
linear_reg(mtcars, hp, mpg, degree = 2)
#> <writR> Polynomial regression of mpg
#>   n = 32
#>   Model: F(2, 29) = 44.95, p < .001, R² = .76, adjusted R² = .74 
#>         term       b             95% CI       SE      t      p
#>       <char>  <char>             <char>   <char> <char> <char>
#>  (Intercept)   40.41     [34.80, 46.01]     2.74  14.74 < .001
#>           hp   -0.21     [-0.28, -0.14]    0.035  -6.11 < .001
#>         hp^2 0.00042 [0.00022, 0.00062] 0.000098   4.27 < .001
#>   Checks: all met.

# Any model formula: an interaction
linear_reg(clinic, formula = sbp_post ~ sbp_pre * arm)
#> <writR> Multiple linear regression of sbp_post
#>   n = 120
#>   Model: F(3, 116) = 176.95, p < .001, R² = .82, adjusted R² = .82 
#>                      term      b            95% CI     SE      t      p
#>                    <char> <char>            <char> <char> <char> <char>
#>               (Intercept) -19.81   [-38.77, -0.85]   9.57  -2.07   .041
#>                   sbp_pre   1.11      [0.99, 1.24]  0.063  17.67 < .001
#>            arm [exercise] -0.081 [-30.483, 30.322]  15.35  -0.01   .996
#>  sbp_pre × arm [exercise] -0.054   [-0.254, 0.146]   0.10  -0.53   .594
#>   Checks: all met.
```
