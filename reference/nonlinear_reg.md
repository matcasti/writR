# Nonlinear regression

Fits a curve that is not linear in its parameters (growth, saturation or
decay) by nonlinear least squares, checks the residuals and returns one
row per parameter, with its confidence interval and t test, ready for
[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md),
[`results_text()`](https://matcasti.github.io/writR/reference/results_text.md)
and
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md).

## Usage

``` r
nonlinear_reg(
  data,
  x,
  y,
  model = "logistic",
  formula = NULL,
  start = NULL,
  type = "auto",
  conf.level = 0.95,
  character.only = FALSE,
  ...
)
```

## Arguments

- data:

  A data frame.

- x:

  The numeric predictor (the x axis of the curve). Ignored when
  `formula` is given.

- y:

  The numeric response. Ignored when `formula` is given.

- model:

  The curve: `"logistic"` (default), `"gompertz"`, `"michaelis-menten"`,
  `"asymptotic"`, `"exponential"` or `"power"`. Ignored when `formula`
  is given.

- formula:

  A model formula with parameters, such as `y ~ a * exp(b * x)`, for a
  curve that `model` does not cover.

- start:

  Starting values of the parameters of `formula`, as a named vector or
  list. Required with `formula`; with `model` they replace the automatic
  starting values.

- type:

  `"auto"` (default), `"p"` (usual standard errors) or `"r"` (HC3
  standard errors).

- conf.level:

  Confidence level of the intervals. Default `0.95`.

- character.only:

  `TRUE` to give the column names as strings held in variables; names
  with or without quotes are read either way.

- ...:

  Not used; unknown arguments give a warning.

## Value

A `writR_reg` table (a `data.table`) with one row per parameter and the
columns of a [writR
result](https://matcasti.github.io/writR/reference/writR-result.md): `x`
holds the parameter and `estimate` its value with its confidence
interval; `std.error` and `description` (what the parameter means) are
added. The residual standard deviation, pseudo R squared, AIC and BIC
are in `attr(, "info")$fit`, the checks in
[`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md)
and the fitted [`stats::nls()`](https://rdrr.io/r/stats/nls.html) model
in `attr(, "model")`.

## Details

The built-in models find their own starting values, so only the data are
needed:

|  |  |  |
|----|----|----|
| `model` | Curve | Parameters |
| `"logistic"` | \\Asym / (1 + e^{(xmid - x) / scal})\\ | upper asymptote, x at half of it, scale |
| `"gompertz"` | \\Asym \\ e^{-b_2 b_3^x}\\ | upper asymptote, displacement, rate |
| `"michaelis-menten"` | \\Vm \\ x / (K + x)\\ | maximum, x at half of it |
| `"asymptotic"` | \\Asym + (R0 - Asym) e^{-e^{lrc} x}\\ | asymptote, value at 0, log rate |
| `"exponential"` | \\a \\ e^{b x}\\ | value at 0, rate |
| `"power"` | \\a \\ x^b\\ | value at 1, exponent |

For any other curve give a `formula` with the parameters as names that
are not columns of `data`, and their starting values in `start`, for
example `formula = y ~ a * (1 - exp(-k * x))` and
`start = c(a = 10, k = 0.1)`.

**Checks.** The residuals are checked for normality (Shapiro-Wilk) and
for constant variance (studentized Breusch-Pagan test of the squared
residuals on the fitted values). With `type = "auto"` (default) the
usual standard errors are replaced by HC3 heteroscedasticity-consistent
ones, computed from the gradient of the curve, when the variance is not
constant.

**Intervals.** Confidence intervals are Wald intervals from the t
distribution, which are exact for a model that is linear in its
parameters and close to exact when the curve is nearly linear around the
estimates.

## References

Bates, D. M., & Watts, D. G. (1988). *Nonlinear regression analysis and
its applications*. Wiley.
[doi:10.1002/9780470316757](https://doi.org/10.1002/9780470316757)

Pinheiro, J. C., & Bates, D. M. (2000). *Mixed-effects models in S and
S-PLUS*. Springer. [doi:10.1007/b98882](https://doi.org/10.1007/b98882)

## See also

[`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md)
for models linear in their parameters (including polynomials),
[`compare_models()`](https://matcasti.github.io/writR/reference/compare_models.md)
to choose between curves.

## Examples

``` r
# Saturation: reaction rate by substrate concentration
treated <- Puromycin[Puromycin$state == "treated", ]
fit <- nonlinear_reg(treated, conc, rate, model = "michaelis-menten")
fit
#> <writR> Nonlinear regression (Michaelis-Menten curve) of rate
#>   n = 12
#>   Model: pseudo-R² = .96, residual SD = 10.93, AIC = 95.3 
#>    term estimate           95% CI     SE      t      p
#>  <char>   <char>           <char> <char> <char> <char>
#>      Vm   212.68 [197.20, 228.16]   6.95  30.61 < .001
#>       K    0.064   [0.046, 0.083] 0.0083   7.74 < .001
#>   Checks: all met.
results_text(fit)
#> A Michaelis-Menten curve fitted rate on conc with a residual standard
#> deviation of 10.93 (pseudo-R² = .96). Vm, the upper asymptote, was
#> 212.68, 95% CI [197.20, 228.16], t(10) = 30.61, p < .001. K, the x at
#> half the asymptote, was 0.064, 95% CI [0.046, 0.083], t(10) = 7.74, p <
#> .001.

# Growth: height of loblolly pines by age
nonlinear_reg(Loblolly, age, height, model = "asymptotic")
#> <writR> Nonlinear regression (asymptotic curve) of height
#>   n = 84
#>   Model: pseudo-R² = .99, residual SD = 1.71, AIC = 333.6 
#>    term estimate          95% CI     SE      t      p
#>  <char>   <char>          <char> <char> <char> <char>
#>    Asym   102.26 [90.27, 114.25]   6.02  16.97 < .001
#>      R0    -8.53  [-9.66, -7.40]   0.57 -15.05 < .001
#>     lrc    -3.25  [-3.42, -3.07]  0.087 -37.48 < .001
#>   Checks: not met: variance. HC3 standard errors were used.

# Any curve, with starting values
nonlinear_reg(treated, formula = rate ~ Vm * conc / (K + conc),
              start = c(Vm = 200, K = 0.1))
#> <writR> Nonlinear regression (nonlinear curve) of rate
#>   n = 12
#>   Model: pseudo-R² = .96, residual SD = 10.93, AIC = 95.3 
#>    term estimate           95% CI     SE      t      p
#>  <char>   <char>           <char> <char> <char> <char>
#>      Vm   212.68 [197.20, 228.16]   6.95  30.61 < .001
#>       K    0.064   [0.046, 0.083] 0.0083   7.74 < .001
#>   Checks: all met.
```
