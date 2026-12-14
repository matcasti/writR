# Compare regression models

Compares two or more models of the same response, fitted to the same
rows with
[`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md)
or
[`nonlinear_reg()`](https://matcasti.github.io/writR/reference/nonlinear_reg.md),
by their information criteria and, for nested linear models, by an F
test of the terms that the larger model adds.

## Usage

``` r
compare_models(...)
```

## Arguments

- ...:

  Two or more results of
  [`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md)
  or
  [`nonlinear_reg()`](https://matcasti.github.io/writR/reference/nonlinear_reg.md),
  named to label them (`line = fit1, curve = fit2`).

## Value

A `writR_models` table (a `data.table`) with one row per model and the
columns of a [writR
result](https://matcasti.github.io/writR/reference/writR-result.md): `x`
names the model, `estimate` is its Akaike weight, and `statistic`, `df`,
`df.error` and `p.value` hold the F test against the model before it,
when the two are nested linear models. `model` describes the model, and
`n_par`, `r2`, `adj.r2`, `aic`, `bic`, `delta_aic`, `delta_bic` and
`weight` are added.

## Details

**Information criteria.** For each model the table gives the AIC
(Akaike, 1974) and BIC (Schwarz, 1978), each model's distance from the
best (`delta_aic`, `delta_bic`) and its Akaike weight, the relative
support for the model among those compared (Burnham & Anderson, 2002).
Lower AIC and BIC are better; models within 2 AIC units of the best have
similar support. Criteria work for any models of the same data, nested
or not, so a straight line, a polynomial and a saturation curve can be
compared.

**F test.** When a linear model contains every term of the model listed
before it, the extra sum-of-squares F test asks whether the added terms
improve the fit. List the models from the simplest to the most complex
to test each step.

## References

Akaike, H. (1974). A new look at the statistical model identification.
*IEEE Transactions on Automatic Control*, 19(6), 716-723.
[doi:10.1109/TAC.1974.1100705](https://doi.org/10.1109/TAC.1974.1100705)

Burnham, K. P., & Anderson, D. R. (2002). *Model selection and
multimodel inference* (2nd ed.). Springer.
[doi:10.1007/b97636](https://doi.org/10.1007/b97636)

Schwarz, G. (1978). Estimating the dimension of a model. *The Annals of
Statistics*, 6(2), 461-464.
[doi:10.1214/aos/1176344136](https://doi.org/10.1214/aos/1176344136)

## See also

[`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md),
[`nonlinear_reg()`](https://matcasti.github.io/writR/reference/nonlinear_reg.md).

## Examples

``` r
# Is a curve better than a line?
line <- linear_reg(mtcars, hp, mpg)
quadratic <- linear_reg(mtcars, hp, mpg, degree = 2)
exponential <- nonlinear_reg(mtcars, hp, mpg, model = "exponential")
cmp <- compare_models(line = line, quadratic = quadratic, exponential = exponential)
cmp
#> <writR> Comparison of 3 models of mpg (n = 32)
#>  Model       Terms             Parameters R²  AIC   ΔAIC  Akaike weight BIC  
#>  line        hp                2          .60 181.2 13.64 < .01         185.6
#>  quadratic   hp + hp^2         3          .76 167.6 0.00  .95           173.5
#>  exponential exponential curve 2          .69 173.6 6.02  .05           178.0
#>  F test (vs previous)      
#>                            
#>  F(1, 29) = 18.27, p < .001
#>                            
#>   Lowest AIC: quadratic.
results_text(cmp)
#> Of the 3 models of mpg, quadratic (hp + hp^2) had the lowest AIC
#> (Akaike weight = .95), followed by exponential (ΔAIC = 6.02). Quadratic
#> fitted significantly better than line, F(1, 29) = 18.27, p < .001.
```
