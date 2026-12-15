# Compare regression models

Compares two or more models of the same response, fitted to the same
rows with
[`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md),
[`mixed_reg()`](https://matcasti.github.io/writR/reference/mixed_reg.md)
or
[`nonlinear_reg()`](https://matcasti.github.io/writR/reference/nonlinear_reg.md),
by their information criteria and, for nested models, by a test of what
the larger model adds: an F test for linear models and a
likelihood-ratio test for mixed models.

## Usage

``` r
compare_models(...)
```

## Arguments

- ...:

  Two or more results of
  [`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md),
  [`mixed_reg()`](https://matcasti.github.io/writR/reference/mixed_reg.md)
  or
  [`nonlinear_reg()`](https://matcasti.github.io/writR/reference/nonlinear_reg.md),
  named to label them (`line = fit1, curve = fit2`).

## Value

A `writR_models` table (a `data.table`) with one row per model and the
columns of a [writR
result](https://matcasti.github.io/writR/reference/writR-result.md): `x`
names the model, `estimate` is its Akaike weight, and `statistic`, `df`,
`df.error` and `p.value` hold the F test or likelihood-ratio test
against the model before it, when the two are nested linear or mixed
models. `model` describes the model; `n_par` is the number of parameters
counted by AIC and BIC (the coefficients, the residual variance and, for
mixed models, the variances and correlations of the random effects);
`r2` (the marginal R squared for mixed models), `adj.r2`, `aic`, `bic`,
`delta_aic`, `delta_bic` and `weight` are added.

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

**Mixed models.** Mixed models fitted by REML are refitted by maximum
likelihood, so that all criteria compare likelihoods of the same kind (a
REML likelihood depends on the fixed effects and cannot compare models
that differ in them; Pinheiro & Bates, 2000). When a mixed model
contains every fixed term and every random effect of the model before
it, a likelihood-ratio test (Wilks, 1938) compares them. A test that
adds random effects is conservative, because it tests a variance at
zero, the boundary of its range; the methods text says so. The R squared
column holds the marginal R squared of mixed models.

## References

Akaike, H. (1974). A new look at the statistical model identification.
*IEEE Transactions on Automatic Control*, 19(6), 716-723.
[doi:10.1109/TAC.1974.1100705](https://doi.org/10.1109/TAC.1974.1100705)

Burnham, K. P., & Anderson, D. R. (2002). *Model selection and
multimodel inference* (2nd ed.). Springer.
[doi:10.1007/b97636](https://doi.org/10.1007/b97636)

Pinheiro, J. C., & Bates, D. M. (2000). *Mixed-effects models in S and
S-PLUS*. Springer. [doi:10.1007/b98882](https://doi.org/10.1007/b98882)

Schwarz, G. (1978). Estimating the dimension of a model. *The Annals of
Statistics*, 6(2), 461-464.
[doi:10.1214/aos/1176344136](https://doi.org/10.1214/aos/1176344136)

Wilks, S. S. (1938). The large-sample distribution of the likelihood
ratio for testing composite hypotheses. *The Annals of Mathematical
Statistics*, 9(1), 60-62.
[doi:10.1214/aoms/1177732360](https://doi.org/10.1214/aoms/1177732360)

## See also

[`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md),
[`mixed_reg()`](https://matcasti.github.io/writR/reference/mixed_reg.md),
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
#>  line        hp                3          .60 181.2 13.64 < .01         185.6
#>  quadratic   hp + hp^2         4          .76 167.6 0.00  .95           173.5
#>  exponential exponential curve 3          .69 173.6 6.02  .05           178.0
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
