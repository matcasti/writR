# Linear and nonlinear regression

Regression asks how a response changes with one or more predictors, and
model-based inference asks which of several models describes the data
best. writR has three functions for this, which follow the same contract
as the tests: one row per coefficient, the checks kept with the result,
and
[`results_text()`](https://matcasti.github.io/writR/reference/results_text.md),
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md),
[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md),
[`report_table()`](https://matcasti.github.io/writR/reference/report_table.md)
and [`plot()`](https://rdrr.io/r/graphics/plot.default.html) for the
paper.

| Question | Function |
|----|----|
| How does the response change with the predictors? Lines, several predictors, factors, polynomials, interactions, transformations | [`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md) |
| Which curve does the response follow? Growth, saturation, decay | [`nonlinear_reg()`](https://matcasti.github.io/writR/reference/nonlinear_reg.md) |
| Which of these models is better? | [`compare_models()`](https://matcasti.github.io/writR/reference/compare_models.md) |

## Linear regression

Name the predictors in `x` and the response in `y`. Factors enter as
contrasts with their first level:

``` r

fit <- linear_reg(clinic, x = c(sbp_pre, age, arm), y = sbp_post)
fit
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
```

Each row is a coefficient: *b* with its confidence interval, its *t*
test, and the standardized coefficient β, the change in the response in
standard deviations per standard deviation of the predictor (for a
factor, the difference between levels in standard deviations of the
response). The line under the table gives the model test, *R*² and
adjusted *R*², and the last line the checks.

The results section reads each coefficient in words, holding the other
predictors constant:

``` r

results_text(fit)
#> The multiple linear regression of sbp_post on sbp_pre, age and arm
#> explained 82.1% of its variance, F(3, 116) = 176.82, p < .001, R² =
#> .82, adjusted R² = .82. sbp_post increased by 1.09 per unit of sbp_pre,
#> holding the other predictors constant (b = 1.09, 95% CI [0.99, 1.19],
#> t(116) = 21.91, p < .001, β = 0.87). age was not significantly
#> associated with sbp_post, holding the other predictors constant (b =
#> 0.032, 95% CI [-0.105, 0.170], t(116) = 0.47, p = .642, β = 0.02).
#> sbp_post was 8.33 lower with arm exercise than with control, holding
#> the other predictors constant (b = -8.33, 95% CI [-10.80, -5.86],
#> t(116) = -6.68, p < .001, β = -0.53).
```

and the methods paragraph says what was fitted and checked, with its
references:

``` r

methods_text(fit)
#> The response sbp_post was modelled by ordinary least squares as a
#> linear function of sbp_pre, age and arm (multiple linear regression).
#> Factors entered the model as indicator variables contrasting each level
#> with the first. The model was checked for normality of the residuals
#> with the Shapiro-Wilk test, constant variance with the studentized
#> Breusch-Pagan test, multicollinearity with generalized variance
#> inflation factors and influential observations with Cook's distance
#> (values above 1). The variance of the residuals was constant, so the
#> usual standard errors were used. Coefficients are reported with 95%
#> confidence intervals. Standardized coefficients were obtained by
#> multiplying each coefficient by the standard deviation of its term and
#> dividing by that of the response; for factors only the response was
#> standardized. Analyses were run in R (version 4.6.2) with the writR
#> package (version 2.0.0).
#> 
#> References
#> - Breusch, T. S., & Pagan, A. R. (1979). A simple test for heteroscedasticity and random coefficient variation. Econometrica, 47(5), 1287-1294. https://doi.org/10.2307/1911963
#> - Castillo-Aguilar, M. (2026). writR: Inferential statistics and reporting in APA style (R package version 2.0.0). https://doi.org/10.5281/zenodo.4603838
#> - Cook, R. D. (1977). Detection of influential observation in linear regression. Technometrics, 19(1), 15-18. https://doi.org/10.1080/00401706.1977.10489493
#> - Fox, J., & Monette, G. (1992). Generalized collinearity diagnostics. Journal of the American Statistical Association, 87(417), 178-183. https://doi.org/10.1080/01621459.1992.10475190
#> - Koenker, R. (1981). A note on studentizing a test for heteroscedasticity. Journal of Econometrics, 17(1), 107-112. https://doi.org/10.1016/0304-4076(81)90062-2
#> - R Core Team. (2026). R: A language and environment for statistical computing (Version 4.6.2). R Foundation for Statistical Computing. https://www.R-project.org/
#> - Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). Biometrika, 52(3-4), 591-611. https://doi.org/10.1093/biomet/52.3-4.591
```

With several predictors,
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) shows the
standardized coefficients, so that predictors on different scales can be
compared:

``` r

plot(fit)
```

![](regression_files/figure-html/unnamed-chunk-5-1.svg)

### The checks

Four checks are run on every linear model:

``` r

attr(fit, "assumptions")
#> Index: <check>
#>                check      group                        test  statistic
#>               <char>     <char>                      <char>      <num>
#> 1:         normality  residuals                Shapiro-Wilk 0.98488560
#> 2:          variance  residuals Breusch-Pagan (studentized) 0.10956076
#> 3: multicollinearity predictors   Variance inflation factor 1.03635134
#> 4:         influence       rows             Cook's distance 0.07818861
#>      p.value    met              note
#>        <num> <lgcl>            <char>
#> 1: 0.2006582   TRUE              <NA>
#> 2: 0.9906659   TRUE            df = 3
#> 3:        NA   TRUE   largest for age
#> 4:        NA   TRUE largest at row 45
```

- **Normality of the residuals** (Shapiro-Wilk). With more than 5000
  rows the test is skipped: the coefficients are then approximately
  normal whatever the residuals.
- **Constant variance** (studentized Breusch-Pagan test, Koenker, 1981),
  which is robust to residuals that are not normal.
- **Multicollinearity** (generalized variance inflation factors, Fox and
  Monette, 1992), which treat a factor as one term whatever its number
  of levels. Values of 5 or more (2.24 after the correction for degrees
  of freedom) are flagged. It is not computed for models with
  interactions or powers, where high values are expected and harmless.
- **Influential rows** (Cook’s distance), flagged above 1, with the row
  named.

### Robust standard errors

When the variance of the residuals is not constant, the usual standard
errors are wrong, and so are the intervals and p values. With the
default `type = "auto"`, writR then replaces them with HC3
heteroscedasticity-consistent standard errors (Long and Ervin, 2000),
and the model F test becomes a Wald test with the same estimator. The
coefficients do not change, only their uncertainty:

``` r

set.seed(3)
d <- data.frame(dose = runif(300, 0, 10))
d$response <- 2 + 0.5 * d$dose + rnorm(300, sd = 0.2 + 0.4 * d$dose)
het <- linear_reg(d, dose, response)
het
#> <writR> Linear regression of response
#>   n = 300
#>   Model: F(1, 298) = 78.53, p < .001, R² = .25, adjusted R² = .24 
#>         term      b       95% CI     SE      t      p      β
#>       <char> <char>       <char> <char> <char> <char> <char>
#>  (Intercept)   2.02 [1.62, 2.43]   0.20   9.91 < .001       
#>         dose   0.54 [0.42, 0.65]  0.060   8.86 < .001   0.50
#>   Checks: not met: normality and variance. HC3 standard errors were used.
methods_text(het, software = FALSE)$text
#> [1] "The response response was modelled by ordinary least squares as a linear function of dose (linear regression). The model was checked for normality of the residuals with the Shapiro-Wilk test, constant variance with the studentized Breusch-Pagan test and influential observations with Cook's distance (values above 1). Because the variance of the residuals was not constant, standard errors, confidence intervals and tests used the HC3 heteroscedasticity-consistent estimator. Coefficients are reported with 95% confidence intervals. Standardized coefficients were obtained by multiplying each coefficient by the standard deviation of its term and dividing by that of the response; for factors only the response was standardized."
```

`type = "p"` always keeps the usual standard errors and `type = "r"`
always uses HC3.

### One predictor: the fitted line

With one numeric predictor,
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws the data,
the fitted line and its confidence band:

``` r

plot(linear_reg(clinic, sbp_pre, sbp_post))
```

![](regression_files/figure-html/unnamed-chunk-8-1.svg)

### Curves with polynomials

`degree` adds the powers of each numeric predictor, for a curve that is
still linear in its coefficients:

``` r

quad <- linear_reg(mtcars, hp, mpg, degree = 2)
quad
#> <writR> Polynomial regression of mpg
#>   n = 32
#>   Model: F(2, 29) = 44.95, p < .001, R² = .76, adjusted R² = .74 
#>         term       b             95% CI       SE      t      p
#>       <char>  <char>             <char>   <char> <char> <char>
#>  (Intercept)   40.41     [34.80, 46.01]     2.74  14.74 < .001
#>           hp   -0.21     [-0.28, -0.14]    0.035  -6.11 < .001
#>         hp^2 0.00042 [0.00022, 0.00062] 0.000098   4.27 < .001
#>   Checks: all met.
plot(quad)
```

![](regression_files/figure-html/unnamed-chunk-9-1.svg)

The coefficients of a polynomial are read together, so they have no
standardized coefficient, and the text reports each one without claiming
that the response rises or falls by it.

### Any model formula

`formula` accepts anything [`lm()`](https://rdrr.io/r/stats/lm.html)
does: interactions, transformations, splines. With one numeric predictor
and one factor, the plot draws one line per level:

``` r

inter <- linear_reg(clinic, formula = sbp_post ~ sbp_pre * arm)
inter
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
plot(inter)
```

![](regression_files/figure-html/unnamed-chunk-10-1.svg)

## Nonlinear regression

Some relations follow a curve whose parameters have a meaning of their
own: a maximum rate, the dose at half of it, an asymptote of growth.
[`nonlinear_reg()`](https://matcasti.github.io/writR/reference/nonlinear_reg.md)
fits them by nonlinear least squares, with starting values that the
built-in models find by themselves:

| `model` | Curve | Typical use |
|----|----|----|
| `"logistic"` | `Asym / (1 + exp((xmid - x) / scal))` | growth with a limit, dose-response |
| `"gompertz"` | `Asym * exp(-b2 * b3^x)` | asymmetric growth |
| `"michaelis-menten"` | `Vm * x / (K + x)` | enzyme kinetics, saturation |
| `"asymptotic"` | `Asym + (R0 - Asym) * exp(-exp(lrc) * x)` | growth or decay towards a plateau |
| `"exponential"` | `a * exp(b * x)` | unbounded growth or decay |
| `"power"` | `a * x^b` | allometry, scaling laws |

The rate of an enzymatic reaction by the concentration of its substrate:

``` r

treated <- Puromycin[Puromycin$state == "treated", ]
mm <- nonlinear_reg(treated, x = conc, y = rate, model = "michaelis-menten")
mm
#> <writR> Nonlinear regression (Michaelis-Menten curve) of rate
#>   n = 12
#>   Model: pseudo-R² = .96, residual SD = 10.93, AIC = 95.3 
#>    term estimate           95% CI     SE      t      p
#>  <char>   <char>           <char> <char> <char> <char>
#>      Vm   212.68 [197.20, 228.16]   6.95  30.61 < .001
#>       K    0.064   [0.046, 0.083] 0.0083   7.74 < .001
#>   Checks: all met.
results_text(mm)
#> A Michaelis-Menten curve fitted rate on conc with a residual standard
#> deviation of 10.93 (pseudo-R² = .96). Vm, the upper asymptote, was
#> 212.68, 95% CI [197.20, 228.16], t(10) = 30.61, p < .001. K, the x at
#> half the asymptote, was 0.064, 95% CI [0.046, 0.083], t(10) = 7.74, p <
#> .001.
plot(mm)
```

![](regression_files/figure-html/unnamed-chunk-11-1.svg)

The `description` column says what each parameter means, and the text
uses it. The residuals are checked for normality and constant variance,
and HC3 standard errors, computed from the gradient of the curve,
replace the usual ones when the variance is not constant.

For any other curve, give a `formula` whose parameters are not columns
of the data, and their starting values:

``` r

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

## Comparing models

Is the relation between horsepower and fuel economy a line, a curve or
an exponential decay?
[`compare_models()`](https://matcasti.github.io/writR/reference/compare_models.md)
compares models of the same rows by their AIC and BIC, the distance of
each from the best, and the Akaike weight of each (its relative support,
from 0 to 1). When a linear model adds terms to the one before it, an F
test says whether the added terms improve the fit:

``` r

cmp <- compare_models(
  line = linear_reg(mtcars, hp, mpg),
  quadratic = linear_reg(mtcars, hp, mpg, degree = 2),
  exponential = nonlinear_reg(mtcars, hp, mpg, model = "exponential")
)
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
plot(cmp)
```

![](regression_files/figure-html/unnamed-chunk-13-1.svg)

## Large data and complex models

The checks, robust standard errors and leverages are computed from the
QR decomposition that the model already holds, without any matrix of
size *n* by *n*, so the time grows in proportion to the number of rows.
A model with a million rows and several predictors, all its checks and
HC3 standard errors takes a few seconds:

``` r

n <- 1e6
big <- data.frame(x1 = rnorm(n), x2 = rnorm(n), g = factor(sample(letters[1:4], n, TRUE)))
big$y <- 1 + 2 * big$x1 - big$x2 + as.integer(big$g) + rnorm(n)
linear_reg(big, c(x1, x2, g), y)
```

With more than 5000 rows the plots draw a systematic sample of 5000
points, and say so in the caption, while the curve and its band use
every row. Nonlinear curves on many rows take their starting values from
5000 rows spread over the range of the predictor, then fit every row
from there.

For complex linear models, `formula` takes interactions of any order,
splines (`splines::ns(age, 3)`) and transformations, and rank-deficient
designs stop with the names of the terms that cannot be estimated.

## In the report

The three results go into
[`report_table()`](https://matcasti.github.io/writR/reference/report_table.md)
and
[`write_report()`](https://matcasti.github.io/writR/reference/write_report.md)
like any other analysis:

``` r

report_table(fit)
#>  Effect         Test              Statistic      p      Effect size
#>  (Intercept)    Linear regression t(116) = -2.24 .027   b = -17.99 
#>  sbp_pre        Linear regression t(116) = 21.91 < .001 b = 1.09   
#>  age            Linear regression t(116) = 0.47  .642   b = 0.032  
#>  arm [exercise] Linear regression t(116) = -6.68 < .001 b = -8.33  
#>  CI             
#>  [-33.93, -2.06]
#>  [0.99, 1.19]   
#>  [-0.105, 0.170]
#>  [-10.80, -5.86]
report_table(cmp)
#>  Model       Terms             Parameters R²  AIC   ΔAIC  Akaike weight BIC  
#>  line        hp                2          .60 181.2 13.64 < .01         185.6
#>  quadratic   hp + hp^2         3          .76 167.6 0.00  .95           173.5
#>  exponential exponential curve 2          .69 173.6 6.02  .05           178.0
#>  F test (vs previous)      
#>                            
#>  F(1, 29) = 18.27, p < .001
#> 
```

## References

Fox, J., & Monette, G. (1992). Generalized collinearity diagnostics.
*Journal of the American Statistical Association*, 87(417), 178-183.

Koenker, R. (1981). A note on studentizing a test for
heteroscedasticity. *Journal of Econometrics*, 17(1), 107-112.

Long, J. S., & Ervin, L. H. (2000). Using heteroscedasticity consistent
standard errors in the linear regression model. *The American
Statistician*, 54(3), 217-224.
