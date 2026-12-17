# Linear mixed model

Fits a linear mixed model (a regression with random effects) for data in
which observations are grouped: repeated measures of the same subjects,
patients within clinics, students within schools. It returns one row per
fixed coefficient, with its confidence interval, t test and standardized
coefficient, ready for
[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md),
[`results_text()`](https://matcasti.github.io/writR/reference/results_text.md)
and
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md),
like
[`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md).

## Usage

``` r
mixed_reg(
  data,
  x,
  y,
  group,
  formula = NULL,
  random = "intercept",
  df.method = "satterthwaite",
  degree = 1,
  REML = TRUE,
  conf.level = 0.95,
  character.only = FALSE,
  ...
)
```

## Arguments

- data:

  A data frame, in long format (one row per observation).

- x:

  Fixed predictors, named with or without quotes, in
  [`c()`](https://rdrr.io/r/base/c.html) or as a range. Ignored when
  `formula` is given.

- y:

  The numeric response. Ignored when `formula` is given.

- group:

  The column, or columns, that identify the groups (subjects, clinics).
  With two or more columns, each gets its own random effects (crossed
  groups). Ignored when `formula` is given.

- formula:

  A model formula with random effects in the syntax of
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html), such as
  `y ~ time + (1 | subject)`.

- random:

  `"intercept"` (default): each group has its own intercept. `"slope"`:
  each group also has its own slope for every numeric predictor in `x`
  that changes within groups (the linear term only, when `degree` is
  above 1), correlated with its intercept.

- df.method:

  `"satterthwaite"` (default) or `"kenward-roger"`. See Details.

- degree:

  Degree of the polynomial for each numeric predictor in `x`.

- REML:

  Fit by restricted maximum likelihood (`TRUE`, default) or by maximum
  likelihood (`FALSE`).
  [`compare_models()`](https://matcasti.github.io/writR/reference/compare_models.md)
  refits by maximum likelihood when needed.

- conf.level:

  Confidence level of the intervals. Default `0.95`.

- character.only:

  `TRUE` to give the column names as strings held in variables; names
  with or without quotes are read either way.

- ...:

  Not used; unknown arguments give a warning.

## Value

A `writR_reg` table (a `data.table`) with one row per fixed coefficient
and the columns of a [writR
result](https://matcasti.github.io/writR/reference/writR-result.md), as
from
[`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md):
`x` holds the coefficient, `estimate` the coefficient *b* with its
confidence interval, `statistic` and `df` its t test; `std.error`,
`beta`, `beta.low` and `beta.high` are added. `attr(, "info")` holds the
test of the model (`$fit`, with the marginal and conditional R squared,
the ICC, AIC and BIC), the test of each term (`$anova`), the standard
deviations of the random effects (`$random`) and their correlations
(`$correlations`); the checks are in
[`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md)
and the fitted model in `attr(, "model")`.

## Details

Name the fixed predictors in `x`, the response in `y` and the column
that identifies the groups in `group`; each group gets its own intercept
(`random = "intercept"`) or its own intercept and slopes
(`random = "slope"`). Give a `formula` in the syntax of
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) for anything
else: nested groups (`(1 | school / class)`), crossed groups
(`(1 | subject) + (1 | item)`) or uncorrelated random effects
(`(1 + time || subject)`).

**Estimation.** The model is fitted by restricted maximum likelihood
(REML, the default) with
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) (Bates et al.,
2015). Factors enter as indicator variables contrasting each level with
the first, as in
[`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md).

**Tests and intervals.** The t tests and confidence intervals of the
coefficients, the test of each term and the test of the whole model use
the Satterthwaite (1946) approximation to the degrees of freedom
(`df.method = "satterthwaite"`, default) or that of Kenward and Roger
(1997), which also corrects the standard errors for small samples
(`df.method = "kenward-roger"`), as computed by lmerTest (Kuznetsova et
al., 2017) and pbkrtest (Halekoh & Hojsgaard, 2014). The degrees of
freedom therefore differ between coefficients and need not be whole
numbers. Terms with more than one coefficient (a factor with three
levels) are tested with a type III F test, kept in
`attr(, "info")$anova`.

**Variance explained.** The marginal R squared is the share of the
variance explained by the fixed effects, the conditional R squared that
explained by the fixed and random effects together (Nakagawa &
Schielzeth, 2013; Johnson, 2014, for random slopes), and the intraclass
correlation (ICC) the share of the variance not explained by the fixed
effects that lies between groups (the adjusted ICC of Nakagawa et al.,
2017).

**Checks.** The residuals and the random effects of each group are
checked for normality (Shapiro-Wilk), the residuals for constant
variance (a studentized Breusch-Pagan test of the squared residuals on
the fitted values), the fixed predictors for multicollinearity
(generalized variance inflation factors, for models without interactions
or powers), and the fit for a boundary (singular) solution, in which a
variance is estimated as zero or a correlation as -1 or 1, and for
convergence. A warning is given when a grouping factor has fewer than 5
groups, too few to estimate its variance.

**Standardized coefficients.** `beta` is the change in the response, in
standard deviations, per standard deviation of a numeric term, or
between the levels of a factor, as in
[`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md).

**Large data.** The model is fitted with sparse matrices, so the time
grows with the number of rows and groups rather than with their square.
Above 100,000 rows the numerical check of the gradient, which can take
longer than the fit, is skipped and convergence is judged from the
optimizer alone. A million rows in 20,000 groups take about 20 seconds.

## References

Bates, D., Maechler, M., Bolker, B., & Walker, S. (2015). Fitting linear
mixed-effects models using lme4. *Journal of Statistical Software*,
67(1), 1-48.
[doi:10.18637/jss.v067.i01](https://doi.org/10.18637/jss.v067.i01)

Halekoh, U., & Hojsgaard, S. (2014). A Kenward-Roger approximation and
parametric bootstrap methods for tests in linear mixed models: The R
package pbkrtest. *Journal of Statistical Software*, 59(9), 1-32.
[doi:10.18637/jss.v059.i09](https://doi.org/10.18637/jss.v059.i09)

Johnson, P. C. D. (2014). Extension of Nakagawa & Schielzeth's R2GLMM to
random slopes models. *Methods in Ecology and Evolution*, 5(9), 944-946.
[doi:10.1111/2041-210X.12225](https://doi.org/10.1111/2041-210X.12225)

Kenward, M. G., & Roger, J. H. (1997). Small sample inference for fixed
effects from restricted maximum likelihood. *Biometrics*, 53(3),
983-997. [doi:10.2307/2533558](https://doi.org/10.2307/2533558)

Kuznetsova, A., Brockhoff, P. B., & Christensen, R. H. B. (2017).
lmerTest package: Tests in linear mixed effects models. *Journal of
Statistical Software*, 82(13), 1-26.
[doi:10.18637/jss.v082.i13](https://doi.org/10.18637/jss.v082.i13)

Nakagawa, S., & Schielzeth, H. (2013). A general and simple method for
obtaining R2 from generalized linear mixed-effects models. *Methods in
Ecology and Evolution*, 4(2), 133-142.
[doi:10.1111/j.2041-210x.2012.00261.x](https://doi.org/10.1111/j.2041-210x.2012.00261.x)

Nakagawa, S., Johnson, P. C. D., & Schielzeth, H. (2017). The
coefficient of determination R2 and intra-class correlation coefficient
from generalized linear mixed-effects models revisited and expanded.
*Journal of the Royal Society Interface*, 14(134), 20170213.
[doi:10.1098/rsif.2017.0213](https://doi.org/10.1098/rsif.2017.0213)

Satterthwaite, F. E. (1946). An approximate distribution of estimates of
variance components. *Biometrics Bulletin*, 2(6), 110-114.
[doi:10.2307/3002019](https://doi.org/10.2307/3002019)

## See also

[`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md)
for models without random effects,
[`compare_models()`](https://matcasti.github.io/writR/reference/compare_models.md)
to compare models,
[`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md) for
repeated-measures and mixed ANOVA of balanced designs.

## Examples

``` r
# Repeated measures: each subject has its own intercept
fit <- mixed_reg(stroop, c(time, gender), score, group = subject)
fit
#> <writR> Linear mixed model of score
#>   n = 180 in 60 groups of subject
#>   Model: F(3, 87.47) = 8.62, p < .001, marginal R² = .21, conditional R² = .77, ICC = .70 
#>             term      b           95% CI     SE     df      t      p      β
#>           <char> <char>           <char> <char> <char> <char> <char> <char>
#>      (Intercept) 158.89 [149.10, 168.69]   4.91  72.63  32.34 < .001       
#>       time [mid]   5.18   [-0.40, 10.76]   2.82    118   1.84   .068   0.16
#>      time [post]   7.28    [1.70, 12.86]   2.82    118   2.58   .011   0.23
#>  gender [female] -28.41 [-41.54, -15.29]   6.56     58  -4.33 < .001  -0.90
#>   Random effects (SD): subject: intercept 23.78; residual 15.44 
#>   Terms: time F(2, 118) = 3.54, p = .032; gender F(1, 58) = 18.78, p < .001 
#>   Checks: all met.
results_text(fit)
#> A linear mixed model of score on time and gender, with random
#> intercepts for subject, was fitted to 180 observations in 60 groups of
#> subject. The fixed effects explained 20.9% of the variance of score
#> (marginal R² = .21, F(3, 87.47) = 8.62, p < .001) and fixed and random
#> effects together 76.5% (conditional R² = .77); the intraclass
#> correlation was .70. score did not differ significantly between time
#> mid and pre, holding the other predictors constant (b = 5.18, 95% CI
#> [-0.40, 10.76], t(118) = 1.84, p = .068, β = 0.16). score was 7.28
#> higher with time post than with pre, holding the other predictors
#> constant (b = 7.28, 95% CI [1.70, 12.86], t(118) = 2.58, p = .011, β =
#> 0.23). score was 28.41 lower with gender female than with male, holding
#> the other predictors constant (b = -28.41, 95% CI [-41.54, -15.29],
#> t(58) = -4.33, p < .001, β = -0.90). Overall, time was significantly
#> associated with score, F(2, 118) = 3.54, p = .032. The standard
#> deviation was 23.78 for the intercept between groups of subject, and
#> that of the residuals 15.44.

# Reaction time over days of sleep deprivation: each subject has its own
# intercept and slope
slopes <- mixed_reg(lme4::sleepstudy, Days, Reaction, group = Subject,
                    random = "slope")
slopes
#> <writR> Linear mixed model of Reaction
#>   n = 180 in 18 groups of Subject
#>   Model: F(1, 17) = 45.85, p < .001, marginal R² = .28, conditional R² = .80, ICC = .72 
#>         term      b           95% CI     SE     df      t      p      β
#>       <char> <char>           <char> <char> <char> <char> <char> <char>
#>  (Intercept) 251.41 [237.01, 265.80]   6.82     17  36.84 < .001       
#>         Days  10.47    [7.21, 13.73]   1.55     17   6.77 < .001   0.54
#>   Random effects (SD): Subject: intercept 24.74; Subject: slope of Days 5.92; residual 25.59 
#>   Correlation of random effects: Subject: intercept with slope of Days .07 
#>   Checks: not met: normality and variance.
plot(slopes)


# Is the random slope needed? (likelihood-ratio test)
intercepts <- mixed_reg(lme4::sleepstudy, Days, Reaction, group = Subject)
compare_models(intercepts = intercepts, slopes = slopes)
#> <writR> Comparison of 2 models of Reaction (n = 180)
#>  Model      Terms                       Parameters Marginal R² AIC    ΔAIC 
#>  intercepts Days + (1 | Subject)        4          .28         1802.1 38.14
#>  slopes     Days + (1 + Days | Subject) 6          .28         1763.9 0.00 
#>  Akaike weight BIC    Test (vs previous)     
#>  < .01         1814.9                        
#>  1.00          1783.1 χ²(2) = 42.14, p < .001
#>   Lowest AIC: slopes.

# Any lme4 formula
mixed_reg(stroop, formula = score ~ time * gender + (1 | subject))
#> <writR> Linear mixed model of score
#>   n = 180 in 60 groups of subject
#>   Model: F(5, 129.72) = 22.92, p < .001, marginal R² = .27, conditional R² = .86, ICC = .81 
#>                           term      b           95% CI     SE     df      t
#>                         <char> <char>           <char> <char> <char> <char>
#>                    (Intercept) 149.63 [139.74, 159.51]   4.96  75.30  30.15
#>                     time [mid]  13.26    [7.19, 19.32]   3.06    116   4.33
#>                    time [post]  27.01   [20.94, 33.07]   3.06    116   8.82
#>                gender [female]  -9.88   [-23.86, 4.10]   7.02  75.30  -1.41
#>   time [mid] × gender [female] -16.15  [-24.73, -7.57]   4.33    116  -3.73
#>  time [post] × gender [female] -39.45 [-48.03, -30.87]   4.33    116  -9.11
#>       p
#>  <char>
#>  < .001
#>  < .001
#>  < .001
#>    .163
#>  < .001
#>  < .001
#>   Random effects (SD): subject: intercept 24.45; residual 11.86 
#>   Terms: time F(2, 116) = 5.99, p = .003; gender F(1, 58) = 18.78, p < .001; time:gender F(2, 116) = 41.93, p < .001 
#>   Checks: all met.
```
