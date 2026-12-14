# Choose a sphericity correction

Given a repeated measures ANOVA fitted with `afex`, says which
correction of the degrees of freedom to apply: `"none"` when Mauchly's
test does not reject sphericity, `"HF"` (Huynh-Feldt) when the
Greenhouse-Geisser epsilon is above 0.75, and `"GG"`
(Greenhouse-Geisser) otherwise, as Girden (1992) recommends.

## Usage

``` r
sphericity_check(model)
```

## Arguments

- model:

  A model fitted with
  [`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html) (or
  another `afex` function) that has at least one within-subjects factor.

## Value

`"none"`, `"GG"` or `"HF"`.

## References

Mauchly, J. W. (1940). Significance test for sphericity of a normal
n-variate distribution. *The Annals of Mathematical Statistics*, 11(2),
204-209.
[doi:10.1214/aoms/1177731915](https://doi.org/10.1214/aoms/1177731915)

Greenhouse, S. W., & Geisser, S. (1959). On methods in the analysis of
profile data. *Psychometrika*, 24(2), 95-112.
[doi:10.1007/BF02289823](https://doi.org/10.1007/BF02289823)

Huynh, H., & Feldt, L. S. (1976). Estimation of the Box correction for
degrees of freedom from sample data in randomized block and split-plot
designs. *Journal of Educational Statistics*, 1(1), 69-82.
[doi:10.3102/10769986001001069](https://doi.org/10.3102/10769986001001069)

Girden, E. R. (1992). *ANOVA: Repeated measures*. Sage.

## See also

[`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md), which
uses it, and
[`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md).

## Examples

``` r
# \donttest{
st <- stroop
m <- afex::aov_ez("subject", "score", st, within = "time", between = "gender")
#> Contrasts set to contr.sum for the following variables: gender
sphericity_check(m)
#> [1] "none"
# }
```
