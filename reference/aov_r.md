# ANOVA for factorial and mixed designs

Fits a between-subjects, within-subjects or mixed ANOVA with
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html) and
returns one row per term, with its F test, effect size and confidence
interval, ready for
[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md).

## Usage

``` r
aov_r(
  data,
  response,
  between = NULL,
  within = NULL,
  rowid = NULL,
  ss_type = 3,
  effsize.type = "unbiased",
  sphericity = "auto",
  conf.level = 0.95,
  character.only = FALSE,
  ...
)
```

## Arguments

- data:

  A data frame in long format.

- response:

  Name of the numeric response.

- between:

  Names of the between-subject factors (`NULL` for none).

- within:

  Names of the within-subject factors (`NULL` for none).

- rowid:

  Name of the subject identifier. Required when `within` is given; for
  between-subject designs each row is a subject.

- ss_type:

  Type of sums of squares: `3` (default) or `2`.

- effsize.type:

  `"unbiased"` for omega squared (default) or `"biased"` for eta
  squared.

- sphericity:

  `"auto"` (default), `"none"`, `"GG"` or `"HF"`.

- conf.level:

  Confidence level of the effect-size intervals. Default `0.95`.

- character.only:

  If `TRUE`, the names are taken as character strings.

- ...:

  Not used; unknown arguments give a warning.

## Value

A `writR_aov` table (a `data.table`) with one row per term and the
columns of a [writR
result](https://matcasti.github.io/writR/reference/writR-result.md); `x`
holds the term. Use
[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md) for the
text of every term and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) for the cell
means.

## Details

For within-subject terms, `sphericity = "auto"` applies no correction
when Mauchly's test is not significant, the Greenhouse-Geisser
correction when it is and the epsilon is 0.75 or less, and the
Huynh-Feldt correction otherwise (see
[`sphericity_check()`](https://matcasti.github.io/writR/reference/sphericity_check.md)).
Effect sizes are partial omega or eta squared, with two-sided confidence
intervals.

The result also keeps, as attributes, the fitted model (`"model"`) and
the assumption checks (`"assumptions"`): Shapiro-Wilk on the residuals,
Levene's test across the between-subject cells and Mauchly's test for
each within-subject term with more than two levels.

## References

Singmann, H., Bolker, B., Westfall, J., Aust, F., & Ben-Shachar, M. S.
(2024). *afex: Analysis of factorial experiments*. R package.
<https://CRAN.R-project.org/package=afex>

Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared
statistics: Measures of effect size for some common research designs.
*Psychological Methods*, 8(4), 434-447.
[doi:10.1037/1082-989X.8.4.434](https://doi.org/10.1037/1082-989X.8.4.434)

## See also

[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
and
[`rm_anova()`](https://matcasti.github.io/writR/reference/rm_anova.md)
for one factor,
[`mixed_reg()`](https://matcasti.github.io/writR/reference/mixed_reg.md)
for unbalanced repeated measures, numeric predictors or missing visits,
[`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md)
for post-hoc comparisons within a factor.

## Examples

``` r
# Two between-subject factors
aov_r(ToothGrowth, len, between = c("supp", "dose"))
#> <writR> ANOVA for len 
#>   n = 60
#>       term                                                    text
#>     <char>                                                  <char>
#>       supp F(1, 54) = 15.57, p < .001, ω² = .20, 95% CI [.04, .37]
#>       dose F(2, 54) = 92.00, p < .001, ω² = .75, 95% CI [.63, .82]
#>  supp:dose  F(2, 54) = 4.11, p = .022, ω² = .09, 95% CI [.00, .25]

# Mixed design: time within subjects, gender between
res <- aov_r(stroop, score, between = "gender", within = "time", rowid = "subject")
res
#> <writR> ANOVA for score 
#>   Sphericity correction: none 
#>   n = 60
#>         term                                                     text
#>       <char>                                                   <char>
#>       gender  F(1, 58) = 18.78, p < .001, ω² = .23, 95% CI [.07, .40]
#>         time  F(2, 116) = 5.99, p = .003, ω² = .01, 95% CI [.00, .06]
#>  gender:time F(2, 116) = 41.93, p < .001, ω² = .08, 95% CI [.01, .18]
lablr(res)
#>              x             stats        p       es                ci
#>         <char>            <char>   <char>   <char>            <char>
#> 1:      gender  F(1, 58) = 18.78 p < .001 ω² = .23 95% CI [.07, .40]
#> 2:        time  F(2, 116) = 5.99 p = .003 ω² = .01 95% CI [.00, .06]
#> 3: gender:time F(2, 116) = 41.93 p < .001 ω² = .08 95% CI [.01, .18]
#>                                                        full
#>                                                      <char>
#> 1:  F(1, 58) = 18.78, p < .001, ω² = .23, 95% CI [.07, .40]
#> 2:  F(2, 116) = 5.99, p = .003, ω² = .01, 95% CI [.00, .06]
#> 3: F(2, 116) = 41.93, p < .001, ω² = .08, 95% CI [.01, .18]
```
