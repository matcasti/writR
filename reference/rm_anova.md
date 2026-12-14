# One-way repeated-measures ANOVA

Fits a one-way repeated-measures ANOVA from the subject-by-condition
table and applies the sphericity correction, either the one you choose
or the one that Mauchly's test calls for.

## Usage

``` r
rm_anova(
  data,
  x,
  y,
  rowid = NULL,
  sphericity = "auto",
  effsize.type = "unbiased",
  conf.level = 0.95,
  character.only = FALSE,
  ...
)
```

## Arguments

- data:

  A data frame.

- x:

  Name of the grouping variable (two or more levels).

- y:

  Name of the numeric response, quoted or not.

- rowid:

  Name of the subject identifier. If `NULL`, values are paired by their
  order within each level of `x`.

- sphericity:

  Correction for repeated measures with the parametric test: `"auto"`
  (default; from Mauchly's test), `"none"`, `"GG"` (Greenhouse-Geisser)
  or `"HF"` (Huynh-Feldt).

- effsize.type:

  `"unbiased"` for omega squared (default) or `"biased"` for eta
  squared. Only used by the parametric tests.

- conf.level:

  Confidence level of the effect-size interval. Default `0.95`.

- character.only:

  If `TRUE`, `y` is taken as a character string. Useful inside functions
  and loops.

- ...:

  Not used; unknown arguments give a warning.

## Value

A `writR` result (see
[writR-result](https://matcasti.github.io/writR/reference/writR-result.md)).
Its `info` attribute holds the epsilons, Mauchly's test and the
correction used.

## Details

The sums of squares are computed exactly from the wide table of complete
subjects: \\SS\_{cond} = n \sum_j (\bar{y}\_{.j} - \bar{y})^2\\,
\\SS\_{subj} = k \sum_i (\bar{y}\_{i.} - \bar{y})^2\\ and \\SS\_{error}
= SS\_{total} - SS\_{cond} - SS\_{subj}\\, with \\F = MS\_{cond} /
MS\_{error}\\ on \\k - 1\\ and \\(n - 1)(k - 1)\\ degrees of freedom. A
correction multiplies both degrees of freedom by the Greenhouse-Geisser
or Huynh-Feldt epsilon, estimated from orthonormal polynomial contrasts.

With `sphericity = "auto"`: no correction if Mauchly's test is not
significant (or there are only two levels); otherwise Greenhouse-Geisser
when its epsilon is 0.75 or less, and Huynh-Feldt when it is larger.

The effect size is computed from the uncorrected F and degrees of
freedom (the correction changes the test, not the size of the effect);
for partial eta squared this equals \\SS\_{cond} / (SS\_{cond} +
SS\_{error})\\.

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

Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared
statistics: Measures of effect size for some common research designs.
*Psychological Methods*, 8(4), 434-447.
[doi:10.1037/1082-989X.8.4.434](https://doi.org/10.1037/1082-989X.8.4.434)

## See also

[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md),
which calls this function for normal repeated measures,
[`sphericity_check()`](https://matcasti.github.io/writR/reference/sphericity_check.md),
[`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md).

## Examples

``` r
rm_anova(stroop, time, score, rowid = subject)
#> <writR> Repeated measures ANOVA with Huynh-Feldt correction 
#>   score by time, n = 60 subjects
#>   F(1.79, 105.52) = 3.54, p = .037, ω² = .04, 95% CI [.00, .12] 

# Force the Greenhouse-Geisser correction
res <- rm_anova(stroop, time, score, rowid = subject, sphericity = "GG")
attr(res, "info")$epsilon
#>        GG        HF 
#> 0.8700334 0.8942030 
```
