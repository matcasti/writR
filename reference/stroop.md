# Simulated Stroop task with a between and a within factor

Reaction times of 60 simulated subjects (30 men, 30 women) in a Stroop
task measured at three times. Each subject has their own baseline, so
the repeated measures are correlated; scores rise over time in men and
fall in women (an interaction). Made with `data-raw/stroop.R`.

## Usage

``` r
stroop
```

## Format

A data frame with 180 rows and 4 columns:

- subject:

  Subject identifier (factor, `S01` to `S60`).

- gender:

  Between-subject factor: `male` or `female`.

- time:

  Within-subject factor: `pre`, `mid` or `post`.

- score:

  Reaction time, in milliseconds.

## Source

Simulated for writR.

## See also

[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md),
[`rm_anova()`](https://matcasti.github.io/writR/reference/rm_anova.md),
[`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md) and
[`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md)
use it in their examples.

## Examples

``` r
head(stroop)
#>   subject gender time score
#> 1     S01   male  pre 147.7
#> 2     S02   male  pre 158.8
#> 3     S03   male  pre 161.7
#> 4     S04   male  pre 148.1
#> 5     S05   male  pre 170.7
#> 6     S06   male  pre  99.7
aov_r(stroop, score, between = gender, within = time, rowid = subject)
#> <writR> ANOVA for score 
#>   Sphericity correction: none 
#>   n = 60
#>         term                                                     text
#>       <char>                                                   <char>
#>       gender  F(1, 58) = 18.78, p < .001, ω² = .23, 95% CI [.07, .40]
#>         time  F(2, 116) = 5.99, p = .003, ω² = .01, 95% CI [.00, .06]
#>  gender:time F(2, 116) = 41.93, p < .001, ω² = .08, 95% CI [.01, .18]
```
