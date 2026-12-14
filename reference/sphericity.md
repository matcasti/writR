# Mauchly's test of sphericity, low level

**\[deprecated\]**

## Usage

``` r
sphericity(object, ...)
```

## Arguments

- object:

  Object of class `SSD` or `mlm`.

- ...:

  Further arguments of the stats function: `Sigma`, `T`, `M`, `X` and
  `idata`, as in
  [`stats::mauchly.test()`](https://rdrr.io/r/stats/mauchly.test.html).

## Value

A list with the Greenhouse-Geisser and Huynh-Feldt epsilons, as returned
by the stats package.

## Details

The internal function of the stats package behind
[`stats::mauchly.test()`](https://rdrr.io/r/stats/mauchly.test.html),
exported by writR up to version 1. Use
[`stats::mauchly.test()`](https://rdrr.io/r/stats/mauchly.test.html) or
[`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md)
instead.

## See also

[`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md),
[`sphericity_check()`](https://matcasti.github.io/writR/reference/sphericity_check.md).

## Examples

``` r
wide <- matrix(c(10, 12, 15, 11, 14, 15, 9, 11, 14, 12, 12, 16, 10, 13, 17),
               ncol = 3, byrow = TRUE)
fit <- lm(wide ~ 1)
sphericity(SSD(fit), idata = data.frame(time = factor(1:3)), X = ~1)
#> Warning: `sphericity()` was deprecated in writR 2.0.0.
#> ℹ Please use `check_assumptions()` instead.
#> $GG.eps
#> [1] 1
#> 
#> $HF.eps
#> [1] 2
#> 
#> $sigma
#> [1] 0.75
#> 
```
