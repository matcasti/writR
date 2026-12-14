# Sphericity statistics of an afex model (internal)

`mauchly()` returns the p values of Mauchly's test, `GG()` the
Greenhouse-Geisser and `HF()` the Huynh-Feldt epsilons, one per
within-subjects term with more than one degree of freedom. They are used
by
[`sphericity_check()`](https://matcasti.github.io/writR/reference/sphericity_check.md).

## Usage

``` r
mauchly(model)

GG(model)

HF(model, gg = NULL)
```

## Arguments

- model:

  A model fitted with `afex`.

- gg:

  Greenhouse-Geisser epsilons, computed when not supplied.

## Value

A named numeric vector.
