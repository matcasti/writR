# Format p values in APA style

Turns p values into the text APA style asks for: the exact value with
three decimals and no leading zero (`"= .014"`), or `"< .001"` when the
value is smaller than that. A value that rounds to one is shown as
`"> .999"`.

`style.p()` is the name used up to version 1; it still works and calls
`style_p()`.

## Usage

``` r
style_p(p, digits = 3, relation = TRUE)

style.p(p, k = 3)
```

## Arguments

- p:

  Numeric vector of p values, between 0 and 1.

- digits:

  Number of decimals (default 3, as APA style recommends).

- relation:

  Logical. If `TRUE` (default) the result starts with its relation sign
  (`"= "`, `"< "` or `"> "`), ready to follow a `p`.

- k:

  Number of decimals. Old name of `digits`.

## Value

A character vector of the same length as `p`, with `NA` where `p` is
missing.

## References

American Psychological Association (2020). *Publication manual of the
American Psychological Association* (7th ed.).
[doi:10.1037/0000165-000](https://doi.org/10.1037/0000165-000)

## See also

[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md), which
uses it to write the inline result, and
[`cent_disp()`](https://matcasti.github.io/writR/reference/cent_disp.md)
for descriptive statistics.

## Examples

``` r
style_p(c(0.5, 0.0491, 0.0001))
#> [1] "= .500" "= .049" "< .001"
style_p(0.0491, relation = FALSE)
#> [1] ".049"
paste0("p ", style_p(0.0491))
#> [1] "p = .049"
```
